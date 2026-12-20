"""Unit tests for macos/bin/jetski-status-poller.py."""

from __future__ import annotations

import importlib.util
import json
import os
import sqlite3
import tempfile
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_POLLER_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "jetski-status-poller.py")


def _load_poller():
    spec = importlib.util.spec_from_file_location("jetski_status_poller", _POLLER_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


poller = _load_poller()


def _create_steps_db(path: str, statuses: list[int]) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    conn = sqlite3.connect(path)
    conn.execute("CREATE TABLE steps (idx INTEGER PRIMARY KEY, step_type INTEGER, status INTEGER)")
    for idx, st in enumerate(statuses):
        conn.execute("INSERT INTO steps (idx, step_type, status) VALUES (?, 132, ?)", (idx, st))
    conn.commit()
    conn.close()


def _create_summaries_db(path: str, rows: list[tuple[str, str, int, str]]) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    conn = sqlite3.connect(path)
    conn.execute(
        "CREATE TABLE conversation_summaries ("
        "conversation_id TEXT PRIMARY KEY, "
        "status TEXT, "
        "not_fully_idle INTEGER, "
        "parent_conversation_id TEXT)"
    )
    for row in rows:
        conn.execute(
            "INSERT INTO conversation_summaries "
            "(conversation_id, status, not_fully_idle, parent_conversation_id) "
            "VALUES (?, ?, ?, ?)",
            row,
        )
    conn.commit()
    conn.close()


class JetskiStatusPollerTest(unittest.TestCase):

    def test_load_cloudtop_host_from_env_and_file(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            env_file = os.path.join(tmpdir, "cloudtop.env")
            with open(env_file, "w", encoding="utf-8") as f:
                f.write("# comment\nexport CLOUDTOP_HOST='workstation.example'\n")
            with mock.patch.dict(os.environ, {}, clear=True):
                self.assertEqual(poller.load_cloudtop_host(env_file), "workstation.example")
            with mock.patch.dict(os.environ, {"CLOUDTOP_HOST": "override.example"}, clear=True):
                self.assertEqual(poller.load_cloudtop_host(env_file), "override.example")

    def test_extract_jetski_pids_from_ps(self):
        ps_out = "\n".join([
            "  101 /bin/zsh         -zsh",
            "  202 /usr/local/bin/jetski jetski",
            "  303 /opt/cli/bin     /opt/cli/bin --app_data_dir=jetski --model=auto",
            "  404 /opt/cli/bin     /opt/cli/bin --app_data_dir jetski",
            "  505 /usr/bin/ssh     ssh workstation.example",
        ])
        self.assertEqual(poller.extract_jetski_pids_from_ps(ps_out), [202, 303, 404])

    def test_parse_lsof_presence_locks(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            presence_dir = os.path.join(tmpdir, "presence")
            os.makedirs(presence_dir, exist_ok=True)
            real_presence = os.path.realpath(presence_dir)
            lsof_out = "\n".join([
                "p202",
                f"n{real_presence}/conv-aaa.lock",
                f"n{real_presence}",
                "n/tmp/other.sock",
                "p303",
                f"n{presence_dir}/conv-bbb.lock",
                f"n{real_presence}/conv-bbb.lock",
            ])
            self.assertEqual(
                poller.parse_lsof_presence_locks(lsof_out, presence_dir),
                {202: ["conv-aaa"], 303: ["conv-bbb"]},
            )

    def test_classify_conversation_state(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            summary_path = os.path.join(tmpdir, "conversation_summaries.db")
            _create_summaries_db(
                summary_path,
                [
                    ("conv-wait", "CASCADE_RUN_STATUS_RUNNING", 1, ""),
                    ("conv-step-run", "", 0, ""),
                    ("conv-sum-run", "CASCADE_RUN_STATUS_RUNNING", 1, ""),
                    ("conv-parent", "CASCADE_RUN_STATUS_IDLE", 1, ""),
                    ("conv-child", "CASCADE_RUN_STATUS_RUNNING", 1, "conv-parent"),
                    ("conv-parent-child-only", "CASCADE_RUN_STATUS_IDLE", 0, ""),
                    ("conv-child-active", "CASCADE_RUN_STATUS_BUSY", 1, "conv-parent-child-only"),
                    ("conv-idle", "CASCADE_RUN_STATUS_IDLE", 0, ""),
                ],
            )
            _create_steps_db(os.path.join(tmpdir, "conversations", "conv-wait.db"), [3, 9])
            _create_steps_db(os.path.join(tmpdir, "conversations", "conv-step-run.db"), [3, 2])
            _create_steps_db(os.path.join(tmpdir, "conversations", "conv-idle.db"), [3, 3, 7])

            conn = poller.open_sqlite_ro(summary_path)
            try:
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-wait", conn), "waiting"
                )
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-step-run", conn), "active"
                )
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-sum-run", conn), "active"
                )
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-parent", conn), "active"
                )
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-parent-child-only", conn),
                    "active",
                )
                self.assertEqual(
                    poller.classify_conversation_state(tmpdir, "conv-idle", conn), "resting"
                )
            finally:
                conn.close()

    def test_probe_remote_jetski_skips_when_control_master_down(self):
        with mock.patch.object(poller, "control_master_active", return_value=False):
            with mock.patch.object(poller.subprocess, "run") as run_mock:
                ok, sessions = poller.probe_remote_jetski("workstation.example")
                self.assertFalse(ok)
                self.assertEqual(sessions, {})
                run_mock.assert_not_called()

    def test_poll_once_writes_atomic_cache(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            cache_path = os.path.join(tmpdir, "jetski-sessions.json")
            with mock.patch.object(
                poller,
                "probe_local_jetski",
                return_value={"99": {"state": "active", "conversation_ids": ["c1"]}},
            ), mock.patch.object(
                poller,
                "probe_remote_jetski",
                return_value=(True, {"review": {"state": "resting", "count": 1}}),
            ):
                poller.poll_once(cache_path, "workstation.example")

            with open(cache_path, "r", encoding="utf-8") as f:
                saved = json.load(f)
            self.assertTrue(saved["remote_ok"])
            self.assertEqual(saved["remote"], {"review": {"state": "resting", "count": 1}})
            self.assertEqual(
                saved["local"], {"99": {"state": "active", "conversation_ids": ["c1"]}}
            )


if __name__ == "__main__":
    unittest.main()
