"""Unit and CLI tests for macos/bin/rofi-workspace-list.py."""

from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_MACOS_BIN_DIR = os.path.join(_DOTFILES_ROOT, "macos", "bin")
_HELPER_PATH = os.path.join(_MACOS_BIN_DIR, "rofi-workspace-list.py")


def _load_helper():
    spec = importlib.util.spec_from_file_location("rofi_workspace_list", _HELPER_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


rofi_workspace_list = _load_helper()


class RofiWorkspaceListTest(unittest.TestCase):

    def test_load_bug_titles_strips_cr_and_whitespace(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            tsv_path = os.path.join(tmpdir, "bug-titles.tsv")
            with open(tsv_path, "wb") as f:
                f.write(
                    b"123456789\tFix rendering pipeline in desktop view\r\n"
                    b"invalid_line_without_tab\n"
                    b"\tmissing_id\n"
                    b"987654321\t   \n"
                    b"555111222\tInvestigate cache eviction under heavy load\n"
                )
            titles = rofi_workspace_list.load_bug_titles(tsv_path)
            self.assertEqual(
                titles,
                {
                    "123456789": "Fix rendering pipeline in desktop view",
                    "555111222": "Investigate cache eviction under heavy load",
                },
            )

    def test_format_aerospace_workspaces_bug_and_standard(self):
        all_ws = [
            "1",
            "7",
            "10",
            "b123456789-Fix-rendering-pipeline",
            "b222333444-Verify-retry-backoff",
            "b333444555-Custom-slug-without",
            "b444555666-Empty-bug-ws",
        ]
        win_lines = [
            "1\t101\tkitty\teditor",
            (
                "10\t102\tGoogle Chrome\t"
                "Very long browser page title that should still truncate cleanly at 48 chars"
            ),
            # Redundant primary kitty window matching bug ID + title
            (
                "b123456789-Fix-rendering-pipeline\t201\tkitty\t"
                "b123456789: Fix rendering pipeline in desktop view with long unclipped suffix"
            ),
            # Bug workspace where terminal windows were renamed (still resolves full cached title)
            "b222333444-Verify-retry-backoff\t202\tkitty\temacs",
            "b222333444-Verify-retry-backoff\t203\tkitty\tverify-helper",
            # Bug workspace with non-cached title extracted from kitty window + non-kitty window
            "b333444555-Custom-slug-without\t204\tkitty\tb333444555: Custom slug without cache entry",
            "b333444555-Custom-slug-without\t205\tGoogle Chrome\tIssue Details",
            # Popup window should be ignored
            "1\t999\tkitty\trofi-popup: Workspace",
        ]
        titles = {
            "123456789": "Fix rendering pipeline in desktop view with long unclipped suffix",
            "222333444": "Verify retry backoff across worker processes",
            "444555666": "Empty bug workspace title",
        }

        rows = rofi_workspace_list.format_aerospace_workspaces(
            focused="10",
            all_ws=all_ws,
            win_lines=win_lines,
            titles=titles,
        )

        self.assertEqual(
            rows,
            [
                (
                    "b123456789-Fix-rendering-pipeline\t"
                    "  b123456789   Fix rendering pipeline in desktop view with long unclipped suffix"
                ),
                (
                    "b222333444-Verify-retry-backoff\t"
                    "  b222333444   Verify retry backoff across worker processes  [emacs | verify-helper]"
                ),
                (
                    "b333444555-Custom-slug-without\t"
                    "  b333444555   Custom slug without cache entry  [Google Chrome: Issue Details]"
                ),
                "1\t  1            kitty: editor",
                "10\t* 10           Google Chrome: Very long browser page title t...",
                "b444555666-Empty-bug-ws\t  b444555666   Empty bug workspace title  (empty)",
                "7\t  7            (empty)",
            ],
        )

    def test_format_aerospace_workspaces_falls_back_to_slug_when_uncached(self):
        rows = rofi_workspace_list.format_aerospace_workspaces(
            focused="",
            all_ws=["b555666777-Explore-latency-spikes"],
            win_lines=["b555666777-Explore-latency-spikes\t301\tkitty\temacs"],
            titles={},
        )
        self.assertEqual(
            rows,
            [
                "b555666777-Explore-latency-spikes\t  b555666777   Explore latency spikes  [emacs]"
            ],
        )

    def test_format_bug_workspaces_deduplicates_slug_and_bare_entries(self):
        ws_lines = [
            "b123456789",
            "b222333444-Verify-retry-backoff",
            "b123456789-Fix-rendering-pipeline",
            "helper-session",
            "b222333444",
            "helper-session",
            "bug-333444555-Legacy-client-name",
            "b999888777",
        ]
        titles = {
            "123456789": "Fix rendering pipeline in desktop view",
            "222333444": "Verify retry backoff across worker processes",
        }

        rows = rofi_workspace_list.format_bug_workspaces(ws_lines, titles)
        self.assertEqual(
            rows,
            [
                "b123456789\tb123456789   Fix rendering pipeline in desktop view",
                "b222333444\tb222333444   Verify retry backoff across worker processes",
                "helper-session\thelper-session",
                "bug-333444555-Legacy-client-name\tb333444555   Legacy client name",
                "b999888777\tb999888777",
            ],
        )

    def test_cli_bug_mode_executes_cleanly(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            ws_path = os.path.join(tmpdir, "bug-workspaces.txt")
            title_path = os.path.join(tmpdir, "bug-titles.tsv")
            with open(ws_path, "w", encoding="utf-8") as f:
                f.write("b123456789-Some-slug\nb123456789\nplain-ws\n")
            with open(title_path, "w", encoding="utf-8") as f:
                f.write("123456789\tFull bug summary for autocomplete\n")

            proc = subprocess.run(
                [sys.executable, "-B", _HELPER_PATH, "bug", ws_path, title_path],
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertEqual(
                proc.stdout.splitlines(),
                [
                    "b123456789\tb123456789   Full bug summary for autocomplete",
                    "plain-ws\tplain-ws",
                ],
            )

    def test_extract_shpool_session_from_remote_cmd(self):
        self.assertEqual(
            rofi_workspace_list.extract_shpool_session_from_remote_cmd(
                'export PATH="$HOME/.local/bin:$PATH"; exec shpool attach -f review'
            ),
            "review",
        )
        self.assertEqual(
            rofi_workspace_list.extract_shpool_session_from_remote_cmd(
                'export PATH="$HOME/.local/bin:$PATH"; SESSION=b123456789; WORKSPACE=b123456789; '
                'exec shpool attach -f "$SESSION"'
            ),
            "b123456789",
        )
        self.assertEqual(
            rofi_workspace_list.extract_shpool_session_from_remote_cmd(
                "SESSION='my session'; exec shpool attach -f \"$SESSION\""
            ),
            "my session",
        )
        self.assertEqual(
            rofi_workspace_list.extract_shpool_session_from_remote_cmd(
                "shpool attach -f -d /tmp/work custom-sess"
            ),
            "custom-sess",
        )
        self.assertEqual(
            rofi_workspace_list.extract_shpool_session_from_remote_cmd("exec zsh -l"),
            "",
        )

    def test_extract_pane_target(self):
        local_pane = {
            "foreground_processes": [{"pid": 9001, "cmdline": ["jetski"]}],
            "cmdline": ["-zsh"],
        }
        self.assertEqual(rofi_workspace_list.extract_pane_target(local_pane), ("local", 9001))

        ssh_pane = {
            "foreground_processes": [
                {
                    "pid": 9002,
                    "cmdline": [
                        "/usr/local/bin/gnubby-ssh",
                        "-t",
                        "workstation.example",
                        "exec shpool attach -f verify-helper",
                    ],
                },
                {"pid": 9003, "cmdline": ["bash", "/Users/u/.local/bin/shpool-cloudtop.sh"]},
            ],
            "cmdline": ["bash", "/Users/u/.local/bin/shpool-cloudtop.sh"],
        }
        self.assertEqual(
            rofi_workspace_list.extract_pane_target(ssh_pane), ("remote", "verify-helper")
        )

        reconnecting_pane = {
            "foreground_processes": [
                {
                    "pid": 9004,
                    "cmdline": [
                        "bash",
                        "/Users/u/.local/bin/shpool-cloudtop.sh",
                        "123456789",
                        "dir:123456789",
                    ],
                }
            ],
        }
        self.assertEqual(
            rofi_workspace_list.extract_pane_target(reconnecting_pane), ("remote", "b123456789")
        )

        bare_ssh_pane = {
            "foreground_processes": [
                {"pid": 9005, "cmdline": ["/usr/local/bin/gnubby-ssh", "workstation.example"]}
            ],
        }
        self.assertEqual(rofi_workspace_list.extract_pane_target(bare_ssh_pane), (None, None))

    def test_merge_pane_state_cache_and_program_status(self):
        now = 1000.0
        cache = {
            "updated_at": 997.0,
            "remote_ok": True,
            "remote_updated_at": 997.0,
            "remote": {
                "review": {"state": "resting", "count": 1},
                "critics": {"state": "active", "count": 1},
                "emacs": {"state": "none", "count": 0},
            },
            "local": {
                "555": {"state": "resting"},
            },
        }

        def remote_pane(sess: str, ps_state: str | None = None) -> dict:
            return {
                "foreground_processes": [
                    {"pid": 1, "cmdline": ["ssh", "-t", "host", f"exec shpool attach -f {sess}"]}
                ],
                "program_status": (
                    [{"app": "jetski", "state": ps_state}] if ps_state is not None else []
                ),
            }

        # Focus cleared `done` -> `[]`, yet cache preserves resting
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(remote_pane("review", None), cache, now=now),
            "resting",
        )
        # Live Kitty transition upgrades cached resting -> active / waiting immediately
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(remote_pane("review", "working"), cache, now=now),
            "active",
        )
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(remote_pane("critics", "done"), cache, now=now),
            "waiting",
        )
        # Exited session (`none` in fresh cache) clears stale Kitty `idle`
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(remote_pane("emacs", "idle"), cache, now=now),
            "none",
        )
        # Stale cache falls back cleanly to Kitty program_status
        stale_cache = dict(cache, remote_updated_at=900.0)
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(
                remote_pane("critics", "working"), stale_cache, now=now
            ),
            "active",
        )
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(
                remote_pane("review", None), stale_cache, now=now
            ),
            "none",
        )
        # Newly launched local jetski missing from cache still shows resting immediately
        new_local_pane = {
            "foreground_processes": [{"pid": 777, "cmdline": ["jetski"]}],
            "program_status": [],
        }
        self.assertEqual(
            rofi_workspace_list.merge_pane_state(new_local_pane, cache, now=now),
            "resting",
        )

    def test_resolve_workspace_jetski_states_aggregates_tabs_and_windows(self):
        now = 1000.0
        cache = {
            "updated_at": 998.0,
            "remote_ok": True,
            "remote_updated_at": 998.0,
            "remote": {
                "sess-rest": {"state": "resting", "count": 1},
                "sess-act": {"state": "active", "count": 1},
                "sess-wait": {"state": "waiting", "count": 1},
            },
            "local": {},
        }
        win_lines = [
            "ws-mix\t101\tkitty\t1000\tnet.kovidgoyal.kitty\ta",
            "ws-mix\t102\tkitty\t1000\tnet.kovidgoyal.kitty\tb",
            "ws-wait\t103\tkitty\t1000\tnet.kovidgoyal.kitty\tc",
        ]
        kitty_os_windows = {
            101: {
                "tabs": [
                    {
                        "windows": [
                            {
                                "foreground_processes": [
                                    {"pid": 1, "cmdline": ["ssh", "-t", "h", "shpool attach -f sess-rest"]}
                                ],
                                "program_status": [],
                            }
                        ]
                    }
                ]
            },
            102: {
                "tabs": [
                    {
                        "windows": [
                            {
                                "foreground_processes": [
                                    {"pid": 2, "cmdline": ["ssh", "-t", "h", "shpool attach -f sess-wait"]}
                                ],
                                "program_status": [],
                            },
                            {
                                "foreground_processes": [
                                    {"pid": 3, "cmdline": ["ssh", "-t", "h", "shpool attach -f sess-act"]}
                                ],
                                "program_status": [],
                            },
                        ]
                    }
                ]
            },
            103: {
                "tabs": [
                    {
                        "windows": [
                            {
                                "foreground_processes": [
                                    {"pid": 4, "cmdline": ["ssh", "-t", "h", "shpool attach -f sess-wait"]}
                                ],
                                "program_status": [],
                            }
                        ]
                    }
                ]
            },
        }
        self.assertEqual(
            rofi_workspace_list.resolve_workspace_jetski_states(
                win_lines, kitty_os_windows, cache, now=now
            ),
            {"ws-mix": "active", "ws-wait": "waiting"},
        )

    def test_format_aerospace_workspaces_with_ws_states_renders_badges(self):
        rows = rofi_workspace_list.format_aerospace_workspaces(
            focused="1",
            all_ws=["1", "2", "3", "b123456789-Fix-bug"],
            win_lines=[
                "1\t101\tkitty\t1000\tnet.kovidgoyal.kitty\tcritics",
                "2\t102\tkitty\t1000\tnet.kovidgoyal.kitty\treview",
                "3\t103\tGoogle Chrome\t2000\tcom.google.Chrome\tDocs",
                "b123456789-Fix-bug\t104\tkitty\t1000\tnet.kovidgoyal.kitty\tb123456789: Fix bug",
            ],
            titles={"123456789": "Fix bug"},
            ws_states={"1": "active", "2": "resting", "b123456789-Fix-bug": "waiting"},
        )
        self.assertEqual(
            rows,
            [
                "b123456789-Fix-bug\t  \033[1;33m⚑\033[0m b123456789   Fix bug",
                "1\t* \033[1;36m●\033[0m 1            kitty: critics",
                "2\t  \033[32m○\033[0m 2            kitty: review",
                "3\t    3            Google Chrome: Docs",
            ],
        )


if __name__ == "__main__":
    unittest.main()
