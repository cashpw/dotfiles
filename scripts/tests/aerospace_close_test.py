"""Unit tests for macos/bin/aerospace-close.py."""

from __future__ import annotations

import importlib.util
import json
import os
import shutil
import subprocess
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_SCRIPT_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "aerospace-close.py")


def _load_aerospace_close():
    spec = importlib.util.spec_from_file_location("aerospace_close", _SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


aerospace_close = _load_aerospace_close()


def _find_emacs() -> str | None:
    found = shutil.which("emacs")
    if found is not None:
        return found
    if os.path.exists("/usr/local/bin/emacs"):
        return "/usr/local/bin/emacs"
    return None


_EMACS_BIN = _find_emacs()


def _completed(
    returncode: int = 0,
    stdout: str = "",
    stderr: str = "",
) -> subprocess.CompletedProcess:
    return subprocess.CompletedProcess(
        args=[],
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
    )


class ElispQuoteTest(unittest.TestCase):

    def test_escapes_special_control_and_unicode_characters(self):
        cases = (
            ("empty", "", '""'),
            ("plain_and_single_quotes", "it's (foo 'bar)", "\"it's (foo 'bar)\""),
            ("backslash_and_double_quote", 'a\\b"c\\"d', '"a\\\\b\\"c\\\\\\"d"'),
            ("whitespace_escapes", "line1\nline2\r\t", '"line1\\nline2\\r\\t"'),
            ("control_chars_with_hex_follower", "\x00a\x07f\x1b0\x7f", '"\\u0000a\\u0007f\\u001b0\\u007f"'),
            ("unicode_bmp", "*Warnings* – Doom Emacs", '"*Warnings* \\u2013 Doom Emacs"'),
            ("unicode_astral", "note 😀", '"note \\U0001f600"'),
        )
        for label, raw, expected in cases:
            with self.subTest(label=label):
                quoted = aerospace_close.elisp_quote(raw)
                self.assertEqual(quoted, expected)
                self.assertTrue(quoted.isascii())


class CloseEmacsViaClientTest(unittest.TestCase):

    def test_builds_safe_command_without_alternate_editor_and_returns_true_on_t(self):
        with mock.patch.object(
            aerospace_close,
            "run_cmd",
            return_value=_completed(0, "t\n"),
        ) as mock_run:
            ok = aerospace_close.close_emacs_via_client(75327, '*Warnings* "x" – Doom Emacs')

        self.assertTrue(ok)
        mock_run.assert_called_once()
        cmd = mock_run.call_args.args[0]
        timeout = mock_run.call_args.kwargs.get("timeout")
        self.assertEqual(cmd[0], aerospace_close.EMACSCLIENT)
        self.assertEqual(cmd[1], "--eval")
        self.assertEqual(len(cmd), 3)
        self.assertEqual(timeout, 2.0)
        self.assertNotIn("-a", cmd)
        self.assertNotIn("--alternate-editor", cmd)
        elisp = cmd[2]
        self.assertIn("(= (emacs-pid) 75327)", elisp)
        self.assertIn('"*Warnings* \\"x\\" \\u2013 Doom Emacs"', elisp)

    def test_returns_false_on_nil_nonzero_timeout_or_missing_binary(self):
        cases = (
            ("nil_stdout", mock.Mock(return_value=_completed(0, "nil\n"))),
            ("nonzero_rc_even_with_t", mock.Mock(return_value=_completed(1, "t\n", "no server"))),
            (
                "timeout",
                mock.Mock(side_effect=subprocess.TimeoutExpired(["emacsclient"], 2.0)),
            ),
            ("missing_binary", mock.Mock(side_effect=FileNotFoundError("no emacsclient"))),
        )
        for label, patched in cases:
            with self.subTest(label=label):
                with mock.patch.object(aerospace_close, "run_cmd", patched):
                    self.assertFalse(
                        aerospace_close.close_emacs_via_client(75327, "notes.org – Doom Emacs")
                    )

    def test_rejects_invalid_pid_without_running_command(self):
        for bad_pid in (0, -5, True, False):
            with self.subTest(bad_pid=bad_pid):
                with mock.patch.object(aerospace_close, "run_cmd") as mock_run:
                    self.assertFalse(aerospace_close.close_emacs_via_client(bad_pid, "x"))
                mock_run.assert_not_called()


class MainDispatchTest(unittest.TestCase):

    def _focused_json(self, window_id: int, bundle_id: str, app_pid: int, title: str) -> str:
        return json.dumps([
            {
                "window-id": window_id,
                "app-bundle-id": bundle_id,
                "app-pid": app_pid,
                "window-title": title,
            }
        ])

    def test_emacs_daemon_match_closes_via_emacsclient_only(self):
        focused = self._focused_json(101, "org.gnu.Emacs", 75327, "*Warnings* – Doom Emacs")
        with mock.patch.object(
            aerospace_close, "run_cmd", return_value=_completed(0, focused)
        ) as mock_run, mock.patch.object(
            aerospace_close, "close_emacs_via_client", return_value=True
        ) as mock_client, mock.patch.object(
            aerospace_close, "close_via_ax_menu"
        ) as mock_ax:
            rc = aerospace_close.main()

        self.assertEqual(rc, 0)
        mock_run.assert_called_once()
        list_cmd = mock_run.call_args.args[0]
        self.assertIn("%{window-title}", list_cmd[list_cmd.index("--format") + 1])
        mock_client.assert_called_once_with(75327, "*Warnings* – Doom Emacs")
        mock_ax.assert_not_called()

    def test_emacs_non_daemon_falls_back_to_ax_menu(self):
        focused = self._focused_json(102, "org.gnu.Emacs", 71987, "notes.org – Doom Emacs")
        with mock.patch.object(
            aerospace_close, "run_cmd", return_value=_completed(0, focused)
        ) as mock_run, mock.patch.object(
            aerospace_close, "close_emacs_via_client", return_value=False
        ) as mock_client, mock.patch.object(
            aerospace_close, "close_via_ax_menu", return_value=True
        ) as mock_ax:
            rc = aerospace_close.main()

        self.assertEqual(rc, 0)
        mock_client.assert_called_once_with(71987, "notes.org – Doom Emacs")
        mock_ax.assert_called_once_with(71987, "File", ("Delete Frame", "Close"))
        self.assertEqual(mock_run.call_count, 1)

    def test_emacs_falls_back_to_aerospace_close_when_client_and_ax_fail(self):
        focused = self._focused_json(103, "org.gnu.Emacs", 71987, "notes.org – Doom Emacs")
        with mock.patch.object(
            aerospace_close,
            "run_cmd",
            side_effect=[_completed(0, focused), _completed(0)],
        ) as mock_run, mock.patch.object(
            aerospace_close, "close_emacs_via_client", return_value=False
        ), mock.patch.object(
            aerospace_close, "close_via_ax_menu", return_value=False
        ) as mock_ax:
            rc = aerospace_close.main()

        self.assertEqual(rc, 0)
        mock_ax.assert_called_once_with(71987, "File", ("Delete Frame", "Close"))
        self.assertEqual(
            mock_run.call_args_list[1].args[0],
            [aerospace_close.AEROSPACE, "close", "--window-id", "103"],
        )

    def test_kitty_dispatch_remote_control_ax_then_aerospace_close(self):
        focused = self._focused_json(201, "net.kovidgoyal.kitty", 13938, "shell")

        with self.subTest(path="remote_control"):
            with mock.patch.object(
                aerospace_close, "run_cmd", return_value=_completed(0, focused)
            ) as mock_run, mock.patch.object(
                aerospace_close, "close_kitty_via_remote_control", return_value=True
            ) as mock_rc, mock.patch.object(
                aerospace_close, "close_via_ax_menu"
            ) as mock_ax:
                self.assertEqual(aerospace_close.main(), 0)
            mock_rc.assert_called_once_with(13938)
            mock_ax.assert_not_called()
            self.assertEqual(mock_run.call_count, 1)

        with self.subTest(path="ax_menu"):
            with mock.patch.object(
                aerospace_close, "run_cmd", return_value=_completed(0, focused)
            ) as mock_run, mock.patch.object(
                aerospace_close, "close_kitty_via_remote_control", return_value=False
            ), mock.patch.object(
                aerospace_close, "close_via_ax_menu", return_value=True
            ) as mock_ax:
                self.assertEqual(aerospace_close.main(), 0)
            mock_ax.assert_called_once_with(13938, "Shell", ("Close OS Window",))
            self.assertEqual(mock_run.call_count, 1)

        with self.subTest(path="aerospace_close_fallback"):
            with mock.patch.object(
                aerospace_close,
                "run_cmd",
                side_effect=[_completed(0, focused), _completed(0)],
            ) as mock_run, mock.patch.object(
                aerospace_close, "close_kitty_via_remote_control", return_value=False
            ), mock.patch.object(
                aerospace_close, "close_via_ax_menu", return_value=False
            ):
                self.assertEqual(aerospace_close.main(), 0)
            self.assertEqual(
                mock_run.call_args_list[1].args[0],
                [aerospace_close.AEROSPACE, "close", "--window-id", "201"],
            )

    def test_other_app_delegates_directly_to_aerospace_close(self):
        focused = self._focused_json(301, "com.apple.Safari", 9001, "Home")
        with mock.patch.object(
            aerospace_close,
            "run_cmd",
            side_effect=[_completed(0, focused), _completed(0)],
        ) as mock_run, mock.patch.object(
            aerospace_close, "close_emacs_via_client"
        ) as mock_emacs, mock.patch.object(
            aerospace_close, "close_kitty_via_remote_control"
        ) as mock_kitty, mock.patch.object(
            aerospace_close, "close_via_ax_menu"
        ) as mock_ax:
            self.assertEqual(aerospace_close.main(), 0)
        mock_emacs.assert_not_called()
        mock_kitty.assert_not_called()
        mock_ax.assert_not_called()
        self.assertEqual(
            mock_run.call_args_list[1].args[0],
            [aerospace_close.AEROSPACE, "close", "--window-id", "301"],
        )


@unittest.skipUnless(_EMACS_BIN is not None, "emacs binary not available")
class GeneratedElispEmacsTest(unittest.TestCase):

    def _run_batch_elisp(self, harness: str) -> str:
        env = dict(os.environ)
        env["LANG"] = "C"
        env["LC_ALL"] = "C"
        res = subprocess.run(
            [
                _EMACS_BIN,
                "--batch",
                "-Q",
                "--eval",
                "(setq native-comp-jit-compilation nil native-comp-async-report-warnings-errors nil)",
                "--eval",
                harness,
            ],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=10.0,
            env=env,
        )
        self.assertEqual(res.returncode, 0, msg=f"batch emacs failed: {res.stderr}")
        return res.stdout.strip()

    def test_elisp_quote_round_trips_under_c_locale(self):
        sample = 'quote "slash\\" \n\t\x07a – en-dash 😀'
        quoted = aerospace_close.elisp_quote(sample)
        expected_codes = " ".join(str(ord(ch)) for ch in sample)
        out = self._run_batch_elisp(
            f"(princ (equal (string-to-list {quoted}) '({expected_codes})))"
        )
        self.assertEqual(out, "t")

    def test_generated_elisp_parses_as_single_complete_form(self):
        elisp = aerospace_close.build_close_emacs_elisp(75327, '*Warnings* "x" – Doom Emacs')
        quoted_elisp = aerospace_close.elisp_quote(elisp)
        out = self._run_batch_elisp(
            f"(let* ((src {quoted_elisp}) (res (read-from-string src))) "
            "(princ (and (listp (car res)) (= (cdr res) (length src)))))"
        )
        self.assertEqual(out, "t")

    def test_generated_elisp_frame_selection_invariants(self):
        # Simulate frames as plists: (:id SYM :live BOOL :visible t/icon/nil :gui BOOL :name STR)
        def eval_scenario(
            *,
            daemon_pid: int,
            app_pid: int,
            window_title: str | None,
            frames_elisp: str,
            selected_id: str,
            delete_raises: bool = False,
        ) -> str:
            generated = aerospace_close.build_close_emacs_elisp(app_pid, window_title)
            delete_body = (
                '(error "Attempt to delete the sole visible or iconified frame")'
                if delete_raises
                else "(push (plist-get f :id) deleted)"
            )
            harness = (
                "(progn "
                "(require 'cl-lib) "
                f"(let ((frames {frames_elisp}) (deleted nil)) "
                "(cl-letf (((symbol-function 'emacs-pid) (lambda () "
                f"{daemon_pid})) "
                "((symbol-function 'frame-list) (lambda () frames)) "
                "((symbol-function 'frame-live-p) (lambda (f) (plist-get f :live))) "
                "((symbol-function 'frame-visible-p) (lambda (f) (plist-get f :visible))) "
                "((symbol-function 'display-graphic-p) (lambda (f) (plist-get f :gui))) "
                "((symbol-function 'frame-parameter) "
                "(lambda (f p) (when (eq p 'name) (plist-get f :name)))) "
                "((symbol-function 'selected-frame) "
                f"(lambda () (cl-find '{selected_id} frames :key (lambda (f) (plist-get f :id))))) "
                f"((symbol-function 'delete-frame) (lambda (f) {delete_body}))) "
                f"(let ((res {generated})) "
                "(prin1 (list res (nreverse deleted)))))))"
            )
            return self._run_batch_elisp(harness)

        mixed_frames = (
            "(list "
            "  (list :id 'f1-hidden :live t :visible nil :gui nil :name \"F1\") "
            "  (list :id 'f3-tty :live t :visible t :gui nil :name \"*Warnings* \\u2013 Doom Emacs\") "
            "  (list :id 'f-icon :live t :visible 'icon :gui t :name \"*Warnings* \\u2013 Doom Emacs\") "
            "  (list :id 'f-gui1 :live t :visible t :gui t :name \"notes.org \\u2013 Doom Emacs\") "
            "  (list :id 'f-gui2 :live t :visible t :gui t :name \"*Warnings* \\u2013 Doom Emacs\"))"
        )
        sole_gui_frames = (
            "(list "
            "  (list :id 'f1-hidden :live t :visible nil :gui nil :name \"F1\") "
            "  (list :id 'f3-tty :live t :visible t :gui nil :name \"F3\") "
            "  (list :id 'f-gui1 :live t :visible t :gui t :name \"notes.org \\u2013 Doom Emacs\"))"
        )
        dup_title_frames = (
            "(list "
            "  (list :id 'f3-tty :live t :visible t :gui nil :name \"*doom*\") "
            "  (list :id 'f-gui1 :live t :visible t :gui t :name \"*doom*\") "
            "  (list :id 'f-gui2 :live t :visible t :gui t :name \"*doom*\"))"
        )
        tty_only_frames = (
            "(list "
            "  (list :id 'f1-hidden :live t :visible nil :gui nil :name \"F1\") "
            "  (list :id 'f3-tty :live t :visible t :gui nil :name \"F3\"))"
        )

        scenarios = (
            (
                "matches_gui_frame_by_unicode_title_and_skips_tty_and_icon",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="*Warnings* – Doom Emacs",
                    frames_elisp=mixed_frames,
                    selected_id="f3-tty",
                ),
                "(t (f-gui2))",
            ),
            (
                "rejects_pid_mismatch_without_deleting",
                dict(
                    daemon_pid=75327,
                    app_pid=71987,
                    window_title="*Warnings* – Doom Emacs",
                    frames_elisp=mixed_frames,
                    selected_id="f-gui2",
                ),
                "(nil nil)",
            ),
            (
                "sole_visible_gui_frame_when_title_missing_skips_tty_and_hidden",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title=None,
                    frames_elisp=sole_gui_frames,
                    selected_id="f3-tty",
                ),
                "(t (f-gui1))",
            ),
            (
                "fails_safe_when_multiple_gui_frames_and_no_title_match",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="unknown.org – Doom Emacs",
                    frames_elisp=mixed_frames,
                    selected_id="f-gui1",
                ),
                "(nil nil)",
            ),
            (
                "duplicate_title_uses_selected_frame_if_in_matches",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="*doom*",
                    frames_elisp=dup_title_frames,
                    selected_id="f-gui2",
                ),
                "(t (f-gui2))",
            ),
            (
                "duplicate_title_fails_safe_when_tty_is_selected",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="*doom*",
                    frames_elisp=dup_title_frames,
                    selected_id="f3-tty",
                ),
                "(nil nil)",
            ),
            (
                "never_deletes_tty_or_hidden_when_no_visible_gui_frames",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="F3",
                    frames_elisp=tty_only_frames,
                    selected_id="f3-tty",
                ),
                "(nil nil)",
            ),
            (
                "catches_delete_frame_error_and_returns_nil",
                dict(
                    daemon_pid=75327,
                    app_pid=75327,
                    window_title="notes.org – Doom Emacs",
                    frames_elisp=sole_gui_frames,
                    selected_id="f-gui1",
                    delete_raises=True,
                ),
                "(nil nil)",
            ),
        )
        for label, kwargs, expected in scenarios:
            with self.subTest(scenario=label):
                self.assertEqual(eval_scenario(**kwargs), expected)


if __name__ == "__main__":
    unittest.main()
