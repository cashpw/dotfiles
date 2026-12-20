"""Unit tests for macos/bin/rofi-popup-window.py."""

from __future__ import annotations

import importlib.util
import os
import unittest

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_LAUNCHER_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "rofi-popup-window.py")


def _load_launcher():
    spec = importlib.util.spec_from_file_location("rofi_popup_window", _LAUNCHER_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


rofi_popup_window = _load_launcher()


class RofiPopupWindowTest(unittest.TestCase):

    def test_compute_centered_origin_primary_display(self):
        self.assertEqual(
            rofi_popup_window.compute_centered_origin(0.0, 0.0, 3840.0, 2160.0, 1321.0, 549.0),
            (1260, 806),
        )

    def test_compute_centered_origin_offset_secondary_display(self):
        self.assertEqual(
            rofi_popup_window.compute_centered_origin(-1920.0, 100.0, 1920.0, 1080.0, 940.0, 548.0),
            (-1430, 366),
        )

    def test_estimate_popup_size(self):
        self.assertEqual(rofi_popup_window.estimate_popup_size(130, 22), (1320, 548))
        self.assertEqual(rofi_popup_window.estimate_popup_size(92, 22), (940, 548))

    def test_parse_args(self):
        args = rofi_popup_window.parse_args(
            ["--title", "rofi-popup: Workspace", "--cols", "130", "--rows", "22", "--orig-win", "179", "--", "/bin/echo", "ok"]
        )
        self.assertEqual(args.title, "rofi-popup: Workspace")
        self.assertEqual(args.cols, 130)
        self.assertEqual(args.rows, 22)
        self.assertEqual(args.orig_win, "179")
        self.assertEqual(args.cmd, ["/bin/echo", "ok"])


if __name__ == "__main__":
    unittest.main()
