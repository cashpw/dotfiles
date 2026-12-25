"""Unit tests for macos/bin/aerospace-mode-hud.py."""

from __future__ import annotations

import importlib.util
import io
import json
import os
from pathlib import Path
import re
import sys
import tempfile
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_SCRIPT_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "aerospace-mode-hud.py")
_AEROSPACE_TOML = os.path.join(_DOTFILES_ROOT, "config", "aerospace", "aerospace.toml")


def _load_module():
    spec = importlib.util.spec_from_file_location("aerospace_mode_hud", _SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


hud = _load_module()


class AerospaceModeHudTest(unittest.TestCase):

    def test_every_non_main_mode_in_aerospace_toml_has_a_guide(self):
        toml_text = Path(_AEROSPACE_TOML).read_text(encoding="utf-8")
        modes = {
            m.group(1)
            for m in re.finditer(r"^\[mode\.([a-zA-Z0-9_-]+)\.binding\]$", toml_text, re.MULTILINE)
            if m.group(1) != "main"
        }
        self.assertTrue(modes)
        self.assertEqual(set(hud.MODE_GUIDES.keys()), modes)

    def test_guide_for_mode_handles_main_known_and_unknown(self):
        self.assertIsNone(hud.guide_for_mode("main"))
        self.assertIsNone(hud.guide_for_mode("   "))

        bright = hud.guide_for_mode("brightness")
        assert bright is not None
        self.assertEqual(bright.prefix, "Brightness:")
        self.assertIn("Kbd off/on", bright.keys)

        custom = hud.guide_for_mode("custom")
        assert custom is not None
        self.assertEqual(custom.prefix, "Custom:")

    def test_guides_remain_concise_and_swiftbar_safe(self):
        for guide in hud.MODE_GUIDE_LIST:
            self.assertLessEqual(len(guide.text), 100, guide.text)
            self.assertNotIn("|", guide.text)

    def test_list_json_cli_outputs_all_guides(self):
        buf = io.StringIO()
        with mock.patch.object(sys, "stdout", buf):
            rc = hud.main(["--list-json"])
        self.assertEqual(rc, 0)
        items = json.loads(buf.getvalue())
        self.assertEqual([item["mode"] for item in items], [g.mode for g in hud.MODE_GUIDE_LIST])

    def test_pid_file_round_trip_and_invalid_contents(self):
        with tempfile.TemporaryDirectory() as tmp:
            pid_path = Path(tmp) / "hud.pid"
            self.assertIsNone(hud._read_pid(pid_path))

            pid_path.write_text("not-a-pid\n", encoding="utf-8")
            self.assertIsNone(hud._read_pid(pid_path))

            hud._write_pid(pid_path, 42424)
            self.assertEqual(hud._read_pid(pid_path), 42424)

    def test_format_guides_table_lists_all_modes(self):
        table = hud.format_guides_table()
        for guide in hud.MODE_GUIDE_LIST:
            self.assertIn(guide.shortcut, table)
            self.assertIn(guide.prefix, table)


if __name__ == "__main__":
    unittest.main()
