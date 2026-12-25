"""Unit tests for macos/bin/brightness-ctl.py."""

from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_SCRIPT_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "brightness-ctl.py")


def _load_module():
    spec = importlib.util.spec_from_file_location("brightness_ctl", _SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


bctl = _load_module()


class FakeBackend:
    def __init__(
        self,
        *,
        display_id: int | None = 1,
        display: float | None = 0.5,
        keyboard_id: int | None = 99,
        keyboard: float | None = 0.4,
        keyboard_auto: bool | None = True,
        display_writable: bool = True,
        keyboard_writable: bool = True,
        auto_writable: bool = True,
    ) -> None:
        self.display_id = display_id
        self.display = display
        self.keyboard_id = keyboard_id
        self.keyboard = keyboard
        self.keyboard_auto = keyboard_auto
        self.display_writable = display_writable
        self.keyboard_writable = keyboard_writable
        self.auto_writable = auto_writable

    def get_display_id(self) -> int | None:
        return self.display_id

    def get_display_brightness(self) -> float | None:
        return self.display

    def set_display_brightness(self, scalar: float) -> bool:
        if not self.display_writable:
            return False
        self.display = scalar
        return True

    def get_keyboard_id(self) -> int | None:
        return self.keyboard_id

    def get_keyboard_brightness(self) -> float | None:
        return self.keyboard

    def set_keyboard_brightness(self, scalar: float) -> bool:
        if not self.keyboard_writable:
            return False
        self.keyboard = scalar
        return True

    def get_keyboard_auto_brightness(self) -> bool | None:
        return self.keyboard_auto

    def set_keyboard_auto_brightness(self, enabled: bool) -> bool:
        if not self.auto_writable:
            return False
        self.keyboard_auto = enabled
        return True


class FakeStore:
    def __init__(self, saved: float | None = None) -> None:
        self.saved = saved

    def load_keyboard_brightness(self) -> float | None:
        return self.saved

    def save_keyboard_brightness(self, scalar: float) -> None:
        if scalar >= bctl.ON_EPSILON:
            self.saved = scalar


class BrightnessCtlTest(unittest.TestCase):

    def test_display_set_and_step_clamp_bounds(self):
        backend = FakeBackend(display=0.98)
        store = FakeStore()

        code, msg = bctl.run_cli(["display-up", "5"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(backend.display, 1.0)
        self.assertIn("100%", msg)

        code, msg = bctl.run_cli(["display-set", "10"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.display, 0.1)
        self.assertIn("10%", msg)

        code, msg = bctl.run_cli(["display-down", "25"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(backend.display, 0.0)
        self.assertIn("0%", msg)

    def test_keyboard_off_saves_level_and_disables_auto_brightness(self):
        backend = FakeBackend(keyboard=0.35, keyboard_auto=True)
        store = FakeStore()

        code, msg = bctl.run_cli(["keyboard-off"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(backend.keyboard, 0.0)
        self.assertFalse(backend.keyboard_auto)
        self.assertAlmostEqual(store.saved, 0.35)
        self.assertIn("off", msg)

        code, msg = bctl.run_cli(["keyboard-on"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.keyboard, 0.35)
        self.assertFalse(backend.keyboard_auto)
        self.assertIn("35%", msg)

    def test_keyboard_on_defaults_to_50_percent_without_saved_level(self):
        backend = FakeBackend(keyboard=0.0, keyboard_auto=False)
        store = FakeStore()

        code, msg = bctl.run_cli(["keyboard-on"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.keyboard, 0.5)
        self.assertIn("50%", msg)

    def test_keyboard_on_does_not_clobber_active_backlight(self):
        backend = FakeBackend(keyboard=0.2, keyboard_auto=False)
        store = FakeStore(saved=0.8)

        code, msg = bctl.run_cli(["keyboard-on"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.keyboard, 0.2)
        self.assertIn("already on (20%)", msg)

    def test_keyboard_step_disables_auto_and_preserves_restore_point_at_zero(self):
        backend = FakeBackend(keyboard=0.08, keyboard_auto=True)
        store = FakeStore()

        code, _ = bctl.run_cli(["keyboard-down", "10"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(backend.keyboard, 0.0)
        self.assertFalse(backend.keyboard_auto)
        self.assertAlmostEqual(store.saved, 0.08)

        code, _ = bctl.run_cli(["keyboard-up", "10"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.keyboard, 0.1)
        self.assertAlmostEqual(store.saved, 0.1)

    def test_keyboard_toggle_and_auto_toggle(self):
        backend = FakeBackend(keyboard=0.6, keyboard_auto=True)
        store = FakeStore()

        code, _ = bctl.run_cli(["keyboard-toggle"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(backend.keyboard, 0.0)
        self.assertFalse(backend.keyboard_auto)

        code, _ = bctl.run_cli(["keyboard-toggle"], backend, store)
        self.assertEqual(code, 0)
        self.assertAlmostEqual(backend.keyboard, 0.6)

        code, msg = bctl.run_cli(["keyboard-auto-toggle"], backend, store)
        self.assertEqual(code, 0)
        self.assertTrue(backend.keyboard_auto)
        self.assertIn("on", msg)

    def test_status_json_and_text_outputs(self):
        backend = FakeBackend(display_id=1, display=0.25, keyboard_id=99, keyboard=0.0, keyboard_auto=False)
        store = FakeStore()

        code, raw = bctl.run_cli(["status", "--json"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(
            json.loads(raw),
            {
                "display_id": 1,
                "display_brightness": 25,
                "keyboard_id": 99,
                "keyboard_brightness": 0,
                "keyboard_auto_brightness": False,
            },
        )

        code, text = bctl.run_cli(["status"], backend, store)
        self.assertEqual(code, 0)
        self.assertEqual(text, "Display: 25% | Keyboard: 0% (auto: off)")

    def test_error_paths_return_nonzero(self):
        backend = FakeBackend(display=None, keyboard=None, keyboard_auto=None)
        store = FakeStore()

        for argv in (["display-up"], ["keyboard-up"], ["keyboard-on"], ["keyboard-auto-toggle"]):
            code, msg = bctl.run_cli(argv, backend, store)
            self.assertEqual(code, 1, f"expected failure for {argv}")
            self.assertTrue(msg.startswith("Error:"))

        unwritable = FakeBackend(display_writable=False, keyboard_writable=False, auto_writable=False)
        for argv in (["display-set", "50"], ["keyboard-off"], ["keyboard-auto-on"]):
            code, msg = bctl.run_cli(argv, unwritable, store)
            self.assertEqual(code, 1, f"expected failure for {argv}")
            self.assertTrue(msg.startswith("Error:"))

    def test_json_file_state_store_round_trip(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "state.json"
            store = bctl.JsonFileStateStore(path)
            self.assertIsNone(store.load_keyboard_brightness())

            store.save_keyboard_brightness(0.0)
            self.assertIsNone(store.load_keyboard_brightness())

            store.save_keyboard_brightness(0.42)
            self.assertAlmostEqual(store.load_keyboard_brightness(), 0.42)


if __name__ == "__main__":
    unittest.main()
