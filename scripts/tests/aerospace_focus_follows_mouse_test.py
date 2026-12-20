"""Unit tests for macos/bin/aerospace-focus-follows-mouse.py."""

from __future__ import annotations

import importlib.util
import os
import sys
import unittest

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_DAEMON_PATH = os.path.join(_DOTFILES_ROOT, "macos", "bin", "aerospace-focus-follows-mouse.py")


def _load_daemon():
    spec = importlib.util.spec_from_file_location("aerospace_focus_follows_mouse", _DAEMON_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


ffm = _load_daemon()
CGWin = ffm.CGWindowInfo


class AerospaceFocusFollowsMouseTest(unittest.TestCase):

    def test_parse_aerospace_visible_windows(self):
        lines = [
            "true\t101\tEditor",
            "false\t102\tHidden Browser",
            "true\t103\t",
            "invalid",
            "true\tnot_an_int\tFoo",
        ]
        self.assertEqual(
            ffm.parse_aerospace_visible_windows(lines),
            {101: "Editor", 103: ""},
        )

    def test_resolve_target_window_selects_topmost_visible_window(self):
        visible = {10: "Left", 20: "Right", 30: "Floating"}
        cg_wins = [
            CGWin(layer=25, window_id=1, x=0, y=0, width=3840, height=30),
            CGWin(layer=0, window_id=30, x=1500, y=500, width=800, height=400),
            CGWin(layer=0, window_id=10, x=0, y=30, width=1920, height=2130),
            CGWin(layer=0, window_id=20, x=1920, y=30, width=1920, height=2130),
        ]
        # Inside floating window overlapping both tiles
        self.assertEqual(ffm.resolve_target_window(1950, 600, visible, cg_wins), 30)
        # Inside right tile outside floating window
        self.assertEqual(ffm.resolve_target_window(2500, 1200, visible, cg_wins), 20)
        # Inside menu bar overlay (layer != 0)
        self.assertIsNone(ffm.resolve_target_window(500, 15, visible, cg_wins))

    def test_resolve_target_window_ignores_corner_slivers_popups_and_tiny_helpers(self):
        visible = {10: "Main Terminal"}
        cg_wins = [
            # 1x1 utility window should be skipped, letting cursor hit window 10 underneath
            CGWin(layer=0, window_id=50, x=100, y=100, width=1, height=1),
            # Hidden app peeking 46px from bottom-right hide corner (not in visible)
            CGWin(layer=0, window_id=99, x=3839, y=2114, width=3840, height=2129),
            # Active visible window underneath
            CGWin(layer=0, window_id=10, x=0, y=30, width=3840, height=2129),
        ]
        self.assertEqual(ffm.resolve_target_window(100, 100, visible, cg_wins), 10)
        self.assertIsNone(ffm.resolve_target_window(3839.5, 2120, visible, cg_wins))

    def test_resolve_target_window_pauses_when_rofi_popup_or_unmanaged_window_on_top(self):
        cg_wins = [
            CGWin(layer=0, window_id=200, x=1200, y=700, width=900, height=500),
            CGWin(layer=0, window_id=10, x=0, y=30, width=3840, height=2129),
        ]
        # Unmanaged popup window 200 on top blocks focusing window 10 underneath
        self.assertIsNone(ffm.resolve_target_window(1500, 900, {10: "Term"}, cg_wins))
        # Open rofi-popup disables FFM across the whole workspace
        self.assertIsNone(
            ffm.resolve_target_window(
                100, 100, {10: "Term", 200: "rofi-popup: Workspace"}, cg_wins
            )
        )

    def test_apply_aerospace_event_cooldowns_and_self_focus(self):
        state = ffm.FocusState()

        # Self-triggered focus change should not trigger a cooldown
        state.last_self_focused_wid = 20
        state.self_focus_until = 10.3
        ffm.apply_aerospace_event(
            state, {"_event": "focus-changed", "windowId": 20, "workspace": "1"}, now=10.1
        )
        self.assertEqual(state.focused_window_id, 20)
        self.assertEqual(state.suppress_until, 0.0)
        self.assertFalse(state.reset_mouse_anchor)
        self.assertIsNone(state.last_self_focused_wid)

        # Keyboard focus change should suppress FFM and reset cursor anchor
        ffm.apply_aerospace_event(
            state, {"_event": "focus-changed", "windowId": 10, "workspace": "1"}, now=20.0
        )
        self.assertGreaterEqual(state.suppress_until, 20.0 + ffm.FOCUS_COOLDOWN_SECS)
        self.assertTrue(state.reset_mouse_anchor)

        # No-op workspace change event should not extend cooldown
        state.suppress_until = 0.0
        state.reset_mouse_anchor = False
        ffm.apply_aerospace_event(
            state,
            {"_event": "focused-workspace-changed", "prevWorkspace": "1", "workspace": "1"},
            now=30.0,
        )
        self.assertEqual(state.suppress_until, 0.0)
        self.assertFalse(state.reset_mouse_anchor)

        # Real workspace switch should apply full workspace cooldown
        ffm.apply_aerospace_event(
            state,
            {"_event": "focused-workspace-changed", "prevWorkspace": "1", "workspace": "2"},
            now=40.0,
        )
        self.assertGreaterEqual(state.suppress_until, 40.0 + ffm.WORKSPACE_COOLDOWN_SECS)
        self.assertTrue(state.reset_mouse_anchor)


if __name__ == "__main__":
    unittest.main()
