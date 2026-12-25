"""Unit tests for scripts/utility/emacs-hang-dump.py (pure core + fake clock)."""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import plistlib
import stat
import sys
import tempfile
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, "..", ".."))
_SCRIPT_PATH = os.path.join(
    _DOTFILES_ROOT, "scripts", "utility", "emacs-hang-dump.py"
)


def _load_module():
    spec = importlib.util.spec_from_file_location("emacs_hang_dump", _SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    # Register in sys.modules so dataclasses + postponed annotations resolve cleanly.
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


hd = _load_module()


class FakeClock:
    """Deterministic clock supporting scripted sleep-jump injection with zero real sleep."""

    def __init__(self, wall: float = 1_700_000_000.0, mono: float = 100.0) -> None:
        self.wall_now = wall
        self.mono_now = mono
        self.slept: list[float] = []
        self._jump_on_call: dict[int, float] = {}

    def inject_sleep_jump(self, sleep_call_index: int, extra_wall_seconds: float) -> None:
        self._jump_on_call[sleep_call_index] = extra_wall_seconds

    def sleep(self, seconds: float) -> None:
        idx = len(self.slept)
        self.slept.append(seconds)
        self.mono_now += seconds
        self.wall_now += seconds + self._jump_on_call.get(idx, 0.0)

    def as_clock(self) -> hd.Clock:
        return hd.Clock(
            wall=lambda: self.wall_now,
            monotonic=lambda: self.mono_now,
            sleep=self.sleep,
        )


class ParsingTests(unittest.TestCase):
    def test_parse_ps_cpu_time_variants(self) -> None:
        self.assertAlmostEqual(hd.parse_ps_cpu_time("0:13.49"), 13.49)
        self.assertAlmostEqual(hd.parse_ps_cpu_time("12:34.56"), 754.56)
        self.assertAlmostEqual(hd.parse_ps_cpu_time("1:02:03.50"), 3723.50)
        self.assertAlmostEqual(hd.parse_ps_cpu_time("2-03:04:05"), 183845.0)
        self.assertIsNone(hd.parse_ps_cpu_time("not-a-time"))

    def test_parse_proc_stat_cpu_seconds_handles_parens_in_comm(self) -> None:
        # Fields 3..15 after `(emacs (main))`: state=R, ..., utime=150, stime=50
        stat_line = (
            "12345 (emacs (main)) R 1 12345 12345 0 -1 4194304 "
            "100 0 0 0 150 50 0 0 20 0 4 0 123456"
        )
        self.assertAlmostEqual(hd.parse_proc_stat_cpu_seconds(stat_line, 100), 2.0)
        self.assertIsNone(hd.parse_proc_stat_cpu_seconds("bad line", 100))
        self.assertIsNone(hd.parse_proc_stat_cpu_seconds(stat_line, 0))

    def test_compute_cpu_percent_and_sleep_jump(self) -> None:
        self.assertAlmostEqual(hd.compute_cpu_percent(10.0, 46.0, 100.0, 140.0), 90.0)
        self.assertAlmostEqual(hd.compute_cpu_percent(10.0, 10.2, 100.0, 140.0), 0.5)
        self.assertIsNone(hd.compute_cpu_percent(None, 10.0, 100.0, 140.0))
        self.assertIsNone(hd.compute_cpu_percent(10.0, 20.0, 100.0, 100.0))
        self.assertFalse(hd.detect_sleep_jump(1000.0, 1020.5, 10.0, 30.0))
        self.assertTrue(hd.detect_sleep_jump(1000.0, 1120.0, 10.0, 30.0))

    def test_candidate_emacs_process_filtering(self) -> None:
        accepted = [
            "/Applications/Emacs.app/Contents/MacOS/Emacs-arm64-11 --bg-daemon=\\0123,4\\012",
            "/Applications/Emacs.app/Contents/MacOS/Emacs",
            "/usr/bin/emacs --daemon",
            "/usr/bin/emacs --daemon=server",
            "/usr/bin/emacs-nox",
            "/usr/bin/emacs-31.1 --fg-daemon",
        ]
        for args in accepted:
            self.assertTrue(hd.is_candidate_emacs_process(args), msg=args)

        rejected = [
            "/usr/local/bin/emacs --batch -Q -f ert-run-tests-batch-and-exit",
            "/usr/bin/emacs -Q --script build.el",
            "/Applications/Emacs.app/Contents/MacOS/Emacs-arm64-11 --quick --batch",
            "/Applications/Emacs.app/Contents/MacOS/Emacs-arm64-11 -no-comp-spawn /tmp/x.el",
            "/usr/bin/emacs --daemon=doom-test-9999",
            "/Applications/Emacs.app/Contents/MacOS/Emacs-arm64-11 --bg-daemon=hang-test-42",
            "/usr/local/bin/emacsclient -t -a ''",
            "/usr/local/bin/emacs-lsp-booster",
            "/usr/bin/python3 /home/user/.scripts/utility/emacs-hang-dump.py --watchdog",
            "grep -i emacs",
        ]
        for args in rejected:
            self.assertFalse(hd.is_candidate_emacs_process(args), msg=args)

    def test_parse_ps_table_and_fallback_selection(self) -> None:
        ps_out = "\n".join([
            " 101     1   501  0:01.00 /usr/local/bin/emacs --batch -Q",
            " 202     1   501  0:10.00 /usr/bin/emacs --daemon=doom-test-123",
            " 303     1   502  0:05.00 /Applications/Emacs.app/Contents/MacOS/Emacs",
            " 404  9999   501  0:08.50 /Applications/Emacs.app/Contents/MacOS/Emacs",
            " 505     1   501  0:12.34 /Applications/Emacs.app/Contents/MacOS/Emacs-arm64-11 --bg-daemon=\\0123,4\\012",
        ])
        procs = hd.parse_ps_table(ps_out)
        self.assertEqual(len(procs), 5)
        picked = hd.select_fallback_gui_emacs(procs, uid=501)
        assert picked is not None
        self.assertEqual(picked.pid, 505)

    def test_parse_lsof_and_ss_socket_owners(self) -> None:
        lsof_out = "\n".join([
            "p426",
            "n->0x543b28558eaaf635",
            "p27007",
            "n/var/folders/qd/T/emacs501/server",
            "p99999",
            "n/tmp/emacs501/other type=STREAM",
        ])
        owners = hd.parse_lsof_unix_socket_owners(lsof_out)
        self.assertEqual(owners["/var/folders/qd/T/emacs501/server"], 27007)
        self.assertEqual(owners["/tmp/emacs501/other"], 99999)

        pid_lsof = "n->0x123\nn/var/folders/qd/T/emacs501/server\nn/var/folders/qd/T/emacs501/server\n"
        self.assertEqual(
            hd.parse_lsof_pid_sockets(pid_lsof), ["/var/folders/qd/T/emacs501/server"]
        )

        ss_out = (
            'u_str LISTEN 0 5 /run/user/1000/emacs/server 12345 * 0 '
            'users:(("emacs",pid=4242,fd=4))\n'
        )
        self.assertEqual(
            hd.parse_ss_socket_owner(ss_out, "/run/user/1000/emacs/server"), 4242
        )

    def test_parse_macos_screen_locked(self) -> None:
        unlocked = plistlib.dumps({
            "IOConsoleUsers": [{
                "kCGSSessionUserIDKey": 501,
                "kCGSSessionOnConsoleKey": True,
            }]
        })
        locked = plistlib.dumps({
            "IOConsoleUsers": [{
                "kCGSSessionUserIDKey": 501,
                "kCGSSessionOnConsoleKey": True,
                "CGSSessionScreenIsLocked": True,
            }]
        })
        switched_away = plistlib.dumps({
            "IOConsoleUsers": [{
                "kCGSSessionUserIDKey": 501,
                "kCGSSessionOnConsoleKey": False,
            }]
        })
        no_users = plistlib.dumps({"IOConsoleUsers": []})

        self.assertFalse(hd.parse_macos_screen_locked(unlocked, 501))
        self.assertTrue(hd.parse_macos_screen_locked(locked, 501))
        self.assertTrue(hd.parse_macos_screen_locked(switched_away, 501))
        self.assertTrue(hd.parse_macos_screen_locked(no_users, 501))
        self.assertFalse(hd.parse_macos_screen_locked(b"not-a-plist", 501))


class WatchdogStateMachineTests(unittest.TestCase):
    def setUp(self) -> None:
        self.daemon = hd.TargetEmacs(
            pid=27007, socket_path="/tmp/emacs501/server", args="emacs --daemon"
        )
        self.gui = hd.TargetEmacs(pid=33001, socket_path=None, args="Emacs")

    def test_healthy_daemon_exits_without_sleeping(self) -> None:
        clk = FakeClock()
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.HEALTHY,
            read_cpu_time=lambda _p: 10.0,
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.NOOP)
        self.assertEqual(decision.reason, "healthy")
        self.assertEqual(clk.slept, [])

    def test_stale_socket_exits_without_sleeping(self) -> None:
        clk = FakeClock()
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.NO_SOCKET,
            read_cpu_time=lambda _p: 10.0,
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.NOOP)
        self.assertEqual(decision.reason, "stale-socket")
        self.assertEqual(clk.slept, [])

    def test_transient_spike_recovering_on_probe_2_is_noop(self) -> None:
        clk = FakeClock()
        outcomes = iter([hd.ProbeOutcome.TIMEOUT, hd.ProbeOutcome.HEALTHY])
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: next(outcomes),
            read_cpu_time=lambda _p: 10.0,
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.NOOP)
        self.assertEqual(decision.reason, "recovered-probe-2")
        self.assertEqual(clk.slept, [20.0])

    def test_sustained_cpu_spin_captures_passively(self) -> None:
        clk = FakeClock()
        cpu_samples = iter([100.0, 138.0])  # 38s CPU over 40s = 95%
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.TIMEOUT,
            read_cpu_time=lambda _p: next(cpu_samples),
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.CAPTURE)
        self.assertEqual(decision.hang_class, "cpu-spin")
        self.assertAlmostEqual(decision.cpu_pct, 95.0)
        self.assertEqual(clk.slept, [20.0, 20.0])

    def test_sustained_blocked_io_captures_passively(self) -> None:
        clk = FakeClock()
        cpu_samples = iter([100.0, 100.4])  # 1% CPU over 40s -> blocked-io
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.TIMEOUT,
            read_cpu_time=lambda _p: next(cpu_samples),
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.CAPTURE)
        self.assertEqual(decision.hang_class, "blocked-io")
        self.assertAlmostEqual(decision.cpu_pct, 1.0)
        self.assertEqual(clk.slept, [20.0, 20.0])

    def test_sleep_jump_aborts_watchdog_without_capture(self) -> None:
        clk = FakeClock()
        clk.inject_sleep_jump(0, extra_wall_seconds=120.0)
        decision = hd.evaluate_watchdog(
            self.daemon,
            clock=clk.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.TIMEOUT,
            read_cpu_time=lambda _p: 100.0,
            pid_alive=lambda _p: True,
        )
        self.assertEqual(decision.action, hd.WatchdogAction.NOOP)
        self.assertEqual(decision.reason, "sleep-jump")
        self.assertEqual(clk.slept, [20.0])

    def test_gui_fallback_idle_exits_fast_and_sustained_spin_captures(self) -> None:
        clk_idle = FakeClock()
        idle_cpus = iter([50.0, 50.05])
        d_idle = hd.evaluate_watchdog(
            self.gui,
            clock=clk_idle.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.NO_SOCKET,
            read_cpu_time=lambda _p: next(idle_cpus),
            pid_alive=lambda _p: True,
        )
        self.assertEqual(d_idle.action, hd.WatchdogAction.NOOP)
        self.assertEqual(d_idle.reason, "gui-idle")
        self.assertEqual(clk_idle.slept, [1.0])

        clk_spin = FakeClock()
        spin_cpus = iter([50.0, 50.95, 69.95, 88.95])  # 95% over 1s, 20s, 20s
        d_spin = hd.evaluate_watchdog(
            self.gui,
            clock=clk_spin.as_clock(),
            probe_socket=lambda _s: hd.ProbeOutcome.NO_SOCKET,
            read_cpu_time=lambda _p: next(spin_cpus),
            pid_alive=lambda _p: True,
        )
        self.assertEqual(d_spin.action, hd.WatchdogAction.CAPTURE)
        self.assertEqual(d_spin.hang_class, "cpu-spin")
        self.assertAlmostEqual(d_spin.cpu_pct, 95.0)
        self.assertEqual(clk_spin.slept, [1.0, 20.0, 20.0])

    def test_cooldown_and_pruning_policies(self) -> None:
        self.assertTrue(hd.cooldown_active({"123": 1000.0}, 123, 1500.0, 900.0))
        self.assertFalse(hd.cooldown_active({"123": 1000.0}, 123, 1901.0, 900.0))
        self.assertFalse(hd.cooldown_active({"123": 1000.0}, 999, 1100.0, 900.0))

        bundles = [(f"20261224-0000{i:02d}-1-test", 10) for i in range(25)]
        pruned = hd.select_bundles_to_prune(
            bundles, keep_name=bundles[-1][0], max_bundles=20, max_bytes=1000
        )
        self.assertEqual(len(pruned), 5)
        self.assertEqual(pruned[0], bundles[0][0])

        # Byte cap prunes older bundles while preserving keep_name.
        pruned_bytes = hd.select_bundles_to_prune(
            [("old-1", 30), ("old-2", 30), ("newest", 40)],
            keep_name="newest",
            max_bundles=20,
            max_bytes=50,
        )
        self.assertEqual(pruned_bytes, ["old-1", "old-2"])


class HygieneAndOrchestrationTests(unittest.TestCase):
    def test_permissions_prune_and_sentinel_cleanup_on_timeout(self) -> None:
        clk = FakeClock()
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "emacs-hangs"))
            bundle_dir = hd.ensure_secure_dir(os.path.join(state_dir, "20261224-000001-1-a"))
            self.assertEqual(stat.S_IMODE(os.stat(state_dir).st_mode), 0o700)
            self.assertEqual(stat.S_IMODE(os.stat(bundle_dir).st_mode), 0o700)

            with mock.patch.object(os, "kill") as mock_kill:
                status = hd.request_lisp_dump(
                    4242,
                    state_dir,
                    bundle_dir,
                    lisp_mode="dump",
                    clock=clk.as_clock(),
                    wait_seconds=0.3,
                )
            self.assertEqual(status, "timeout")
            mock_kill.assert_called_once()
            # Marker must be removed on timeout.
            self.assertFalse(os.path.exists(os.path.join(state_dir, ".req-4242.json")))

            # Verify filesystem retention pruning keeps newest bundles and ignores dotfiles.
            hd.write_secure_file(os.path.join(state_dir, ".cooldown.json"), "{}\n")
            for idx in range(2, 6):
                bdir = hd.ensure_secure_dir(
                    os.path.join(state_dir, f"20261224-00000{idx}-1-a")
                )
                hd.write_secure_file(os.path.join(bdir, "meta.txt"), "x" * 64)
            deleted = hd.prune_bundles(
                state_dir, keep_name="20261224-000005-1-a", max_bundles=2, max_bytes=10_000
            )
            self.assertEqual(len(deleted), 3)
            remaining = sorted(
                n for n in os.listdir(state_dir) if not n.startswith(".")
            )
            self.assertEqual(
                remaining, ["20261224-000004-1-a", "20261224-000005-1-a"]
            )
            self.assertTrue(os.path.exists(os.path.join(state_dir, ".cooldown.json")))

    def test_watchdog_flock_contention_skips_cleanly(self) -> None:
        clk = FakeClock()
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "emacs-hangs"))
            lock_path = os.path.join(state_dir, ".watchdog.lock")
            fd = os.open(lock_path, os.O_WRONLY | os.O_CREAT, 0o600)
            try:
                hd.fcntl.flock(fd, hd.fcntl.LOCK_EX | hd.fcntl.LOCK_NB)
                ns = hd.build_parser().parse_args(
                    ["--watchdog", "--state-dir", state_dir, "--no-notify"]
                )
                with mock.patch.object(hd, "discover_target") as mock_discover:
                    rc = hd.run_watchdog(ns, system_name="Darwin", clock=clk.as_clock())
                self.assertEqual(rc, 0)
                mock_discover.assert_not_called()
            finally:
                hd.fcntl.flock(fd, hd.fcntl.LOCK_UN)
                os.close(fd)

    def test_linux_native_stack_eperm_logs_yama_hint(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            bundle_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "bundle"))
            eperm_proc = mock.Mock(
                returncode=1, stdout="", stderr="Operation not permitted"
            )
            with contextlib.ExitStack() as stack:
                stack.enter_context(
                    mock.patch.object(hd, "read_linux_ptrace_scope", return_value="1")
                )
                stack.enter_context(
                    mock.patch.object(
                        hd.shutil,
                        "which",
                        side_effect=lambda name: "/usr/bin/eu-stack" if name == "eu-stack" else None,
                    )
                )
                stack.enter_context(mock.patch.object(hd, "run_cmd", return_value=eperm_proc))
                status = hd.collect_native_stack(4242, bundle_dir, "Linux", 3)
            self.assertEqual(status, "eu-stack-rc-1")
            stack_path = os.path.join(bundle_dir, "native-stack.txt")
            self.assertEqual(stat.S_IMODE(os.stat(stack_path).st_mode), 0o600)
            with open(stack_path, "r", encoding="utf-8") as fh:
                content = fh.read()
            self.assertIn("kernel.yama.ptrace_scope=1", content)
            self.assertIn("sudo sysctl kernel.yama.ptrace_scope=0", content)

    def test_watchdog_never_sends_sigusr2(self) -> None:
        clk = FakeClock()
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = os.path.join(tmpdir, "emacs-hangs")
            ns = hd.build_parser().parse_args(
                ["--watchdog", "--state-dir", state_dir, "--no-notify"]
            )
            target = hd.TargetEmacs(
                pid=27007, socket_path="/tmp/emacs501/server", args="emacs --daemon"
            )
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "is_screen_locked", return_value=False))
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=target))
                stack.enter_context(
                    mock.patch.object(
                        hd, "probe_emacs_socket", return_value=hd.ProbeOutcome.TIMEOUT
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd, "read_cpu_time_seconds", side_effect=[10.0, 48.0]
                    )
                )
                stack.enter_context(mock.patch.object(hd, "pid_is_alive", return_value=True))
                stack.enter_context(mock.patch.object(hd, "collect_open_files", return_value="ok"))
                stack.enter_context(
                    mock.patch.object(hd, "collect_native_stack", return_value="ok:sample")
                )
                stack.enter_context(
                    mock.patch.object(
                        hd, "read_process_details", return_value={"args": "emacs --daemon"}
                    )
                )
                mock_lisp = stack.enter_context(mock.patch.object(hd, "request_lisp_dump"))
                mock_kill = stack.enter_context(mock.patch.object(os, "kill"))
                cap_out = io.StringIO()
                with contextlib.redirect_stdout(cap_out):
                    rc = hd.run_watchdog(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertIn("captured pid=27007 class=cpu-spin", cap_out.getvalue())
            mock_lisp.assert_not_called()
            mock_kill.assert_not_called()

            # Verify cooldown persisted with 0600 and bundle meta marks skipped-passive.
            cd_path = os.path.join(state_dir, ".cooldown.json")
            self.assertEqual(stat.S_IMODE(os.stat(cd_path).st_mode), 0o600)
            with open(cd_path, "r", encoding="utf-8") as fh:
                cd = json.load(fh)
            self.assertIn("27007", cd)

            bundles = [
                n for n in os.listdir(state_dir) if not n.startswith(".")
            ]
            self.assertEqual(len(bundles), 1)
            meta_path = os.path.join(state_dir, bundles[0], "meta.txt")
            self.assertEqual(stat.S_IMODE(os.stat(meta_path).st_mode), 0o600)
            with open(meta_path, "r", encoding="utf-8") as fh:
                meta = fh.read()
            self.assertIn("lisp_backtrace_status: skipped-passive", meta)
            self.assertIn("hang_class: cpu-spin", meta)
            summary_path = os.path.join(state_dir, bundles[0], "summary.txt")
            self.assertEqual(stat.S_IMODE(os.stat(summary_path).st_mode), 0o600)

    def test_collect_open_files_uses_lsof_exclude_txt(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            bundle_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "bundle"))
            lsof_res = mock.Mock(
                returncode=0,
                stdout=(
                    "COMMAND   PID USER FD TYPE DEVICE SIZE/OFF NODE NAME\n"
                    "Emacs   27007 u    cwd DIR  1,17   384      1    /tmp\n"
                    "Emacs   27007 u    3u  unix 0x1    0t0           /tmp/emacs501/server\n"
                ),
                stderr="",
            )
            with mock.patch.object(hd, "run_cmd", return_value=lsof_res) as mock_run:
                status = hd.collect_open_files(27007, bundle_dir, "Darwin")
            self.assertEqual(status, "ok")
            called_argv = mock_run.call_args[0][0]
            self.assertEqual(
                called_argv[1:], ["-n", "-P", "-a", "-d", "^txt", "-p", "27007"]
            )


class SummaryAndDemanglingTests(unittest.TestCase):
    def test_demangle_eln_symbol_and_shorten_image(self) -> None:
        self.assertEqual(
            hd.demangle_eln_symbol("F6f72672d76657273696f6e_org_version_0"),
            "org-version",
        )
        self.assertEqual(
            hd.demangle_eln_symbol(
                "F7365727665722d6576616c2d616e642d7072696e74_server_eval_and_print_0"
            ),
            "server-eval-and-print",
        )
        # Non-.eln C primitives and malformed hex stay untouched.
        self.assertEqual(hd.demangle_eln_symbol("Frecursive_edit"), "Frecursive_edit")
        self.assertEqual(hd.demangle_eln_symbol("Ffuncall"), "Ffuncall")
        self.assertEqual(hd.demangle_eln_symbol("Fdead_foo"), "Fdead_foo")
        self.assertEqual(hd.demangle_eln_symbol("F6f7_odd"), "F6f7_odd")

        self.assertEqual(
            hd.shorten_image_name("/opt/eln/org-load-d78d6273-a3b8cc20.eln"),
            "org-load.eln",
        )
        self.assertEqual(
            hd.shorten_image_name(
                "freefn-637269742d7370696e2d6e63_crit_spin_nc_0fhue9x.eln"
            ),
            "freefn.eln",
        )
        self.assertEqual(hd.shorten_image_name("/usr/lib/libc.so.6"), "libc.so.6")

    def test_macos_sample_parser_aggregation_recursion_ellipses_and_noise_filtering(
        self,
    ) -> None:
        binary_tail = "\n".join(
            f"       0x10{i:06x} - 0x10{i + 1:06x} +libfake{i}.dylib (0) /usr/lib/libfake{i}.dylib"
            for i in range(250)
        )
        sample_text = (
            "Analysis of sampling Emacs-arm64-11 (pid 44372) every 1 millisecond\n"
            "Call graph:\n"
            "    846 Thread_14421081   DispatchQueue_1: com.apple.main-thread  (serial)\n"
            "    + 846 start  (in dyld) + 6992  [0x1884314e4]\n"
            "    +   846 main  (in Emacs-arm64-11) + 8720  [0x104bdb85c]\n"
            "    +     846 Frecursive_edit  (in Emacs-arm64-11) + 416  [0x104bdcb8c]\n"
            "    +       846 command_loop_1  (in Emacs-arm64-11) + 848  [0x104bdd5e4]\n"
            "    +         846 internal_condition_case_1  (in Emacs-arm64-11) + 96  [0x104c708d8]\n"
            "    +           846 apply1  (in Emacs-arm64-11) + 48  [0x104c6c5bc]\n"
            "    +             846 Ffuncall  (in Emacs-arm64-11) + 432  [0x104c6dbd0]\n"
            "    +               846 funcall_subr  (in Emacs-arm64-11) + 104  [0x104c735b0]\n"
            "    +                 846 F7365727665722d70726f636573732d66696c746572_server_process_filter_0  (in server-0cc44189-d3ef10fc.eln) + 236  [0x11d499d8c]\n"
            "    +                   846 F7365727665722d6576616c2d616e642d7072696e74_server_eval_and_print_0  (in server-0cc44189-d3ef10fc.eln) + 684  [0x11d498f58]\n"
            "    +                     846 eval_sub  (in Emacs-arm64-11) + 1240  [0x104c6cd9c]\n"
            "    +                       846 eval_sub  (in Emacs-arm64-11) + 1752  [0x104c6cf9c]\n"
            "    +                         374 F6f72672d76657273696f6e_org_version_0  (in org-load-d78d6273-a3b8cc20.eln) + 696  [0x115b28afc]\n"
            "    +                         ! 374 F6c6f636174652d6c696272617279_locate_library_0  (in subr-13adf6a6-09c534f6.eln) + 148  [0x10829a160]\n"
            "    +                         !   374 Flocate_file_internal  (in Emacs-arm64-11) + 68  [0x104c9e3d4]\n"
            "    +                         !     250 __open  (in libsystem_kernel.dylib) + 8  [0x1887b9694]\n"
            "    +                         !     124 re_match_2_internal  (in Emacs-arm64-11) + 908,2572,...  [0x104c364bc,0x104c36b3c,...]\n"
            "    +                         363 F6f72672d76657273696f6e_org_version_0  (in org-load-d78d6273-a3b8cc20.eln) + 712  [0x115b28b0c]\n"
            "    +                         ! 363 F6f72672d76657273696f6e_org_version_0  (in org-load-d78d6273-a3b8cc20.eln) + 800  [0x115b28b64]\n"
            "    +                         !   363 F6c6f636174652d6c696272617279_locate_library_0  (in subr-13adf6a6-09c534f6.eln) + 200  [0x10829a194]\n"
            "    +                         !     363 __open  (in libsystem_kernel.dylib) + 8  [0x1887b9694]\n"
            "    +                         109 F6f72672d76657273696f6e_org_version_0  (in org-load-d78d6273-a3b8cc20.eln) + 900  [0x115b28bc8]\n"
            "    +                           109 garbage_collect  (in Emacs-arm64-11) + 120  [0x104c47a00]\n"
            "    +                             109 process_mark_stack  (in Emacs-arm64-11) + 0,1332,...  [0x104c47da0,0x104c482d4,...]\n"
            "    846 Thread_14421101\n"
            "    + 846 start_wqthread  (in libsystem_pthread.dylib) + 8  [0x1887f7c10]\n"
            "    +   846 __workq_kernreturn  (in libsystem_kernel.dylib) + 8  [0x1887ba9f0]\n"
            "    846 Thread_14421103: gmain\n"
            "      846 thread_start  (in libsystem_pthread.dylib) + 8  [0x1887f7c1c]\n"
            "        846 __select  (in libsystem_kernel.dylib) + 8  [0x1887c3e80]\n"
            "\n"
            "Sort by top of stack, same collapsed (when >= 5):\n"
            "        __select  (in libsystem_kernel.dylib)        846\n"
            "        __workq_kernreturn  (in libsystem_kernel.dylib)        846\n"
            "\n"
            "Binary Images:\n"
            f"{binary_tail}\n"
        )
        parsed = hd.parse_macos_sample(sample_text)
        self.assertEqual(parsed["total_samples"], 846)
        self.assertEqual(parsed["omitted_bg_threads"], 2)
        self.assertEqual(parsed["omitted_idle_threads"], 2)
        self.assertFalse(parsed["bytecode_hint"])

        eln_map = {(sym, img): cnt for sym, img, cnt in parsed["hot_eln"]}
        # Multi-callsite sum (374 + 363 + 109 = 846) WITHOUT double-counting recursion!
        self.assertEqual(eln_map[("org-version", "org-load.eln")], 846)
        self.assertEqual(eln_map[("locate-library", "subr.eln")], 737)
        self.assertIn(("server-eval-and-print", "server.eln"), eln_map)
        self.assertNotIn(("server-process-filter", "server.eln"), eln_map)

        # Boilerplate C dispatch frames excluded.
        c_syms = {sym for sym, _img, _cnt in parsed["hot_c"]}
        for noisy in (
            "start",
            "main",
            "Frecursive_edit",
            "command_loop_1",
            "Ffuncall",
            "funcall_subr",
            "apply1",
            "internal_condition_case_1",
        ):
            self.assertNotIn(noisy, c_syms)
        self.assertIn("Flocate_file_internal", c_syms)
        self.assertIn("garbage_collect", c_syms)

        # Leaves include collapsed `[0x...,...]` ellipsis frames and exclude bg threads.
        leaf_map = {sym: cnt for sym, _img, cnt in parsed["leaves"]}
        self.assertEqual(leaf_map["__open"], 613)
        self.assertEqual(leaf_map["re_match_2_internal"], 124)
        self.assertEqual(leaf_map["process_mark_stack"], 109)
        self.assertNotIn("__select", leaf_map)
        self.assertNotIn("__workq_kernreturn", leaf_map)

        meta_text = (
            "timestamp: 2026-12-24T09:12:25-08:00\n"
            "os: Darwin (26.7.3 / arm64)\n"
            "mode: passive\n"
            "reason: watchdog-cpu-spin\n"
            "cpu_pct: 98.4%\n"
            "pid: 44372\n"
            "rss_kb: 398950\n"
            "etime: 04:12:00\n"
            "socket: /tmp/emacs501/server\n"
            "lisp_backtrace_status: skipped-passive\n"
            "native_stack_status: ok:sample\n"
        )
        open_files_text = (
            "=== lsof -n -P -a -d ^txt -p 44372 (rc=0) ===\n"
            "COMMAND     PID USER FD TYPE DEVICE SIZE/OFF NODE NAME\n"
            "Emacs-arm 44372 user 3u unix 0x1    0t0           /tmp/emacs501/server\n"
            "Emacs-arm 44372 user 4  PIPE 0x2    16384         ->0x3\n"
            "Emacs-arm 44372 user 7u IPv4 0x4    0t0      TCP  127.0.0.1:5000->127.0.0.1:8080 (ESTABLISHED)\n"
        )
        summary = hd.build_bundle_summary(
            bundle_name="20261224-091225-44372-watchdog-cpu-spin",
            meta_text=meta_text,
            native_text=sample_text,
            open_files_text=open_files_text,
            lisp_text=None,
        )
        lines = summary.splitlines()
        self.assertLessEqual(len(lines), hd.SUMMARY_MAX_LINES)
        self.assertNotIn("Binary Images:", summary)
        self.assertNotIn("libfake0.dylib", summary)
        culprit = hd.extract_top_culprit_from_summary(summary)
        assert culprit is not None
        self.assertIn("org-version [org-load.eln]", culprit)
        self.assertIn("2 idle bg threads omitted", summary)
        self.assertIn("unix  /tmp/emacs501/server", summary)
        self.assertIn("PIPE  1 active pipes", summary)

    def test_macos_bytecode_only_sample_emits_hint(self) -> None:
        sample_text = (
            "Call graph:\n"
            "    500 Thread_100   DispatchQueue_1: com.apple.main-thread  (serial)\n"
            "    + 500 start  (in dyld) + 1  [0x1]\n"
            "    +   500 F7365727665722d6576616c2d616e642d7072696e74_server_eval_and_print_0  (in server-0cc44189-d3ef10fc.eln) + 10  [0x2]\n"
            "    +     480 exec_byte_code  (in Emacs-arm64-11) + 1640  [0x104cbffec]\n"
            "    +       480 re_match_2_internal  (in Emacs-arm64-11) + 100,200,...  [0x10,0x20,...]\n"
        )
        meta_text = "os: Darwin\npid: 100\nreason: manual-passive\nlisp_backtrace_status: skipped-passive\n"
        summary = hd.build_bundle_summary(
            bundle_name="20261224-091225-100-manual-passive",
            meta_text=meta_text,
            native_text=sample_text,
            open_files_text="",
            lisp_text=None,
        )
        self.assertIn("bytecode/interpreted loop", summary)
        self.assertIn("opt-in --lisp", summary)
        self.assertLessEqual(len(summary.splitlines()), hd.SUMMARY_MAX_LINES)

    def test_linux_eustack_gdb_and_ptrace_eperm_fixtures(self) -> None:
        proc_open_files = (
            "=== /proc/4242 snapshot ===\n"
            "--- /proc/4242/wchan ---\n"
            "do_sys_poll\n"
            "--- /proc/4242/status ---\n"
            "Name:\temacs\n"
            "State:\tS (sleeping)\n"
            "--- /proc/4242/fd/* ---\n"
            "fd 0 -> /dev/null\n"
            "fd 4 -> pipe:[12345]\n"
            "fd 5 -> /home/u/notes/inbox.org\n"
        )
        meta_linux = (
            "timestamp: 2026-12-24T09:12:25-08:00\n"
            "os: Linux (6.11 / x86_64)\n"
            "pid: 4242\n"
            "reason: watchdog-blocked-io\n"
            "lisp_backtrace_status: skipped-passive\n"
            "yama_ptrace_scope: 1\n"
        )

        # 1. eu-stack fixture
        eu_stack_text = (
            "kernel.yama.ptrace_scope = 0\n"
            "=== eu-stack (rc=0) ===\n"
            "PID 4242 - process\n"
            "TID 4243:\n"
            "#0  0x00007f0000000001 poll - libc.so.6\n"
            "TID 4242:\n"
            "#0  0x00007f0000000002 __open64 - libc.so.6\n"
            "#1  0x0000555555551111 openp + 0x40 - /usr/bin/emacs\n"
            "#2  0x00007f0011223344 F6f72672d76657273696f6e_org_version_0 - /home/u/.emacs.d/eln/org-load-d78d6273-a3b8cc20.eln\n"
        )
        s_eu = hd.build_bundle_summary(
            bundle_name="20261224-091225-4242-watchdog-blocked-io",
            meta_text=meta_linux,
            native_text=eu_stack_text,
            open_files_text=proc_open_files,
            lisp_text=None,
        )
        self.assertIn("org-version [org-load.eln]", s_eu)
        self.assertIn("wchan=do_sys_poll", s_eu)
        self.assertIn("State=S (sleeping)", s_eu)
        self.assertIn("1 bg threads omitted", s_eu)
        self.assertLessEqual(len(s_eu.splitlines()), hd.SUMMARY_MAX_LINES)

        # 2. gdb fixture (with wrapped continuation line)
        gdb_text = (
            "=== gdb (rc=0) ===\n"
            'Thread 2 (Thread 0x7f1111 (LWP 4243) "gmain"):\n'
            "#0  0x00007f0000000001 in __GI___poll () from /lib64/libc.so.6\n"
            'Thread 1 (Thread 0x7f0000 (LWP 4242) "emacs"):\n'
            "#0  0x0000555555551111 in garbage_collect () at alloc.c:6000\n"
            "#1  0x00007f0011223344 in F637269742d7370696e_crit_spin_0 ()\n"
            "    from /home/u/.emacs.d/eln/my-pkg-12345678-abcdef12.eln\n"
        )
        s_gdb = hd.build_bundle_summary(
            bundle_name="20261224-091225-4242-manual-passive",
            meta_text=meta_linux,
            native_text=gdb_text,
            open_files_text=proc_open_files,
            lisp_text=None,
        )
        self.assertIn("crit-spin [my-pkg.eln]", s_gdb)
        self.assertIn("garbage_collect [alloc.c]", s_gdb)

        # 3. yama.ptrace_scope=1 EPERM fixture
        eperm_text = (
            "kernel.yama.ptrace_scope = 1\n"
            "=== eu-stack (rc=1) ===\n"
            "--- stderr ---\n"
            "eu-stack: dwfl_linux_proc_attach pid 4242: Operation not permitted\n"
            "=== /proc/4242/stack (best-effort) ===\n"
            "<error: Permission denied>\n"
        )
        s_eperm = hd.build_bundle_summary(
            bundle_name="20261224-091225-4242-watchdog-blocked-io",
            meta_text=meta_linux,
            native_text=eperm_text,
            open_files_text=proc_open_files,
            lisp_text=None,
        )
        self.assertIn("kernel.yama.ptrace_scope=1", s_eperm)
        self.assertIn("EPERM", s_eperm)
        self.assertIn("wchan=do_sys_poll", s_eperm)
        culprit = hd.extract_top_culprit_from_summary(s_eperm)
        assert culprit is not None
        self.assertIn("ptrace blocked", culprit)
        self.assertIn("do_sys_poll", culprit)

    def test_lisp_dump_excerpt_and_55_line_hard_cap(self) -> None:
        meta_text = "os: Darwin\npid: 100\nreason: manual-lisp\nlisp_backtrace_status: ok\n"
        frames = "\n".join(f"    {i:3d}: (fn-{i} " + ("x" * 200) + ")" for i in range(1, 30))
        msgs = "\n".join(f"Message line {i}" for i in range(1, 20))
        lisp_text = (
            "=== Emacs Lisp Hang Diagnostics ===\n"
            'current-buffer: "inbox.org"\n'
            "major-mode: org-mode\n"
            "this-command: org-agenda\n"
            "last-command: org-agenda\n"
            "gc: gcs-done=412 gc-elapsed=8.3000s\n"
            "timer-event-last: fn=org-mem-updater--run repeat=nil idle=1.0 triggered=nil\n"
            "timer-event-last-1: fn=savehist-autosave repeat=300 idle=nil triggered=nil\n"
            "timer-event-last-2: nil\n"
            "\n"
            "=== Lisp Backtrace (mapbacktrace) ===\n"
            f"{frames}\n"
            "\n"
            "=== *Messages* Tail ===\n"
            f"{msgs}\n"
        )
        summary = hd.build_bundle_summary(
            bundle_name="20261224-091225-100-manual-lisp",
            meta_text=meta_text,
            native_text="",
            open_files_text="",
            lisp_text=lisp_text,
        )
        lines = summary.splitlines()
        self.assertLessEqual(len(lines), hd.SUMMARY_MAX_LINES)
        self.assertIn('Buffer: "inbox.org" (org-mode)', summary)
        self.assertIn("Recent timers: last=org-mem-updater--run, -1=savehist-autosave, -2=nil", summary)
        self.assertIn("Message line 19", summary)
        self.assertNotIn("Message line 14", summary)
        # Frames capped to 8 and truncated <= 120 chars.
        self.assertIn("1: (fn-1", summary)
        self.assertIn("8: (fn-8", summary)
        self.assertNotIn("9: (fn-9", summary)
        for ln in lines:
            if "(fn-" in ln:
                self.assertLessEqual(len(ln.strip()), 120)


class StatusInspectAndSilenceTests(unittest.TestCase):
    def _make_bundle(
        self,
        state_dir: str,
        name: str,
        *,
        pid: int,
        reason: str,
        culprit: str = "org-version [org-load.eln]",
        write_summary: bool = True,
        native_text: str = "",
    ) -> str:
        bdir = hd.ensure_secure_dir(os.path.join(state_dir, name))
        hd.write_secure_file(
            os.path.join(bdir, "meta.txt"),
            (
                "timestamp: 2026-12-24T09:12:25-08:00\n"
                "os: Darwin (26.7.3 / arm64)\n"
                f"pid: {pid}\n"
                f"reason: {reason}\n"
                "lisp_backtrace_status: skipped-passive\n"
                "native_stack_status: ok:sample\n"
            ),
        )
        if native_text:
            hd.write_secure_file(os.path.join(bdir, "native-stack.txt"), native_text)
        if write_summary:
            hd.write_secure_file(
                os.path.join(bdir, "summary.txt"),
                f"Bundle: {name}\nTop culprit: {culprit}\n",
            )
        return bdir

    def test_status_state_machine_matrix_and_o1_bundle_reading(self) -> None:
        clk = FakeClock(wall=1_798_135_000.0)
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "emacs-hangs"))
            diag_dir = os.path.join(tmpdir, "DiagnosticReports")
            os.makedirs(diag_dir)
            recent_ips = os.path.join(diag_dir, "Emacs-arm64-11-2026-12-23-101010.ips")
            old_ips = os.path.join(diag_dir, "Emacs-arm64-11-2026-11-01-101010.ips")
            with open(recent_ips, "w", encoding="utf-8") as fh:
                fh.write("{}\n")
            with open(old_ips, "w", encoding="utf-8") as fh:
                fh.write("{}\n")
            os.utime(recent_ips, (clk.wall_now - 3600, clk.wall_now - 3600))
            os.utime(old_ips, (clk.wall_now - 10 * 86400, clk.wall_now - 10 * 86400))

            self._make_bundle(
                state_dir,
                "20261224-091225-27007-watchdog-cpu-spin",
                pid=27007,
                reason="watchdog-cpu-spin",
                culprit="org-version [org-load.eln]",
            )
            self._make_bundle(
                state_dir,
                "20261223-080000-11111-manual-passive",
                pid=11111,
                reason="manual-passive",
                culprit="garbage_collect [Emacs]",
            )

            target = hd.TargetEmacs(
                pid=27007, socket_path="/tmp/emacs501/server", args="Emacs --bg-daemon"
            )
            ns = hd.build_parser().parse_args(["--status", "--state-dir", state_dir])

            # 1. RESPONSIVE + current vs older + crash report + O(1) summary reading
            out_buf = io.StringIO()
            real_collect_crash = hd.collect_crash_indicator
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=target))
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "read_process_details",
                        return_value={"rss_kb": "204800", "etime": "02:10:00"},
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "probe_emacs_socket_with_latency",
                        return_value=(hd.ProbeOutcome.HEALTHY, 14),
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "collect_watchdog_status",
                        return_value=(
                            "loaded (waiting) | lock=free | cooldown=clear",
                            "~/Library/Logs/emacs-hang-watchdog.log",
                            ["2026-12-24T09:12:25 captured pid=27007"],
                        ),
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "collect_crash_indicator",
                        side_effect=lambda now, sys_name: real_collect_crash(
                            now, sys_name, macos_diag_dir=diag_dir
                        ),
                    )
                )
                mock_parse_sample = stack.enter_context(
                    mock.patch.object(hd, "parse_macos_sample")
                )
                with contextlib.redirect_stdout(out_buf):
                    rc = hd.run_status(ns, system_name="Darwin", clock=clk.as_clock())

            self.assertEqual(rc, 0)
            mock_parse_sample.assert_not_called()
            text = out_buf.getvalue()
            self.assertLessEqual(len(text.splitlines()), hd.STATUS_MAX_LINES)
            self.assertIn("RESPONSIVE (14ms)", text)
            self.assertIn("RSS 200 MiB", text)
            self.assertIn("| current | watchdog-cpu-spin | org-version [org-load.eln]", text)
            self.assertIn("| older | manual-passive | garbage_collect [Emacs]", text)
            self.assertIn("Emacs-arm64-11-2026-12-23-101010.ips", text)
            self.assertNotIn("2026-11-01", text)

            # 2. UNRESPONSIVE (LIVE HANG)
            out_hang = io.StringIO()
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=target))
                stack.enter_context(
                    mock.patch.object(hd, "read_process_details", return_value={})
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "probe_emacs_socket_with_latency",
                        return_value=(hd.ProbeOutcome.TIMEOUT, 3001),
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "collect_watchdog_status",
                        return_value=("loaded | lock=free | cooldown=clear", "log", []),
                    )
                )
                stack.enter_context(
                    mock.patch.object(hd, "collect_crash_indicator", return_value=[])
                )
                with contextlib.redirect_stdout(out_hang):
                    rc = hd.run_status(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertIn("UNRESPONSIVE (timed out >3s - LIVE HANG)", out_hang.getvalue())

            # 3. NOT RUNNING with stale socket flagged
            out_stale = io.StringIO()
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=None))
                stack.enter_context(
                    mock.patch.object(
                        hd, "_find_stale_socket", return_value="/tmp/emacs501/server"
                    )
                )
                stack.enter_context(
                    mock.patch.object(
                        hd,
                        "collect_watchdog_status",
                        return_value=("loaded | lock=free | cooldown=clear", "log", []),
                    )
                )
                stack.enter_context(
                    mock.patch.object(hd, "collect_crash_indicator", return_value=[])
                )
                with contextlib.redirect_stdout(out_stale):
                    rc = hd.run_status(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertIn("NOT RUNNING (stale socket present)", out_stale.getvalue())
            self.assertIn("/tmp/emacs501/server (stale - no live owner)", out_stale.getvalue())

    def test_linux_crash_indicator_surfaces_systemd_and_coredumpctl(self) -> None:
        sd_res = mock.Mock(
            returncode=0,
            stdout=(
                "Result=core-dump\n"
                "ExecMainStatus=11\n"
                "ActiveEnterTimestamp=Thu 2026-12-24 08:00:00 PST\n"
            ),
            stderr="",
        )
        cd_res = mock.Mock(
            returncode=0,
            stdout=(
                "TIME PID UID GID SIG COREFILE EXE\n"
                "Thu 2026-12-24 07:59:58 PST 999 1000 1000 SIGSEGV present /usr/bin/emacs\n"
            ),
            stderr="",
        )
        with contextlib.ExitStack() as stack:
            stack.enter_context(
                mock.patch.object(
                    hd.shutil,
                    "which",
                    side_effect=lambda name: f"/usr/bin/{name}" if name in ("systemctl", "coredumpctl") else None,
                )
            )
            stack.enter_context(
                mock.patch.object(hd, "run_cmd", side_effect=[sd_res, cd_res])
            )
            lines = hd.collect_crash_indicator(1_798_135_000.0, "Linux")
        self.assertEqual(len(lines), 2)
        self.assertIn("Result=core-dump", lines[0])
        self.assertIn("ExecMainStatus=11", lines[0])
        self.assertIn("SIGSEGV", lines[1])

    def test_inspect_reads_summary_and_synthesizes_readonly_when_missing(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "emacs-hangs"))
            self._make_bundle(
                state_dir,
                "20261224-091225-27007-watchdog-cpu-spin",
                pid=27007,
                reason="watchdog-cpu-spin",
                culprit="org-version [org-load.eln]",
                write_summary=True,
            )
            raw_sample = (
                "Call graph:\n"
                "    100 Thread_1   DispatchQueue_1: com.apple.main-thread  (serial)\n"
                "    + 100 F666f6f2d626172_foo_bar_0  (in foo-12345678-abcdef12.eln) + 8  [0x1]\n"
            )
            no_summary_dir = self._make_bundle(
                state_dir,
                "20261223-080000-11111-legacy-manual",
                pid=11111,
                reason="legacy-manual",
                write_summary=False,
                native_text=raw_sample,
            )

            # 1. Default `--inspect` resolves latest and prints pre-computed summary.txt.
            ns_latest = hd.build_parser().parse_args(["--inspect", "--state-dir", state_dir])
            self.assertEqual(ns_latest.inspect, "latest")
            buf = io.StringIO()
            with contextlib.redirect_stdout(buf):
                rc = hd.run_inspect(ns_latest)
            self.assertEqual(rc, 0)
            self.assertIn("Top culprit: org-version [org-load.eln]", buf.getvalue())

            # 2. Unambiguous suffix synthesizes on the fly WITHOUT writing summary.txt!
            ns_legacy = hd.build_parser().parse_args(
                ["--inspect", "legacy-manual", "--state-dir", state_dir]
            )
            buf2 = io.StringIO()
            with contextlib.redirect_stdout(buf2):
                rc2 = hd.run_inspect(ns_legacy)
            self.assertEqual(rc2, 0)
            self.assertIn("foo-bar [foo.eln]", buf2.getvalue())
            self.assertFalse(os.path.exists(os.path.join(no_summary_dir, "summary.txt")))

    def test_watchdog_is_completely_silent_on_healthy_locked_and_cooldown_ticks(
        self,
    ) -> None:
        clk = FakeClock()
        target = hd.TargetEmacs(
            pid=27007, socket_path="/tmp/emacs501/server", args="Emacs --bg-daemon"
        )
        with tempfile.TemporaryDirectory() as tmpdir:
            state_dir = hd.ensure_secure_dir(os.path.join(tmpdir, "emacs-hangs"))
            ns = hd.build_parser().parse_args(
                ["--watchdog", "--state-dir", state_dir, "--no-notify"]
            )

            # Healthy tick -> zero stdout, zero stderr.
            out, err = io.StringIO(), io.StringIO()
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "is_screen_locked", return_value=False))
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=target))
                stack.enter_context(
                    mock.patch.object(
                        hd, "probe_emacs_socket", return_value=hd.ProbeOutcome.HEALTHY
                    )
                )
                with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                    rc = hd.run_watchdog(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), "")
            self.assertEqual(err.getvalue(), "")

            # Screen locked tick -> zero stdout, zero stderr.
            out, err = io.StringIO(), io.StringIO()
            with mock.patch.object(hd, "is_screen_locked", return_value=True):
                with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                    rc = hd.run_watchdog(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), "")
            self.assertEqual(err.getvalue(), "")

            # Cooldown active tick -> zero stdout, zero stderr.
            hd.save_cooldown_entry(state_dir, 27007, clk.wall_now)
            out, err = io.StringIO(), io.StringIO()
            with contextlib.ExitStack() as stack:
                stack.enter_context(mock.patch.object(hd, "is_screen_locked", return_value=False))
                stack.enter_context(mock.patch.object(hd, "discover_target", return_value=target))
                with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                    rc = hd.run_watchdog(ns, system_name="Darwin", clock=clk.as_clock())
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), "")
            self.assertEqual(err.getvalue(), "")

    def test_help_tags_readonly_and_sigusr2_without_extra_flags(self) -> None:
        help_text = hd.build_parser().format_help()
        self.assertIn("--status", help_text)
        self.assertIn("--inspect", help_text)
        self.assertIn("[read-only]", help_text)
        self.assertIn("[sends SIGUSR2]", help_text)
        self.assertNotIn("--json", help_text)
        self.assertNotIn("--list", help_text)
        self.assertNotIn("--tail-log", help_text)


if __name__ == "__main__":
    unittest.main()
