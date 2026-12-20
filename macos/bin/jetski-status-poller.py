#!/usr/bin/python3
"""Poll local and Cloudtop jetski-cli session states into a local JSON cache.

Writes `~/.cache/jetski-sessions.json` so `rofi-workspace-list.py` (`mod+/`)
can display accurate active/waiting/resting indicators without ever running
blocking SSH or SQLite/lsof queries on the interactive popup hot path.

Remote polling uses the exact safety pattern from `cloudtop-status.30s.sh`:
  - Skips SSH while the macOS screen is locked.
  - Checks `ssh -O check` first so it never spawns new SSH/FIDO2 prompts.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import signal
import sqlite3
import subprocess
import sys
import tempfile
import time

SSH_BIN = "/usr/local/bin/ssh"
IOREG_BIN = "/usr/sbin/ioreg"
LSOF_BIN = "/usr/sbin/lsof"
PS_BIN = "/bin/ps"

DEFAULT_POLL_INTERVAL = 5.0
DEFAULT_CACHE_PATH = os.path.join(
    os.path.expanduser(os.environ.get("XDG_CACHE_HOME", "~/.cache")),
    "jetski-sessions.json",
)
CLOUDTOP_ENV_PATH = os.path.expanduser("~/.config/dotfiles-local/cloudtop.env")
LOCAL_JETSKI_DIR = os.path.expanduser("~/.gemini/jetski")

# CortexStepStatus proto enum values for active/waiting steps in conversations/<id>.db.
ACTIVE_STEP_STATUSES = (1, 2, 8, 11)  # PENDING, RUNNING, GENERATING, QUEUED
WAITING_STEP_STATUSES = (9,)  # WAITING (approval / question)
RUNNING_CASCADE_STATUSES = (
    "CASCADE_RUN_STATUS_RUNNING",
    "CASCADE_RUN_STATUS_BUSY",
    "CASCADE_RUN_STATUS_CANCELING",
)

STATE_PRIORITY = {
    "none": 0,
    "resting": 1,
    "waiting": 2,
    "active": 3,
}

# Remote Python snippet run via `ssh <host> /usr/bin/python3 -` over ControlMaster.
# Keeps all logic self-contained so zero helper files are needed on the remote host.
REMOTE_PROBE_SCRIPT = r"""
import glob
import json
import os
import shutil
import sqlite3
import subprocess

ACTIVE_STEPS = (1, 2, 8, 11)
WAITING_STEPS = (9,)
RUNNING_CASCADES = (
    "CASCADE_RUN_STATUS_RUNNING",
    "CASCADE_RUN_STATUS_BUSY",
    "CASCADE_RUN_STATUS_CANCELING",
)
PRIORITY = {"none": 0, "resting": 1, "waiting": 2, "active": 3}


def find_shpool_bin():
    if os.access("/usr/bin/shpool", os.X_OK):
        return "/usr/bin/shpool"
    return shutil.which("shpool")


def is_jetski_args(args):
    tokens = args.split()
    if not tokens:
        return False
    exe = os.path.basename(tokens[0])
    if exe in ("jetski", "jetski-cli"):
        return True
    if "--app_data_dir=jetski" in tokens:
        return True
    if len(tokens) >= 2 and "--app_data_dir" in tokens:
        idx = tokens.index("--app_data_dir")
        if idx + 1 < len(tokens) and tokens[idx + 1] == "jetski":
            return True
    return False


def open_sqlite_ro(path):
    try:
        return sqlite3.connect(f"file:{path}?mode=ro", uri=True, timeout=0.5)
    except sqlite3.OperationalError:
        return sqlite3.connect(f"file:{path}?immutable=1", uri=True, timeout=0.5)


def classify_conversation(jetski_dir, conv_id, summary_conn):
    conv_db = os.path.join(jetski_dir, "conversations", f"{conv_id}.db")
    step_state = None
    if os.path.exists(conv_db):
        try:
            conn = open_sqlite_ro(conv_db)
            try:
                if conn.execute(
                    "SELECT 1 FROM steps WHERE status IN (9) LIMIT 1"
                ).fetchone():
                    return "waiting"
                if conn.execute(
                    "SELECT 1 FROM steps WHERE status IN (1, 2, 8, 11) LIMIT 1"
                ).fetchone():
                    step_state = "active"
            finally:
                conn.close()
        except sqlite3.Error:
            pass

    if step_state == "active":
        return "active"

    if summary_conn is not None:
        try:
            row = summary_conn.execute(
                "SELECT status, not_fully_idle FROM conversation_summaries WHERE conversation_id = ?",
                (conv_id,),
            ).fetchone()
            if row is not None:
                status, not_fully_idle = row[0] or "", bool(row[1])
                if status in RUNNING_CASCADES or not_fully_idle:
                    return "active"
            child_row = summary_conn.execute(
                "SELECT 1 FROM conversation_summaries "
                "WHERE parent_conversation_id = ? "
                "AND (status IN (?, ?, ?) OR not_fully_idle = 1) LIMIT 1",
                (conv_id, *RUNNING_CASCADES),
            ).fetchone()
            if child_row is not None:
                return "active"
        except sqlite3.Error:
            pass

    return "resting"


def main():
    shpool_bin = find_shpool_bin()
    if not shpool_bin:
        print(json.dumps({"sessions": {}}))
        return

    shpool_out = subprocess.check_output([shpool_bin, "list", "--json"], text=True)
    sessions = json.loads(shpool_out).get("sessions", [])

    ps_out = subprocess.check_output(["ps", "-eo", "pid=,ppid=,args="], text=True)
    procs = {}
    children = {}
    for line in ps_out.splitlines():
        parts = line.split(None, 2)
        if len(parts) < 3:
            continue
        try:
            pid, ppid = int(parts[0]), int(parts[1])
        except ValueError:
            continue
        procs[pid] = parts[2]
        children.setdefault(ppid, []).append(pid)

    jetski_dir = os.path.realpath(os.path.expanduser("~/.gemini/jetski"))
    presence_dir = os.path.join(jetski_dir, "presence")
    summary_path = os.path.join(jetski_dir, "conversation_summaries.db")
    summary_conn = None
    if os.path.exists(summary_path):
        try:
            summary_conn = open_sqlite_ro(summary_path)
        except sqlite3.Error:
            summary_conn = None

    results = {}
    try:
        for sess in sessions:
            name = sess.get("name")
            shell_pid = sess.get("shell_pid")
            if not name or not isinstance(shell_pid, int):
                continue

            desc = []
            stack = [shell_pid]
            seen = set()
            while stack:
                cur = stack.pop()
                if cur in seen:
                    continue
                seen.add(cur)
                for ch in children.get(cur, []):
                    desc.append(ch)
                    stack.append(ch)

            jetski_pids = [p for p in desc if is_jetski_args(procs.get(p, ""))]
            if not jetski_pids:
                results[name] = {"state": "none", "count": 0}
                continue

            best = "resting"
            for jpid in jetski_pids:
                conv_ids = []
                for fd_path in glob.glob(f"/proc/{jpid}/fd/*"):
                    try:
                        target = os.readlink(fd_path)
                    except OSError:
                        continue
                    if target.startswith(presence_dir + os.sep) and target.endswith(".lock"):
                        conv_ids.append(os.path.basename(target)[:-5])
                for cid in conv_ids:
                    st = classify_conversation(jetski_dir, cid, summary_conn)
                    if PRIORITY[st] > PRIORITY[best]:
                        best = st
            results[name] = {"state": best, "count": len(jetski_pids)}
    finally:
        if summary_conn is not None:
            summary_conn.close()

    print(json.dumps({"sessions": results}))


if __name__ == "__main__":
    main()
"""


def load_cloudtop_host(env_path: str = CLOUDTOP_ENV_PATH) -> str:
    """Resolve CLOUDTOP_HOST from environment or dotfiles-local cloudtop.env."""
    env_host = os.environ.get("CLOUDTOP_HOST", "").strip()
    if env_host:
        return env_host
    if not env_path or not os.path.isfile(env_path):
        return ""
    try:
        with open(env_path, "r", encoding="utf-8", errors="replace") as f:
            for raw in f:
                line = raw.strip()
                if not line or line.startswith("#") or "=" not in line:
                    continue
                if line.startswith("export "):
                    line = line[len("export "):].strip()
                key, val = line.split("=", 1)
                key = key.strip()
                val = val.strip().strip("'\"")
                if key == "CLOUDTOP_HOST" and val:
                    return val
    except OSError:
        return ""
    return ""


def screen_is_locked() -> bool:
    """Return True when the macOS login session screen is locked."""
    try:
        res = subprocess.run(
            [IOREG_BIN, "-n", "Root", "-d1"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=1.5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return False
    return bool(re.search(r'"CGSSessionScreenIsLocked"\s*=\s*Yes', res.stdout))


def is_jetski_process(comm: str, args: str) -> bool:
    """Return True if a local process entry represents a jetski-cli process."""
    comm_base = os.path.basename(comm.strip())
    if comm_base in ("jetski", "jetski-cli"):
        return True
    tokens = args.split()
    if not tokens:
        return False
    exe_base = os.path.basename(tokens[0])
    if exe_base in ("jetski", "jetski-cli"):
        return True
    if "--app_data_dir=jetski" in tokens:
        return True
    if len(tokens) >= 2 and "--app_data_dir" in tokens:
        idx = tokens.index("--app_data_dir")
        if idx + 1 < len(tokens) and tokens[idx + 1] == "jetski":
            return True
    return False


def extract_jetski_pids_from_ps(ps_output: str) -> list[int]:
    """Parse `ps -axo pid=,comm=,args=` output and return local jetski PIDs."""
    pids: list[int] = []
    for line in ps_output.splitlines():
        parts = line.split(None, 2)
        if len(parts) < 3:
            continue
        pid_str, comm, args = parts
        try:
            pid = int(pid_str)
        except ValueError:
            continue
        if is_jetski_process(comm, args):
            pids.append(pid)
    return pids


def parse_lsof_presence_locks(lsof_output: str, presence_dir: str) -> dict[int, list[str]]:
    """Map PID -> list of open conversation IDs from `lsof -Fn` output."""
    real_presence = os.path.realpath(presence_dir)
    prefix = real_presence + os.sep
    alt_prefix = os.path.abspath(presence_dir) + os.sep

    pid_convs: dict[int, list[str]] = {}
    current_pid: int | None = None
    for line in lsof_output.splitlines():
        if not line:
            continue
        tag, val = line[0], line[1:]
        if tag == "p":
            try:
                current_pid = int(val)
            except ValueError:
                current_pid = None
        elif tag == "n" and current_pid is not None:
            if (val.startswith(prefix) or val.startswith(alt_prefix)) and val.endswith(".lock"):
                conv_id = os.path.basename(val)[:-5]
                if conv_id:
                    pid_convs.setdefault(current_pid, [])
                    if conv_id not in pid_convs[current_pid]:
                        pid_convs[current_pid].append(conv_id)
    return pid_convs


def open_sqlite_ro(path: str) -> sqlite3.Connection:
    """Open a SQLite database read-only, seeing live WAL frames when available."""
    try:
        return sqlite3.connect(f"file:{path}?mode=ro", uri=True, timeout=0.5)
    except sqlite3.OperationalError:
        return sqlite3.connect(f"file:{path}?immutable=1", uri=True, timeout=0.5)


def classify_conversation_state(
    jetski_dir: str,
    conv_id: str,
    summary_conn: sqlite3.Connection | None,
) -> str:
    """Classify an open conversation as 'waiting', 'active', or 'resting'."""
    conv_db = os.path.join(jetski_dir, "conversations", f"{conv_id}.db")
    step_state: str | None = None
    if os.path.exists(conv_db):
        try:
            conn = open_sqlite_ro(conv_db)
            try:
                if conn.execute(
                    "SELECT 1 FROM steps WHERE status IN (9) LIMIT 1"
                ).fetchone():
                    return "waiting"
                if conn.execute(
                    "SELECT 1 FROM steps WHERE status IN (1, 2, 8, 11) LIMIT 1"
                ).fetchone():
                    step_state = "active"
            finally:
                conn.close()
        except sqlite3.Error:
            pass

    if step_state == "active":
        return "active"

    if summary_conn is not None:
        try:
            row = summary_conn.execute(
                "SELECT status, not_fully_idle FROM conversation_summaries WHERE conversation_id = ?",
                (conv_id,),
            ).fetchone()
            if row is not None:
                status, not_fully_idle = row[0] or "", bool(row[1])
                if status in RUNNING_CASCADE_STATUSES or not_fully_idle:
                    return "active"
            child_row = summary_conn.execute(
                "SELECT 1 FROM conversation_summaries "
                "WHERE parent_conversation_id = ? "
                "AND (status IN (?, ?, ?) OR not_fully_idle = 1) LIMIT 1",
                (conv_id, *RUNNING_CASCADE_STATUSES),
            ).fetchone()
            if child_row is not None:
                return "active"
        except sqlite3.Error:
            pass

    return "resting"


def probe_local_jetski(jetski_dir: str = LOCAL_JETSKI_DIR) -> dict[str, dict[str, object]]:
    """Return {str(pid): {"state": ..., "conversation_ids": [...]}} for local jetski PIDs."""
    try:
        ps_res = subprocess.run(
            [PS_BIN, "-axo", "pid=,comm=,args="],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=1.5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return {}

    pids = extract_jetski_pids_from_ps(ps_res.stdout)
    if not pids:
        return {}

    pid_arg = ",".join(str(p) for p in pids)
    presence_dir = os.path.join(jetski_dir, "presence")
    pid_convs: dict[int, list[str]] = {}
    try:
        lsof_res = subprocess.run(
            [LSOF_BIN, "-p", pid_arg, "-Fn"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=2.0,
            check=False,
        )
        pid_convs = parse_lsof_presence_locks(lsof_res.stdout, presence_dir)
    except (OSError, subprocess.SubprocessError):
        pid_convs = {}

    summary_path = os.path.join(jetski_dir, "conversation_summaries.db")
    summary_conn: sqlite3.Connection | None = None
    if os.path.exists(summary_path):
        try:
            summary_conn = open_sqlite_ro(summary_path)
        except sqlite3.Error:
            summary_conn = None

    results: dict[str, dict[str, object]] = {}
    try:
        for pid in pids:
            conv_ids = pid_convs.get(pid, [])
            best = "resting"
            for cid in conv_ids:
                st = classify_conversation_state(jetski_dir, cid, summary_conn)
                if STATE_PRIORITY[st] > STATE_PRIORITY[best]:
                    best = st
            results[str(pid)] = {
                "state": best,
                "conversation_ids": conv_ids,
            }
    finally:
        if summary_conn is not None:
            summary_conn.close()

    return results


def control_master_active(host: str) -> bool:
    """Return True if an SSH ControlMaster socket is already active for `host`."""
    try:
        res = subprocess.run(
            [SSH_BIN, "-O", "check", host],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=1.5,
            check=False,
        )
        return res.returncode == 0
    except (OSError, subprocess.SubprocessError):
        return False


def probe_remote_jetski(host: str) -> tuple[bool, dict[str, dict[str, object]]]:
    """Query Cloudtop shpool + jetski status over an existing ControlMaster.

    Returns `(remote_ok, sessions_dict)`. Never spawns a new SSH auth prompt.
    """
    if not host or not control_master_active(host):
        return False, {}

    try:
        res = subprocess.run(
            [
                SSH_BIN,
                "-o",
                "BatchMode=yes",
                "-o",
                "ConnectTimeout=2",
                "-o",
                "ServerAliveInterval=2",
                "-o",
                "ServerAliveCountMax=1",
                host,
                "/usr/bin/python3",
                "-",
            ],
            input=REMOTE_PROBE_SCRIPT,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=3.5,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return False, {}

    if res.returncode != 0 or not res.stdout.strip():
        return False, {}

    try:
        payload = json.loads(res.stdout)
    except json.JSONDecodeError:
        return False, {}

    sessions = payload.get("sessions")
    if not isinstance(sessions, dict):
        return False, {}
    return True, sessions


def write_cache_atomic(cache_path: str, data: dict[str, object]) -> None:
    """Atomically write JSON cache data to `cache_path`."""
    cache_dir = os.path.dirname(os.path.abspath(cache_path))
    os.makedirs(cache_dir, exist_ok=True)
    fd, tmp_path = tempfile.mkstemp(prefix=".jetski-sessions.", suffix=".tmp", dir=cache_dir)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(data, f, separators=(",", ":"), sort_keys=True)
            f.write("\n")
        os.replace(tmp_path, cache_path)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise


def poll_once(cache_path: str, host: str, debug: bool = False) -> dict[str, object]:
    """Run one poll cycle across local and remote sessions and update cache."""
    now = time.time()
    local_sessions = probe_local_jetski()
    remote_ok, remote_sessions = probe_remote_jetski(host)

    payload: dict[str, object] = {
        "updated_at": round(now, 3),
        "remote_ok": remote_ok,
        "remote_updated_at": round(now, 3) if remote_ok else 0.0,
        "remote": remote_sessions,
        "local": local_sessions,
    }
    write_cache_atomic(cache_path, payload)
    if debug:
        sys.stderr.write(
            f"[jetski-status-poller] remote_ok={remote_ok} "
            f"remote={len(remote_sessions)} local={len(local_sessions)}\n"
        )
    return payload


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Poll local & remote jetski-cli session status.")
    parser.add_argument("--once", action="store_true", help="Poll once and exit.")
    parser.add_argument(
        "--interval",
        type=float,
        default=DEFAULT_POLL_INTERVAL,
        help="Polling interval in seconds (default: %(default)s).",
    )
    parser.add_argument(
        "--cache",
        default=DEFAULT_CACHE_PATH,
        help="Output JSON cache path (default: %(default)s).",
    )
    parser.add_argument("--debug", action="store_true", help="Log poll summaries to stderr.")
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    host = load_cloudtop_host()

    if args.once:
        poll_once(args.cache, host, debug=args.debug)
        return 0

    running = True

    def _stop(_signum, _frame):
        nonlocal running
        running = False

    signal.signal(signal.SIGTERM, _stop)
    signal.signal(signal.SIGINT, _stop)

    interval = max(1.0, args.interval)
    while running:
        if not screen_is_locked():
            host = host or load_cloudtop_host()
            try:
                poll_once(args.cache, host, debug=args.debug)
            except Exception as exc:
                if args.debug:
                    sys.stderr.write(f"[jetski-status-poller] error: {exc}\n")
        # Sleep in small increments so SIGTERM exits promptly
        deadline = time.monotonic() + interval
        while running and time.monotonic() < deadline:
            time.sleep(min(0.5, max(0.0, deadline - time.monotonic())))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
