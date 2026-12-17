#!/usr/bin/python3
"""Local TCP notification listener for Cloudtop -> gMac reverse SSH tunnel.

Listens on 127.0.0.1:${NOTIFICATION_PORT:-46441} (matching Linux notify-over-ssh.sh
and Doom Emacs alert-define-style 'notify-over-ssh') and displays incoming UTF-8
messages as native macOS notifications via osascript.

Uses only macOS built-in /usr/bin/python3 and /usr/bin/osascript (zero Santa risk).
"""

import datetime
import os
import signal
import socket
import subprocess
import sys

HOST = "127.0.0.1"
PORT = int(os.environ.get("NOTIFICATION_PORT", "46441"))
DEFAULT_TITLE = os.environ.get("NOTIFICATION_TITLE", "Remote Alert")
SOUND_NAME = os.environ.get("NOTIFICATION_SOUND", "default")
MAX_BYTES = 65536


def log(msg: str) -> None:
    ts = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    sys.stdout.write(f"[{ts}] {msg}\n")
    sys.stdout.flush()


def notify(message: str, title: str = DEFAULT_TITLE) -> None:
    clean = message.strip()
    if not clean:
        return
    # Collapse excess newlines so macOS notification banner remains readable
    body = " | ".join(line.strip() for line in clean.splitlines() if line.strip())
    script = (
        "on run argv\n"
        '  display notification (item 1 of argv) with title (item 2 of argv) sound name (item 3 of argv)\n'
        "end run\n"
    )
    res = subprocess.run(
        ["/usr/bin/osascript", "-e", script, body, title, SOUND_NAME],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=False,
    )
    if res.returncode != 0:
        log(f"osascript error ({res.returncode}): {res.stderr.strip()}")
    else:
        log(f"Notified: {body[:160]}")


def send_test(msg: str) -> int:
    try:
        with socket.create_connection((HOST, PORT), timeout=3.0) as sock:
            sock.sendall((msg + "\n").encode("utf-8"))
        print(f"Sent test notification to {HOST}:{PORT}: {msg}")
        return 0
    except OSError as exc:
        print(f"Failed to send to {HOST}:{PORT}: {exc}", file=sys.stderr)
        return 1


def serve() -> None:
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((HOST, PORT))
    srv.listen(16)
    log(f"Listening for remote notifications on {HOST}:{PORT}")

    def _shutdown(signum, _frame):
        log(f"Received signal {signum}, shutting down.")
        srv.close()
        sys.exit(0)

    signal.signal(signal.SIGTERM, _shutdown)
    signal.signal(signal.SIGINT, _shutdown)

    while True:
        try:
            conn, addr = srv.accept()
        except OSError:
            break
        with conn:
            conn.settimeout(5.0)
            chunks = []
            total = 0
            try:
                while total < MAX_BYTES:
                    data = conn.recv(4096)
                    if not data:
                        break
                    chunks.append(data)
                    total += len(data)
            except socket.timeout:
                log(f"Timed out reading from {addr}")
            except OSError as exc:
                log(f"Socket read error from {addr}: {exc}")
                continue
            raw = b"".join(chunks).decode("utf-8", errors="replace").strip()
            if raw:
                notify(raw)


def main() -> int:
    if len(sys.argv) >= 2 and sys.argv[1] in ("-t", "--test"):
        msg = " ".join(sys.argv[2:]) if len(sys.argv) > 2 else "Test notification from gMac"
        return send_test(msg)
    serve()
    return 0


if __name__ == "__main__":
    sys.exit(main())
