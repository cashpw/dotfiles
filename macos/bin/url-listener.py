#!/usr/bin/python3
"""Local TCP URL listener for Cloudtop -> gMac browse-url-ssh forwarding.

Listens on 127.0.0.1:${URL_FORWARD_PORT:-19876} (matching Cloudtop Emacs
`cashpw/browse-url-ssh`) and opens validated http(s) URLs in the default macOS
browser via /usr/bin/open.

Uses only macOS built-in /usr/bin/python3 and /usr/bin/open (zero Santa risk).
"""

import datetime
import os
import signal
import socket
import subprocess
import sys
import urllib.parse

HOST = "127.0.0.1"
PORT = int(os.environ.get("URL_FORWARD_PORT", "19876"))
MAX_BYTES = 32768
ALLOWED_SCHEMES = {"http", "https"}


def log(msg: str) -> None:
    ts = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    sys.stdout.write(f"[{ts}] {msg}\n")
    sys.stdout.flush()


def validate_url(raw: str) -> str:
    """Return stripped URL if safe http(s):// with no control/whitespace chars."""
    url = raw.strip()
    if not url:
        raise ValueError("empty URL")
    if any(ch.isspace() or ord(ch) < 32 or ord(ch) == 127 for ch in url):
        raise ValueError(f"disallowed whitespace or control char in URL: {url!r}")
    parsed = urllib.parse.urlsplit(url)
    if parsed.scheme.lower() not in ALLOWED_SCHEMES or not parsed.netloc:
        raise ValueError(f"unsupported or incomplete URL scheme: {url!r}")
    return url


def open_url(raw: str) -> None:
    try:
        url = validate_url(raw)
    except ValueError as exc:
        log(f"Rejected URL: {exc}")
        return

    try:
        res = subprocess.run(
            ["/usr/bin/open", url],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=10,
            check=False,
        )
    except subprocess.TimeoutExpired:
        log(f"Timed out opening URL: {url[:200]}")
        return

    if res.returncode != 0:
        log(f"open error ({res.returncode}): {res.stderr.strip()}")
    else:
        log(f"Opened: {url[:200]}")


def send_test(url: str) -> int:
    try:
        valid_url = validate_url(url)
    except ValueError as exc:
        print(f"Invalid test URL: {exc}", file=sys.stderr)
        return 1

    try:
        with socket.create_connection((HOST, PORT), timeout=3.0) as sock:
            sock.sendall((valid_url + "\n").encode("utf-8"))
        print(f"Sent test URL to {HOST}:{PORT}: {valid_url}")
        return 0
    except OSError as exc:
        print(f"Failed to send to {HOST}:{PORT}: {exc}", file=sys.stderr)
        return 1


def serve() -> None:
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((HOST, PORT))
    srv.listen(16)
    log(f"Listening for remote URLs on {HOST}:{PORT}")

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
            payload = b"".join(chunks).decode("utf-8", errors="replace")
            for line in payload.splitlines():
                if line.strip():
                    open_url(line)


def main() -> int:
    if len(sys.argv) >= 2 and sys.argv[1] in ("-t", "--test"):
        url = sys.argv[2] if len(sys.argv) > 2 else "https://www.google.com"
        return send_test(url)
    serve()
    return 0


if __name__ == "__main__":
    sys.exit(main())
