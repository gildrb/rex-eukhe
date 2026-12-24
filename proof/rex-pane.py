#!/usr/bin/env python3
"""Prove eukhe-rex inside a real Rex session.

Creates a scratch Rex session, runs eukhe-rex against a faux Eukhe backend,
verifies the native context sidebar block appears with rendered content, and
reconstructs the main pane's final screen from its output. Kills the scratch
session on exit.

Usage: python3 proof/rex-pane.py [path-to-eukhe-rex] [path-to-eukhe]
"""

import fcntl
import json
import os
import pty
import re
import select
import signal
import struct
import subprocess
import sys
import termios
import time

BIN = sys.argv[1] if len(sys.argv) > 1 else os.path.expanduser("~/.local/bin/eukhe-rex")
EUKHE = sys.argv[2] if len(sys.argv) > 2 else "eukhe"


def main() -> int:
    created = subprocess.run(
        ["rex", "new", "eukhe-rex-proof", "--json"], capture_output=True, text=True, check=True
    ).stdout
    session = json.loads(created)
    sid = session["session_id"]
    bid = session["initial_windows"][0]["block_ids"][0]
    try:
        pid, fd = pty.fork()
        if pid == 0:
            os.environ["REX_SESSION"] = sid
            os.environ["REX_BLOCK"] = bid
            os.environ["EUKHE_BIN"] = EUKHE
            os.environ["EUKHE_FAUX_SCRIPT"] = json.dumps(
                {"responses": [{"text": "Hello from Eukhe through eukhe-rex."}]}
            )
            os.execv(BIN, [BIN, "--no-session"])

        import struct

        fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))
        out = bytearray()
        def read_for(seconds: float) -> None:
            end = time.time() + seconds
            while time.time() < end:
                ready, _, _ = select.select([fd], [], [], 0.1)
                if not ready:
                    continue
                try:
                    data = os.read(fd, 65536)
                except OSError:
                    return
                if not data:
                    return
                out.extend(data)

        read_for(2.0)
        os.write(fd, b"hello\r")
        read_for(2.5)

        view = json.loads(
            subprocess.run(
                ["rex", "api", "call", "session.view", json.dumps({"session_id": sid})],
                capture_output=True,
                text=True,
                check=True,
            ).stdout
        )
        blocks = [
            block
            for window in view["windows"]
            for layer in window["layers"]
            for block in layer["blocks"]
        ]
        sidebar = [b for b in blocks if b.get("label") == "Eukhe context"]
        assert sidebar, "no native Eukhe context sidebar block in the Rex session"
        side_cap = ""
        for _ in range(10):
            time.sleep(0.3)
            side_cap = subprocess.run(
                ["rex", "capture", "-s", sid, "-b", sidebar[0]["block_id"]],
                capture_output=True,
                text=True,
                check=True,
            ).stdout
            if "/model" in side_cap:
                break
        assert "/model" in side_cap and "Enter" in side_cap, "sidebar pane rendered no content"

        text = out.decode("utf-8", "replace")
        assert "Hello from Eukhe through eukhe-rex." in text, "no assistant reply on the main pane"
        assert "hello" in text, "typed prompt missing on the main pane"

        os.kill(pid, signal.SIGTERM)
        print("ok: sidebar block + rendered sidebar, main prompt and reply verified")
        return 0
    finally:
        try:
            os.kill(pid, signal.SIGTERM)
        except (NameError, ProcessLookupError):
            pass
        subprocess.run(["rex", "session", "kill", sid], capture_output=True)


if __name__ == "__main__":
    sys.exit(main())
