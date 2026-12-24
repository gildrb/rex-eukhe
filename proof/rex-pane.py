#!/usr/bin/env python3
"""Prove eukhe-rex inside a real Rex session.

Creates a scratch Rex session, runs eukhe-rex against a faux Eukhe backend
whose turn includes one bash tool call, verifies the native context sidebar
block appears with rendered content, checks the rendered tool card and the
pasted-image attachment chip line on the main pane, and asserts a Program
Status Protocol (OSC 7501) record was emitted. Reconstructs the main pane's
final screen from its output. Kills the scratch session on exit and asserts
no pane helpers leaked.

Usage: python3 proof/rex-pane.py [path-to-eukhe-rex] [path-to-eukhe]
"""

import fcntl
import json
import os
import pty
import select
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time
BIN = sys.argv[1] if len(sys.argv) > 1 else os.path.expanduser("~/.local/bin/eukhe-rex")
EUKHE = sys.argv[2] if len(sys.argv) > 2 else "eukhe"

# A minimal 1x1 PNG (IHDR carries width=1, height=1).
PNG_1x1 = bytes.fromhex(
    "89504e470d0a1a0a0000000d4948445200000001000000010806000000"
    "1f15c4890000000d4944415478da63f8cfc0f01f0005000105ab0e"
    "5f2b0000000049454e44ae426082"
)


def main() -> int:
    created = subprocess.run(
        ["rex", "new", "eukhe-rex-proof", "--json"], capture_output=True, text=True, check=True
    ).stdout
    session = json.loads(created)
    sid = session["session_id"]
    bid = session["initial_windows"][0]["block_ids"][0]
    with tempfile.TemporaryDirectory(prefix="eukhe-rex-proof-") as scratch:
        image_path = os.path.join(scratch, "pasted.png")
        with open(image_path, "wb") as handle:
            handle.write(PNG_1x1)
        try:
            pid, fd = pty.fork()
            if pid == 0:
                os.environ["REX_SESSION"] = sid
                os.environ["REX_BLOCK"] = bid
                os.environ["EUKHE_BIN"] = EUKHE
                # One bash tool call (executed for real by the session),
                # then the final text answer.
                os.environ["EUKHE_FAUX_SCRIPT"] = json.dumps(
                    {
                        "responses": [
                            {
                                "content": [
                                    {
                                        "type": "toolCall",
                                        "name": "bash",
                                        "id": "call-1",
                                        "arguments": {"script": "echo tool-ran-marker"},
                                    }
                                ],
                                "stopReason": "toolUse",
                            },
                            {"text": "Hello from Eukhe through eukhe-rex."},
                        ]
                    }
                )
                os.execv(BIN, [BIN, "--no-session"])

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
            # Paste an existing image file path: it attaches instead of typing.
            os.write(fd, b"\x1b[200~" + image_path.encode() + b"\x1b[201~")
            read_for(0.5)
            os.write(fd, b"hello\r")
            read_for(8.0)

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
            assert "\x01psp:" not in side_cap, "PSP marker line leaked into the sidebar drawing"

            text = out.decode("utf-8", "replace")
            assert "Hello from Eukhe through eukhe-rex." in text, "no assistant reply on the main pane"
            assert "hello" in text, "typed prompt missing on the main pane"
            assert "Bash" in text, "no rendered bash tool card on the main pane"
            assert (
                "echo tool-ran-marker" in text
            ), "bash tool card shows neither its command nor its output"
            assert "tool-ran-marker" in text, "bash tool card output missing"
            assert "IMG" in text, "no image attachment chip line above the composer"
            assert (
                "[Image #1, 1x1]" in text
            ), "vision marker with sniffed dimensions missing from the sent prompt echo"
            assert "\x1b]7501;" in text, "no Program Status Protocol (OSC 7501) record emitted"

            os.kill(pid, signal.SIGTERM)
            try:
                os.waitpid(pid, 0)
            except ChildProcessError:
                pass
            leaked = []
            for _ in range(10):
                time.sleep(0.3)
                probe = subprocess.run(
                    ["pgrep", "-af", "eukhe-rex pane --frame"],
                    capture_output=True,
                    text=True,
                ).stdout.strip()
                leaked = [line for line in probe.splitlines() if line]
                if not leaked:
                    break
            assert not leaked, f"pane helpers leaked after exit: {leaked}"
            print("ok: sidebar block, tool card, image chip, PSP record, zero leaked helpers")
            return 0
        finally:
            try:
                os.kill(pid, signal.SIGTERM)
            except (NameError, ProcessLookupError):
                pass
            subprocess.run(["rex", "session", "kill", sid], capture_output=True)


if __name__ == "__main__":
    sys.exit(main())
