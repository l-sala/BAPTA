"""Native OS folder chooser dialog (Finder on macOS, Explorer on Windows, zenity/kdialog/Tk on Linux).

Matches the lab standard in ECC (`ui/native_dialog.py`) so users pick folders directly
from disk without copying recordings into `./data/`.
"""

from __future__ import annotations

import contextlib
import json
import os
import shutil
import subprocess
import sys
import threading
from pathlib import Path

WAIT_S = 3600
MAC_HELPER = Path(__file__).resolve().parent / "folder_window_mac.js"


class Unavailable(RuntimeError):
    """No desktop folder window can open on this computer."""


class _ReadyWindow:
    def __init__(self, command: list[str]) -> None:
        self.command = command
        self.proc: subprocess.Popen | None = None
        self.lock = threading.Lock()

    def _start(self) -> bool:
        try:
            self.proc = subprocess.Popen(
                self.command,
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
                bufsize=1,
            )
            assert self.proc.stdout is not None
            if json.loads(self.proc.stdout.readline() or "{}").get("ready"):
                return True
        except (OSError, ValueError):
            pass
        self.stop()
        return False

    def prepare(self) -> bool:
        with self.lock:
            return (self.proc is not None and self.proc.poll() is None) or self._start()

    def choose(self, title: str, start: Path) -> Path | None:
        with self.lock:
            if (self.proc is None or self.proc.poll() is not None) and not self._start():
                raise Unavailable("Folder window helper could not start.")
            assert self.proc is not None and self.proc.stdin is not None and self.proc.stdout is not None
            try:
                self.proc.stdin.write(json.dumps({"title": title, "start": str(start)}) + "\n")
                self.proc.stdin.flush()
                answer = json.loads(self.proc.stdout.readline())
            except (OSError, ValueError):
                self.stop()
                raise Unavailable("Folder window helper stopped unexpectedly.") from None
            if answer.get("error"):
                self.stop()
                raise Unavailable(f"Folder window helper error: {answer['error']}")
        return Path(answer["path"]) if answer.get("path") else None

    def stop(self) -> None:
        if self.proc is not None:
            with contextlib.suppress(OSError):
                if self.proc.stdin:
                    self.proc.stdin.close()
            with contextlib.suppress(OSError):
                self.proc.terminate()
            self.proc = None


_ready = _ReadyWindow(["osascript", "-l", "JavaScript", str(MAC_HELPER)]) if sys.platform == "darwin" else None


def prepare_in_background() -> None:
    if _ready is not None and MAC_HELPER.exists():
        threading.Thread(target=_ready.prepare, name="bapta-folder-window", daemon=True).start()


def stop_helper() -> None:
    if _ready is not None:
        _ready.stop()


_MAC_SCRIPT = (
    "on run argv",
    "activate",
    "return POSIX path of (choose folder with prompt (item 1 of argv) "
    "default location ((POSIX file (item 2 of argv)) as alias))",
    "end run",
)

_TK_SCRIPT = """
import sys, tkinter
from tkinter import filedialog
root = tkinter.Tk()
root.withdraw()
root.attributes("-topmost", True)
root.update()
print(filedialog.askdirectory(parent=root, title=sys.argv[1], initialdir=sys.argv[2], mustexist=True) or "", end="")
"""


def _commands(title: str, start: Path) -> list[tuple[list[str], set[int]]]:
    tk = ([sys.executable, "-c", _TK_SCRIPT, title, str(start)], set())
    if sys.platform == "darwin":
        script = [part for line in _MAC_SCRIPT for part in ("-e", line)]
        return [(["osascript", *script, title, str(start)], {1})]
    if sys.platform == "win32":
        return [tk]
    if not (os.environ.get("DISPLAY") or os.environ.get("WAYLAND_DISPLAY")):
        raise Unavailable("No desktop display detected.")
    found = []
    if shutil.which("zenity"):
        found.append((["zenity", "--file-selection", "--directory", f"--title={title}", f"--filename={start}{os.sep}"], {1}))
    if shutil.which("kdialog"):
        found.append((["kdialog", "--getexistingdirectory", str(start), "--title", title], {1}))
    return found + [tk]


def choose_folder(title: str, start: Path) -> Path | None:
    """Open native folder dialog; return Path or None on Cancel."""
    start_dir = start if start.exists() and start.is_dir() else Path.home()
    if _ready is not None and MAC_HELPER.exists():
        try:
            return _ready.choose(title, start_dir)
        except Unavailable:
            pass
    for cmd, cancel_codes in _commands(title, start_dir):
        try:
            done = subprocess.run(cmd, capture_output=True, text=True, timeout=WAIT_S, stdin=subprocess.DEVNULL)
        except FileNotFoundError:
            continue
        except subprocess.TimeoutExpired:
            return None
        chosen = done.stdout.strip()
        if done.returncode == 0:
            return Path(chosen) if chosen else None
        if done.returncode in cancel_codes and (sys.platform != "darwin" or "-128" in done.stderr):
            return None
    raise Unavailable("No native folder picker is available on this system.")
