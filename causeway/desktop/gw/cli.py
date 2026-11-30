"""``gw``: one command for a Groundwire comet.

Every subcommand does its job and exits.  Nothing here stays running: the
operating system keeps the ship running (see service.py).
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import sys
import threading
from collections import deque
from pathlib import Path

from .layout import GW_DIR, GwError

# the website's install.sh hands over to gw mid-run, so gw prints in the
# installer's style: the same colors, section headers and line markers
_TTY = sys.stdout.isatty() and not os.environ.get("NO_COLOR")


def _rgb(r: int, g: int, b: int) -> str:
    return f"\033[38;2;{r};{g};{b}m" if _TTY else ""


BOLD = "\033[1m" if _TTY else ""
ACCENT = _rgb(72, 199, 142)
SUCCESS = _rgb(0, 229, 204)
WARN = _rgb(255, 176, 32)
ERROR = _rgb(230, 57, 70)
MUTED = _rgb(90, 100, 128)
NC = "\033[0m" if _TTY else ""


def step(msg: str) -> None:
    print(f"\n{ACCENT}{BOLD}{msg}{NC}", flush=True)


def info(msg: str = "") -> None:
    for line in str(msg).splitlines() or [""]:
        print(f"{MUTED}·{NC} {line}" if line else "", flush=True)


def good(msg: str) -> None:
    print(f"{SUCCESS}✓{NC} {msg}", flush=True)


def kv(key: str, value: str) -> None:
    print(f"{MUTED}{key}:{NC} {value}", flush=True)


def warn(msg: str) -> None:
    print(f"{WARN}!{NC} {msg}", file=sys.stderr, flush=True)


_ANSI = re.compile(r"\x1b\[[0-9;?]*[ -/]*[@-~]|[\x00-\x08\x0b-\x1f\x7f]")


class LogWindow:
    """The last few lines of the ship's log, redrawn in place under the
    cursor while a slow step runs, and erased when it ends.  Nothing else
    may print while the window is open.  Without a terminal it shows
    nothing."""

    def __init__(self, path: Path, lines: int = 5, from_start: bool = False):
        self.path = Path(path)
        self.lines: deque[str] = deque(maxlen=lines)
        self.from_start = from_start
        self.drawn = 0
        self.stop = threading.Event()
        self.thread: threading.Thread | None = None

    def __enter__(self) -> "LogWindow":
        if _TTY:
            self.thread = threading.Thread(target=self._follow, daemon=True)
            self.thread.start()
        return self

    def __exit__(self, *exc) -> None:
        if self.thread:
            self.stop.set()
            self.thread.join()
            self._move_up()
            sys.stdout.write("\033[J")
            sys.stdout.flush()

    # read what the ship appends, a fifth of a second at a time
    def _follow(self) -> None:
        try:
            pos = 0 if self.from_start else self.path.stat().st_size
        except OSError:
            pos = 0
        part = b""
        while not self.stop.wait(0.2):
            try:
                with open(self.path, "rb") as fh:
                    if fh.seek(0, 2) < pos:          # truncated: start over
                        pos = 0
                    fh.seek(pos)
                    data = fh.read()
            except OSError:
                continue
            if not data:
                continue
            pos += len(data)
            *done, part = (part + data).split(b"\n")
            for raw in done:
                # vere redraws its prompt with \r; keep what is left showing
                line = _ANSI.sub("", raw.decode("utf-8", "replace").rstrip("\r").split("\r")[-1]).rstrip()
                if line:
                    self.lines.append(line)
            if done:
                self._draw()

    def _move_up(self) -> None:
        if self.drawn:
            sys.stdout.write(f"\033[{self.drawn}F")

    # one terminal row per line, so the cursor math holds
    def _draw(self) -> None:
        width = max(shutil.get_terminal_size().columns - 3, 10)
        self._move_up()
        for line in self.lines:
            sys.stdout.write(f"\033[2K  {MUTED}{line[:width]}{NC}\n")
        self.drawn = len(self.lines)
        sys.stdout.flush()


def die(msg: str, code: int = 1) -> "NoReturn":  # noqa: F821
    print(f"\n{ERROR}✗{NC} {msg}", file=sys.stderr, flush=True)
    sys.exit(code)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="gw",
        description="Groundwire: mint, run and look after a comet. "
                    f"Install root: {GW_DIR} ($GROUNDWIRE_DIR).")
    p.add_argument("--json", action="store_true", help="machine-readable output where a command has it")
    sub = p.add_subparsers(dest="cmd", metavar="<command>")

    s = sub.add_parser("install", help="fetch and verify a release; put gw on the PATH")
    s.add_argument("--version", dest="tag", default="latest",
                   help="release tag (default: the current release, i.e. the newest one promoted out of pre-release)")
    s.add_argument("--prerelease", action="store_true",
                   help="take the newest build even if it has not been promoted yet")
    s.add_argument("--sha256", default="", help="require the tarball to have this digest")
    s.add_argument("--from-file", default="", help="install this tarball instead of downloading one")
    s.add_argument("--redownload", action="store_true", help="install the release again even if it is the one installed")

    s = sub.add_parser("mint", help="mint a new comet and leave it running")
    s.add_argument("--invite", default="", metavar="CODE", help="spend a prepaid invite")
    s.add_argument("--sponsor", default="", metavar="@p")
    s.add_argument("--fief", default="", metavar="IP:PORT", help="commit a static endpoint (pins the ames port)")
    s.add_argument("--prefix", default="", metavar="LETTERS",
                   help="vanity: a 3- or 6-letter name prefix (3 is minutes, 6 is a very long time)")
    s.add_argument("--candidates", type=int, default=1, metavar="N",
                   help="mine N names and pick one (headless: the first, or --pick)")
    s.add_argument("--pick", type=int, default=0, metavar="I", help="with --candidates, take the I-th name (1-based)")
    s.add_argument("--headless", action="store_true", help="prompts instead of the full-screen interface")
    s.add_argument("--assume-saved", action="store_true", help="skip the seed-phrase read-back (scripted runs)")
    s.add_argument("--phrase-file", default="", metavar="PATH",
                   help="also write the seed phrase to this 0600 file (unattended runs)")
    s.add_argument("--resume", action="store_true", help="a previous mint died after funding: re-enter its phrase")
    s.add_argument("--skip-attestation", action="store_true",
                   help="FOR TESTING: mine and boot a comet with no funding and no spawn transaction")
    s.add_argument("--vps", action="store_true", help="public server: get a groundwire.me name and certificate")
    s.add_argument("--port", type=int, default=0, help="HTTP port (default 8080, or the next free one)")
    s.add_argument("--ames-port", type=int, default=0)
    s.add_argument("--loom", type=int, default=0)
    s.add_argument("--gateway", default="")
    s.add_argument("--pill", default="", metavar="PATH", help="the pill to boot (default: the one in bin/)")
    s.add_argument("--no-wait", action="store_true", help="do not watch the sync after booting")
    s.add_argument("--version", dest="tag", default="",
                   help="release to install first (default: what is installed, else the current release)")
    s.add_argument("--prerelease", action="store_true",
                   help="install the newest build first, promoted or not")

    s = sub.add_parser("start", help="start a ship")
    s.add_argument("comet", nargs="?")
    s.add_argument("--feed-file", default="", help="first boot: the baked feed from a finished mint")
    s.add_argument("--proof", default="", help="first boot: the spawn proof (sponsor attestation)")
    s.add_argument("--port", type=int, default=0)
    s.add_argument("--ames-port", type=int, default=0)
    s.add_argument("--loom", type=int, default=0)
    s.add_argument("--gateway", default="", help="first boot: the gateway to boot through")
    s.add_argument("--pill", default="", metavar="PATH", help="first boot: the pill to boot (default: the one in bin/)")
    s.add_argument("--vps", action="store_true", help="public server: get a groundwire.me name and certificate")
    s.add_argument("--no-wait", action="store_true")
    s.add_argument("--detached", action="store_true", help="a plain background process that does not restart by itself")

    s = sub.add_parser("stop", help="stop a ship, in the safe order")
    s.add_argument("comet", nargs="?")

    s = sub.add_parser("restart", help="stop and start")
    s.add_argument("comet", nargs="?")

    s = sub.add_parser("status", help="what the ship says about itself")
    s.add_argument("comet", nargs="?")
    s.add_argument("--watch", action="store_true", help="keep printing until the light client is synced")

    s = sub.add_parser("code", help="print the web login code")
    s.add_argument("comet", nargs="?")

    s = sub.add_parser("logs", help="tail the ship log")
    s.add_argument("comet", nargs="?")
    s.add_argument("-n", type=int, default=60)
    s.add_argument("-f", "--follow", action="store_true")

    s = sub.add_parser("ctl", help="talk to the ship over its control socket")
    s.add_argument("-s", "--ship", default="", metavar="@p", help="which ship (the lone one by default)")
    cs = s.add_subparsers(dest="ctl_cmd", metavar="<verb>")
    c = cs.add_parser("scry", help="gall peek: gw ctl scry <agent> <path> (e.g. bitcoin-client /is-synced)")
    c.add_argument("agent")
    c.add_argument("path")
    c = cs.add_parser("poke", help="gw ctl poke <agent> <mark> '<vase expression>'")
    c.add_argument("agent")
    c.add_argument("mark")
    c.add_argument("vase")
    c = cs.add_parser("eval", help="run a strand body; `our` and `now` are bound")
    c.add_argument("hoon")
    c = cs.add_parser("our", help="who the ship is")

    s = sub.add_parser("name", help="a groundwire.me name and certificate for a public ship")
    s.add_argument("comet", nargs="?")

    s = sub.add_parser("peers", help="seed the light client with Bitcoin peers")
    s.add_argument("comet", nargs="?")
    s.add_argument("--count", type=int, default=25)

    s = sub.add_parser("populate", help="re-run the post-boot setup steps (idempotent)")
    s.add_argument("comet", nargs="?")
    s.add_argument("--only", default="", help="comma-separated step names")

    s = sub.add_parser("update", help="move to a newer release: clean stop, swap, start")
    s.add_argument("comet", nargs="?")
    s.add_argument("--version", dest="tag", default="latest",
                   help="release tag (default: the current release, i.e. the newest one promoted out of pre-release)")
    s.add_argument("--prerelease", action="store_true",
                   help="take the newest build even if it has not been promoted yet")
    s.add_argument("--from-file", default="")

    s = sub.add_parser("invite", help="prepay a comet spawn for someone else")
    isub = s.add_subparsers(dest="invite_cmd", metavar="<verb>")
    i = isub.add_parser("create", help="print a funding address, wait for the sats, print the code")
    i.add_argument("--no-wait", action="store_true")
    i = isub.add_parser("show", help="what an invite code holds")
    i.add_argument("code")

    s = sub.add_parser("mine", help="vanity mining: what it costs and how to ask for it")
    s.add_argument("--prefix", default="")

    s = sub.add_parser("ships", help="list the ships on this machine")

    s = sub.add_parser("causeway", help="run Causeway's own command line (advanced)")
    s.add_argument("args", nargs=argparse.REMAINDER)
    s = sub.add_parser("causeway-tui", help="Causeway's full-screen interface (advanced)")
    s.add_argument("args", nargs=argparse.REMAINDER)

    sub.add_parser("version", help="print the installed release")
    return p


def main(argv: list[str] | None = None) -> int:
    argv = list(sys.argv[1:] if argv is None else argv)
    # a line at a time, even into a log file: an agent or a person tailing
    # the mint must see the funding address the moment it is printed, not
    # when a 8 KB buffer happens to fill
    for stream in (sys.stdout, sys.stderr):
        try:
            stream.reconfigure(line_buffering=True)
        except (AttributeError, ValueError):
            pass
    os.environ.setdefault("PYTHONUNBUFFERED", "1")
    # `gw causeway ...` and `gw causeway-tui ...` hand the whole tail over.
    if argv and argv[0] in ("causeway", "causeway-tui"):
        from . import commands
        return commands.cmd_causeway(argv[0], argv[1:])
    parser = build_parser()
    args = parser.parse_args(argv)
    if not args.cmd:
        parser.print_help()
        return 2
    from . import commands
    fn = getattr(commands, "cmd_" + args.cmd.replace("-", "_"), None)
    if fn is None:
        parser.print_help()
        return 2
    try:
        rc = fn(args)
        return 0 if rc is None else int(rc)
    except GwError as e:
        die(str(e))
    except KeyboardInterrupt:
        print()
        return 130
    return 0
