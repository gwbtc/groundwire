"""``gw``: one command for a Groundwire comet.

Every subcommand does its job and exits.  Nothing here stays running: the
operating system keeps the comet running (see service.py).
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import sys
import textwrap
import threading
from collections import deque
from pathlib import Path

from .layout import GwError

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
    """The last few lines of the comet's log, redrawn in place under the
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

    # read what the comet appends, a fifth of a second at a time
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


# commands that work but are not listed: for the installer, agents and us
HIDDEN = ("install", "ctl", "causeway", "causeway-tui", "ships")
GAP = 2


def _columns(rows: list[tuple[str, str]], width: int = 80) -> list[str]:
    """Two columns, the second one wrapped."""
    left = max((len(a) for a, _ in rows), default=0) + GAP
    out = []
    for a, b in rows:
        lines = textwrap.wrap(b, max(width - left - 2, 20), break_on_hyphens=False) or [""]
        out.append(f"  {a.ljust(left)}{lines[0]}".rstrip())
        out += [" " * (left + 2) + more for more in lines[1:]]
    return out


class Parser(argparse.ArgumentParser):
    """argparse, with gw's own help and errors."""

    def __init__(self, *args, text: str = "", detail: str = "", shown=None, none: str = "",
                 flat: bool = False, **kw):
        super().__init__(*args, **kw)
        self.text, self.detail = text, detail
        # *shown* says whether a verb is worth listing on this machine; *none*
        # is what to say when no verb is.  a *flat* parser's verbs share their
        # arguments and options, so its own help shows them
        self.shown, self.none, self.flat = shown or (lambda: True), none, flat

    def _verbs(self) -> list[Parser]:
        cmds = self._commands()
        return list(cmds.choices.values()) if cmds and self.flat else []

    def _commands(self) -> argparse._SubParsersAction | None:
        return next((a for a in self._actions if isinstance(a, argparse._SubParsersAction)), None)

    def _arguments(self) -> list[argparse.Action]:
        return [a for a in self._actions if not a.option_strings]

    def _options(self) -> list[argparse.Action]:
        return [a for a in self._actions
                if a.option_strings and a.help is not argparse.SUPPRESS and a.dest != "help"]

    def format_usage(self) -> str:
        words = [self.prog]
        verbs = self._verbs()
        if verbs:
            words.append(self._commands().metavar)
        for a in verbs[0]._arguments() if verbs else self._arguments():
            name = a.metavar or f"<{a.dest}>"
            words.append(f"[{name}]" if a.nargs == "?" else name)
        # at the top level the only options are --help and --json
        if self._options() or any(v._options() for v in verbs):
            words.append("[options]")
        return " ".join(words) + "\n"

    def format_help(self) -> str:
        out = [self.format_usage().rstrip()]
        for para in filter(None, (self.text, self.detail)):
            out += ["", *textwrap.wrap(para, 80, initial_indent="  ", subsequent_indent="  ")]
        cmds = self._commands()
        if cmds:
            listed = [(n, p.text) for n, p in cmds.choices.items() if n not in HIDDEN and p.shown()]
            out += ["", *(_columns(listed) if listed or not self.none else ["  " + self.none])]
        rows = []
        for a in self._options() + [a for v in self._verbs() for a in v._options()]:
            flags = ", ".join(a.option_strings)
            if a.nargs != 0:
                flags += " " + (a.metavar or f"<{a.dest.replace('_', '-')}>")
            if (flags, a.help or "") not in rows:
                rows.append((flags, a.help or ""))
        if rows:
            out += ["", "options", *_columns(rows)]
        if cmds and not self.flat:
            out += ["", f"{self.prog} {cmds.metavar} --help for options"]
        return "\n".join(out) + "\n"

    def error(self, message: str) -> "NoReturn":  # noqa: F821
        bad = re.match(r"argument (<command>|<verb>|<agent>): invalid choice: '(.*?)'", message)
        if bad:
            message = f"no {bad[1].strip('<>')} called {bad[2]}"
        print(f"{ERROR}✗{NC} {message}\n  {self.prog} --help", file=sys.stderr, flush=True)
        sys.exit(2)


def build_parser() -> Parser:
    p = Parser(prog="gw", add_help=False)
    p.add_argument("-h", "--help", action="help", help=argparse.SUPPRESS)
    p.add_argument("--json", action="store_true", help=argparse.SUPPRESS)
    sub = p.add_subparsers(dest="cmd", metavar="<command>", parser_class=Parser)

    def command(name: str, text: str, ship: bool = False, detail: str = "") -> Parser:
        s = sub.add_parser(name, text=text, detail=detail)
        if ship:
            s.add_argument("comet", nargs="?", metavar="<comet>")
        return s

    def json_flag(s: Parser) -> None:
        # unset here must not undo a --json before the command
        s.add_argument("--json", action="store_true", default=argparse.SUPPRESS, help="machine-readable output")

    def release_flags(s: Parser, default: str, what: str) -> None:
        s.add_argument("--version", dest="tag", default=default, metavar="<tag>", help=what)
        s.add_argument("--prerelease", action="store_true", help="take the newest build, promoted or not")

    s = command("install", "fetch and verify a release; put gw on the path")
    release_flags(s, "latest", "release to install (default: the newest promoted one)")
    s.add_argument("--sha256", default="", metavar="<digest>", help="require the tarball to have this digest")
    s.add_argument("--from-file", default="", metavar="<path>", help="install this tarball, download nothing")
    s.add_argument("--redownload", action="store_true", help="install the release again even if it is installed")

    s = command("mint", "mint a groundwire id", detail="gw start boots it")
    s.add_argument("--invite", default="", metavar="<code>", help="redeem an invite code")
    s.add_argument("--sponsor", default="", metavar="<id>", help="the sponsor to commit to")
    s.add_argument("--fief", default="", metavar="<ip:port>", help="commit to an ip address and port")
    # s.add_argument("--prefix", default="", metavar="<letters>",
    #                help="vanity: start the name with these 3 or 6 letters; 3 take about 256 tries (minutes), "
    #                     "6 take 65,536")
    # s.add_argument("--candidates", type=int, default=1, metavar="<n>",
    #                help="vanity: mine n names and pick one; each takes as long as an ordinary mint")
    # s.add_argument("--pick", type=int, default=0, metavar="<i>",
    #                help="with --candidates, take the i-th name without asking")
    s.add_argument("--headless", action="store_true", help=argparse.SUPPRESS)      # its old name for the default
    s.add_argument("--assume-saved", action="store_true", help="skip the seed phrase read-back (scripted runs)")
    s.add_argument("--phrase-file", default="", metavar="<path>",
                   help="also write the seed phrase to this 0600 file (unattended runs)")
    s.add_argument("--resume", action="store_true", help="a mint died after funding: re-enter its phrase")
    s.add_argument("--skip-attestation", action="store_true",
                   help="for testing: no funding, no spawn transaction")
    release_flags(s, "", "release to install first (default: what is installed)")

    s = command("start", "start a comet", ship=True, detail="boots a comet for the first time")
    s.add_argument("--feed-file", default="", metavar="<path>",
                   help="the feed file to boot (default: the mint's)")
    s.add_argument("--proof", default="", metavar="<path>", help="first boot: the spawn commitment (default: the mint's)")
    s.add_argument("--port", type=int, default=0, metavar="<n>",
                   help="http port (default: 8080, or the next free one)")
    s.add_argument("--ames-port", type=int, default=0, metavar="<n>", help="udp port (default: vere picks)")
    s.add_argument("--loom", type=int, default=0, metavar="<n>", help="size of the loom, as a power of two")
    s.add_argument("--gateway", default="", metavar="<url>", help="first boot: the gateway to boot through")
    s.add_argument("--pill", default="", metavar="<path>", help="first boot: the pill to boot (default: the release's)")
    s.add_argument("--vps", action="store_true", help="get a groundwire.me url and certificate for your vps")
    s.add_argument("--dont-wait", action="store_true", help="do not watch the sync")
    s.add_argument("--no-wait", dest="dont_wait", action="store_true", help=argparse.SUPPRESS)      # its old name
    s.add_argument("--detached", action="store_true",
                   help="a plain background process that does not restart by itself")

    command("stop", "stop a comet", ship=True, detail="with no comet named, stops every comet")
    command("restart", "stop a comet and start it again", ship=True)
    command("comets", "list your comets")
    command("ships", "list your comets").set_defaults(cmd="comets")         # its old name

    s = command("status", "how a comet is doing", ship=True)
    s.add_argument("--watch", action="store_true", help="keep printing until the comet has synced with bitcoin")
    json_flag(s)

    s = command("code", "copy a comet's web login code", ship=True, detail="prints the code if there is no clipboard")
    json_flag(s)

    command("url", "get a groundwire.me url for your comet", ship=True,
            detail="the id must be verified onchain and the comet reachable on http port 80")

    s = command("invite", "get a friend their own groundwire id and bitcoin")
    isub = s.add_subparsers(dest="invite_cmd", metavar="<verb>", parser_class=Parser)
    i = isub.add_parser("create", text="prints a funding address and an invite code, watches for funding")
    i.add_argument("--dont-wait", action="store_true", help="does not watch for the sats")
    i.add_argument("--no-wait", dest="dont_wait", action="store_true", help=argparse.SUPPRESS)      # its old name
    i = isub.add_parser("show", text="what an invite code holds")
    i.add_argument("code", metavar="<code>")

    s = command("update", "update groundwire", ship=True,
                detail="name a comet to move it to the new release too, restart if it's running")
    release_flags(s, "latest", "release to move to (default: the newest promoted one)")
    s.add_argument("--from-file", default="", metavar="<path>", help="install this tarball, download nothing")

    command("version", "print the installed release")

    from . import agents
    s = command("agent", "add an urbit's mcp server to your agent")
    s.flat = True
    asub = s.add_subparsers(dest="agent_cmd", metavar="<agent>", parser_class=Parser)
    s.none = "no agent found here; gw agent works with " + ", ".join(sorted(agents.AGENTS))
    for a in agents.AGENTS.values():
        g = asub.add_parser(a.name, text=a.text, shown=a.find)
        g.add_argument("comet", nargs="?", metavar="<comet>")
        g.add_argument("--skills", action="store_true", help="also install our urbit skills")
        g.add_argument("--update-skills", action="store_true",
                       help="install our urbit skills, overwriting any stale local skills")

    s = command("ctl", "talk to a comet over its control socket")
    s.add_argument("-s", "--comet", default="", metavar="<comet>", help="which comet")
    s.add_argument("--ship", dest="comet", default="", help=argparse.SUPPRESS)      # its old name
    json_flag(s)
    cs = s.add_subparsers(dest="ctl_cmd", metavar="<verb>", parser_class=Parser)
    c = cs.add_parser("scry", text="gall peek, e.g. gw ctl scry bitcoin-client /is-synced")
    c.add_argument("agent", metavar="<agent>")
    c.add_argument("path", metavar="<path>")
    c = cs.add_parser("poke", text="poke an agent with a vase")
    c.add_argument("agent", metavar="<agent>")
    c.add_argument("mark", metavar="<mark>")
    c.add_argument("vase", metavar="<hoon>")
    c = cs.add_parser("eval", text="run a strand body; `our` and `now` are bound")
    c.add_argument("hoon", metavar="<hoon>")
    cs.add_parser("our", text="who the comet is")

    s = command("causeway", "run causeway's own command line")
    s.add_argument("args", nargs=argparse.REMAINDER, metavar="<args>")
    s = command("causeway-tui", "causeway's full-screen interface")
    s.add_argument("args", nargs=argparse.REMAINDER, metavar="<args>")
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
        return 0
    cmds = parser._commands().choices[args.cmd]
    if cmds._commands() and not getattr(args, args.cmd + "_cmd"):
        cmds.print_help()
        return 0
    from . import commands
    fn = getattr(commands, "cmd_" + args.cmd.replace("-", "_"))
    try:
        rc = fn(args)
        return 0 if rc is None else int(rc)
    except GwError as e:
        die(str(e))
    except KeyboardInterrupt:
        print()
        return 130
    return 0
