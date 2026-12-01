"""Tab completion for zsh, bash and fish, written out from the parser.

The scripts are static and list piers/ themselves: starting the frozen gw on
every Tab would lag.  A ship completes by the name of its folder there,
whatever that is.

Fish and bash-completion load a script from a directory of the user's own.
Zsh has no such directory, so it needs a line in .zshrc.
"""

from __future__ import annotations

import os
import shlex
from dataclasses import dataclass
from pathlib import Path

from .cli import HIDDEN, Parser, build_parser
from .layout import GW_DIR


@dataclass
class Command:
    name: str
    text: str
    ship: bool
    flags: list[tuple[str, str, str]]           # flag, value ("" for none), help
    verbs: list[tuple[str, str]]


def commands(parser: Parser) -> list[Command]:
    out = []
    for name, p in parser._commands().choices.items():
        if name in HIDDEN:
            continue
        flags = [(f, "" if a.nargs == 0 else a.metavar or "<value>", a.help or "")
                 for a in p._options() for f in a.option_strings]
        verbs = p._commands()
        out.append(Command(name, p.text, any(a.dest == "comet" for a in p._arguments()), flags,
                           [(v, s.text) for v, s in verbs.choices.items()] if verbs else []))
    return out


def _piers() -> str:
    return f"${{GROUNDWIRE_DIR:-{shlex.quote(str(GW_DIR))}}}/piers"


def zsh(cmds: list[Command]) -> str:
    def pairs(rows) -> str:
        return " ".join(shlex.quote(f"{a}:{b}") for a, b in rows)

    out = ["#compdef gw", "# written by gw; changes will be lost", "", "_gw() {",
           "  local piers=" + _piers(), "  local -a ships flags verbs",
           "  if (( CURRENT == 2 )); then",
           f"    verbs=({pairs((c.name, c.text) for c in cmds)})",
           "    _describe command verbs", "    return", "  fi",
           "  ships=(${piers}/*(N/:t))",
           "  case $words[2] in"]
    for c in cmds:
        out.append(f"    {c.name})")
        files = [f for f, v, _ in c.flags if v == "<path>"]
        other = [f for f, v, _ in c.flags if v and v != "<path>"]
        for flags, then in ((files, "_files; return"), (other, "return")):
            if flags:
                out.append(f"      [[ ${{words[CURRENT-1]}} == ({'|'.join(flags)}) ]] && {{ {then} }}")
        out.append(f"      flags=({pairs((f, h) for f, _, h in c.flags)})")
        if not c.ship:
            out.append("      ships=()")
        if c.verbs:
            out.append(f"      (( CURRENT == 3 )) && verbs=({pairs(c.verbs)})")
        out.append("      ;;")
    out += ["    *) ships=() ;;", "  esac",
            "  if [[ $PREFIX == -* ]]; then", "    (( $#flags )) && _describe -o option flags",
            "  elif (( $#verbs )); then", "    _describe verb verbs",
            "  elif (( $#ships )); then", "    compadd -a ships", "  fi", "}", "",
            "# a .zshrc that has not set up completion gets it here",
            "(( $+functions[compdef] )) || { autoload -Uz compinit && compinit -i }",
            "compdef _gw gw", ""]
    return "\n".join(out)


def bash(cmds: list[Command]) -> str:
    out = ["# written by gw; changes will be lost", "", "_gw() {",
           "  local cur=${COMP_WORDS[COMP_CWORD]} prev=${COMP_WORDS[COMP_CWORD-1]}",
           "  local piers=" + _piers() + " words='' ships='' d n", "  COMPREPLY=()",
           "  if [ \"$COMP_CWORD\" -eq 1 ]; then",
           f"    words='{' '.join(c.name for c in cmds)}'", "  else",
           "    case ${COMP_WORDS[1]} in"]
    for c in cmds:
        out.append(f"      {c.name})")
        files = [f for f, v, _ in c.flags if v == "<path>"]
        other = [f for f, v, _ in c.flags if v and v != "<path>"]
        if files or other:
            out.append("        case $prev in")
            if files:
                out.append(f"          {'|'.join(files)}) COMPREPLY=($(compgen -f -- \"$cur\")); return ;;")
            if other:
                out.append(f"          {'|'.join(other)}) return ;;")
            out.append("        esac")
        if c.ship:
            out.append("        ships=1")
        if c.verbs:
            out.append(f"        [ \"$COMP_CWORD\" -eq 2 ] && words='{' '.join(v for v, _ in c.verbs)}'")
        if c.flags:
            out.append(f"        [[ $cur == -* ]] && ships='' words='{' '.join(f for f, _, _ in c.flags)}'")
        out.append("        ;;")
    out += ["    esac", "  fi",
            "  COMPREPLY=($(compgen -W \"$words\" -- \"$cur\"))",
            "  if [ -n \"$ships\" ]; then", "    for d in \"$piers\"/*/; do",
            "      [ -d \"$d\" ] || continue",
            "      n=${d%/}; n=${n##*/}",
            "      [[ $n == \"$cur\"* ]] && COMPREPLY+=(\"$(printf %q \"$n\")\")",
            "    done", "  fi", "  return 0", "}", "", "complete -F _gw gw", ""]
    return "\n".join(out)


def fish(cmds: list[Command]) -> str:
    def q(s: str) -> str:
        return "'" + s.replace("\\", "\\\\").replace("'", "\\'") + "'"

    out = ["# written by gw; changes will be lost", "", "function __gw_ships",
           "  set -l root " + q(str(GW_DIR)),
           "  set -q GROUNDWIRE_DIR; and set root $GROUNDWIRE_DIR",
           "  for d in $root/piers/*/", "    basename $d", "  end", "end", "",
           "complete -c gw -f"]
    out += [f"complete -c gw -n __fish_use_subcommand -a {c.name} -d {q(c.text)}" for c in cmds]
    for c in cmds:
        seen = f"complete -c gw -n '__fish_seen_subcommand_from {c.name}'"
        if c.ship:
            out.append(f"{seen} -a '(__gw_ships)'")
        out += [f"{seen} -a {v} -d {q(t)}" for v, t in c.verbs]
        for f, value, text in c.flags:
            name = f"-l {f[2:]}" if f.startswith("--") else f"-s {f[1:]}"
            takes = {"": "", "<path>": " -r -F"}.get(value, " -x")
            out.append(f"{seen} {name}{takes} -d {q(text)}")
    return "\n".join(out) + "\n"


def install() -> None:
    """Write the script for the user's login shell where it will be found."""
    shell, home = Path(os.environ.get("SHELL", "")).name, Path.home()
    cmds = commands(build_parser())
    try:
        if shell == "fish":
            _write(home / ".config" / "fish" / "completions" / "gw.fish", fish(cmds))
        elif shell == "bash":
            _write(home / ".local" / "share" / "bash-completion" / "completions" / "gw", bash(cmds))
        elif shell == "zsh":
            script = GW_DIR / "completions" / "gw.zsh"
            _write(script, zsh(cmds))
            _add_line(home / ".zshrc", script)
    except OSError:
        pass                                    # a convenience, not worth failing over


def _write(p: Path, text: str) -> None:
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text)


def _add_line(rc: Path, script: Path) -> None:
    if rc.exists() and str(script) in rc.read_text(errors="replace"):
        return
    path = shlex.quote(str(script))
    with open(rc, "a") as fh:
        fh.write(f"\n# added by the groundwire installer\n[ -r {path} ] && source {path}\n")
