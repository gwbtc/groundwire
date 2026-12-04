"""AI agents that can use a comet: Claude Code for now.

Each agent knows whether it is installed here and how to set itself up
with a comet's MCP server.  ``gw agent`` offers only the agents it finds.
"""

from __future__ import annotations

import hashlib
import io
import json
import os
import re
import shutil
import subprocess
import tarfile
import tempfile
import urllib.request
from dataclasses import dataclass
from pathlib import Path
from typing import Callable

from .layout import GwError

# urbit skills, fetched by name from the default branch: a new skill there
# reaches no one until its name is added here
SKILLS_REPO = "gwbtc/skills"
SKILLS_BRANCH = "master"
URBIT_SKILLS = ("hoon", "urbit-mcp", "urbit-aqua-tests", "chorus-memories")


@dataclass
class Agent:
    name: str
    text: str
    find: Callable[[], str]         # the agent's command, or "" when it is not installed


AGENTS: dict[str, Agent] = {}


def agent(name: str, text: str):
    def add(find: Callable[[], str]) -> Callable[[], str]:
        AGENTS[name] = Agent(name, text, find)
        return find
    return add


def installed() -> list[Agent]:
    return [a for a in AGENTS.values() if a.find()]


# ------------------------------------------------------------- claude code --

@agent("claude", "give claude code your comet's mcp server")
def find_claude() -> str:
    # the native installer and the old local install leave claude off the
    # PATH of a shell that has not been restarted
    home = Path.home()
    for c in (shutil.which("claude"), home / ".local/bin/claude", home / ".claude/local/claude"):
        if c and os.access(c, os.X_OK) and Path(c).is_file():
            return str(c)
    return ""


def claude_dir() -> Path:
    return Path(os.environ.get("CLAUDE_CONFIG_DIR") or Path.home() / ".claude")


def mcp_name(pier: str) -> str:
    """What claude calls the comet's server: the pier's folder.  MCP allows
    letters, digits, _, - and . in a name, up to 128; claude refuses the ."""
    return re.sub(r"[^A-Za-z0-9_-]", "_", pier)[:128] or "urbit"


def claude_add_mcp(claude: str, name: str, url: str, cookie: str) -> None:
    """At the user scope, replacing a server of the same name."""
    def run(*argv: str) -> subprocess.CompletedProcess:
        return subprocess.run([claude, "mcp", *argv], capture_output=True, text=True, timeout=60)

    run("remove", "--scope", "user", name)          # fails when there is none, which is fine
    r = run("add", "--transport", "http", "--scope", "user", name, url, "--header", f"Cookie: {cookie}")
    if r.returncode:
        raise GwError(f"claude mcp add failed: {(r.stderr or r.stdout).strip()}")


# ----------------------------------------------------------------- skills --

def has_skill(name: str) -> bool:
    """Whether claude has a skill of this name already: in its skills folder,
    one level down, synced from claude.ai, or in a plugin."""
    d = claude_dir()
    # not skills/.trash, where claude keeps what it removed
    places = [d / "skills" / name, *(p for p in (d / "skills").glob(f"*/{name}") if p.parent.name[0] != "."),
              *(d / "skills" / "synced").glob(f"*/{name}"),
              *(d / "plugins" / "synced").glob(f"*/*/skills/{name}")]
    try:
        plugins = json.loads((d / "plugins" / "installed_plugins.json").read_text())["plugins"]
        places += [Path(i["installPath"]) / "skills" / name for v in plugins.values() for i in v]
    except (OSError, ValueError, KeyError, TypeError):
        pass
    return any((p / "SKILL.md").is_file() for p in places)


def fetch_skills(names: tuple[str, ...] = URBIT_SKILLS, repo: str = SKILLS_REPO,
                 branch: str = SKILLS_BRANCH) -> bytes:
    from . import net
    url = f"https://codeload.github.com/{repo}/tar.gz/refs/heads/{branch}"
    req = urllib.request.Request(url, headers={"User-Agent": "gw"})
    try:
        with net.urlopen(req, timeout=60) as r:
            return r.read()
    except OSError as e:
        raise GwError(f"could not fetch the skills from {url}: {net.why(e)}") from e


Skill = dict[str, bytes]       # a skill's files: path within it to contents


def read_skills(tarball: bytes, names: tuple[str, ...] = URBIT_SKILLS) -> dict[str, Skill]:
    """The named skills in the repo's tarball, which stays in memory."""
    with tarfile.open(fileobj=io.BytesIO(tarball), mode="r:gz") as tf:
        members = tf.getmembers()
        # github's tarball puts everything under one folder, <repo>-<branch>
        top = members[0].name.split("/")[0] if members else ""
        out = {}
        for name in names:
            want = f"{top}/{name}/"
            files = {}
            for m in members:
                if not (m.isfile() and m.name.startswith(want)):
                    continue
                rel = Path(m.name[len(want):])
                if rel.is_absolute() or ".." in rel.parts:
                    raise GwError(f"the skills tarball has a bad path: {m.name}")
                files[rel.as_posix()] = tf.extractfile(m).read()
            if "SKILL.md" not in files:
                raise GwError(f"no skill called {name} in {SKILLS_REPO}")
            out[name] = files
    return out


# files the desktop leaves that are no part of a skill
JUNK = {".DS_Store"}


def skill_hash(files: Skill) -> str:
    h = hashlib.sha256()
    for rel in sorted(files):
        if Path(rel).name not in JUNK:
            h.update(rel.encode() + b"\0" + hashlib.sha256(files[rel]).digest())
    return h.hexdigest()


def skill_on_disk(path: Path) -> Skill:
    return {p.relative_to(path).as_posix(): p.read_bytes() for p in path.rglob("*") if p.is_file()}


def write_skill(dest: Path, name: str, files: Skill) -> None:
    """Into *dest*/<name>, in place of what was there, all at once."""
    dest.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=dest, prefix=f".{name}-") as tmp:
        new = Path(tmp) / name
        for rel, data in files.items():
            (new / rel).parent.mkdir(parents=True, exist_ok=True)
            (new / rel).write_bytes(data)
        if (dest / name).exists():
            os.replace(dest / name, Path(tmp) / ".old")
        os.replace(new, dest / name)
