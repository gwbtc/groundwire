"""Where everything lives on this machine.

One install root (``~/.groundwire``; ``$GROUNDWIRE_DIR`` moves it for tests):

    bin/                 gw, gw-vere, comet_miner and the pill: the one installed release
    piers/<name>/        one ship and everything about it, portable between machines:
        .urb/ .bin/ ...      vere's own files
        ship.toml            the ship's settings; names nothing on this machine
        ship.log             vere's output
        setup.log            what the setup steps did
        mint/                proofs, feeds and the change key (0700)
        .gw/                 markers for setup steps that are done
    var/                 release.txt, the Bitcoin peer pool, mints not yet booted

Nothing outside a pier says anything about a ship: what gw knows about the
ships on this machine it reads out of ``piers/``.

The frozen ``gw`` binary finds gw-vere, comet_miner and the pill beside its
own real path (Causeway does the same when ``sys.frozen`` is set).  A dev
checkout points ``GROUNDWIRE_HOME`` at an install root instead.
"""

from __future__ import annotations

import json
import os
import platform as _platform
import sys
from dataclasses import dataclass, field
from pathlib import Path

from . import nyms

GW_DIR = Path(os.environ.get("GROUNDWIRE_DIR") or (Path.home() / ".groundwire"))
DEFAULT_GATEWAY = os.environ.get("GW_GATEWAY", "http://146.190.199.0:80")
DEFAULT_SPONSOR = "~barmul-bolmet-ronlus-lighul--rovtun-satryc-moclug-daplyd"
DEFAULT_HTTP_PORT = int(os.environ.get("GROUNDWIRE_PORT", "8080"))
DEFAULT_LOOM = int(os.environ.get("GROUNDWIRE_LOOM", "32"))
RELEASE_REPO = os.environ.get("GROUNDWIRE_REPO", "gwbtc/release")
MEMPOOL_API = os.environ.get("MEMPOOL_API", "https://mempool.space/api")
MIN_FREE_GB = 20


class GwError(Exception):
    """A failure to report in one line and exit 1 on."""


def platform_tag() -> str:
    os_name = sys.platform
    arch = _platform.machine().lower()
    if os_name.startswith("linux"):
        if arch in ("x86_64", "amd64"):
            return "linux-x86_64"
        if arch in ("aarch64", "arm64"):
            return "linux-aarch64"
    if os_name == "darwin":
        if arch in ("arm64", "aarch64"):
            return "macos-aarch64"
        raise GwError("Intel macOS is not supported: the release builds no macos-x86_64 "
                      "artifact, and Rosetta cannot run the arm64 one.")
    raise GwError(f"unsupported platform {os_name}/{arch}; the release builds "
                  "linux-x86_64, linux-aarch64 and macos-aarch64")


def bin_dir() -> Path:
    """The directory holding gw-vere, comet_miner and the pill."""
    if getattr(sys, "frozen", False):
        return Path(sys.executable).resolve().parent
    home = os.environ.get("GROUNDWIRE_HOME")
    if home:
        return Path(home) / "bin"
    return GW_DIR / "bin"


def vere_bin() -> Path:
    return bin_dir() / "gw-vere"


def miner_bin() -> Path:
    return bin_dir() / "comet_miner"


def pill_file(pill: str = "") -> Path:
    """The pill beside gw-vere, whatever it is called, or the one asked for."""
    if pill:
        p = Path(pill).expanduser().resolve()
        if not p.is_file():
            raise GwError(f"no pill at {p}")
        return p
    found = sorted(bin_dir().glob("*.pill"))
    if not found:
        raise GwError(f"no pill in {bin_dir()}; run `gw install`, or give one with --pill")
    if len(found) > 1:
        raise GwError(f"more than one pill in {bin_dir()}; say which with --pill:\n    "
                      + "\n    ".join(str(p) for p in found))
    return found[0]


def gw_bin() -> Path:
    """How to run ourselves again (``gw causeway ...``, the TUI, a unit)."""
    if getattr(sys, "frozen", False):
        return Path(sys.executable)
    return Path(sys.executable)


def self_argv() -> list[str]:
    """argv prefix that re-enters this program: the frozen binary, or
    ``python -m gw`` in a checkout."""
    if getattr(sys, "frozen", False):
        return [sys.executable]
    return [sys.executable, "-m", "gw"]


def piers_dir() -> Path:
    return GW_DIR / "piers"


def var_dir() -> Path:
    return GW_DIR / "var"


def mint_dir() -> Path:
    return var_dir() / "mint"


def pier_path(name: str) -> Path:
    return piers_dir() / name


def ensure_layout() -> None:
    for d in (GW_DIR, piers_dir(), var_dir(), GW_DIR / "bin"):
        d.mkdir(parents=True, exist_ok=True)
    os.chmod(GW_DIR, 0o700)


# ---------------------------------------------------------------- ship.toml --

@dataclass
class ShipConfig:
    name: str                       # the @p without the ~
    verified: bool = False          # attested on chain
    sponsor: str = DEFAULT_SPONSOR  # a @p, or "" for none
    sponsor_verified: bool = True
    http_port: int = DEFAULT_HTTP_PORT
    ames_port: int = 0              # 0 = let vere pick
    loom: int = DEFAULT_LOOM
    peer_discovery: bool = True
    extra: dict = field(default_factory=dict)

    @property
    def patp(self) -> str:
        return "~" + self.name

    @property
    def pier(self) -> Path:
        return pier_path(self.name)

    @property
    def path(self) -> Path:
        return self.pier / "ship.toml"

    @property
    def mint_dir(self) -> Path:
        return self.pier / "mint"

    def read_proof(self, proof: dict) -> None:
        """Take from a spawn proof what the spawn committed on chain."""
        # causeway finalize records the block once the spawn is confirmed
        self.verified = bool(proof.get("block_height"))
        self.peer_discovery = proof.get("peer_discovery") is not False
        snap = proof.get("snapshot")
        if not isinstance(snap, dict):
            return
        if "sponsor" in snap:
            spo = snap["sponsor"]
            self.sponsor = nyms.atom_to_patp(int(spo)) if spo is not None else ""
        self.sponsor_verified = self.sponsor == DEFAULT_SPONSOR or bool(proof.get("sponsor_pass_hex"))
        try:
            self.ames_port = int(snap["fief"][1][1])     # [%if [ip port]]
        except (KeyError, TypeError, ValueError, IndexError):
            pass

    def save(self) -> None:
        # vere refuses to make a pier in a directory that exists, so the
        # first save has to wait for it
        if not self.pier.is_dir():
            raise GwError(f"no pier at {self.pier}")
        data = {
            "urbit-id": self.patp,
            "groundwire-id": nyms.nyms(self.patp, self.verified),
            "sponsor-urbit-id": self.sponsor,
            "sponsor-groundwire-id": nyms.nyms(self.sponsor, self.sponsor_verified),
            "http-port": self.http_port,
            "ames-port": self.ames_port,
            "loom": self.loom,
            "peer-discovery": self.peer_discovery,
            **self.extra,
        }
        tmp = self.path.with_suffix(".tmp")
        tmp.write_text("".join(f"{k} = {_toml_value(v)}\n" for k, v in data.items()))
        os.replace(tmp, self.path)

    @classmethod
    def load(cls, name: str) -> "ShipConfig":
        name = name.lstrip("~")
        cfg = cls(name=name)
        if cfg.path.exists():
            cfg._read(_read_toml(cfg.path))
        else:
            cfg.read_proof(spawn_proof(name) or {})
        return cfg

    def _read(self, data: dict) -> None:
        for key, v in data.items():
            k = key.replace("-", "_")
            if k == "groundwire_id":
                self.verified = _one_dot(v)
            elif k == "sponsor_groundwire_id":
                self.sponsor_verified = _one_dot(v)
            elif k == "sponsor_urbit_id":
                self.sponsor = v
            elif k in ("http_port", "ames_port", "loom", "peer_discovery"):
                setattr(self, k, v)
            elif k != "urbit_id":
                self.extra[key] = v


def _one_dot(forms) -> bool:
    return bool(forms) and not str(forms[0]).startswith("..")


def _move(src: Path, dest: Path) -> None:
    """Move a file into a pier, keeping anything already there."""
    if src.is_file() and not dest.exists():
        dest.parent.mkdir(mode=0o700, exist_ok=True)
        os.replace(src, dest)


def settle_mint(name: str) -> None:
    """Move a ship's proofs, feeds and change key from var/mint into its pier."""
    for f in mint_dir().glob(f"{name}-*"):
        _move(f, pier_path(name) / "mint" / f.name)


def spawn_proof(name: str) -> dict | None:
    """The ship's spawn proof: from its pier, or from var/mint before it has one."""
    found: list[Path] = []
    for d in (pier_path(name) / "mint", mint_dir()):
        found += sorted(d.glob(f"{name}-spawn*.proof.json"), key=lambda p: p.stat().st_mtime, reverse=True)
    for p in found:
        try:
            return json.loads(p.read_text())
        except (OSError, ValueError):
            continue
    return None


def _toml_value(v) -> str:
    if isinstance(v, bool):
        return "true" if v else "false"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, list):
        return "[" + "".join(f"\n  {_toml_value(x)}," for x in v) + ("\n]" if v else "]")
    s = str(v).replace("\\", "\\\\").replace('"', '\\"')
    return f'"{s}"'


def _read_toml(p: Path) -> dict:
    try:
        import tomllib  # 3.11+
        with open(p, "rb") as fh:
            return tomllib.load(fh)
    except ImportError:
        pass
    out: dict = {}
    items: list | None = None       # the array being read, when inside one
    for line in p.read_text().splitlines():
        line = line.strip()
        if items is not None:
            if line == "]":
                items = None
            elif line:
                items.append(_toml_scalar(line.rstrip(",")))
        elif line and not line.startswith("#") and "=" in line:
            k, v = (x.strip() for x in line.split("=", 1))
            if v == "[":
                items = out[k] = []
            else:
                out[k] = [] if v == "[]" else _toml_scalar(v)
    return out


def _toml_scalar(v: str):
    if v in ("true", "false"):
        return v == "true"
    if v.lstrip("-").isdigit():
        return int(v)
    return v[1:-1].replace('\\"', '"').replace("\\\\", "\\")


def list_ships() -> list[str]:
    """Every ship on this machine, which is every pier."""
    return sorted(p.parent.name for p in piers_dir().glob("*/.urb"))


def the_ship(name: str | None) -> ShipConfig:
    """Resolve ``--comet``/positional name, or the lone ship here."""
    if name:
        return ShipConfig.load(name.strip().lstrip("~"))
    ships = list_ships()
    if len(ships) == 1:
        return ShipConfig.load(ships[0])
    if not ships:
        raise GwError(f"no ship under {GW_DIR}; mint one with `gw mint`")
    raise GwError("more than one ship here; say which: " + ", ".join("~" + s for s in ships))


# --------------------------------------------------------------- release.txt --

def release_info() -> dict:
    p = var_dir() / "release.txt"
    out: dict = {}
    if p.exists():
        for line in p.read_text().splitlines():
            if "=" in line:
                k, v = line.split("=", 1)
                out[k.strip()] = v.strip()
    return out


def write_release_info(tag: str, plat: str, sha: str, pills: list[str], when: str) -> None:
    var_dir().mkdir(parents=True, exist_ok=True)
    (var_dir() / "release.txt").write_text(
        f"tag={tag}\nplatform={plat}\nsha256={sha}\npills={' '.join(pills)}\ninstalled={when}\n")


def validate_patp(s: str) -> str:
    """A comet is eight syllable pairs with a double hyphen in the middle; a
    moon-shaped name is four.  Returns the name without the ~."""
    n = s.strip().lstrip("~")
    if not n:
        raise GwError("a comet name is required (the ~name Causeway gave you)")
    if any(c not in "abcdefghijklmnopqrstuvwxyz-" for c in n):
        raise GwError(f"not a @p: {s}")
    if n.count("-") not in (3, 4, 7, 8):
        raise GwError(f"does not look like a comet or moon @p: {s}")
    return n
