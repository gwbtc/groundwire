"""From nothing to a verifiable confidential comet, ready to boot.

The order is forced by the protocol: install the release (Causeway needs
comet_miner from it); spawn (pick a funding UTXO, THEN mine, because the @p
commits that outpoint); wait for the confirmation; finalize (bake the
custody log into the feed: the first bootable feed).

The mint's files are in var/mint, named for the comet.  `gw start` boots the
feed, and the first boot moves the files into the pier.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
from pathlib import Path

from . import nyms
from .cli import good, info, step, warn
from .layout import GwError, boot_feed, ensure_layout, miner_bin, mint_dir, self_argv, validate_patp


def _tty() -> bool:
    return sys.stdin.isatty() and sys.stdout.isatty()


def mint(args) -> int:
    ensure_layout()
    md = mint_dir()
    md.mkdir(parents=True, exist_ok=True)
    os.chmod(md, 0o700)
    raw = md / "spawn.feed"

    if args.skip_attestation:
        # nothing goes on chain; this tells the first boot what was asked for
        try:
            snapshot = nyms.snapshot(args.sponsor, args.fief)
        except Exception as e:                       # noqa: BLE001
            raise GwError(f"bad --sponsor or --fief: {e}") from e
        name = _mine_unattested(raw)
        shutil.copy(raw, md / f"{name}-spawn.feed")
        if snapshot:
            (md / f"{name}-spawn.proof.json").write_text(json.dumps({"patp": "~" + name, "snapshot": snapshot}))
        os.replace(raw, boot_feed(name))
    else:
        proof_path = _spawn(args, md, raw)
        proof = json.loads(Path(proof_path).read_text())
        name = validate_patp(proof.get("patp", ""))
        # each comet keeps its own feed: the next mint must not write over it
        spawn_feed, baked = md / f"{name}-spawn.feed", boot_feed(name)
        os.replace(raw, spawn_feed)
        good("Minted your comet")
        step("Waiting for Bitcoin to confirm your comet")
        r = subprocess.run(self_argv() + ["causeway", "finalize", str(proof_path),
                                          "--feed-file", str(spawn_feed), "--out-feed", str(baked)],
                           stdin=None if _tty() else subprocess.DEVNULL)
        if r.returncode != 0 or not baked.exists() or baked.stat().st_size == 0:
            raise GwError("causeway finalize failed. Your comet is minted and on chain; nothing is lost. "
                          f"Re-run:\n      gw causeway finalize {proof_path} --feed-file {spawn_feed} "
                          f"--out-feed {baked}\n"
                          f"    then  gw start {name}")
        good("Confirmed")

    # the installer and boot.sh start what was minted, and other ships may
    # be stopped: tell them which.  only a bare `gw mint` says how to boot it,
    # since under them the terminal is busy booting it already
    if os.environ.get("GW_MINTED"):
        Path(os.environ["GW_MINTED"]).write_text(name + "\n")
    else:
        info("To boot it:")
        info(f"  gw start {name}")
    return 0


def _spawn(args, md: Path, raw: Path) -> Path:
    """Run Causeway's spawn, which prompts; return the proof path."""
    step("Minting your comet")
    cmd = self_argv() + ["causeway", "spawn", "generate", "--output-dir", str(md), "--out-feed", str(raw),
                         "--miner", str(miner_bin())]
    if args.invite:
        cmd += ["--invite", args.invite]
    if args.sponsor:
        cmd += ["--sponsor", args.sponsor]
    if args.fief:
        cmd += ["--fief", args.fief]
    if args.resume:
        cmd += ["--resume"]
    if args.assume_saved or args.phrase_file:
        cmd += ["--assume-saved"]
    if args.phrase_file:
        cmd += ["--phrase-file", args.phrase_file]
    r = subprocess.run(cmd, stdin=None if _tty() else subprocess.DEVNULL)
    if r.returncode != 0:
        raise GwError("causeway spawn failed or was cancelled")
    if not raw.exists() or raw.stat().st_size == 0:
        raise GwError(f"causeway spawn did not write a feed to {raw}; if the "
                      f"transaction broadcast, the proof is in {md} and `gw causeway finalize` finishes it.")
    proofs = sorted(md.glob("*-spawn.proof.json"), key=lambda p: p.stat().st_mtime, reverse=True)
    if not proofs:
        raise GwError(f"no spawn proof found in {md}")
    return proofs[0]


def _mine_unattested(out: Path) -> str:
    """A comet against a zeroed satpoint: the right @p shape, nothing on
    chain, no custody log.  For testing only."""
    miner = miner_bin()
    if not miner.exists():
        raise GwError(f"no comet_miner at {miner}; run `gw install` first")
    step("Minting a test comet")
    info("This takes a few minutes")
    tweak = "(can 0 (mat %gw-btc) (mat 9) (mat (jam [txid=0x0 vout=0 off=0])) ~)"
    r = subprocess.run([str(miner), "-c", "--tweak", tweak, "daplyd"], capture_output=True, text=True)
    if r.returncode != 0:
        raise GwError("comet_miner failed:\n" + "\n".join(r.stdout.splitlines()[-8:]))
    comet = feed = ""
    for line in r.stdout.splitlines():
        if line.startswith("comet:"):
            comet = line.split(":", 1)[1].strip()
        elif line.startswith("feed:"):
            feed = line.split(":", 1)[1].strip()
    if not comet or not feed:
        raise GwError("could not read a comet and a feed out of comet_miner's output")
    with open(out, "w", opener=lambda p, f: os.open(p, f, 0o600)) as fh:
        fh.write(feed + "\n")
    good("Minted")
    return validate_patp(comet)
