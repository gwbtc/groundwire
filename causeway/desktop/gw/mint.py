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
import time
from pathlib import Path

from . import net, nyms
from .cli import good, info, step, warn
from .layout import GwError, MEMPOOL_API, boot_feed, ensure_layout, miner_bin, mint_dir, self_argv, validate_patp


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
    # be stopped: tell them which
    if os.environ.get("GW_MINTED"):
        Path(os.environ["GW_MINTED"]).write_text(name + "\n")
    info("To boot it:")
    info(f"  gw start {name}")
    return 0


def _wants_tui(args) -> bool:
    """The interface cannot take the vanity flags, so any of them means prompts."""
    prompts = (args.headless or args.invite or args.resume or args.assume_saved or args.phrase_file
               or args.prefix or args.candidates > 1 or args.pick)
    return _tty() and not prompts


def _spawn(args, md: Path, raw: Path) -> Path:
    """Run Causeway's spawn (TUI or prompts); return the proof path."""
    ui = "tui" if _wants_tui(args) else "cli"
    if ui == "tui":
        step("Minting your comet")
        marker = md / ".mint-start"
        marker.touch()
        time.sleep(1)
        env = dict(os.environ, CAUSEWAY_SPONSOR=args.sponsor or "", CAUSEWAY_FIEF=args.fief or "",
                   CAUSEWAY_OUTPUT_DIR=str(md), CAUSEWAY_HANDOFF="1")
        subprocess.run(self_argv() + ["causeway-tui"], env=env)
        cands = sorted((p for p in md.glob("*-spawn*.proof.json") if p.stat().st_mtime > marker.stat().st_mtime),
                       key=lambda p: p.stat().st_mtime, reverse=True)
        proof = None
        for cand in cands:
            feedf = cand.with_suffix(".feed")
            if not feedf.exists() or feedf.stat().st_size == 0:
                continue
            txid = _proof_txid(cand)
            if txid and _tx_seen(txid):
                proof = cand
                break
            proof = proof or cand
        if proof is None:
            raise GwError("the interface exited without completing a spawn; run `gw mint` again, or "
                          "`gw mint --headless` for the prompt flow.")
        if not _tx_seen(_proof_txid(proof) or ""):
            name = proof.name.split("-spawn")[0].lstrip("~")
            raise GwError("the spawn transaction was built but the network has not seen it:\n"
                          f"      {_proof_txid(proof)}\n    Nothing was spent. If your "
                          "wallet did broadcast it, wait a minute and finish by hand:\n"
                          f"      gw causeway finalize {proof} --feed-file {proof.with_suffix('.feed')} "
                          f"--out-feed {boot_feed(name)}\n    then  gw start {name}")
        feedf = proof.with_suffix(".feed")
        raw.write_bytes(feedf.read_bytes())
        os.chmod(raw, 0o600)
        return proof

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
    if args.prefix:
        cmd += ["--prefix", args.prefix]
    if args.candidates and args.candidates > 1:
        cmd += ["--candidates", str(args.candidates)]
        if args.pick:
            cmd += ["--pick", str(args.pick)]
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


def _proof_txid(p: Path) -> str:
    try:
        return str(json.loads(p.read_text()).get("commit_txid", ""))
    except Exception:
        return ""


def _tx_seen(txid: str) -> bool:
    if not txid:
        return False
    try:
        with net.urlopen(f"{MEMPOOL_API}/tx/{txid}/status", timeout=10) as r:
            return r.status == 200
    except Exception:
        return False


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
