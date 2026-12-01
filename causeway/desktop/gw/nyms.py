"""A ship's Groundwire ID in words, from its Urbit ID."""

from __future__ import annotations

import sys
from pathlib import Path


def _causeway():
    here = str(Path(__file__).resolve().parent.parent)
    if here not in sys.path:
        sys.path.insert(0, here)
    import causeway
    return causeway


def nyms(patp: str, verified: bool) -> list[str]:
    """The short, middle and full form of the ID.  One leading dot when the
    ID is attested on chain, two when it is not.  [] for a name that is not
    an ID."""
    if not patp:
        return []
    cw = _causeway()
    try:
        full = cw.atom_to_mnemonym(cw.patp_to_int(patp), tweaked=verified)
    except Exception:                                # noqa: BLE001
        return []
    return [cw.abridge_mnemonym(full), cw.foreshorten_mnemonym(full), full]


def to_patp(entry: str) -> str:
    """A @p or a mnemonym, as a @p."""
    cw = _causeway()
    return cw.int_to_patp(cw.resolve_id(entry))


def atom_to_patp(atom: int) -> str:
    return _causeway().int_to_patp(atom)


def snapshot(sponsor: str, fief: str) -> dict:
    """What a spawn proof says it committed, for a comet that commits nothing."""
    cw = _causeway()
    out: dict = {}
    if sponsor:
        out["sponsor"] = cw.patp_to_int(to_patp(sponsor))
    if fief:
        out["fief"] = cw.parse_fief_arg(fief)
    return out
