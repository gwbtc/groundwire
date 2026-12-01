"""A groundwire.me URL and a certificate for it, idempotently.

The sponsor runs the naming service (gwbtc/urbit-dns); the ship's %dns desk
asks it with the dns-address thread, eyre takes the turf the thread
installs, and %acme orders the certificate over port 80.
"""

from __future__ import annotations

import os
import shutil
import subprocess

from . import net
from . import noun as N
from .cli import info, warn
from .layout import GwError
from .ship import Ship


def public_ip() -> str:
    try:
        with net.urlopen("https://api.ipify.org", timeout=10) as r:
            ip = r.read().decode().strip()
    except (GwError, OSError, ValueError) as e:
        raise GwError(f"could not learn this machine's public address: {net.why(e)}") from e
    if ip.count(".") != 3 or not all(p.isdigit() for p in ip.split(".")):
        raise GwError("this machine has no public IPv4 address")
    return ip


def ensure_port80(http_port: int) -> None:
    """One NAT rule: the certificate authority validates on 80, the ship
    listens on http_port.  Root and iptables only.  A router's forward
    cannot be seen from here, so it does not count."""
    if http_port == 80:
        return
    if os.geteuid() != 0 or not shutil.which("iptables"):
        raise GwError(f"port 80 does not reach this comet, which is on port {http_port}")
    rule = ["-p", "tcp", "--dport", "80", "-j", "REDIRECT", "--to-ports", str(http_port)]
    check = subprocess.run(["iptables", "-t", "nat", "-C", "PREROUTING"] + rule, capture_output=True)
    if check.returncode != 0:
        r = subprocess.run(["iptables", "-t", "nat", "-A", "PREROUTING"] + rule, capture_output=True)
        if r.returncode != 0:
            raise GwError(f"port 80 does not reach this comet, which is on port {http_port}")
        info(f"port 80: forwarded to {http_port}")
    if not shutil.which("netfilter-persistent") and shutil.which("apt-get"):
        subprocess.run(["apt-get", "install", "-y", "-q", "iptables-persistent"],
                       env={**os.environ, "DEBIAN_FRONTEND": "noninteractive"}, capture_output=True)
    if shutil.which("netfilter-persistent"):
        subprocess.run(["netfilter-persistent", "save"], capture_output=True)
    else:
        warn("port 80: the forward is not persistent here; run `gw url` again after a reboot")


def ensure_dns_desk(ship: Ship) -> None:
    if not ship.has_desk("dns"):
        if not ship.cfg.sponsor:
            raise GwError("this comet has no %dns desk, and no sponsor to install it from")
        info(f"%dns is not on this comet; installing it from {ship.cfg.sponsor}")
        try:
            ship.poke("hood", "kiln-install", f"!>([%dns {ship.cfg.sponsor} %dns])", timeout=600)
        except Exception as e:
            raise GwError(f"could not install %dns: {e}") from e
    if not ship.wait_agent("gw-dns", tries=18, every=10):
        raise GwError("%dns is not running after 3 minutes (still installing from the sponsor, or the "
                      "sponsor is unreachable); run `gw url` again later")


NAME_STRAND = """;<  =bowl:spider  bind:m  get-bowl
=/  tid  ;;(@ta (cat 3 'dns-address-' (scot %uv (sham eny.bowl))))
;<  ~  bind:m  (watch /res [our %spider] /thread-result/[tid])
;<  ~  bind:m
  %^  poke-our  %spider  %spider-start
  !>  ^-  start-args:spider
  [~ [~ tid] [our %dns da+now] %dns-address !>([~ [%if .GWIP]])]
;<  =cage  bind:m  (take-fact /res)
(pure:m !>([p.cage q.q.cage]))
"""


def ensure_domain(ship: Ship) -> str:
    """The ship's groundwire.me name, asking the sponsor for one if it has
    none.  Raises at the first thing that stands in the way."""
    if not ship.cfg.verified:
        raise GwError(f"{ship.cfg.patp} is not verified on chain, so it cannot have a url")
    if not ship.running():
        raise GwError(f"{ship.cfg.patp} is not running; start it first:  gw start {ship.name}")
    ensure_port80(ship.cfg.http_port)
    have = ship.domain()
    if have:
        return have
    ensure_dns_desk(ship)
    ip = public_ip()
    info(f"asking the sponsor to name {ip}")
    try:
        r = ship.khan(NAME_STRAND.replace("GWIP", ip), timeout=300)
    except Exception as e:
        raise GwError(f"the naming thread did not finish: {e}") from e
    # [p=mark q=noun]; %thread-done carries the dns-address result
    try:
        tag = N.from_tas(r[0]) if isinstance(r, tuple) else ""
    except Exception:
        tag = ""
    if tag != "thread-done":
        raise GwError(f"the naming thread answered %{tag or '?'} rather than a name; try `gw url` again")
    name = _domain_from_noun(r) or ship.domain()
    if not name:
        raise GwError("the sponsor gave no name; try `gw url` again later")
    return name


def _domain_from_noun(n) -> str:
    """Find a turf ending in %me inside the thread result."""
    found = ""

    def walk(x, depth=0):
        nonlocal found
        if found or depth > 64:
            return
        if isinstance(x, tuple):
            # a turf is a null-terminated list of @ta, TLD first
            try:
                parts = [N.from_tas(k) for k in N.list_iter(x)]
                if parts and parts[0] == "me" and all(p.isalnum() or "-" in p for p in parts):
                    found = ".".join(reversed(parts))
                    return
            except Exception:
                pass
            walk(x[0], depth + 1)
            walk(x[1], depth + 1)

    walk(n)
    return found
