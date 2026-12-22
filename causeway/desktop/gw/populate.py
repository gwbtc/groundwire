"""The setup steps, as code.

They run in three places.

The boot prop holds what a new comet needs once: peer discovery, hi, the
group, and the light client's first peers.  It is one more event at the
end of the boot sequence (vere's --prop-file), and the event starts a
thread.  vere drops what the boot sends out, so the thread sleeps before
its first step: only a live vere wakes it.  A boot happens once, so these
steps need no markers, and a pier that is already there never gets them.

The setup thread holds what the ship can do alone but may have to do
again: the sponsor's attestation, and grubbery at /.  python starts it on
every start with a %spider-inline poke, which returns as soon as %spider
takes it.  It survives a restart of the ship.  %spider kills every thread
when it reloads, on a new %base, and the next start asks again.

Both print one line a step on the ship's console.  Both lean on Gall: a
poke to an agent that is not running yet waits in Gall's queue until the
agent starts, so a step pokes and moves on, with no wait for the ack.

What a thread cannot do stays in python, as Steps: the wallet sweep signs
with a key on this machine, and armillary talks to the grubbery shell
over HTTP.  Each Step has a name, a check and an apply, and prints one
line.

A step that runs once leaves a marker in the pier and is skipped from
then on (delete the marker to re-run it).  A thread step that can fail
after %spider takes the thread has a check, and gets its marker only once
the check says it is done.

Where the step list grows (#174 node defaults, #134 per-app onboarding,
#133 per-agent setup), it grows here.
"""

from __future__ import annotations

import subprocess
import time
from dataclasses import dataclass
from typing import Callable

from . import noun as N
from .cli import info, warn
from .connsock import khan_eval_task
from .layout import ShipConfig, self_argv, spawn_proof
from .ship import Ship, hoon_hex, ip_hoon, strand
from .web import ShipWeb

HI_SHIPS = ("~tyr", "~daplyd")
NOSTR_RELAY = "wss://nos.lol"
GW_GROUP_HOST = "~hodler-lorfeb"
GW_GROUP_NAME = "v769287"
SWEEP_KEEP = 5000
ARMILLARY_REPO = "nisfeb/armillary"
ARMILLARY_REF = "main"
# a cold shell answers late, not never.  On a first boot a request to the
# shell queues behind hatchery's build and its apps starting up, one event
# at a time; forge_create_repo took 96-205 s there, against 33 s warm.
SHELL_WAIT = 600


@dataclass
class Context:
    ship: Ship
    proof: dict | None = None          # the spawn proof, on the mint's first boot
    first_boot: bool = False
    web: ShipWeb | None = None

    def sponsor_pass_hex(self) -> str:
        p = self.proof or spawn_proof(self.ship.name)
        v = (p or {}).get("sponsor_pass_hex", "") or ""
        return v[2:] if v.startswith("0x") else v

    def shipweb(self) -> ShipWeb | None:
        if self.web is None:
            w = ShipWeb(self.ship)
            self.web = w if w.login() else None
        return self.web


@dataclass
class Step:
    name: str
    agent: str                                    # must be running first
    apply: Callable[[Context], str | None]        # returns the line to print, raises to fail
    once: bool = True                             # keep a marker after one success
    first_boot_only: bool = False
    skip: Callable[[Context], bool] | None = None  # nothing to do: decided BEFORE waiting on the ship


# --------------------------------------------------------------- threads --
#
# the helpers every thread gets.  a step pokes with +tell and moves on
# without waiting for the ack: Gall holds a poke to an agent that is not
# running yet until it starts, and a thread that waited on that ack would
# hold up every step behind it.  the ack, or a nack, comes back to %spider
# after the thread has ended, and %spider prints "got agent for
# non-existent" and drops it.  only +home waits for an ack, because it
# retries on a nack.

THREAD_CORE = """\
=>
  |%
  ::  +ask: poke one of our agents, wait for the ack, and give back its nack
  ::
  ::    strandio's +poke-our fails the thread on a nack instead.
  ++  ask
    |=  [dap=term =cage]
    =/  m  (strand ,(unit tang))
    ^-  form:m
    =/  =wire  /gw-setup/[dap]/[p.cage]
    ;<  ~  bind:m  (send-raw-card %pass wire %agent [our dap] %poke cage)
    |=  tin=strand-input:strand
    ?+  in.tin  `[%skip ~]
        ~  `[%wait ~]
    ::
        [~ %agent * %poke-ack *]
      ?.  =(wire wire.u.in.tin)
        `[%skip ~]
      `[%done p.sign.u.in.tin]
    ==
  ::  +tell: poke one of our agents and print .what, without waiting for the ack
  ++  tell
    |=  [what=tape dap=term =cage]
    =/  m  (strand ,~)
    ^-  form:m
    ;<  ~  bind:m  (send-raw-card %pass /gw-setup/[dap]/[p.cage] %agent [our dap] %poke cage)
    (say what)
  ::  +say: one line on the ship's console
  ++  say
    |=  msg=tape
    =/  m  (strand ,~)
    ^-  form:m
    %-  (slog leaf+"gw setup: {msg}" ~)
    (pure:m ~)
  ::  +home: ask %grubbery for / until its shell is up, .n more times
  ::
  ::    %grubbery nacks %bind-root until the shell's router grub is up,
  ::    which on a first boot is some minutes after the agent starts.
  ++  home
    |=  n=@ud
    =/  m  (strand ,~)
    ^-  form:m
    ;<  err=(unit tang)  bind:m  (ask %grubbery noun+!>(%bind-root))
    ?~  err
      (say "home: / opens grubbery's launcher; Landscape stays at /apps/landscape")
    ?:  =(0 n)
      (say "home: %grubbery refused / for half an hour: its shell is not up")
    ;<  ~  bind:m  (sleep ~s10)
    (home (dec n))
  ::  +connect: hand the light client its peers, 25 at a time
  ++  connect
    |=  ips=(list @ux)
    =/  m  (strand ,~)
    =|  n=@ud
    |-  ^-  form:m
    ?~  ips  (say "peers: handed {<n>} addresses to the light client")
    ;<  err=(unit tang)  bind:m
      (ask %bitcoin-client bitcoin-client-action+!>([%connect-peer %ipv4 i.ips 8.333]))
    ;<  ~  bind:m
      ?.  =(24 (mod n 25))  (pure:(strand ,~) ~)
      (sleep ~s10)
    $(ips t.ips, n +(n))
  --
"""


def _tell(what: str, agent: str, mark: str, vase: str) -> str:
    return f';<  ~  bind:m  (tell "{what}" %{agent} [%{mark} {vase}])\n'


@dataclass
class ShipStep:
    name: str
    hoon: Callable[[Context], str]                # the step's lines of the strand
    once: bool = True
    done: Callable[[Ship], bool] | None = None    # ask the ship; the marker waits for a yes


def sponsor_hoon(ctx: Context) -> str:
    h = ctx.sponsor_pass_hex()
    if not h:
        return ';<  ~  bind:m  (say "sponsor: no attestation in the proof; the Gevulot app can take one later")\n'
    return (_tell("sponsor: attestation sent to %gevulot", "gevulot", "noun", f"!>([%ingest-peer {hoon_hex(h)}])")
            + _tell("sponsor: broadcast asked of %gevulot", "gevulot", "noun", "!>([%distribute ~])")
            + _tell("sponsor: %gw-btc asked to index from our spawn block", "gw-btc", "noun",
                    "!>([%index-origin %from-spawn 0 %causeway])"))


def grubbery_home_hoon(ctx: Context) -> str:
    return ";<  ~  bind:m  (home 180)\n"


def grubbery_has_home(ship: Ship) -> bool:
    """Whether eyre sends / to %grubbery."""
    return ship.khan(
        "=/  bin  .^  (list [=binding:eyre duct=* =action:eyre])\n"
        "           %e  /(scot %p our)/bindings/(scot %da now)\n"
        "         ==\n"
        "%-  pure:m\n"
        "!>  ^-  ?\n"
        "%+  lien  bin\n"
        "|=  [=binding:eyre duct=* =action:eyre]\n"
        "&(=([~ /] binding) =([%app %grubbery] action))\n") == 0


# off for now: the relay poke, kept for when nostrill wants it again
# def nostr_relay_hoon(ctx: Context) -> str:
#     j = json.dumps({"rela": {"add": NOSTR_RELAY}})
#     return _tell(f"nostr: relay {NOSTR_RELAY}", "nostrill", "json",
#                  f"!>((need (de:json:html '{j}')))")


SHIP_STEPS: list[ShipStep] = [
    ShipStep("sponsor", sponsor_hoon, once=False),
    ShipStep("grubbery-home", grubbery_home_hoon, done=grubbery_has_home),
    # ShipStep("nostr-relay", nostr_relay_hoon),
]


def thread_hoon(ctx: Context, steps: list[ShipStep]) -> str:
    """The strand for *steps*, as a $shed:khan.  ``our`` comes from the
    launcher's subject."""
    return ("=/  m  (strand ,vase)\n^-  form:m\n" + THREAD_CORE
            + "".join(s.hoon(ctx) for s in steps)
            + "(pure:m !>(~))\n")


def launcher_hoon(tid: str, shed: str) -> str:
    """A strand that starts *shed* under %spider as *tid* and returns at
    once: 'started', or 'running' when an earlier start's *tid* is still
    at work (a thread outlives a restart of the ship)."""
    return (
        ";<  =beak  bind:m  get-beak\n"
        ";<  live=(list (list @ta))  bind:m  (scry (list (list @ta)) /gx/spider/tree/noun)\n"
        f"?:  (lien live |=(y=(list @ta) =(y ~['{tid}'])))\n"
        "  (pure:m !>('running'))\n"
        "=/  sed=shed:khan\n" + shed +
        f";<  ~  bind:m  (poke-our %spider %spider-inline !>(`inline-args`[~ `'{tid}' beak sed]))\n"
        "(pure:m !>('started'))\n")


def confirm(ctx: Context) -> None:
    """Mark the thread steps that the ship says are done.  One that is not
    keeps no marker, so the next start sends it again."""
    for s in SHIP_STEPS:
        if s.done is None or ctx.ship.marker(s.name).exists():
            continue
        try:
            if s.done(ctx.ship):
                ctx.ship.mark(s.name)
        except Exception:                            # noqa: BLE001 - no answer is not a yes
            continue


def launch(ctx: Context, log: Callable[[str], None] | None = None) -> None:
    """Start the setup thread on the ship and return; its lines go to the
    ship's console, not here."""
    say = log or info
    fail = log or warn
    confirm(ctx)
    steps = [s for s in SHIP_STEPS
             if not (s.once and ctx.ship.marker(s.name).exists())]
    if not steps:
        return
    tid = "gw-setup"
    try:
        r = ctx.ship.khan(launcher_hoon(tid, thread_hoon(ctx, steps)), timeout=300)
    except Exception as e:                           # noqa: BLE001 - every step is optional
        fail(f"{tid}: {e}; next start")
        return
    if N.from_cord(r) == "running":
        say(f"{tid}: still at work from an earlier start; left alone")
        return
    for s in steps:
        if s.once and s.done is None:
            ctx.ship.mark(s.name)
    say(f"{tid}: started on the ship: " + ", ".join(s.name for s in steps))


# ------------------------------------------------------------- boot prop --

def boot_hoon(cfg: ShipConfig, ips: list[str]) -> str:
    """The boot prop's strand.  The first sleep ends when vere is live.  The
    second lets first_boot() hand the ship to the service manager, which
    restarts it, before the light client dials anyone."""
    on = cfg.peer_discovery
    steps = _tell(f"peer discovery: %gevulot told to {'accept' if on else 'ignore'} the sponsor's pushes",
                  "gevulot", "noun", f"!>([%set-receive {'%.y' if on else '%.n'}])")
    for who in HI_SHIPS:
        steps += _tell(f"hi: sent to {who}", "hood", "helm-send-hi", f"!>([{who} ''])")
    steps += _tell(f"groups: asked to join {GW_GROUP_HOST}/{GW_GROUP_NAME}", "groups", "group-join",
                   f"!>([[{GW_GROUP_HOST} %{GW_GROUP_NAME}] &])")
    if ips:
        steps += (";<  ~  bind:m  (sleep ~m1)\n"
                  f";<  ~  bind:m  (connect ~[{' '.join(ip_hoon(ip) for ip in ips)}])\n")
    return strand(THREAD_CORE + ";<  ~  bind:m  (sleep ~s1)\n" + steps + "(pure:m !>(~))\n")


def boot_prop(cfg: ShipConfig, ips: list[str]) -> bytes:
    """A jammed [%prop name %hind (list ovum)] for vere's --prop-file: one
    event, which has %khan run the strand.  A strand that fails costs its
    steps; an event the ship cannot read would cost the boot."""
    event = (N.path("k", "gw-setup"), khan_eval_task(boot_hoon(cfg, ips)))
    return N.jam((N.tas("prop"), (N.tas("gw-setup"), (N.tas("hind"), N.nlist([event])))))


# ---------------------------------------------------------------- steps --

def _shell_desks(ctx: Context) -> ShipWeb:
    """The shell's forge named and its stock desks (the hatchery holds the
    Wallet) synced.  Raises when it is not there yet."""
    web = ctx.shipweb()
    if web is None:
        raise RuntimeError("no web login to the comet yet")
    forge = ""
    for _ in range(30):
        forge = web.forge_root()
        if forge:
            break
        time.sleep(10)
    if not forge:
        raise RuntimeError("the shell's forge is not up after five minutes")
    if not web.forge_awake():
        web.post_json("/grubbery/tiles/permits/refresh", {"full": True})
        for _ in range(24):
            if web.forge_awake():
                break
            time.sleep(5)
        else:
            raise RuntimeError("the shell's forge still has no name after the registry rebuild")
    if web.stock_synced("hatchery"):
        return web
    web._req("POST", web.base + "/grubbery/tiles/desks/sync-defaults")
    for _ in range(60):
        if web.stock_synced("hatchery"):
            return web
        time.sleep(10)
    raise RuntimeError("the hatchery has not synced in ten minutes")


def _change_key(ctx: Context):
    return ctx.ship.cfg.mint_dir / f"{ctx.ship.cfg.patp.lstrip('~')}-change.key.json"


def wallet_sweep(ctx: Context) -> str | None:
    key = _change_key(ctx)
    if not key.exists() or key.stat().st_size == 0:
        return None                              # nothing to move: not a mint, or done
    web = _shell_desks(ctx)
    addr = ""
    for _ in range(3):
        addr = web.wallet_receive_address()
        if addr:
            break
        time.sleep(10)
    if not addr:
        raise RuntimeError("the Wallet gave no address yet; the leftover stays with the phrase")
    r = subprocess.run(self_argv() + ["causeway", "sweep", "--key-file", str(key), "--to", addr,
                                      "--keep", str(SWEEP_KEEP)],
                       capture_output=True, text=True, timeout=600)
    tail = (r.stdout + r.stderr).strip().splitlines()[-1:] or [""]
    if r.returncode == 0 and not key.exists():
        return f"wallet: leftover sats moved to the comet's Wallet ({addr})"
    raise RuntimeError(f"the sats did not move this time: {tail[0]}")


def _shell_tool(web: ShipWeb, name: str, args: dict, path: str = "") -> str:
    """A tool call that gives a cold shell SHELL_WAIT to answer, and asks
    once more if it still has not.  A request that times out is not lost:
    its run carries on in the shell without us, and the tools asked here
    answer a repeat with "already exists" or an up-to-date pull."""
    for _ in range(2):
        try:
            return web.grub_tool(name, args, path, timeout=SHELL_WAIT)
        except TimeoutError:
            continue
    raise RuntimeError(f"{name}: the shell gave no answer in {2 * SHELL_WAIT // 60} minutes")


def armillary(ctx: Context) -> str | None:
    web = _shell_desks(ctx)
    forge = web.forge_root()
    res = _shell_tool(web, "forge_create_repo",
                      {"name": "armillary", "remote": ARMILLARY_REPO, "ref": ARMILLARY_REF},
                      f"{forge}/tools")
    if res.startswith("error:") and "already" not in res:
        raise RuntimeError(f"forge_create_repo: {res}")
    web.post_json("/grubbery/forge/api/config",
                  {"repo": "armillary.git_repo", "origin": ARMILLARY_REPO, "ref": ARMILLARY_REF, "poll": 15},
                  SHELL_WAIT)
    pulled = ""
    for _ in range(30):
        pulled = _shell_tool(web, "git_cmd", {"path": f"{forge}/repos/armillary.git_repo", "command": "pull"},
                             f"{forge}/tools")
        if any(k in pulled for k in ("up to date", "loned", "new object", "Fast-forward")):
            break
        time.sleep(10)
    res = _shell_tool(web, "create_desk",
                      {"name": "armillary", "source": f"{forge}/repos/armillary.git_repo/data/tree/code"})
    if res.startswith("error:") and "already" not in res:
        st, body = web.get("/grubbery/ball/apps/shell/desks?raw=1", SHELL_WAIT)
        if b'"armillary.desk"' not in body:
            raise RuntimeError(f"create_desk: {res}")
    web.post_json("/grubbery/api/poke/apps/shell/desks/armillary.desk/source.json?blot=/json",
                  {"code": "@forge/repos/armillary.git_repo/data/tree/code"}, SHELL_WAIT)
    app = None
    for _ in range(60):
        asks = web.get_json("/apps/grubbery/asks.json", SHELL_WAIT) or []
        for a in asks if isinstance(asks, list) else []:
            if str(a.get("app", "")).endswith("/armillary.armillary_app"):
                app = a
                break
        if app:
            break
        time.sleep(10)
    if not app:
        return "armillary: installed; approve its permission ask from the shell's home page"
    web.post_json("/apps/grubbery/permits", {
        "action": "approve-weir", "app": app["app"], "picks": {},
        "granted": {k: app.get(k, []) for k in ("poke", "peek", "make")}}, SHELL_WAIT)
    web.post_json("/apps/grubbery/permits/refresh", {"full": True}, SHELL_WAIT)
    web.post_json("/apps/grubbery/permits/reload", {"app": app["app"]}, SHELL_WAIT)
    for _ in range(18):
        st, _ = web.get("/apps/armillary", SHELL_WAIT)
        if st == 200:
            return "armillary: on the comet at /apps/armillary"
        time.sleep(10)
    return "armillary: installed and granted; /apps/armillary does not answer yet"


def _no_change_key(ctx: Context) -> bool:
    key = _change_key(ctx)
    return not key.exists() or key.stat().st_size == 0


STEPS: list[Step] = [
    Step("wallet-sweep", "gw-btc", wallet_sweep, once=False, skip=_no_change_key),
    Step("armillary", "gw-btc", armillary),
]


def run(ctx: Context, only: set[str] | None = None, log: Callable[[str], None] | None = None) -> None:
    """Run the python steps.  Each prints one line; with *log*, the lines go there
    instead (the mint keeps them out of the terminal)."""
    say = log or info
    fail = log or warn
    for s in STEPS:
        if only and s.name not in only:
            continue
        if s.first_boot_only and not ctx.first_boot:
            continue
        marker = ctx.ship.marker(s.name)
        if s.once and marker.exists():
            continue
        if s.skip and s.skip(ctx):
            continue
        if not ctx.ship.wait_agent(s.agent, tries=18, every=10):
            fail(f"{s.name}: %{s.agent} is not running after 3 minutes; next start")
            continue
        try:
            line = s.apply(ctx)
        except Exception as e:                       # noqa: BLE001 - every step is optional
            fail(f"{s.name}: {e}; next start")
            continue
        if line:
            say(line)
        if s.once:
            ctx.ship.mark(s.name)
