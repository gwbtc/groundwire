"""The subcommands.  Each prints one line per step, one line per failure
with the command to run next, and exits."""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import time
from pathlib import Path

from . import completion, domain, net, peers, populate, release, service
from . import noun as N
from .cli import ACCENT, BOLD, NC, LogWindow, good, info, kv, step, warn
from .layout import (GW_DIR, GwError, ShipConfig, boot_feed, ensure_layout, find_ship, foreign_pier,
                     list_ships, mint_dir, minted_ships, pick_ship, pill_file, platform_tag, release_info, self_argv, spawn_proof,
                     validate_patp, vere_bin)
from .ship import GoofError, Ship, strand

MIN_FREE_GB = 20
RESEED = 300        # seconds without a peer before handing over more addresses
# set when gw has just installed a release and started over as the new gw
REEXEC = "GW_RELEASE_READY"


# ----------------------------------------------------------- which ship --

def _ships(running: bool) -> list[str]:
    return [s for s in list_ships() if Ship(ShipConfig.load(s)).running() == running]


def _any_ship(who: str | None) -> Ship:
    return Ship(pick_ship(who, list_ships, "no comets here; mint one with `gw mint`"))


def _running_ship(who: str | None) -> Ship:
    """A ship to stop or ask something of.  One that is named need not run."""
    return Ship(pick_ship(who, lambda: _ships(running=True), "no comet is running"))


def _up_ship(who: str | None) -> Ship:
    ship = _running_ship(who)
    if not ship.running():
        raise GwError(f"{ship.cfg.patp} is not running; start it first:  gw start {ship.name}")
    return ship


def _startable() -> list[str]:
    return _ships(running=False) + minted_ships()


def _ship_to_start(args) -> Ship:
    none = "every comet is running" if list_ships() else "no comets here; mint one with `gw mint`"
    # a feed from elsewhere boots a ship nothing here knows
    if args.comet and args.feed_file:
        try:
            find_ship(args.comet, whole=True)
        except GwError:
            return Ship(ShipConfig.load(validate_patp(args.comet)))
    return Ship(pick_ship(args.comet, _startable, none))


# ------------------------------------------------------------------ install --

def cmd_install(args) -> int:
    ensure_layout()
    tag = release.install(args.tag, args.sha256, args.from_file, args.redownload,
                          prerelease=args.prerelease)
    on_path = release.ensure_on_path()
    completion.install()
    # the website's installer says what happens next itself
    if os.environ.get("GW_INSTALLER"):
        return 0
    good(f"Installed {tag}")
    if not on_path:
        info("Open a new terminal to use gw")
    info("Mint a new comet:       gw mint")
    info("Start a comet you have:  gw start <name>")
    return 0


def _become_installed_gw(argv: list[str]) -> None:
    """Carry on as the gw just installed.  A frozen gw loads its modules out
    of its own file as it goes, and that file has been replaced."""
    if not getattr(sys, "frozen", False):
        return
    gw = GW_DIR / "bin" / "gw"
    sys.stdout.flush()
    env = dict(os.environ, **{REEXEC: "1", "PYINSTALLER_RESET_ENVIRONMENT": "1"})
    os.execve(gw, [str(gw)] + argv, env)


def _preflight(new_pier: bool) -> None:
    free = _free_gb(GW_DIR)
    if free is not None:
        if new_pier and free < MIN_FREE_GB:
            raise GwError(f"only {free} GB free where {GW_DIR} lives; {MIN_FREE_GB} GB is the minimum "
                          "(a synced pier is ~2.2 GB and a full disk wedges the comet mid-write)")


def _free_gb(p: Path) -> int | None:
    while not p.exists() and p != p.parent:
        p = p.parent
    try:
        st = os.statvfs(p)
    except OSError:
        return None
    return int(st.f_bavail * st.f_frsize / (1 << 30))


def _need_release() -> None:
    if not vere_bin().exists():
        raise GwError(f"no release under {GW_DIR}; run `gw install` first")


# --------------------------------------------------------------------- mint --

def cmd_mint(args) -> int:
    ensure_layout()
    if REEXEC not in os.environ and (args.tag or args.prerelease or not vere_bin().exists()):
        step("Installing the release")
        before = release.installed(platform_tag())
        tag = release.install(args.tag or "latest", prerelease=args.prerelease)
        good(f"Installed {tag}")
        if tag != before:
            _become_installed_gw(sys.argv[1:])
    _need_release()
    _preflight(new_pier=True)
    pill_file()                     # before a mint that could not boot
    from .mint import mint
    return mint(args)


# ---------------------------------------------------------- boot and start --

def first_boot(cfg: ShipConfig, feed: str, proof: dict | None, wait: bool, pill: str = "",
               gateway: str = "", vps: bool = False) -> int:
    """Boot a new pier from the pill and the feed, then do what every start
    does."""
    ship = Ship(cfg)
    if ship.exists:
        raise GwError(f"{ship.pier} already exists; `gw start {cfg.name}` restarts it")
    boot_pill = pill_file(pill)
    step("Booting your comet ")
    cfg.http_port = _free_http_port(cfg.http_port)
    ship.log.parent.mkdir(parents=True, exist_ok=True)
    ship.log.write_text("")
    # the first boot is a plain process: the service unit takes over once the
    # pier exists, with the restart form (no -c/-w/-G/-B)
    with LogWindow(ship.log, from_start=True) as window:
        ship.spawn_detached(ship.fresh_argv(feed, boot_pill, gateway))
        ship.wait_pier()
        ship.settle()
        window.path = ship.log
        cfg.save()
        _wait_and_check(ship, quiet=True)
        ship.mark("docked")             # vere did, as it booted
        if service.kind() != "detached":
            # hand the running pier to the service manager: stop the bootstrap
            # process, then let the unit start it (one short replay)
            if not ship.terminate():
                raise GwError("the comet did not stop after its first boot; leaving it as it is. "
                              f"Run `gw stop {cfg.name}` and `gw start {cfg.name}` later, so that it "
                              "restarts by itself.")
            service.start(ship)
            _wait_and_check(ship, quiet=True)
    good("Your comet is up")
    return _after_start(ship, proof=proof, first_boot=True, wait=wait, vps=vps)


def cmd_start(args) -> int:
    ensure_layout()
    _need_release()
    ship = _ship_to_start(args)
    cfg = ship.cfg
    if not ship.exists:
        feed = _read(args.feed_file or boot_feed(cfg.name)).strip()
        if not feed.startswith("0w"):
            raise GwError("the feed must be a @uw atom (0w...), the one `gw mint` wrote")
        proof = _proof(args.proof) if args.proof else spawn_proof(cfg.name)
        cfg.read_proof(proof or {})
        _set_from_args(cfg, args)
        _keep_proof(cfg, args.proof)
        return first_boot(cfg, feed, proof, wait=not args.dont_wait, pill=args.pill,
                          gateway=args.gateway, vps=args.vps)
    _set_from_args(cfg, args)
    return _start_pier(ship, wait=not args.dont_wait, vps=args.vps, detached=args.detached)


def _start_pier(ship: Ship, wait: bool, vps: bool = False, detached: bool = False) -> int:
    """Start a ship that has a pier, and do what every start does."""
    cfg = ship.cfg
    info(f"Starting {cfg.patp}")
    if ship.running():
        info(f"already running (pid {ship.king_pid() or ship.serf_pid()})")
    else:
        cfg.http_port = _free_http_port(cfg.http_port)
        ship.ensure_docked()
        if detached:
            ship.settle()
            ship.spawn_detached(ship.restart_argv())
        else:
            service.start(ship)
    cfg.save()
    with LogWindow(ship.log):
        _wait_and_check(ship, quiet=True)
    good(f"{cfg.patp} is up at {_ship_url(ship)}")
    return _after_start(ship, proof=None, first_boot=False, wait=wait, vps=vps)


def _read(path) -> str:
    try:
        return Path(path).expanduser().read_text()
    except (OSError, ValueError) as e:
        raise GwError(f"could not read {path}: {getattr(e, 'strerror', None) or e}") from e


def _proof(path: str) -> dict:
    try:
        return json.loads(_read(path))
    except ValueError as e:
        raise GwError(f"{path} is not a spawn proof") from e


def _keep_proof(cfg: ShipConfig, proof: str) -> None:
    """Put a proof from elsewhere with the mint's files, which the first boot
    moves into the pier."""
    if not proof or spawn_proof(cfg.name):
        return
    mint_dir().mkdir(mode=0o700, parents=True, exist_ok=True)
    dest = mint_dir() / f"{cfg.name}-spawn.proof.json"
    with open(dest, "w", opener=lambda p, f: os.open(p, f, 0o600)) as fh:
        fh.write(_read(proof))


def _set_from_args(cfg: ShipConfig, args) -> None:
    for k in ("ames_port", "loom"):
        if getattr(args, k):
            setattr(cfg, k, getattr(args, k))
    if args.port:
        cfg.http_port = args.port


def _wait_and_check(ship: Ship, quiet: bool = False) -> None:
    """Wait for the comet to answer and check it booted as the identity we
    asked for.  *quiet* says nothing on success."""
    ship.wait_up()
    our = ship.our(120)
    if not our:
        if not quiet:
            warn("could not read the comet's identity back over the control socket")
    elif our != ship.cfg.patp:
        raise GwError(f"THE COMET THAT CAME UP IS NOT THE ONE YOU ASKED FOR.\n    asked for : {ship.cfg.patp}"
                      f"\n    booted as : {our}\n    The pier at {ship.pier} holds the wrong identity; "
                      "nothing here will delete it for you.")
    elif not quiet:
        good(f"up as {our}")


def _after_start(ship: Ship, proof: dict | None, first_boot: bool, wait: bool, vps: bool) -> int:
    # the setup steps write to a log, not the terminal: none of them is
    # anything the user has to act on now
    # the ship's own log scrolls by meanwhile, so a long step shows its work
    # a first boot ends an onboarding and looks like it; any other start is
    # one line a step
    heading, who = (step, "your comet") if first_boot else (info, ship.cfg.patp)
    heading(f"Setting up {who}")
    log = _setup_log(ship)
    ctx = populate.Context(ship=ship, proof=proof, first_boot=first_boot)
    with LogWindow(ship.log):
        populate.run(ctx, only={"peer-discovery", "sponsor", "hi"}, log=log)
        if not ship.has_desk("node"):
            log("this release has no %node desk: the comet is up, but it cannot reach Bitcoin")
        else:
            have = ship.peer_count() if not first_boot else 0
            if have and have >= 8:
                # a restart keeps its peers; an address handed over twice
                # is wasted (the client blacklists a burned seed for days)
                log(f"the light client already has {have} peers; not re-seeding")
            else:
                try:
                    n = peers.seed(ship, log=log)
                    log(f"handed {n} peer addresses to the light client")
                except Exception as e:                       # noqa: BLE001
                    log(f"peer seeding: {e}")
        populate.run(ctx, only={"grubbery-home", "nostr-relay", "gw-group", "wallet-sweep",
                                "armillary", "chorus-mcp"},
                     log=log)
    good(f"{who[0].upper()}{who[1:]} is set up")
    if vps:
        heading(f"Getting {who} a url")
        try:
            good(f"https://{domain.ensure_domain(ship)}  (the certificate follows within minutes)")
        except GwError as e:
            warn(str(e))            # the ship is up regardless
    rc = 0
    if wait:
        try:
            rc = watch_sync(ship, heading)
        except KeyboardInterrupt:
            # the ship keeps running
            print()
    if first_boot:
        _summary(ship)
    return rc


def _setup_log(ship: Ship):
    """A logger that appends timestamped lines to the pier's setup.log."""
    path = ship.pier / "setup.log"

    def log(msg: str) -> None:
        try:
            with open(path, "a") as fh:
                fh.write(time.strftime("%Y-%m-%dT%H:%M:%S ") + str(msg) + "\n")
        except OSError:
            pass
    return log


def _free_http_port(port: int) -> int:
    import socket
    for p in range(port, port + 50):
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
            # bind as vere does, on every address with SO_REUSEADDR: the
            # connections a stopped comet closed linger in TIME_WAIT on its
            # port for a minute, and they stop a plain bind but not vere's
            s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
            try:
                s.bind(("0.0.0.0", p))
            except OSError:
                continue
            return p
    raise GwError(f"no free TCP port in {port}-{port + 49} for the comet's web server")


# what the ship serves, for the summary: (what you can do, url path)
APPS = [
    ("Manage your identity and peers", "/apps/gevulot"),
    ("Group chats and DMs", "/apps/groups"),
    ("Use Nostr", "/apps/nostrill"),
    ("Manage your apps", "/apps/grubbery"),
]


def _summary(ship: Ship) -> None:
    """The installer's exit message."""
    url = _ship_url(ship)
    on_path = release.ensure_on_path()

    def heading(text: str) -> None:
        print(f"\n{BOLD}{text}{NC}")

    print()
    print(f"{ACCENT}{BOLD}Running your comet{NC}")

    heading("Open your comet in a browser")
    print(url)
    print("Log in with the code that `gw code` copies")

    heading("Run your comet")
    if not on_path:
        print("Open a new terminal first, so your shell can find gw")
    print("gw status   how your comet is doing")
    print("gw stop     stop your comet")
    print("gw start    start it again")
    if service.restarts(ship):
        print("Your comet starts again by itself after a reboot")
    elif service.kind() != "detached":
        print("To start your comet again by itself after a reboot, set `restart = true`")
        print(f"in {ship.cfg.path} and run `gw restart`")

    heading("What you can do")
    for what, path in APPS:
        print(f"- {what} at {url}{path}")

    heading("Use your comet with an AI agent")
    print(f"Connect your agent to {url}/mcp")
    print()


def _ship_url(ship: Ship) -> str:
    """The comet's groundwire.me name if it has one, else localhost.  Eyre
    holds the name once it is bound, so ask eyre."""
    dom = ship.domain(20)
    return f"https://{dom}" if dom else f"http://localhost:{ship.cfg.http_port}"


# --------------------------------------------------------------------- stop --

def cmd_stop(args) -> int:
    if args.comet:
        _stop(_booted_ship(args.comet))
        return 0
    running = _ships(running=True)
    if not running:
        info("no comet is running")
    for name in running:
        _stop(Ship(ShipConfig.load(name)))
    return 0


def cmd_restart(args) -> int:
    ship = _booted_ship(args.comet)
    _need_release()
    _stop(ship)
    return _start_pier(ship, wait=False)


def _booted_ship(who: str | None) -> Ship:
    ship = _running_ship(who)
    if not ship.exists:
        raise GwError(f"{ship.cfg.patp} has not been booted; gw start {ship.name} boots it")
    return ship


def _stop(ship: Ship) -> None:
    info(f"Stopping {ship.cfg.patp}")
    if not ship.running():
        service.stop(ship)          # or the service manager may start it again
        info("not running")
    elif service.stop(ship):
        good("stopped; the pier is untouched")
    else:
        raise GwError(f"vere (pid {ship.king_pid()}) is still running and holds the pier; "
                      "do not start another comet on it")


# ------------------------------------------------------------------- status --

def cmd_status(args) -> int:
    ship = _any_ship(args.comet)
    cfg = ship.cfg
    d = ship.status()
    d["service"] = service.state(ship)
    if args.json:
        print(json.dumps(d, indent=2))
        return 0
    info(f"Status of {cfg.patp}")
    kv("Release", d["release"] or "?")
    kv("Pier", ship.pier)
    kv("Log", d["log"])
    kv("Vere", 'pid %s' % (d['king'] or d['serf']) if d['running'] else 'not running')
    kv("Starts after a reboot", "yes" if service.restarts(ship) else "no")
    if d.get("event_log_age_s") is not None:
        kv("Event log", f"{d['event_log_age_s']}s since the last write")
    if d["running"] and d.get("answers"):
        kv("Identity", d.get('identity') or '?')
        s = d.get("synced")
        kv("Synced", 'yes' if s else 'no' if s is False else 'unknown (no %bitcoin-client answer)')
        if d.get("best_block") is not None:
            kv("Best block", d['best_block'])
        if d.get("peers") is not None:
            kv("Peers", d['peers'])
        if d.get("ready") is not None:
            kv("%gw-btc", d['ready'])
    elif d["running"]:
        info("the comet is up but not answering its control socket yet (booting, or very busy)")
    kv("Web", f"http://127.0.0.1:{cfg.http_port}" + (f"   https://{d['domain']}" if d["domain"] else ""))
    if args.watch and d["running"]:
        return watch_sync(ship)
    return 0


def watch_sync(ship: Ship, heading=info) -> int:
    """Print a line a minute until the light client has block headers and
    filter headers at the tip."""
    heading("Syncing with Bitcoin")
    tip = _chain_tip()
    start = seeded = time.time()
    prev = prev_t = 0
    while True:
        synced = ship.synced()
        height = ship.best_block()
        npeers = ship.peer_count()
        el = int(time.time() - start)
        line = f"[{el // 3600:02d}:{el % 3600 // 60:02d}:{el % 60:02d}] block {height or '?'}"
        if tip:
            line += f" of {max(tip, height or 0)}"
        line += f", {npeers if npeers is not None else '?'} peers"
        if height and prev and height > prev and time.time() > prev_t:
            per_min = (height - prev) * 60 / (time.time() - prev_t)
            if tip and per_min > 0 and tip > height:
                line += f", about {int((tip - height) / per_min)} min left"
        if height:
            prev, prev_t = height, time.time()
        if synced:
            good("Synced")
            return 0
        info(line)
        if npeers == 0 and time.time() - seeded > RESEED:
            seeded = time.time()
            try:
                n = peers.seed(ship, batches=1, log=lambda msg: None)
                info(f"no peers; handed the light client {n} more addresses")
            except Exception as e:                           # noqa: BLE001
                info(f"no peers, and no more addresses to hand over: {e}")
        time.sleep(60)


def _chain_tip() -> int | None:
    try:
        with net.urlopen("https://mempool.space/api/blocks/tip/height", timeout=6) as r:
            return int(r.read().decode().strip())
    except Exception:
        return None


# --------------------------------------------------------------------- code --

def cmd_code(args) -> int:
    ship = _up_ship(args.comet)
    code = ship.code(90)
    if not code:
        raise GwError("could not read the code from the comet (it may still be booting); try again in a minute")
    if args.json:
        print(json.dumps({"ship": ship.cfg.patp, "code": code}))
    elif _copy(code):
        good(f"copied the login code for {ship.cfg.patp}")
    else:
        print(code)
    return 0


CLIPBOARDS = (["pbcopy"], ["wl-copy"], ["xclip", "-selection", "clipboard"], ["xsel", "--clipboard", "--input"],
              ["clip.exe"])


def _copy(text: str) -> bool:
    """To the clipboard.  False when there is none, as on a server."""
    for cmd in CLIPBOARDS:
        if not shutil.which(cmd[0]):
            continue
        try:
            # xclip stays behind to serve the clipboard: give it no pipe to hold
            r = subprocess.run(cmd, input=text.encode(), timeout=5,
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        except (OSError, subprocess.SubprocessError):
            continue
        if r.returncode == 0:
            return True
    return False


# -------------------------------------------------------------------- agent --

def cmd_agent(args) -> int:
    from . import agents
    agent = agents.AGENTS[args.agent_cmd]
    exe = agent.find()
    if not exe:
        raise GwError(f"{agent.name} is not installed here; `gw agent` lists the agents on this machine")
    ship = _agent_ship(args.comet)
    skills = "update" if args.update_skills else "install" if args.skills else ""
    return {"claude": _agent_claude}[agent.name](ship, exe, skills)


def _agent_ship(who: str | None) -> Ship:
    """An comet in ~/.groundwire or any pier named by its path."""
    cfg = foreign_pier(who) if who and os.sep in who else None
    if not cfg:
        return _up_ship(who)
    ship = Ship(cfg)
    if not ship.running() or not cfg.http_port:
        raise GwError(f"nothing is running on {cfg.pier}")
    cfg.urbit_id = ship.our(60)
    if not cfg.urbit_id:
        raise GwError(f"{cfg.pier} does not answer on {ship.sock}")
    return ship


def _agent_claude(ship: Ship, claude: str, skills: str) -> int:
    from . import agents
    from .web import ShipWeb
    if not ship.agent_running("mcp-server"):
        raise GwError(f"{ship.cfg.patp} has no %mcp-server running; see https://github.com/gwbtc/urbit-mcp")
    web = ShipWeb(ship)
    # claude runs on this machine, so it reaches the comet on localhost,
    # where the certificate of a groundwire.me name would not fit
    if not web.login() or not web.base.startswith("http://"):
        raise GwError(f"could not log in to {ship.cfg.patp} on port {ship.cfg.http_port}")
    cookie = next((f"{c.name}={c.value}" for c in web.jar if c.name.startswith("urbauth-")), "")
    if not cookie:
        raise GwError(f"{ship.cfg.patp} gave no login cookie")
    name = agents.mcp_name(ship.cfg.pier.name)
    url = f"http://localhost:{ship.cfg.http_port}/mcp"
    agents.claude_add_mcp(claude, name, url, cookie)
    good("added mcp server")
    info(f"server id: {name}")
    info(f"server url: {url}")
    if skills:
        _claude_skills(update=skills == "update")
    info("restart claude code to pick these up")
    return 0


def _claude_skills(update: bool) -> None:
    """Install the urbit skills claude lacks. To update, compare the copies
    gw put in claude's skills folder with the newest, and replace those that
    differ. A skill that is a link, or that comes from a plugin, is not
    ours to replace."""
    from . import agents
    dest = agents.claude_dir() / "skills"
    names = agents.URBIT_SKILLS
    missing = [n for n in names if not agents.has_skill(n)]
    ours = [n for n in names if update and n not in missing
            and (dest / n).is_dir() and not (dest / n).is_symlink()]
    for n in names:
        if update and n not in missing + ours:
            info(f"{n} is a link or comes from a plugin; leaving it alone")
    if not missing + ours:
        info("claude has the urbit skills already" + ("" if update else "; --update-skills gets the newest"))
        return
    before = {n: agents.skill_hash(agents.skill_on_disk(dest / n)) for n in ours}
    newest = agents.read_skills(agents.fetch_skills(), tuple(missing + ours))
    changed = [n for n in ours if agents.skill_hash(newest[n]) != before[n]]
    for n in missing + changed:
        agents.write_skill(dest, n, newest[n])
    if missing:
        good(f"installed in {dest}: {', '.join(missing)}")
    if changed:
        good(f"updated in {dest}: {', '.join(changed)}")
    if ours and not changed:
        good("claude's urbit skills are up to date")


# ------------------------------------------------------------------- comets --

def cmd_comets(args) -> int:
    rows = []
    for name in list_ships():
        cfg = ShipConfig.load(name)
        ship = Ship(cfg)
        running = ship.running()
        dom = ship.domain(5) if running and ship.answers(5) else ""
        rows.append([name, "running" if running else "stopped", f"port {cfg.http_port}",
                     f"https://{dom}" if dom else ""])
    rows += [[name, "not booted", "", ""] for name in minted_ships()]
    if not rows:
        info("no comets here; mint one with `gw mint`")
    widths = [max(len(row[i]) for row in rows) for i in range(4)] if rows else []
    for row in rows:
        print("  ".join(col.ljust(w) for col, w in zip(row, widths)).rstrip())
    return 0


def cmd_version(args) -> int:
    print(release_info().get("tag", "no release installed"))
    return 0


# ---------------------------------------------------------------------- ctl --

def cmd_ctl(args) -> int:
    ship = _up_ship(args.comet)
    try:
        if args.ctl_cmd == "our":
            print(ship.our())
        elif args.ctl_cmd == "scry":
            r = ship.peek(args.agent, args.path)
            print(json.dumps(_jsonable(r)) if args.json else _show(r))
        elif args.ctl_cmd == "poke":
            ship.poke(args.agent, args.mark, args.vase)
            print("ok")
        elif args.ctl_cmd == "eval":
            r = ship.khan(args.hoon, timeout=600)
            print(json.dumps(_jsonable(r)) if args.json else _show(r))
    except GoofError as e:
        raise GwError(str(e)) from e
    return 0


def _jsonable(n):
    if isinstance(n, int):
        return n
    if isinstance(n, tuple):
        return [_jsonable(n[0]), _jsonable(n[1])]
    return n


def _show(n) -> str:
    from .ship import _render
    return "~" if n is None else _render(n)


# ---------------------------------------------------------------------- url --

def cmd_url(args) -> int:
    ship = _running_ship(args.comet)
    good(f"https://{domain.ensure_domain(ship)}")
    return 0


# ------------------------------------------------------------------- update --

def cmd_update(args) -> int:
    ensure_layout()
    # a bad name should fail before the download
    ship = Ship(ShipConfig.load(find_ship(args.comet))) if args.comet else None
    if ship and not ship.exists:
        raise GwError(f"{ship.cfg.patp} has not been booted; it will boot on the release installed then")
    if REEXEC not in os.environ:
        info("Fetching the release")
        before = release.installed(platform_tag())
        tag = release.install(args.tag, "", args.from_file, prerelease=args.prerelease)
        if tag == before and not args.from_file:
            info(f"{tag} is already installed")
        else:
            good(f"Installed {tag}")
            # the rest as the new gw
            _become_installed_gw(sys.argv[1:])
    tag = release.installed(platform_tag())
    release.ensure_on_path()
    completion.install()
    vere = GW_DIR / "bin" / "gw-vere"
    if ship:
        _move_to(ship, vere, tag)
    behind = [s for s in (Ship(ShipConfig.load(n)) for n in list_ships())
              if s.cfg.path.exists() and not s.has_vere(vere)]
    if behind:
        info("To move a comet to it:")
        for s in behind:
            info(f"  gw update {s.name}")
    return 0


def _move_to(ship: Ship, vere: Path, tag: str) -> None:
    """Put a ship on the installed vere.  One that was stopped stays stopped."""
    if ship.has_vere(vere):
        good(f"{ship.cfg.patp} is on {tag}")
        return
    was_running = ship.running()
    if was_running:
        info(f"Stopping {ship.cfg.patp}")
        if not service.stop(ship):
            raise GwError(f"{ship.cfg.patp} did not stop; it keeps the vere it has")
    try:
        ship.dock(vere)
    except GwError:
        if was_running:
            service.start(ship)         # on the vere it has
        raise
    if was_running:
        _start_pier(ship, wait=False)
    good(f"{ship.cfg.patp} is on {tag}; its desks follow the sponsor by OTA")


# ------------------------------------------------------------------ invite --

def cmd_invite(args) -> int:
    _need_release()
    if args.invite_cmd == "create":
        cmd = ["invite", "create"] + (["--no-wait"] if args.dont_wait else [])
    else:
        cmd = ["invite", "show", args.code]
    return cmd_causeway("causeway", cmd)


# ----------------------------------------------------------------- causeway --

def cmd_causeway(which: str, rest: list[str]) -> int:
    """Hand the process to Causeway's click CLI or its TUI, in this interpreter."""
    here = str(Path(__file__).resolve().parent.parent)
    if here not in sys.path:
        sys.path.insert(0, here)
    if which == "causeway-tui":
        import causeway_tui
        sys.argv = ["causeway-tui"] + rest
        causeway_tui.main()
        return 0
    import causeway
    sys.argv = ["causeway"] + rest
    try:
        causeway.cli.main(args=rest, prog_name="gw causeway", standalone_mode=True)
    except SystemExit as e:
        return int(e.code or 0)
    return 0
