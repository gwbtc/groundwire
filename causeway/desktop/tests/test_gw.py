"""The gw command: what can be checked without a ship.

A fake comet_miner stands in for the real one so the candidates and prefix
paths run end to end; the socket client's request shape is checked against
the envelope gwlib.sh sent for a year; the shim that replaced boot.sh is
checked for every flag it translates.
"""

from __future__ import annotations

import json
import os
import pathlib
import stat
import subprocess
import sys

import pytest

HERE = pathlib.Path(__file__).resolve().parent.parent
sys.path.insert(0, str(HERE))

import causeway as cw  # noqa: E402
from gw import cli, layout, noun as N, peers, populate, service  # noqa: E402
from gw.connsock import SPIDER_BEAMS  # noqa: E402
from gw.ship import Ship, hoon_hex, ip_hoon, strand  # noqa: E402


# ------------------------------------------------------------------ layout --

COMET = "losref-samfet-fabreb-nismul--matsyn-fonfen-hinrut-daplyd"


@pytest.fixture
def root(tmp_path, monkeypatch):
    monkeypatch.setattr(layout, "GW_DIR", tmp_path)
    for f in (COMET, "sampel-palnet-sampel-palnet"):
        (tmp_path / "piers" / f / ".urb").mkdir(parents=True)
    (tmp_path / "var").mkdir()
    return tmp_path


def test_ship_toml_round_trip(root):
    cfg = layout.ShipConfig(name=COMET, http_port=8082, ames_port=34567, verified=True, sponsor_verified=False)
    cfg.extra["note"] = 'quoted "text"'
    cfg.save()
    assert cfg.path == root / "piers" / COMET / "ship.toml"
    back = layout.ShipConfig.load("~" + COMET)
    assert back.http_port == 8082 and back.ames_port == 34567
    assert back.verified is True and back.sponsor_verified is False
    assert back.extra == {"note": 'quoted "text"'}
    assert back.patp == "~" + COMET
    assert back.restart is False                # a reboot leaves a comet stopped unless it says so
    cfg.restart = True
    cfg.save()
    assert layout.ShipConfig.load(COMET).restart is True


def test_ship_toml_names_the_ship_and_nothing_on_this_machine(root):
    layout.ShipConfig(name=COMET).save()
    p = root / "piers" / COMET / "ship.toml"
    data = layout._read_toml(p)
    assert set(data) == {"urbit-id", "verified", "groundwire-id", "sponsor-urbit-id", "sponsor-groundwire-id",
                         "http-port", "ames-port", "loom", "peer-discovery", "restart"}
    assert data["urbit-id"] == "~" + COMET
    assert str(root) not in p.read_text() and "#" not in p.read_text()


def test_groundwire_id_is_three_forms_and_the_dots_say_attested(root):
    for verified, dots in ((True, "."), (False, "..")):
        layout.ShipConfig(name=COMET, verified=verified).save()
        data = layout._read_toml(root / "piers" / COMET / "ship.toml")
        short, middle, full = data["groundwire-id"]
        words = full[len(dots):].split(".")
        assert len(words) == 12 and all(words) and full.startswith(dots)
        assert short == f"{dots}{words[0]}...{words[-1]}"
        assert middle == f"{dots}{words[0]}.{words[1]}..{words[-2]}.{words[-1]}"
        assert cw.mnemonym_to_atom(full) == cw.patp_to_int("~" + COMET)
        # the default sponsor is attested whatever this ship is
        assert not data["sponsor-groundwire-id"][0].startswith("..")


def test_verified_is_read_from_the_dots_only_when_it_is_not_said(root):
    cfg = layout.ShipConfig(name=COMET, verified=True)
    cfg.save()
    text = cfg.path.read_text()
    assert "\nverified = true\n" in text
    cfg.path.write_text(text.replace("verified = true\n", ""))
    assert layout.ShipConfig.load(COMET).verified is True
    cfg.path.write_text(text.replace("verified = true", "verified = false"))
    assert layout.ShipConfig.load(COMET).verified is False


def test_toml_reads_the_same_without_tomllib(root, monkeypatch):
    cfg = layout.ShipConfig(name=COMET, sponsor="")
    cfg.extra["note"] = 'a "b"'
    cfg.save()
    want = layout._read_toml(cfg.path)
    monkeypatch.setitem(sys.modules, "tomllib", None)
    assert layout._read_toml(cfg.path) == want
    assert want["sponsor-groundwire-id"] == []


def test_the_spawn_proof_settles_what_the_spawn_committed():
    cfg = layout.ShipConfig(name=COMET)
    sponsor = cw.patp_to_int("~" + COMET)
    proof = {"snapshot": {"sponsor": sponsor, "fief": json.loads(json.dumps(cw.parse_fief_arg("1.2.3.4:34543")))}}
    cfg.read_proof(proof)
    assert (cfg.verified, cfg.sponsor, cfg.sponsor_verified, cfg.ames_port) == (False, "~" + COMET, False, 34543)
    cfg.read_proof({**proof, "block_height": 900000, "sponsor_pass_hex": "0x1"})
    assert cfg.verified and cfg.sponsor_verified
    cfg.read_proof({"snapshot": {"sponsor": None, "fief": None}})
    assert cfg.sponsor == ""


def test_saving_never_makes_the_pier(root):
    """vere refuses to create a pier in a directory that exists."""
    cfg = layout.ShipConfig(name="marzod-marzod-marzod-marzod")
    with pytest.raises(layout.GwError):
        cfg.save()
    layout.ShipConfig.load(cfg.name)
    assert not cfg.pier.exists()


def test_deleting_the_pier_deletes_the_ship(root):
    import shutil
    layout.ShipConfig(name=COMET).save()
    assert COMET in layout.list_ships()
    shutil.rmtree(root / "piers" / COMET)
    assert COMET not in layout.list_ships()


def test_a_first_boot_moves_its_files_in_once_vere_has_made_the_pier(tmp_path, monkeypatch):
    from gw import commands
    monkeypatch.setattr(layout, "GW_DIR", tmp_path)
    md = tmp_path / "var" / "mint"
    md.mkdir(parents=True)
    (md / f"{COMET}-boot.feed").write_text("0w0")
    (tmp_path / "bin").mkdir()
    (tmp_path / "bin" / "any.pill").touch()
    cfg = layout.ShipConfig(name=COMET)
    pier = tmp_path / "piers" / COMET

    monkeypatch.setattr(peers, "for_boot", lambda name: ["8.8.8.8"])

    def vere(self, argv):
        assert not pier.exists()                # or vere would refuse
        assert pathlib.Path(argv[argv.index("--prop-file") + 1]).read_bytes() == populate.boot_prop(cfg, ["8.8.8.8"])
        (pier / ".urb").mkdir(parents=True)
    monkeypatch.setattr(Ship, "spawn_detached", vere)
    monkeypatch.setattr(commands.service, "kind", lambda: "detached")
    monkeypatch.setattr(commands, "_wait_and_check", lambda ship, quiet: None)
    monkeypatch.setattr(commands, "_after_start", lambda ship, **k: 0)
    assert commands.first_boot(cfg, "0w0", {}, wait=False) == 0
    assert {f.name for f in pier.iterdir()} == {".gw", ".urb", "mint", "ship.log", "ship.toml"}
    assert (pier / "mint" / f"{COMET}-boot.feed").exists()
    assert peers._used_file(COMET).read_text() == "8.8.8.8\n"
    assert [f.name for f in (tmp_path / "var").rglob("*") if f.is_file()] == []


def test_validate_patp():
    assert layout.validate_patp("~losref-samfet-fabreb-nismul--matsyn-fonfen-hinrut-daplyd").startswith("losref")
    assert layout.validate_patp("sampel-palnet-sampel-palnet") == "sampel-palnet-sampel-palnet"
    for bad in ("", "~zod", "~sampel palnet", "~a-b"):
        with pytest.raises(layout.GwError):
            layout.validate_patp(bad)


OTHER = "sampel-palnet-sampel-palnet"


def test_a_ship_goes_by_its_name_its_patp_or_the_path_to_its_pier(root, monkeypatch):
    for who in (COMET, "~" + COMET, str(root / "piers" / COMET), str(root / "piers" / COMET) + "/"):
        assert layout.find_ship(who) == COMET
    monkeypatch.chdir(root)
    assert layout.find_ship(f"piers/{OTHER}/") == OTHER
    for bad in ("marzod-marzod-marzod-marzod", "./piers/nowhere", str(root), str(root / "elsewhere" / COMET), "~", "daplyd"):
        with pytest.raises(layout.GwError):
            layout.find_ship(bad)


def test_the_start_of_a_name_is_enough_when_it_fits_one_ship(root):
    new = COMET[:6] + "-marzod-marzod-marzod"
    assert layout.find_ship("losref") == layout.find_ship("~los") == COMET
    layout.ShipConfig(name=OTHER).save()
    (root / "piers" / OTHER).rename(root / "piers" / "work")
    assert layout.find_ship("wo") == layout.find_ship("~sampel") == "work"
    layout.mint_dir().mkdir()
    layout.boot_feed(new).write_text("0w0")
    with pytest.raises(layout.GwError) as e:
        layout.find_ship("losref")
    assert str(e.value).splitlines()[1:] == [COMET, new]
    assert layout.find_ship("losref-m") == new and layout.find_ship(COMET) == COMET
    with pytest.raises(layout.GwError, match="no comet called"):
        layout.find_ship("losref", whole=True)


def test_a_finished_mint_has_a_name_before_it_has_a_pier(root):
    new = "marzod-marzod-marzod-marzod"
    layout.mint_dir().mkdir()
    for name in (new, COMET):
        layout.boot_feed(name).write_text("0w0")
    layout.boot_feed("binzod-binzod-binzod-binzod").touch()      # cut short
    (layout.mint_dir() / "dozzod-dozzod-dozzod-dozzod-spawn.feed").write_text("0w0")
    assert layout.minted_ships() == [new]
    assert layout.find_ship("~" + new) == new


def test_a_renamed_pier_keeps_its_identity(root):
    layout.ShipConfig(name=COMET).save()
    (root / "piers" / COMET).rename(root / "piers" / "my ship")
    cfg = layout.ShipConfig.load("my ship")
    assert (cfg.name, cfg.patp) == ("my ship", "~" + COMET)
    cfg.save()
    assert layout.ShipConfig.load("my ship").patp == "~" + COMET
    assert layout.find_ship("my ship") == layout.find_ship("~" + COMET) == "my ship"
    layout.mint_dir().mkdir()
    layout.boot_feed(COMET).write_text("0w0")
    assert layout.minted_ships() == []


def test_without_a_name_the_only_candidate_is_it():
    pick = lambda ships: layout.pick_ship(None, lambda: ships, "nothing to do")  # noqa: E731
    assert pick([COMET]).name == COMET
    with pytest.raises(layout.GwError, match="^nothing to do$"):
        pick([])
    with pytest.raises(layout.GwError) as e:
        pick([COMET, OTHER])
    assert str(e.value).splitlines()[1:] == [COMET, OTHER]


def test_each_command_picks_from_the_ships_it_can_act_on(root, monkeypatch):
    import types
    from gw import commands
    up = {COMET}
    monkeypatch.setattr(Ship, "running", lambda self: self.name in up)
    start = lambda who=None, feed="": commands._ship_to_start(  # noqa: E731
        types.SimpleNamespace(comet=who, feed_file=feed)).name
    assert start() == OTHER
    assert commands._running_ship(None).name == commands._up_ship(None).name == COMET
    with pytest.raises(layout.GwError, match=f"(?m)^{COMET}$"):
        commands._any_ship(None)
    # a name skips the filter
    assert start(COMET) == COMET and commands._running_ship(OTHER).name == OTHER
    with pytest.raises(layout.GwError, match=f"gw start {OTHER}"):
        commands._up_ship("~" + OTHER)
    # a feed may be for a ship that is not here yet; a name alone may not
    new = "marzod-marzod-marzod-marzod"
    assert start("~" + new, "f") == new
    with pytest.raises(layout.GwError):
        start(new)
    layout.mint_dir().mkdir()
    layout.boot_feed(new).write_text("0w0")
    with pytest.raises(layout.GwError) as e:
        start()
    assert str(e.value).splitlines()[1:] == [OTHER, new]
    up.add(OTHER)
    assert start() == new
    layout.boot_feed(new).unlink()
    with pytest.raises(layout.GwError, match="every comet is running"):
        start()
    up.clear()
    with pytest.raises(layout.GwError, match="no comet is running"):
        commands._running_ship(None)


@pytest.fixture
def booting(root, monkeypatch):
    """gw start, up to the boot itself; returns what it would boot."""
    from gw import commands
    boots = []
    monkeypatch.setattr(commands, "_need_release", lambda: None)
    monkeypatch.setattr(Ship, "running", lambda self: True)
    monkeypatch.setattr(commands, "first_boot", lambda cfg, feed, proof, **k: boots.append((cfg, feed, proof, k)) or 0)
    layout.mint_dir().mkdir()
    return boots


def test_start_boots_a_finished_mint(booting):
    new = "marzod-marzod-marzod-marzod"
    layout.boot_feed(new).write_text("0w123\n")
    proof = {"block_height": 900000, "snapshot": {"sponsor": None, "fief": None}}
    (layout.mint_dir() / f"{new}-spawn.proof.json").write_text(json.dumps(proof))
    assert cli.main(["start"]) == cli.main(["start", "~" + new, "--port", "9000", "--dont-wait", "--vps"]) == 0
    for cfg, feed, got, _ in booting:
        assert (cfg.name, feed, got, cfg.verified, cfg.sponsor) == (new, "0w123", proof, True, "")
    assert booting[1][0].http_port == 9000 and booting[1][3]["vps"] and not booting[1][3]["wait"]


def test_start_takes_a_feed_and_a_proof_from_elsewhere(booting, tmp_path):
    new = "marzod-marzod-marzod-marzod"
    (tmp_path / "feed").write_text("0w9")
    (tmp_path / "proof").write_text('{"block_height": 1}')
    argv = ["start", new, "--feed-file", str(tmp_path / "feed"), "--proof", str(tmp_path / "proof")]
    assert cli.main(argv) == 0
    cfg, feed, proof, _ = booting[0]
    assert (cfg.name, feed, proof, cfg.verified) == (new, "0w9", {"block_height": 1}, True)
    assert layout.spawn_proof(new) == proof
    (tmp_path / "feed").write_text("not a feed")
    for bad in (argv, argv[:3] + ["nowhere"]):
        with pytest.raises(SystemExit):
            cli.main(bad)


def test_a_sync_without_peers_is_seeded_again(root, monkeypatch):
    from gw import commands
    now, seeded = [0.0], []
    monkeypatch.setattr(commands.time, "time", lambda: now[0])
    monkeypatch.setattr(commands.time, "sleep", lambda s: now.__setitem__(0, now[0] + s))
    monkeypatch.setattr(commands, "_chain_tip", lambda: None)
    monkeypatch.setattr(commands.peers, "seed", lambda ship, **k: seeded.append(now[0]) or 25)
    ship = Ship(layout.ShipConfig(name=COMET))
    monkeypatch.setattr(ship, "synced", lambda: now[0] > 800)
    monkeypatch.setattr(ship, "best_block", lambda: 1)
    monkeypatch.setattr(ship, "peer_count", lambda: 0)
    assert commands.watch_sync(ship) == 0
    assert seeded == [360, 720]
    now[0], seeded[:] = 0.0, []
    monkeypatch.setattr(ship, "peer_count", lambda: 3)
    assert commands.watch_sync(ship) == 0 and seeded == []


# -------------------------------------------------------------- the client --

def test_hoon_literals():
    assert hoon_hex("0000abcdef12") == "0xabcd.ef12"
    assert hoon_hex("0") == "0x0"
    assert ip_hoon("192.168.1.10") == "0xc0a8.010a"
    assert ip_hoon("8.8.8.8") == "0x808.0808"


def test_khan_request_matches_the_gwlib_envelope():
    """[rid %fyrd %base %khan-eval %noun %ted-eval [source deps]] where the deps
    are /sur/spider/hoon and /lib/strandio/hoon, exactly what gwl_thread sent."""
    body = strand("(pure:m !>((scot %p our)))")
    assert body.startswith("=/  m  (strand ,vase)\n^-  form:m\n;<  our=@p   bind:m  get-our\n;<  now=@da  bind:m  get-time\n")
    page = (N.cord(body), SPIDER_BEAMS)
    req = (1, (N.tas("fyrd"), (N.tas("base"), (N.tas("khan-eval"), (N.tas("noun"), (N.tas("ted-eval"), page))))))
    assert N.cue(N.jam(req)) == req
    deps = [[N.from_tas(k) for k in N.list_iter(p)] for p in N.list_iter(SPIDER_BEAMS)]
    assert deps == [["sur", "spider", "hoon"], ["lib", "strandio", "hoon"]]
    assert N.newt_encode(req)[0] == 0


def _peek_response(agent: str, spur: str, data):
    """What vere 4.6-828244e answers a conn.sock %peek with, measured on the
    unattested test comet 2026-11-05: (unit [%omen path cask])."""
    path = N.path("gx", "~sampel-palnet", agent, "~2026.11.5", spur, "noun")
    return (0, (N.tas("omen"), (path, (N.tas("noun"), data))))


def test_peek_unwrap_and_decoders(monkeypatch):
    from gw.connsock import _unwrap_cask
    synced = (N.tas("is-synced"), 1)
    assert _unwrap_cask(_peek_response("bitcoin-client", "is-synced", synced)) == synced
    #  older forms: [~ [~ cask]] and a bare [path cask]
    assert _unwrap_cask((0, (0, (N.tas("noun"), synced)))) == synced
    assert _unwrap_cask((N.path("gx", "x"), (N.tas("noun"), synced))) == synced
    assert _unwrap_cask(0) is None

    cfg = layout.ShipConfig(name="sampel-palnet-sampel-palnet")
    ship = Ship(cfg)
    answers = {
        "/is-synced": (N.tas("is-synced"), 0),
        "/best-block": (N.tas("best-block"), (N.tas("new"), (974_683, 0xabc))),
        "/peers": (N.tas("peers"), (N.tas("all"), ((("k", "v"), ((("k2", "v2"), (0, 0)), 0))))),
    }
    monkeypatch.setattr(ship, "peek", lambda agent, path, timeout=60.0: answers.get(path))
    assert ship.synced() is True
    assert ship.best_block() == 974_683
    assert ship.peer_count() == 2
    answers["/is-synced"] = (N.tas("is-synced"), 1)
    assert ship.synced() is False
    answers["/is-synced"] = None
    assert ship.synced() is None


# ------------------------------------------------------------------- peers --

def test_peer_pool_hands_each_address_out_once(tmp_path, monkeypatch):
    monkeypatch.setattr(layout, "GW_DIR", tmp_path)
    monkeypatch.setattr(peers, "var_dir", lambda: tmp_path / "var")
    (tmp_path / "var").mkdir()
    for n in "ab":
        (tmp_path / "piers" / n).mkdir(parents=True)
    (tmp_path / "var" / "peerpool.txt").write_text("1.1.1.1\n2.2.2.2\n3.3.3.3\n")
    assert peers.pool_left("a") == 3
    assert peers.take("a", 2) == ["1.1.1.1", "2.2.2.2"]
    assert peers.pool_left("a") == 1
    assert peers.take("a", 5) == ["3.3.3.3"]
    assert peers.take("a", 5) == []
    assert peers.pool_left("b") == 3          # another ship, its own ledger


# ----------------------------------------------------------------- service --

def test_systemd_unit_text_names_the_pier_and_restarts(root, monkeypatch):
    tmp_path = root
    monkeypatch.setattr(service, "kind", lambda: "systemd")
    monkeypatch.setattr(service, "_run", lambda *a, **k: subprocess.CompletedProcess(a, 0, "", ""))
    monkeypatch.setattr(service, "_unit_path", lambda ship: tmp_path / "unit.service")
    cfg = layout.ShipConfig(name="sampel-palnet-sampel-palnet", http_port=8081, ames_port=34567, loom=32)
    ship = Ship(cfg)
    assert service.install(ship) == "systemd"
    text = (tmp_path / "unit.service").read_text()
    assert "Restart=always" in text
    assert str(ship.pier) in text and "--http-port 8081" in text and "-p 34567" in text
    assert f"ConditionPathExists={ship.pier}/.urb" in text
    assert "-c " not in text and "-G " not in text          # the restart form, never a boot


def test_systemd_enables_only_a_ship_that_restarts(root, monkeypatch):
    ran = []
    monkeypatch.setattr(service, "kind", lambda: "systemd")
    monkeypatch.setattr(service, "_run", lambda a, **k: ran.append(a) or subprocess.CompletedProcess(a, 0, "", ""))
    monkeypatch.setattr(service, "_unit_path", lambda ship: root / "unit.service")
    for restart, verb in ((False, "disable"), (True, "enable")):
        ran.clear()
        service.install(Ship(layout.ShipConfig(name=COMET, restart=restart)))
        assert [a[-2] for a in ran if a[-1] == service.unit_name(Ship(layout.ShipConfig(name=COMET)))] == [verb]


def test_launchd_loads_at_login_only_a_ship_that_restarts(root, monkeypatch):
    monkeypatch.setattr(service, "kind", lambda: "launchd")
    monkeypatch.setattr(service.Path, "home", lambda: root / "home")
    monkeypatch.setattr(service, "_run", lambda a, **k: subprocess.CompletedProcess(a, 0, "", ""))
    agent = root / "home" / "Library" / "LaunchAgents" / f"me.groundwire.{COMET}.plist"
    idle = root / "var" / "launchd" / f"me.groundwire.{COMET}.plist"
    cfg = layout.ShipConfig(name=COMET)
    service.install(Ship(cfg))
    assert idle.exists() and not agent.exists() and not service.restarts(Ship(cfg))
    cfg.restart = True
    service.install(Ship(cfg))
    assert agent.exists() and not idle.exists() and service.restarts(Ship(cfg))
    cfg.restart = False
    service.install(Ship(cfg))
    assert idle.exists() and not agent.exists()
    service.forget(Ship(cfg))
    assert not idle.exists() and not agent.exists()


# ------------------------------------------------------- the pier's vere --

FAKE_VERE = """#!/bin/sh
# VERSION BUILD
case "$1" in
  --version) echo "urbit VERSION" ;;
  dock) d="$2/.bin/once"; mkdir -p "$d"; f="$d/vere-vVERSION-os"
        [ -e "$f" ] && { echo File exists; exit 1; }
        cp "$0" "$f" && ln -f "$f" "$2/.run" ;;
esac
"""


def _vere(path, version, build="1"):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(FAKE_VERE.replace("VERSION", version).replace("BUILD", build))
    path.chmod(0o755)
    return path


def test_a_ship_runs_the_vere_in_its_pier(root):
    ship = Ship(layout.ShipConfig(name=COMET))
    installed = _vere(root / "bin" / "gw-vere", "1.0")
    # a pier from somewhere else keeps the vere it came with
    _vere(ship.vere, "0.9")
    ship.ensure_docked()
    assert "0.9" in ship.vere.read_text()
    assert ship.restart_argv()[0] == str(ship.pier / ".run")
    # one that gw used to run on bin/gw-vere moves to it, once
    ship.cfg.save()
    ship.ensure_docked()
    assert ship.vere.read_text() == installed.read_text()
    new = _vere(root / "bin" / "gw-vere", "1.1")
    ship.ensure_docked()
    assert "1.0" in ship.vere.read_text()
    ship.dock()
    assert ship.vere.read_text() == new.read_text()
    # the same version built again, and one that had been docked before
    for v, build in (("1.1", "2"), ("1.0", "2")):
        new = _vere(root / "bin" / "gw-vere", v, build)
        ship.dock()
        assert ship.vere.read_text() == new.read_text()
    # a vere for another machine does not run here
    ship.vere.unlink()
    ship.vere.write_bytes(b"\x7fELF")
    ship.vere.chmod(0o755)
    ship.ensure_docked()
    assert ship.vere.read_text() == new.read_text()
    new.write_text("#!/bin/sh\nexit 1\n")
    with pytest.raises(layout.GwError, match="could not copy"):
        ship.dock()


def test_a_ship_is_running_on_its_own_vere_or_the_installed_one(root, monkeypatch):
    ship = Ship(layout.ShipConfig(name=COMET))
    pier, rows = str(ship.pier), []
    monkeypatch.setattr(Ship, "_ps", lambda self: rows)
    for args, king, serf in (
            (f"{pier}/.run -t --loom 32 --http-port 8080 {pier}", 7, None),
            (f"/x/bin/gw-vere -t --loom 32 --http-port 8080 {pier}", 7, None),
            (f"/x/bin/gw-vere -t -c {pier} -w x", 7, None),
            (f"{pier}/.run work --snap-dir {pier} --loom 32", None, 7),
            (f"{pier}2/.run -t {pier}2", None, None), (f"less {pier}/ship.log", None, None)):
        rows[:] = [(7, args)]
        assert (ship.king_pid(), ship.serf_pid()) == (king, serf), args


@pytest.fixture
def updating(root, monkeypatch):
    """gw update over two ships on 1.0, COMET running, with 1.1 to install."""
    from gw import commands, release
    up, did = {COMET}, []
    monkeypatch.setattr(commands, "GW_DIR", root)
    monkeypatch.setattr(commands, "platform_tag", lambda: "macos-aarch64")
    monkeypatch.setattr(release, "installed", lambda plat: "t1" if "1.1" in (root / "bin/gw-vere").read_text() else "t0")
    monkeypatch.setattr(release, "install", lambda *a, **k: _vere(root / "bin" / "gw-vere", "1.1") and "t1")
    monkeypatch.setattr(release, "ensure_on_path", lambda: True)
    monkeypatch.setattr(commands.completion, "install", lambda: None)
    monkeypatch.setattr(Ship, "running", lambda self: self.name in up)
    monkeypatch.setattr(service, "stop", lambda ship: did.append(("stop", ship.name)) or not up.discard(ship.name))
    monkeypatch.setattr(service, "start", lambda ship: did.append(("start", ship.name)) or up.add(ship.name))
    monkeypatch.setattr(commands, "_wait_and_check", lambda ship, quiet: None)
    monkeypatch.setattr(commands, "_after_start", lambda ship, **k: 0)
    _vere(root / "bin" / "gw-vere", "1.0")
    for s in (COMET, OTHER):
        layout.ShipConfig(name=s).save()
        Ship(layout.ShipConfig(name=s)).dock()
    return root, up, did


def _has(root, ship):
    return "1.1" if "1.1" in (root / "piers" / ship / ".run").read_text() else "1.0"


def test_update_alone_touches_no_ship(updating, capsys):
    root, up, did = updating
    assert cli.main(["update"]) == 0
    assert did == [] and (_has(root, COMET), _has(root, OTHER)) == ("1.0", "1.0")
    out = capsys.readouterr().out
    assert f"gw update {COMET}" in out and f"gw update {OTHER}" in out


def test_update_moves_the_ship_it_names_and_no_other(updating, capsys):
    root, up, did = updating
    assert cli.main(["update", "~" + COMET]) == 0
    assert did == [("stop", COMET), ("start", COMET)] and (_has(root, COMET), _has(root, OTHER)) == ("1.1", "1.0")
    assert f"gw update {OTHER}" in capsys.readouterr().out
    # a stopped ship stays stopped, and a second time there is nothing to do
    assert cli.main(["update", OTHER]) == cli.main(["update", COMET]) == 0
    assert len(did) == 2 and up == {COMET} and _has(root, OTHER) == "1.1"


def test_a_ship_that_cannot_be_moved_keeps_running_as_it_was(updating, monkeypatch):
    root, up, did = updating

    def no(self, vere=None):
        raise layout.GwError("disk full")
    monkeypatch.setattr(Ship, "dock", no)
    with pytest.raises(SystemExit):
        cli.main(["update", COMET])
    assert did == [("stop", COMET), ("start", COMET)] and up == {COMET} and _has(root, COMET) == "1.0"
    monkeypatch.setattr(service, "stop", lambda ship: False)
    with pytest.raises(SystemExit):
        cli.main(["update", COMET])
    assert len(did) == 2
    with pytest.raises(SystemExit):
        cli.main(["update", "nobody"])


@pytest.fixture
def managed(root, monkeypatch):
    """A service manager that only keeps a list; COMET is running."""
    from gw import commands
    up, did = {COMET}, []
    monkeypatch.setattr(commands, "_need_release", lambda: None)
    monkeypatch.setattr(commands, "_wait_and_check", lambda ship, quiet: None)
    monkeypatch.setattr(commands, "_after_start", lambda ship, **k: 0)
    monkeypatch.setattr(Ship, "running", lambda self: self.name in up)
    monkeypatch.setattr(Ship, "ensure_docked", lambda self: None)
    monkeypatch.setattr(service, "stop", lambda ship: did.append(("stop", ship.name)) or not up.discard(ship.name))
    monkeypatch.setattr(service, "start", lambda ship: did.append(("start", ship.name)) or up.add(ship.name))
    return up, did


def test_restart_stops_and_starts_the_same_ship(managed, capsys):
    up, did = managed
    # OTHER is stopped already, so after the stop there are two to start
    assert cli.main(["restart"]) == 0
    assert did == [("stop", COMET), ("start", COMET)] and up == {COMET}
    up.add(OTHER)
    with pytest.raises(SystemExit):
        cli.main(["restart"])
    err = capsys.readouterr().err.splitlines()
    assert [ln for ln in err if ln][1:] == sorted([COMET, OTHER])
    assert cli.main(["stop", "~" + OTHER]) == 0 and up == {COMET}
    assert cli.main(["stop"]) == 0 and up == set()
    capsys.readouterr()
    assert cli.main(["stop"]) == 0
    assert "no comet is running" in capsys.readouterr().out


def test_stop_with_no_comet_named_stops_every_comet(managed):
    up, did = managed
    up.add(OTHER)
    assert cli.main(["stop"]) == 0
    assert up == set() and sorted(did) == sorted([("stop", COMET), ("stop", OTHER)])


def test_only_a_first_boot_looks_like_the_installer(root, monkeypatch, capsys):
    from gw import commands
    for attr, v in (("running", True), ("has_desk", False), ("peer_count", 9), ("domain", "")):
        monkeypatch.setattr(Ship, attr, lambda self, *a, v=v: v)
    monkeypatch.setattr(commands.populate, "run", lambda *a, **k: None)
    monkeypatch.setattr(commands.populate, "launch", lambda *a, **k: None)
    monkeypatch.setattr(commands.populate, "confirm", lambda *a, **k: None)
    monkeypatch.setattr(commands, "_setup_log", lambda ship: lambda msg: None)
    monkeypatch.setattr(commands.release, "ensure_on_path", lambda: True)
    ship = Ship(layout.ShipConfig(name=COMET))
    commands._after_start(ship, proof=None, first_boot=False, wait=False, vps=False)
    assert capsys.readouterr().out.splitlines() == [f"· Setting up ~{COMET}", f"✓ ~{COMET} is set up"]
    commands._after_start(ship, proof=None, first_boot=True, wait=False, vps=False)
    out = capsys.readouterr().out
    assert out.startswith("\nSetting up your comet\n✓ Your comet is set up\n") and "What you can do" in out


def test_restart_is_a_line_a_step(managed, monkeypatch, capsys):
    from gw import commands
    monkeypatch.setattr(Ship, "domain", lambda self, t: "")
    monkeypatch.setattr(commands, "_free_http_port", lambda port: port)
    assert cli.main(["restart"]) == 0
    assert capsys.readouterr().out.splitlines() == [
        f"· Stopping ~{COMET}", "✓ stopped", f"· Starting ~{COMET}",
        f"✓ ~{COMET} is up at http://localhost:8080"]


def test_a_restart_keeps_its_port_through_time_wait():
    import socket
    from gw import commands
    with socket.socket() as srv:
        srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        srv.bind(("0.0.0.0", 0))
        port = srv.getsockname()[1]
        srv.listen()
        assert commands._free_http_port(port) != port               # a comet is on it
        cli = socket.create_connection(("127.0.0.1", port))
        conn, _ = srv.accept()
        conn.close()                                                # the server closes first,
        cli.close()                                                 # so its side waits
    assert commands._free_http_port(port) == port


def test_a_ship_that_never_booted_cannot_be_stopped(managed):
    up, did = managed
    new = "marzod-marzod-marzod-marzod"
    layout.mint_dir().mkdir()
    layout.boot_feed(new).write_text("0w0")
    for cmd in ("stop", "restart"):
        with pytest.raises(SystemExit):
            cli.main([cmd, new])
    assert did == []


def test_comets_lists_every_comet_on_a_line(managed, monkeypatch, capsys):
    new = "marzod-marzod-marzod-marzod"
    layout.mint_dir().mkdir()
    layout.boot_feed(new).write_text("0w0")
    layout.ShipConfig(name=COMET, http_port=8088).save()
    monkeypatch.setattr(Ship, "answers", lambda self, t: True)
    monkeypatch.setattr(Ship, "domain", lambda self, t: "x.groundwire.me")
    assert cli.main(["comets"]) == 0
    rows = [" ".join(ln.split()) for ln in capsys.readouterr().out.splitlines()]
    assert rows == [f"{COMET} running port 8088 https://x.groundwire.me", f"{OTHER} stopped port 8080",
                    f"{new} not booted"]


def test_code_goes_to_the_clipboard_or_the_screen(managed, monkeypatch, tmp_path, capsys):
    monkeypatch.setattr(Ship, "code", lambda self, t: "lidlut-tabwed-pillex-ridrup")
    tools = tmp_path / "tools"
    tools.mkdir()
    monkeypatch.setenv("PATH", f"{tools}:/bin:/usr/bin")
    real = __import__("shutil").which
    monkeypatch.setattr("shutil.which", lambda name: real(name, path=str(tools)))
    assert cli.main(["code"]) == 0
    assert capsys.readouterr().out == "lidlut-tabwed-pillex-ridrup\n"
    # a clipboard that does not work, then one that does
    for name, body in (("wl-copy", "exit 1"), ("xsel", f"cat > {tmp_path}/clip")):
        (tools / name).write_text(f"#!/bin/sh\n{body}\n")
        (tools / name).chmod(0o755)
    assert cli.main(["code"]) == 0
    out = capsys.readouterr().out
    assert f"copied the login code for ~{COMET}" in out and "lidlut" not in out
    assert (tmp_path / "clip").read_text() == "lidlut-tabwed-pillex-ridrup"
    assert cli.main(["--json", "code"]) == 0
    assert json.loads(capsys.readouterr().out) == {"ship": "~" + COMET, "code": "lidlut-tabwed-pillex-ridrup"}


def test_url_stops_at_the_first_thing_in_the_way(managed, monkeypatch, capsys):
    from gw import domain
    up, _ = managed
    did = []
    state = {"domain": "", "agent": False}
    monkeypatch.setattr(domain.os, "geteuid", lambda: 501)
    monkeypatch.setattr(Ship, "domain", lambda self, t=0: did.append("domain") or state["domain"])
    monkeypatch.setattr(Ship, "has_desk", lambda self, d: did.append("desk") or True)
    monkeypatch.setattr(Ship, "wait_agent", lambda self, d, **k: state["agent"])
    monkeypatch.setattr(Ship, "khan", lambda self, b, timeout: did.append("thread") or (N.tas("thread-fail"), 0))
    ip = domain.public_ip
    monkeypatch.setattr(domain, "public_ip", lambda: did.append("ip") or "1.2.3.4")

    def url():
        did.clear()
        try:
            code = cli.main(["url"])
        except SystemExit as e:
            code = e.code
        out, err = capsys.readouterr()
        errors = [ln for ln in err.splitlines() if ln]
        assert (code, len(errors)) in ((0, 0), (1, 1))
        return errors[0][2:] if errors else out.splitlines()[-1][2:]

    layout.ShipConfig(name=COMET, http_port=8088).save()
    for up_now in ({COMET}, set()):
        up.clear()
        up.update(up_now)
        with pytest.raises(layout.GwError, match="not verified on chain"):
            domain.ensure_domain(Ship(layout.ShipConfig.load(COMET)))
    layout.ShipConfig(name=COMET, http_port=8088, verified=True).save()
    with pytest.raises(layout.GwError, match=f"gw start {COMET}"):
        domain.ensure_domain(Ship(layout.ShipConfig.load(COMET)))
    up.add(COMET)
    assert url() == "port 80 does not reach this comet, which is on port 8088" and did == []
    layout.ShipConfig(name=COMET, http_port=80, verified=True).save()
    assert "%dns is not running" in url() and did == ["domain", "desk"]
    state["agent"] = True
    assert "%thread-fail" in url() and did == ["domain", "desk", "ip", "thread"]
    state["domain"] = "x.groundwire.me"
    assert url() == "https://x.groundwire.me" and did == ["domain"]

    def offline(*a, **k):
        raise layout.GwError("could not reach api.ipify.org: timed out")
    monkeypatch.setattr(domain.net, "urlopen", offline)
    with pytest.raises(layout.GwError, match="public address"):
        ip()


def test_start_vps_says_why_there_is_no_url_and_goes_on(root, monkeypatch, capsys):
    from gw import commands
    ship = Ship(layout.ShipConfig(name=COMET, http_port=8088, verified=True))
    for attr, v in (("running", True), ("has_desk", False), ("peer_count", 9), ("domain", "")):
        monkeypatch.setattr(Ship, attr, lambda self, *a, v=v: v)
    monkeypatch.setattr(commands.domain.os, "geteuid", lambda: 501)
    monkeypatch.setattr(commands.populate, "run", lambda *a, **k: None)
    monkeypatch.setattr(commands.populate, "launch", lambda *a, **k: None)
    monkeypatch.setattr(commands.populate, "confirm", lambda *a, **k: None)
    monkeypatch.setattr(commands.release, "ensure_on_path", lambda: True)
    assert commands._after_start(ship, proof=None, first_boot=False, wait=False, vps=True) == 0
    assert capsys.readouterr().err.splitlines() == ["! port 80 does not reach this comet, which is on port 8088"]


# ---------------------------------------------------------------- populate --

def test_populate_steps_are_named_and_ordered():
    assert [s.name for s in populate.STEPS] == ["wallet-sweep", "armillary"]
    assert [s.name for s in populate.SHIP_STEPS] == ["sponsor", "grubbery-home"]
    assert all(s.agent for s in populate.STEPS)


def test_a_step_with_nothing_to_do_never_waits_on_the_ship(root, monkeypatch):
    """The real mint of 2026-11-05 spent minutes in wallet-sweep waiting for
    %gw-btc on a busy ship, then found no change key.  Decide that first."""
    ship = Ship(layout.ShipConfig(name="sampel-palnet-sampel-palnet"))
    waited = []
    monkeypatch.setattr(ship, "wait_agent", lambda dude, tries=18, every=10: waited.append(dude) or False)
    populate.run(populate.Context(ship=ship), only={"wallet-sweep"})
    assert waited == []
    ship.cfg.mint_dir.mkdir()
    (ship.cfg.mint_dir / f"{ship.name}-change.key.json").write_text("{}")
    populate.run(populate.Context(ship=ship), only={"wallet-sweep"})
    assert waited == ["gw-btc"]


def _boot_prop_hoon(cfg, ips):
    """The strand inside a boot prop, after checking the noun around it: vere
    skips a prop it cannot read, and a bad event would stop the boot."""
    prop, (name, (tier, events)) = N.cue(populate.boot_prop(cfg, ips))
    assert [N.from_tas(x) for x in (prop, name, tier)] == ["prop", "gw-setup", "hind"]
    (wire, task), = N.list_iter(events)
    assert [N.from_tas(k) for k in N.list_iter(wire)] == ["k", "gw-setup"]
    fyrd, (desk, (ted, (out, (mark, (body, beams))))) = task
    assert [N.from_tas(x) for x in (fyrd, desk, ted, out, mark)] == ["fyrd", "base", "khan-eval", "noun", "ted-eval"]
    assert beams == SPIDER_BEAMS
    return N.from_cord(body)


def test_the_boot_prop_holds_what_a_new_comet_needs_once():
    cfg = layout.ShipConfig(name=COMET)
    hoon = _boot_prop_hoon(cfg, ["8.8.8.8", "192.0.2.1"])
    order = [hoon.index(x) for x in ("(sleep ~s1)", "[%set-receive %.y]", "%helm-send-hi", "%group-join",
                                     "(sleep ~m1)", "(connect ~[0x808.0808 0xc000.0201])")]
    assert order == sorted(order)
    cfg.peer_discovery = False              # %gevulot may start with it on, so say no outright
    hoon = _boot_prop_hoon(cfg, [])
    assert "[%set-receive %.n]" in hoon and "(connect ~[" not in hoon


def test_grubbery_home_is_sent_until_the_ship_has_it(root, monkeypatch):
    """Taking the thread is not doing the step: %spider may drop it, or
    +home may give up."""
    ship = Ship(layout.ShipConfig(name="sampel-palnet-sampel-palnet"))
    bound, sent = [1], []                       # a loobean: 1 is no

    def khan(body, timeout=0):
        if "/bindings/" in body:
            return bound[0]
        sent.append(body)
        return N.cord("started")
    monkeypatch.setattr(ship, "khan", khan)
    ctx = populate.Context(ship=ship)
    for _ in range(2):
        populate.launch(ctx, log=lambda msg: None)
        assert "(home 180)" in sent.pop() and not ship.marker("grubbery-home").exists()
    bound[0] = 0
    populate.confirm(ctx)
    assert ship.marker("grubbery-home").exists()
    populate.launch(ctx, log=lambda msg: None)
    assert "(home 180)" not in sent.pop()


def test_launch_leaves_a_thread_still_at_work_alone(root, monkeypatch):
    ship = Ship(layout.ShipConfig(name="sampel-palnet-sampel-palnet"))
    lines = []
    monkeypatch.setattr(ship, "khan", lambda body, timeout=0: N.cord("running"))
    populate.launch(populate.Context(ship=ship), log=lines.append)
    assert not ship.marker("grubbery-home").exists()
    assert lines == ["gw-setup: still at work from an earlier start; left alone"]


# --------------------------------------------------------------------- cli --

@pytest.mark.parametrize("argv", [
    ["install"], ["mint", "--invite", "x", "--sponsor", "y", "--resume"],
    ["start", "~sampel", "--feed-file", "f"], ["stop", "~sampel"], ["status", "--watch"],
    ["code"], ["ctl", "-s", "~sampel", "scry", "bitcoin-client", "/is-synced"],
    ["ctl", "poke", "hood", "helm-hi", "!>(~)"], ["url"],
    ["update", "--version", "groundwire-alpha-2026.11.5"],
    ["install", "--prerelease"], ["update", "--prerelease"], ["mint", "--prerelease"],
    ["invite", "create"], ["invite", "show", "01ab"], ["comets"], ["version"],
])
def test_every_subcommand_parses(argv):
    args = cli.build_parser().parse_args(argv)
    assert args.cmd == argv[0]


def _parsers(p):
    yield p
    cmds = p._commands()
    for sub in cmds.choices.values() if cmds else ():
        yield from _parsers(sub)


def test_ctl_takes_the_comet_to_talk_to(monkeypatch):
    from gw import commands
    asked = []

    def up_ship(who):
        asked.append(who)
        raise layout.GwError("not running")
    monkeypatch.setattr(commands, "_up_ship", up_ship)
    for flag in ("-s", "--comet"):
        with pytest.raises(SystemExit):
            cli.main(["ctl", flag, COMET, "our"])
    assert asked == [COMET, COMET]


def test_invite_create_hands_dont_wait_to_causeway(monkeypatch):
    from gw import commands
    ran = []
    monkeypatch.setattr(commands, "_need_release", lambda: None)
    monkeypatch.setattr(commands, "cmd_causeway", lambda rest: ran.append(rest) or 0)
    assert cli.main(["invite", "create"]) == cli.main(["invite", "create", "--dont-wait"]) == 0
    assert ran == [["invite", "create"], ["invite", "create", "--no-wait"]]


def test_old_names_still_work_but_are_not_listed():
    top = cli.build_parser()
    for argv, dest, value in ((["ships"], "cmd", "comets"), (["start", "--no-wait"], "dont_wait", True),
                              (["start"], "dont_wait", False), (["invite", "create", "--no-wait"], "dont_wait", True),
                              (["ctl", "--ship", "x", "our"], "comet", "x"), (["ctl", "-s", "x", "our"], "comet", "x")):
        assert getattr(top.parse_args(argv), dest) == value, argv
    for p in _parsers(top):
        for old in ("--no-wait", "--ship", "  ships"):
            assert old not in p.format_help(), p.prog


def test_help_is_plain():
    top = cli.build_parser()
    for p in _parsers(top):
        text = p.format_help()
        assert text == text.lower(), p.prog
        assert "usage" not in text and "positional" not in text and "groundwire_dir" not in text
        assert all(len(line) <= 82 for line in text.splitlines())
        assert p is top or p.text, p.prog
    text = top.format_help()
    assert text.startswith("gw <command>\n\n  mint") and text.endswith("gw <command> --help for options\n")
    rows = [ln for ln in text.splitlines() if ln.startswith("  ")]
    names = [r.split()[0] for r in rows]
    assert not set(names) & set(cli.HIDDEN)
    # two spaces after the longest command
    helps = {r.index(top._commands().choices[n].text) for r, n in zip(rows, names)}
    assert helps == {2 + max(map(len, names)) + 2}


@pytest.mark.parametrize("argv, first", [([], "gw <command>"), (["invite"], "gw invite <verb>"),
                                         (["ctl"], "gw ctl <verb> [options]")])
def test_a_command_left_unfinished_prints_its_help(argv, first, capsys):
    assert cli.main(argv) == 0
    out, err = capsys.readouterr()
    assert out.startswith(first + "\n") and not err


@pytest.mark.parametrize("argv, says", [(["nope"], "no command called nope"), (["invite", "nope"], "no verb called nope"),
                                        (["start", "--nope"], "--nope")])
def test_a_bad_command_line_is_one_line(argv, says, capsys):
    with pytest.raises(SystemExit) as e:
        cli.main(argv)
    err = capsys.readouterr().err
    assert e.value.code == 2 and says in err and "usage" not in err and "choose from" not in err


def test_json_goes_before_or_after_the_command():
    parse = cli.build_parser().parse_args
    assert parse(["--json", "status"]).json and parse(["status", "--json"]).json and not parse(["status"]).json


@pytest.mark.parametrize("cmd", ["mine", "logs", "name", "peers", "populate"])
def test_a_removed_command_does_not_parse(cmd):
    with pytest.raises(SystemExit):
        cli.build_parser().parse_args([cmd])


def test_causeway_passthrough_is_not_parsed(monkeypatch):
    seen = {}
    from gw import commands
    monkeypatch.setattr(commands, "cmd_causeway", lambda rest: seen.update(rest=rest) or 0)
    assert cli.main(["causeway", "spawn", "generate", "--invite", "x"]) == 0
    assert seen == {"rest": ["spawn", "generate", "--invite", "x"]}


# ------------------------------------------------------- causeway additions --

FAKE_MINER = """#!/usr/bin/env python3
import os, random, sys
# a comet name whose first syllables come from a counter file, so a prefix
# search terminates deterministically
args = sys.argv[1:]
prefix = None
if "--prefix" in args:
    prefix = args[args.index("--prefix") + 1]
n_file = os.environ["FAKE_MINER_COUNTER"]
n = int(open(n_file).read() or 0) + 1
open(n_file, "w").write(str(n))
syll = ["losref", "samfet", "fabreb", "nismul"]
first = prefix if prefix else (syll[n % 4] if n % 3 else "lostec")
print("seed: 0w1")
print("ring: 0w2")
print(f"comet: ~{first}-samfet-fabreb-nismul--matsyn-fonfen-hinrut-daplyd")
print("feed: 0w3.feed")
"""


@pytest.fixture
def fake_miner(tmp_path):
    m = tmp_path / "comet_miner"
    m.write_text(FAKE_MINER)
    m.chmod(0o755)
    counter = tmp_path / "counter"
    counter.write_text("0")
    os.environ["FAKE_MINER_COUNTER"] = str(counter)
    yield m, counter
    os.environ.pop("FAKE_MINER_COUNTER", None)


def test_candidates_lists_names_and_pick_takes_one(fake_miner, capsys, monkeypatch):
    miner, counter = fake_miner
    monkeypatch.setattr(cw, "patp_to_mnemonym", lambda p: ".nym." + p[1:7])
    r = cw.mine_comet_choice("ab" * 32, 0, 0, str(miner), candidates=3, pick=2)
    out = capsys.readouterr().out
    assert "candidate 3/3" in out and "Taking" in out
    assert r["comet"].startswith("~") and r["feed"] == "0w3.feed"
    assert int(counter.read_text()) == 3


def test_one_syllable_prefix_reruns_the_miner_until_it_matches(fake_miner, monkeypatch):
    miner, counter = fake_miner
    monkeypatch.setattr(cw, "patp_to_mnemonym", lambda p: p)
    r = cw.mine_comet_choice("ab" * 32, 0, 0, str(miner), prefix="los", candidates=1)
    assert r["comet"].startswith("~los")
    assert int(counter.read_text()) >= 1


def test_six_letter_prefix_goes_to_the_miner(fake_miner, monkeypatch):
    miner, counter = fake_miner
    monkeypatch.setattr(cw, "patp_to_mnemonym", lambda p: p)
    r = cw.mine_comet_choice("ab" * 32, 0, 0, str(miner), prefix="losref", candidates=1)
    assert r["comet"].startswith("~losref") and int(counter.read_text()) == 1


def test_prefix_validation():
    import click
    assert cw.validate_name_prefix("~LOS") == "los"
    assert cw.validate_name_prefix("losref") == "losref"
    for bad in ("lo", "losr", "los1", "zzzzzz"):
        with pytest.raises(click.UsageError):
            cw.validate_name_prefix(bad)


def test_phrase_file_is_0600_and_never_overwritten(tmp_path):
    import click
    p = tmp_path / "phrase"
    cw.write_phrase_file(str(p), "abandon " * 11 + "about")
    assert stat.S_IMODE(p.stat().st_mode) == 0o600
    assert p.read_text().split()[-1] == "about"
    with pytest.raises(click.UsageError):
        cw.write_phrase_file(str(p), "other")


# -------------------------------------------------------------------- shim --

def test_boot_sh_is_a_shim_that_translates_to_gw():
    shim = HERE.parent / "public" / "boot.sh"
    src = shim.read_text()
    assert len(src.splitlines()) < 90
    for old, new in (("--mint", '"$GW" mint'), ("--status", 'exec "$GW" status'),
                     ("--code", 'exec "$GW" code'), ("--stop", 'exec "$GW" stop'),
                     ("--comet", 'exec "$GW" start')):
        assert old in src and new in src
    assert "gwlib" not in src and "gwsup" not in src
    r = subprocess.run(["bash", "-n", str(shim)], capture_output=True)
    assert r.returncode == 0, r.stderr


def _boot_sh(tmp_path, *argv, minted=COMET):
    """What the shim runs, with a gw that writes its arguments down."""
    gw, log = tmp_path / "bin" / "gw", tmp_path / "log"
    gw.parent.mkdir(exist_ok=True)
    gw.write_text(f'#!/bin/sh\necho "$@" >> {log}\n[ "$1" = mint ] && echo {minted} > "$GW_MINTED"\nexit 0\n')
    gw.chmod(0o755)
    log.write_text("")
    shim = HERE.parent / "public" / "boot.sh"
    for bash in {"/bin/bash", "bash"}:              # 3.2 on macos
        log.write_text("")
        subprocess.run([bash, str(shim), *argv], check=True, capture_output=True,
                       env={**os.environ, "GROUNDWIRE_DIR": str(tmp_path)})
        yield log.read_text().splitlines()


def test_boot_sh_mint_splits_its_flags(tmp_path):
    for ran in _boot_sh(tmp_path, "--mint", "--invite", "x", "--port", "9000", "--vps", "--fief", "1.2.3.4:5",
                        "--no-wait"):
        assert ran == ["mint --invite x --fief 1.2.3.4:5", f"start {COMET} --port 9000 --vps --dont-wait"]
    for ran in _boot_sh(tmp_path, "--mint"):
        assert ran == ["mint", f"start {COMET}"]
    for ran in _boot_sh(tmp_path, "--mint", minted=""):     # an older gw boots what it mints
        assert ran == ["mint"]
    for ran in _boot_sh(tmp_path, "--comet", "~" + COMET, "--feed-file", "f"):
        assert ran == [f"start ~{COMET} --feed-file f"]
    for ran in _boot_sh(tmp_path):
        assert ran == ["start"]


# -------------------------------------------------------------------- mint --

@pytest.fixture
def minting(root, fake_miner, monkeypatch):
    from gw import commands, mint
    miner, _ = fake_miner
    monkeypatch.setattr(commands, "_need_release", lambda: None)
    monkeypatch.setattr(commands, "_preflight", lambda new_pier: None)
    monkeypatch.setattr(commands, "vere_bin", lambda: miner)
    monkeypatch.setattr(commands, "pill_file", lambda: miner)
    monkeypatch.setattr(mint, "miner_bin", lambda: miner)
    monkeypatch.setattr(commands, "first_boot", lambda *a, **k: pytest.fail("booted"))
    monkeypatch.setattr(Ship, "spawn_detached", lambda *a: pytest.fail("booted"))
    return root


def _minted():
    (name,) = layout.minted_ships()
    return name


def test_a_test_mint_ends_with_a_feed_to_boot(minting, monkeypatch, capsys):
    told = minting / "told"
    monkeypatch.setenv("GW_MINTED", str(told))
    assert cli.main(["mint", "--skip-attestation", "--fief", "1.2.3.4:34543", "--sponsor", "~" + COMET]) == 0
    name = _minted()
    assert layout.boot_feed(name).read_text().strip() == "0w3.feed"
    assert stat.S_IMODE(layout.boot_feed(name).stat().st_mode) == 0o600
    assert stat.S_IMODE((layout.mint_dir() / f"{name}-spawn.feed").stat().st_mode) == 0o600
    # the installer boots it next, so the hint would only show while it boots
    assert "gw start" not in capsys.readouterr().out and told.read_text().strip() == name
    cfg = layout.ShipConfig.load(name)
    cfg.read_proof(layout.spawn_proof(name))
    assert (cfg.verified, cfg.sponsor, cfg.ames_port) == (False, "~" + COMET, 34543)
    with pytest.raises(SystemExit):
        cli.main(["mint", "--skip-attestation", "--fief", "nonsense"])
    capsys.readouterr()
    monkeypatch.delenv("GW_MINTED")
    assert cli.main(["mint", "--skip-attestation"]) == 0
    assert "gw start " in capsys.readouterr().out


def test_a_mint_ends_after_finalize(minting, monkeypatch, capsys):
    from gw import mint
    new = "marzod-marzod-marzod-marzod"
    proof = layout.mint_dir() / f"{new}-spawn.proof.json"

    def spawn(args, md, raw):
        raw.write_text("0w1")
        proof.write_text(json.dumps({"patp": "~" + new}))
        return proof

    def finalize(cmd, **k):
        assert cmd[-5:] == [str(proof), "--feed-file", str(proof.with_name(f"{new}-spawn.feed")),
                            "--out-feed", str(layout.boot_feed(new))]
        layout.boot_feed(new).write_text("0w2")
        return subprocess.CompletedProcess(cmd, 0)
    monkeypatch.setattr(mint, "_spawn", spawn)
    monkeypatch.setattr(mint.subprocess, "run", finalize)
    assert cli.main(["mint"]) == 0
    assert _minted() == new and f"gw start {new}" in capsys.readouterr().out


@pytest.mark.parametrize("argv", [["mint"], ["mint", "--headless"]])
def test_a_mint_prompts_at_a_terminal(argv, minting, monkeypatch):
    from gw import mint
    ran = []

    def spawn(cmd, **k):
        ran.append(cmd)
        return subprocess.CompletedProcess(cmd, 1)
    monkeypatch.setattr(mint, "_tty", lambda: True)
    monkeypatch.setattr(mint.subprocess, "run", spawn)
    with pytest.raises(SystemExit):
        cli.main(argv)
    assert len(ran) == 1 and ran[0][-9:-6] == ["causeway", "spawn", "generate"]


def test_boot_flags_are_not_mint_flags():
    for flag in ("--port", "--ames-port", "--loom", "--gateway", "--pill"):
        assert vars(cli.build_parser().parse_args(["start", flag, "1"]))
        with pytest.raises(SystemExit):
            cli.build_parser().parse_args(["mint", flag, "1"])


# ---------------------------------------------------------------- releases --

def _tarball(path, pill="gw-base.pill"):
    import io
    import tarfile
    with tarfile.open(path, "w:gz") as tf:
        for w in ("gw", "gw-vere", "comet_miner", "boot.sh", pill):
            m = tarfile.TarInfo("./" + w)
            m.size = 1
            tf.addfile(m, io.BytesIO(b"1"))
    return str(path)


def test_a_release_is_its_files_in_bin_and_no_other_copy(tmp_path, monkeypatch):
    from gw import release
    gw = tmp_path / "gw"
    monkeypatch.setattr(layout, "GW_DIR", gw)
    monkeypatch.setattr(release, "GW_DIR", gw)
    monkeypatch.setattr(release, "platform_tag", lambda: "macos-aarch64")
    names = lambda: {f.name for f in (gw / "bin").iterdir()}  # noqa: E731
    release.install(from_file=_tarball(tmp_path / "1.tgz"))
    assert names() == {"gw", "gw-vere", "comet_miner", "gw-base.pill"}
    assert layout.pill_file().name == "gw-base.pill"
    # the next release's pill has another name: the old one goes with its release
    tag = release.install(from_file=_tarball(tmp_path / "2.tgz", "groundwire.pill"))
    assert names() == {"gw", "gw-vere", "comet_miner", "groundwire.pill"}
    assert {f.name for f in gw.iterdir()} == {"bin", "var"}
    assert not any(f.is_symlink() for f in (gw / "bin").iterdir()) and os.access(gw / "bin" / "gw", os.X_OK)
    assert release.installed("macos-aarch64") == tag
    # installing what is installed touches nothing and fetches nothing
    monkeypatch.setattr(release, "fetch", lambda *a, **k: pytest.fail("downloaded"))
    assert release.install(tag) == tag


def test_any_pill_will_do_and_two_need_a_choice(root):
    (root / "bin").mkdir()
    with pytest.raises(layout.GwError, match="no pill"):
        layout.pill_file()
    (root / "bin" / "a.pill").touch()
    assert layout.pill_file() == root / "bin" / "a.pill"
    (root / "bin" / "b.pill").touch()
    with pytest.raises(layout.GwError, match="--pill"):
        layout.pill_file()
    assert layout.pill_file(str(root / "bin" / "b.pill")).name == "b.pill"
    with pytest.raises(layout.GwError):
        layout.pill_file("nowhere.pill")


# One rule, shared with the website's install.sh: the highest-versioned
# promoted release; while none is promoted, the highest-versioned prerelease.

def _rel(tag, prerelease=True, draft=False):
    return {"tag_name": tag, "prerelease": prerelease, "draft": draft}


def test_latest_is_the_promoted_release_even_when_newer_prereleases_exist():
    from gw import release
    rels = [  # GitHub lists newest-created first; that order must not matter
        _rel("groundwire-alpha-2026.11.6"),
        _rel("groundwire-alpha-2026.11.4_3", prerelease=False),
        _rel("groundwire-alpha-2026.11.5"),
    ]
    assert release.pick_latest(rels) == "groundwire-alpha-2026.11.4_3"
    assert release.pick_latest(list(reversed(rels))) == "groundwire-alpha-2026.11.4_3"
    assert release.pick_latest(rels, prerelease=True) == "groundwire-alpha-2026.11.6"


def test_latest_falls_back_to_the_newest_prerelease_until_one_is_promoted():
    from gw import release
    rels = [_rel("groundwire-alpha-2026.11.5"), _rel("groundwire-alpha-2026.11.6"),
            _rel("groundwire-alpha-2026.11.4_2")]
    assert release.pick_latest(rels) == "groundwire-alpha-2026.11.6"


def test_latest_ignores_drafts_and_other_tag_families():
    from gw import release
    rels = [_rel("groundwire-alpha-2026.12.1", prerelease=False, draft=True),
            _rel("groundwire-daily-2026.12.9", prerelease=False),
            _rel("groundwire-alpha-2026.11.4_3", prerelease=False)]
    assert release.pick_latest(rels) == "groundwire-alpha-2026.11.4_3"
    with pytest.raises(layout.GwError):
        release.pick_latest([_rel("groundwire-daily-2026.12.9", prerelease=False)])


def test_version_order_is_numeric_not_list_order():
    from gw import release
    tags = ("groundwire-alpha-2026.11.4", "groundwire-alpha-2026.11.4_3", "groundwire-alpha-2026.11.9",
            "groundwire-alpha-2026.11.10", "groundwire-alpha-2026.9.30")
    assert release.pick_latest([_rel(t, prerelease=False) for t in tags]) == "groundwire-alpha-2026.11.10"
    v = release.tag_version
    assert v("groundwire-alpha-2026.11.4_3") > v("groundwire-alpha-2026.11.4")
    assert v("groundwire-alpha-2026.11.10") > v("groundwire-alpha-2026.11.9")
    assert v("groundwire-alpha-2026.11.4_3") == (2026, 11, 4, 3)


def test_resolve_latest_lists_the_release_repo_once(monkeypatch):
    from gw import release
    calls = []
    body = json.dumps([_rel("groundwire-alpha-2026.11.6"), _rel("groundwire-alpha-2026.11.4_3", prerelease=False)])
    monkeypatch.setattr(release, "_get", lambda url, timeout=30: calls.append(url) or body.encode())
    assert release.resolve_latest() == "groundwire-alpha-2026.11.4_3"
    assert release.resolve_latest(prerelease=True) == "groundwire-alpha-2026.11.6"
    assert calls == ["https://api.github.com/repos/gwbtc/release/releases?per_page=100"] * 2


# ----------------------------------------------------------------- network --

def test_the_ca_bundle_is_the_first_that_exists(tmp_path, monkeypatch):
    from gw import net
    a, b = tmp_path / "a.pem", tmp_path / "b.pem"
    b.touch()
    monkeypatch.setattr(net, "BUNDLES", (str(a), str(b)))
    monkeypatch.delenv("SSL_CERT_FILE", raising=False)
    assert net.ca_bundle() == str(b)
    a.touch()
    assert net.ca_bundle() == str(a)
    own = tmp_path / "own.pem"
    monkeypatch.setenv("SSL_CERT_FILE", str(own))
    assert net.ca_bundle() == str(a)            # it names a file that is not there
    own.touch()
    assert net.ca_bundle() == str(own)
    monkeypatch.delenv("SSL_CERT_FILE")
    monkeypatch.setattr(net, "BUNDLES", ())
    import certifi
    assert net.ca_bundle() == certifi.where()


def test_every_request_verifies_and_fails_in_one_line(monkeypatch):
    import ssl
    import urllib.error
    from gw import net
    seen = {}

    def refuse(req, timeout, context):
        seen["ctx"] = context
        raise urllib.error.URLError(OSError(8, "nodename nor servname provided"))
    monkeypatch.setattr(net.urllib.request, "urlopen", refuse)
    with pytest.raises(layout.GwError) as e:
        net.urlopen("https://api.github.com/x", timeout=1)
    assert str(e.value) == "could not reach api.github.com: nodename nor servname provided"
    assert seen["ctx"].verify_mode == ssl.CERT_REQUIRED and seen["ctx"].check_hostname


def test_every_https_request_goes_through_net():
    for p in (HERE / "gw").glob("*.py"):
        if p.name not in ("net.py", "web.py"):      # web.py asks the ship on this machine
            assert "urllib.request.urlopen" not in p.read_text(), p.name


# -------------------------------------------------------------- completion --

@pytest.mark.parametrize("shell", ["zsh", "bash", "fish"])
def test_the_completion_script_is_valid_and_complete(shell, tmp_path):
    import shutil
    from gw import completion
    cmds = completion.commands(cli.build_parser())
    text = getattr(completion, shell)(cmds)
    assert "start" in text and ("--skip-attestation" in text or "-l skip-attestation" in text)
    assert not any(h in [c.name for c in cmds] for h in cli.HIDDEN)
    if not shutil.which(shell):
        pytest.skip(f"no {shell} here")
    (tmp_path / "script").write_text(text)
    r = subprocess.run([shell, "-n", str(tmp_path / "script")], capture_output=True, text=True)
    assert r.returncode == 0 and not r.stderr, r.stderr


def test_bash_completes_commands_flags_and_the_folders_in_piers(root, tmp_path):
    from gw import completion
    script = tmp_path / "gw.bash"
    script.write_text(completion.bash(completion.commands(cli.build_parser())))
    (root / "piers" / "my ship").mkdir()

    def tab(*words):
        ask = ('source "$0"; COMP_WORDS=("$@"); COMP_CWORD=$(($#-1)); _gw; '
               'for w in ${COMPREPLY[@]+"${COMPREPLY[@]}"}; do echo "$w"; done')
        r = subprocess.run(["bash", "-c", ask, str(script), "gw", *words], capture_output=True, text=True, check=True,
                           env={**os.environ, "GROUNDWIRE_DIR": str(root)})
        return r.stdout.splitlines()
    assert tab("sta") == ["start", "status"]
    assert sorted(tab("start", "")) == sorted([COMET, OTHER, "my\\ ship"])
    assert tab("stop", "los") == [COMET]
    assert tab("start", "--po") == ["--port"]
    assert tab("invite", "") == ["create", "show"]
    assert tab("version", "") == tab("start", "--port", "") == []


@pytest.mark.parametrize("shell, where", [("zsh", "gw/completions/gw.zsh"), ("fish", ".config/fish/completions/gw.fish"),
                                          ("bash", ".local/share/bash-completion/completions/gw")])
def test_completion_is_installed_for_the_login_shell_only(shell, where, tmp_path, monkeypatch):
    from gw import completion
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("SHELL", f"/bin/{shell}")
    monkeypatch.setattr(completion, "GW_DIR", tmp_path / "gw")
    (tmp_path / ".zshrc").write_text("# mine\n")
    for _ in range(2):
        completion.install()
    assert [p.relative_to(tmp_path).as_posix() for p in tmp_path.rglob("*") if p.is_file()
            and p.name != ".zshrc"] == [where]
    rc = (tmp_path / ".zshrc").read_text()
    assert rc.count("source") == (1 if shell == "zsh" else 0) and rc.startswith("# mine\n")


def test_a_new_terminal_is_asked_for_only_when_gw_is_not_on_the_path(tmp_path, monkeypatch):
    from gw import release
    monkeypatch.setattr(release, "GW_DIR", tmp_path / "gw")
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.setenv("SHELL", "/bin/zsh")
    monkeypatch.setenv("PATH", str(tmp_path / "tools"))
    assert release.ensure_on_path() is False
    _vere(tmp_path / "tools" / "gw", "1.0")
    assert release.ensure_on_path() is True


# ------------------------------------------------------------------- agent --

def _skills_tarball(files: dict[str, str]) -> bytes:
    import io
    import tarfile
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w:gz") as tf:
        tf.addfile(tarfile.TarInfo("skills-master/"))
        for name, body in files.items():
            info = tarfile.TarInfo(f"skills-master/{name}")
            info.size = len(body.encode())
            tf.addfile(info, io.BytesIO(body.encode()))
    return buf.getvalue()


def test_agent_lists_only_the_agents_installed_here(monkeypatch, capsys):
    from gw import agents
    monkeypatch.setitem(agents.AGENTS, "claude", agents.Agent("claude", "claude code", lambda: ""))
    assert cli.main(["agent"]) == 0
    assert "no agent found here" in capsys.readouterr().out
    monkeypatch.setitem(agents.AGENTS, "claude", agents.Agent("claude", "claude code", lambda: "/bin/claude"))
    assert cli.main(["agent"]) == 0
    assert "  claude  claude code" in capsys.readouterr().out


def test_agent_fails_when_the_agent_is_not_installed(managed, monkeypatch, capsys):
    from gw import agents
    monkeypatch.setitem(agents.AGENTS, "claude", agents.Agent("claude", "claude code", lambda: ""))
    with pytest.raises(SystemExit):
        cli.main(["agent", "claude"])
    assert "claude is not installed here" in capsys.readouterr().err


def test_agent_claude_adds_the_comet_and_the_skills_only_when_asked(managed, monkeypatch, tmp_path, capsys):
    from gw import agents, web
    calls = []
    monkeypatch.setitem(agents.AGENTS, "claude", agents.Agent("claude", "claude code", lambda: "/bin/claude"))
    monkeypatch.setattr(Ship, "agent_running", lambda self, dude: dude == "mcp-server")

    def login(self):
        import http.cookiejar as cj
        self.base = "http://127.0.0.1:8080"
        self.jar.set_cookie(cj.Cookie(0, f"urbauth-~{COMET}", "0v1.abc", None, False, "127.0.0.1", False,
                                      False, "/", True, False, None, False, None, None, {}))
        return True
    newest = {f"{n}/SKILL.md": n for n in agents.URBIT_SKILLS}
    monkeypatch.setattr(web.ShipWeb, "login", login)
    monkeypatch.setattr(agents, "claude_add_mcp", lambda *a: calls.append(a))
    monkeypatch.setattr(agents, "fetch_skills", lambda: calls.append("fetch") or _skills_tarball(newest))
    cc = tmp_path / "cc"
    monkeypatch.setenv("CLAUDE_CONFIG_DIR", str(cc))
    assert cli.main(["agent", "claude"]) == 0
    assert calls == [("/bin/claude", COMET, "http://localhost:8080/mcp", f"urbauth-~{COMET}=0v1.abc")]
    assert not cc.exists()
    # a plugin has one skill; a link stands for another
    (cc / "plugins/synced/u/p/skills/hoon").mkdir(parents=True)
    (cc / "plugins/synced/u/p/skills/hoon/SKILL.md").write_text("old")
    (tmp_path / "mine").mkdir()
    (tmp_path / "mine" / "SKILL.md").write_text("mine")
    (cc / "skills").mkdir()
    (cc / "skills" / "urbit-mcp").symlink_to(tmp_path / "mine")
    capsys.readouterr()
    assert cli.main(["agent", "claude", COMET, "--skills"]) == 0
    assert calls[-1] == "fetch"
    assert sorted(p.name for p in (cc / "skills").iterdir()) == ["chorus-memories", "urbit-aqua-tests", "urbit-mcp"]
    assert "installed in" in capsys.readouterr().out
    # all there: no download
    del calls[:]
    assert cli.main(["agent", "claude", "--skills"]) == 0
    assert "fetch" not in calls and "--update-skills" in capsys.readouterr().out
    # nothing new: a download, and nothing written
    (cc / "skills" / "chorus-memories" / ".DS_Store").write_text("")
    assert cli.main(["agent", "claude", "--update-skills"]) == 0
    out = capsys.readouterr().out
    assert "fetch" in calls and "up to date" in out and "hoon is a link or comes from a plugin" in out
    # one skill changed upstream; the link and the plugin are not ours
    newest["urbit-aqua-tests/references/new.md"] = "new"
    assert cli.main(["agent", "claude", "--update-skills"]) == 0
    assert "updated in" in capsys.readouterr().out
    assert (cc / "skills/urbit-aqua-tests/references/new.md").read_text() == "new"
    assert (tmp_path / "mine" / "SKILL.md").read_text() == "mine"
    assert (cc / "plugins/synced/u/p/skills/hoon/SKILL.md").read_text() == "old"
    assert [p.name for p in (cc / "skills").glob(".*")] == []


def test_skills_are_read_from_the_tarball_and_written_whole(tmp_path):
    from gw import agents
    tar = _skills_tarball({"hoon/SKILL.md": "hoon", "hoon/references/a.md": "a", "other/SKILL.md": "no"})
    skills = agents.read_skills(tar, ("hoon",))
    assert skills == {"hoon": {"SKILL.md": b"hoon", "references/a.md": b"a"}}
    dest = tmp_path / "skills"
    (dest / "hoon").mkdir(parents=True)
    (dest / "hoon" / "stale").write_text("x")
    agents.write_skill(dest, "hoon", skills["hoon"])
    assert agents.skill_on_disk(dest / "hoon") == skills["hoon"]
    assert agents.skill_hash(agents.skill_on_disk(dest / "hoon")) == agents.skill_hash(skills["hoon"])
    with pytest.raises(layout.GwError, match="no skill called gone"):
        agents.read_skills(tar, ("gone",))
    with pytest.raises(layout.GwError, match="bad path"):
        agents.read_skills(_skills_tarball({"hoon/SKILL.md": "", "hoon/../../evil": ""}), ("hoon",))


def test_the_server_is_named_for_the_pier_folder_as_claude_allows():
    from gw import agents
    assert agents.mcp_name(COMET) == COMET
    assert agents.mcp_name("my zod.v2") == "my_zod_v2"


def test_skills_claude_has_anywhere_are_not_fetched(tmp_path, monkeypatch):
    from gw import agents
    monkeypatch.setenv("CLAUDE_CONFIG_DIR", str(tmp_path))
    for d in ("skills/hoon", "skills/synced/x/urbit-mcp", "skills/.trash/chorus-memories",
              "plugins/synced/u/p/skills/urbit-aqua-tests", "elsewhere/skills/chorus-memories"):
        (tmp_path / d).mkdir(parents=True)
        (tmp_path / d / "SKILL.md").write_text("")
    assert [agents.has_skill(s) for s in agents.URBIT_SKILLS] == [True, True, True, False]
    (tmp_path / "plugins" / "installed_plugins.json").write_text(json.dumps(
        {"plugins": {"p@m": [{"installPath": str(tmp_path / "elsewhere")}]}}))
    assert agents.has_skill("chorus-memories")


def test_a_pier_gw_did_not_make_is_found_by_its_path(root, tmp_path):
    zod = tmp_path / "gals" / "zod"
    (zod / ".urb").mkdir(parents=True)
    cfg = layout.foreign_pier(str(zod))
    assert cfg.pier == zod and cfg.http_port == 0 and Ship(cfg).sock == zod / ".urb" / "conn.sock"
    (zod / ".http.ports").write_text("12321 insecure loopback\n8081 insecure public\n")
    assert layout.foreign_pier(str(zod)).http_port == 8081
    assert layout.foreign_pier(str(root / "piers" / COMET)) is None
    assert layout.foreign_pier(str(tmp_path / "gals")) is None
