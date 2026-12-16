# Groundwire

This repo contains the `%gw-btc` desk, the Causeway minting tool (`causeway/`), the installer users run (`causeway/public/boot.sh`) and the onboarding guides (`onboarding/`). The Wallet a ship runs comes with grubbery.

The `%gw-btc` desk was called `%groundwire` until it was renamed to match
the one PKI domain it serves. A ship installed from a release older than
that rename keeps an inert `%groundwire` desk; it can be uninstalled.


The `%gw-btc` desk runs two Gall agents (`gw-btc/desk.bill`):

- **`%gw-btc`** — scans Bitcoin for comet attestations and updates the ship's
  Jael accordingly. It reads the chain through the `%bitcoin-client` agent
  (via `++light-client-agent:lca`), not `%light-client`. This agent used to be
  called `%urb-watcher`; that name is retired and survives only in older docs.
- **`%gevulot`** — the identity control pane. Sponsor-mediated peer
  discovery, the public index's start and provenance, and the derived view
  of every identity the ship holds (`ops/doc/gevulot-state-model.md`). It
  replaced `%urb-snapshot`, which published a monolithic index snapshot to
  S3: a sponsor now pushes attestations, each carrying its own proof.

## Branches and releases

- **`gw/release`** is the default and the only development branch: pull requests merge straight into it. `hd/cc-landing` was its name until 2026-11-03.
- gwbtc/urbit and gwbtc/vere work the same way, each with a `gw/release`, plus a `gw/upstream` that lags it and is what we offer the urbit organization's repos.
- **Releases are cut from [gwbtc/release](https://github.com/gwbtc/release)**, not from here: that repo's workflow pins every input of a release by commit (this repo's `gw/release` commit among them), builds the pill and the runtime, boots the pill, and publishes a prerelease on every merge. To ship a change from this repo, merge it here, then move the `GROUNDWIRE_BRANCH` pin there (`./bump GROUNDWIRE_BRANCH gw/release`) in a pull request. A merge here also deploys `%gw-btc` to the distribution ship for over-the-air updates.
- What "latest" means, everywhere (the website's `install.sh`, `gw install`, `gw update`): the highest-versioned `groundwire-alpha-*` release whose pre-release box has been cleared. While none is cleared, the highest-versioned prerelease. Every merge to gwbtc/release publishes a prerelease that nobody is handed by default; promoting one (`gh release edit <tag> -R gwbtc/release --prerelease=false --latest`) is the release. `--prerelease` on any of them takes the newest build regardless; `--version <tag>` pins one. Tags are ordered by their numeric fields, not by GitHub's list order (`2026.11.4_3` > `2026.11.4`, `2026.11.10` > `2026.11.9`).

## Installation

If you're interesting in running a Groundwire ship, go to [groundwire.io](https://groundwire.io/) and use the one-line command.

To install these desks for development purposes, you'll need to be running a ship using versions of Arvo and Vere with Groundwire's modifications. Until these modifications get merged into the official distros, setting a ship up in this way is a bit of an esoteric process. 

See the onboarding directory for elaboration on the boot process and additional tooling we use.

To bring up a Groundwire confidential comet from scratch — build the runtime and the pill, mint an identity with Causeway, boot the ship, install the desks, sync a Bitcoin light client and verify a peer — follow [`ops/doc/OPERATIONS.md`](ops/doc/OPERATIONS.md). It carries the known-good timings and the failure modes that have cost the most time.

`build.zig` assembles the desk in `zig-out/`: the files in `gw-btc/`, the Bitcoin types and libraries from [`gwbtc/node`](https://github.com/gwbtc/node) at the commit `node_commit` pins, and the files `vendor/` holds from other desks. Change a Bitcoin type in `gwbtc/node` first, then bump `node_commit`. To install the desk on a ship:

1. `|new-desk %gw-btc`
2. `|mount %gw-btc`
3. `$ zig build -Ddesk=path/to/zod/gw-btc`
4. `|commit %gw-btc`
5. `|install our %gw-btc`

`zig build -Dnode=path/to/node` builds against a local `gwbtc/node` checkout instead of the pinned commit.
