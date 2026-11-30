#!/usr/bin/env bash
#
# boot.sh is gone; its job moved into the `gw` command that ships in the
# same tarball (one binary: install, mint, start, stop, status, code, logs,
# name, peers, update, invite).  This file stays for one more release so
# the old curl line and the website's installer keep working: it translates
# the old flags into gw subcommands and execs gw.
#
#   boot.sh --mint [--invite CODE] [--vps] [--version TAG]   -> gw mint ..., then gw start ...
#   boot.sh --comet ~x [--feed-file F]                        -> gw start ~x [--feed-file F]
#   boot.sh --status / --code / --stop --comet ~x             -> gw status / gw code / gw stop ~x
#
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
GW_DIR="${GROUNDWIRE_DIR:-$HOME/.groundwire}"
GW=""
for c in "$HERE/gw" "$GW_DIR/bin/gw" "$GW_DIR/current/gw"; do
  if [ -x "$c" ]; then GW="$c"; break; fi
done
if [ -z "$GW" ] && command -v gw >/dev/null 2>&1; then GW="$(command -v gw)"; fi
if [ -z "$GW" ]; then
  echo "boot.sh: this release has no gw next to it; install it first:" >&2
  echo "  curl -fsSL https://groundwire.io/install.sh | bash" >&2
  exit 1
fi

mode=""; comet=""; mint=(); start=()
while [ $# -gt 0 ]; do
  case "$1" in
    --mint|--remint)       mode="mint"; shift ;;
    --skip-attestation)    mode="mint"; mint+=(--skip-attestation); shift ;;
    --invite)              mode="mint"; mint+=(--invite "$2"); shift 2 ;;
    --sponsor|--fief|--version)
                           mint+=("$1" "$2"); shift 2 ;;
    --port|--ames-port|--gateway|--loom|--proof|--feed-file)
                           start+=("$1" "$2"); shift 2 ;;
    --feed)                f="$(mktemp)"; chmod 600 "$f"; printf '%s\n' "$2" > "$f"; start+=(--feed-file "$f"); shift 2 ;;
    --comet)               comet="$2"; shift 2 ;;
    --vps)                 start+=(--vps); shift ;;
    --headless)            mint+=(--headless); shift ;;
    --resume)              mint+=(--resume); shift ;;
    --no-wait|--detach)    start+=(--no-wait); shift ;;
    --status)              mode="status"; shift ;;
    --code)                mode="code"; shift ;;
    --stop)                mode="stop"; shift ;;
    --dir)                 export GROUNDWIRE_DIR="$2"; shift 2 ;;
    --sha256|--redownload|--no-supervisor) [ "$1" = "--sha256" ] && shift; shift ;;
    -h|--help)             exec "$GW" --help ;;
    *) echo "boot.sh: unknown argument $1 (this script only translates to gw; run gw --help)" >&2; exit 2 ;;
  esac
done

# bash 3.2, which macOS ships, calls an empty array unset: hence ${a[@]+...}
echo "boot.sh is retired: running gw instead" >&2
case "$mode" in
  mint)   GW_MINTED="$(mktemp)"; export GW_MINTED
          "$GW" mint ${mint[@]+"${mint[@]}"}
          comet="$(cat "$GW_MINTED")"; rm -f "$GW_MINTED"; unset GW_MINTED
          # a gw from before the split has booted it already
          if [ -z "$comet" ]; then exit 0; fi
          exec "$GW" start "$comet" ${start[@]+"${start[@]}"} ;;
  status) exec "$GW" status ${comet:+"$comet"} ;;
  code)   exec "$GW" code ${comet:+"$comet"} ;;
  stop)   exec "$GW" stop ${comet:+"$comet"} ;;
  *)      exec "$GW" start ${comet:+"$comet"} ${start[@]+"${start[@]}"} ;;
esac
