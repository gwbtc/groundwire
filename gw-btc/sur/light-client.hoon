::  sur/light-client.hoon
::
::  Verbatim copy of gwbtc/node sur/bitcoin/client.hoon at 98916e4 (develop as of
::  2026-12-09: the %mempool cases and config). Moves with NODE_REF in
::  gwbtc/release: a fact whose case is not in this union fails +!< in the
::  subscriber, gall kicks, the agent re-watches, and the ship spins (seen in
::  the pill's validate boot on 2026-11-03, with %config).
::  %bitcoin-client gives every fact under ONE mark, %bitcoin-client-update,
::  carrying a $bitcoin-client-update: a head tag naming the case and the
::  case's update arm as .p.  The whole union has to be here, not just the
::  cases %gw-btc reads: +!< checks that the incoming vase's type fits ours,
::  and the agent types every fact as the full union.
::
::    watch path                       case
::    /is-synced                       %is-synced              is-synced:update
::    /best-block                      %best-block             best-block:update
::    /block-header/height/<height>    %block-header-by-height
::    /block-filter/height/<height>    %block-filter-by-height
::    /block/height/<height>           %block-by-height
::    /transaction/<block-hash>/<txid> %transaction
::
::  Until node develop 29a84c8 each case had its own mark
::  (%bitcoin-client-is-synced, …); the old mar/bitcoin-client/ files stay in
::  this desk so a fact from an older %bitcoin-client is still buildable --
::  an unbuildable mark on a fact to a thread takes spider down -- and is
::  then skipped.
::
/-  *bitcoin-common,
    b-net=bitcoin-network
|%
::
+$  config
  $:  verb=?
      target-addresses=@ud
      target-peers=@ud
      target-priority-peers=@ud
      minimum-peer-protocol-version=@ud
      required-peer-services=services:b-net
      priority-peer-base-ping-average=@dr
      priority-peer-minimum-uptime=@dr
      peer-handshake-timeout=@dr
      ping-interval=@dr
      pending-req-retry-interval=@dr
      header-sync-retry-interval=@dr
      tx-inv-broadcast-retry-interval=@dr
      tx-broadcast-cache-expiration=@dr
      blacklist-cleanup-interval=@dr
      filter-cache-range=@ud
      block-cache-range=@ud
      mempool-cleanup-interval=@dr
      mempool-expiry-duration=@dr
      mempool-max-txs=@ud
  ==
::
+$  bitcoin-client-action
  $%  [%broadcast-transaction p=broadcast-transaction:action]
      [%connect-peer p=connect-peer:action]
      [%disconnect-peer p=disconnect-peer:action]
      [%ban-peer p=ban-peer:action]
      [%unban-peer p=unban-peer:action]
      [%add-address p=add-address:action]
      [%del-address p=del-address:action]
      [%configure p=configure:action]
  ==
::
+$  bitcoin-client-update
  $%  [%is-synced p=is-synced:update]
      [%best-block p=best-block:update]
      [%best-filter-header p=best-filter-header:update]
      [%block-header-by-hash p=block-header-by-hash:update]
      [%block-header-by-height p=block-header-by-height:update]
      [%filter-header-by-hash p=filter-header-by-hash:update]
      [%filter-header-by-height p=filter-header-by-height:update]
      [%block-filter-by-hash p=block-filter-by-hash:update]
      [%block-filter-by-height p=block-filter-by-height:update]
      [%block-by-hash p=block-by-hash:update]
      [%block-by-height p=block-by-height:update]
      [%transaction p=transaction:update]
      [%mempool-is-active p=mempool-is-active:update]
      [%mempool p=mempool:update]
      [%mempool-by-wtxid p=mempool-by-wtxid:update]
      [%mempool-by-script-hash p=mempool-by-script-hash:update]
      [%peers p=peers:update]
      [%addresses p=addresses:update]
      [%blacklist p=blacklist:update]
      [%config p=config:update]
  ==
::
++  action
  |%
  ::
  +$  broadcast-transaction  transaction
  +$  connect-peer           earth-address
  +$  disconnect-peer        earth-address
  +$  ban-peer               [=earth-address reason=@t expiration=(unit @dr)]
  +$  unban-peer             earth-address
  +$  add-address            earth-address
  +$  del-address            earth-address
  +$  configure              (list config-action)
  ::
  --
::
+$  config-action
  $%  [%verb p=?]
      [%target-addresses p=@ud]
      [%target-peers p=@ud]
      [%target-priority-peers p=@ud]
      [%filter-cache-range p=@ud]
      [%block-cache-range p=@ud]
      [%mempool p=?]
      [%mempool-max-txs p=@ud]
  ==
::
++  update
  |%
  +$  config  ^config
  ::
  +$  is-synced  ?
  ::
  +$  best-block
    $%  [%new =block-height =block-hash]
    $:  %reorg-rollback
        last-common=[=block-height =block-hash]
        stale-branch=(list [=block-height =block-hash])
    ==  ==
  +$  best-filter-header  [=block-height =block-hash]
  ::
  +$  block-header-by-hash
    $@  ~
    $:  block-info
        =block-header
    ==
  +$  block-header-by-height
    $:  block-info
        =block-header
    ==
  ::
  +$  filter-header-by-hash
    $@  ~
        @ux
  +$  filter-header-by-height
    @ux
  ::
  +$  block-filter-by-hash
    $@  ~
    $:  block-info
        filter=hexb
    ==
  ::
  +$  block-filter-by-height
    $:  block-info
        filter=hexb
    ==
  ::
  +$  block-by-hash
    $@  ~
    $:  block-info
        =block
    ==
  ::
  +$  block-by-height
    $:  block-info
        =block
    ==
  ::
  +$  transaction
    $@  ~
    $:  block-info
        index=@ud
        =txid
        =wtxid
        =^transaction
    ==
  ::
  +$  mempool-is-active  ?
  ::
  +$  mempool
    $%  [%all =^mempool]
        [%put =wtxid =mempool-entry]
        [%del dels=(set [=wtxid reason=?(%evicted %confirmed)])]
    ==
  ::
  +$  mempool-by-wtxid  [=wtxid mempool-entry]
  ::
  +$  mempool-by-script-hash  [=wtxid mempool-entry]
  ::
  +$  peers
    $%  [%all peers=(map earth-address earth-peer-info)]
        [%put address=earth-address info=earth-peer-info]
        [%del address=earth-address]
    ==
  ::
  +$  addresses
    $%  [%all addresses=earth-addresses]
        [%put address=earth-address info=earth-address-info]
        [%del address=earth-address]
    ==
  ::
  +$  blacklist
    $%  [%all blacklist=earth-blacklist]
        [%put address=earth-address info=earth-blacklist-info]
        [%del address=earth-address]
    ==
  ::
  --
::
+$  earth-addresses
  %+  map
      earth-address
      earth-address-info
+$  earth-address
  $:  net-id=network-address-id:b-net
      address=@ux
      port=@ud
  ==
+$  earth-address-info
  $:  =address-provenance
      =address-rank
      =last-heard
      =services:b-net
  ==
+$  earth-peer-info
  $:  handshake-done=_|
      wtxidrelay=_|
      =services:b-net
      connection-opened=time
      =last-heard
      =ping-average
  ==
+$  earth-blacklist
  %+  map
      earth-address
      earth-blacklist-info
+$  earth-blacklist-info
  $:  when=time
      reason=@t
      expiration=(unit @dr)
  ==
+$  address-rank
  $~  %unknown
  $?  %priority
      %known
      %unknown
  ==
+$  address-provenance
  $%  [%userspace ~]
      [%network who=earth-address]
  ==
+$  last-heard    (unit time)
+$  ping-average  (unit @dr)
::
+$  confirmations  (unit @ud)
::
+$  next-block-hash  (unit block-hash)
::
+$  block-info
  $:  =block-hash
      =block-height
      =confirmations
      =next-block-hash
      =chainwork
  ==
::
+$  mempool  (map wtxid mempool-entry)
+$  mempool-entry
  $:  =time
      =txid
      =weight
      =transaction
  ==
::
--

