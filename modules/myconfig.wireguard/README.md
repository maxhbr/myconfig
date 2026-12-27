# `myconfig.wireguard` — WireGuard mesh client

Option-based NixOS module that turns a host into a WireGuard mesh
participant against the rendezvous server defined in
`hosts/metadata.json`. It builds the peer list automatically from the
metadata, falls back to the rendezvous host as a catch-all router, and
provides a runtime probe so roaming laptops can opportunistically use
direct LAN endpoints when they're at home.

The matching server side (NAT/MASQUERADE for the wg subnet, dnsmasq for
`*.<wg>.maxhbr.local`) lives in
`hosts/host.vserver/service.wireguard-server/`.

---

## Topology

```
                       ┌────────────────────────┐
                       │  vserver (rendezvous)  │
                       │  10.199.199.1          │
                       │  public IP             │
                       │  dnsmasq, NAT, catch-  │
                       │  all 10.199.199.0/24   │
                       └─────────┬──────────────┘
                                 │ public Internet
                                 │
                ┌────────────────┼────────────────────┐
                │                │                    │
                │       home LAN 192.168.1.0/24       │
                │                │                    │
        ┌───────▼──────┐ ┌───────▼──────┐ ┌───────────▼─────┐
        │ thing        │ │ nas          │ │ nuc, r6c, ...   │
        │ 192.168.1.60 │ │ 192.168.1.9  │ │ (LAN-anchored,  │
        │ 10.199.199.60│ │ 10.199.199.6 │ │  fixIp)         │
        └──────────────┘ └──────────────┘ └─────────────────┘
                ╲                ╲                  ╱
                 ╲                ╲                ╱  direct LAN
                  ╲────── full mesh on home LAN ──╱   wg endpoints

        ┌──────────────┐                     ┌──────────────┐
        │ f13 (laptop) │ ── roams between ── │ Pixel9 (mob.)│
        └──────────────┘                     └──────────────┘
```

* **Single source of truth**: `hosts/metadata.json`. Each host has
  `network` (LAN id, e.g. `home`), an optional `ip4` (LAN IP), and
  `wireguard.<wg>.{ip4,pubkey}`. The rendezvous host is named in
  `metadata.networks.<wg>.peer`.
* **Full mesh** in cryptokey-routing terms: every host has every other
  host as a wg peer. There is no "client / server" role at the protocol
  level.
* **LAN optimization**: if both ends share `network`, the peer entry
  uses the LAN `ip4` as endpoint, so traffic stays on the LAN.
* **Off-LAN reach**: the rendezvous peer carries a wider
  `allowedIPs = ["10.199.199.0/24"]` so any wg subnet traffic that
  doesn't have a more-specific `/32` peer falls through to vserver,
  which forwards via its `net.ipv4.ip_forward = 1` + NAT setup.

---

## How peers are derived

`getWgPeersFor wgInterface thisHostName roaming` (file-local in
`default.nix`) walks every other host in metadata that has both
`wireguard.<wg>.ip4` and `wireguard.<wg>.pubkey` and emits one peer
entry per host with these rules:

| Condition                                                                         | `allowedIPs`         | `endpoint`                | `persistentKeepalive` |
| --------------------------------------------------------------------------------- | -------------------- | ------------------------- | --------------------- |
| Same `network` as me, and peer has `ip4` (LAN-anchored)                           | `[<peer-wg-ip>/32]`  | `<peer-lan-ip>:51820`     | _(none — LAN)_        |
| Peer has no `network` (the public rendezvous), and has `ip4`                       | `[<peer-wg-ip>/32]`  | `<peer-pub-ip>:51820`     | `25` _(NAT keepalive)_|
| Peer is the rendezvous host                                                       | + `10.199.199.0/24`  | (as above)                | (as above)            |
| Peer has no `ip4` (e.g. phone)                                                    | `[<peer-wg-ip>/32]`  | _(none — peer initiates)_ | _(none)_              |
| Peer is roaming (`metadata.hosts.<peer>.wireguard.<wg>.roaming = true`)           | `[]` _(ghost peer)_  | _(none — peer initiates)_ | _(none)_              |
| Peer is on a different `network` than me (a box at another site)                  | `[]` _(ghost peer)_  | _(none)_                  | _(none)_              |
| `roaming = true` and peer is on my `network`                                      | `[]` _(ghost peer)_  | _(none)_                  | _(none)_              |

A peer whose `network` differs from mine is treated like a roaming peer:
it is emitted as a **ghost** (empty `allowedIPs`, no endpoint) on every
host except the rendezvous. Its `ip4` belongs to a private segment we
are not on, so baking it as a static `endpoint` would black-hole the
traffic — and the per-peer `/32` would shadow the rendezvous catch-all,
so nothing would ever fall back to the relay. All its traffic therefore
goes through the rendezvous, which keeps the real `/32` (endpoint
learned at runtime) so it can route that peer's relayed traffic.

This covers hosts like `optiplex`, which sits on a foreign LAN at
another site (`network = "offside"`): every home host reaches it over
the wg mesh, relayed by the rendezvous, and it reaches the home hosts
the same way. No `ip4` is needed (or meaningful) for such a host — leave
it out of `metadata.json`.

A roaming peer is now emitted as a **ghost on every host except the
rendezvous** (empty `allowedIPs`, no endpoint), not just on the roaming
host itself. The rendezvous/relay hub is exempt: its `allowedIPs` double
as WireGuard's ingress filter and its cryptokey route, so it must keep
the roaming peer's real `/32` (endpoint still suppressed — learned at
runtime) or it would silently drop every inner packet from that peer and
lose the return path, breaking the relay itself. This is
the fix for the off-LAN return-path black-hole: previously a
LAN-anchored host baked a static `/32` for a roaming peer with no
endpoint, so once that peer roamed off the LAN it relayed via the
rendezvous and never contacted the LAN host directly — yet the `/32`
shadowed the rendezvous `10.199.199.0/24` catch-all (longest-prefix
match), so replies were cryptokey-routed to an endpoint-less peer and
silently dropped. Ghosting the roaming peer symmetrically lets those
replies fall through to the rendezvous relay in both directions. The
**reverse roaming probe** (below) promotes the peer back to a direct
`/32` when it's genuinely on the home LAN.

The kernel does **longest-prefix-match** on `allowedIPs`, so a per-peer
`/32` always wins over the rendezvous catch-all when we *do* have a
direct path. When we don't, packets for that peer's wg IP fall through
to the rendezvous and get forwarded.

Critically, **a roaming peer's `ip4` is a snapshot, not a reservation**:
the next time their laptop joins home Wi-Fi, the router may hand it a
different address. So we must *not* bake that ip4 into other hosts'
peer entries as a static `endpoint` — if we did, replies destined for
the (now stale) LAN ip would be sent into the void. WireGuard endpoint
roaming will discover the peer's actual outer source address the first
time it sends us a packet (directly or via the rendezvous relay).

---

## Per-host roles

### LAN-anchored host

A wired box on the home LAN (workstation, nuc, nas, r6c, thing, …).
Idiomatic config:

```nix
imports = [
  (myconfig.metadatalib.fixIp "enp0s20u2")  # static LAN IP, gateway, DNS
];
myconfig.wireguard.wg0 = {
  enable           = true;
  privateKeySource = ../../priv/secrets/wireguard.<host>.age;
};
```

Effect:

* `fixIp` opens `UDP/51820` only on the named LAN interface, so the
  port is exposed on the home LAN but **not** on any other network the
  host might be plugged into in the future.
* The static peer list has direct LAN endpoints for all other home
  hosts, plus the rendezvous endpoint for off-LAN reach.

### Roaming host

A laptop or phone that doesn't have a stable LAN identity (DHCP, Wi-Fi
SSIDs change, IPs differ between networks). Mark it in metadata:

```json
"f13": {
  "network": "home",
  "wireguard": {
    "wg0": {
      "ip4":     "10.199.199.12",
      "pubkey":  "...",
      "roaming": true
    }
  }
}
```

The metadata flag is the **single source of truth**: every other host
reads it at build time so it knows not to bake this host's snapshot
ip4 into a static peer endpoint. The host's own
`myconfig.wireguard.<wg>.roaming` option defaults to that flag, so a
typical roaming-host config is just:

```nix
myconfig.wireguard.wg0 = {
  enable           = true;
  privateKeySource = ../../priv/secrets/wireguard.<host>.age;
};
```

Effect:

* The static peer list emits same-LAN peers as **ghosts**
  (no `endpoint`, empty `allowedIPs`). Only the rendezvous peer has
  routable allowedIPs (`10.199.199.0/24`), so off-LAN all wg traffic
  flows through vserver.
* Other hosts emit *this* host as a peer with no endpoint and no
  keepalive — they wait for our packets to arrive and let WireGuard
  endpoint roaming pin the current address.
* The `wg-roaming-<wg>.service` + `.timer` + a NetworkManager
  dispatcher hook detect "we're on the home LAN" and patch our own
  ghost peers in via `wg set` (endpoint + per-peer `/32`). When we
  leave the LAN, the script clears the per-peer allowedIPs so traffic
  falls back to the rendezvous catch-all.
* The host firewall does **not** open UDP/51820 globally, so the wg
  port is never exposed on untrusted Wi-Fi.

### Host on a foreign LAN (offside)

A box that lives on a private network other than the home LAN — e.g.
`optiplex`, which sits at another site and is given a new
`metadata.networks.<name>` entry (`"offside"`). It is anchored on *that*
network, so it is neither roaming nor LAN-anchored relative to home.

```json
"optiplex": {
  "network": "offside"
}
```

Leave `ip4` out: no other host (and not even the host itself) can use an
address on a segment it is not attached to. The `network` id is all that
is needed for the peer derivation; `wireguard.wg0.{ip4,pubkey}` are
required as for any mesh member.

Effect:

* Every home host emits this host as a **ghost** (empty `allowedIPs`,
  no endpoint), exactly like a roaming peer, so its traffic falls
  through to the rendezvous catch-all and is relayed.
* This host emits every home host as a ghost too — its peer list is the
  rendezvous plus ghosts, so all traffic goes out through the relay.
* The rendezvous keeps the real per-peer `/32` for it, so it can route
  the relayed traffic back.
* No LAN `ip4` is announced into `/etc/hosts`, and the plain
  `ssh <name>` alias points at the wg address instead of an address on
  a foreign segment.

Operationally the host is reached through the mesh like any other peer
(`ssh <name>`, `ssh <name>.wg0`); traffic is relayed by the rendezvous
because there is no direct path. `./switch.sh <name>` detects the
missing/unreachable LAN address and deploys over wg automatically.

> The alternative — port-forwarding UDP/51820 on the foreign router and
> treating that LAN as reachable — is deliberately not modelled: the
> address there is DHCP-leased and the segment is not ours to open.

### Rendezvous host (vserver)

Configured separately under `hosts/host.vserver/service.wireguard-server/`.
Not managed by this module. Its job:

* Listen for wg handshakes on a public IP.
* Carry every other host as a peer with `[<wg-ip>/32]` allowedIPs.
* MASQUERADE the wg subnet (`10.199.199.0/24`) out to the internet, so
  it can both relay between mesh peers and act as a VPN exit.
* Run dnsmasq on `10.199.199.1` to serve `*.<wg>.maxhbr.local` for the
  whole mesh.

---

## The roaming probe in detail

The bash script generated by `mkRoamingScript` (file-local) does the
minimum needed to flip between two modes:

**Mode detection** — strict and fast, no ICMP/DNS round-trip:

```bash
ip route show default | grep -qE "via $home_gw( |$)"
```

`$home_gw` is `metadata.networks.<thisHost.network>.defaultGateway`.
If the kernel's default route points at that IP, we're on the home LAN
(L3 segment); otherwise we're not.

**Mode application** — for each LAN-anchored peer of this host:

* `on-lan`:
  ```
  wg set <wg> peer <pubkey> endpoint <lan-ip>:51820 \
                            allowed-ips <wg-ip>/32
  ```
* `off-lan`:
  ```
  wg set <wg> peer <pubkey> allowed-ips ""
  ```
  Clears the cryptokey route for this peer; traffic for `<wg-ip>` then
  falls through to the rendezvous's catch-all (longest-prefix match).
  Endpoint is left as last set; harmless without a route.

**Idempotency** — `/run/wg-roaming/<wg>.mode` records the last applied
mode and the ifindex of the device it was applied to. The script no-ops
when neither has changed; a recreated device gets the mode applied again.

**Condition-gated interface** — when another module sets `Condition*=` on
`wireguard-<wg>.service`, the peer units get the same conditions, so they
are skipped together. The probe then only writes a status with
`"up":false`.

**Triggers**:

* `wantedBy = [ "multi-user.target" ]` and `after =
  [ "wireguard-<wg>.service" "network-online.target" ]` so the very
  first invocation runs at boot, after wg has come up.
* A timer with `OnBootSec = 30s; OnUnitActiveSec = 60s` catches Wi-Fi
  changes that don't fire any other event.
* A NetworkManager dispatcher hook fires immediately on
  `up | down | connectivity-change | dhcp4-change | dhcp6-change`.

The timer and the dispatcher hook can fire the oneshot in a burst
(several NM events arrive within a second or two at boot / on a
connectivity change), which would trip systemd's default start rate
limit (`StartLimitBurst=5` per `StartLimitIntervalSec=10s`) and mark the
unit `failed` even though every run exits `0`. Frequent triggering is by
design, so the probe services set `startLimitIntervalSec = 0` to disable
the limiter.

### Reverse roaming probe

The forward probe (above) runs on the *roaming* host and patches its own
ghost peers. But a roaming peer is now ghosted **symmetrically**, so the
LAN-anchored host also needs a way to notice "this roaming peer is
actually on my LAN right now" and promote it back to a direct `/32`.
That's the reverse probe, generated by `mkReverseRoamingScript` and
wired as `wg-roaming-reverse-<wg>.service` + `.timer` on non-roaming
hosts that have at least one roaming peer on their LAN.

**Candidates** — `getReverseRoamingPeersFor <wg> <thisHost>` returns
every roaming peer that (a) isn't this host, (b) isn't the rendezvous,
(c) shares this host's `network`, and (d) has
`wireguard.<wg>.{ip4,pubkey}`. No LAN ip is baked in: a roaming peer's
`ip4` is a snapshot, so the endpoint is *learned* at runtime.

**Detection** — for each candidate pubkey the script inspects:

```bash
wg show <wg> latest-handshakes   # handshake age
wg show <wg> endpoints           # learned outer address
```

and promotes the peer only when **both** hold:

* handshake age `< 180s` (a fresh *direct* handshake, i.e. the peer is
  reaching us without the rendezvous relay), and
* the learned endpoint IP is inside this host's LAN CIDR
  (`lanCidrFor <thisHost>`: `metadata.networks.<net>.cidr` if present,
  else a `/24` inferred from `defaultGateway`).

**Application**:

* promote: `wg set <wg> peer <pk> allowed-ips <wgIp>/32`
* demote:  `wg set <wg> peer <pk> allowed-ips ""` (fall back to the
  rendezvous catch-all)

No endpoint is ever set here — WireGuard endpoint roaming already pins
the peer's outer address from its inbound packets.

**Idempotency** — `/run/wg-roaming/<wg>-reverse.<pk-sanitized>` records
the last applied state (`on`/`off`) per peer and the ifindex of the
device; the script only `wg set`s on a flip or for a recreated device,
mirroring the forward probe. The pubkey is base64 and can
contain `/` and `+`, which are unsafe in a filename (a `/` would be
treated as a directory separator and break the state write), so it is
sanitized to `[A-Za-z0-9_]` before building the path.

**Stale-promotion window** — promotion holds while the handshake age is
`< 180s` *and* the last-learned endpoint is inside the LAN CIDR. When a
roaming peer leaves the LAN it stops sending us direct packets, so its
learned endpoint stays pinned to its old LAN IP and its handshake can
stay "fresh" for up to 180s. During that window this host keeps the
direct `/32` pointed at a now-dead LAN endpoint, black-holing
`host → peer` traffic instead of relaying via the rendezvous. It
self-heals after ≤180s (the handshake goes stale → the probe demotes the
peer back to a ghost → traffic falls through to the rendezvous
catch-all). The 180s threshold is a deliberate trade-off between
tolerating brief packet loss and shortening this window; lowering it
makes promotion flap more on a lossy LAN.

**Triggers** — `wantedBy = [ "multi-user.target" ]`, ordered
after/requires `wireguard-<wg>.service`, plus a timer
(`OnBootSec = 45s; OnUnitActiveSec = 60s; AccuracySec = 5s`).

---

## Operational checks

```bash
# Current peer state (endpoints, allowed-ips, handshake age).
sudo wg show wg0

# Roaming probe state and recent mode flips.
journalctl -u wg-roaming-wg0.service -b
cat /run/wg-roaming/wg0.mode

# Machine-readable status snapshot, refreshed by every probe run.
# Only roaming hosts publish this file.
cat /run/wg/wg0.status.json
# {"interface":"wg0","up":true,"mode":"on-lan","roaming":true,
#  "peers_total":10,"peers_handshake_recent":4,"ts":1730000000}

# Force a probe right now.
sudo systemctl start wg-roaming-wg0.service

# Confirm packets actually take the LAN path on a same-LAN pair.
sudo tcpdump -ni <lan-iface> 'udp port 51820 and host <peer-lan-ip>' &
ping -c5 <peer-wg-ip>
```

A LAN-direct flow looks like UDP/51820 packets between the two LAN IPs;
a vserver-relayed flow looks like UDP/51820 packets to/from vserver's
public IP. Latency is also a clean tell — same-LAN is typically
sub-millisecond, vserver-relayed is at least 2× the home → vserver RTT.

### Status file

Roaming hosts publish `/run/wg/<iface>.status.json` on every probe run.
The schema:

| Field                     | Type   | Description                                                |
| ------------------------- | ------ | ---------------------------------------------------------- |
| `interface`               | string | Interface name (`wg0`)                                     |
| `up`                      | bool   | Whether `wg show <iface>` succeeds                         |
| `mode`                    | string | `"on-lan"` or `"off-lan"` (matches `<iface>.mode` file)    |
| `roaming`                 | bool   | Always `true` for hosts that publish the file              |
| `peers_total`             | int    | Total peers configured on the interface                    |
| `peers_handshake_recent`  | int    | Peers with a handshake within the last 180s                |
| `ts`                      | int    | Unix timestamp of the last update                          |

Atomic write via `mv` of a `.tmp` sibling, so readers never see a torn
JSON object.

### Waybar indicator

`myconfig.wireguard.<wg>.waybar.enable` (default `true`) adds a
`custom/wg-<iface>` entry to the waybar `mainBar` `modules-center`
section on roaming hosts whose waybar is enabled. The reader script is
generated by this module (`mkWaybarReader`) and uses `jq` to derive
text + class from the status file. Click the indicator to trigger an
immediate `wg-roaming-<iface>.service` run.

States rendered (text → class):

| Condition                              | Text     | Class       |
| -------------------------------------- | -------- | ----------- |
| `up = false`                           | `wg ✗`   | `error`     |
| Status file older than 180s            | `wg LAN` / `wg VPN` | `warning` |
| `mode = on-lan`                        | `wg LAN` | _(default)_ |
| `mode = off-lan`                       | `wg VPN` | `warning`   |
| Status file missing (boot race)        | `wg ?`   | `warning`   |

The existing `.warning` / `.error` classes in `waybar.gtk.css` provide
the styling for free.

---

## Trade-offs and design notes

* **No global UDP/51820 firewall opening**. Originally the module
  opened the port on `networking.firewall.allowedUDPPorts`. That
  exposed the wg listen port on every Wi-Fi a laptop joined.
  Now the opening lives in `metadatalib.fixIp`, which is only called
  by hosts with a static LAN identity — exactly the set that should
  accept inbound LAN handshakes. Roaming hosts never expose 51820.
* **Catch-all on rendezvous, /32 on LAN peers**. Putting the catch-all
  on the *LAN* peers would make them look reachable from anywhere,
  breaking off-LAN behavior. Putting it only on the rendezvous gives
  us "use direct path when available, otherwise relay" for free via
  longest-prefix-match.
* **Default-route probe vs. ICMP probe**. ICMP can be blocked, has
  RTT, and depends on the gateway being reachable as opposed to
  *being* the gateway. The default-route check is local, immediate,
  and exactly captures "am I on this L3 segment".
* **`roaming = false` is correct for stationary Wi-Fi hosts too**.
  As long as the host has a stable presence on the home LAN (DHCP
  reservation or static IP via `fixIp`), the static peer list with
  LAN endpoints works fine for it. Roaming mode only matters when the
  host actually leaves the home network.
* **WireGuard endpoint roaming** still helps even without `roaming =
  true`: the kernel retargets a peer's endpoint based on the source
  address of inbound packets, so a laptop that briefly dropped Wi-Fi
  recovers automatically once any peer reaches it. Roaming mode is the
  belt-and-suspenders that handles the "no peer can reach me right
  now" case (i.e. just after waking on a foreign Wi-Fi).
* **Why per-key `lib.mkMerge` instead of one big `config = ...`**.
  Writing `config = lib.mkMerge (mapAttrsToList ... config.myconfig.wireguard)`
  triggers infinite recursion in NixOS's lazy module evaluator: the
  *shape* of `config` ends up depending on the option whose merge is
  being computed. Splitting per top-level key (`myconfig.secrets`,
  `networking.wireguard.interfaces`, `systemd.services`, …) breaks the
  cycle because each assignment only depends on values, not on what
  *other* keys exist.
* **Status file is roaming-only.** Non-roaming hosts don't publish
  `/run/wg/<iface>.status.json`. The roaming/off-LAN distinction is
  the only state the indicator carries, and on a stationary
  LAN-anchored host that distinction is meaningless — the status would
  always be one fixed value. Skipping the file (and the timer that
  would refresh it) keeps the module's runtime footprint zero on
  hosts that don't need it.

---

## Extending

### Add a new wg host

1. Generate a key pair on the host:
   ```bash
   umask 077
   wg genkey | tee /tmp/private | wg pubkey > /tmp/public
   ```
2. Append to `hosts/metadata.json` under `hosts.<name>`:
   ```json
   "wireguard": {
     "wg0": {
       "ip4":    "10.199.199.<n>",
       "pubkey": "<public key>"
     }
   }
   ```
3. Encrypt the private key as an age file in the private repo and
   reference it from the host config:
   ```nix
   myconfig.wireguard.wg0 = {
     enable           = true;
     privateKeySource = ../../priv/secrets/wireguard.<name>.age;
     # roaming = true;  # if it's a laptop
   };
   ```
4. Redeploy the new host *and* the rendezvous (vserver), so vserver
   learns the new peer's pubkey + wg IP. Other mesh hosts redeploy at
   their own pace; until they do, traffic to the new peer relays via
   vserver.

### Add a new wg interface (e.g. `wg1` for a separate group)

Add `metadata.networks.wg1 = { allowedIPs = ["..."]; peer = "<rendezvous>"; }`,
then per-host `wireguard.wg1.{ip4,pubkey}`. Hosts that should join the
new mesh add a second submodule:

```nix
myconfig.wireguard.wg1 = {
  enable           = true;
  privateKeySource = ../../priv/secrets/wireguard.<host>.wg1.age;
};
```

The two interfaces are independent: separate subnets, separate
rendezvous, separate roaming probes.

### Enable roaming on another laptop

Add this in the laptop's host config in **this** (public) repo, next to
the other one-liners:

```nix
myconfig.wireguard.wg0.roaming = true;
```

The matching `enable = true; privateKeySource = ...` lives in the
private repo. Both halves merge into the same submodule via the NixOS
module system.

---

## Migrating from `metadatalib.setupAsWireguardClient`

Earlier the helper was called from a per-host module, typically in the
private repo, like this:

```nix
# OLD — function-style helper
{ myconfig, ... }:
{
  imports = [
    (myconfig.metadatalib.setupAsWireguardClient
       "wg0"
       ../../secrets/wireguard.<host>.age)
  ];
}
```

The helper has been removed. Replace each call site with the option
assignment:

```nix
# NEW — option-based module
{ ... }:
{
  myconfig.wireguard.wg0 = {
    enable           = true;
    privateKeySource = ../../secrets/wireguard.<host>.age;
  };
}
```

Search-and-replace recipe for the private repo:

```bash
rg -l 'metadatalib\.setupAsWireguardClient'
# inspect each hit; rewrite the imports = [ ... ] line(s) into the
# myconfig.wireguard.<wg> = { enable; privateKeySource; } block above.
```

If a host needs `roaming = true`, prefer setting that in the public
repo (next to the other host-shape config) so it's visible without the
private repo. The private and public assignments merge automatically:
the private repo provides `enable + privateKeySource`, the public repo
provides `roaming`, and the host ends up with all three.

The new option also exposes `listenPort`, `mtu`, `dnsServer`, and
`privateKeyFile` if you need to override defaults — see the option
docstrings in `default.nix` for details.
