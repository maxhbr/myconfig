# TODO: LAN-reachable CO₂ relay on nuc for the ESP32-C6 display

Status: **implemented** — see `modules/myconfig.observability/host.co2-relay.nix`
and `modules/myconfig.observability/scripts/co2-relay.py`, enabled in
`hosts/host.nuc/observability.nix`. This file records the task, the
verified data-source facts, the contract and the confirmable decisions.
Keep it until the display-side follow-up (below) is done.

Deploying: nuc is `managed_by: f13` — run `./switch.sh nuc` from f13 (the
usual host flow) to activate the service. The end-to-end checks below
were verified from the sandbox against a locally-run instance of the
exact built store-path wrapper (polling the real VictoriaMetrics over
wg0); the LAN curl checks re-run after the next deploy.

## Goal

The ESP32-C6 board (`/home/mhuber/MINE/embedded-with-agent-test`, WiFi on
the plain LAN as `192.168.1.11`) should show CO₂-based air-quality colours
on its ST7789V display to hint at opening a window. The board cannot reach
any of the existing data sources directly, so nuc — where the data is
produced and stored — runs a small read-only HTTP relay that the board (or
any LAN device) can poll.

## Verified data-source facts (checked 2026-11-30)

- Grafana dashboard `myconfig-co2` (uid `myconfig-co2`), panel 10
  ("CO2 over time"), targets **VictoriaMetrics** (PromQL), datasource uid
  `victoriametrics`, `access: proxy`, `basicAuth: true`.
- Query that resolves to a concrete value (template vars substituted):
  `air_co2{room="Arbeitszimmer"}` → last reading 980–966 ppm, sample age ~1 s.
- Metric labels: `__name__=air_co2, host=nuc, room=Arbeitszimmer, tag=default,
  instance=127.0.0.1:9101, job=co2`.
- Rooms present: `Arbeitszimmer`, `Schlafzimmer`, `Wohnzimmer`
  (hosts `nuc`, `futro`, `r6c`; each with the loopback exporter
  `127.0.0.1:9101`, job `co2`).
- VictoriaMetrics: `http://10.199.199.9:8428` (wg0 mesh) — and that
  address is what it binds on nuc itself
  (`services.victoriametrics.listenAddress = "<wgIp>:8428"`; it does
  **not** listen on loopback); basic auth user `vmagent`, password from
  `myconfig.observability.basicAuthPasswordFile` (the module default is an
  in-repo placeholder; the real value may be overridden by the private
  overlay). Unauthenticated requests get 401.
- Anonymous Grafana Viewer can query through
  `https://grafana.nuc.wg0.maxhbr.local/api/datasources/proxy/uid/victoriametrics/api/v1/query?query=...`
  (needs `--cacert /etc/ssl/certs/ca-bundle.crt` from the sandbox).
- The raw exporter `127.0.0.1:9101` (job `co2`) is the original producer and
  is loopback-only on each sensor host.

## Connectivity constraint (why a relay is required)

- The board is on the plain LAN (`192.168.1.11`). nuc's LAN address is
  `192.168.1.92`; from the LAN only **port 22** is open.
- Grafana, Loki and VictoriaMetrics are not reachable from the LAN:
  Grafana binds `127.0.0.1:3000`, VictoriaMetrics/Loki bind the wg0 mesh IP
  `10.199.199.9` only, and the wg0 mesh is not routed to the LAN.
- The C6 firmware would need mbedTLS + a CA bundle for HTTPS and an auth
  story for VictoriaMetrics — disproportionate for a colour hint.
- Therefore: a plain-HTTP, read-only, unauthenticated relay on nuc that
  polls the local source and serves a cached value on the LAN.

## Endpoint / JSON contract

- `GET /co2?room=Arbeitszimmer` →
  `{"room":"Arbeitszimmer","ppm":980,"level":"fair","hint":"","ts":"…","age_s":1,"stale":false}`
  (HTTP 503 with `{"error":"no data"}` when the room is unknown)
- `GET /co2.txt?room=Arbeitszimmer` → body `980\n` (minimal parser for the
  firmware; no headers beyond the basics)
- `GET /rooms` → `["Arbeitszimmer","Schlafzimmer","Wohnzimmer"]`
- `GET /healthz` → `200` while the last successful poll is < 120 s old,
  `503` otherwise.
- Poll interval 20 s (option `pollIntervalSeconds`); on source failure serve
  the last value with `"stale":true` (and `/healthz` goes 503 once the cache
  is older than 120 s) — the display can distinguish stale data from fresh.
- Level/hint are computed relay-side so the firmware stays dumb:

| ppm range | `level` | colour | `hint` |
|---|---|---|---|
| `< 800` | `good` | green | `` |
| `800–999` | `fair` | yellow-green | `` |
| `1000–1399` | `poor` | amber | `LÜFTEN` |
| `≥ 1400` | `bad` | red | `FENSTER AUF` |

## Security trade-off (documented deliberately)

The relay speaks **plain HTTP, no TLS, no auth, read-only** on the LAN
interface (plus wg0 for testing). Anything on the home LAN can read the
CO₂ values. Accepted because: the data is a room-temperature/CO₂ hint with
no personal content, the alternative (TLS on the ESP32) costs flash and a
CA-bundle story, and the firewall keeps the port off the WAN. Do not widen
the firewall rules.

Source credentials are NOT served by the relay: the service reads the
VictoriaMetrics basic-auth password from the systemd credential
(`LoadCredential`, see the home-assistant bearer-token precedent in
`hosts/host.nuc/smart-home/services.home-assistant.nix`) and only ever
talks to VictoriaMetrics on the host itself (the wg0 listen address — VM
binds only the wg0 address, not the loopback). No secret is in the repo
or the unit file.

## Confirmable decisions (recommended defaults, in place)

- **Port: 8466** (unallocated; probed free on nuc's LAN and wg0).
- **Thresholds**: the table above (starting point; the Grafana dashboard
  `myconfig-co2` uses 600/1000/1500 — if the display colours and the
  dashboard tiles should agree, align either side).
- **Source: VictoriaMetrics on nuc** with the plain
  `air_co2{room="..."}` selector — keeps semantics identical to the
  dashboard's room-labelled series (all three rooms carry the `room`
  label, so the dashboard's `label_replace` fallback for roomless series
  is not needed). The relay targets
  `services.victoriametrics.listenAddress` verbatim (the wg0 address on
  nuc) — the same source the local vmagent scrape job uses; VM does not
  bind loopback. Fallback if consuming the password file from the service
  ever becomes awkward: scrape the loopback exporter
  `127.0.0.1:9101/metrics` directly (no auth, but couples the relay to
  the local sensor and loses the other rooms).
- **Display presentation**: full background colour vs. a colour bar —
  open; firmware-side decision.

## Acceptance criteria

From the sandbox (shares p14's network namespace, reaches nuc's LAN IP and
the wg0 mesh):

- [x] `curl http://192.168.1.92:8466/co2?room=Arbeitszimmer` returns the
      live value — the built wrapper (targeting the wg0 VM address, the
      production configuration, unmodified) was exercised from the
      sandbox; the value matched a direct Grafana datasource-proxy query
      for the same room (978 ppm = 978 ppm). The first deployed version
      answered `{"error": "no data"}` because it targeted
      `127.0.0.1:8428`, where VM does not listen — fixed by deriving the
      URL from `services.victoriametrics.listenAddress`. Re-run the LAN
      curl after the next `./switch.sh nuc`.
- [x] `/co2.txt`, `/rooms`, `/healthz` behave as specified (verified
      against the same built wrapper).
- [x] The service survives a source outage (serves the cached value with
      `stale:true`, `/healthz` flips to 503 after the 120 s grace —
      verified with a dead source and a shrunken staleness window).
- [x] Nothing is exposed beyond the LAN/wg0: evaluated
      `networking.firewall` for nuc opens 8466 on `enp0s20u2` and `wg0`
      only; `allowedTCPPorts` (all interfaces) is unchanged and does not
      contain the relay port.
- [x] No secrets in the repo or in the unit file: the built wrapper and
      the systemd unit contain no password; it arrives at runtime via
      `LoadCredential` → `$CREDENTIALS_DIRECTORY`.

## Follow-up (separate repo)

The firmware-side change (HTTP client fetch + coloured background in
`/home/mhuber/MINE/embedded-with-agent-test`, `app/src/main.c`,
`app/src/wifi.c`) is a **separate follow-up in that repo** and only
depends on the contract above — no co-change in this repo is required.
