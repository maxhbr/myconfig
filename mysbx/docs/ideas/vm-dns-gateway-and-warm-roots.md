<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: VM-backends networking — host-side DNS gateway and warm disk roots

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: microsandbox (smoltcp
policy-enforced netstack, host-side DNS gateway with rebind
protection and DNS-to-IP pinning, snapshot/warm-worker workflows),
agents-sandbox (DNS-as-exfil-channel closure, port publishing — the
latter already covered by the earlier monkeybox-derived publish-ports
workstream and not repeated here).

## The problem

Two permanent gaps sit on the VM backends (`krun`, `microvm-qemu`,
`microvm-ch`):

1. **The D21 refusal.** `allow-domains` / `connect-ports` are
   enforced only through the broker's CONNECT lane; on the VM
   backends the raw network transports (TSI on krun, SLiRP on QEMU)
   are *unfiltered dials* — the packet leaves the host before any
   hostname is visible — so the keys are refused there
   (feature-comparison.md §3). The broker-lane pairing (bd
   myconfig-ger7) routes CONNECT traffic through the broker, but
   anything that resolves and dials on its own (a tool that ignores
   the injected proxy variables) has no per-host enforcement on these
   backends.
2. **Per-run cost.** Every run boots a cold VM and re-substitutes the
   scratch root (the "every run substitutes again" cost,
   backends.md). Boot itself is fast (~282 ms krun spike, ~3 s QEMU
   one-shot, recorded in backends.md) — the dominant cost is
   environment preparation, paid on *every* run of the same repo.

microsandbox solved both on the same primitive (libkrun): they
replaced TSI entirely with a host-side user-space netstack (smoltcp)
behind a policy engine, and built snapshot/warm-worker machinery on
their libkrun fork's pause/resume APIs. Both are blocked for direct
adoption (see "What this deliberately is NOT"), but the *ideas* have
cheap, fork-free slices on the QEMU backend.

## Why it is useful

- **DNS is the one chokepoint a VM backend can always see.** Guest
  DNS must ride TSI or SLiRP's resolver; redirecting it (SLiRP
  `guestfwd` on :53 → a host-side resolver in mysbx's closure) makes
  the host the resolver: denied names get local NXDOMAIN without
  forwarding (closing `<encoded-secret>.attacker.example` exfil —
  agents-sandbox's documented closure), private-range answers are
  rewritten unless explicitly allowed (rebinding protection), and an
  `allow-domains` name admitted under `proxy-only` gets its
  resolution done host-side with the name–IP binding recorded and
  enforced for the connection's lifetime (DNS-to-IP pinning — the
  TOCTOU fix). This partially lifts the D21 refusal for VM backends
  in the DNS-mediated case.
- **Warm disk roots pay the preparation cost once.** Snapshot the
  guest root after the first run's environment resolution; restore
  per subsequent run of the same repo. Disk-only — no memory
  snapshots, no persistent VM, the VM still dies with the run
  (E1/E2 per-run ownership intact). The existing EROFS/baked-store
  machinery gets most of the benefit with none of the fork.

## The pieces

1. **Host-side DNS gateway on microvm-qemu** (M, design-record-first)
   — a resolver process in mysbx's tools closure answering the
   guest's redirected :53 traffic: allowlist-aware NXDOMAIN,
   private-answer rewriting, DNS-to-IP pinning recorded into the
   run's decision log. Extends egress-connect.md (a new E record)
   and needs a config.md D20/D21 row update — this is *the*
   mechanism that could turn the VM-backends refusal into an
   enforced pairing for DNS-mediated flows. **QEMU first**: its
   SLiRP/guestfwd machinery is the cheapest trial and needs no
   libkrun changes.
2. **krun variant** (M–L, after 1 proves out) — TSI has no guestfwd
   equivalent; the route is the explicit-vsock channel the broker
   already uses (a DNS lane next to the CONNECT lane) plus a
   guest-side resolver redirect — more moving parts, deferred until
   the QEMU slice has live validation-log evidence.
3. **DNS-exfil validation test** (S, after 1) — a validation-log
   entry encoding data in subdomains of an allowed suffix and
   confirming refusal: evidence for a question the brokered
   profiles make structurally absent on bwrap but that the raw
   transports leave open on VM backends.
4. **Warm disk roots for microvm-qemu/krun** (M–L, P4,
   design-record-first) — snapshot the scratch/upper root after a
   run, restore it for the next run of the same repo; store choice
   (host/baked) composes with the existing guest-store machinery.
   Needs: a `<sidecar>/` root-cache location, a validity rule (the
   repo's dev closure hash gates reuse), and a sweep predicate.

## Backend matrix

| Piece | bubblewrap | nono | podman-gvisor | podman-krun | krun | microvm-qemu | microvm-ch |
| --- | --- | --- | --- | --- | --- | --- | --- |
| DNS gateway | — (empty netns + broker: structurally solved) | — | — (pasta + broker lane) | — | phase 2 (vsock lane) | **phase 1** (guestfwd) | later (hybrid-vsock lane) |
| Warm roots | — (no VM) | — | — (image per run by design) | — | candidate | **candidate** | candidate |

The host-kernel backends and podman-gvisor are untouched: their
network story is already broker-mediated (pasta maps to the
forwarder; CONNECT rides the broker), and their roots are
host-store binds with nothing to warm.

## What this deliberately is NOT

- **Not smoltcp adoption** (microsandbox's real solution): every
  relevant API sits on microsandbox's own libkrun fork, pinned by
  rev, not upstreamed. Repo policy (AGENTS.md) prefers upstream
  patches over vendored forks, and mysbx consumes nixpkgs' libkrun.
  Revisit only if the `NetBackend` trait lands upstream.
- **Not full-packet policy on VM transports.** The DNS gateway sees
  *names*; a flow that dials a raw IP it learned out-of-band still
  bypasses it. The honest statement: DNS-mediated allowlisting only,
  and the design record must say the residual plainly (or pair the
  pinning with the broker lane as the only sanctioned path, which
  is how the current refusals read).
- **Not persistent/warm VMs** (agents-sandbox's model): conflicts
  with E1/E2 per-run process ownership — a third lifecycle shape.
  Only warm *disk roots* survive here; the VM still boots cold and
  dies with the run.
- **Not memory snapshots / fork / live-resize** (microsandbox's
  fancier half): no use case at mysbx's scale of use.

## Open questions

- SLiRP `guestfwd` on QEMU: can it express UDP :53 (DNS) at all, or
  does the guest resolver need to be pointed at a TCP-capable
  forwarder first? (First probe of the design record.)
- Who is the resolver: a dedicated small binary in the tools
  closure, or the broker gaining a DNS lane (one host process per
  run — the E1 shape)? The broker route reuses its decision log and
  Landlock fence for free.
- Warm-root validity key: dev-closure hash + repo hash + backend
  version? A stale root is a correctness hazard, not just a cache
  miss.
- Should `krun`'s phase-2 share the config surface with the QEMU
  slice (one `dns-gateway` key, per-backend enforcement matrix row)
  or stay behind a separate key until live-validated?

## References

- egress-connect.md E9 (address-class rules the gateway reuses),
  E14 (the IPv4-mapped/NAT64 handling precedent)
- backends.md D2/D3/D6/D9 (VM transports, store choice, per-run
  ownership), krun-vs-podman-krun.md
- microsandbox docs (netstack, DNS gateway, snapshots) and
  agents-sandbox networking docs (related-work.md rows)
- feature-comparison.md §3 (the D21 refusal being addressed)
