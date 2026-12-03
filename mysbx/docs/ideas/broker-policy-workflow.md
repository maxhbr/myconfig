<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: broker policy workflow — teaching denials, watch, learn, approve

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: OpenShell (policy advisor /
prover, hot-reload), greywall (dashboard, learning mode), agents-sandbox
(learn mode, runtime rule adjustment). Full scout reports live in the
session that produced this; the landscape table is
[`../related-work.md`](../related-work.md).

## The problem

The egress broker (egress.md, egress-connect.md) is the single network
channel of a brokered run: it classifies every connection, enforces the
allowlist, and writes a JSONL decision log (E4). But the workflow around
a denial is a dead end:

- a denied CONNECT is **closed silently** — the payload sees a failed
  connection with no reason, and the agent (or the operator debugging
  it) must know to run `mysbx diagnose egress` afterwards;
- the decision log records *what* was denied but nothing *proposes*
  what to do about it;
- changing the allowlist means editing the sidecar `config.toml` by
  hand, re-launching, and re-discovering the next denied host.

Every peer tool that reached scale solved this loop. OpenShell's
advisor lets the *agent* propose a rule through a sandbox-local API and
hot-reloads approved rules without restarting the sandbox; greywall
ships a live dashboard with a pending-request queue; agents-sandbox's
learn mode summarizes observed destinations into a proposed config.
mysbx has all the enforcement machinery already — what is missing is
the workflow around it.

## Why it is useful

- **Faster convergence to a correct allowlist.** Today a brokered run
  is a loop of launch → fail → diagnose → edit → relaunch. A
  propose/accept flow collapses that to launch → read proposal →
  approve.
- **The agent can participate without gaining trust.** A proposal is
  data the payload writes into a sidecar directory; it grants nothing
  by itself. The *operator* accepts it — matching the D7 layer-trust
  model and the non-interactive doctrine (approval is a separate
  explicit verb between runs, never a mid-run dialog).
- **No new trust channels.** Everything rides the existing broker,
  relay, sidecar and decision-log machinery. No daemon, no listener
  beyond what a run already creates (E1's per-run, user-owned rule).

## The pieces (in dependency order)

1. **Teaching denials** (S) — the broker's `deny` path answers the
   payload with a one-line HTTP response naming the refused target and
   pointing at `mysbx diagnose egress` and the sidecar
   `allow-domains` / `[[host-services]]` keys. Extends the E4 `why`
   vocabulary so `diagnose` renders the same guidance. No trust
   change: the response goes to the payload, the party that needs
   teaching. *Backends: every brokered backend* (bubblewrap, nono,
   podman-gvisor, krun, microvm-qemu, microvm-ch — the broker is
   shared).
2. **`mysbx watch egress`** (S) — tail-and-pretty-print of the live
   per-run `decisions.jsonl` plus the durable `egress/log.jsonl` (E7).
   A `tail -f` with the existing reader's line model; greywall's
   dashboard minus the persistent process E1 forbids. *Backends: every
   brokered backend.*
3. **`mysbx learn`** (M) — summarizes the sidecar's
   `egress/log.jsonl` (destinations actually CONNECTed, per run) into
   a proposed `allow-domains` / `[[host-services]]` block, printed as
   a reviewable diff against the sidecar `config.toml`. Never
   auto-applied (D7 trusted layers; the operator accepts by editing).
   This adopts agents-sandbox's *log-based* variant deliberately, not
   greywall's strace-based one (noise, ptrace complexity — the broker
   log already records every destination). *Backends: every brokered
   backend.*
4. **Pending proposals + `mysbx approve` + hot-reload** (M) — a
   `pending/` directory under `<sidecar>/egress/` where the payload
   *may write* proposal files (payload-writable state, like `state/`;
   grants nothing by itself). `mysbx approve` reads a proposal, runs
   the risk check (below), and splices accepted rows into the sidecar
   `config.toml` (the `toml.rs` splice machinery). Hot-reload: the
   broker re-reads its rule table per connection — the argv-pinned
   table moves to a rules file under `<sidecar>/egress/` written only
   by `mysbx approve` — and logs a `reload` event (new E4 vocabulary).
   *Backends: every brokered backend; the relay needs no change.*
5. **Proposal risk check** (S, on top of 4) — OpenShell's prover
   insight, minus the SMT solver: mysbx's rules are flat host/port
   sets, so the set-difference *is* the proof. For each proposed host,
   diff against (i) existing rows and (ii) the `public` profile's
   hard-deny set (E9's RFC1918/CGNAT/240.4/ULA/metadata table, already
   codified in the broker), and flag credentialed destinations. Output
   counterexamples ("new: api.github.com:443"), not pass/fail.

## Backend matrix

| Backend | Teaching denials | watch | learn | approve + hot-reload |
| --- | --- | --- | --- | --- |
| bubblewrap | broker-lane | ✓ | ✓ | ✓ |
| nono | broker-lane | ✓ | ✓ | ✓ |
| podman-gvisor | broker-lane (bd myconfig-ger7) | ✓ | ✓ | ✓ |
| podman-krun | — (no broker lane; refused by design) | — | — | — |
| krun | broker-lane (explicit vsock) | ✓ | ✓ | ✓ |
| microvm-qemu | broker-lane (guestfwd) | ✓ | ✓ | ✓ |
| microvm-ch | broker-lane (hybrid vsock) | ✓ | ✓ | ✓ |

The pieces are backend-independent wherever the broker exists; only
`podman-krun` (permanent refusal, feature-comparison.md §3) is out.

## What this deliberately is NOT

- **Not a dialog.** No native approval prompt mid-run; the non-
  interactive doctrine and CI/headless runs rule it out. `approve` is
  a verb the operator runs when they choose.
- **Not OpenShell's advisor wholesale.** The gateway, the gRPC
  control plane and the sandbox-local policy API stay out; the
  proposal channel is a file in a sidecar directory the broker
  already owns.
- **No SMT/prover dependency.** The risk check is set arithmetic on
  the existing deny tables.

## Open questions

- Does the `pending/` directory need a size/count cap (a payload
  flooding proposals to wear the operator down)?
- Should `approve` require the run that wrote the proposal to have
  ended (avoiding approving against a live decision log)?
- Rules-file re-read vs. argv pin: today the dry-run prints the
  broker argv as the auditable artifact (E7). A rules file needs an
  equivalent `--dry-run` disclosure line and a golden update.

## References

- egress.md (E1–E7: broker shape, decision log), egress-connect.md
  (E8/E13/E14: CONNECT lane, reservations)
- OpenShell docs: advisor, prover, hot-reload (see
  related-work.md row)
- Precedent for splicing sidecar config: `toml.rs` git-dirs handling
