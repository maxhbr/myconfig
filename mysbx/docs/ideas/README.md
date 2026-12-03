<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Ideas: candidate workstreams distilled from the related-work study

Status: **ideas** — none agreed, none scheduled. One file per
workstream; every file is self-contained (problem, why it is
useful, the pieces with effort, backend matrix, explicit
non-goals, open questions). The distillation method and the
per-project scout evaluations are summarized below; the landscape
table with activity data is
[`../related-work.md`](../related-work.md).

## Provenance

A 2026-12-03 study evaluated ten active projects against mysbx's
architecture (OpenShell, oh-my-agentic-coder, greywall, cplt, box,
hazmat, microsandbox, clampdown, agents-sandbox, monkeybox), each
along: what the project does *better* or has that mysbx lacks, how
it implements it, how it would map onto mysbx's broker/backend/
layer machinery, and effort (S/M/L). The findings were distilled
into eight workstreams, deduplicated against an earlier
monkeybox-derived plan (per-run diagnostics log, exclusive
state-dir locks, host→guest port publishing, per-payload command
defaults, live-run registry, dry-run policy checks in flake checks,
exit-status fidelity tests, an `evalModules` extraction seam) whose
items are *not* repeated here — treat those as a ninth,
already-proposed workstream set.

## The eight workstreams

| # | Idea | Theme | Priority | Effort |
| --- | --- | --- | --- | --- |
| 1 | [broker-policy-workflow.md](./broker-policy-workflow.md) | teaching denials → `watch` → `learn` → `approve` + broker hot-reload (OpenShell advisor, greywall, agents-sandbox) | P1 | S–M |
| 2 | [merged-config-transparency.md](./merged-config-transparency.md) | `mysbx check`, stable hint IDs, `doctor --fix`, sysctl gate, syscall audit, sanitization (hazmat, cplt, clampdown, greywall, omac) | P1 | S–M |
| 3 | [writable-grant-hygiene.md](./writable-grant-hygiene.md) | `[masked]`/`[protected]` repo paths with start-time materialization, `deny-paths`, deny-scan (clampdown, omac) | P1 | S–M |
| 4 | [repo-authored-execution.md](./repo-authored-execution.md) | the git-hook threat: doctor check, approval state machine, git/gh command guards (hazmat, cplt) | P2 | S→M |
| 5 | [session-change-audit.md](./session-change-audit.md) | pre-run git checkpoint, post-run diff, restore (hazmat, cplt) | P2 | S–M |
| 6 | [vm-dns-gateway-and-warm-roots.md](./vm-dns-gateway-and-warm-roots.md) | host-side DNS gateway with rebind protection + DNS-to-IP pinning on the VM backends; warm disk roots (microsandbox, agents-sandbox) | P3 | M–L |
| 7 | [broker-credential-injection.md](./broker-credential-injection.md) | destination-scoped credential injection at the broker — the n8kv.3 design record (OpenShell, box, agents-sandbox, omac converge) | P2 design / **blocked** | L |
| 8 | [registry-presets-prune-summaries.md](./registry-presets-prune-summaries.md) | per-kind session flags, policy presets, `mysbx prune`, session summaries, narrowing repo-policy (cplt, agents-sandbox) | P2–P3 | S–M |

## How to read the priority column

- **P1**: independent of each other, no design record needed
  beyond the module's own docs discipline, the highest
  value-to-effort in the study. WS1.1–2, WS2.1–2, WS3.1 are the
  natural first commits.
- **P2**: either sequential within the workstream (WS1.3→4→5,
  WS5.1→2→3) or design-record-first (WS4.2, WS7.1, WS8.5).
- **P3/P4**: gated on live validation evidence (WS6.2), a recorded
  decision (WS6.3) or a concrete consumer.

## Cross-cutting rejections (recorded once, not per file)

Ideas the study weighed and the distillation rejected, with the
deciding doctrine:

- **Mediated interpreters / a policy DSL (box)** — code-as-policy
  against D4's spirit; a memory-safety bug in the mediation process
  is code execution next to the secrets; harness-native file tools
  bypass mediation anyway.
- **Interactive approval dialogs (omac, greywall)** — the
  non-interactive doctrine; the adopted compromise is async
  `mysbx approve` (WS1).
- **A persistent host daemon (greywall's greyproxy)** — exactly
  what E1's per-run broker design escaped.
- **Repo-local config read as-is (cplt's `.cplt.toml`)** — D3
  decides it: untrusted. Only the narrowing-only, hash-approved
  variant stays open (WS8.5).
- **MCP per-call policy (box)** — D33 decided MCP is mounted
  tooling, not a config key; per-call interception needs the
  rejected mediation layer.
- **smoltcp netstack (microsandbox)** — every API sits on their
  libkrun fork; repo policy prefers upstream (WS6 takes the
  fork-free slices).
- **eBPF monitoring (greywall)** — needs CAP_BPF against the
  unprivileged design; the diagnosable half lands via `doctor`/
  `check` (WS2).
- **Persistent warm VMs (agents-sandbox)** — a third lifecycle
  shape against E1/E2; only warm *disk roots* survive (WS6).
- **Command-string deny lists (greywall), exec-allowlists
  (clampdown, marginal on Nix), strace learning (greywall's noisy
  half)** — weaker or noisier variants of adopted items.

## Maintenance

These files are ideas, not decisions. When a workstream is adopted,
its design record moves into `docs/design/` (D/E numbering) and this
directory's file shrinks to a pointer to the record and the
implementing bead. When an idea is rejected, say so at the top of
its file with the reason and the deciding authority — do not delete
quietly.
