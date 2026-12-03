<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: small high-value UX — registry session flags, presets, prune, summaries

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: cplt (session-flag
translation, policy presets, stable session summary, wrapper seams),
agents-sandbox (prune/retirement tiers with ownership attribution).
These are the small-effort items that did not grow into their own
workstream; each is independently adoptable.

## The problem

Four small gaps in day-to-day use:

1. **Every harness spells "resume my session" differently.** Claude
   Code wants `--resume ID`, OpenCode wants `--session ID`, goose
   wants `session --resume --session-id ID`. The operator carries
   that mapping in their head even though the agent-kind registry
   (D32) exists precisely to isolate command/args from the kind.
2. **The first-run configuration is hand-assembled.** A new repo's
   sidecar starts empty; the operator re-derives the same
   `network = "proxy-only"` + minimal-mounts posture repo after
   repo, key after key.
3. **Debris accumulates with no reclaim verb.** The per-run sweeps
   (egress `<pid>/` dirs, krun scratch, once-run temp trees) clean
   *within* a run; nothing answers "which of my sandboxes are
   stale across repos, and what can I safely reclaim?" — `doctor`
   and `diagnose` report, they do not reclaim.
4. **The interactive run leaves no machine-readable trace.**
   `--result` (D17) covers `run --` ; the bare/interactive form —
   the *most common* form — exits with a code and nothing else, so
   the handoff/detach flow and any future fleet tooling have no
   record.

cplt ships all four answers (its session-flag table, `--preset`,
paste-safe session summary) and agents-sandbox ships the third (its
safe-tier `prune` vs. explicit `--purge`, with `--dry-run`
everywhere).

## Why it is useful

Each is small, doctrine-compatible, and independently valuable:

- **Session flags** remove the last bit of per-harness memory the
  registry was built to eliminate — cheap, daily UX value.
- **Presets** are sugar over existing keys, not a new layer: they
  make the strong posture the *easy* posture for a new sidecar.
- **Prune** reuses the existing sweep predicates at a new
  granularity (cross-repo, sidecar-level) with the two-tier safety
  model agents-sandbox validated.
- **Summaries** extend the `--result` pattern to the bare form as a
  *print*, giving the detach/handoff flow (and logs) a record
  without creating files by default.

## The pieces

1. **Session-flag translation table** (S) — a per-kind key in the
   agent-kind registry (D32's `myconfig.ai.dev.mysbx.agents.<kind>`)
   spelling the resume/continue flag forms, rendered through the
   existing `MYSBX_AGENT_*` env into the entry scripts. mysbx's CLI
   gains nothing new — the shell-side helpers (`--resume` on the
   launch wrappers) translate. *Backends: all (registry-side).*
2. **Policy presets** (S) — `--preset strict|standard` as a thin
   bundle over existing keys: `strict` ≈ `network = "proxy-only"`,
   no rw mounts beyond the repo, the `[masked]` defaults (see the
   writable-grant-hygiene idea); `standard` ≈ today's generated
   defaults. Recorded as *sugar over layers, never a new layer*
   (the D5 precedence is untouched — a preset only pre-fills keys
   the layers could set anyway). *Backends: all.*
3. **`mysbx prune`** (M) — cross-repo reclaim over the sidecar
   universe: old `egress/<pid>` merge-failed survivors,
   `snapshots/` (if the session-audit idea lands), stale once-run
   temp dirs, orphaned scratch — reusing the existing sweep
   predicates (`sweep_krun_scratch` et al.) at sidecar scope. Two
   tiers, agents-sandbox's model: `prune` never touches `state/`
   or the durable `egress/log.jsonl` (E7's contract — prune never
   deletes decision history), lists what it found;
   `prune --purge` is the explicit destructive tier; `--dry-run`
   everywhere. *Backends: all (sidecar-scoped, backend-agnostic
   debris classes enumerated per backend where they differ).*
4. **Interactive-run summary** (S) — at bare-form exit, a
   privacy-scrubbed `## `-prefixed summary: backend, agent kind,
   startup ms, duration, exit code, egress counts (allow/deny from
   the run's decision log) — no paths, no values. Builds on the
   per-run diagnostics log already proposed in the monkeybox
   workstream; extends `--result` semantics to the bare form as a
   print, not a result file (a `--summary <file>` opt-in can write
   it where the handoff flow wants it). *Backends: all; the egress
   block exists wherever the broker runs (every backend but
   podman-krun).*
5. **Tightening repo policy — open decision, not scheduled** (L) —
   the one repo-shipped-config idea compatible with D3 ("config
   inside the repo is untrusted"): extend the `.mysbx/
   config.toml.template` mechanism (D36) so a template may carry
   only *narrowing* keys, imported after the operator approves its
   committed content hash (cplt's trust flow, hash-approved and
   re-approve-on-change; agents-sandbox's gate is the same shape).
   Touches D3/D5/D7 — biggest design decision in the set, recorded
   here so it is not lost; do not implement before a decision
   record.

## Backend matrix

| Piece | bubblewrap | nono | podman-gvisor | podman-krun | krun | microvm-qemu | microvm-ch |
| --- | --- | --- | --- | --- | --- | --- | --- |
| session flags, presets | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| prune | ✓ | ✓ | ✓ | ✓ | ✓ (+scratch) | ✓ (+scratch) | ✓ (+scratch) |
| summary | ✓ | ✓ | ✓ | ✓ (no egress block) | ✓ | ✓ | ✓ |
| repo-policy narrowing | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |

## What this deliberately is NOT

- **Presets are not profiles.** `profile` (D30) is a tool-closure
  launcher; a preset is a bundle of *policy* keys. The record must
  keep the two vocabularies apart.
- **Prune is not garbage collection of state.** `state/` is the
  payload's persistent property (D15) and `egress/log.jsonl` is the
  decision history (E7); the safe tier never touches either, and
  that rule is the record's first sentence.
- **The summary is not telemetry.** It is printed to the operator's
  terminal (or a file they name), never sent anywhere; the
  privacy-scrub rule (no paths, no values, hostname suffixes only)
  is what makes it paste-safe for issues.

## Open questions

- Session flags: does the registry key belong beside the command
  (`agents.<kind>.sessionFlags`) or in the entry-script layer the
  env already carries?
- Preset names and their exact key bundles need the D-record's
  table; `strict` competing with `network = "none"` for meaning
  should be checked in the docs review.
- Prune attribution: sidecar dirs are per-repo, so cross-repo
  enumeration needs a discovery root (`~/.local/share/mysbx/`?)
  or walks from known repos — which?
- Summary on *every* interactive exit vs. `--summary` opt-in: does
  the bare form stay quiet by default (the once-run precedent
  argues yes)?

## References

- config.md D5 (layer precedence — presets must not add a layer),
  D15 (state-dirs — what prune never touches), D17 (`--result` —
  the pattern the summary extends), D30 (`profile` — the vocabulary
  collision to avoid), D32 (agent-kind registry), D36 (the template
  mechanism item 5 extends)
- egress.md E7 (`log.jsonl` consolidation — prune's never-touch
  contract)
- cplt docs (session flags, presets, session summary, hint IDs);
  agents-sandbox pruning docs (related-work.md rows)
- Companion idea: [merged-config-transparency.md](./merged-config-transparency.md)
  (the summary shares the hint-ID registry)
