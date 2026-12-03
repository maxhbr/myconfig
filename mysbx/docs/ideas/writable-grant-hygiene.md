<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: writable-grant hygiene — masked/protected paths, deny-paths, deny-scan

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: clampdown (masked/protected
workdir paths with start-time materialization — its single most
adoptable feature), omac (deny-paths inside granted trees, dotenv
deny-scan report, per-harness excluded secret files), cplt
(host-persistence guard doctrine).

## The problem

The repo mount is rw and wholesale (D13): the payload can read and
write *everything* in the repository, and a granted ro mount of, say,
`~/.config` carries whatever secrets happen to live there. Two concrete
gaps:

- **Repo-local secrets.** A `.env` with deployment tokens, a
  `credentials.toml`, a stray `id_rsa` — the agent reads them today,
  and a prompt injection can send their content out through any
  admitted channel. omac and clampdown both treat dotenv-shaped files
  as a first-class threat; mysbx has no answer because the repo is
  "operator-trusted content". That trust covers *code*, not necessarily
  every secret the operator parked next to it.
- **Secrets inside otherwise-granted mounts.** D14 refuses mounts that
  are or contain `$HOME`, but a trusted layer may mount a *subtree*
  (`~/.config/something` ro) that contains a credential file. Nothing
  vetoes it, because Landlock cannot deny a subtree of a granted tree.

A third, subtler surface (cplt's doctrine): files inside writable
grants that execute on the *host* — agent config the operator's next
*unsandboxed* run would execute. mysbx's default posture (sandbox home,
sidecar state) removes most of it, but a rw-mounted *host* config dir
brings it back.

## Why it is useful

- **Closes the cheapest exfiltration class.** Repo-local dotenv
  secrets plus prompt injection is the most realistic leak path in
  real agent sessions (every peer tool treats it as such); masking
  them inside the sandbox costs nothing per run.
- **Makes rw mounts composable.** `deny-paths` lets a sidecar grant a
  tree and carve out the one credential file inside it — the missing
  expression between "mount all" and "refuse".
- **Start-time materialization is the clever part.** clampdown binds
  the mask *whether or not the target exists*, so a file cannot
  appear mid-session (the payload cannot write `.env` where the mask
  will be). Plain "mask if present" has exactly that TOCTOU hole.

## The pieces

1. **`[masked]` and `[protected]` config keys** (M) — a new decision
   record (config.md, next D number):
   - `masked` = paths inside the repo bind (and inside rw mounts)
     bound to `/dev/null` or an empty read-only file, **materialized
     at launch whether or not present** — content cannot appear
     mid-session;
   - `protected` = paths bound ro if present, empty-materialized if
     absent; mask wins over protect;
   - a default template ships the curated set: masked — `.env`,
     `.envrc`, `.npmrc`, `.netrc`, `.pgpass`, `.pypirc`,
     `.aws/`, `.kube/`, `.cargo/credentials.toml`,
     `.docker/config.json`; protected — `.git/config`, `.git/hooks`,
     `.gitmodules`, `.mcp.json`, `.devcontainer`;
   - layer semantics: the user layer declares the baseline, a sidecar
     may only *add* (narrow), never remove — the `state-dirs` merge
     precedent (D15);
   - enforcement is **mount-based**: emitted in `bwrap.rs` after the
     repo bind (argv order wins), dest guards extended to treat them
     like state binds.
2. **`deny-paths` for granted mounts** (M) — omac's key: a list key
   vetoing host subpaths inside otherwise-granted *mounts* (not the
   repo — that is `[masked]`): mount `~/.config` ro with
   `deny-paths = ["~/.config/other/id_rsa"]`. Same D8 canonicalization
   and merge-narrowing rule as above; implemented as `/dev/null` binds
   emitted after the mount.
3. **Deny-scan report** (S) — at launch, one walk of ro mount
   *sources*; dotenv/key-shaped files found are listed in the
   `--verbose` report as `## warning:` lines. Report-only: no masking,
   no refusal — omac's "warn, don't silently pass" without adopting
   its dialogs.
4. **Per-agent-kind excluded files** (M, NixOS-module side) — omac's
   harness-secret masking: in `mkSandboxConfig`, a per-kind
   "exclude from the mounted config tree" list (opencode's
   `service.json` is the concrete case) filtered at store-tree build
   time. No Rust change.

## Backend matrix

Landlock cannot express "deny one subtree of a granted rw tree", so
enforcement is bind-mount based and therefore **limited to the
bwrap-built tiers and the podman tiers' mount machinery**:

| Backend | masked/protected, deny-paths | deny-scan | excluded files |
| --- | --- | --- | --- |
| bubblewrap | ✓ (bwrap binds) | ✓ | ✓ (store trees) |
| nono | ✓ (same bwrap view; nono Landlock unchanged) | ✓ | ✓ |
| podman-gvisor | ✓ (image mount wiring; see note) | ✓ | ✓ |
| podman-krun | ✓ (same builder) | ✓ | ✓ |
| krun | **refused** (virtiofs shares cannot express subtree masking) | ✓ (host-side walk) | ✓ |
| microvm-qemu | **refused** (same) | ✓ | ✓ |
| microvm-ch | **refused** (same) | ✓ | ✓ |

Refusal, never silent drop, on the VM backends — the D34 precedent
(a backend without the mechanism refuses the key). Whether
`--dry-run` shows the refusal inline or `check` reports it is part of
the design record.

Note on the podman tiers: the shared OCI image builder mounts host
paths over the image's view; the binds must ride that path (the
`podman.imagePackages` / `MYSBX_PODMAN_*` pin pattern).

## What this deliberately is NOT

- **Not content inspection.** Nothing reads the masked files; the
  masks are path-based binds decided by the trusted layers.
- **Not a repo-content trust change.** D13's "the repo is rw by
  design" stands; masking is a *narrowing the operator configures*,
  defaults included, removable only by narrowing-further (sidecar
  cannot widen).
- **Not omac's 10-second re-scan watch.** Materialization-at-launch
  makes the watch unnecessary (the mask cannot be bypassed by
  creating the file later), and a background scanner is a host-side
  process model mysbx deliberately lacks.

## Open questions

- Default template on/off: ship masked defaults in the *user layer*
  (safe for every repo) or per-sidecar opt-in first?
- Interaction with legitimate direnv workflows: `direnv` reads
  `.envrc` — a masked `.envrc` breaks it inside the sandbox. Is that
  acceptable by default, or does the default set exclude `.envrc`
  and rely on `deny-scan` warnings for it?
- Do the VM backends want a degraded-but-honest variant (refuse only
  when a masked path *exists* in the repo — checkable at launch) or
  the flat refusal above?

## References

- config.md D13 (repo rw by design), D14 (home-mount refusal), D15
  (state-dirs merge precedent), D8 (dest canonicalization)
- clampdown `DIAGRAM.md` (masked-path inventory, start-time
  materialization), omac security docs (deny-scan, `filesystem.deny`)
  — see related-work.md rows
- feature-comparison.md §3 D34 precedent (per-backend refusal honesty)
