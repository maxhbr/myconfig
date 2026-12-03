<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: the repo-authored-execution threat — git hooks and command guards

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: hazmat (repo-local git-hook
approval state machine — a genuinely novel threat surface), cplt
(git/gh command guards with remote-URL pinning).

## The problem

The repo bind is rw (D13), so the payload can write anything in it —
including `.git/hooks/*`, or a file that `core.hooksPath` points to.
The host user's next *unsandboxed* `git commit` / `git push` executes
those hooks **outside the sandbox, with the operator's full rights**.
mysbx confines the payload; it does not confine the host user's later
tooling — and nothing in mysbx's docs addresses this handoff.

hazmat treats repo-authored hooks as a first-class threat
(`docs/git-hooks.md`): approval keyed to the hook bundle's hash,
execution of an immutable host-owned snapshot instead of live repo
bytes, refusal on drift. cplt's adjacent feature is command guards:
PATH wrappers intercepting `git`/`gh` *inside* the sandbox, refusing
push-to-default-branch, force pushes, `gh pr merge`, with an
`allow_push` list that pins remote *names* to the concrete URLs
resolved at launch — so "origin" in the agent's config cannot authorize
a remote the agent itself added.

Related surface (cplt's host-persistence guard doctrine): any file
inside a *writable* grant that executes on the next unsandboxed run —
agent config, shell rc, PATH shims. mysbx's default posture (sandbox
home, sidecar state dirs) removes most of this; the residual is a
rw-mounted *host* config dir, which is covered by the
writable-grant-hygiene idea's `[protected]` key. This idea keeps the
part that hygiene does not cover: **execution on the host**.

## Why it is useful

- **It is the one threat that outlives the run.** Everything else
  mysbx enforces is scoped to the payload's lifetime; a planted hook
  detonates later, outside every boundary mysbx draws. Recording it
  — even just a doctor check — makes the threat model honest.
- **The hook path is cheap to check.** `core.hooksPath` is one
  `git config` read; hook mtimes vs. the last session stamp is one
  stat pass. No confinement machinery needed for the first slice.
- **Command guards are stronger under mysbx than under cplt.** cplt
  needs PATH shims because its agent runs in the host environment;
  mysbx *builds* the payload's PATH and already ships wrappers from
  its own closure (shipped code, not config-that-executes — D4-safe),
  and can additionally refuse the credential path entirely (a
  proxy-only run's git pushes fail at auth, not at policy).

## The pieces (staged)

1. **Doctor check** (S) — `doctor.rs`: flag a non-default
   `core.hooksPath` in the host repo, and repo hooks newer than the
   last recorded session (mtime vs. a `<sidecar>/state/last-run`
   stamp). Report + stable hint ID; no enforcement yet. *Backends:
   all — it is a host-side check, independent of the run's backend.*
2. **Full hook guard** (M, design-record-first) — hazmat's state
   machine, mysbx-shaped: `mysbx approve` keyed to a hash of the hook
   bundle; host-side execution of an immutable snapshot instead of
   live repo bytes; refusal on drift. Needs a design record (new
   `docs/design/hooks.md`): it touches clone sessions too (a session
   clone's hooks are sidecar-contained — the threat is live-run
   specific) and the `hardened_git_args` precedence precedent in
   `once.rs`. *Backends: all for the host-side guard; orthogonal to
   the backend of the run that wrote the hooks.*
3. **git/gh command guards** (M, optional, decision-first) — PATH-
   prepended wrappers from mysbx's own closure inside the sandbox:
   refuse push-to-default-branch, force pushes, `gh pr merge`/
   `gh repo delete` by default; an `allow-push` table pins remote
   names to URLs resolved at launch. Optional because it changes what
   `git` means inside *every* sandbox — that is an operator-taste
   decision (an agent doing legitimate force-pushes to its own
   feature branch breaks) and must be opt-in per sidecar.

## Backend matrix

| Piece | bubblewrap | nono | podman-gvisor | podman-krun | krun | microvm-qemu | microvm-ch |
| --- | --- | --- | --- | --- | --- | --- | --- |
| doctor check / hook guard | host-side — backend-independent | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| command guards (PATH wrappers) | ✓ | ✓ | ✓ (image PATH) | ✓ | ✓ (tools closure) | ✓ | ✓ |

Command guards ride the tools PATH every backend already builds; the
podman tiers resolve the wrappers inside the image (the
`podman.imagePackages` pattern), the VM tiers bake them into the
guest tools closure.

## What this deliberately is NOT

- **Not command-string deny lists** (greywall has `rm -rf /`
  matching): trivially bypassable and the wrong shape — mysbx
  confines a session, not a command string; the guards here are
  *hardened argument tables* for two specific host-trust tools
  (git, gh), shipped as code from the closure, not configurable
  regexes.
- **Not a host-side kill switch / tripwire.** clampdown's inotify
  watcher is default-off even there (false positives when the
  operator edits the worktree from another terminal); the doctor
  check is the honest, low-noise variant.
- **Not scope creep into host hardening.** The guard's job is the
  sandbox→host handoff seam only; general git hygiene is the
  operator's business.

## Open questions

- Should the hook guard run at *sandbox exit* (post-run audit: "this
  session modified `.git/hooks`") instead of / in addition to the
  host-side doctor check? A diff against a pre-run snapshot composes
  with the session-audit idea.
- Does the `last-run` stamp belong in the sidecar state tree (D15
  machinery) or a lighter `<sidecar>/` metadata file?
- For command guards: default-deny with per-sidecar allow lists vs.
  warn-only first (cplt ships block/warn/audit modes for rollout)?
- Interaction with the D22 per-repo SSH key: guards refusing pushes
  make the key's push capability moot — should the keypair docs
  reference the guards?

## References

- config.md D13 (repo rw), D22 (the per-repo SSH keypair — the
  credential side of the same handoff seam)
- `once.rs` `hardened_git_args` (the existing git neutralization
  precedent)
- hazmat `docs/git-hooks.md`; cplt `docs/git-guard.md` (see
  related-work.md rows)
- Companion idea: [writable-grant-hygiene.md](./writable-grant-hygiene.md)
  (`[protected]` covers the writable-grant half of the
  host-persistence threat)
