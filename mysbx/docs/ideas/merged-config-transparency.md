<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Idea: merged-config transparency — check, hint IDs, doctor --fix, host gates

Status: **idea** — not agreed, not scheduled. Distilled from a
related-work study (2026-12-03); sources: hazmat (session contract,
sysctl posture, threat matrix), cplt (stable hint IDs, `doctor --fix`,
paste-safe output), clampdown (sysctl readiness gate, published
enforcement matrix, Landlock ABI table), greywall (TIOCSTI /
dangerous-syscall checklist), omac (terminal-escape sanitization),
OpenShell (boundary check as a config invariant).

## The problem

mysbx fails closed everywhere: misconfiguration refuses the run with
exit 70 and a one-line reason (config.md D8, cli.md). That is the right
enforcement posture, but the *operator experience* of a refusal is
thin:

- there is no single command that answers "what *would* this run get?"
  — `--dry-run` prints the argv, `--verbose` prints a report, `doctor`
  probes the host, but nothing prints the **merged effective config**
  (all layers after D29 parent fold and merge, paths resolved per D8)
  in a stable, greppable form;
- refusal messages are prose without stable identifiers — a support
  loop ("what exactly failed?") has nothing to paste or grep for;
- several correctness properties of the merge (pairing legality of
  D20/D21/D34, D28 name rules, D8 dest analysis) are only evaluated at
  run time — a typo in the sidecar surfaces as a refusal at launch
  instead of as a checkable invariant before anything is created;
- host-kernel posture (sysctls like `kptr_restrict`,
  `perf_event_paranoid`, Landlock ABI level) is assumed, never stated.

hazmat's "session contract" (print the resolved session before
launch), cplt's stable hint IDs and `doctor --fix`, and clampdown's
sysctl gate and published enforcement matrices are the peer evidence
that this layer is where operators actually live.

## Why it is useful

- **Refusals become diagnosable.** A stable hint ID turns "exit 70,
  some prose" into a greppable token that docs, issues and `doctor`
  can cross-reference.
- **The layer model becomes checkable.** D7's trust model ("user config
  declares what is in *every* sandbox; a sidecar adds to it") is
  today a documented intention; `mysbx check` turns it into a
  decidable property — the merged sidecar+user config can be proven
  to reach no host the user layer does not admit.
- **Failures get a repair path.** `doctor --fix` offering the exact
  next verb (init, the nix option to enable, the missing env var)
  cuts the most common support loop, especially because mysbx refuses
  so much by design.
- **Host assumptions become visible.** A sysctl/Landlock-ABI gate in
  `doctor` states what the host-kernel backends silently rely on.

## The pieces

1. **`mysbx check`** (S) — a pure verb (no run, no side-effect —
   fits the verb rules): print the merged effective config in a
   stable format, plus the statically decidable boundary invariants:
   D20/D21/D34 pairing legality, D28 credential-shaped names, D8
   dest-below-writable analysis, policy-file exposure (D7). The
   printout doubles as a test fixture for layer-merge snapshot
   diffs (the repo's refactor-verification workflow). *Backends:
   all* (it is backend-independent — it checks the merged config
   before any backend is chosen or refused).
2. **Stable hint IDs** (S) — add-only identifiers
   (`hint.init-required`, `hint.allowlist-needs-proxy-only`, …)
   threaded through the existing exit-70 paths in `lib.rs`;
   `--result` runs gain a `hints` array. *Backends: all.*
3. **`doctor --fix`** (S–M) — offer the known fix for the top refusal
   classes: missing sidecar → `mysbx init`; missing backend binary →
   the nix option that provides it; Landlock ABI below floor → state
   it, no fix; unset `$XDG_RUNTIME_DIR`. Fixes are always the explicit
   verbs, never implicit writes (D13 doctrine). *Backends: all for
   the shared checks; per-backend probes as today.*
4. **Sysctl readiness gate** (S) — a `doctor` check plus a startup
   *warning* (not a refusal — NixOS hosts set most of these; the
   Landlock floor stays a fail-closed refusal as today): report
   `kptr_restrict`, `dmesg_restrict`, `perf_event_paranoid`,
   `unprivileged_bpf_disabled`, `yama.ptrace_scope` with
   current/safe/why. *Backends: meaningful on the host-kernel tiers
   — `bubblewrap`, `nono`; informational on podman-gvisor (Sentry),
   irrelevant on `krun`/`microvm-qemu`/`microvm-ch` (guest kernel).*
5. **Dangerous-syscall / TIOCSTI audit** (S, docs + tests) — verify
   against the pinned nono release whether `TIOCSTI`, keyring
   (`add_key`/`request_key`/`keyctl`), `perf_event_open`,
   `userfaultfd` and the io_uring class are actually denied per
   network mode; record the result as a per-mode table (clampdown's
   published matrix pattern). greywall's finding that `--new-session`
   (the usual TIOCSTI answer) breaks SIGWINCH for TUI payloads makes
   the seccomp-route check directly relevant to mysbx's multiplexer
   sessions. *Backends: `nono` (the seccomp owner); bwrap tiers
   inherit the result.*
6. **Terminal-escape sanitization** (S) — strip control/RTL
   sequences where `--verbose`, `diagnose` and refusal messages echo
   repo-derived strings (paths, `why` fields) into the terminal.
   *Backends: all (CLI surface).*

## Backend matrix

| Piece | bubblewrap | nono | podman-gvisor | podman-krun | krun | microvm-qemu | microvm-ch |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `check`, hint IDs, `--fix`, sanitization | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ | ✓ |
| sysctl gate | ✓ warn | ✓ warn | info | — | — | — | — |
| syscall audit (via nono) | ✓ | ✓ (owner) | — | — | — | — | — |

## What this deliberately is NOT

- **Not a policy engine.** `check` proves set-level invariants on the
  merged TOML; it does not evaluate requests (that is the broker's
  job) and does not grow a DSL.
- **Not an interactive gate.** No first-launch "Proceed?" prompt
  (cplt has one; rejected — it breaks non-interactive runs and CI).
  The same disclosure is delivered by `check`/`--verbose` on demand.
- **Not a new fail-closed refusal class for host sysctls** — a
  warning keeps the host-kernel tiers usable on stock kernels while
  making the assumption legible; only the Landlock floor (needed by
  nono and the broker's fence, E10) stays a hard refusal.

## Open questions

- Should `check` also verify the *generated user layer* against the
  Nix options (the `mkSandboxConfig` output), or only the two TOML
  layers it can read without impure evaluation?
- Hint-ID registry location: a `usage.txt`-adjacent constant table
  with a template-coverage test, or generated docs?

## References

- config.md D7 (layer trust), D8 (canonicalization/dest analysis),
  D20/D21/D34 (pairing rules), D28 (name rules)
- egress-connect.md E10 (the broker's Landlock fence — the ABI floor
  precedent)
- hazmat `tla/VERIFIED.md` and threat-matrix docs; clampdown
  `DIAGRAM.md` (published matrices); cplt hint-ID scheme
  (related-work.md rows)
