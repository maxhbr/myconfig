# mysbx detach live-validation log

> **Scope / current status:** the dated blocks below are live evidence
> for the detached-run matrix scenarios named, not acceptance of every
> backend × multiplexer cell. The matrix is
> `--detach`/`--detachable`/`attach` across the backends (bubblewrap,
> nono, krun, microvm-qemu, podman-gvisor, podman-krun) × multiplexers
> (none, tmux, workmux, herdr, aoe); no accepted backend has a
> recorded live matrix yet — see the [current support
> matrix](backend-comparison.md) for what is implemented. A refused
> backend is not a completed live validation.

One block per host run of the detached-run matrix (detach.md B9):
host, date, PASS/FAIL per scenario. A FAIL invalidates the decision
row — a bead goes against the decision document, not this log.

Orca is a bubblewrap-only server payload and has no inner client-detach
step.

## Scenarios (detach.md B9)

1. `--detach` + `attach` — start a detached run, reattach from
   another terminal, the terminal relays.
2. close the starting terminal — the run survives.
3. `^\` detach — the dtach client detaches, the run survives.
4. inner multiplexer detach + reattach — `prefix d` (tmux/workmux),
   quitting the aoe TUI, leaving the herdr client: the B7 prompt
   prints, `Enter` reattaches, `q` ends the sandbox, the run ends
   when the multiplexer has no session left.
5. a parallel foreground run in the same checkout — allowed and must
   not terminate the detached run (B3). A second **detached** run in the
   same workspace is refused; these are separate cases.
6. `--session NAME` detached — a named workspace, `attach --session
   NAME` reattaches.
7. `kill -9` of the dtach master — the record goes `lost`; `attach`
   reports it and removes the record (B5).

## Status

### Detached-run matrix: not yet run

No host run of the detached-run scenarios (B9) has been recorded — the
foreground-lifecycle matrix is the separate section at the end of this
log and IS recorded there. The orchestrator that implemented
beads `.1`–`.7` could not run the detached matrix: uid 0 without a passwd
entry (the mysbx home guard refuses, `whoami`/`ssh-keygen` fail), no
controlling tty (`--detachable` and `attach` need a terminal;
`--detach` itself does not), no `dtach` on PATH, and the backends are not exercisable
from that sandbox (bubblewrap needs unprivileged user namespaces or
setuid, krun needs `/dev/kvm`, podman needs a container runtime).

Both Podman backends still refuse `--detach` and `--detachable` in
`mysbx-rs/src/lib.rs`. Unique per-run container names already exist;
the old `myconfig-cad` naming explanation is stale, not evidence that
detach is now safe to enable.

Bubblewrap, nono, direct krun and microvm-qemu currently accept these
modes despite the absence of the live matrix required by design B9.
Their lifecycle and parallel-run acceptance are therefore unverified.

The implementation-time report for `.1`–`.7` recorded the cargo suite
with 26 pre-existing failures and no new failures, clippy with a
byte-identical baseline, the `mysbx-completions` and `mysbx-tests` Nix
checks, forced ssh-keygen-gated lifecycle tests, and `nix eval` of the
`test-f13` toplevel. This is historical code-level evidence, not a clean
full-suite result, a current rerun, or a live detach test.

To run the matrix: from an interactive multi-backend host with `dtach`
on PATH and a real `$XDG_RUNTIME_DIR`, exercise each scenario above
and append a block per host run (host, date, kernel, PASS/FAIL per
scenario). Record refusals and failures separately. Design B9 requires
failed combinations to remain unavailable; the currently enabled paths
must not be described as validated before their results are recorded.

## Foreground lifecycle (detach.md F1)

This is a separate matrix from the detached-run scenarios above: a
foreground sandbox must die with its owning terminal (F1): terminal
close (`SIGHUP`), multiplexer detach inside a foreground run, and
`kill -9` of the owning terminal process. The blocks below record the
unit/entry/stub evidence (F2/F3/F4/F5/F6) and the live foreground
matrix (F7, bd myconfig-x1ak.7).

### 2026-12-17 — foreground lifecycle live matrix (F7)

Host: `(none)`, kernel 6.12.122, INSIDE a mysbx microvm-ch sandbox
(the sandbox lacks a hostname and `/etc/localtime`/`/etc/passwd`; the
run used sandbox-local stub `/etc` files and `MYSBX_HOST=thing` is the
outer host's name as seen by the guest — a host run on a normal
machine needs none of that). Binary: the wrapped CLI built from the
current tree (`./mysbx#mysbx`), bubblewrap 0.13.1, tmux 3.8, herdr
0.9.5, the F3 entries built from the current tree. Fixture: a scratch
`git` repo + sidecar, `--multiplexer none|tmux|herdr`.

Method (pty harness, each case a fresh run): start the CLI on a pty in
its own session; wait for the sandbox (a `bwrap --clearenv ...` process
whose argv binds `/tmp/f7/repo`, which carries `--die-with-parent` —
F2); then apply the close shape. PASS = the CLI exited and zero bwrap
processes for the repo remained (`/proc/<pid>/cmdline` scan, ppid 1
excluded as it is the outer sandbox of this test).

| multiplexer | shape | bwrap before -> after | CLI exit | verdict |
| --- | --- | --- | --- | --- |
| none | terminal close (`SIGHUP` to the owning terminal session) | 2 -> 0 | signal (HUP) | **PASS** |
| none | `kill -9` of the owning terminal process | 2 -> 0 | killed | **PASS** |
| tmux | terminal close (`SIGHUP`) | 2 -> 0 | signal (HUP) | **PASS** |
| tmux | `kill -9` of the owning terminal process | 2 -> 0 | killed | **PASS** |
| tmux | mux detach key (`prefix d` on the pty) | 2 -> 0 | 0 | **PASS** |
| herdr | terminal close (`SIGHUP`) | 2 -> 0 | signal (HUP) | **PASS** |
| herdr | `kill -9` of the owning terminal process | 2 -> 0 | killed | **PASS** |
| herdr | mux detach key (`prefix q` on the pty) | 2 -> 0 | 0 | **PASS** |

Detached-contract regression (detach.md B9, opposite contract kept):
`mysbx --detach` from the pty reported `detached; attach with: mysbx
attach` (outer exit 0), and after a `SIGHUP` to the owning terminal
session the detached run's bwrap processes were still alive — the
detached run survived the terminal close as designed. The detached
run was then torn down manually.

Per-backend spot checks: F4 (microvm launchers SIGTERM/SIGKILL +
PDEATHSIG), F5 (podman doctor leftover sweep, stub + not-applicable)
and F6 (bwrap orphan scan, live ppid-1 orphan) are recorded in their
own blocks above. A real-VMM / real-podman / multi-host backend matrix
remains unrecorded — this log's scope note stands; the F7 rows above
are the bubblewrap + none/tmux/herdr foreground matrix the F1 record
required at minimum.

### 2026-12-17 — supervisor tie of the bubblewrap argv (F2, unit-level)

Host: `(none)`, kernel 6.12.122, inside a mysbx microvm-ch sandbox;
hostname for this log is the sandbox's. Backend: bubblewrap 0.13.1
(`/nix/store/6ilvnj7fp3gpgsigkxa23bnvxnxbl0d9-bubblewrap-0.13.1/bin/bwrap`).

Method: a `bwrap --clearenv --unshare-all ...` run with an inner
`/core/bin/sleep` payload was started, the bwrap pid `kill -9`'d, and
`/proc/<pid>/cmdline` scanned for the payload. Before F2 (no flag) the
inner process survived the monitor's death (reparented); with
`--die-with-parent` (what F2 now emits unconditionally) the inner was
gone.

| case | bwrap argv | after `kill -9` of the monitor |
| --- | --- | --- |
| pre-F2 / foreground (no flag) | `--clearenv --unshare-all ...` | **FAIL** — inner `sleep` alive (leak) |
| F2 tie (unconditional) | `--clearenv --unshare-all --die-with-parent ...` | **PASS** — inner gone |

The full terminal-close / mux-detach / `kill -9`-of-terminal matrix is
recorded in the F7 block at the top of this section.

### 2026-12-17 — foreground entry teardown (F3, entry-level)

Host: `(none)`, kernel 6.12.122, inside a mysbx microvm-ch sandbox; the
rendered `mysbx-tmux-entry` (`tmux 3.8`) run in a pty with a throwaway
`TMUX_TMPDIR`, session `mysbx-repo`, then `SIGTERM` sent to the entry:

| case | entry exit | tmux server after TERM |
| --- | --- | --- |
| server spawned by this entry | 143 (SIGTERM forwarded) | **PASS** — `no server running` |
| pre-existing server (started before the entry) | 143 | **PASS** — server survived (`ls` still answers) |

A capturing stub of the gate (tmux stub `kill-server` counter) also
verifies the same two cases in the `mysbx-reattach-loop-test` check
(scenarios (j)/(k)). The live terminal-close / mux-detach matrix is the
F7 block at the top of this section.

### 2026-12-17 — microvm launcher signal-death cleanup (F4, stub-level)

Host: `(none)`, kernel 6.12.122. Both launchers (`microvm-qemu-rs`,
`microvm-ch-rs`) tested with daemon/CH stubs in `tests/teardown.rs`:

| case | launcher fate | daemons after | runtime dir |
| --- | --- | --- | --- |
| SIGTERM / SIGHUP to launcher | dies by the caught signal (shell 128+signum) | PASS — gone via the guard, `Daemons::drop` | PASS — swept |
| SIGKILL to launcher | killed | PASS — gone via `PR_SET_PDEATHSIG` | left behind (no guard can run) |

The live kernel/VMM matrix (a real VMM, not stubs) stays unrecorded.

### 2026-12-17 — bwrap orphan scan in doctor (F6, live)

Host: `(none)`, kernel 6.12.122. A bwrap process with the mysbx argv
signature (`--clearenv --unshare-all ... --bind /tmp/orphan-repo ...
--chdir /tmp/orphan-repo`) was reparented to pid 1 (its shell parent
exited), then `mysbx doctor bubblewrap` reported it:

```
WARN orphaned sandbox: pid 4961 (repo /tmp/orphan-repo) — a bwrap monitor died and pid 1 was reparented — kill -9 4961
```

The stub-level `bwrap_orphans` / `bwrap_orphan_checks` unit tests cover
the discovery over a fake `/proc` (ppid 1 + signature + repo bind; live
sandbox with ppid != 1 invisible; foreign bwrap argv invisible).

### 2026-12-17 — podman leftover sweep in doctor (F5, stub + live not-applicable)

Host: `(none)`, kernel 6.12.122. `mysbx doctor podman-gvisor` in a
podman-less sandbox reports `OK leftover containers: not applicable: no
podman binary` (never a FAIL). The stub-podman unit test
(`podman_leftover_checks_reports_warn_per_container_and_ok_when_clean`)
covers the two leftovers → WARN per container with
`remove with: podman rm -f <name>` and the clean list → OK. A real
podman host run stays unrecorded.
