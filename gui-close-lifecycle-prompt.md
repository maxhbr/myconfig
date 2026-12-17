<!--
Prompt for an agent working in the myconfig repo, on the mysbx
source tree (modules/myconfig.ai.dev/mysbx/). This file is
self-contained: it inlines all findings and code anchors. No other
document is required to act on it.
-->

# Task: create bd tasks for mysbx sandbox lingering/cleanup

## Background: the bug

mysbx's foreground contract — as stated in `docs/design/detach.md`,
section "The problem" — is:

> So a multiplexer detach ends the client, the payload, the sandbox and
> with it the multiplexer server. Closing the terminal does the same
> through `SIGHUP`.

**The second sentence is false.** Closing the terminal that owns a
foreground interactive run does *not* end the sandbox. The bwrap
monitor dies on the SIGHUP, but the sandbox's pid 1 survives, and
with it the entire pid/mount/network namespace, the multiplexer
server, and every agent process inside — until reboot or manual kill.
`doctor`/`status` cannot see the leftover, because the run directory
belongs to a foreground run that "finished". The same leak occurs on
a *normal* multiplexer detach inside a foreground run: the client
exits, the server holds the pid namespace alive.

This was found live, with the pinned bubblewrap backend and the herdr
multiplexer: closing a terminal-emulator window whose tabs each ran a
bare-form `mysbx` left every started sandbox running.

## The evidence chain

All anchors are from mysbx in this repo — re-verify by symbol, not
line number, before creating anything.

1. **The foreground run ends in `exec` of the backend**
   (`mysbx-rs/src/lib.rs`, run-mode `Exec`): the process in the
   owning terminal *is* the bwrap monitor; no mysbx process remains
   that could clean anything up.

2. **Foreground runs carry no `--die-with-parent`.** The bubblewrap
   argv builder (`mysbx-rs/src/bwrap.rs`) arms the supervisor tie only
   for detached-inner or task runs:

   ```rust
   // The supervisor tie of a detached-inner or task run (detach.md
   // B4, task.md T4): the payload dies with the bwrap supervisor, so
   // a killed supervisor cannot leave a live payload behind. Foreground
   // interactive runs pass `false` and their argv stays byte-identical.
   if params.detachable || task_dir.is_some() {
       argv.push("--die-with-parent".into());
   }
   ```

   So in the foreground nothing ties the pid namespace to the bwrap
   monitor: no `prctl(PR_SET_PDEATHSIG)` is armed on pid 1.

3. **Closing the terminal SIGHUPs the pane, killing the bwrap
   monitor — and only the monitor.** The child that is pid 1 inside
   the pid namespace is re-parented to host init and keeps running.
   The mount namespace — including the rw bind of the live repo and
   any configured private mounts — stays alive with it. The same
   happens on a terminal crash, minus even the signal.

4. **The multiplexer server is SIGHUP-immune and daemonized.**
   `nix/herdr-entry.nix` starts `herdr server` with `&` + `disown`
   when the socket is absent; the shipped herdr binary contains the
   literal string `ignoring SIGHUP; server keeps running` (verified
   against the 0.9.5 store path with `grep -ao`). The server holds
   agent panes on sandbox-internal ptys the owning terminal cannot
   reach, so pid 1 never runs out of children: it has no reason to
   exit. The tmux entry (`nix/tmux-entry.nix`) has the identical
   daemonized-server shape.

5. **The foreground branch of the multiplexer entry offers no
   teardown.** `nix/mux-entry-lib.nix`, `detachableLoop`: the
   non-detachable branch is a bare `exec` of the client — no traps,
   no wait, no server termination.

For all backends, mysbx already contains the correct signal dance in
detached mode (`--die-with-parent`, SIGHUP forwarding, a waiting
inner) and in `mysbx-once` (SIGINT/SIGTERM/SIGHUP traps, own process
group, forward, tear down). The foreground interactive path simply
does not use it, and its live validation matrix was never recorded
(`docs/detach-validation-log.md`).

## Per-backend behaviour when the owning terminal closes

| Backend | Behaviour |
|---|---|
| **bubblewrap**, **nono** | Sandboxes linger: monitor dies on SIGHUP, pid 1 is reparented, pid/mount/net namespaces plus the multiplexer server and agents survive. No supervisor tie. |
| **podman-gvisor**, **podman-krun** | Orphan a *running container*: the pane process is the podman client, conmon + container are daemonized; `--rm` fires only when the payload exits. The stable `mysbx.repo=<id>` label (`mysbx-rs/src/podman_gvisor.rs`, the `--label` argv lines) exists precisely to find such leftovers. |
| **krun (direct)** | Cleanest teardown — by accident: the launcher runs the VMM in-process with no signal handlers, so the HUP kills launcher and VM together. But the *outer* bwrap (`mysbx-rs/src/lib.rs`, the direct-VM argv builder) also carries `--die-with-parent` only `if detachable` — the guarantee is incidental, not designed. |
| **microvm-qemu**, **microvm-ch** | The qemu/Cloud Hypervisor process dies with the HUP, but virtiofsd/past daemons can linger: the `Daemons` Drop guard (`microvm-qemu-rs/src/main.rs`, `microvm-ch-rs/src/main.rs`) runs only on ordinary return/error paths, not on signal death — recorded in `docs/design/backends.md` as a lifecycle case with "no recorded acceptance". |

## Your job

**Not to implement.** Turn the findings above into durable, well-formed
bd tasks in this repo so the work can be planned, reviewed, and claimed
session by session.

### Step 1 — verify the findings

Re-anchor every claim above against the current tree before creating
anything. If any anchor no longer holds — or the foreground lifecycle
has already been fixed — record what changed and stop; do not create
stale tasks.

### Step 2 — create the tasks with bd

Use `bd create` with `--description`, `--acceptance`, `--design`,
priorities, and dependency links. Structure them as one epic with
ordered children, because the design record gates the code:

1. **Design record first (epic + its first child).** A design record
   for foreground-run lifecycle: the corrected contract (a foreground
   sandbox dies with its owning terminal, gracefully when possible,
   kernel-forced otherwise), which supersedes the false "closing the
   terminal does the same through SIGHUP" sentence in
   `docs/design/detach.md`. All code tasks depend on this one. State
   explicitly that `--detach`/`--detachable` semantics are the
   opposite contract (the sandbox survives by design) and stay
   untouched.
2. **Supervisor tie for every interactive run** — extend the
   `--die-with-parent` condition in the bubblewrap argv builder
   (`mysbx-rs/src/bwrap.rs`) to foreground exec-mode runs, and the
   `if detachable` outer argv (`mysbx-rs/src/lib.rs`, direct-VM
   path) likewise. Note in the description that the "foreground argv
   stays byte-identical" invariant is deliberately dropped and every
   argv-snapshot test must be found and updated. Priority 1: this is
   the backstop that also covers terminal crashes, not just window
   close.
3. **Graceful multiplexer-server teardown** in the foreground branch
   of `detachableLoop` (`nix/mux-entry-lib.nix`) plus
   `nix/herdr-entry.nix` (and the tmux entry): trap TERM/INT/HUP in
   the entry, run the client as a child instead of `exec`, and on
   client exit or signal terminate only a server *this entry*
   spawned (the entries reuse existing sockets — never kill a
   pre-existing one). Depends on 2 (the tie is the backstop; this is
   the graceful path so payloads get a shutdown chance).
4. **microvm launchers: daemon cleanup on signal death** — install
   signal handlers so the `Daemons` Drop actually runs, plus arm
   PDEATHSIG on the virtiofsd/past children at spawn (reuse the
   `die_with_parent` helper; do not reimplement it by hand).
   Reference the existing "no recorded acceptance" note in
   `docs/design/backends.md`. Priority 2.
5. **podman: leftover sweep in doctor** — podman cannot be tied to
   the pane (conmon daemonizes; detach is already refused there for
   this reason), so the task is: document the orphan contract in the
   design record, and have `doctor.rs` report
   `podman ps -a --filter label=mysbx.repo=<id>` leftovers with the
   remove command. Priority 2.
6. **doctor: orphan scan for the bwrap backend** — bwrap processes
   with the mysbx argv signature whose ppid is 1 are reported as
   orphaned sandboxes, with repo identification from the argv. This
   also makes pre-fix orphans on the current host visible.
   Priority 2.
7. **Live validation matrix** — run and record
   `docs/detach-validation-log.md`, which has never been executed:
   bubblewrap+herdr at minimum (terminal close, mux detach key, and
   `kill -9` of the owning terminal process), plus per-backend spot
   checks for 4 and 5. This task closes the epic; everything
   depends on it.

Acceptance criteria must be concrete and checkable per task (argv
assertions, `pgrep -af bwrap` after terminal close, multiplexer socket
gone, payload processes gone, `bd close` only on recorded evidence).

## Rules

- Follow this repo's AGENTS.md: bd is the *only* tracking system — no
  markdown TODO files.
- Link the tasks with `--deps` (ordered children of the epic).
- Each code task's description must cite the design-record label it
  implements, per this repo's "a change without its design record is
  incomplete" convention.
- Do not implement anything and do not modify code, nix, or docs in
  this pass — task creation and anchor verification only.
- Report back the created bd IDs with their dependency order so a
  follow-up session can start with `bd ready`.
