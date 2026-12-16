# Design: the `mysbx` CLI

Status: CLI decision record. Implementation lives in `mysbx-rs/src/`
(`lib.rs` dispatcher, `usage.txt` help text). For current backend support
and validation limits, see the
[backend comparison](../backend-comparison.md).

## Scope

`mysbx` starts a sandbox for the repository in the current working
directory. The CLI is the only user-facing interface; everything it needs
beyond the command line comes from the configuration (see
[config.md](./config.md)).

## Decisions

### D1: The repository is the unit of work

`mysbx` is always invoked from inside a repository checkout. There is no
`--repo` flag in the base design: the current working directory selects the
repository, its sidecar and its configuration. This keeps the common case
(`cd repo && mysbx`) free of arguments.

### D2: Bare `mysbx` enters a sandbox

Running `mysbx` with no arguments is the primary action: enter an
interactive sandbox shell for the current repository. Subcommands are the
exception, not the rule.

**Superseded, first half.** The bare form used to create the sidecar
implicitly when it was missing, so that `cd repo && mysbx` worked on
the very first run. It no longer does: initialization is explicit
(D13). A bare `mysbx` in a repository that has no sidecar config fails
and names `mysbx init`.

A sidecar config that exists WITHOUT git-dir approvals — written by
`mysbx edit` (D12), by hand, or by an `init` that ran before the
checkout became a linked worktree — can take that trust decision after
the fact with `mysbx init --approve-git-dirs` (review-3 item 5): it
adds the discovered-but-unapproved git metadata directories to the
existing config — idempotently, and never rewriting anything but the
`git-dirs` list. Note the boundary: it is additive, not reverting — a
later run of the flag re-approves an entry an operator had removed (it
is still discovered); plain `init` never touches the config at all.

### D3: Verb subcommands, no nesting

Subcommands are single verbs (`init`, `run`, `edit`, `version`, `help`). No
nested command trees except for these closed groups: the `session` noun group
(`session list`, `session destroy`, `session hunk`, plus the handoff verbs
`session fetch`, `session merge`, `session push`, `session diff`), a closed
set defined by [workspace.md](./workspace.md) D7, the `worktree` noun
group (`worktree list`, `worktree diff`, `worktree hunk`), a closed set
defined by [worktree.md](./worktree.md) W1, `diagnose` (D29),
`watch` (D33) and `task status` ([task.md](./task.md) T6).
Rationale: the surface is small and
stays memorable, and the noun groups are the places where a noun
carries its own meaning (“destroy the
session”, not “destroy the repo”; “diff the worktree”, not “diff the
repo”; “diagnose egress”, not “diagnose the proxy-only channel”;
“watch egress”, not “watch the broker”).

**Superseded, in part.** This decision originally stopped at “nesting
would only pay off with many more commands” and kept the handoff verbs
flat (`mysbx fetch NAME` etc.). The handoff verbs have since moved
under `session` (workspace.md D6/D7) — by this decision's own noun
rationale: the handoff acts ON a session, so `session` is where it
belongs — and the flat spellings are gone. What stands is the rule
itself: nesting exists only as the closed noun groups, never as an
open tree.

Currently implemented: `init`, `edit` (D12), `version`, `help`, the bare
form (entering the sandbox, see D2), `run -- COMMAND` for
non-interactive use, `run --result -- COMMAND` (D17) for the
machine-readable-outcome form, `gui [ARG...]` (D15), the opt-in session
picker `tui` ([tui.md](./tui.md) T1), the session
noun group with its handoff verbs `session fetch NAME` /
`session merge NAME` / `session push NAME [REMOTE]` /
`session diff NAME` ([workspace.md](./workspace.md) D6 — the host-side
git plumbing between the host repo and a session's clone; no sandbox is
started, the session is the one positional and `--dry-run` prints the
git commands), the session noun group's `session list` /
`session destroy NAME [--force]` /
`session hunk NAME` ([workspace.md](./workspace.md) D7 — the first D3
exception above), the
worktree noun group `worktree list` /
`worktree diff NAME` / `worktree hunk NAME`
([worktree.md](./worktree.md) W1 — the second D3 exception: read-only
inspection of the host's workmux worktrees in `<repo>__worktrees`,
host-side, no sandbox started), the host-side overview verb `status`
(D19), the host health check `doctor [BACKEND...]` (D20), the
host-side keypair verb `ssh-pubkey`
([config.md](./config.md) D22 — prints the public half of the sandbox's
generated ssh keypair, generating it when missing), the
global flag `--session <name>` ([workspace.md](./workspace.md) D1-D5 —
the clone run mode), the global flags `--dry-run` (D9),
`--verbose` (D10), `--result`/`--timeout` (D17), `--multiplexer`
(D14), `--backend` (D18) and `--detach` (D21, the decisions live in
[detach.md](./detach.md) B1-B10 — the bare form started under a
host-side `dtach` master; the same decision's `--detachable` — the
"start working now, detach later" composition that attaches the
current terminal right after the launch — and `mysbx attach
[--session NAME]`, the host-side verb that reconnects a terminal to
that run). Both enum flags also accept a
`--<value>` shorthand of every value they take (bd myconfig-6tt):
`--tmux` == `--multiplexer tmux` … `--none` == `--multiplexer none`,
and `--bubblewrap` == `--backend bubblewrap` … `--krun` == `--backend
krun` — pure aliases of their long forms, not new decisions (the
conflict rule: one invocation selects at most one value, whichever
spelling names it, D5).

`task` runs a registered agent without a terminal. The launcher returns
when the backend starts unless the caller specifies `--wait`.
`task status DIR` reads the outcome outside the sandbox and does not
require a checkout. `task --toml FILE` is the only task form that refuses
all other arguments, including global flags (D3 grants global flags to
run forms). See [task.md](./task.md) T1-T7.

### D4: `--` separates sandbox args from the payload command

Everything after `--` is passed verbatim to the process started inside the
sandbox and is never parsed by `mysbx`.

### D5: Hand-rolled argument parsing, zero dependencies

The crate has no dependencies (see `mysbx-rs/Cargo.toml`). The parser is
hand-written and the help text is a literal file (`src/usage.txt`) included
at compile time. Rationale: the CLI is small and stable, the help output
stays exactly as written, and the Nix build needs no `outputHashes` in
`cargoLock`.

Consequence: every new flag must be added to both the parser and
`usage.txt`; there is no derive macro keeping them in sync. Tests guard the
pairing.

### D6: Flags override config, config overrides defaults

Precedence, highest first:

1. command-line flags
2. sidecar `config.toml`
3. in-repo config (`<repo>/.mysbx/config.toml`, behind hash
   acceptance — [config.md](./config.md) D38)
4. user config (`$XDG_CONFIG_HOME/mysbx/config.toml`)
5. built-in defaults

See [config.md](./config.md) for the layers themselves.

### D7: Backend selection is explicit, not magic

The sandbox technology (bubblewrap, podman+gVisor, nono, qemu, microvm) is
chosen by configuration or an explicit flag, never auto-detected from the
host. Rationale: a silently downgraded isolation level is a security bug.

### D8: Exit codes

**Extended (bd myconfig-0ql) — the full set, per the
agent-microvm precedent (`0/1/124/130/70` + JSON result), recorded
here before the unattended mode lands rather than after**
(feature-comparison.md §6):

| code | meaning |
| --- | --- |
| `0` | success — the payload exited `0` (a `--result` run: state `completed`) |
| `1` | the payload failed — its own non-zero exit code under the exec passthrough, or the `failed` state of a `--result` run |
| `2` | usage error — the command line is wrong |
| `70` | **infrastructure error** — mysbx's own runtime failure: the command line was fine but the run it named could not happen (no sidecar, unparsable config, no backend, backend cannot be started) |
| `124` | a `--result` run exhausted its `--timeout` budget (state `timed-out`) |
| `130`/`143` | a `--result` run was cancelled — SIGINT/SIGTERM arrived while mysbx waited (state `cancelled`; the shell's `128 + signum`) |

The boundary between `2` and `70` is *what is wrong*: `2` means the
command line is wrong, `70` means the command line was fine but the
world it named is not. "No sidecar yet", "no backend configured" and
"this directory is `$HOME`" are all the latter — the argv is exactly
what the operator meant.

**Why `70` and not the old `1`.** `1` is the one code a payload
owns — it is the `failed` state of a `--result` run, and under the exec
passthrough a payload's own `1` lands on the terminal
indistinguishable from the tool's. A batch driver (and an operator)
must be able to tell "the payload failed" from "the tool failed
before the payload could": `70` is agent-microvm's
`infrastructure-error`, adopted verbatim for the same reason.

When `mysbx` runs a payload command, the payload's exit code is propagated
unchanged — the run ends in an `exec` that replaces this process, so
mysbx cannot get in the way even if it wanted to; `mysbx`'s own failures
are reported on stderr with a `mysbx: ` prefix so they are distinguishable from payload output. The one exception is
`run --result` (D17), which waits instead of exec'ing and therefore
interprets.

### D9: Output conventions

Diagnostics go to stderr and are prefixed `mysbx: `. Progress/result lines
for `init` go to stdout and are prefixed `## ` (see the README transcript).
Nothing else is written to stdout, so the tool stays pipe-friendly — the
`--result` pointer line (`mysbx: result: <path>`, D17) goes to stderr for
exactly that reason.

The one deliberate exception is the `--dry-run` argv: it is printed to
stdout **unprefixed, one argument per line**, the backend executable
(argv[0], the pinned `MYSBX_BWRAP` value) first — the executable is part
of what `--dry-run` audits (review-1 finding 7). It is a *result*,
not a diagnostic. Golden tests compare it byte for byte, and
`mysbx run --dry-run -- ls | wc -l` is meaningful.

### D10: `--verbose` prints a `## `-prefixed run report before the run

`--verbose` is a global flag with the same position rule as `--dry-run`:
it is accepted before the subcommand (`mysbx --verbose`), and `run`
accepts it again before its `--` (`mysbx run --verbose -- CMD`). Both
global flags may be combined and may appear in any order, but neither may
be repeated (a repeated flag is a typo, not an intensifier: usage error,
D8). After `--` the token is payload, verbatim, and never a flag (D4).

**What it shows.** The resolved repo root and sidecar path (and whether
the sidecar directory exists), all three configuration file paths with
whether each was loaded or absent (an absent file is an empty layer), the merged
backend, the network sense (`shared` / `denied`), every mount in
declaration order — the implicit repo bind first (config.md D13), then the
git metadata directories its `.git` file points at (config.md D13), then
the configured mounts with mode, source, in-sandbox destination and the
layer that contributed it — the forwarded host variables and the `[env]`
variables, the effective `MYSBX_BWRAP` / `MYSBX_SHELL` / `MYSBX_TOOLS_PATH` /
`MYSBX_NIX_CONF` (the sanitized nix configuration, or `(none)`) /
`MYSBX_BINSH` (the sandbox's `/bin/sh`, or `(none)`) /
`MYSBX_CA_BUNDLE` (the pinned CA bundle the TLS env variables point
at, or `(none)`) values after
their fallbacks, the payload, and whether the run will exec or stop at
the argv. (`MYSBX_GUI_SHELL`, the POSIX shell of `gui`'s
closing-message wrapper, is not part of a RUN — it belongs to D15 and
is not reported here.) The effective display channel (config.md D18) is
shown too:
`off`, or `waypipe` with the host-side socket path, the guest display
name and the guest binary — or the refusal note when nothing is pinned.

The report cannot say *how* the repo was resolved (sidecar ancestor / git
root / cwd): `repo::resolve` does not return that, and restructuring it
just for a report line is not worth it. It shows the resolved paths
instead.

**Where it goes: stdout, `## `-prefixed, before everything else.** Not
stderr: this is operator-facing information about a run, not an error, and
stderr belongs to the `mysbx: ` failures (D8/D9) and to the payload. The
`## ` prefix is what makes this safe next to the unprefixed `--dry-run`
argv block: with `--verbose --dry-run` the report comes first and the argv
follows, so `mysbx --verbose --dry-run | grep -v '^## '` is byte-identical
to a plain `mysbx --dry-run`. Tests pin that. The report is also printed
before `exec` in a real run, so the operator sees the configuration even
when the payload takes over the terminal — and before the WAIT of a
`--result` run (D17), whose `mode:` line says "waiting for the payload,
the outcome is recorded in result.json" instead of "executing", so the
report never claims a handoff mode the run does not use.

**What is hidden: nothing.** In particular, `[env]` values are printed
verbatim rather than redacted. `--dry-run` already prints them as
`--setenv KEY VALUE`, and anyone who can run `mysbx --verbose` can read
both config files — redaction would buy no secrecy while making the report
lie about the run. The help text says out loud that the values may be
secrets, so nobody pastes a verbose report into a bug tracker unaware.

### D11: the multiplexer session replaces the interactive payload only

With `multiplexer = "tmux" | "workmux" | "herdr" | "aoe" | "orca"` in a
configuration layer (config.md D17 — the generalization of the boolean
`workmux` of D16), the **bare form** does not start a shell: its
payload is the entry pinned for that value
(`MYSBX_MUX_ENTRY_<VALUE>`), a script from mysbx's own closure that
starts the multiplexer on sandbox-internal state and attaches to it.
Everything else about the run is unchanged — same base, same mounts,
same `--chdir`; the payload line of the argv is the only difference,
plus the `TMUX_TMPDIR` variable that names the private socket
directory. `multiplexer = "none"` (and an omitted key) is the plain
interactive shell.

**`run -- CMD` is untouched, deliberately.** A one-shot command that
was wrapped in a multiplexer would write its output into a pane nobody
attaches to, and its exit code would become the multiplexer's, not the
payload's (D8). So the `run` argv is *byte-identical* to the
`multiplexer = "none"` one — no payload swap, no `TMUX_TMPDIR`, and
none of the socket guards (they guard a session this run does not
start). Tests pin the byte identity in both directions, for every
value.

**A missing pin is a refused run, not a silent shell.** A value whose
entry this build did not pin (an unwrapped build, a host that does not
install that multiplexer) exits `70` with a `mysbx: ` message naming the
value and the missing variable. Falling back to a bare shell would be
discovered only after the work happened outside the session it was
supposed to happen in. It is refused while the argv is built, so
`--dry-run` refuses it too — the failure is a configuration error, not
an exec failure inside the sandbox.

`--dry-run` stays side-effect-free with a multiplexer as with
everything else: it prints the entry as the payload and creates no
socket directory — the entry itself is what creates it, inside the
sandbox. `--verbose` reports the selected multiplexer, the socket path
and the entry, so the isolation claim of config.md D17 is checkable
against the argv.

### D12: `mysbx edit` opens the sidecar config in `$EDITOR`

`mysbx edit` opens `<repo>.mysbx/config.toml` in the editor named by
`$EDITOR` (or `$VISUAL`, when `EDITOR` is unset or empty) and takes no
arguments. It creates the file first when it is missing — the same
commented template `init` writes, without the git-dir approvals
(D12/config.md D13) —
so the operator always edits a documented file instead of writing one
from memory.

**Why the sidecar and not the user config.** The sidecar is the file a
person is expected to edit by hand: it is the per-repo policy, it lives
outside the repo (config.md D2) and the sandbox cannot write it. The
host-wide user config is generated on myconfig hosts — a symlink into
the immutable `/nix/store` — so an editor pointed at it either fails or
replaces the symlink and silently detaches the layer from Home Manager.
Editing that layer means editing `myconfig.ai.dev.mysbx.config` and
rebuilding. A `--user` flag would have to know the difference between
those two worlds; the verb stays about the file mysbx itself owns.

`edit` is, next to `init`, the second command that may create the
sidecar config — deliberately: writing that file is its whole purpose,
and it is an explicit command (D13). It approves no git dirs, unlike
`init` on a fresh config (config.md D13).

**No editor guess.** With neither variable set the command fails
(exit `70`, `mysbx: ` message naming both). Falling back to `vi` would
open an editor the operator did not choose on a policy file, with no
hint that the variable is unset.

**The value is split on whitespace, not shell-evaluated.**
`EDITOR="code --wait"` and `EDITOR="nvim -u NONE"` work; quoting and
shell metacharacters do not. Running the value through a shell would
make `$EDITOR` a code-execution surface of every `mysbx edit` — the
same reason configuration carries no hooks (config.md D4). A value that
needs more than an argument list can be a wrapper script.

The editor is `exec`d, so it owns the terminal and its exit code
propagates unchanged (D8). It is resolved *before* the sidecar is
created: a run that cannot edit must not leave a sidecar behind as its
only effect. The global flags are not valid with `edit` (there is
nothing to dry-run and no run to report on).

### D13: Initialization is explicit — a run never creates the sidecar

Supersedes the second half of D2. A sandbox run — bare `mysbx`,
`mysbx run -- CMD`, with or without `--dry-run` — requires the sidecar
config `<repo>.mysbx/config.toml` to exist already. When it does not,
the run fails (exit `70`, D8) with a `mysbx: ` message naming the
missing path and the command that creates it:

```text
mysbx: this repository has no sandbox yet:
  /path/to/the/repo.mysbx/config.toml does not exist — run `mysbx init`
  in /path/to/the/repo to create it
```

`mysbx init` (D12/config.md D12) is unchanged and stays the way to
create it; `mysbx edit` creates it too, because writing that file is
what it is for. Both are explicit commands the operator typed for that
purpose.

**Why the implicit init went away.**

- *No silent writes from a command that reads like a read-only-ish
  one.* Bare `mysbx` is what a user types to look at a repository
  inside a sandbox. Creating a host directory and a policy file as a
  side effect of that is a surprise, and it happens in the place the
  user is least likely to be looking: **outside** the repository, next
  to it (config.md D2).
- *Discoverability of the sidecar.* An implicit init made the sidecar
  appear without ever being mentioned. Operators learned about
  `<repo>.mysbx/` when they noticed the sibling directory in `git
  status`' parent, or not at all. `mysbx init` printing `## created:`
  lines is the moment the concept is introduced — and the refusal
  names the path, so even the failure teaches the layout.
- *`--dry-run` honesty.* `--dry-run` promised side-effect-freeness, so
  it could not do the implicit init — which made the *dry* run
  configured differently from the real one it claimed to preview: a
  missing sidecar counted as an empty layer for the dry run and as a
  freshly created one for the real run. With explicit init both forms
  see the same layers, and `--dry-run` fails in exactly the cases
  the real run would. (This is a deliberate change of the earlier
  documented dry-run behaviour "missing sidecar = empty layer, never
  created": the user config alone no longer defines a run.)
- *One decision per file.* The sidecar config is policy. Policy that
  appears by itself is policy nobody chose — and the trust decisions
  it carries (git-dir approvals, config.md D13) were already refused to
  the implicit init for the same reason.

**What is required is the config FILE, not the directory.** A bare
`<repo>.mysbx/` (a leftover `state/` tree, a hand-made directory) is
not a policy; running with an empty layer instead would hide the fact
that nothing was configured. `lib.rs::require_initialized_sidecar` is
the single gate of both run forms.

**The one thing an interactive run does create is the worktrees
sibling.** A bare `mysbx` (the interactive form — not `run -- CMD`,
which is a one-shot, and not `--dry-run`, which is side-effect-free)
creates `<repo>__worktrees` when it is missing, before the argv is
built, so the rw bind for `workmux add` has a source (config.md D13).
It is the same class of exception as the session clone (workspace.md
D2): an interactive run is where the operator declared that they want to
work in this repo, and it creates exactly one directory, at a derived
path, reported as `## created:`. A clone run creates its own directory
in the sidecar instead (workspace.md D3a) and never touches the host's;
a symlink or a stray file at the sibling path is a refused run naming
the path.

**Ordering.** The repo guard (mvp-2: `$HOME`, a directory containing
`$HOME`, `/`) runs *before* this check, so a run inside the home
directory is still diagnosed as the home exposure it is and never
invites the operator to `mysbx init` a tree that must not be bound at
all.

### D14: `--multiplexer <mux>` overrides the configured multiplexer for one run

The bare form accepts `--multiplexer <mux>` with the same position rule
as the other global flags (D10: before the verb; here there is no verb —
the flag belongs to the bare form alone). The value is the same closed
enum as the config key (D17): `tmux` | `workmux` | `herdr` | `aoe` |
`orca` | `none`. It wins over the merged `multiplexer` of the three
layers for THIS invocation only, per the precedence of D6 (flags >
sidecar > in-repo > user > defaults) — nothing is written, and the
next `mysbx` runs whatever the configuration says again.

Every value is also accepted as its own flag (bd myconfig-6tt):
`--tmux`, `--workmux`, `--herdr`, `--aoe`, `--orca` and `--none` are
PURE ALIASES of `--multiplexer <that value>` — parsed into the same
field, accepted nowhere the long form is not, refused with the same
usage errors. One invocation selects at most one value: two shorthands,
or a shorthand and the long form, are a usage error naming both
spellings (D5 — a repeated flag is a typo, not an intensifier), never
a silently last-wins.

**Why a flag at all.** The multiplexer of a host is a declarative
default (the module option generates the user layer); the exception is
an operator decision — "this one run wants herdr instead of the
configured workmux", or "this one run wants a bare shell" — and an
exception that must not edit a file to happen. Editing the sidecar to
flip one run would leave the repo's *policy* changed for every later
run, and editing the user layer would change every *repo* of the host.

**`none` is a real value.** `--multiplexer none` forces the plain
interactive shell on a host that configured a session — the payload
swap is skipped entirely, no `TMUX_TMPDIR`, none of the socket guards.

**The same refusal, not a weaker one.** A value this build pinned no
entry for is refused exactly like a config layer selecting it (D11/D17):
exit `70` with the `mysbx: ` message naming the value and the missing
variable — never a silent plain shell. `orca` on a non-`bubblewrap`
backend is refused the same way (D17's backend rule, bd myconfig-2m8):
the flag grants no exception a configuration would not have. The flag
grants no access a
configuration would not have: it selects a payload from mysbx's own
closure either way.

**No verb accepts it.** `run -- CMD` never starts a session (D11), so
`--multiplexer` is a usage error there — accept-and-ignore would let an
operator believe the one-shot ran inside a session it did not. `init`,
`edit`, `version` and `help` reject it with the same words. A repeated
flag, a missing value or an unknown spelling is a usage error (`2`,
D5/D8), and the error names the accepted set.

### D15: `mysbx gui` opens a terminal window with an interactive run in it

`mysbx gui ARG...` starts the terminal emulator (alacritty, pinned by the
Nix wrapper as `MYSBX_TERMINAL` from `myconfig.ai.dev.mysbx.terminal.package`)
with `--working-directory` on the current directory, `--hold` (so the
window stays open after the inner mysbx exits and its log remains
readable) and `--command` on a shell that runs
this same `mysbx` — by absolute path, `current_exe`, never a PATH lookup —
with the whole argument tail passed through verbatim. `mysbx gui ARG1
ARG2` therefore becomes `mysbx ARG1 ARG2` in the window, followed by one
last line.

**A finished run says so.** The window's command is
`$MYSBX_SHELL -c SCRIPT MYSBX ARG...`, and `SCRIPT` runs the inner mysbx,
captures its status, prints either
`mysbx: finished successfully — this window can be closed` or
`mysbx: finished with status N — this window can be closed`, and exits
with `N`. Without that line a held window is silent after the sandbox is
gone, and an operator cannot tell a completed run from a hung one; a
window that shows no such line still has a live process in it. The exit
status handed to the terminal stays the run's — the message is
additive. The shell is the wrapper's `MYSBX_GUI_SHELL` pin (the `sh` of
the mysbx closure), an `sh` PATH lookup only for the unwrapped crate.
It is deliberately a SEPARATE pin from `MYSBX_SHELL`: that one names the
sandbox PAYLOAD shell, which on myconfig hosts is fish, and fish cannot
run the POSIX script at all (`status=$?` is a syntax error there).
Sharing the pin made `mysbx gui …` fail before the window even opened —
with `fish: Unsupported use of '='` — on exactly the hosts the payload
pin exists for.

**`gui` is not a run.** Nothing of the sandbox pipeline happens in the
outer invocation: no repo resolution, no sidecar guard, no merge, no
backend check. The inner `mysbx` is the run — it reports its own errors
(`no sandbox yet, run mysbx init`, a refused multiplexer) in the window
it opens, which is where an operator wants them. Consequence: `gui` also
works in a repo that has no sidecar, and creates nothing (D13 holds for
the outer form; the inner run is what a D13 refusal would hit).

**The tail is never parsed.** Everything after the verb is the inner
invocation's command line (the same rule `--` gives `run`, D4) — flags
the inner `mysbx` understands (`mysbx gui --multiplexer herdr`),
subcommands (`mysbx gui run -- ls`), anything. Only the inner process
parses it, so only it can reject it.

**`mysbx gui tui` needs nothing of its own** ([tui.md](./tui.md),
resolved question 4): the session picker is a verb of the inner
invocation, and the tail passes through verbatim, so the window
renders the picker like any inner run — no window title, no size
adaptation, nothing about `gui` knows the verb. It is recorded in the
design note as working by construction, not polished; improving it is
a later change.

**No global flag before the verb.** The argv the outer invocation builds
is the terminal's, not the sandbox's: `--dry-run` before `gui` has
nothing to print, `--verbose` no run to report on, and `--multiplexer`
would be a flag the dispatcher parsed half of (D14). All three are usage
errors (`2`) — after the verb they belong to the inner run and pass
through.

**The terminal is pinned, not looked up.** `MYSBX_TERMINAL` is an
absolute store path under Nix (the same wrapper idiom as `MYSBX_BWRAP`);
the `alacritty` fallback serves a plain `cargo run`, like `bwrap` does.
`--working-directory`, `--hold` and `--command` are alacritty's own options — the
one place the crate knowingly names another program's command line. A
terminal that cannot be started is a runtime failure (`1`) naming it.

**The outer invocation does not stay around.** `mysbx gui` detaches
itself: it forks, the half that started the window becomes a session
leader (`setsid`, so it holds no controlling terminal), ignores `SIGHUP`
(so closing the terminal the command was typed in does not take the
window with it), points its stdin/stdout/stderr at `/dev/null` and waits
for the terminal — the exact lifetime and insulation `mysbx gui &
disown` gives, without the operator having to type it. The parent
returns as soon as the window was started, so the shell prompt comes
back immediately. Exactly one failure stays synchronous: a terminal
that cannot be started at all is a runtime failure (`1`) naming it.
One that starts and fails afterwards (no Wayland socket, say) is
silent — nobody waits for its status, the same as the `& disown`
form.

### D16: `--ro <path>` / `--rw <path>` grant one host path for one run

`mysbx --ro <path>... --rw <path>...` (and the same flags after `run`)
binds each named host path into THIS run's sandbox — `--ro` read-only,
`--rw` read-write — at its own canonicalized host path, on top of every
configured mount. The flags are the interactive answer to "the sandbox
needs one more directory": no `mysbx edit`, no config file round trip,
no commit, and nothing persists — the next `mysbx` starts from the
configuration alone.

**Repeatable, run-scoped, position-typed.** Both flags take a value and
may be given any number of times, before the verb (the bare form) and
after it for `run`. `task` accepts `--ro` in either position and uses
`--dir` instead of `--rw` ([task.md](./task.md) T2). Other verbs reject
these flags. `gui` passes its tail verbatim (D15), so `mysbx gui --ro /data`
reaches the inner run. A missing value is a usage error (`2`); an empty
string or a lone `~` is refused at parse time for the same reason.

**One value, three spellings, resolved eagerly.** Each value gets the
exact D8 treatment a `[[mounts]]` path gets: `~/…` expands against
`$HOME`, a relative path resolves against the **cwd** (a config file
resolves against its own directory; the command line's "own directory"
is the one it was typed in), and the result is canonicalized on the
spot. A path that does not exist is a runtime failure (`1`) naming the
flag and the spelling — the run that named it is the honest diagnosis,
and bwrap would refuse it later anyway. The one exception is a task's
`--dir` ([task.md](./task.md) T2): it names the output directory the
run creates on demand, so the longest existing ancestor is
canonicalized and the missing remainder is carried literally, created
only after every refusal is checked.

**The guards a config entry answers to apply unchanged.** The addition
is a `Mount` appended to the merged list, so the argv builder's own
checks fire for it: the protected-dest table (`/tmp`, `/run`,
`/nix/store`, ...), the writable-tree symlink-redirect refusal, the
policy-file-writable refusal (an `--rw` of a directory that covers a
trusted policy file steers the next run, exactly like a config entry
would), and the home-exposure refusal (review-3 item 4): no flag may
re-expose the host home, Equal or Contains.

**Applied last, grouped, `--rw` wins a tie.** The additions are appended
AFTER every configured mount, every `--ro` addition before every `--rw`
one, the values of each flag in the order they were given. Mount order
is argv order and a later bind wins, so the flags apply on top of
everything — the same precedence D6 gives every flag (flags > sidecar >
user > defaults) — and `--rw` beats `--ro` for the same path no matter
the typing order, the one predictable rule.

**The report says so.** The mounts of the command line are attributed
`[command line]` in the `--verbose` report (D10), a provenance distinct
from both config layers, so the report never claims a grant came from a
file the operator never edited.

### D17: `run --result -- CMD` records a machine-readable outcome

A one-shot run can be asked to *wait* instead of exec: `mysbx run
--result [--timeout <seconds>] -- CMD...` spawns the backend as a
child, waits for its outcome — bounded by the budget when given —
writes that outcome to `<repo>.mysbx/result.json` and exits by the
interpreted contract of D8 (`0` completed, `1` failed, `124`
timed out, `130`/`143` cancelled, `70` infrastructure error) instead
of passing the payload's own code through. Both flags follow the one
position rule of D10/D16. For `run`, `--timeout` requires `--result`
because a plain run replaces mysbx with the backend. For `task`, the
supervisor always waits and enforces `--timeout` without `--result`.

**Why a file in the sidecar and not JSON on stdout.** stdout is the
payload's (D9): a driver capturing the run's stdout must find exactly
what the payload printed — interleaving a result object into it would
either corrupt the payload's output contract or force the payload's
own stdout into the file with it. The sidecar is also the one place
the payload cannot write (config.md D7): a `result.json` found there
is a result mysbx wrote, which is what makes the file trustworthy
enough to drive automation. The pointer to it goes to stderr
(`mysbx: result: <path>`), where the `mysbx: ` diagnostics live.

**The file.** One `result.json` per repository, atomically REPLACED
by each waited run — the sidecar does not grow without bound and the
file always names the LATEST run; a driver wanting history copies it
after each run. A session run (workspace.md D5) writes
`<repo>.mysbx/clones/<name>.json` instead — one file per session, so
parallel sessions cannot overwrite each other's outcomes; the live
`result.json` is untouched by a session run. Fields: `version` (schema number, `1`), `state`
(`completed`/`failed`/`timed-out`/`cancelled`/`infrastructure-error`),
`exitCode` (the run's own status — always the state's code, the two
cannot disagree), `repo`, `sidecar`, `payload` (the command vector),
`startedAt`/`finishedAt` (ISO-8601 UTC), `durationMs`, and per state:
`payloadExitCode` (or `payloadSignal`, `SIG…` — never both) for a run
that ended on its own, `timeoutSec` when a budget was given,
`cancelledBy` (`SIGINT`/`SIGTERM`) for a cancellation, `error` for an
infrastructure failure. A killed run records NO payload fate: its
outcome is mysbx's kill, not the payload's own.

**Cancellation and timeout are mysbx's own answers, not the
payload's.** SIGINT/SIGTERM to a waiting mysbx kill the whole process
group (the backend and everything it spawned inside the sandbox),
the run is recorded as `cancelled` with the signal named, and the
exit code is the shell's `128 + signum`. The `--timeout` budget does
the same through `alarm(2)`, recorded as `timed-out`. Anything a
plain run does NOT record (a Ctrl-C mid-exec simply kills it) stays
unrecorded in a `--result` run too, for any signal other than
SIGINT/SIGTERM/SIGALRM.

**Earlier refusals write no file.** A run that fails BEFORE the
backend starts — no sidecar, a broken config, an argv that cannot be
laid out — writes nothing: there was no run to record, and the
`mysbx: ` diagnosis on stderr (with exit `70`) is the outcome. Only
a failure of the exec/wait boundary itself is recorded, as
`infrastructure-error` — the run happened, it failed at the edge, and
the driver polling the file learns of it there.

### D18: `--backend <name>` overrides the configured backend for one run

`task` accepts only `--backend bubblewrap` and selects it by default.
The bare form and `run` accept `--backend <name>`, before the verb and
after it for `run` — the same one position rule every run-scoped flag
follows (D10/D14/D16/D17). The value is the same closed set the
pipeline enforces on the configuration: `bubblewrap` | `podman-gvisor` |
`nono` | `podman-krun` | `krun` | `microvm-qemu`.
It wins over the merged `backend` of the three layers for THIS
invocation only, per the precedence of D6 (flags > sidecar > in-repo
> user > defaults, with the CLI as the outermost layer of config.md
D1) — nothing is written, and the next `mysbx` runs the configured
backend again.

Every value is also accepted as its own flag (bd myconfig-6tt):
`--bubblewrap`, `--podman-gvisor`, `--nono`, `--podman-krun`,
`--krun` and `--microvm-qemu` are PURE ALIASES of `--backend <that value>` — the same
positions, the same refusals, the same provenance tag in the D10
report (`[--backend]`, whichever spelling selected it). One
invocation selects at most one value across both spellings and both
positions: a conflict is a usage error naming both spellings (D5),
never a silently last-wins.

**Why a flag at all.** The backend of a host is a declarative default
(the generated user layer names it, config.md D7); testing a second
backend on a host still on the first one — the rollout window of
`podman-gvisor` — would otherwise mean editing a policy file per
invocation. Editing the sidecar to flip one run would leave the
repo's policy changed for every later run; editing the user layer
would change every repo of the host. Like `--multiplexer` (D14), the
flag is the per-invocation answer.

**No validation at parse time, no silent fallback either.** The value
is DELIBERATELY not checked against the accepted set in the parser:
the pipeline's backend check (D7: the backend is explicit, never
auto-detected) already owns the set and refuses an unknown name with
exit `70`, listing the valid values — the command line was fine, the
backend it names does not exist, so this is an infrastructure
refusal, not a usage error (`2`). The pipeline refusal is shared by
both sources: a config layer naming an unknown backend and
`--backend qemu` fail with the same shape, and the flag's message
adds `(from --backend)` so the operator knows which layer to fix.
Nothing falls back silently, whichever way an unknown value arrives.
A missing value, a repeated flag or the flag on a verb with no run —
`init`, `edit`, `version`, `help`, `podman-load-image` — is a usage
error (`2`, D8), the same "is not valid with ``<verb>``" refusal the
other run-scoped flags get. `gui` passes its tail verbatim (D15), so
`mysbx gui --backend podman-gvisor` reaches the inner run.

**The report attributes the source.** The `backend:` line of the
`--verbose` report (D10) carries a `[--backend]` tag when the flag —
not a config layer — selected the backend, the same provenance rule
the mounts already follow (D16's `[command line]`): the report never
claims a decision came from a file the operator never opened.

### D19: `mysbx status` prints the one-command overview

`mysbx status` is the host-side overview of a repo's mysbx setup —
the answer to "what would a run here do, and what already exists?"
without running one command per question. Like the handoff verbs it
starts no sandbox; the repo is the one the cwd resolves to (D1).
Everything it prints goes to stdout with the `## ` prefix (D9) —
it is a result, not a diagnostic — and it always exits `0` for a
successfully reported state: **a not-inited repo is a state, not a
failure** (the run refusal of D13 is the failure; status is the
command that shows it coming). Exit `2` for a wrong command line
and `70` only when the repo cannot be resolved or a USER or SIDECAR
configuration file cannot be parsed — a broken IN-REPO config does
not silence the overview: it is excluded from the merge and marked
in its acceptance line (config.md D38).

**What it shows**, in order:

1. **repo + sidecar**: the resolved repo root, the sidecar path
   `<repo>.mysbx`, and the init state — `inited`, or `not inited
   (run: mysbx init)` (D13: the config FILE is what a run requires;
   a sidecar directory without one is named as such).
2. **the effective configuration** after merging the layers
   (user + in-repo + sidecar — the in-repo layer read-only, no gate
   and no record write, config.md D38): the in-repo config's
   acceptance state — absent / accepted / changed / not accepted /
   broken, computed fail-closed, the state a run's gate would decide
   about this exact file — its own `repo config:` line, rendered
   ahead of the backend line; the backend a run would get — with the
   layer that contributed it, `[sidecar config]`, `[repo config]` or
   `[user config]`, since the merge's precedence (sidecar over repo
   over user, D6) makes the attribution exact — or an explicit
   `(none …)` line naming the refusal a run would meet; the
   multiplexer (including `none`); the network sense
   (`shared` / `denied`). When the sidecar is not inited, the
   sidecar layer is empty (an absent file loads as one), so the
   same lines answer from the user layer alone, preceded by a
   line saying the sidecar is not inited and a run would be
   refused (D13).
3. **sessions**: the SAME one-line-per-entry lines `mysbx session
   list` prints (name, branch, ahead-count, debris marking — its
   stdout is the contract), indented under a `sessions:` heading,
   or a short `sessions: none` line when the registry is empty.
4. **worktrees**: the SAME lines `mysbx worktree list` prints,
   indented under a `worktrees:` heading, or a short `worktrees:
   none` line.
5. **detached runs** (detach.md B9): the read-only listing of the
   runtime-root registry — one line per entry with the workspace
   (`live` or the session name), the state (`running`, `lost`, or
   the finished state with its exit code — `exited(N)`, `failed(N)`,
   `cancelled`), the backend, the multiplexer and the start time
   (ISO-8601 UTC) — or a short `detached: none` line when the
   registry is unset or empty. The section is **read-only**: status
   never takes a lock, writes or removes a record.
6. **the gvisor image pin**, when this build carries one
   (`MYSBX_PODMAN_IMAGE` of the wrapper) — the trivial tail: the
   pin is what a `podman-gvisor` run would consume.

**Reuse, not duplication.** The session and worktree rows come from
the list verbs' own line-producing functions
(`sessionverbs::list_lines`, `worktreeverbs::list_lines` — the same
functions `session list` / `worktree list` print), so the overview
cannot drift from the verbs it summarizes.

**Flag behavior.** The verb takes no nested verbs: a stray argument
is a usage error (`2`) naming the bare shape `mysbx status`.
`--verbose` is refused (the handoff-verb precedent: it reports a
RUN's configuration, and status starts no run). `--dry-run` is
**accepted and behaves as a plain print** — the verb has no side
effects to preview, and refusing it would suggest one exists; the
list verbs set the same precedent. The run-scoped flags
(`--backend`, `--multiplexer`, `--session`, `--ro`, `--rw`,
`--result`, `--timeout`) are refused by the dispatcher's shared
rejection arm, which lists `status` among its verbs.

### D20: `mysbx doctor` checks that the backend can start

These are prerequisite and limited startup probes, not a policy or
lifecycle certification. A green result does not establish that the
payload's exact mounts, resources, allowlist, scratch or endpoint access
work. The direct VM probes do not boot a VM.

`mysbx doctor [BACKEND...]` is the host health check. `status` (D19)
lists the configuration; `doctor` probes it. It checks the configured
backend (the merged `backend` of the layers of the repo the cwd
resolves to, or of the user layer alone outside a repo), or each
BACKEND named on the command line. The positional list lets an
operator check a backend before configuring it.

**Host section.** Before any backend's checks, the `mysbx doctor`
header carries two `WARN`-grade checks for the detached-run
prerequisites (detach.md B9): the `MYSBX_DTACH` pin resolves to an
executable, and `$XDG_RUNTIME_DIR` is set, absolute, owned by the
current user and `0700`. Both are `WARN`, not `FAIL` — they disable
`--detach`, `--detachable` and `attach` alone, not runs; a host that
never uses detached runs may have neither.

**Checks per backend** (`src/doctor.rs`):

| Backend | Checks |
| --- | --- |
| `bubblewrap` | the `MYSBX_BWRAP` and `MYSBX_SHELL` pins are executable, `user.max_user_namespaces` (warning only), a throwaway `bwrap --unshare-all [--share-net] … -- <shell> -c 'exit 0'` (`--share-net` when the run shares the network), the model endpoint by a host-side TCP connect (the sandbox shares the host network), and the `network = "proxy-only"` egress channel (config.md D20): the `MYSBX_EGRESS_SOCKET_NAME`/`_PORT`/`_RELAY`/`_ETC` pins exist, the REQUIRED `MYSBX_EGRESS_BROKER` pin names an executable (with its own Landlock-ABI line), and the channel is probed with a `GET /v1/models` through a short-lived per-run broker (the probe SKIPped when a dependency failed) |
| `nono` | the bubblewrap checks (including the `network = "proxy-only"` egress channel, bd myconfig-vpi9.1), the `MYSBX_NONO` pin, the `MYSBX_NONO_PROFILE` file (when it is a path), the kernel Landlock ABI |
| `podman-gvisor` | the `MYSBX_PODMAN` binary, runsc registered with podman (`podman --runtime=runsc info`), the `MYSBX_PODMAN_IMAGE` image in the store and its ID against `MYSBX_PODMAN_IMAGE_ID`, a throwaway `podman run --rm --pull=never --network none` with the run's runtime, runtime flags and cgroup manager, the model endpoint by `curl` inside a container on the run's network (`MYSBX_PODMAN_PASTA_SPEC`) |
| `podman-krun` | the podman checks with the `MYSBX_KRUN_RUNTIME` pin, or `crun` on PATH (executable, `--version` lists `+LIBKRUN`), `/dev/kvm` rw access (`kvm_available`), and the probes with the krun annotation and `--group-add=keep-groups` |
| `krun` | KVM access, launcher and rootfs pins/shape, optional store-disk file, and a non-booting launcher argument-parser probe |
| `microvm-qemu` | the direct VM prerequisite checks plus the independent kernel-file pin; the launcher self-probe does not boot QEMU |

Nono's startup probe is the bubblewrap probe, not a payload under the
selected nono policy. Its endpoint TCP probe runs on the host, outside
the allowlist. Podman's throwaway containers do not reproduce the run's
full mount/state/resource configuration. Successful probes therefore
have narrower scope than a successful configured workload.

**Output.** Stdout, `== section ==` headers, one line per check:
`OK`, `WARN`, `FAIL` or `SKIP`, the check name, the detail and, for `WARN` and
`FAIL`, a remediation hint. The last line counts problems and
warnings. A `FAIL` means the backend cannot start (a missing binary,
a failed probe, an absent image, no `/dev/kvm` access). A `WARN` does
not stop a run (a stale image, an unreachable model endpoint). A
component the host does not have on purpose — no endpoint configured,
the network denied, a backend that is not configured — is an `OK`
line that says "not applicable", never a `FAIL`. A probe that depends
on a failed check is not run; its `SKIP` line names the failed checks
and is not counted. A `podman image inspect` error other than an
unknown image is reported as it is, without the load-image hint.

**Timeouts.** Every probe command is killed after 30 s and reported
as timed out; the endpoint's host name resolution is bounded to 5 s.
The in-container `curl` keeps its own `--max-time 5`.

**Where it runs.** Outside a repo (the home directory, `/`) the user
layer alone is checked, as an `OK` line. Where a run is refused
(inside a session clone, a forbidden git dir, a repo containing the
home) the user layer is checked too, but the configuration line is a
`WARN` naming the refusal.

**Exit codes.** `0` without a `FAIL`, `1` with at least one, `2` for a
wrong command line (an unknown BACKEND), `70` when the configuration
cannot be loaded. `1` follows `podman-load-image --test`: the verb
reports a verdict, it is not a payload.

**Flags.** Every global flag is refused: the probes start containers,
so `--dry-run` cannot promise no side effects, and `--verbose` has no
run to report on. `--backend` is refused like on every non-run verb;
the positional BACKEND list is the doctor's own selection.

**Pure probe argv.** The probe argv builders (`bwrap_probe_argv`,
`startup_probe_argv`, `endpoint_probe_argv`, `runtime_info_argv`,
`image_id_argv`) are pure, and the tests assert their exact output
against stubbed `bwrap`/`podman` binaries. The podman runtime
settings (`podman_runtime`) mirror the ones `sandbox` in `lib.rs`
computes for a run.

### D21: Detached runs

`mysbx --detach`, `mysbx --detachable` and `mysbx attach` run the bare
form in the background under a host-side `dtach` and reattach to it.
The decisions live in [detach.md](./detach.md) (B1–B10). Current code
accepts these modes on bubblewrap, nono, direct krun and microvm-qemu,
and refuses both modes on both Podman backends. Unique per-run Podman
names already exist; they do not lift that refusal. The registry,
`status`, `session destroy` guard and `doctor` prerequisites are
implemented. The required live parallel-run matrix is still
[unrecorded](../detach-validation-log.md), so CLI acceptance is not
live lifecycle validation.

### D22: `mysbx-once` — one run, no persistent per-repo setup

`mysbx-once` is the SAME binary as `mysbx` under a second name (a
second wrapped program beside it, carrying the identical `MYSBX_*`
pins plus the `MYSBX_ONCE=1` marker; argv[0] cannot carry the
dispatch through a makeBinaryWrapper chain). It starts `mysbx
$ARGS` for the repo the cwd resolves to — resolution is unchanged
(D1) — but neither reads nor writes the host's `<repo>.mysbx/` and
`<repo>__worktrees`: both are created in a private temporary
directory for one run and removed when it ends.

**Superseded (the bare form).** The once bare form — `mysbx-once`
with no arguments — used to dispatch straight into `RunMode::Once`,
the interactive shell. It launches the session picker instead
([tui.md](./tui.md) T8): seeded from the user layer alone (the
sidecar layer is empty by construction), Enter dispatches into
`RunMode::Once`, Esc or `q` exits `0` before any temp root exists.
The spelled verb `mysbx-once tui` behaves the same — the once gate
allows it — and everything else here (the temp root, the lifecycle,
the refusal surface) is unchanged; the picker fills `Flags`, the
once pipeline owns the rest.

**This is D13's one explicit exception, and it keeps D13's
intent**: nothing persistent is created on the host. The sidecar
LAYER is empty (built-in defaults + user config + flags); an
existing host `<repo>.mysbx/config.toml` is ignored, not loaded —
and so is the in-repo `<repo>/.mysbx/config.toml`: once-mode runs
no acceptance gate and reads no repo layer (config.md D38), and
`--accept-repo-config` is refused (D36).
The worktrees sibling a D13 interactive run creates is redirected
the same way — the run binds its temp directory at the host
sibling's PATH inside the sandbox (the clone-run dest precedent of
workspace.md D3a), so `workmux add` / `git worktree add` work and
the host path is never touched.

**Temp root.** `$XDG_RUNTIME_DIR/mysbx-once/<pid>` (fallback
`${TMPDIR:-/tmp}/mysbx-once/<pid>`), mode 0700, one root per
process: `sidecar/` (an EMPTY `config.toml` — an empty policy
layer, the exact state `mysbx init` leaves in a repo without
policy), `state/` (the state-dirs and the per-run ssh keypair), and
`worktrees/`. The VM backends' per-run scratch/state land there
too — on tmpfs that is a RAM consideration, not worked around.

**Lifecycle.** mysbx-once stays the PARENT — no `exec` (D8's
passthrough is emulated: the exit code is the payload's own,
`128 + signum` for a cancellation). The backend runs in its OWN
process group — a cancellation (SIGINT/SIGTERM/SIGHUP, including a
closed terminal's HUP) is caught by mysbx-once and forwarded to
that RUN's group only, never to the group mysbx-once itself
inherited from its caller; after the payload, the teardown runs:

1. the data-loss guard — every linked worktree under the temp
   `worktrees/` (at every depth, `git status --porcelain
   --untracked-files=all`, failing closed) is probed; one with
   uncommitted changes keeps the whole temp root (named on stdout,
   `## mysbx-once: kept <path>`). Commits are safe — a worktree
   branch lives in the host repo's git dir — but the working tree
   is only here; a KEPT worktree's admin backlink is repaired to
   its real host path (`git worktree repair`), so the operator's
   own `git worktree prune` keeps finding it;
2. removal of the temp root, then THIS run's worktree
   registrations — surgically, one per worktree the run created,
   each only when its backlink names a path of this run. Never a
   repo-global `git worktree prune`: a once registration's backlink
   names the sandbox-only `<repo>__worktrees` spelling, so a global
   prune would also delete the registrations of a KEPT worktree and
   of a CONCURRENT once-run.

**Refused with exit `70` and a `mysbx-once:` message** (the forms
whose state the temp root cannot carry): `init`, `edit`, `status`, `task`,
the session and worktree noun groups — including the
`session fetch`/`merge`/`push`/`diff` handoff verbs — `attach`,
`ssh-pubkey`, `--session`, `--result`/`--timeout`,
`--detach`/`--detachable`. **Allowed**: the bare form — which
launches the session picker ([tui.md](./tui.md) T8) — `run --
CMD`, `tui` (the gate allows the verb), `gui` (the window's inner
invocation carries the marker),
`doctor` (it checks the user layer, reporting the sidecar as
ignored), `diagnose egress` (it reads the HOST sidecar, D29),
`version`/`help`, `--dry-run` — which creates nothing and
prints the argv with a placeholder temp path — `--multiplexer`,
`--backend`, `--agent`/`--no-agent`, `--ro`/`--rw`, `--verbose`.

**Ephemeral consequences, documented not worked around**: the
state-dirs do not persist; the sandbox ssh keypair is new for each
run; krun/podman-krun scratch/state live in the temp root and die
with it.

### D29: `mysbx diagnose egress` — the third D3 exception (bd myconfig-n8kv.1.4)

`mysbx diagnose egress [--run <pid>] [--json]` reads the per-run egress
broker's decision log back ([egress.md](./egress.md) E4). It is the third
noun group, and the reason nesting pays here is the one D3 names: the noun
carries the meaning. `egress` is not a target the verb acts on, it is WHICH
diagnosis is asked for — a later `diagnose <something-else>` (a policy
diff, a detach ledger) joins without growing the top-level verb list.

**Two sources, one report.** The surviving `<pid>/` directories, plus
the durable `egress/log.jsonl` grouped by pid — the sweep consolidates
each gone run's log there before reclaiming its directory (E7), so a
finished run stays readable; a pid that has both is reported from the
directory, the live record over the consolidated history.

**Read-only, and that is the contract.** No sandbox starts, no sidecar file
is written, no wrapper pin is required. It therefore works on exactly the
host state an operator brings to it: a broker that already exited, a
forwarder that is stopped, a run from three days ago whose process is long
gone. Exit `0` when there is nothing recorded (a line saying so) — the
`status` precedent (D19). Exit `2` on a bad command line. Exit `70` when
the working directory is not a repo (`resolve_cwd`, the same as every other
verb) or when the log directory exists but cannot be read.

**Flags:** `--run <pid>`, `--json`, `--verbose`, and `--dry-run` — the last
two accepted in either position and `--dry-run` a plain no-op print (there
is no side effect to preview).

**`--verbose` is accepted** (it widens the report to the trailing decision
lines), unlike `status`/`ssh-pubkey`, which refuse it: those verbs report a
fixed set of facts, while a decision log has a natural "more". Both
spellings work (`mysbx --verbose diagnose egress` and `mysbx diagnose
egress --verbose`) — the global parser stops at the verb, so the group
accepts the flag on either side, like `run`'s flags (D10).

**`--json`** prints one object per run, so a script (or an agent) can read
the counts without parsing the human lines. The shape is
`{"pid","log","channel","decisions","allow","unreachable","io","fatal"}`;
`channel` is the first `listen` line's reason, or `null`.

**In `mysbx-once` it is ALLOWED** (D22): it reads the HOST sidecar, which a
once run does not use, so it reports what the host recorded — the `doctor`
precedent, which is also allowed for the same reason.

### D30: `--sidecar <path>` overrides the sidecar directory for one invocation

The sidecar is DERIVED — always `<repo>.mysbx`, the sibling of the
resolved repository (repo.rs, config.md D13) — and this flag is the one
place an operator names a DIFFERENT directory for ONE invocation:
`mysbx --sidecar /elsewhere` and `mysbx run --sidecar /elsewhere --
CMD` run against `/elsewhere`'s configuration, state and clones while
the repository stays the one the cwd resolves to. The next run derives
the sidecar again; the flag writes nothing to the repository and there
is no TOML surface for it — the flag is the whole switch, the
`--session` precedent (D1's workspace model).

**Scope: the two sandbox forms.** Bare form and `run -- CMD` — the only
verbs with a run whose state root the sidecar IS. Every other verb
rejects the flag (the `--ro`/`--rw` scope, D16): `init`/`edit` still
create and edit the DERIVED sidecar (a custom location is a hand-written
`config.toml` today), `status`/`session`/the handoff verbs read the
derived one, and `attach`'s registry key is the workspace itself — the
repo and the session — not the sidecar's path. `diagnose` sits outside
the big refusal arm's verb list (its flags are its own, D29), so its
`--sidecar` refusal is its own explicit arm: a flag the group does not
know is refused there too, never silently dropped.

**Position and spelling: one rule, like every run-scoped flag.** Before
the verb and after it for `run` (D10/D16), never twice in one
invocation, in either position (D5). The value takes the same three
path spellings a `--ro`/`--rw` path accepts (D16/D8) — absolute,
`~/…` expanded against $HOME, or relative to the cwd — and must
EXIST: the run requires an initialized sidecar (D13), so a named
directory without its `config.toml` is refused with the same `mysbx
init` hint a missing derived sidecar gives, and a nonexistent path is a
canonicalize error naming it. The home-exposure refusal applies
unchanged (review-3 item 4): the sidecar may neither BE the home
directory nor contain it.

**Guards re-run, not assumed.** `resolve_cwd` ran its git-metadata
half of the guard with the DERIVED sidecar (review-2 item 1: a `.git`
pointer at the sidecar is refused in every direction, not approvable);
the override re-runs exactly that half against the NAMED directory
before anything reads it. Everything downstream — the config layer and
its parent chain (config.md D29), the state-dirs, the session clones,
`result.json`, the egress logs, the ssh keypair, the `## ` run report's
`sidecar:` line — follows `repo.sidecar` and needs no change of its
own.

**`mysbx-once` refuses it (D22):** the once run's sidecar is the temp
root by construction; a named host directory would be read by no one
and written by no one, and accept-and-ignore is the failure mode the
gate exists to prevent.

### D31: `--config <path>` replaces the sidecar layer's file for one invocation

The sidecar layer is DERIVED with the sidecar — always
`<repo>.mysbx/config.toml` (or `<named-sidecar>/config.toml` under
`--sidecar`, D30) — and this flag is the one place an operator reads
that second configuration layer from a DIFFERENT file for ONE
invocation: `mysbx --config /elsewhere.toml` and `mysbx run --config
/elsewhere.toml -- CMD` run against the named file's policy while
the sidecar DIRECTORY — the state-dirs, the session clones,
`result.json`, the egress logs, the ssh keypair, the run report's
`sidecar:` line — stays the derived or `--sidecar`-named one. The
named file IS the sidecar layer, with the sidecar layer's full
trust: its mounts bind without a covering user-config entry, its
`git-dirs` approve, its `state-dirs` persist, its `backend` wins the
D6 precedence — everything `config.toml` in the sidecar may decide,
from a file the operator chose instead. The next run derives the
file again; the flag writes nothing and there is no TOML surface
for it — the flag is the whole switch, the `--sidecar` precedent
(D30).

**The two overrides compose, never conflict.** `--sidecar` moves the
directory — everything under `repo.sidecar` follows it; `--config`
moves only the layer file. `--sidecar /s --config /c.toml` runs
against `/s`'s state and clones configured by `/c.toml` — the state
bind follows the named sidecar, the backend the named file. Neither
flag is a spelling of the other: `--sidecar` without `--config` reads
`<named-sidecar>/config.toml` as ever, `--config` without `--sidecar`
reads the named file against the derived sidecar's state.

**Scope: the two sandbox forms.** Bare form and `run -- CMD` — the
same scope as `--sidecar` (D30), for the same reason: every other
verb reads the sidecar config as a FILE among the state it reports
on (`status`) or the template it writes (`init`/`edit`), and a
one-file override of that is a different feature. The big refusal
arm names the flag like every run-scoped one; `diagnose` gets its
own explicit refusal (its flags are its own, D29).

**Position and spelling: one rule, like every run-scoped flag.**
Before the verb and after it for `run` (D10/D16), never twice in one
invocation, in either position (D5). The value takes the same three
path spellings a `--ro`/`--rw` path accepts (D16/D8) — absolute,
`~/…` expanded against $HOME, or relative to the cwd — and must
EXIST: a missing named file is a canonicalize error naming it, NOT
D13's `mysbx init` hint — the operator named the file, and the hint's
command would write a DIFFERENT one, the sidecar's own.

**Guards re-run, not assumed.** The home-exposure refusal applies as
to a `[[mounts]]` entry (review-3 item 4): the named file may
neither BE the home directory nor contain it. And the D3
containment refusal runs against the repo: the sandbox can write the
repo, so a named file INSIDE it would be content the sandbox
decided — the `parent` key's own rule (config.md D3/D29), applied to
the flag. The layer keeps its NAME — "sidecar" — in every error and
attribution: a parse error, a refused mount, a `git-dirs` violation
in the named file names the layer the operator overrode, and the
`## ` report's `sidecar config:` line names the file the run read.
D13 is not relaxed either: the override replaces the *policy*, not
the *state* — the sidecar directory (derived or named) must still
be initialized, and its `mysbx init` hint still names it.

**`mysbx-once` refuses it (D22):** the once run's config layer is the
temp root's own by construction; a named host file would be read by
no one and written by no one, and accept-and-ignore is the failure
mode the gate exists to prevent.

### D32: `--agent <kind>` selects the session's agent for one run

The interactive session's agent is runtime configuration
(config.md D32): the layers' `default-agent` names the kind, and
THIS flag overrides them for one invocation — the next run reads
the configuration again, the `--multiplexer`/`--backend` precedent
(D14/D18). Three spellings, one selection: the long form, a
`--<kind>` shorthand for every kind this build pinned
(`MYSBX_AGENT_NAMES`), and `--no-agent` to start the session
without one, overriding a resolved configuration key. Any two of
them in one invocation are a usage error naming both (D5) —
`--agent pi --pi` teaches the alias, not the flag soup.

**Validation split: grammar against the value, registry against
the build.** A value failing `[a-z][a-z0-9_-]{0,31}` is a usage
error (2) — the registry is not consulted, the grammar is cheap and
host-independent. A well-formed kind the pinned registry does not
carry is a refused run (70, D8) naming the carried set: the
`--<kind>` arms match `MYSBX_AGENT_NAMES`, so an unpinned
`--no-such-kind` is the unknown-command usage error (2) — the
honest answer, the spelling was never a flag of this build. The
registry file (`MYSBX_AGENTS_FILE`) carries the command and the
arguments; the flags never take a command (config.md D4).

The bare form and `task` accept agent selection. Tasks require a
headless agent and reject `--no-agent` ([task.md](./task.md) T3).
`run -- CMD` starts no agent and refuses every spelling.
For interactive sessions, resolution sits in step 3ab
— post-merge, pre-argv — so `--dry-run` names the agent a real run
would start, and the resolved agent reaches the entry scripts as
`MYSBX_AGENT_KIND`/`MYSBX_AGENT_COMMAND`/`MYSBX_AGENT_ARGC`/
`MYSBX_AGENT_ARG1..N` through every backend's env segment.

### D33: `mysbx watch egress` + the denial-response contract (bd myconfig-whpt)

Two halves of one workflow, shipped together: the broker's DENY path
answers instead of closing silently, and a fourth read-only noun
group shows the decisions live.

**The teaching denial.** A refused `CONNECT` gets a `403` whose
one-line plain-text body names the refused target and points at
the fix: the sidecar `config.toml`'s `allow-domains`/
`connect-ports` and `[[host-services]]` keys (`mysbx edit`), and
`mysbx diagnose egress` for the past decisions. The response goes
to the PAYLOAD — the party that needs teaching — and grants
nothing: the connection closes after it, and nothing the payload
reads changes policy (the broker stays per-run, user-owned,
Landlock-fenced, E1/E10). The same sentence rides the log's `deny`
`why` ([egress.md](./egress.md) E4's `why` vocabulary), and
`mysbx diagnose egress` renders it as the run's `guidance:` line
— one vocabulary, extracted verbatim, never re-worded, so the
live answer and the report cannot drift (since bd
myconfig-urlf: one line PER DENIAL — the hint names its own
target — and the marker that pairs the answer body with the
extraction is a single named constant, `diagnose::DENY_MARKER`).
The response is data,
never a dialog (the non-interactive doctrine): no approval prompt
lives in the channel, and the operator's edit is a separate act
between runs.

**`mysbx watch egress [--run <pid>] [--verbose] [--dry-run]`** —
the fourth noun group beside `diagnose` (the D3 exception list
grows by one), the `tail -f` of the broker's decision sources: the
live per-run `<pid>/decisions.jsonl` files plus the durable
`egress/log.jsonl` (E7), followed until interrupted, one line per
decision (`<ts> <pid> <event>  <why>`, the reader's line model —
diagnose's `parse_line`, so a truncated line is skipped, never
fatal). Each source is announced (`## watching <path>`): a live
run's own `decisions.jsonl` prints its EXISTING lines too (the
`listen` context, which every later decision of that run reads
against — a watcher that joins a moment late still sees it), while
the durable `log.jsonl` — the never-pruned history — is followed
from its END, the tail's own rule; history is `diagnose egress`'s
job. New runs join as their brokers start,
swept ones drop, and a pid filter (`--run`) narrows the per-run
sources (by directory — the launcher's pid, see the amendment
below) and the durable lines. Read-only, and that is the
contract: it creates nothing, starts no process beyond itself —
no daemon, no listener, no poll of the broker (E1's per-run rule
holds; the broker's own flush-per-line, E4, is what makes tailing
work) — so it works on the same host state `diagnose` does.
An interrupt ends it the way it ends `tail -f` — the signal's own
exit. `--verbose` prints the raw JSONL line
beside the pretty one; `--dry-run` is a plain no-op print (the
`status`/D29 precedent); `--verbose` is accepted in both
positions like on `diagnose` (D10's flag-position rule for the
group). In `mysbx-once` it is ALLOWED (D22): it reads the HOST
sidecar, the `doctor`/`diagnose` precedent.

**Backend scope:** both halves ride the broker, so they hold on
every brokered backend (bubblewrap, nono, podman-gvisor, krun,
microvm-qemu, microvm-ch); `podman-krun` has no broker lane by
design and neither half applies there.

**PR-119 amendments (bd myconfig-z5we).** The `--run` filter
names the LAUNCHER's pid — the run directory's name, `diagnose`'s
key — while a decision line's `pid` field is the BROKER's pid (a
different process, E4). The per-run sources are therefore filtered
by their directory alone and the per-line filter belongs to
`log.jsonl` only (its lines interleave every run's); the old code
ran the line filter on the per-run sources too and `--run` printed
nothing for the very run it named (finding 12). And a swept run's
consolidation into `log.jsonl` (E7) re-feeds lines the watcher
already printed from the live file: the watcher remembers the last
few thousand printed lines by their exact bytes — the sweep's own
dedupe key — and prints each line once, never twice; each poll
reads only the bytes beyond its per-source offset (a seek), never
the never-pruned history again (finding 13).

**PR-119 round-2 amendments (bd myconfig-mb1p).** The dedupe
memory is scoped (findings H and I): only lines read from
`log.jsonl` are checked against it — two identical CONNECTs of a
live run within one whole-second timestamp are two decisions, and
the old cross-source check ate the second — and the memory holds
the PER-RUN prints (what the sweep re-feeds). The tailed sources
now track their file's `(dev, inode)`: a source no longer in the
candidate set is dropped with its handle closed (a swept run used
to leak one descriptor and pin its deleted inode), and a poll that
finds a different identity on disk — a later run REUSING the swept
pid's directory — re-opens and re-tails the new file instead of
staying silent on the old inode.

**urlf amendments (bd myconfig-urlf).** The source enumeration
moved into `diagnose::sources`, shared with the summarizing
verb's `read_logs` — the "the same sources `diagnose egress`
reads" claim of this record is now a compiler-checked fact, not
prose. The teaching marker is one named constant
(`diagnose::DENY_MARKER`): the broker's deny answer body is BUILT
from it and the report's guidance extraction SEARCHES for it, so a
rewording can no longer break the pair. And the report renders one
`guidance:` line PER DENIAL — the hint names its own target, so a
multi-denial run no longer hides its second and later targets
behind `--verbose`.

**70zp amendment — terminal-escape sanitization (bd
myconfig-70zp, the idea file's item 6).** The one untrusted string
that rides mysbx's own output is the CONNECT target inside a deny
`why` (the payload authors the request line; `parse_line` unquotes
the broker's JSON escapes back into raw bytes). Every operator-
facing rendering of it — `diagnose egress`'s `guidance:` lines and
`--verbose` trailing lines, `watch egress`'s live decision lines —
goes through `diagnose::terminal_safe`: terminal-control sequences
(CSI, OSC, the bare-ESC forms), the remaining C0/C1/DEL and the bidi
overrides each collapse to one visible U+FFFD, so a hostile target
cannot color, retitle, overstrike or reorder the operator's terminal
and cannot silently shrink into a lookalike hostname either. The
boundary is deliberately NOT everything mysbx prints: the log file
keeps faithful bytes (it is data, already JSON-escaped by the
broker's writer), the deny ANSWER body rides the payload's own
connection, `--json` output quotes its strings, and broker-authored
prose, config paths and session names (grammar-validated) stay
verbatim. The same reasoning hardened the marker extraction
(`deny_guidance` now takes the LAST marker): the broker appends its
hint at the end of the `why`, so a payload planting the marker text
inside its own target cannot select what the report renders as
guidance.

### D34: `mysbx check` — the merged-config printout and the static invariants (bd myconfig-nj1s)

`mysbx check` is the pure verb of the transparency workstream
(docs/ideas/merged-config-transparency.md): it prints the merged
effective configuration — both TOML layers after the D29
parent-chain fold and the merge, every path resolved per config.md
D8 — in a stable `key: value` grammar, plus the statically
decidable boundary invariants, and exits by what it found:

- `0` — the invariants hold (or are undecidable, which the output
  names in its `scope:` line)
- `1` — a static invariant is violated: a `violation:` line per
  finding, each naming the design rule it breaks (a *finding*, not
  an infrastructure error — the config loaded fine, it is merely
  wrong; doctor's FAIL convention, exit 1)
- `2` — a wrong command line
- `70` — the repo or the layers could not be resolved/loaded/merged
  at all (the run-refusal classes, the same failures a run prints,
  now with hint IDs)

**Host-side like `status` (D19):** the repo comes from the cwd, no
sandbox starts, nothing is written. `--verbose` is refused (no run
to report on), `--dry-run` is accepted as a plain print, and the
run-scoped flags are refused by the shared arm — `check` sits in
its verb list. Once-mode refuses the verb like `status`
(the sidecar it would check is the temp root's, not the host's).

**The invariant set is the statically decidable half** of what a
run's argv builder enforces: the D20/D21/D34 network-profile
pairing legality, D28 credential-shaped `[env]`/`[nix]` names under
the brokered profiles, the D8 dest analysis that needs no live
run (protected dests, `state-dirs` nesting, egress-dir coverage),
and the D7 policy-file exposure of a writable configured mount.
The per-run guards (hidden mounts over the session clone,
symlinkable dests over the repo bind, the waypipe socket, the
backend's own gates) are deliberately NOT attempted: `check` states
that scope instead of guessing. The open question of the idea file
— whether `check` also verifies the Nix-generated user layer
against the Nix options — is answered NO: the generated file is
read as a TOML layer like every other, and the Nix options are host
state `check` must not depend on (the verb stays pure and
host-independent).

**The printout is a test fixture** (the idea file's contract): the
integration suite asserts the effective-config lines of a known
layer fixture byte for byte, so a layer-merge regression shows up
as a `check` diff — the repo's refactor-verification workflow uses
it as its snapshot query.

**PR-119 amendments (bd myconfig-z5we).** The dest analysis is no
longer a hand-written mirror of the builder's protected table — it
asks the argv builder itself (`bwrap::check_dest`), so `check` and
the run can never disagree about what a protected dest is (finding
8; the old mirror refused every `/mysbx-home/...` dotfile mount a
run accepts). The `state-dirs` nesting check runs over the
EFFECTIVE state dirs — the merged table plus the implicit `.ssh`
entry a run always has (finding 10). The D28 credential-name check
fires exactly when the merged network is `proxy-only` — the one
profile whose forwarded env the broker carries — and covers the
`[nix]` credential names (`access-tokens`, `netrc-file`), not just
`[env]` (finding 9). The printout also names the D37 writable-grant
state — the effective `masked`, `protected` and `deny-paths`
tables — and the D37 VM-backend refusal (seeded masked/protected
defaults on `krun`/`microvm-qemu`/`microvm-ch`) is a `check`
violation, mirroring the run-side gate (finding 7): a config a run
would refuse must not pass `check`.

**PR-119 round-2 amendments (bd myconfig-mb1p).** The dest analysis
is backend-aware like the builder's (finding G): `check` reads the
merged backend and passes the layered-nono flag to the same
`check_dest` the argv builder consults, so a `nono` config's
`/mysbx-nono` dests are judged by the rule that will enforce them.
The D37 gate states the seed exemption too (finding D): hygiene
sets that are the user layer's seeded defaults (the
`hygiene-default` marker) on a VM backend are a `note:` line — the
run proceeds with a printed skip — while an explicit entry keeps
its `violation:` line.

### D35: Stable hint IDs on every exit-70 refusal; `doctor --fix` (bd myconfig-nj1s)

**Hint IDs.** Every exit-70 refusal prints a stable, add-only hint
ID after its diagnosis — `mysbx: hint: hint.<kebab-words>` — a
greppable token docs, issues and `doctor --fix` cross-reference.
The registry (`src/hints.rs`, one row per refusal class, one ID
per *problem* not per call site) is the source of truth and is
add-only: an ID is a published interface, never renamed, never
re-purposed, never removed. The registry grammar (`hint.` +
lowercase kebab), uniqueness and the usage.txt documentation table
are pinned by unit tests — the D5 pairing pattern: an ID added
without its docs row fails the suite. A `--result` run collects
the IDs of its refusals in the result file's `hints` array
(first-seen order, deduplicated), so a batch driver reads the
machine-facing half of the same registry. The refusal prose stays
exactly what it was; the ID line is pure addition.

**`doctor --fix`.** `mysbx doctor --fix` appends the known repair
for the top refusal classes as explicit `fix:` lines naming the
exact next verb: the missing sidecar → `mysbx init`; the missing
backend binary → the Nix option that provides it; the unset
`$XDG_RUNTIME_DIR` → a session manager, no mysbx verb; the Landlock
ABI floor → stated as a kernel property, no fix on this host.
Fixes are always explicit verbs, never implicit writes (config.md
D13's doctrine): doctor stays read-only, the verb is the
operator's to type.

**PR-119 amendments (bd myconfig-z5we).** A fix verb is carried BY
the check that reports the failure (`Check::fix`), set where the
check is built — not matched later on the check's name prose
(finding 11): one check name ("runtime root", "Landlock") covers
several distinct failures whose repairs differ, and the old
name-substring table printed the same verb for all of them. The
every-hint-ID-emitted census is closed the same way: the errors
that have their own registry row (the merge errors' `HomeExposed`,
`EnvOverride`, `NetworkUpgrade`, `HostServiceConflict`; the argv
builder's `MultiplexerUnavailable`, the git-trust pair) are mapped
to it by an error→hint function at their print sites — no registered
row may stay unemitted. And a `--result` run that is REFUSED before
the backend starts (no backend configured, a failed merge, a
refused argv build) still writes its `result.json`: state
`infrastructure-error`, the refusal's hint IDs, an `error` saying
the backend never started — a batch driver polling the file must
be able to tell a refused run from a machine that never started
one. The spawn-side failure keeps its own, richer record; the
refusal record is a fallback, never an overwrite.

**The sysctl readiness gate** rides the same workstream (the idea
file's piece 4) and is a WARNING, never a refusal — NixOS hosts set
most of these, and the Landlock floor stays the fail-closed refusal
it already is. `doctor` reports `kernel.kptr_restrict`,
`kernel.dmesg_restrict`, `kernel.perf_event_paranoid`,
`kernel.unprivileged_bpf_disabled` and `kernel.yama.ptrace_scope`
with current/safe/why on the host-kernel backends (`bubblewrap`,
`nono` — the registry's `always_on` pair), and a REAL run on
those backends warns once per out-of-range sysctl before anything
the payload prints — one `name = value — safe is N: why` line per
sysctl. The warning sits after the `--dry-run` return: a dry
run's contract is the argv alone, byte-identical (D9), and the
host-adaptive test (`a_real_run_warns_the_sysctl_gate…`) holds on
a hardened host (no warnings) and a permissive one alike.
Informational on `podman-gvisor` (Sentry's own kernel surface),
irrelevant on the VM backends (a guest kernel).

**Every-file completion (bd myconfig-4g4s).** AC2's "every
exit-70 refusal path" is closed beyond lib.rs: the host-side
verbs (`detach.rs`'s attach/launch/inner registry paths,
`sessionverbs.rs`, `worktreeverbs.rs`, `handoff.rs`, `tui.rs`,
`status.rs`, `diagnose.rs`, `watch.rs`) print their IDs the same
way — reusing the existing rows wherever the problem class is
the same (`repo-unusable` for the cwd resolver, `session-invalid`
for unknown sessions and broken clones, `detach-refused` for the
one-per-workspace and no-run-to-attach refusals), and appending
one row per genuinely NEW class: `dtach-unavailable`,
`session-in-use` (a live detached run owns the clone),
`session-work-unmerged` (destroy's data-loss guard),
`session-merge-refused` (detached HEAD, dirty tree, conflict) and
`worktree-invalid`. The nono grant builder gained the
error→hint `hint()` twin the podman/krun builders already have —
its ListenPortsOnly/DomainUrlForm refusals print
`allowlist-not-enforced` (the rows the upstream gates print for
the same refusals), and the call site's blanket `mount-invalid`
is gone. The merge-error collapse is gone from the read-only
verbs too: `status`/`check` print `hint_for_merge_error(&e)`
instead of the blanket `config-broken`, so a `check` run on a
home-exposing or env-overriding configuration emits the same
specific row a run would. The sysctl gate's podman-gvisor arm
is the informational form of `sysctl_checks`: an out-of-range
value renders as an OK line carrying the note (the payload runs
under Sentry's own kernel surface), never a counted WARN — the
host's posture cannot flip doctor's summary on that backend. A
dead-row census test guards the registry itself: every row's
constant must be named outside `hints.rs` (a print site, a map
twin or a pinning assertion), so a row can no longer go dead
silently.

### D36: `--accept-repo-config` answers the in-repo config gate

The in-repo `<repo>/.mysbx/config.toml` layer is read only after the
operator accepted its exact bytes — the acceptance record lives in
the sidecar, and an edit re-asks (config.md D38). This flag is the
non-interactive answer of the gate: `mysbx --accept-repo-config` and
`mysbx run --accept-repo-config -- CMD` accept the file as it stands
and record its sha256 in the sidecar; later runs read the config
until it changes again. This is a TRUST judgment, distinct from the
validity judgment `check` (D34) makes: `check` reports a configuration
as valid even when its in-repo layer is unaccepted — intended, because
check adjudicates the config's validity while the gate adjudicates
trust, and a run still refuses at this gate.

**A bare boolean, the `--config` position rule.** The flag takes no
value and is accepted before the verb and after it for `run` — the
same one position rule every run-scoped flag follows (D10/D31) — and
never twice in one invocation, in either position (D5). Every other
verb rejects it (`2`); `mysbx-once` (D22) refuses it too, but with
the infrastructure exit `70` of every once-mode refusal
(`once::refuse`, D8) rather than the usage `2`: its sidecar is the
temp root — an acceptance there would die with it — and once-mode
reads no repo layer at all.

**The gate decides when it fires, not the flag.** With the flag set
and the file's hash unknown or changed, the gate records the new
hash and prints `## accepted <path> (sha256 …)`; a known hash passes
silently and writes nothing. Without the flag, a terminal on stdin
prompts `accept these changes? [y/N] ` on stderr and accepts only an
explicit `y`/`Y`/`yes` — EOF or any other answer refuses. A changed
config without an acceptance is a refused run (exit `70`, hint
`repo-config-not-accepted`, D35); the refusal is the fail-closed
answer of a tool that must stay scriptable (Non-goals below).

**Dry runs create nothing.** With `--dry-run` the acceptance print
happens but the record is NOT written — the next real run asks
again, like every other dry-run property (D13).

**Detached runs accept in the foreground.** `--detach`/`--detachable`
run the pipeline as a foreground pre-flight (detach.md B4), so the
gate prompts there, on the operator's terminal, and the record is
written before the inner mysbx spawns — the inner run passes the
gate silently.

## Non-goals

- No mysbx daemon. Each interactive detached run has its own dtach
  master (detach.md B9). Each headless task has its own supervisor and
  stores its record in the directory that the operator names.
- No interactive prompts; `mysbx` must be usable from scripts and from
  agents. The exceptions are both opt-in and both unreachable from a
  script: the `tui` verb ([tui.md](./tui.md) T1) — a session picker
  the operator asks for — and the in-repo config acceptance prompt
  (D36), which fires only with a terminal on stdin; a non-interactive
  run refuses instead of prompting.
