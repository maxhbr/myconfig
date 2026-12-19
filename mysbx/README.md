# mysbx

This project defines the cli tool mysbx, which is my sandboxing tool.

## Documentation

The `docs/` directory holds all documentation. This README stays a short
overview; design decisions and any other long text belong in `docs/`:

- [`CONTEXT.md`](./CONTEXT.md) - the glossary: repo, sidecar, user config,
  layer, backend, payload, base, mount
- [`docs/plan.md`](./docs/plan.md) - the historical phase plan, with the
  completed MVP and the phase-2 sketches
- [`docs/backend-comparison.md`](./docs/backend-comparison.md) - the current
  backend and option matrix
- [`docs/feature-comparison.md`](./docs/feature-comparison.md) - how mysbx
  compares to the sandboxing tiers already implemented in myconfig (CLI,
  sandboxing features, implementation state)
- [`docs/related-work.md`](./docs/related-work.md) - pointers to other
  sandboxing tools for AI coding agents (OpenShell, oh-my-agentic-coder,
  microsandbox, harness-native sandboxes, …)
- [`docs/ideas/`](./docs/ideas) - candidate workstreams distilled from the
  related-work study (not agreed, not scheduled)
- `docs/design/` - design decisions
  - [`docs/design/cli.md`](./docs/design/cli.md) - the command line surface
  - [`docs/design/task.md`](./docs/design/task.md) - headless agent tasks
  - [`docs/design/config.md`](./docs/design/config.md) - configuration and the
    sidecar directory
  - [`docs/design/workspace.md`](./docs/design/workspace.md) - the workspace
    model: the live repo default and the opt-in clone sessions
  - [`docs/design/backends.md`](./docs/design/backends.md) - how a backend
    confines the payload (the layered `nono` backend)
  - [`docs/design/egress.md`](./docs/design/egress.md) - the per-run egress
    broker that replaces the static `proxy-only` forwarder socket

## How to use:

```
$ pwd
/path/to/the/repo
$ mysbx
mysbx: this repository has no sandbox yet: /path/to/the/repo.mysbx/config.toml
  does not exist — run `mysbx init` in /path/to/the/repo to create it
$ mysbx init
# init...
## created: /path/to/the/repo.mysbx/
## created: /path/to/the/repo.mysbx/config.toml
$ mysbx
```

`mysbx init` is the one step that creates something on the host:
initialization is explicit, and no run (`mysbx`, `mysbx run -- CMD`,
with or without `--dry-run`) ever writes the sidecar for you
([`docs/design/cli.md`](./docs/design/cli.md) D13).

For a checkout you do NOT want to initialize there is a second
name: `mysbx-once` (the same binary, bd myconfig-7zwt,
[`docs/design/cli.md`](./docs/design/cli.md) D22) runs
`mysbx $ARGS` — the bare form, `run -- CMD...`, `gui`, `tui`,
`doctor`, `diagnose egress` — against the repo the cwd resolves
to, with the sidecar and the
`__worktrees` sibling created inside a private temporary directory
for the one run and removed when it ends: nothing persistent on
the host, an existing `<repo>.mysbx` is ignored, not loaded. The
bare form opens the session picker
([`docs/design/tui.md`](./docs/design/tui.md) T8); a bare form
with flags still dispatches straight into the run. The
forms whose state that cannot carry (`init`, `edit`, `status`, `task`, the
session/worktree groups (including the session handoff verbs),
`attach`,
`--session`, `--result`/`--timeout`, `--detach`) are refused with
exit `70`. When the teardown finds a linked worktree with
uncommitted changes it keeps the whole temp root and names it on
stdout (`## mysbx-once: kept <path>`), so no working tree is lost.

### Run an agent in the background

Run `mysbx-task` (or `mysbx task`) from any directory. No repository is
discovered or bound from the working directory. `--dir` is the only implicit
writable workspace; use a disposable directory if you do not want the agent to
change your files. Like `mysbx-once`, tasks use temporary state. Tasks read
the user configuration, including its mounts, but ignore both the sidecar and
the in-repo configuration. Tasks use Bubblewrap only.

For example, give Pi read-only access to a directory of notes:

```sh
out=$(mktemp -d "$HOME/mysbx-task.XXXXXX")
mysbx-task --agent pi --ro "$HOME/notes" --dir "$out" \
  --prompt 'Compare the notes and save a summary in report.md.'
mysbx-task status "$out"
tail -f "$out/log.txt"
```

Do not use `/tmp` for task directories or read-only inputs. The sandbox
uses its own `/tmp` and refuses host mounts there.

Use a fresh output directory for each task. `--dir` sets the writable
working directory and may name a directory that does not exist yet —
the run creates it after validating everything else; a `--dry-run`
refuses a missing directory instead of creating it. Repeat `--ro` for
more inputs. Prefer pointing `--ro` at existing directories that
already hold the information the task needs over copying files into
a synthetic inputs directory. Keep inputs separate
from the output directory. Use `--prompt-file FILE` instead of `--prompt`
to read instructions from a file. Do not include secrets. The prompt
appears in the process arguments and in `--dry-run` output.

For a task another agent prepares or transfers to another host, use
`mysbx-task --toml FILE` with no other arguments. Name the file
`<Task_name>.mysbx-task.toml` — a descriptive name of the task with the
`.mysbx-task.toml` suffix. The description is a flat
TOML table with `dir`, `prompt` or `prompt-file`, and optional `agent`, `ro`,
`timeout`, `wait`, `dry-run`, `verbose` and `backend = "bubblewrap"`. Paths
are relative to FILE and must resolve inside its bundle; `dir` may be
missing and is created on demand. The working directory
only locates FILE; it does not add a checkout or any other mount. Keep the
output directory fresh and separate from inputs; prefer `ro` entries that
point at existing directories over a synthetic inputs bundle. Review the entire bundle
before starting it: starting authorizes the declared mounts, existing writable
user mounts and the explicit output directory. The supervisor refuses to
execute if the description changes during startup.

```toml
agent = "pi"
dir = "output"
ro = ["inputs"]
prompt-file = "instructions.md"
timeout = 1800
```

Choose an installed agent with `--agent pi`, `--agent hermes`,
`--agent freehand` or `--agent opencode`. Without `--agent`, the user
configuration must specify `default-agent`. The host registers each
agent's headless arguments in `myconfig.ai.dev.mysbx.agents.<kind>.promptArgs`.
An empty list disables tasks for that agent.

The launcher prints the path to `status.json` when the backend starts.
The task continues after you close the terminal. In the output directory:

- `prompt.md` contains your request, input paths and instructions to
  iterate, verify the work and save the result here.
- `log.txt` contains standard output and errors. The log has no size limit.
- `status.json` records `starting`, `running`, then `completed`, `failed`,
  `timed-out`, `cancelled` or `infrastructure-error`. `mysbx-task status`
  also detects a `lost` supervisor. The agent can edit these files.

`completed` means the agent exited successfully. Review the output to
confirm that it meets your needs. For scripts that need the final exit
code, add `--wait`. To limit the runtime in either mode, add `--timeout`
with a positive number of seconds.

### Profile launchers

A host may also carry PROFILE launchers `mysbx-<profile>` (bd
myconfig-xl93): second wrappers with the same backend pins as `mysbx`
and a different tool closure — the host sets
`myconfig.ai.dev.mysbx.profiles.<name>.extraTools`, and the operator
picks the launcher (`mysbx-assistant` for a sandbox with e.g.
himalaya on the PATH). The sidecar is shared by all launchers, so
per-repo mounts stay per-repo; the podman backends are refused under
a profile (they run one shared OCI image), and a profile never builds
a guest-own store disk — a VM run under a profile keeps the
host-store share, an explicit `store = "baked"` is refused.

A configuration may also DEMAND a launcher: the `profile` config key
([`config.md` D30](./docs/design/config.md), bd myconfig-011r), set
host-wide (`config.profile` in the NixOS module, rendered into the
generated user config) or per repo in the in-repo config or the
sidecar. A run of such a configuration is refused (exit 70) unless it
starts through
`mysbx-<profile>` — each flavor wrapper pins its own name as
`MYSBX_PROFILE`, the identity the start-time gate compares against.
It is a consistency contract, not a security boundary: the tool
closure is the launcher's own either way. Any layer may set the
key; the later layer wins on conflict, like `backend`.

`mysbx --session <name>` (global flag, run forms only) switches the
run to the CLONE session of that name
([`docs/design/workspace.md`](./docs/design/workspace.md) D1-D5): the
first run creates `<repo>.mysbx/clones/<name>` from the host repo
(`git clone --origin origin --no-hardlinks`, branch
`agent/mysbx/<name>` at the host HEAD, or at the upstream tip of that
branch when it exists), subsequent runs reuse it; the clone is bound
rw at the repo's own path and NOTHING of the host repo is mounted in
— no git metadata directories, no `__worktrees` sibling, no
state-dir persistence, every configured mount downgraded to
read-only, `--rw` refused. `run --result --session <name> -- CMD...`
writes the outcome to the per-session file
`<repo>.mysbx/clones/<name>.json` instead of `result.json`.

The session's work comes back through the **handoff verbs**
([`docs/design/workspace.md`](./docs/design/workspace.md) D6) —
`mysbx session fetch <name>`, `mysbx session merge <name>`,
`mysbx session push <name> [REMOTE]`, `mysbx session diff <name>`,
all host-side git plumbing that
starts no sandbox and takes the session as their one positional:
`fetch` fast-forwards the session branch `agent/mysbx/<name>` into
the host repo (fully-qualified, no force marker, no tags — a
diverged host-local branch is rejected, never overwritten), `merge`
refuses a detached HEAD and a dirty host tree, merges the EXACT
fetched ref (`--no-ff` the default) and deletes the ferry ref on
success, `push` publishes through the host repo's own remotes
(default `origin`) after the implicit fetch, and `diff` shows the
session's changes since it diverged from the host HEAD (the
three-dot form). `--dry-run` prints the exact git commands instead
of running them.

The handoff verbs are part of the **session noun group**
([`docs/design/workspace.md`](./docs/design/workspace.md) D7) — the
one closed exception to cli.md D3's single-verb rule:
`mysbx session list`, `mysbx session destroy NAME [--force]`,
`mysbx session hunk NAME` and the four handoff verbs above, seven
verbs, not an open tree. `list` prints one line per `clones/` entry
with the name, the session branch and the ahead-count — the commits
in the session branch that the host repo does not have — and marks
entries without `.git` as debris of an interrupted creation.
`destroy` is a guarded removal (intrinsic properties, not location
trust: the resolved path must be strictly inside
`<repo>.mysbx/clones/`, its basename must equal NAME, never the
sidecar root, never `/`), refuses while the session branch holds
commits the host repo does not have — fetch or merge them first —
unless `--force` is given, then plain-`rm -rf`s the standalone clone
(and its per-session result file) without touching the host repo or
the host-local `agent/mysbx/NAME` branch a `session fetch` left
behind. `hunk`
opens the session's diff — the same range `mysbx session diff <name>`
shows, with the same implicit fetch — in the interactive `hunk` diff viewer
(exec'd, its exit code propagates). All seven start no sandbox;
`--dry-run` prints the exact git, probe and removal commands instead
of running them.

The **worktree noun group**
([`docs/design/worktree.md`](./docs/design/worktree.md) W1) is the
second closed exception — `mysbx worktree list`, `mysbx worktree
diff NAME` and `mysbx worktree hunk NAME`, read-only inspection of
the host's **workmux worktrees** (the linked worktrees in the
`<repo>__worktrees` sibling): `list` prints one line per entry with
the handle, the checked-out branch and the ahead-count (the commits
in the worktree's branch that the base branch does not have),
marking entries without a `.git` pointer as debris; `diff` shows the
THREE-DOT diff `<base>...<branch>` — the changes since the worktree
diverged from its base, where the base is workmux's own
`branch.<branch>.workmux-base` record of the host repo's config,
falling back to `main`, then the host HEAD; and `hunk`
opens that same range in the interactive `hunk` diff viewer (exec'd,
its exit code propagates). All three start no sandbox; `--dry-run`
prints the exact commands instead. Creating, merging and removing
worktrees stays with `workmux` itself (W5: this group is read-only,
and agent status stays with `workmux status`).

`mysbx run -- CMD...` runs one command in the sandbox;
`mysbx run --dry-run -- CMD...` prints the exact `bwrap` invocation it
would execute — argv[0] (the backend binary, the wrapped store path under
Nix) first, then one argument per line — and exits without running it;
the acceptance surface described in
[`docs/design/cli.md`](./docs/design/cli.md). `mysbx run --result
[--timeout <seconds>] -- CMD...` instead WAITS for the run, records its
outcome in `<repo>.mysbx/result.json` (state, exit code, payload exit
code or signal, timestamps) and exits by the interpreted contract —
`0` completed, `1` failed, `124` timed out, `130`/`143` cancelled,
`70` infrastructure error — so a batch driver can consume a finished
payload run programmatically ([`docs/design/cli.md`](./docs/design/cli.md)
D8, D17).

`mysbx gui [ARG...]` opens an alacritty window in the current directory
and runs `mysbx ARG...` in it: `mysbx gui --multiplexer herdr` starts the
herdr session in a window, `mysbx gui run -- ls` a one-shot. Everything
after the verb is passed to that inner invocation verbatim
([`docs/design/cli.md`](./docs/design/cli.md) D15) — the inner run
reports its own errors in the window, so `gui` itself needs no
initialized repo and starts no sandbox. When the run is over the window
prints `mysbx: finished successfully — this window can be closed` (or
`finished with status N` for a failed run) and stays open (`--hold`), so
a window WITHOUT that line still has a live process in it. The command
returns as soon as the window opens — detached like `mysbx gui & disown`
— so the shell prompt comes back immediately and the window survives the
terminal it was typed in. The closing-message wrapper runs under
`MYSBX_GUI_SHELL` (a POSIX `sh` of the mysbx closure), a pin separate
from `MYSBX_SHELL` — the latter is the sandbox payload shell, which is
fish on myconfig hosts and cannot run that POSIX script.

`mysbx --ro <path>` / `mysbx --rw <path>` (repeatable, and the same
after `run`) grants one host path to the run it is typed in — read-only
or read-write, bound at its own canonicalized path, on top of every
configured mount, without touching any config file
([`docs/design/cli.md`](./docs/design/cli.md) D16). The value is
resolved like a `[[mounts]]` path (`~/…` against `$HOME`, a relative
path against the cwd, canonicalized on the spot — a path that does not
exist is an error naming the spelling), and every guard a config entry
answers to applies to it unchanged: protected sandbox paths, the
policy-file-writable refusal, and the home-exposure refusal (grant the
specific subdirectory instead). Nothing persists — the next `mysbx`
starts from the configuration alone — and the `--verbose` report
attributes the grant to the `[command line]`, never to a file.

`mysbx --detach` starts the bare form's sandbox under a host-side
`dtach` master and returns once the run is up: the terminal can close,
the sandbox keeps running, and `mysbx attach` (or `mysbx attach
--session NAME` for a session run) reconnects another terminal to it —
pressing `^\` inside an attached terminal detaches again, the run
keeps going
([`docs/design/detach.md`](./docs/design/detach.md)). `mysbx
--detachable` is the "start working now, detach later" form: the
same run started and the current terminal attached to it immediately.
One detached run per repo (or session) — a second start is refused
and names `mysbx attach`. The podman backends do not yet support
`--detach` (per-run container names, `myconfig-cad`); the live
per-backend validation matrix is in
[`docs/detach-validation-log.md`](./docs/detach-validation-log.md).

`mysbx edit` opens the repo's sidecar `config.toml` in `$EDITOR` (or
`$VISUAL`), creating the commented template first when it is missing
(the second, equally explicit way to initialize a repo) —
the quickest way from "this sandbox needs one more directory" to the
file that says so (`docs/design/cli.md` D12). It edits the *sidecar*,
never the host-wide user config: on myconfig hosts that one is
generated (a `/nix/store` symlink) and is changed through
`myconfig.ai.mysbx.config` instead.

`--verbose` prints what the run is configured to do before it happens
(cli.md D10) — on stdout, every line prefixed `## `, so it can be combined
with `--dry-run` and stripped again with `grep -v '^## '`:

```
$ mysbx --verbose --dry-run
## mysbx 0.1.0 — run configuration
## repo root:      /path/to/the/repo
## sidecar:        /path/to/the/repo.mysbx (exists)
## user config:    /home/user/.config/mysbx/config.toml (loaded)
## repo config:    /path/to/the/repo/.mysbx/config.toml (absent — empty layer)
## sidecar config: /path/to/the/repo.mysbx/config.toml (loaded)
## backend:        bubblewrap
## network:        shared (--share-net)
## mounts:         2 (in declaration order)
##   rw /path/to/the/repo -> /path/to/the/repo  [repo, implicit]
##   ro /home/user/data -> /data  [user config]
## home:           /mysbx-home (tmpfs; the host home is not mounted)
## env:            1 forwarded from the host, 1 from [env] (values shown verbatim — they may be secrets)
##   TERM=xterm-256color  [host]
##   EDITOR=nvim  [config]
##   HOME=/mysbx-home  [sandbox home]
##   PATH=/nix/store/…-mysbx-tools/bin  [tools]
## bwrap:          /nix/store/…-bubblewrap/bin/bwrap
## shell:          /nix/store/…-bash/bin/bash
## tools PATH:     /nix/store/…-mysbx-tools/bin
## payload:        shell /nix/store/…-bash/bin/bash
## mode:           dry run — the argv follows, nothing is executed
/nix/store/…-bubblewrap/bin/bwrap
--clearenv
--unshare-all
…
```

Note that `[env]` values are printed verbatim and may be secrets.

## Host health check

`mysbx doctor` checks that the configured backend can start on this
host; `mysbx doctor podman-krun` checks a named backend instead. It
prints one `OK`/`WARN`/`FAIL` line per check with a fix hint, then a
problem count, and exits `1` when a check fails:

```
$ mysbx doctor
== mysbx doctor ==
OK   configuration: repo /path/to/the/repo (sidecar inited)
OK   backend: podman-krun [configuration]
== podman-krun ==
OK   podman binary: /run/current-system/sw/bin/podman
FAIL /dev/kvm: not readable+writable for this user — add the user to the `kvm` group (or enable the seat udev ACL) and log in again
OK   OCI runtime: /nix/store/…-crun/bin/crun (crun with +LIBKRUN)
OK   image: localhost/agent-dev:latest current (0123456789ab)
SKIP startup probe: not run (depends on: /dev/kvm)
OK   model endpoint: not applicable: none of OPENAI_BASE_URL, ANTHROPIC_BASE_URL is configured
== other backends ==
OK   not checked: bubblewrap, podman-gvisor, nono (not configured; check one with: mysbx doctor <backend>)
mysbx doctor: 1 problem(s), 0 warning(s)
```

The checks per backend are listed in
[`cli.md` D20](./docs/design/cli.md).

## The sidecar directory
The `config.toml` file in the sidecar defines

- additional mounts into the sandbox and the forwarded environment
  - the repo itself is implicit: always available rw at its real path,
    not expressible in the config (the default `live` workspace mode;
    the opt-in clone sessions of
    [`docs/design/workspace.md`](./docs/design/workspace.md) have no
    config surface — `--session NAME` is the whole switch)
  - `$HOME` inside the sandbox is implicit too: an empty tmpfs at
    `/mysbx-home` (the host home is never mounted), and `HOME` and `PATH`
    are set after `[env]`, so no layer can repoint them
    ([`config.md` D14](./docs/design/config.md))
- network policy: `network = false` is the deny switch, and the
  per-domain/port allowlist (`allow-domains`, `connect-ports`,
  `listen-ports` — [`config.md` D21](./docs/design/config.md)) names
  what a sandbox with the network on may reach; it is enforced on the
  nono backend and refused on the others
- resource limits (`memory`, `cpus`, `pids-limit` —
  [`config.md` D23](./docs/design/config.md)): enforced by the podman
  backends, warned about by the others
- the required launcher (`profile` —
  [`config.md` D30](./docs/design/config.md)): a run of this
  configuration must start through the named `mysbx-<profile>`
  launcher (refused, exit 70, otherwise)
- ...

`mysbx init` writes a `config.toml` that lists **every** schema key as a
commented example, so the file itself is the reference: uncomment what
this repository needs, and nothing else changes (the host-wide layer
stays in charge of what you leave commented).

It is deliberately placed outside of the repo and the sandbox.

The user config and the sidecar may also inherit from another TOML
file ([`config.md` D29](./docs/design/config.md)); the in-repo config
is a single file — no `parent` chain (D38):

```toml
parent = "../shared-mysbx.toml"
```

The parent is loaded directly before the file that names it (chains
are supported), paths are absolute, `~/…` or relative to the naming
file's own directory, and the same overwrite rules apply between the
pair as between the host-wide and the sidecar layers: the child may add
keys and tighten the network, never override or widen. A missing
parent is a hard error, cycles are refused, and a parent inside the
repo is refused (the sandbox can write the repo).

The directory has room for:
- state files
- mounts for ~/.share
- `clones/` — the named clone sessions of the workspace mode
  ([`docs/design/workspace.md`](./docs/design/workspace.md)): one
  isolated clone per session (`clones/NAME`, branch `agent/mysbx/NAME`)
  plus its per-session result file (`clones/NAME.json`)
- ...

## Configuration:
A system wide config in `$XDG_CONFIG_HOME/mysbx/config.toml` defines system wide defaults, especially which (agent) config files from the host should be available in the sandbox

On myconfig hosts this file is generated by the NixOS module
([`default.nix`](./default.nix)) from the `myconfig.ai.mysbx.config` option
whenever `myconfig.ai.mysbx.enable` is set. Its baseline mounts the host tool
config this repo manages read-only (`~/.config/git`, `~/.config/ripgrep`,
`~/.config/bat`), each with an
explicit destination under `/mysbx-home` so the tools inside the sandbox
find it where `$HOME` points, and `RIPGREP_CONFIG_PATH` in the generated
`[env]` so the ripgrep mount is actually activated (the sandbox clears
the host variable, and a mount alone is inert — review-3 item 6).

### The shell inside a sandbox

The interactive payload (`multiplexer = "none"`) is the shell the user
logs into on the host, not a bare `bash`: `myconfig.ai.mysbx.shell.path`
defaults to the home-manager user's `programs.fish.package` when fish is
their shell, and the wrapper pins it as `MYSBX_SHELL`. The multiplexer
entries pin the same binary as their pane shell, so a `tmux`/`herdr` pane
and a bare session agree.

Its configuration is NOT the host's `~/.config/fish` mounted as a
directory. [`nix/shell-config.nix`](./nix/shell-config.nix) renders a
sandbox-safe tree from the user's own home-manager `home.file` entries —
abbreviations, aliases, the plugin `conf.d` files and the user's
functions — and the module mounts `config.fish`, `conf.d` and `functions`
INDIVIDUALLY, read-only, below `/mysbx-home/.config/fish`. Two things are
deliberately excluded: the `hm-session-vars.fish` source (host `XDG_*`
paths and model credentials; use `[env]`/`forward-env` for a variable
that must travel) and the absolute host-home function sources. `.config/fish`
itself is not mounted, so fish's own state (`fish_variables`) lands on the
writable tmpfs home instead of a read-only mount. A host whose user does
not run fish keeps the previous bare-bash payload.

The rendered configuration names programs by bare name — `fish` itself
(hydro re-execs it on every prompt tick), `grc` (the plugin's `conf.d`
prints `You need to install grc!` without it) and `eza`/`bat` (the
`ls`/`ll`/`cat` aliases). `nix/shell-config.nix` returns those as
`runtimePackages` beside the tree and the module folds them into
`extraTools`, so they are on the sandbox `PATH` together with the config
that calls them.

The right prompt says where the session runs: when `MYSBX_BACKEND` is
set (the identity variables of [`docs/design/config.md`](./docs/design/config.md)
D14, the same ones the pi status extension reads), the rendered
`config.fish` appends `mysbx: <backend> via <multiplexer>` to
`fish_right_prompt` — appended, not substituted, so any-nix-shell's own
segment survives. Outside a sandbox the block installs nothing.

On a difftastic host the generated `[env]` additionally pins
`GIT_EXTERNAL_DIFF` at a wrapper that renders the default unified diff:
the mounted `~/.config/git` would otherwise send every `git diff`
through the host's structural diff renderer, whose output agent
payloads cannot parse (bd myconfig-kvo). Model credentials are NOT in
the built-in allowlist of
[`FORWARDED_ENV_VARS`](./mysbx-rs/src/lib.rs), which carries only
technical variables: a deployment names the key, token and URL
variables it needs in `forward-env` — the private flake does this via
`myconfig.ai.dev.mysbx.forwardedEnvVars`, so no credential name is
hard-coded in this repository (bd myconfig-20j). A credential lives
only in the host environment, never in a store path, so an `[env]`
entry cannot forward it and only the variable NAME travels through a
configuration layer.

Under `network = "public"` (bubblewrap, bd myconfig-fvi) the same
transport carries a wider lane: the broker's `--public` CONNECT lane
admits every target gated by the hard-deny set (RFC1918, CGNAT,
240/4, ULA, the IPv4-mapped and NAT64-embedded spellings, the
cloud-metadata names) — the public internet without the host's LAN.
An allowlist next to it is refused: the lane's rule IS the deny set.

Under `network = "proxy-only"` (bubblewrap, `docs/design/config.md`
D20/D28) the credential story flips to the no-key path: the host
LiteLLM proxy holds the model credential and the sandbox reaches only
its endpoint. The forwarded environment narrows to the technical base
(`TERM COLORTERM LANG LC_ALL EDITOR VISUAL`) and the report lists every
dropped name; a credential-shaped `[env]` name or `[nix]`
`access-tokens`/`netrc-file` refuses the run (exit 70); and a dropped
credential name (e.g. `OPENAI_API_KEY`) is set to the fixed
`mysbx-proxy-only` placeholder so an agent that insists on a key still
runs against the keyless proxy. A repo sidecar declares its own mounts independently — both
configuration files are trusted (`docs/design/config.md` D7). Per-agent
modules
append their own config files to `myconfig.ai.mysbx.config.mounts` and
their per-repo state directories to `myconfig.ai.mysbx.config.stateDirs`.

### State directories (`state-dirs`)

An entry names a path *relative to the sandbox home* whose content
should survive the sandbox: mysbx synthesizes the host backing store
`<repo>.mysbx/state/<entry>`, creates it before the backend starts and
binds it rw at `/mysbx-home/<entry>`. The host home is never the source.
Entries may not nest, no mount may cover them, and `--dry-run` creates
nothing. See `docs/design/config.md` D15.

### The sandbox's own SSH keypair

Every sandbox gets its own ed25519 keypair, generated per repository
into `<repo>.mysbx/state/.ssh/` — private key `0600`, no passphrase —
and bound rw at the sandbox's `~/.ssh`, so `git` over SSH
works inside the sandbox WITHOUT forwarding any host credential: no
host `~/.ssh` is ever mounted. The keypair is unconditional: every
run ends with a usable one. The lifecycle is create-if-missing and
recreate-if-deleted-or-invalid; an operator-provided pair is never
overwritten. On creation the PUBLIC key is printed (and `mysbx
ssh-pubkey` prints it on demand — unprefixed, ready to paste as a
GitHub deploy key or a gitolite keydir entry, e.g. for the gitolite on
hosts thing/vserver). See `docs/design/config.md` D22. (The
nono backend is layered on the bubblewrap layout —
[`docs/design/backends.md`](./docs/design/backends.md) D1 — so the
key sits at the sandbox's `~/.ssh` there too, exactly like on
bubblewrap.)

### The multiplexer session (`multiplexer`)

`multiplexer = "tmux" | "workmux" | "herdr" | "aoe" | "orca" | "none"` in a
configuration layer selects what the **interactive** form
(`cd <repo> && mysbx`) starts instead of a bare shell:

| value | payload |
| --- | --- |
| `"tmux"` | plain tmux, one session per repo |
| `"workmux"` | a [workmux](https://github.com/raine/workmux) session (sidebar + dashboard) |
| `"herdr"` | [herdr](https://herdr.dev), the agent multiplexer ([`modules/myconfig.ai.dev/programs/programs.herdr.nix`](../modules/myconfig.ai.dev/programs/programs.herdr.nix)) |
| `"aoe"` | Agent of Empires ([`../modules/myconfig.ai.dev/programs/programs.agent-of-empires/`](../modules/myconfig.ai.dev/programs/programs.agent-of-empires)) |
| `"orca"` | [Orca](https://onorca.dev) ([`modules/myconfig.ai.dev/services.orca.nix`](../modules/myconfig.ai.dev/services.orca.nix)) — the runtime server (`orca serve`) inside the sandbox, reached from the Orca desktop/mobile client over the pairing endpoint; needs the shared network **and the `bubblewrap` backend** (bd myconfig-2m8) |
| `"none"` | a plain interactive shell (the default of an omitted key; the generated myconfig user layer defaults to `"herdr"`) |

mysbx execs the entry its wrapper pinned for that value
(`MYSBX_MUX_ENTRY_<VALUE>`); a value this build did not pin is a refused
run naming the variable, never a silent bare shell. `orca` is
additionally refused on the `nono` and `podman-gvisor` backends — its
Electron/AppImage payload needs the device set and unmediated syscall
stream only bubblewrap provides (bd myconfig-2m8). `mysbx run -- CMD`
starts no session and is byte-identical to a `"none"` run
(`docs/design/cli.md` D11). Any layer may decide, and the later one
wins — the user config is the host-wide default, the in-repo config
and the sidecar are per-repo choices (`docs/design/config.md` D17).

For one invocation the choice can be overridden without touching any
file: `mysbx --multiplexer <mux>` (bare form only) starts that value's
payload for this run — including `none` for a bare shell on a host that
configured a session — and the next run uses the configuration again
(`docs/design/cli.md` D14). Every value is also its own flag (bd
myconfig-6tt): `mysbx --herdr` == `mysbx --multiplexer herdr`, and
`mysbx --backend podman-gvisor` == `mysbx --podman-gvisor` — pure
aliases, one value per invocation whichever spelling names it.

The private socket directory is **not configurable**: it always lives at
`/mysbx-home/.mysbx-tmux`, inside the sandbox home tmpfs, so no
multiplexer's socket can ever be shared with a host tmux server or with
another sandbox of the same repository — no mount may land on it, no
`state-dirs` entry may persist it, and `TMUX_TMPDIR` is set after
`[env]` like `HOME` and `PATH` (`docs/design/config.md` D16/D17).

The agent an interactive session starts is runtime configuration
(`docs/design/config.md` D32). The registry is
`myconfig.ai.dev.mysbx.agents.<kind> = { command, args }` — a module
registering a kind adds its package to
`myconfig.ai.dev.mysbx.extraTools` too (the sandbox PATH is the only
PATH in there, so a command not in `extraTools` does not exist). The
default is the flat `default-agent = "<kind>"` key the generated user
config seeds from `myconfig.ai.dev.mysbx.defaultAgent`, overridable
per repository by the in-repo config or the sidecar layer and per
invocation by `mysbx --agent <kind>`, the `--<kind>` shorthands
(`mysbx --pi`) or
`--no-agent` (`docs/design/cli.md` D32). For the one-shot form the
myconfig module installs thin alias binaries — `mysbx-pi`,
`mysbx-hermes`, `mysbx-opencode` — each `mysbx-once --bubblewrap
--<kind>` (the successors of the removed `agent-bubblewrap-*` jail
wrappers). The entry scripts are
agent-agnostic: the resolved kind, command and arguments reach them
as `MYSBX_AGENT_*` env, and `herdr` starts that agent in the
relocated workspace's root pane, `workmux` in a vertical split below
the dashboard. The default `null` starts none, and `tmux`, `aoe` and
`orca` ignore the env either way.

In a detached run (`mysbx --detach`/`--detachable`,
[`docs/design/detach.md`](docs/design/detach.md)) the entry does not
end with its client: detaching the inner multiplexer (`prefix d` in
tmux and workmux, quitting the aoe TUI, leaving the herdr client)
prints `session still running — Enter: reattach, q: end the sandbox,
^\: detach mysbx` and the run keeps going. Enter reattaches, `q`
ends the sandbox, and the run also ends once the multiplexer has no
session left. Foreground runs are unchanged: the entry execs its
client and its exit code is the run's (detach.md B7).

On myconfig hosts the host-wide default is
`myconfig.ai.mysbx.config.multiplexer`; which multiplexers are
*available* follows from the packages the host carries
(`myconfig.ai.mysbx.{tmux,workmux,herdr,aoe,orca}.package`). The workmux
value is wired by
[`modules/myconfig.ai.dev/myconfig.ai.workmux/mysbx.nix`](../modules/myconfig.ai.dev/myconfig.ai.workmux/mysbx.nix) —
the mysbx sibling of the bubblewrap-jail (`jail.nix`) and microVM
(`sandbox.nix`) workmux tiers — which switches
`myconfig.ai.mysbx.workmux` on wherever `myconfig.ai.workmux` and
`myconfig.ai.mysbx` are both enabled (which also makes `"workmux"` the
default of `config.multiplexer`), and hands mysbx the in-sandbox workmux
configuration (with the *plain* agent binaries: the sandbox is already
the sandbox).

`workmux add` creates its worktree in the `<repo>__worktrees` sibling.
An interactive `mysbx` run creates that directory when it is missing
(reporting `## created:`) and binds it rw implicitly, discovered per run
like the repo and git metadata binds; `run -- CMD` and `--dry-run`
create nothing, so they keep the narrow sandbox. A symlink or a stray
file at that path is a refused run. A `--session NAME` run creates its
OWN worktrees directory instead (`<sidecar>/clones/NAME__worktrees`) and
binds it at the same `<repo>__worktrees` path, so a session never
reaches the host's worktrees. A sidecar `[[mounts]]` entry is therefore
only needed to bind a worktrees directory that lives somewhere else.

## The sandbox identity variables (`MYSBX_BACKEND`, `MYSBX_MULTIPLEXER`, `MYSBX_HOST`)

Every sandbox exports environment variables that say what it is
(bd myconfig-3nn, bd myconfig-5wf) — the machine-readable answer to
"which backend am I confined by, which multiplexer was I built for,
and which physical machine am I running on?":

- `MYSBX_BACKEND` — the backend selected for this run
  (`bubblewrap`, `podman-gvisor`, `podman-krun`, `nono`, `krun`), the
  merged value of `backend` (a `--backend` flag writes the same slot).
- `MYSBX_MULTIPLEXER` — the multiplexer the configuration selected
  (`tmux`, `workmux`, `herdr`, `aoe`, `orca`, `none`), the merged value
  of `multiplexer` — the CONFIG's choice, so a one-shot
  `mysbx run -- CMD` reports it even though it starts no session.
- `MYSBX_HOST` — the OUTER host's hostname (bd myconfig-5wf), read
  from the libc UTS namespace at run start. The sandbox's own
  hostname is backend cover and names nothing: bubblewrap keeps the
  host's, the podman variants pin `mysbx`, a krun guest has the VM
  kernel's. Omitted when the outer host has no name.

All three are infrastructure, set after `[env]` like `HOME` and `PATH`
(`docs/design/config.md` D14): a config layer that spells them out
shows up in the `--dry-run` audit but never reaches the payload — the
values always match the configuration and the machine that produced
the sandbox, on every backend (bubblewrap's `--setenv`, the podman
backends' `--env`, the nono payload-env segment, and the krun
manifest's env block).

## The network configuration variables (`MYSBX_NETWORK`, `MYSBX_EGRESS_PROXY`)

Next to the identity variables, every sandbox exports its own
connectivity story (bd myconfig-w44l), so an agent reasons about
egress from the environment instead of probing (dialing hosts to
see what is refused):

- `MYSBX_NETWORK` — the merged `network` value (`none`,
  `proxy-only`, `shared`, [`docs/design/config.md` D20](docs/design/config.md)),
  set after the identity block on every backend.
- `MYSBX_EGRESS_PROXY` — on a `proxy-only` run of the bwrap-built
  tiers (bubblewrap, nono): the in-sandbox relay's loopback
  listener (`http://127.0.0.1:<litellm port>`), the ONE endpoint
  the profile grants. Unset on every other policy and backend.

Both are infrastructure like the identity variables: a config
layer that spells them out shows up in the `--dry-run` audit but
never reaches the payload.

An in-sandbox pi session does not even have to read them: the
`/mysbx-inform` skill (bd myconfig-a2nj; the fragments live in
this repository at `nix/mysbx-inform/` — exposed as the flake's
`lib.mysbxInformFragments` — and each enabled agent harness renders
them at session start: pi via its generated
`myconfig-mysbx-inform.ts` extension, freehand via its sandbox
shim) renders these variables into a per-run skill, so
the agent gets its backend's capabilities, its network policy and
its persistence rules (what survives the run: the repo, the
worktrees sibling, the `state-dirs` store; what does not: the
tmpfs home) as prose — state baked into the skill text, not looked
up at runtime.

## The display channel (`display`)

`display = "off" | "waypipe"` in a configuration layer selects how a
Wayland compositor reaches the sandbox — `off` (the default) for a
headless run, `waypipe` for the per-run waypipe channel
([`docs/design/config.md` D18](docs/design/config.md)). The sandbox is
headless by construction: no compositor socket is bound, no
`$XDG_RUNTIME_DIR` is mounted, no display variable is forwarded.

With `waypipe` selected, mysbx starts `waypipe client` on the
host before the payload execs and wraps the payload in
`waypipe server` inside: the guest display socket is created
at `/mysbx-home/wayland-0` (in the sandbox-home tmpfs, never the host
runtime directory), and the host compositor's socket never enters the
sandbox — the payload talks to a waypipe, never to the compositor. The
channel is per-run: its token directory lives under
`<repo>.mysbx/waypipe/<pid>/`. The guest server runs in multi mode
(one connection per window, it exits with the payload); the host
client accepts every connection and is killed when the mysbx process
it was started for dies. A stale token directory is swept by the next
waypipe run of the same repo. Both payload forms carry the wrap —
`mysbx run -- CMD` too, because a command that opens a window needs
the channel just as much as a shell does.

`waypipe` needs a wrapper pin (`MYSBX_WAYPIPE`): a selection this build
did not pin is a refused run naming the variable, never a silently
headless sandbox. On myconfig hosts the pin follows
`myconfig.ai.dev.mysbx.display.package` — setting it to `pkgs.waypipe` is
the host-wide opt-in; the podman-gvisor backend needs waypipe inside
the image too (`podman.waypipe`, threaded and baked automatically).

## Backend availability

Which backends a host carries is an opt-in there too (see
[`docs/design/backends.md`](./docs/design/backends.md) D10): `bubblewrap`
and `nono` are always on; `podman-gvisor` and `podman-krun` ride
`myconfig.ai.dev.mysbx.podman.enable`, the direct `krun` backend
`myconfig.ai.dev.mysbx.krun.enable`, `microvm-qemu`
`myconfig.ai.dev.mysbx.microvm-qemu.enable`, and `microvm-ch`
`myconfig.ai.dev.mysbx.microvm-ch.enable` — all off by default, so a
host that runs only bwrap/nono sandboxes carries none of the
gvisor/podman/libkrun/qemu/cloud-hypervisor closures. A disabled backend is REFUSED
with a message naming the option (`mysbx: backend `krun` is disabled
on this host …`), never fallen back from — for `podman-krun` the gate
is what prevents a silent ordinary-container run via its bare `crun`
PATH fallback.

## Model endpoint under the podman-gvisor backend

The host LiteLLM proxy binds `127.0.0.1` only, and inside a container
that address is the CONTAINER's loopback — the URLs baked into the
mounted agent configurations (`http://127.0.0.1:<port>/v1`) reach
nothing there. Three pieces close that gap, all of them scoped to the
`podman-gvisor` backend; the bubblewrap backend shares the host network
namespace, where the baked URLs are already right.

1. The host runs the shared port-scoped forwarder
   (`myconfig.ai.dev.litellm-forwarder`):
   `0.0.0.0:<forwardPort>` → `127.0.0.1:<port>`, socket-activated, and
   dropped by the firewall on every interface but `lo`. mysbx turns it
   on wherever `podman.image` is set and the host runs LiteLLM. The unit
   carries the same confinement block as the Unix-socket half: a
   destination fence of `localhost` only (`IPAddressAllow`/`IPAddressDeny`),
   the `AF_UNIX`/`AF_INET` families, and a `DynamicUser` with no
   privileges and no home — so a compromised forwarder cannot CONNECT to
   the LAN, the VPN or a cloud-metadata endpoint. Inbound is a different
   path: with `Accept=no` the listening socket belongs to systemd, and the
   forwarder's job for those connections is to relay them to
   `127.0.0.1` — the loopback-only proxy — so the fence bounds what it
   reaches, not who may reach it.
2. The wrapper pins `MYSBX_PODMAN_PASTA_SPEC` as
   `pasta:--map-guest-addr,<address>`
   (`myconfig.ai.dev.mysbx.podman.pastaSpec`), so the container's
   connections to that address land on the host's global address, where
   the forwarder listens. Only services bound to `0.0.0.0` are reachable
   that way — the host's other loopback-only services stay unreachable.
3. The wrapper pins the endpoint as backend environment
   (`MYSBX_PODMAN_ENV`, `myconfig.ai.dev.mysbx.podman.env`):
   `OPENAI_BASE_URL` plus the variables the generated agent
   configurations read — `MYCONFIG_LITELLM_BASE_URL` for pi's provider
   extensions and `OPENCODE_CONFIG_CONTENT` for opencode's provider
   `baseURL` and model defaults. Those pins exist only on this backend's
   `podman run` argv, after the config layers' `[env]` and before the
   sandbox's own `HOME`/`PATH`/XDG variables. The user layer's
   `[env]` itself carries an `OPENCODE_CONFIG_CONTENT` fragment
   naming only opencode's model defaults
   (`myconfig.ai.dev.defaultHugeModel`/`defaultFastModel`), so every
   backend — including the ones that share the host network namespace
   and need no URL repoint — starts a sandboxed opencode session on
   the global default model instead of whatever the mounted host
   configuration carries (see `mysbx-opencode-test`).

No credential travels with them: the proxy this repo configures is
keyless, and API keys reach a sandbox only through
`forwardedEnvVars`.

## Proxy-only network (`network = "proxy-only"`)

The bubblewrap no-key profile (`docs/design/config.md` D20/D28, bd
myconfig-mo3.2). The sandbox's network namespace is empty except one
host channel: the per-run egress broker
(`mysbx-egress-broker`, `MYSBX_EGRESS_BROKER` — required, bd
myconfig-ps3i), which binds one Unix socket inside
`$XDG_RUNTIME_DIR/mysbx-egress/<pid>/`. The run binds that DIRECTORY
read-only at the fixed in-sandbox `/run/mysbx-egress`; only the
socket's FILE NAME is configurable
(`myconfig.ai.dev.litellm-forwarder.unixSocketName`, default
`litellm.sock`, pinned as `MYSBX_EGRESS_SOCKET_NAME`), so a `..` or a
path shape cannot widen the bind. Inside the sandbox
`mysbx-egress-relay` (`MYSBX_EGRESS_RELAY`) listens on
`127.0.0.1:<litellm port>` and forwards every connection to that
socket, so agents keep their baked `http://127.0.0.1:<port>/v1` URLs
while the only reachable endpoint is the host proxy.

The module pins `MYSBX_EGRESS_SOCKET_NAME` / `MYSBX_EGRESS_PORT` /
`MYSBX_EGRESS_RELAY` / `MYSBX_EGRESS_BROKER` wherever
`services.litellm` runs. A `proxy-only` run with a missing pin, or on a
backend that does not enforce the profile, is refused (exit 70) —
never weakened to a shared network. `mysbx doctor` probes the channel
with a `GET /v1/models` — through the per-run broker when the build pins
one — and `mysbx diagnose egress` reads the broker's decision log back:
per run, the channel it opened, the admissions, and the connections whose
upstream was unreachable. It is read-only, so it works after the run
ended and on a host whose forwarder is stopped. The credential rules
(forward-env narrowing, the credential-name refusal, the placeholder) are
in the "Environment" section above and in `config.md` D28. The f13 live
run is in [`docs/egress-validation-log.md`](./docs/egress-validation-log.md).

## Browser automation

`myconfig.ai.dev.mysbx.browser.enable` puts a chrome-family browser
(`browser.package`, `pkgs.chromium` by default) on the sandbox `PATH`
and pins it as `AGENT_BROWSER_EXECUTABLE_PATH` in the generated
`[env]`, so the `agent-browser` CLI — which every tier already carries
through `myconfig.ai.dev.sandboxTools.extraPackages` — drives that
exact build instead of probing the `PATH` or downloading its own
Chrome into the tmpfs home on every run. The same build is pinned as
`PLAYWRIGHT_MCP_EXECUTABLE_PATH`, which is what `playwright-cli`
([`modules/myconfig.ai.dev/skills/playwright-cli.nix`](../modules/myconfig.ai.dev/skills/playwright-cli.nix)) launches: the
host value of that variable names a `/nix/store` path the podman backends
cannot see, so each tier pins its own.

What is installed is the package wrapped by
[`nix/browser.nix`](./nix/browser.nix): it prepends `--no-sandbox`, sets
`FONTCONFIG_FILE` to a `makeFontsConf`-generated config (DejaVu as the
minimal face set, cache in `$XDG_CACHE_HOME/fontconfig`), and
passes every other argument through, keeping the executable's name so
the PATH probes still find it. A chrome-family browser sandboxes its
renderers with a user namespace and cannot do so inside this one —
bubblewrap already holds the payload in a user namespace with
`no_new_privs` — so without the flag it dies at startup. Without the
fontconfig config it dies just as hard LATER: the rootfs carries no
`/etc/fonts`, and a config-less fontconfig makes chromium abort with
`FATAL SkFontMgr_FontConfigInterface: Not implemented` the moment a
page triggers a font enumeration (a `<select>` element does) — the
headless screenshot run of an agent then fails with a browser crash
instead of a rendered page. The layer
given up is one the payload never had; the boundary that matters stays
bubblewrap (or gVisor on the podman backend). Both settings are baked in
because every caller is a machine that spawns the executable with its
own argument list.

It is off by default: the closure is large and a browser is a wide
attack surface, so a host opts in. The `/dev/shm` tmpfs the browser
needs is part of the base binds for every run (bubblewrap's `--dev`
creates none), not something this option adds.

## Integrated coding agents
`pi` ([`programs.pi-coding-agent`](../modules/myconfig.ai.dev/programs/programs.pi-coding-agent/default.nix)) is
the first coding agent integrated with mysbx: on hosts where both features are
enabled it adds its binary to the sandbox `PATH` via
`myconfig.ai.mysbx.extraTools` — on top of the shared
`myconfig.ai.dev.sandboxTools.extraPackages` hook, which mysbx honours
like every other tier — and mounts its home-manager-managed
configuration (`~/.pi/agent/{AGENTS.md,extensions,agents,prompts,themes,keybindings.json}`
and `~/.agents/skills`) read-only below `/mysbx-home`. Of its state
directory `~/.pi` only `.pi/agent/sessions` is persisted, as a
`state-dirs` entry in `<repo>.mysbx/state/`; `settings.json`,
`auth.json` and `trust.json` stay in the tmpfs home, so no pi
credential reaches the sidecar.
`opencode` ([`programs.opencode`](../modules/myconfig.ai.dev/programs/programs.opencode/default.nix)) is wired
in the same way: its binary goes on the sandbox `PATH` and its generated
configuration (`~/.config/opencode` plus `~/.config/mcp`) is mounted
read-only below `/mysbx-home`. Its writable state
(`~/.local/{share,state}/opencode`) is *not* mounted from the host — instead
it is declared as mysbx `state-dirs` (config.md D15) and persists per
repository in `<repo>.mysbx/state/`. The host's own opencode state and
auth files stay out of the sandbox, so a sandboxed session starts
unauthenticated and talks to the local LiteLLM / llama.cpp providers.
Like pi, opencode keeps its sessions and its credentials in separate
paths, so the session state can be persisted without the credentials
following it.

MCP server definitions are not per-agent wiring but part of the same
pattern: they come from home-manager's registry
(`programs.mcp.servers`, the single source of truth), are rendered
into pi's user-level shape by the shared
[`pi-mcp-servers.nix`](../modules/myconfig.ai.dev/programs/pi-mcp-servers.nix) generator
and mounted read-only into the sandbox at `.pi/agent/mcp.json` via
`mkSandboxConfig`'s `extraFiles` — sandbox-only, the host's copy stays
runtime-managed via `pi mcp add`. The mount exists exactly when the
registry renders non-empty content; the `myconfig.ai.dev.mysbx.mcp`
option seeds `programs.mcp.enable` for hosts that install neither
opencode nor claude-code.

`hermes` ([`hermes-agent/mysbx.nix`](../modules/myconfig.ai.dev/hermes-agent/mysbx.nix)) is wired
in the same way, with one deliberate difference: nothing of the host
`~/.hermes` is mounted. hermes keeps `config.yaml`, `.env`, `auth.json`,
`state.db` and `sessions/` in ONE root, so configuration cannot be
separated from credentials there. Instead the `hermes` binary the sandbox
gets is a launcher that seeds a credentials-free `config.yaml` (the LiteLLM
route, placeholder key) into a fresh `$HERMES_HOME` and then execs the
upstream CLI, and `.hermes` is a `state-dirs` entry — so sessions and
memories persist per repository while no host credential enters the
sandbox. On the podman backends the launcher is baked into the image and
`CUSTOM_BASE_URL` points hermes at the forwarded LiteLLM endpoint.

`hunk` ([`programs.hunk`](../modules/myconfig.ai.dev/programs/programs.hunk/default.nix)) follows the same
pattern for the *reviewing* side: on hosts with `myconfig.ai.hunk.enable`
its binary goes on the sandbox `PATH` and `~/.config/hunk` is mounted
read-only below `/mysbx-home`. It needs nothing else — no auth, no state,
no `init` run. Its unconditional companion `tig` is part of the baseline
dev-tool closure in [`nix/mysbx.nix`](./nix/mysbx.nix) instead, next to
`git`.

`playwright-cli` ([`modules/myconfig.ai.dev/skills/playwright-cli.nix`](../modules/myconfig.ai.dev/skills/playwright-cli.nix))
is a tool rather than an agent, and is wired through the shared
`sandboxTools` hook: the binary lands on every tier's `PATH`, while its
skill (and that of the harnesses that would use it) is mounted with the
agent configuration above. Its browser comes from the `[env]` keys of
"Browser automation" — the host value names a store path that is invisible
under the podman backends.

# Supported Technologies
## Already Implemented:
- the NixOS module ships the `mysbx` package **and** the generated user
  config layer (see "Configuration" above)
- bubblewrap — the MVP (phase 1 in [`docs/plan.md`](./docs/plan.md)):
  `mysbx run [--dry-run] -- CMD` and the bare interactive form, driven by the
  user config + sidecar layers, with the bwrap binary, payload shell and
  dev-tool PATH all pinned from the Nix package (see [`nix/mysbx.nix`](./nix/mysbx.nix))
- podman + gVisor — the second backend (bd myconfig-6di.1):
  `backend = "podman-gvisor"` maps the merged config onto a rootless
  `podman run --runtime=runsc`; not yet exercised on a host
- nono (Landlock + seccomp, `backend = "nono"`) — the third backend (bd
  myconfig-6di.2, redesigned as the layered backend of
  [`docs/design/backends.md`](./docs/design/backends.md) D1): bubblewrap
  builds the filesystem view exactly as the bubblewrap backend does, and
  `nono run` confines the payload inside it — Landlock grants derived
  from the resolved layout, plus seccomp and the egress proxy; the
  per-domain/port network allowlist is enforced here and refused on
  backends that cannot (`config.md` D21). Not yet exercised on a host.
## On the Roadmap:
### next:
- the packaged bubblewrap tier is expected to evolve per phase 2 in
  [`docs/plan.md`](./docs/plan.md) (credentials,
  proxy-only egress — the `sandboxTools` integration of phase 2d and the
  per-domain/port allowlist schema of phase 2c are done)
### long term:
- qemu
- microvm

## Relation to other sandboxing methods
The myconfig repo contains several implementations for sandboxing which are all in alpha/beta state and WIP. This repo here has the goal to learn from them and implement the future implementation. The goal is to replace all sandboxing implemented in myconfig.

A feature-by-feature comparison of those implementations against mysbx is in
[`docs/feature-comparison.md`](./docs/feature-comparison.md).
