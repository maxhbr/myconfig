# Design: configuration and the sidecar directory

Status: configuration decision record. Sections marked proposed are not
implemented configuration. See [cli.md](./cli.md) for the command-line
surface and the [current backend comparison](../backend-comparison.md)
for implemented support, known gaps and validation limits.

## Vocabulary

- **repo** — the repository checkout `mysbx` is invoked from,
  `/path/to/the/repo`.
- **sidecar** — the directory `/path/to/the/repo.mysbx/`, next to the repo,
  holding per-repo configuration and state.
- **user config** — `$XDG_CONFIG_HOME/mysbx/config.toml`, host-wide
  defaults.
- **backend** — one of the seven implemented execution paths:
  `bubblewrap`, `nono`, `podman-gvisor`, `podman-krun`, `krun`,
  `microvm-qemu`, or `microvm-ch`.

## Decisions

### D1: Three configuration layers plus flags

1. built-in defaults
2. user config — `$XDG_CONFIG_HOME/mysbx/config.toml`, with its
   own `parent` chain loaded first (D29)
3. in-repo config — `<repo>/.mysbx/config.toml`, read only after the
   operator accepted its hash (D38); no `parent` chain
4. sidecar config — `<repo>.mysbx/config.toml`, with its own
   `parent` chain loaded first (D29)
5. command-line flags

Later layers override earlier ones, under the per-key merge rules
(D7, D38).

Some flags are per-invocation overrides of one config key rather than
inputs of their own (`--multiplexer`, cli.md D14; `--backend`, cli.md
D18); the CLI is then the outermost, strongest layer for exactly that
key, for THIS run only — nothing is written, and the next run reads
the layers alone. One flag redirects a whole layer's FILE instead of a
key (`--config`, cli.md D31): it replaces where the sidecar layer is
read from — the file it names becomes the sidecar layer, with the
sidecar layer's full trust — while the sidecar directory and every
other layer stay as derived.

### D2: The sidecar lives outside the repo

The sidecar is a sibling directory `<repo>.mysbx/`, not `<repo>/.mysbx/`.

Rationale:

- It is not part of the repository, so it never has to be gitignored and
  never leaks into commits, diffs or clones.
- It is outside the sandbox's writable repo mount, so a compromised or
  confused workload inside the sandbox cannot rewrite its own confinement
  configuration.

Consequence: the sidecar path depends on the repo path; moving a checkout
orphans its sidecar. Accepted — the sidecar holds only reproducible
configuration and disposable state.

### D3: Configuration inside the repo is untrusted

Anything under the repo is content the sandbox can write, and the
untrusted content does not decide the configuration by itself. The
one file that does, `<repo>/.mysbx/config.toml`, is read only after
the operator accepted its exact bytes (D38): the acceptance record
is the marking that turns untrusted repo content into a configuration
layer, and any edit invalidates it.

### D4: TOML, declarative, no code

Configuration is TOML. It declares *what* is available in the sandbox, never
*how* to obtain it — no hooks, no shell snippets, no scripts. Rationale:
config that can execute is config that can escape.

### D5: What the sidecar config decides

- additional host paths mounted into the sandbox (`[[mounts]]`), with mode
  (each written absolute, `~/…`, or relative to the sidecar's own
  directory — see D8)
- which external git metadata directories may be bound (`git-dirs`,
  see D13): the approval list for the targets a repo's `.git` FILE
  points at
- which sandbox-home subdirectories persist across runs
  (`state-dirs`, see D15): entries backed by the sidecar's `state/`
  tree
- the backend and its resource limits (`memory`, `cpus`, `pids-limit`,
  `scratch-size`,
  see D23)
- the store a VM run mounts at `/nix` (`store`, see D26): the host
  store shared read-only, or the guest-own baked disk — the narrowing
  the sidecar may preselect for a repo, exactly like `backend`
- nested virtualization for a `microvm-qemu` run (`nested-virt`,
  see D27): whether the guest gets hardware virtualization and its
  own `/dev/kvm` — opt-in, honored by exactly one backend
- network policy (`network`, one key with `"none" | "proxy-only" |
  "public" | "shared"`; `true`/`false` stay aliases of
  `"shared"`/`"none"`, and `"shared"` is the default through the
  backend's transport). D21's allowlist keys are enforced on nono
  and, under the E7 pairing, through the broker on every backend
  whose profile channel terminates at one (bubblewrap,
  podman-gvisor and the three VM transports since bd
  myconfig-ger7 — n8kv.2 C7a); D20's
  `"proxy-only"` profile is enforced on the default-deny tiers
  (bubblewrap, nono, podman-gvisor, microvm-qemu, krun,
  microvm-ch) and refused elsewhere; fvi's `"public"` profile (the broker's deny-set lane)
  is enforced on bubblewrap only.
- environment forwarded into the sandbox (`[env]`)
- nix settings forwarded into the sandbox (`[nix]`, D24): rendered as
  the sandbox's `NIX_CONFIG`
- which terminal multiplexer the interactive payload is
  (`multiplexer`, see D17) — the one key where the sidecar overrides
  the user config's value outright, because it grants no host access
- which launcher the run must start through (`profile`, see D30):
  the repo may demand its `mysbx-<profile>` launcher, and the
  start-time gate refuses every other invocation (sidecar wins over
  the user layer, exactly like `backend`)

It does not decide the repo itself: the repo is implicit and always mounted
read-write (see D13).

### D6: What the user config decides

Host-wide defaults, in particular which host (agent) config files are
exposed inside the sandbox — credentials and tool configuration that belong
to the user, not to a repo. It may also pre-approve external git metadata
host-wide (`git-dirs`, D13) — e.g. a checkout root under which every
worktree's metadata is acceptable. Keeping them here means they are declared once,
so they are there in every sandbox, whatever a sidecar says (see D7).

On myconfig hosts the user config is not hand-written: the NixOS module
(`../../default.nix`) generates `~/.config/mysbx/config.toml` from the
`myconfig.ai.dev.mysbx.config` option, with a read-only baseline for the
host tool config this repo manages, written with the `~/` prefix
(`~/.config/{git,ripgrep,bat,fish}`) so the generated file needs no
home-directory lookup at build time — mysbx expands it at run time (D8).
Each entry carries an explicit `dest` under `/mysbx-home` (review-2
item 6): inside the sandbox `HOME` is `/mysbx-home`, so a config bound
at its host path would be invisible to the tools that want it. A NixOS
assertion refuses any entry that would still land inside the host home,
in every spelling D8 allows. The generated `[env]` additionally carries
`RIPGREP_CONFIG_PATH` pointing at the mounted ripgreprc (review-3 item
6): the sandbox clears the host variable (`--clearenv`, and it is not
in the forwarding allowlist), so the mount alone would leave ripgrep
running with its defaults — the variable is the activation, and the
module sets it only when Home Manager itself enables ripgrep with
arguments, so it never points at a file that does not exist. A
hand-written user config outside myconfig must reproduce the
`[env]` entry itself — the mount alone is inert, and mysbx will not
invent a variable the config never set. The generated `[env]` carries
one further baseline entry, `GIT_EXTERNAL_DIFF` (bd myconfig-kvo): the
mounted `~/.config/git` includes the host's `diff.external` — on a
difftastic host that sends every `git diff` through the structural diff
renderer, whose output agent payloads cannot parse (and whose binary
is only reachable by its host store path). The baseline pins
`GIT_EXTERNAL_DIFF` — which overrides `diff.external` — at a wrapper
from the mysbx package closure that renders the DEFAULT unified diff,
so `git diff` inside the sandbox behaves like a stock git. It is set
exactly when Home Manager activates difftastic's `diff.external`
(`programs.difftastic.enable` + `git.enable` with the `external`/`both`
mode), so a host whose git already uses the default diff gets no entry.
Other modules extend it by appending to `myconfig.ai.dev.mysbx.config.mounts`.
Outside myconfig the file stays an ordinary hand-written file; mysbx itself
knows nothing about where it came from.

Tool modules that mount **home-manager-deployed configuration** (config
files written into `~` by Home Manager, i.e. `home.file`/
`xdg.configFile`) use the shared library
`../../nix/sandbox-config.nix` (`mkSandboxConfig`): it builds one
self-contained store tree of dereferenced REAL-FILE copies of the
mounted subtrees from Home Manager's merged `home.file` — the single
source of truth, so the sandbox copies cannot drift from what the host
deploys — and returns the `[[mounts]]` entries binding those subtrees
read-only below `/mysbx-home` (D14). Real files are required because
Home Manager deploys `home.file` entries as symlinks into its
`<hash>-home-manager-files` generation tree, whose leaves may symlink
into package store paths: under the podman-gvisor backend — which mounts
nothing from the host /nix/store — such a two-hop chain dangles inside
the container, and a tool would start with almost no configuration
(observed with pi, bd myconfig-576). Since bd myconfig-ooh this is the
sanctioned way for a tool integration to mount its config
(pi-coding-agent, opencode and rtk use it); a subtrees list is all a
caller states.

### D7: The sidecar config is trusted; mounts come from every layer

The sidecar `config.toml` is **trusted**, at the same level as the user
config. Rationale: it is not repo content. It lives *outside* the repo
(D2), is not exposed by default, and writable mounts covering its
policy path are refused. An explicit read-only mount remains allowed.
The person who wrote it is the operator who
chose to clone this repo and work on it — the same person the user
config belongs to. A plain file in the operator's own filesystem does
not need a second file in the same filesystem to bless it.

So **`[[mounts]]` is a direct declaration in any layer**: a sidecar
entry may name any host path, in either mode (`ro` and `rw` alike), and
needs no covering entry in the user config — which may be absent
entirely. The lists simply concatenate: the user config's entries
first, then the in-repo config's (D38), then the sidecar's — each in
its declaration order. Nothing is sorted and nothing is deduplicated.
When layers name the same path with different modes, **every bind is
emitted and the later one wins inside the sandbox** — bubblewrap applies binds in
argv order (see `cli.md`/`bwrap.rs`), and mysbx does not second-guess
that: `--verbose` shows every entry with the layer that declared it, so
the effective result stays readable.

This replaces the earlier "the sidecar may narrow, not widen" rule,
which required every sidecar mount to sit at or below a user-config
grant and forbade `ro` → `rw`. That rule made the common case — a repo
that needs one adjacent directory, with no user config on the machine —
fail with an error telling the operator to grant the path to themselves
first. **The security claim of mysbx does not rest on a mount
allow-list** but on the shape of the sandbox itself (D9): a fixed base
table, a tmpfs `/tmp`, no `/run`, no host `$HOME`, a cleared
environment, and nothing from the host filesystem inside unless a
trusted config declared it. Removing the cross-layer grant check does
not weaken that claim; it only stops one trusted file from having to
ask another for permission. (The question this rule left open — how a
repo requests access the user config does not grant — is answered by
this decision: it declares it in its own sidecar.)

**User entries are mounts, not offers** (review-2 item 6). A
`[[mounts]]` entry in the user config is mounted in every sandbox of
that user; a sidecar changes nothing about it. Dropping a user mount
for one suspicious repository stays an open question (a per-repo
opt-out); the user config is the place to make that call today.

What the sidecar still may **not** do:

- **`[env]`**: it may introduce variables the user config never
  mentions (an invented variable is a value the repo already
  controls), but it may not override a variable the user config sets —
  overriding is how a repo would redirect a tool at something the user
  did not choose, and the user config is the more global statement. A
  variable set by the IN-REPO config is a different matter: the
  sidecar may override it (D38 — the sidecar is the operator's
  per-repo layer over repo content).
- **`network`**: the sidecar may pick a STRICTER value than the user
  layer — `"shared"` → `"proxy-only"` → `"none"` — never a wider one;
  a value wider than the user layer's is a `NetworkUpgrade` error.
  `network` is a host-wide policy switch with no per-entry
  granularity: a user who denied the network host-wide means it for
  every sandbox, and a repo re-enabling it is exactly the thing that
  switch exists to prevent. D20 records the three-value order and the
  merge rule.

`backend` passes through from whichever layer named it (the sidecar
wins when both do, per the layer precedence of D6); it is not an access
question. `--backend <name>` (cli.md D18) overrides the merged value
for one invocation — the CLI as the third, strongest layer of D1 for
this key — and accepts exactly the same set, so an unknown name is a
refused run (`70`) whichever layer — or flag — said it.

`git-dirs` (D13) works the same way as mounts in the two trusted
layers: an entry in the user config or the sidecar approves external
git metadata — while the in-repo layer's entries are validated but do
NOT approve (D38: repo-writable content must not grant its own
binds). What that does NOT do is let the
repository approve itself: the `.git` pointer inside the repo grants
nothing, a run records nothing (it creates nothing at all — cli.md
D13), and turning a discovered directory into an approval is an
explicit `mysbx init` (D12) that prints every path it records. That "cannot write the policy" is
enforced, not assumed (review-3 item 3): an `rw` mount — or the repo
bind, or a git dir — whose source contains the sidecar config or the
user config is refused with a policy-file error, because a policy
file the sandbox can write steers the NEXT run of itself:
`git-dirs` approvals can be added, the `.git` pointer rewritten to
match. Read-only mounts of the sidecar stay allowed (reviewing it
from inside the sandbox is legitimate; `ro` cannot write it in place).

What counts as "contains the config" is the whole PATHNAME, not only
the file the pathname currently resolves to (review-4 item 1). mysbx
finds its policy by walking a path, so every directory entry on that
walk decides which file the next run reads — including the final entry
and any symlink in between. Home Manager generates
`~/.config/mysbx/config.toml` as a symlink into the immutable
`/nix/store`: a writable bind of the directory holding that symlink
cannot touch the store target, but it can unlink the symlink and put a
policy of the payload's own there. Both halves are therefore guarded —
the resolved target *and* every traversed directory entry — and a
writable source covering either is refused.

Protection that is independent of the config layers and keeps holding:
no mount `dest` may overwrite a protected sandbox path (`/`,
`/nix/store`, `/usr/bin`, `/proc`, `/dev`, `/etc/localtime`, `/tmp`,
`/run` — see D8 and `bwrap.rs`), no `dest` may hide an earlier mount or
resolve through writable content, and the repo root itself may not be
`$HOME`, a directory CONTAINING `$HOME` (review-4 item 2 — the repo is
bound `rw`, so a marker above the home would expose the whole home) or
`/` (`repo.rs`), and no mount source may be — or lie below or above —
the runtime root `$XDG_RUNTIME_DIR/mysbx`, the registry of detached
runs (detach.md B8).

### D8: Paths are resolved eagerly, to absolute paths

A `[[mounts]]` host path may be written in three ways:

- **absolute** — taken as written;
- **`~/…`** — expanded against the invoking user's `$HOME`. Only the `~/`
  prefix is supported: `~` alone and `~user/…` are schema errors, because
  "another user's home" is a passwd lookup this tool deliberately does not
  do;
- **relative** — resolved against the directory of *the config file that
  declared it*. The same string therefore means `~/.config/mysbx/state`
  in the user config and `<repo>.mysbx/state` in a sidecar config; a
  sidecar path never resolves against the user config's directory.

`..` is allowed in every form: canonicalization resolves it, so what is
mounted is the real target of a `~/…`, `../…` or symlinked spelling,
not the spelling itself.

The canonicalization also records the source KIND (bd myconfig-2pv):
directory versus single regular file. bubblewrap binds both the same
way, but nono's Landlock grants differ — a file dest needs
`--allow-file`/`--read-file`, a directory grant on a file path is
refused by nono (the original probe is bd myconfig-2pv). The kind never widens anything: it is
metadata of the resolved source, re-derived on every load.

Resolution and canonicalization happen when the config is loaded, before
the merge and before the backend starts. Broken paths fail fast with a
clear error — naming the file, the path *as written* and, when it
differs, the resolved path — instead of producing a sandbox with a
silently missing mount.

Parsing itself stays string-level and knows nothing about `$HOME` or the
file it is reading (`mysbx-rs/src/config.rs` stores the path verbatim);
`mysbx-rs/src/merge.rs` owns the resolution, because it is the only place
that knows both. Resolution runs on the **host**, before the backend is
executed, so the sandbox's own (cleared) environment never influences it.

`dest` is the exception: it stays absolute-only. It names a path in the
sandbox's filesystem view, where there is no host home to expand and no
config file to be relative to, and it is never canonicalized against the
host.

A `dest` may also not lie **below a writable bind** — the repo work
tree, a git metadata directory, an `rw` mount, or a `ro` alias of any of
those (review-2 item 2). bubblewrap resolves a destination against the
sandbox it has built so far and follows symlinks in its parent
components, so a symlink planted in writable content
(`<repo>/jump -> /`) redirects the bind to any path, protected ones
included. mysbx cannot see that: canonicalizing the dest on the host
would model the wrong tree and would race with the payload. The whole
class is refused instead.

A `ro` bind stays usable as a parent — the sandbox cannot rewrite host
state it only reads — **unless it re-exposes content that is writable
elsewhere in the sandbox**: `ro` stops writes through that bind, not
writes to the same host inode through the repo bind next door, so a
`ro` mount of a path inside the repo (or inside an `rw` mount) counts
as writable too. "Inside" holds in both directions (review-3 item 1):
an `ro` alias of a tree that *contains* the repo, or a parent of an
`rw` mount's source, exposes the same planted symlinks through the
wider window. The analysis is therefore order-independent — the
declaration order of the mounts does not matter, only the composed
writable set does — because the symlink is exploited on the *next*
run, when the order is identical. The tmpfs `$HOME` stays seedable
(D14): bubblewrap creates it empty in the same run, so nothing can
have planted a symlink in it.

### D9: A strong accident barrier, a moderate malice barrier

The MVP's base is deliberately permissive: the network is shared by
default (`network = "shared"`, its `true` alias included) and the
backend base exposes the usual tool environment. The claim is
therefore **not** deny-by-default confinement — it is the one the
sandboxing ladder already makes for its bubblewrap tier: *a strong
accident barrier and a moderate malice barrier*. A sandboxed process
cannot stumble into host state it should not touch, and an attacker
inside the sandbox does not trivially escape — but the shared network
and the permissive base are real exposure, and the doc says so instead
of overstating the confinement. The `network = "proxy-only"` profile
(D20) and `network = "none"` are the narrower settings; each is opt-in
per layer, never the default.

The filesystem view consists of the backend's fixed infrastructure plus
approved workspace, Git metadata, worktrees, state and configured
mounts. The fixed infrastructure is significant: bubblewrap/nono expose
the whole host store read-only; Podman uses an image-owned store; direct
VMs select host or baked store (D26). The enclosing VM launcher still
sees the whole host store for runtime dependencies. These are not
per-path grants in `[[mounts]]`.

Additional host paths must come from trusted configuration, the
hash-accepted in-repo config (D38), or the workspace rules: the repo
itself (D13), approved external Git metadata,
the `<repo>__worktrees` sibling and explicit mounts. An interactive run
can create the worktrees sibling under the narrow rule in D13; a
one-shot or dry run does not. New backends must preserve these rules.

"Declared" means: written in one of the configuration files — the
two **trusted** ones (D7), the user config and the repo's sidecar,
both outside the repo work tree and guarded against writable
exposure — or the in-repo `<repo>/.mysbx/config.toml`, which is repo
content and participates only after the operator accepted its hash
(D38). An explicit read-only view can be declared. The claim
is *not* that a per-repo file can only reach what a host-wide file
pre-approved; it is that the sandbox contains nothing the operator did
not write down, and that the base table itself (tmpfs `/tmp`, no
`/run`, no host `$HOME`, `--clearenv`) is not configurable at all.

### D10: The sidecar also holds state

Beside `config.toml`, the sidecar has room for backend state, caches and
mounts standing in for host directories (e.g. `~/.local/share`). State is
disposable: deleting the sidecar and re-running `mysbx init` must yield a
working setup again. `state-dirs` (D15) is the schema's way to ask for
exactly that: each entry's backing store lives at `<sidecar>/state/`.

### D11: Strict parsing, hand-rolled TOML subset

The parser is hand-written (`mysbx-rs/src/toml.rs`), because the crate stays
zero-dependency (see cli.md D5). It covers key/value pairs, dotted and
quoted keys, tables, arrays of tables, basic and literal strings, integers,
floats, booleans, arrays and inline tables. Multi-line strings and datetimes
are rejected with a located error rather than misparsed.

Loading is strict (`mysbx-rs/src/config.rs`): unknown keys, wrong types,
unknown enum values (`mode` other than `ro`/`rw`) and missing required keys
are errors, never warnings. Rationale: a sandbox built from a
half-understood configuration has unknown confinement, which is the one
failure mode this tool must not have.

The example configurations in `mysbx-rs/tests/assets/` are part of the
specification: `valid/` shows what users may write, `invalid/` pins down
what must be rejected. `valid/full.toml` uses every key of
`Config::KEYS`, and `valid/minimal.toml` is a copy of what `mysbx init`
writes (D12); both are held to that by `tests/config_parse.rs`.

### D12: `mysbx init` is idempotent

`init` creates the sidecar and a default `config.toml`. Re-running it never
overwrites an existing `config.toml`; it reports what already exists.

It is also the *only* way a repository becomes usable: a sandbox run
creates nothing and refuses an uninitialized repository (cli.md D13).
The one other command that writes this file is `mysbx edit` (cli.md
D12), whose purpose is exactly that file.

**The template documents the whole schema.** Every top-level key of
`Config::KEYS` (`mysbx-rs/src/config.rs`) appears in the fresh file as a
commented example with the decision that owns it, so an operator can see
what exists without reading these docs first. Commented keys decide
nothing: the only active line is the `multiplexer` value `init` records
from the user layer (D17). A key added to the parser but not to the
template fails `tests/cli.rs`
(`init_template_documents_every_schema_key`), which compares the template
against that list. The root keys are emitted before the `[env]`/`[nix]`
table headers — a root key written after one would belong to that table.

### D13: The repo is implicit

The repo is the repo the sidecar belongs to. It is always mounted
read-write, at its real host path, inside the sandbox — and it is not
expressible in configuration: the schema has no repository table (a
`repo` key at top level is an unknown key and therefore a schema error,
D11).

**This is the default workspace mode, `live`.** A named **clone
session** exists beside it as the opt-in alternative (`--session NAME`:
an isolated clone under `<sidecar>/clones/NAME`, bound rw at the repo's
own path while the host repo is not mounted at all) — decided in
[workspace.md](./workspace.md), which owns the session lifecycle, the
mount rules of a clone run and the `session fetch` / `session merge` /
`session push` / `session diff`
handoff. The live mode above is unchanged by that decision and stays
the default.

Rationale: the sidecar is named after the repo (`<repo>.mysbx/`, D2), so
the repo path is already fixed by where the sidecar sits. A config that
could name a different repo would create a contradiction class between the
sidecar's location and its content — two sources of truth for "which
checkout is this sandbox for", of which only one is visible in the
filesystem layout. Making the repo inexpressible removes that class
entirely; the only way to point `mysbx` at another checkout is to stand in
it (cli.md D1).

When the repo root carries a `.git` FILE (linked worktree, submodule),
the git metadata that file points at is part of the repo's own data:
the gitdir and, when a `commondir` file names one, the common dir are
discovered with the repo, listed in the report, and are inexpressible
in configuration: a mount that would cover them is refused like one
that covers the repo root.

The workmux `<repo>__worktrees` sibling is bound rw the same way — and
a run that starts an **interactive session** creates it when it is
missing, so the bind it makes has a source. The creation is the second
deliberate exception to "a run creates nothing" (cli.md D13), and it is
narrow on purpose:

- it happens before the argv is built, so the sibling is bound like the
  repo and `workmux add` / `git worktree add` work inside the sandbox
  instead of failing on an unbound path,
- it happens only for a run that starts a session — the bare
  interactive form. `run -- CMD` is a one-shot (cli.md D11) and
  `--dry-run` is side-effect-free (cli.md D9): both create nothing and
  keep the narrow sandbox of a checkout without a sibling,
- it never replaces what it finds: a symlink or a stray file at that
  path is a refused run naming the path (the sibling is bound rw, so a
  link would hand the payload whatever it points at),
- a **clone run** creates no such directory next to the host repo at
  all: it gets its own, `<sidecar>/clones/NAME__worktrees`, bound at
  the same `<repo>__worktrees` path (workspace.md D3).

A sibling the run did not create — a `run -- CMD`, a `--dry-run`, or an
operator's own directory — keeps its pre-existing meaning: its content
is whatever the operator put there. The bind is guarded exactly like the
repo's: a mount covering it is refused, a dest below it is refused, and
a sibling that contains the home directory is refused at resolution.
With the sibling bound, the herdr entry points herdr's worktree root at
it too (D17), so every multiplexer that can create worktrees uses the
same registry.

**The session's own sibling.** A `--session NAME` run binds
`<sidecar>/clones/NAME__worktrees` rw at the host's
`<repo>__worktrees` path — path identity, exactly as the clone is bound
at `<repo>` — so a session's worktrees look like the repo's own to the
tools inside, and the host's worktrees stay unreachable from a session
(workspace.md D3). It is created with the clone on the first session run
and removed with it by `session destroy`.

**The pointer itself grants nothing (review-2 item 1).** The `.git`
file lives *inside* the repo, so it is content the sandbox can rewrite
(D3) — treating it as a mount specification would let a repository
name any host directory and have it bound read-write (`gitdir: /`,
`gitdir: $HOME`). The metadata is therefore bound only when all of
these hold:

- the target resolves to a directory that *looks* like git metadata
  (`HEAD` and `refs/`); anything else is ignored, and `git` inside the
  sandbox gives the authoritative error,
- it is neither `/`, nor the home directory, nor an ancestor of either,
  nor a directory containing the repo root — refused at repo
  resolution, hard, because no configuration can make those safe,
- it is not related to a protected sandbox path (the base table of
  `plan.md`): a git dir under `/tmp`, say, would land inside the
  sandbox's own tmpfs,
- and it is **approved**: at or below an entry of the `git-dirs` list
  of a *trusted* layer — the user config or the sidecar, both of which
  live outside the repo and are unreachable from inside the sandbox
  (D2).

An **explicit** `mysbx init` records what it discovered into the
`git-dirs` list of the fresh sidecar config and prints every recorded
path, so the common worktree/submodule case works without hand-editing
while the trust decision stays an operator action, written to a file
the repository cannot rewrite. A run itself records nothing, because it
creates nothing: an uninitialized repository is refused with the
`mysbx init` hint (cli.md D13), and `mysbx edit` writes the template
without approvals. A first contact with a freshly cloned repository can
therefore never turn that repository's own pointer into an approval. A
`.git` file edited *later* points somewhere unapproved and is refused,
with the offending path named.

The sidecar itself is never approvable as git metadata, in either
direction (a pointer at it, or at anything containing or inside it):
binding it would hand the payload the file that decides what may be
bound at all.

The explicit-after-the-fact form of that trust decision is `mysbx init
--approve-git-dirs` (review-3 item 5): against a config that exists
without approvals — written by `mysbx edit`, by hand, or by an `init`
that ran before the checkout became a linked worktree — it adds the
discovered-but-unapproved entries —
idempotently, and never touching anything but the `git-dirs` list.
It is additive, not reverting: an entry an operator deliberately
REMOVED is rediscovered on a later run, so re-running the flag
re-approves it — the flag is the operator's word each time it runs.
Plain `init` (D12) never touches an existing config at all, which is
what keeps a deliberately removed entry removed until the operator
says otherwise.

The edit itself is a TABLE- and STRING-aware splice (review-4 item 3,
`toml.rs::add_git_dirs`), not an append: TOML never returns to the root
table, so a `git-dirs` line written at the end of a config that ends in
`[env]` would be an `env.git-dirs` key and one written after
`[[mounts]]` a mount field — both rejected by the strict parser on the
next run. A missing key is therefore inserted before the first table
header (below any comment block documenting that table), an existing
one is recognised in both its bare and its quoted spelling and only at
the top level, and `]` or `#` inside a quoted path is read as data, not
as structure. The rewritten document is validated with the real parser
before it replaces anything, and the replacement is a temp-file +
`rename(2)`, so an interruption can never leave a truncated policy.

## Non-goals

- No global registry of sandboxes; the filesystem layout *is* the registry.
- No config-file includes or inheritance chains beyond the layers'
  own `parent` chains (D29) — and none at all in the in-repo layer
  (D38).

### D14: The sandbox has its own `$HOME`, and it is infrastructure

Inside the sandbox `HOME` is `/mysbx-home`, a fresh, empty, writable
tmpfs created with the other base mounts. The host home directory is
still **not** mounted, and the host's `HOME` *value* is never forwarded
(it is not in the forwarded list, plan.md "Environment"). Both
tmpfs-capable backends implement the same row: bubblewrap's `--tmpfs`,
podman's `--mount type=tmpfs,dst=/mysbx-home` — which the container
engines mount before every bind under it (podman sorts user mounts by
destination depth, runsc re-sorts the OCI mounts, both
parents-before-children), so configured `dest`s below the home and
`state-dirs` binds land on top of the tmpfs exactly like on bwrap.
The podman-gvisor backend additionally mounts tmpfs at the two XDG
`.local` parents of the home — `$XDG_DATA_HOME` (`.local/share`) and
`$XDG_STATE_HOME` (`.local/state`) — next to the home tmpfs itself:
runsc creates the missing mountpoint dirs of a bind root-owned, so
a parent that exists only to host a bind is not creatable-in for the
container user and the shell died on its first XDG write below it
(fish `EACCES` on `$XDG_DATA_HOME/fish`). The parent tmpfs mounts are
emitted before every bind too, so `state-dirs` entries below them
still land on top; `.config` deliberately gets none — the ro
host-config seed mount stays the visibly-read-only surface. The one
exception below it is herdr's config/socket dir `.config/herdr`, which
gets its own tmpfs on both podman backends (herdr must create it on its
first start; on krun the virtiofs server behind guest root hits the same
root-owned `.config`). A configured mount or `state-dirs` entry at or
above that path suppresses it.

The row above is the shape of EVERY backend (backends.md D1, bd
myconfig-6di.4): the layered nono backend runs the payload inside a
bubblewrap view — tmpfs `/mysbx-home`, seeded configs and all. The
pure-nono exception that once lived here (a real-`HOME`-path exec
environment with no tmpfs home) is GONE with that first cut.
"The host home is not mounted" is enforced, not merely claimed
(review-3 item 4): a mount source that IS the home (`path = "~/"`, or
a symlink resolving to it) or CONTAINS it (`path = "/home"`, or a
checkout root the home lives below) is refused in any layer, before
grant semantics apply — the merge compares canonicalized paths, so no
spelling slips past. Subdirectories (`~/.config/git`) stay the
supported shape. The NixOS assertion on the generated layer checks the
`dest` side of the same invariant at eval time, with lexical `..`
normalization; the runtime holds both.

Rationale, in the order the constraints bite:

- **Something must be there.** With `--clearenv` and no `HOME`, `cd ~`
  fails with `bash: cd: HOME not set`, and git, shells and editors that
  derive paths from `$HOME` fail or write to `/`. An unset `HOME` is not
  a confinement property, it is a broken sandbox.
- **Not the host home.** Mounting it would hand the payload `~/.ssh`,
  `~/.aws` and every agent credential in one bind — the exact thing the
  base table refuses. Exposing *parts* of the host home stays what it
  was: an explicit `[[mounts]]` entry of any layer (D6/D7 — the
  in-repo layer speaks only after hash acceptance, D38). Such a mount
  may point its `dest` into `/mysbx-home` to seed dotfiles
  (`~/.gitconfig`); the tmpfs is created
  before the configured mounts, so they land on top of it. Only
  *below* it, though: a `dest` equal to `/mysbx-home` — or an ancestor
  of it, which on component boundaries is `/` alone — is refused
  (review-2 item 5), because such a mount replaces the tmpfs while
  `HOME` still names it, making the report's "tmpfs; the host home is
  not mounted" false. Unlike every other base path, the sandbox home
  is therefore protected in one direction only: its descendants are
  the seeding path, not an attack.
- **Not the repo root.** `HOME = <repo>` would make every tool that
  writes to `~` (shell history, caches, `.gitconfig` edits, agent state)
  pollute the checkout, and would make `~` and the work tree
  indistinguishable to the payload.
- **Not under `/home`.** A path such as `/home/<user>` inside the
  sandbox would mirror a host path that is deliberately absent; a payload
  (or a reviewer of `--dry-run`) could not tell the two apart. The
  literal invariant is worth keeping checkable, so the sandbox home is
  namespaced instead: `/mysbx-home`, on every backend (backends.md
  D1 — the layered nono backend builds the same view). It reads "no
  in-sandbox path under
  `/home/`" — mount *sources* are host paths and may of course live in
  the host home; what must not happen is a `dest` (or `HOME` itself)
  mirroring one. That is why the generated user layer gives its
  baseline mounts explicit destinations under `/mysbx-home` (review-2
  item 6) instead of letting them default to their host path (the
  bubblewrap/podman-gvisor generated layer). The check
  is a NixOS assertion on the generated layer; a hand-written config or
  sidecar can still write such a `dest`, and mysbx accepts it — the
  invariant is a property of what myconfig generates, not something the
  CLI enforces.
- **Ephemeral, except what is declared.** A tmpfs dies with the
  sandbox. Persisting the *whole* home stays refused (it would be a
  host home in disguise); the decided middle ground is `state-dirs`
  (D15): explicitly declared subdirectories are backed by the sidecar
  (D10), the rest of the home stays ephemeral.

**`HOME`, `PATH`, and the TLS trust-anchor variables are not
configurable.** `HOME` and `PATH` name paths the argv
builder itself created — the tmpfs above and the shipped tool closure —
so a layer that repointed them would break the sandbox rather than
configure it. `SSL_CERT_FILE`, `GIT_SSL_CAINFO` and
`NIX_SSL_CERT_FILE` are the same kind of infrastructure when the
wrapper pinned a CA bundle (bd myconfig-938): the bundle is a store
path from mysbx's own closure, and a layer that repointed the
variables at host content would widen the sandbox's trust anchors to
whatever the host has there. All are therefore emitted *after* `[env]`,
and bubblewrap lets the later `--setenv` win: an `[env] HOME` (or
`PATH`, or `SSL_CERT_FILE`) entry parses and appears in `--dry-run`,
but never reaches the payload — mysbx's value always wins (bd
myconfig-7gv). Its argv POSITION may shift when a layer names an
infrastructure variable (the krun environment builder keeps the
first insertion's slot), and no consumer depends on positions.
`--verbose`
marks such an entry `[config, ignored — set by mysbx]` rather than
pretending it applies. This is not an error, on purpose: rejecting it
would turn a harmless (often inherited) config into a hard failure of
every run, and the report already says what happens.

`MYSBX_BACKEND` and `MYSBX_MULTIPLEXER` are the same kind of
infrastructure (bd myconfig-3nn): they report the merged `backend`
and `multiplexer` this run was built from, so an in-sandbox agent
learns its confinement and its session payload from the environment
instead of probing `PATH` side effects. Emitted after `[env]` on
every backend, like `HOME` and `PATH` above.

`MYSBX_HOST` joins them (bd myconfig-5wf): the OUTER host's
hostname, read once per run from the libc UTS namespace
(`gethostname(3)`) — never from any config layer, so a layer cannot
spoof the machine's name. The sandbox's own hostname is backend
cover and says nothing about the physical machine: bubblewrap keeps
the host's name in practice, the podman variants pin `mysbx`, and a
krun guest has the VM kernel's own. `MYSBX_HOST` lets an agent
branch on the physical machine (host-specific runbooks, recording
which of f13/workstation/nas a session ran on). Omitted — never set
empty — when the libc call fails. Emitted with the identity pair,
after `[env]`, on every backend.

`MYSBX_NETWORK` and `MYSBX_EGRESS_PROXY` complete the picture
(bd myconfig-w44l): they report the sandbox's own CONNECTIVITY, so
an in-sandbox agent reasons about egress from the environment
instead of probing (dialing hosts to see what is refused).
`MYSBX_NETWORK` is the merged `network` value (`none`,
`proxy-only`, `public`, `shared`, D20 and bd myconfig-fvi), emitted
after the identity block on
every backend — a layer cannot hide the profile from the agent,
whatever it spells out in `[env]`. `MYSBX_EGRESS_PROXY` names the
egress endpoint a `proxy-only` payload is expected to use — the
in-sandbox relay's loopback listener,
`http://127.0.0.1:<litellm port>` — right after `MYSBX_NETWORK`,
only on the bwrap-built tiers that enforce the profile (D20's
table: bubblewrap, and the layered nono backend); every other
policy and backend leaves it unset, and an unset variable IS the
honest answer. Both are the same infrastructure class as the
identity pair: a config `[env]` entry shows in the `--dry-run`
audit (marked ignored) but never reaches the payload. The
CONNECT-lane `HTTP(S)_PROXY`/`NO_PROXY` variables of a PAIRED run
(egress-connect.md E8, bd myconfig-ew9s; on the podman/VM
transports since bd myconfig-ger7, n8kv.2 C7a, with each backend's
guest-side endpoint spelling) are a different mechanism —
they configure proxy-honoring tools — while `MYSBX_EGRESS_PROXY`
is the announcement of the one endpoint the profile grants.

### D15: `state-dirs` — persisted sandbox-home subdirectories, backed by the sidecar

`state-dirs` is a list of paths **relative to the sandbox home** whose
content should persist across runs:

```toml
state-dirs = [".local/share/opencode", ".local/state/opencode"]
```

For each entry mysbx synthesizes a **host backing store** under the
sidecar (`<repo>.mysbx/state/<entry>`), creates it before the backend
starts and binds it `rw` at `/mysbx-home/<entry>`, next to the repo and
git-metadata binds of D13. The result: a sandboxed agent keeps its
sessions, caches and auth-free state per repository — the state
survives the sandbox, the sandbox still never sees a host-home path.

Why a separate key instead of `[[mounts]]`:

- **The host path is not configuration.** A mount entry names a host
  path a trusted layer approves; a state entry names a *shape* below
  the sandbox home, and mysbx derives the host side from the sidecar
  (D2/D10). The sidecar is where per-repo disposable state lives by
  design — `state/` is exactly the "room for state" D10 reserved.
- **No host-home path can enter the sandbox through it.** The entry
  grammar is deliberately tiny: relative, no `/`, no `~/`, no `.`,
  no `..` (the parser rejects them at the schema edge). Mount paths get
  the D8 forms because they name host trees; a state entry must be
  joinable into TWO trees (the sidecar's `state/` on the host, the
  tmpfs home in the sandbox), and any ambiguous spelling would let one
  of the two joins escape its anchor.
- **The mount guards would fight it.** `check_symlinkable_dests`
  (review-2 item 2) refuses a `dest` below a writable bind; a state
  directory IS a writable bind at `/mysbx-home/<entry>`, so a mount
  dest below it is refused like a dest below the repo — correct, and
  exactly why the state binds are emitted as *implicit infrastructure*
  between the git binds and the configured mounts, not as mounts:
  a `[[mounts]]` entry may never cover or hide them
  (`check_hidden_mounts` treats them like the repo bind).

Layer semantics:

- Every layer declares (`state-dirs` in the user config is the
  host-wide set — the agent state dirs of every sandbox of this user —
  and a sidecar or the in-repo config, D38, adds repo ones). The lists
  concatenate, user layer first; duplicates are dropped (first
  occurrence wins), unlike mounts,
  because two binds of the same entry would target the same backing
  directory and the later could only "win" by pointing somewhere the
  schema forbids anyway.
- **Entries may not nest** (`.local/share` and `.local/share/opencode`
  together are refused, `bwrap.rs::check_state_dirs`): the inner bind
  would land on `<sidecar>/state/.local/share/opencode` — a path that
  exists only as the outer entry's own backing store — making the
  layout ambiguous. Declare only the narrowest entries.

Runtime behavior:

- The backing directories are created (idempotently) after the merge
  and before the backend starts — bubblewrap requires an existing
  bind source. Under `--dry-run` nothing is created; the argv shows
  the would-be sources.
- Creation walks the entry **one component at a time** and refuses any
  component that is not a real directory (`lib.rs::ensure_plain_dir`).
  A symlink is the case that matters: the state tree is the only part
  of the sidecar the payload can write, so it can plant one there
  between two runs, and a plain `create_dir_all` would follow it —
  creating directories outside the sidecar and binding them `rw` at
  `/mysbx-home/<entry>`. That is a host path (the host home included)
  re-entering the sandbox without any layer declaring it, i.e. exactly
  what D9/D14 forbid. The entry *spelling* being unambiguous is not
  enough: the spelling is only half of the path, the filesystem is the
  other half. Refusing fails the run with the offending path named;
  deleting the sidecar's `state/` tree recovers (the state is
  disposable, D10).
- Deleting the sidecar discards the state, on purpose (D10): the state
  is disposable, and the next `mysbx init` (a run after that recreates
  the `state/` tree empty; a run *without* a sidecar config is refused,
  cli.md D13) starts over.
- The report lists every entry with its backing store
  (`state dirs: …`, one `<entry> <-> <sidecar>/state/<entry>` line
  each), and the `home:` line says when part of the tmpfs home is
  sidecar-backed, so "the host home is not mounted" never becomes a
  lie by omission.

Trust: a state directory is writable host state the payload can plant
symlinks in, so it joins the writable sets of the argv guards like the
repo does — a `[[mounts]]` `dest` below a state directory is refused
(`DestBelowWritable`), and the symlink-planting is also why the backing
stores are created symlink-free rather than with `create_dir_all` (see
"Runtime behavior" above).

The same argument runs in the other direction, at config time: a
writable bind (an `rw` mount, the repo, a git dir) whose source is an
**ancestor** of a backing store is refused (`StateTreeWritable`). The
sidecar's `state/` directory holds no policy file, so the policy-file
rule of D7 does not catch it — but its LAYOUT decides where the next
run's state binds come from, which is the same "steers the next run"
property. The backing store itself stays mountable (the payload has it
rw already and cannot rewrite its own parent), and every `ro` view of
the tree stays allowed. The two checks are deliberate belt and braces:
this one names the offending configuration, `ensure_plain_dir` catches
a symlink whatever created it. It is NOT a policy file: the sidecar's
`config.toml` stays the only steered-next-run artifact; `state/` holds
payload data, trusted exactly as much as the work tree.

On myconfig hosts the NixOS module (`../../default.nix`) writes
`myconfig.ai.dev.mysbx.config.stateDirs` into the generated user layer —
per-agent modules append the state directories of their tool (today
opencode's `~/.local/{share,state}/opencode`).

### D16: `workmux` — the interactive payload is a tmux session, on a socket inside the sandbox

**Superseded by D17.** The boolean `workmux` key is gone from the
schema; the multiplexer is now *chosen by name*
(`multiplexer = "workmux"`). Everything below still describes what the
`workmux` choice does and why its socket lives where it does — D17 only
generalizes the switch. Its default socket-isolation intent has the
trusted-configuration exception described in D17.
The key itself is rejected with a migration message naming its
replacement (`config.rs`), so an old hand-written sidecar fails loudly
instead of silently losing its session.

```toml
# what this section describes; today it is spelled
multiplexer = "workmux"
```

Selecting workmux makes the **interactive** payload a
[workmux](https://github.com/raine/workmux) tmux session instead of a
bare shell: mysbx execs the entry pinned by its wrapper
(`MYSBX_MUX_ENTRY_WORKMUX`), which boots a tmux server, bootstraps the
workmux sidebar + dashboard and attaches — the same bootstrap the
bubblewrap-jail tier does in
`../../../modules/myconfig.ai.dev/myconfig.ai.workmux/jail.nix` (`agent-bubblewrap-workmux-tmux`),
expressed here as *configuration* instead of a Nix call site.
`mysbx run -- CMD` is unaffected (cli.md D11).

**The tmux socket lives inside the sandbox, and that is not
configurable.** Its directory is normally `/mysbx-home/.mysbx-tmux`,
in the sandbox home tmpfs (D14); `podman-krun` uses the guest-native
`/dev/shm/mysbx-tmux` instead. The entry creates the socket inside the
sandbox, and `TMUX_TMPDIR` points clients at the same private directory.
The socket disappears when the run ends.

Why not the jail tier's repo-local socket (`<repo>__worktrees/.agent-bubblewrap/socket`)?
Because that is a HOST path, and under mysbx it would be reachable from
every other sandbox of the same repository (and from a tmux client
outside the sandbox, if the directory were ever bound elsewhere). A
tmux server is a command-execution service: whoever reaches its socket
runs processes in the session's namespace. Keeping the socket in the
tmpfs makes "one sandbox, one tmux server" a property of the
filesystem layout rather than of a naming convention.

That isolation is **enforced, not assumed** (`bwrap.rs::check_workmux_socket`):

- `TMUX_TMPDIR` is emitted after `[env]`, like `HOME` and `PATH`
  (D14), so no layer can repoint it at `/tmp/tmux-1000` or at a bound
  host directory — such an entry parses, shows up in `--dry-run` and
  never reaches the payload;
- no mount `dest` may be the socket directory or lie below it (a dest
  AT it would put host content under the socket, a dest below it would
  land inside the directory the tmux server owns); component
  look-alikes (`/mysbx-home/.mysbx-tmux2`) stay mountable, like
  `/usr/bin2` for the base paths;
- no `state-dirs` entry may back it with a sidecar directory (D15) —
  that would turn the socket into a host path shared by every sandbox
  of the repository, so the socket is deliberately not persistable;
- the base table binds no `/run` and gives `/tmp` a fresh tmpfs
  (plan.md), so the host's own default socket directory
  (`/tmp/tmux-<uid>`) does not exist inside the sandbox at all — which
  also covers workmux's *own* sidebar socket, which it derives from the
  tmux socket path and puts in `/tmp`
  (`/tmp/workmux-sidebar-<hash>.sock`, the hash of the tmux socket
  path since workmux 1d5e7da): inside the tmpfs, i.e. per sandbox,
  like the tmux socket itself. On the nono backend that tmpfs
  location is exactly why the unix-socket grant covers `/tmp` for
  workmux (bd myconfig-peo): under the profile's pathname AF_UNIX
  mediation the socket needs its parent dir in
  [`Multiplexer::unix_socket_dirs`], or the sidebar daemon's bind is
  denied and the session boots without its sidebar.

Layer semantics: see D17 — any layer may decide and the later one
wins (sidecar over repo over user; D38).

What the session can and cannot do is partly a consequence of the base,
not of this key: `workmux add` creates a git worktree in the
`<repo>__worktrees` sibling, which is **outside** the repo bind (D13).
When that sibling EXISTS, `repo::resolve` records it and the argv
builder binds it rw implicitly, like the repo itself and the git
metadata directories — implicit infrastructure, discovered per run. A
run that starts an interactive session creates it first (D13), so the
bind is there for every session start; `run -- CMD` and `--dry-run`
create nothing. The dashboard, the sidebar and every pane work either
way — only `workmux add` needs the sibling. A sidecar `[[mounts]]`
entry remains the way to bind a worktrees directory that lives at a
different path.

On myconfig hosts `myconfig.ai.dev.mysbx.workmux.enable`
(`../../default.nix`) makes `multiplexer = "workmux"` selectable; the
generated default is `herdr` (D17). The module supplies the
in-sandbox `~/.config/workmux/config.yaml`, plain agent binaries, and
`MYSBX_MUX_ENTRY_WORKMUX`. The integration lives in
`../../../modules/myconfig.ai.dev/myconfig.ai.workmux/mysbx.nix`. The obsolete `workmux = true`
key is not generated or accepted.

### D17: `multiplexer` — which terminal multiplexer the interactive payload is

```toml
multiplexer = "workmux"   # tmux | workmux | herdr | aoe | orca | none
```

One top-level string key names the **interactive** payload of a
sandbox. It replaces the boolean `workmux` of D16, which could only
say "session" or "no session" while this repo runs several
agent-oriented multiplexers side by side.

| value | payload |
| --- | --- |
| `"tmux"` | plain tmux, one session per repo, on the in-sandbox socket |
| `"workmux"` | the workmux session of D16 (sidebar + dashboard) |
| `"herdr"` | [herdr](https://herdr.dev), the agent multiplexer (`../../../modules/myconfig.ai.dev/programs/programs.herdr.nix`) |
| `"aoe"` | Agent of Empires (`../../../modules/myconfig.ai.dev/programs/programs.agent-of-empires/`), a tmux-based agent session manager |
| `"orca"` | [Orca](https://onorca.dev) (`../../../modules/myconfig.ai.dev/services.orca.nix`), the agent orchestrator — its payload is the Orca **runtime server** (`orca serve`) started inside the sandbox, reached from the Orca desktop/mobile client over the pairing endpoint (the headless-server form of the upstream guide); see the entry script `../../nix/orca-entry.nix` for the display/network/state decisions — **bubblewrap only**, refused on every other backend (bd myconfig-2m8) |
| `"none"` | a plain interactive shell — the pre-D16 behaviour |

**A string enum, not a table, and not a command.** A `[multiplexer]`
table would invite a `command = …` key, and configuration that names a
command is configuration that executes (D4). What a layer may say is
*which of the multiplexers this build carries* runs — the argument
vector belongs to the entry scripts in mysbx's own closure. The value
is validated strictly: anything outside the six names is a schema
error naming the file, the key and the accepted values (like `mode`,
D9/D11).

**Default: `none`.** An omitted key decides nothing (tri-state in a
layer, like `backend` and `network`), and with no layer deciding
the payload is the plain shell. So a host that never mentions the key
keeps a byte-identical argv — the multiplexer is opt-in, and it is the
generated user layer that opts in: on myconfig hosts
`myconfig.ai.dev.mysbx.config.multiplexer` defaults to `"herdr"`
(`"none"` when `herdr.package = null`). herdr rather than a tmux-based
payload, because mysbx is often started from inside a host tmux.

**Layering: any layer may decide, and the later layer wins** (D38
generalizes the rule to three layers: `sidecar.or(repo).or(user)`) —
like `backend`, not like `network`. The trust model that allows it
carries over from D16: the trusted layers are trusted (D7, the
sidecar lives outside the repo, D2), the in-repo layer speaks only
after hash acceptance (D38), and the key grants no host access at all
— it selects one of the payloads mysbx itself carries and adds one
environment variable. Neither the narrow-only rule of `network` nor
the `[env]` override refusal applies. The user config is therefore
the *default* ("what my sandboxes usually start") and the later
layers the *decision* ("this repo wants herdr"), including
`multiplexer = "none"` for a repo that wants a bare shell.

**Availability is checked, never fallen back on.** Each choice needs an
entry from mysbx's own closure, pinned by the wrapper as
`MYSBX_MUX_ENTRY_TMUX`, `…_WORKMUX`, `…_HERDR`, `…_AOE`, `…_ORCA`
(`../../nix/mysbx.nix`). A selection whose entry is not pinned — an
unwrapped build, a host that does not install that multiplexer — is a
**refused run** (exit `70`, the message naming the value and the missing
variable), never a silent plain shell: the operator asked for a
session, and discovering the plain shell after the work happened in it
is the worse outcome (the D16 argument, kept). The refusal is a
configuration error, not an exec failure: it happens while the argv is
built, so `--dry-run` refuses it too and no `bwrap` is started.

**`orca` additionally needs a backend that can run it** (bd
myconfig-2m8): the payload is an Electron AppImage started through
`appimage-run` with its own Xvfb auto-start, and only the `bubblewrap`
backend provides what that needs — the real device set and an
unmediated syscall stream. `nono` would accept the selection and die
mid-startup (its grants cover the mux socket dirs, not the
Electron/X11 socket and syscall surface — the waypipe audit of bd
myconfig-6di.4.6 covered waypipe's syscalls, never Electron's), and
the gvisor image ships no AppImage/Xvfb runtime at all. So
`multiplexer = "orca"` with any backend other than `"bubblewrap"`
is a **refused run** (exit `70`, before the session clone and audited
by `--dry-run`), the same accepted-never-ignored rule the D21
allowlist follows — never a broken half-run discovered after the fact.

**The tmux socket guards do not protect every multiplexer API directory.**
`/mysbx-home/.mysbx-tmux` (`bwrap.rs::MUX_SOCKET_DIR`) is exported as
`TMUX_TMPDIR` for every non-`none` choice, except for the Podman-krun
path below. It is emitted after `[env]`, so configuration cannot repoint
it. D16's guards reject mounts and state entries backing that directory.
Tmux, workmux and aoe use private tmux sockets.

Herdr instead keeps its API sockets and state in `~/.config/herdr`.
That directory is private by default, but
`state-dirs = [".config/herdr"]` is accepted and persists it on
bubblewrap/nono. Podman also suppresses its herdr tmpfs when a configured
mount or state entry covers the directory. Therefore the implementation
does not enforce a blanket per-run API-socket isolation invariant.
This is an exception available to trusted configuration, not an
untrusted-repository escape. Cross-VM host-socket usability is a separate
question.

Orca needs no terminal socket and can persist its profile in
`$HOME/.config/{orca,Orca}` with state entries. `TMUX_TMPDIR` is set for
herdr and Orca too, so plain tmux in their panes uses the guarded socket
directory.

The podman backends run the same entry scripts, baked into the image
(`podman.muxEntries` → `MYSBX_PODMAN_MUX_ENTRY_<VALUE>`, bd
myconfig-55u). podman-krun is the one exception to the socket path:
its payload is guest root while every podman mount reaches the guest
over virtio-fs as host-uid-owned files, and tmux refuses a
`TMUX_TMPDIR` it does not own. There `TMUX_TMPDIR` is the guest-native
`/dev/shm/mysbx-tmux` (`podman_gvisor.rs::KRUN_MUX_SOCKET_DIR`), and a
mount at, below or above it is refused as well.

**`herdr` places worktrees in the workmux sibling (D13).** herdr's
own worktree option (`[worktrees] directory`) is a single global root
with no per-repo placeholders — on the host that is why
`programs.herdr.nix` replaces the built-in action with a custom
command — but a sandbox has exactly ONE repository, so the entry
(`../../nix/herdr-entry.nix`) makes the option repository-local at
start time: it points `[worktrees] directory` at the `<repo>__worktrees`
sibling WHEN THE SIBLING IS BOUND, i.e. exactly when `Repo::worktrees`
recorded it (the `-d` test inside the sandbox IS the bind test). An
interactive run creates it before the argv is built (D13), and a clone
run binds the session's own directory there, so the key is set for every
session start; an absent sibling — a one-shot, or a checkout the run did
not create it in — leaves the key unset and herdr falls back to its own
default inside the tmpfs home. The entry only ever CONFIGURES an
existing, rw-bound directory. herdr appends `<repo>/<branch-slug>` to
its root, so checkouts land one level deeper than workmux puts them,
inside the same sibling — the same tradeoff the bubblewrap-jail tier
of `programs.herdr.nix` accepted.

**`run -- CMD` is unaffected** (cli.md D11): a one-shot command is
never wrapped in a session, so its argv is byte-identical to a
`multiplexer = "none"` one — no payload swap, no `TMUX_TMPDIR`, none of
the socket guards. In a detached run
([detach.md](./detach.md) B7) the entry loops instead of exec'ing its
client, so the multiplexer's own detach does not end the sandbox.

**`mysbx init` writes the key.** The template records the value the
*user layer* currently names (`none` when it names none), with the
enum in a comment above it. Two properties this buys: the sidecar of a
fresh repo is self-documenting (the operator sees what to change and to
what), and writing it changes nothing — the sidecar wins over the user
config, so any other value would silently *downgrade* the host default
for every newly initialized repo. `init` copies the default; it does
not invent one.

The accepted consequence: a repository initialized while the host
default was `"workmux"` keeps workmux after the host switches to
something else — its sidecar now says so explicitly, and per-repo is
exactly the level at which this decision belongs. Changing it is
editing one line (`mysbx edit`); deleting the line hands the repo back
to the user layer. When the user layer cannot be read at all, the
template leaves the key commented out rather than guess a value that
would override it.

On myconfig hosts the value is generated:
`myconfig.ai.dev.mysbx.config.multiplexer` (`../../default.nix`) writes it
into the user layer and defaults to `"workmux"` where the workmux integration is
wired (`myconfig.ai.dev.mysbx.workmux.enable`, set by
`../../../modules/myconfig.ai.dev/myconfig.ai.workmux/mysbx.nix`) and to `"none"` otherwise —
the behaviour-preserving default. The module also pins the entries of
the multiplexers whose package the host has
(`myconfig.ai.dev.mysbx.{workmux,herdr,aoe,orca}.package`; tmux always) and adds
the selected one's binaries to the sandbox `PATH` via `extraTools`, so
the panes find the tool they are running in.

**`orca` is the one value whose payload is not a terminal.** The
entry (`../../nix/orca-entry.nix`) starts the Orca runtime server
(`orca serve`) inside the sandbox — not the desktop window (`orca
open`): both run headless, but a window inside a mysbx sandbox is
invisible (no display is attached) while the `serve` pairing endpoint
is reachable from outside — and the
operator drives the session from the Orca desktop or mobile client
over the WebSocket pairing endpoint the server prints on readiness
(the headless-server mode of the upstream guide). Three consequences
an operator must know:

* **It needs the shared network** (D5/D9): the pairing client connects
  to the sandboxed server from outside, so `network = "none"` (and the
  `false` alias) leaves the session unreachable, and
  `network = "proxy-only"` reaches only the LiteLLM endpoint, so the
  pairing client cannot connect either — an orca session under that
  profile is refused (D20). tmux, workmux, herdr and aoe are driven
  through the terminal mysbx already attaches and do not care, but
  `orca` is the first multiplexer whose control surface is a network
  endpoint.
  A loopback-advertised pairing works wherever the client runs on the
  same host; a remote client needs the host's routing and an
  advertised address it can reach, exactly like the host-side
  `orca-serve` service of `../../../modules/myconfig.ai.dev/services.orca.nix`.
* **The display is sandbox-internal**: mysbx forwards nothing display
  related, so `$DISPLAY` is never set and Orca's bundled Xvfb
  auto-start (display `:99`) always applies — no host display is
  plumbed in.
* **The endpoint is configurable through `[env]`, not pinned**: the
  entry passes `ORCA_PORT`/`ORCA_PAIRING_ADDRESS` to `serve`'s
  `--port`/`--pairing-address` (see the entry script for when to set
  them — pin the port when the host itself runs `orca-serve`, since
  the sandbox shares the host loopback). Unset, the upstream server
  binds 6768 or a fallback, and the readiness block on the sandbox's
  stdout is the source of truth for the bound endpoint.

### D18: `display` — how a Wayland compositor reaches the sandbox

```toml
display = "waypipe"       # off | waypipe
```

One top-level string key selects the display channel of a sandbox.
The sandbox is headless by construction: no compositor socket is
bound, `$XDG_RUNTIME_DIR` is not mounted, `$DISPLAY` and
`$WAYLAND_DISPLAY` are not forwarded — a graphical payload simply has
nothing to draw on. `display` is the opt-in that opens one channel,
and the implemented channel is available on bubblewrap, nono and
podman-gvisor:

| value | channel |
| --- | --- |
| `"off"` | none — the run is headless (the default) |
| `"waypipe"` | [waypipe](https://gitlab.freedesktop.org/mstoeckl/waypipe), the Wayland proxy: host-side `waypipe client`, guest-side `waypipe server`, one channel per run |

**Why waypipe and not a socket bind.** Binding the host
`$XDG_RUNTIME_DIR/wayland-0` into the sandbox would be a window OUT
of the isolation, not a window IN: the compositor protocol is
bidirectional and versioned, the socket grants the payload every
protocol object the compositor serves (clipboard, input, screenshots,
window management of the whole session), and a bind of the host
runtime directory hands over credentials of other applications that
live there too (D13's argument, one directory over). waypipe instead
terminates the protocol on the host side and re-serves it on a
sandbox-internal socket: the payload talks to a waypipe, never to the
compositor, and the protocol surface crossing the boundary is what
waypipe itself proxies (buffers, surfaces, input events) — the same
reasoning that made the multiplexer sockets sandbox-internal (D17).

**The channel is per-run and self-contained.** mysbx creates
`<sidecar>/waypipe/<pid>/` — a token directory owned by this run, mode
`0700`, alongside the clones and the sidecar's other state — starts
`waypipe --socket <dir>/waypipe.sock client` on the HOST before the
payload execs, and binds the directory read-write into the sandbox at
its own path (the guest server-conn children `connect()` through that
bind, which is why it is rw). Inside, the payload argv is wrapped in
`waypipe --socket <dir>/waypipe.sock --display wayland-0 server --`
(bwrap.rs::WAYPIPE_DISPLAY): the guest server runs in MULTI mode — it
CREATES the display socket at `/mysbx-home/wayland-0`, in the
sandbox-home tmpfs, sets `WAYLAND_DISPLAY=wayland-0` for the payload,
spawns one server-conn child per Wayland connection the payload's
windows make, and exits when the payload does. `XDG_RUNTIME_DIR` is
pinned to `/mysbx-home` for every `display = "waypipe"` run (emitted
after `[env]`, like `HOME` and `PATH`, so no layer can repoint it),
and the host compositor's socket never enters the sandbox at all.
The host client is multi too — it must accept every connection the
guest server-conn children make — and a multi client never exits on
its own once the guest side is gone, so mysbx pins it to its own
process with `prctl(PR_SET_PDEATHSIG, SIGKILL)`: in exec mode mysbx
is replaced by the backend and the kernel kills the client when that
process tree dies; a `--result` run kills and reaps the client and
removes its token directory when the payload is done. A stale `<pid>`
directory whose owner is gone is swept on the next waypipe run of the
same sandbox (`kill(pid, 0)` probes, ESRCH-only: an alive owner keeps
its directory, even when the pid was reused) — and before the client
binds, mysbx unlinks a stale `waypipe.sock` left in the run's own
token directory, so a pid reused across exec-mode runs cannot meet
its predecessor's socket with an `EADDRINUSE`.

An operator may pin `MYSBX_WAYPIPE_SECCTX` in the environment of a run:
the value is the security-context application ID the host client
passes to the compositor when it supports the security-context
protocol (waypipe's `--secctx`); unset (the default) means no
`--secctx`.

**Unlike the multiplexer, `run -- CMD` is wrapped too.** A one-shot
command that opens a window needs the channel just as much as an
interactive shell does — `xterm -e`, a GUI test run, an image viewer —
so both payload forms carry the wrap (D17 wrapped only the interactive
one because a session is interactive by definition). The display is a
property of the run, not of the payload form.

**A string enum, not a table** — the D17 argument, verbatim: what a
layer may say is *which of the channels this build carries* runs.
Validated strictly; anything outside the two names is a schema error
naming the file, the key and the accepted values.

**Default: `off`.** An omitted key decides nothing (tri-state in a
layer, like `backend`), and with no layer deciding the run is
headless — and the argv is byte-identical to the pre-D18 one, the
byte-compat contract every D holds.

**Layering: any layer may decide, and the later layer wins** (D38:
`sidecar.or(repo).or(user)`) — like `backend`, not like `network`,
and for the same trust reasons as D17 (the trusted layers are trusted,
D7, the in-repo layer speaks only after hash acceptance, D38, and the
key selects among payloads mysbx itself carries). The user config is
the default and the later layers the decision, including
`display = "off"` for a repo that wants a headless run on a graphical
host.

**Availability checks have a direct-krun gap.** `podman-krun` and
`microvm-qemu` refuse waypipe. Direct `krun` currently accepts it but
builds neither a guest server wrapper nor a guest transport; the host
client alone cannot provide display output. Do not treat that acceptance
as support. The channel description above applies only to bubblewrap,
nono and podman-gvisor.

On those implemented paths, `waypipe` needs a
pin from mysbx's own closure — `MYSBX_WAYPIPE` (the host-side client
binary; on the podman-gvisor backend, `MYSBX_PODMAN_WAYPIPE` for the
in-image server end), set by the wrapper (`../../nix/mysbx.nix`) from
`myconfig.ai.dev.mysbx.display.package` (`../../default.nix`). A selection
that is not pinned — an unwrapped build, a host that installs no
waypipe — is a **refused run** (exit `70`, the message naming the
value and the missing variable), never a silently headless sandbox:
the operator asked for a display, and discovering the missing one after
the payload drew nothing is the worse outcome. The refusal is a
configuration error, not an exec failure: it happens while the argv is
built, so `--dry-run` refuses it too and neither `bwrap` nor the
waypipe client is started. A `display = "waypipe"` host-wide without a
`display.package` is an evaluation error in the module (the D17
assertion shape).

**What the channel is, and is not.** The channel is a render path:
windows the payload creates appear on the host compositor, and input
on them reaches the payload — a GUI dev loop inside the isolation. The
channel is NOT desktop integration: the sandbox shares no clipboard,
no screenshots, no session state, no host window manager objects
beyond what waypipe proxies; anything beyond windows and input is out
of scope, and a payload that needs it needs a different tool. The host
compositor's other clients are unreachable — the payload's windows
are windows like any other, but they cannot enumerate or talk to
neighbours.

On myconfig hosts the value is generated:
`myconfig.ai.dev.mysbx.config.display` (`../../default.nix`) writes it
into the user layer and defaults to `"off"`; the module pins waypipe
when the host opts in (`display.package = pkgs.waypipe;`), threads it
into the image of the podman-gvisor backend (`podman.waypipe` — the
same store path, baked in via `podman.imagePackages`), and adds it to
the sandbox `PATH` via `extraTools` so a payload can inspect the
channel.

**VM transport remains unimplemented.** A future VM channel could use
vsock or an explicitly forwarded TCP port; the existing host Unix-socket
bind is not sufficient. The layered nono path has grants for the fake
compositor socket and the per-run channel directory. Its recorded live
probe used the then-pinned nono (bd myconfig-6di.4.6); it is not a fresh
acceptance run against the current pin.

### D20: `network = "proxy-only"` is a profile, not an allowlist (bd myconfig-mo3.2, myconfig-t24)

**Accepted.** `network` is ONE key with four values, in this order:

```toml
network = "none" | "proxy-only" | "public" | "shared"
```

`true` and `false` stay permanent aliases of `"shared"` and `"none"`:
they are accepted forever, never deprecated, and a bool config's
generated TOML and argv stay byte-identical. The order is
`none < proxy-only < public < shared`: `"public"` (bd myconfig-fvi,
n8kv idea 10) is the public internet without the host's LAN, private
or metadata ranges — the same brokered transport as `proxy-only`
(the empty netns, the per-run broker's socket directory, the relay),
with the broker's `--public` CONNECT lane: every target admitted,
gated by the hard-deny set (RFC1918, CGNAT 100.64/10, 240/4, ULA
fc00::/7, the IPv4-mapped and NAT64-embedded spellings, the
cloud-metadata names). Only the plain `bubblewrap` backend carries
it; every other backend refuses the value (the layered nono tier's
grant model cannot express the deny set, the VM and podman
transports share or fully route), and an allowlist next to it is
refused on every backend — the lane's rule IS the deny set.

**Merge: the stricter value wins** — the same direction as the bool
switch always had, generalised to the value order. A layer may tighten
(`shared` → `proxy-only` → `none`), never widen: a sidecar that names
a value wider than the user layer's is a `NetworkUpgrade` error, not a
silent downgrade (D7's trust argument does not extend to widening the
network, whose whole point is that a host-wide decision holds).

**What `proxy-only` grants.** Only the host's LiteLLM endpoint is
reachable, and no model credential exists inside the sandbox — the
proxy holds it (D28 records the credential rules, including the
residual risks the profile does NOT remove). On every backend except
the enforcing `bubblewrap`, `podman-gvisor`, `microvm-qemu`,
`krun` and `microvm-ch`, the profile is mutually exclusive with D21's
hostname/port allowlists: those keys describe what a sandbox with a
*shared* network may reach, so next to `network = "proxy-only"` they
are a refused run (exit `70`) — on nono by permanent decision (bd
myconfig-zzmj: its own proxy stays its only allowlist lane), on the
others because the pairing is the broker-lane backends' mechanism.
Both refusals are decided at MERGE time, where the
merged backend and network are both known, never by a file-local
schema check (review finding 5 on 53a6c680b3-era code: the same-file
check looked at the backend declared in the same file, so a
`backend = "bubblewrap"` user layer with a sidecar profile + keys was
rejected before the merge while the identical effective config with
a redundant backend key passed). On `bubblewrap` the two pair instead
(bd myconfig-ew9s, docs/design/egress-connect.md E7): the keys become
the per-run egress broker's CONNECT table, riding the profile's
transport without widening the network — see D21's table row. A
paired run additionally injects `HTTP(S)_PROXY`/`NO_PROXY` pointing at
the in-sandbox relay after `[env]` (E8) and reserves those names
(E13); a plain profile run injects nothing and stays byte-identical
to the pre-pairing transport. Independently of the pairing, every
profile run announces its endpoint as `MYSBX_EGRESS_PROXY` (D14's
infrastructure class, bd myconfig-w44l).

**Enforcement is per backend** — the same accepted-never-ignored rule
as D21. The bwrap-built tiers enforce it (bubblewrap, and the layered
`nono` backend, which is bubblewrap plus nono inside):

| backend | `network = "proxy-only"` means |
| --- | --- |
| `bubblewrap` | the enforcing backend: an unshared network namespace, the per-run egress broker's socket DIRECTORY (`$XDG_RUNTIME_DIR/mysbx-egress/<pid>/`, created by the run) bound read-only at the fixed in-sandbox `/run/mysbx-egress`, and the `mysbx-egress-relay` binary listening on `127.0.0.1:<litellm port>` and forwarding to the socket inside it; no resolver, but a fixed `/etc/hosts` (`127.0.0.1 localhost` only) and `/etc/nsswitch.conf` (`hosts: files`) from the store (`MYSBX_EGRESS_ETC`), so `localhost` reaches the relay and every other name fails at once as not found instead of timing out on DNS (bd myconfig-mo3.2.6; the broker channel since myconfig-n8kv.1, required by myconfig-ps3i) |
| `nono` | the same bwrap channel, PLUS nono's own deny: `--block-net` with ONE `--allow-connect-port <litellm port>` (bd myconfig-vpi9.1). The deny is what makes the profile real on this layer rather than a bare consequence of the empty netns — it also denies UDP and raw sockets, which a Landlock port grant alone does not. The relay runs OUTSIDE nono (bwrap's innermost wrap), so the socket directory and the relay's listener are not this layer's grants. The port grant carries no address (Landlock grants ports); harmless here because the netns holds nothing but `lo` |
| `podman-gvisor` | the second enforcing backend (bd myconfig-n8kv.2 C5, bd myconfig-eov2): `--network none` — no net device, no route, pasta not involved — the per-run broker's socket directory bound read-only at the fixed `/run/mysbx-egress` (the same directory bubblewrap binds, the same pin), and runsc's `--host-uds=open` so connect(2) to the bound socket inode is allowed — the gate is real: runsc's default `host-uds=none` refuses it. The reachable host-socket set is exactly the declared binds (the gofer tree; live-proven in `egress-validation-log.md`), and a recursive no-symlink-follow audit of every bind source runs before spawn. The in-image `mysbx-egress-relay` (`MYSBX_PODMAN_EGRESS_RELAY`, baked into the image only when the host's LiteLLM is enabled) listens on `127.0.0.1:<litellm port>` and forwards to the bound socket — the baked store's own binary, not a host bind |
| `podman-krun` | refused, PERMANENTLY (bd myconfig-n8kv.2 C6) — libkrun's TSI is an unfiltered proxy from the container netns, and AF_UNIX sockets do not cross virtio-fs, so no default-deny transport exists |
| `krun` | the fourth enforcing backend (bd myconfig-n8kv.2 C3, bd myconfig-ild7): the implicit TSI vsock is replaced by an EXPLICIT vsock (`krun_disable_implicit_vsock` → `krun_add_vsock(0)` — tsi_features 0, no `tsi_hijack` on the guest kernel cmdline, verified at the pinned libkrun source) whose ONE `krun_add_vsock_port` mapping sends the model port to the per-run broker's Unix socket — and the guest gets NO net device at all, the strictest fence of the table. The VMM's own muxer connects the socket per guest connection (the launcher's bwrap view sees the broker directory through the same ro bind as qemu's — the waypipe-dir idiom), so NO host relay binary exists; the GUEST side has the relay instead: the baked static `mysbx-vsock-bridge` (rootfs `bin/`, the store-scan idiom) listens on the guest's `127.0.0.1:<litellm port>` and pumps each accepted connection to `VSOCK-CONNECT:2:<port>` (CID 2 = the host muxer), started by the init under the `MYSBX_KRUN_NET=restricted` marker with the port parsed from `MYSBX_EGRESS_PROXY` — the guest-side endpoint spelling is `http://127.0.0.1:<litellm port>`, the guest's own loopback (unlike qemu's `10.0.2.2` gateway). The launcher refuses a restricted run on a libkrun missing the explicit-vsock API symbols, by name, fail-closed — the only fallback would be the unfiltered TSI proxy. The CONNECT-lane pairing (D21 keys) rides the broker's own table since bd myconfig-ger7 (n8kv.2 C7a) — the byte pipe is transparent; the `public` lane stays refused (the fvi gate) |
| `microvm-qemu` | the third enforcing backend (bd myconfig-n8kv.2 C4, bd myconfig-krab): SLiRP's `restrict=on` — libslirp drops every outbound TCP SYN except the ONE `guestfwd`-mapped address:port and blocks outbound UDP entirely (the fvi.3 libslirp source audit) — plus a single `guestfwd=tcp:10.0.2.2:<litellm port>-cmd:<relay> --guestfwd <broker socket>` mapping: the guest's ONLY reach is the model port, and qemu's libslirp execs the crate's `mysbx-egress-relay` per guest connection (`--guestfwd <socket>` mode: fd 0 is the accepted connection) to carry it to the per-run broker's Unix socket, visible in the launcher's bwrap view through the ro broker-directory bind (the waypipe-dir idiom). The guest init configures the NIC address without a default route under the `MYSBX_MICROVM_NET=restricted` marker (10.0.2.2 is on-link) and empties resolv.conf (no DNS proxy — the profile grants the endpoint, not the name), and the guest-side endpoint spelling is `MYSBX_EGRESS_PROXY=http://10.0.2.2:<litellm port>`. The relay pin rides the launcher's OWN wrapper (`MYSBX_MICROVM_QEMU_EGRESS_RELAY`), not the mysbx wrapper — the launcher runs inside bwrap's `--clearenv`. The CONNECT-lane pairing (D21 keys) rides the broker's own table since bd myconfig-ger7 (n8kv.2 C7a) — the guestfwd byte pipe is transparent; the `public` lane stays refused (the fvi gate) |
| `microvm-ch` | the fifth enforcing backend (bd myconfig-n8kv.2 C2, bd myconfig-fo1r): the passt NIC is DROPPED — the launcher attaches NO net device at all, only `--vsock cid=3,socket=<run>/vsock.sock`. The ONE mapped port rides CH's own hybrid-vsock convention (docs/vsock.md): a guest connection to host CID 2 port N is delivered by the VMM as a Unix CONNECT to `<mux socket>_<N>`, where the crate's `mysbx-egress-relay` listens in its new `--vsock-listener` mode (the network.nix rootless precedent's `notify.vsock_<port>` idiom) and forwards to the per-run broker's socket, visible in the launcher's bwrap view through the same ro broker-directory bind as the other VM twins (the waypipe-dir idiom). The guest is the SAME no-NIC vsock-bridge class as the krun twin's: the baked static `mysbx-vsock-bridge` serves `http://127.0.0.1:<litellm port>` over `VSOCK-CONNECT:2:<port>`, started by the init under the `MYSBX_KRUN_NET=restricted` marker (the class's marker, serving both vsock twins). The relay pin rides the launcher's OWN wrapper (`MYSBX_MICROVM_CH_EGRESS_RELAY`), not the mysbx wrapper — the launcher runs inside bwrap's `--clearenv`. The microvm kernel now builds `VSOCKETS`/`VIRTIO_VSOCKETS` in (the static init loads no modules). The CONNECT-lane pairing (D21 keys) rides the broker's own table since bd myconfig-ger7 (n8kv.2 C7a) — the hybrid-vsock byte pipe is transparent; the `public` lane stays refused (the fvi gate) |

**The socket name is pinned, and the channel is the per-run broker.**
`MYSBX_EGRESS_SOCKET_NAME` must be one plain file name
(`[A-Za-z0-9._-]+`, not `.`/`..`, no `/`): it names the socket the
per-run egress broker binds inside `$XDG_RUNTIME_DIR/mysbx-egress/<pid>/`,
a directory the run itself creates at mode 0700 — so no host directory
is bound, and no shared location (`/run` would expose
`/run/user/<uid>`: D-Bus, Wayland, ssh-agent) can widen the bind. The
nix option is `unixSocketName`. The broker pin
(`MYSBX_EGRESS_BROKER`) is REQUIRED since the static
`agent-litellm-forward-unix` unit was dropped (bd myconfig-ps3i,
[`egress.md`](./egress.md) E4/E6): a build without it cannot serve the
profile at all.

The refusal is exit `70` with a backend-specific reason, before
anything is created (`ensure_state_dirs`, the SSH key, the session
clone) and before the `--dry-run` early return, so a dry run audits
it. The same holds for a mount or a `state-dirs` entry that would
cover `/run/mysbx-egress`. A bwrap-tier run whose broker or wrapper
pins are missing is REFUSED (exit `70`, naming the rebuild) — the
profile fails closed, never falls back to a shared network. The live
runs of the enforcing backends are in
[`../egress-validation-log.md`](../egress-validation-log.md).
Phase B–D (per-backend transports) live in bd myconfig-vpi9; the
broker's own decision record is [`egress.md`](./egress.md) (bd
myconfig-n8kv.1).

**Orca's shared-network requirement** stays unsatisfied under this
profile: `multiplexer = "orca"` needs the shared network and is
refused with `proxy-only` (D17).

### D21: the network allowlist keys are backend-agnostic; enforcement is per backend

Three top-level keys name what a sandbox with the network on may reach —
the mo3.1 allowlist (bd myconfig-mo3.1), decided as *schema* on every
backend and as *enforcement* per backend:

```toml
# Hostname-proxy policy:
allow-domains = ["proxy.internal", "github.com"]

# Alternative: ports-only policy, without destination-host restrictions.
# connect-ports = [443, 22]

# Optional listen grants; listen-ports alone is refused.
# listen-ports = [8080]
```

- `allow-domains` — an array of non-empty strings; domains the sandbox
  may connect to through nono's hostname proxy.
- `connect-ports` — an array of integers `1`–`65535`; destination-port
  grants, not a port restriction intersected with `allow-domains`.
- `listen-ports` — the same shape; ports the sandbox may listen on.

Strict schema (D11): wrong types, empty domain strings and out-of-range
ports are errors naming the file and the key, never warnings.

**Merge: concatenate, dedupe first occurrence, order-stable** — the
same rule as `state-dirs` and `forward-env` (D15), not the mounts rule
(D7): the user layer's entries first, in declaration order, then the
in-repo config's, then the sidecar's, then duplicates dropped keeping
the FIRST occurrence. The order survives to the argv, so the merged
allowlist flag sequence
stays readable in the `--dry-run` argv and in the `--verbose` step-7a
`## arg` dump of the executed command. Any layer may declare; a later
layer adds domains, it does not override an earlier layer's.

**Enforcement is per backend, and a backend that cannot enforce the
keys refuses the run (exit `70`) rather than accepting and ignoring
them** — a finer policy that a backend silently does not apply would be
a security bug:

| backend | an allowlist means |
| --- | --- |
| `nono` | enforced (bd myconfig-6di.2, layered bd myconfig-6di.4.4): `--allow-domain` / `--allow-connect-port` / `--listen-port` per merged entry, in merged order; DNS is resolved by nono's own proxy, so no implicit `connect-ports` 53/853 is added; `listen-ports` WITHOUT `allow-domains`/`connect-ports` is refused (with only listen ports nono reports "outbound allowed", bd myconfig-a14) and URL/path-form entries are refused (no TLS interception here). This is nono's ONLY allowlist lane — DECIDED permanently (open decision 12, bd myconfig-zzmj: option A): the keys pair with `network = "shared"` only, and `proxy-only` + keys stays refused |
| `bubblewrap` | enforced through the per-run egress broker's CONNECT lane, and only when the wrapper pinned one (`MYSBX_EGRESS_BROKER`, docs/design/egress-connect.md E7/E10, bd myconfig-ew9s): the keys select broker policy next to `network = "proxy-only"`, and the broker resolves, admits and dials per row. Without a broker pinned the run is refused, never advisory — and keys next to a merely shared network are refused too (the proxy would be advisory, `curl --noproxy '*'` walks past it) |
| `podman-gvisor` | enforced through the same broker CONNECT lane as bubblewrap since bd myconfig-ger7 (n8kv.2 C7a): the profile's `--network none` + in-image-relay channel terminates at the per-run broker, whose table polices the keys — same pairing rules (proxy-only + pin), same refusals (shared-network keys, no pin) |
| `podman-krun` | refused — libkrun's TSI is an UNFILTERED proxy: the VMM dials whatever the guest connects to, from the container's own netns (pasta by default, the empty netns under `network = false`); no per-domain or per-port hook exists in the muxer (verified against the sources, bd myconfig-6di.5.5) |
| `krun` | enforced through the same broker CONNECT lane as bubblewrap since bd myconfig-ger7 (n8kv.2 C7a): the explicit-vsock channel terminates at the per-run broker, whose table polices the keys — same pairing rules, same refusals |
| `microvm-qemu` | enforced through the same broker CONNECT lane as bubblewrap since bd myconfig-ger7 (n8kv.2 C7a): the `restrict=on` + guestfwd channel terminates at the per-run broker, whose table polices the keys — same pairing rules, same refusals |
| `microvm-ch` | enforced through the same broker CONNECT lane as bubblewrap since bd myconfig-ger7 (n8kv.2 C7a): the hybrid-vsock channel terminates at the per-run broker, whose table polices the keys — same pairing rules, same refusals |

Every backend's row is asked of the registry (`allowlist`, bd
myconfig-mo3.2.1, restructured as the enum bd myconfig-ew9s:
`NonosEgress` / `Broker` / `Refused`), not matched by name at the
call site.

The first enforcement is the nono backend (bd myconfig-6di.2); the
second is the bubblewrap pairing through the per-run broker (bd
myconfig-ew9s, docs/design/egress-connect.md). The refusal fires
while the argv is laid out, BEFORE the `--dry-run` early return, so a
dry run audits it too.

**The pinned nono distinguishes policy layers**, and the combined
policy needs live acceptance testing before it is recommended.
Port-only grants carry no destination-host restriction and no implicit
DNS grant; domain policy runs a hostname-filtering proxy and denies
direct remote connections; the two are not an intersection. The
per-configuration meanings and the `NO_PROXY` conflict are canonical
in the [current guide](../backend-comparison.md); the decision record
is [backends.md D1](./backends.md).

The shared default maps to bubblewrap's `--share-net` without nono IP
network flags. Pathname Unix-socket mediation still installs seccomp
in this mode. URL/path-form domains are refused; mysbx emits plain
host-name grants, not a URL-filtering configuration.

**`network = false` plus any allowlist key is a contradiction refused on
every backend**: the switch denies the network, the allowlist names what
may be reached through it — both cannot hold at once. The same holds
for `network = "none"`, its alias.

The allowlist keys describe what a sandbox with the network **shared**
may reach, so they may only be combined with `network = "shared"`
(the bool `true` alias included): next to `network = "proxy-only"`
they are a schema error in one file and a refused run (`70`) when the
layers combine them — the profile already names the one reachable
endpoint (D20).

The `[[host-services]]` rows (D34) are the proxy-only channel's
counterpart of these keys: they name HOST loopback services a
`network = "proxy-only"` run may reach through the per-run egress
broker, and they ride the same per-backend honesty rule — a backend
without the broker channel refuses them. `mysbx check` (cli.md D34)
states this pairing table's violations of a merged config without a
run (the D20/D21/D34 legality is its first invariant group).

### D22: the sandbox's own SSH keypair, generated into the sidecar state

Every live-workspace run gets the repository's git-over-SSH credential
without forwarding the host's ordinary SSH credential: no host
`~/.ssh` is mounted implicitly and no `SSH_AUTH_SOCK` is forwarded.
Mysbx generates the sidecar key if it is missing; an operator can also
supply a pair there. There is no config key to disable it in a live
run: `ssh-key = …` is a schema error naming the key as obsolete.
Clone sessions neither generate nor bind the repository key
(workspace.md D4).

**Where the key lives**: in the D15 state tree, as an implicit `.ssh`
entry. The keypair is generated at

```
<repo>.mysbx/state/.ssh/id_ed25519      (0600, no passphrase)
<repo>.mysbx/state/.ssh/id_ed25519.pub  (0644)
```

ed25519, no passphrase (the sandbox has no agent to unlock one), the
directory `0700`. The backing directory is created symlink-free like
every state entry (`lib.rs::ensure_plain_dir`): a symlink planted in
the state tree must not redirect the keypair out of the sidecar, and a
key file that IS a symlink is refused.

**Lifecycle — create-if-missing, recreate-if-deleted-or-invalid,
never overwrite**: every live run (and `mysbx ssh-pubkey`) must END with a
usable keypair, so the step is idempotent per run:

- both files present → left untouched, whatever created them — an
  operator-provided pair keeps its bytes run after run;
- private key present, `.pub` missing → the pub half is RE-DERIVED
  from the private key (`ssh-keygen -y`), leaving the private key
  byte-identical;
- private key missing (or unusable — `ssh-keygen -y` cannot read it)
  → a fresh pair is generated; `ssh-keygen`'s own refusal to clobber
  an existing private key (its stdin is null, so the overwrite prompt
  fails) is defense in depth for the race between the check and the
  generation.

**Generation happens HOST-SIDE**, before the backend starts: mysbx
calls `ssh-keygen` from its run environment — the Nix wrapper pins
`MYSBX_SSH_KEYGEN` from its own closure, the unwrapped crate falls
back to a PATH lookup — and the key then rides the ordinary state
bind. The alternative (a first-run step inside the sandbox) would need
a payload-side hook, which D4 forbids (config that can execute is
config that can escape).

**Exposure — the implicit state entry**: the key is bound rw at the
sandbox's `~/.ssh` (`/mysbx-home/.ssh`), exactly like a declared
`state-dirs = [".ssh"]` would be — the argv builders consume one
effective list (`merge::Merged::effective_state_dirs`), so every D15
guard applies to the ssh bind too (nesting, hidden mounts,
symlinkable dests, the state-tree policy checks), and `known_hosts`
persists per repository like any state. rw, not ro: ssh writes
`known_hosts` on first contact, and a payload that deletes its own
key merely triggers the recreate lifecycle on the next run.

Per backend:

| backend | the payload sees |
| --- | --- |
| `bubblewrap` | `~/.ssh` = `/mysbx-home/.ssh` (the default identity lookup finds the key) |
| `podman-gvisor` | `~/.ssh` = `/mysbx-home/.ssh` (same remap as every state entry) |
| `nono` | `~/.ssh` = `/mysbx-home/.ssh` (the layered backend remaps like the bubblewrap row, backends.md D1) |
| `podman-krun`, `krun`, `microvm-qemu` | Same sandbox-home path, backed by the live repository's sidecar state |

**UX — the public key is printed when created**, as a `## `-prefixed
line on stdout (and the report names the bind: `ssh key: <dest> <->
<sidecar>/state/.ssh [generated, ed25519]`). The `mysbx ssh-pubkey`
verb prints the public key on demand — unprefixed, exactly the value
to paste into a GitHub deploy-key form or a gitolite keydir entry —
and enforces the same lifecycle a live run does (generate the missing,
repair the incomplete, never touch the valid). The private key is
stored in the sidecar and exposed through the sandbox bind.

**Merge**: not a config key at all — nothing to merge, nothing for
a layer to decide.

In a CLONE run the key is not handled (workspace.md D4): no
generation, no bind — a session clone starts without the repo's key.

<a id="d23-resource-limits-are-config-keys-a-backend-that-cannot-enforce-one-warns"></a>

### D23: resource limits are config keys; unsupported limits warn or refuse

Three top-level keys (bd myconfig-91j):

```toml
memory = "8g"        # podman --memory grammar: bytes, or a b/k/m/g suffix
cpus = 4             # a positive number (integer or float)
pids-limit = 1024    # a positive integer
scratch-size = "32g" # the nix scratch disk cap, memory grammar, 64 MiB floor
```

**Merge**: per key, the sidecar wins when it sets the key, else the
in-repo layer, else the user layer — like `multiplexer` (D17/D38). A
limit grants no host access,
so there is no narrowing rule. The `MYSBX_PODMAN_MEMORY`/`_CPUS`/
`_PIDS_LIMIT` environment pins override the merged value for one
invocation; `MYSBX_KRUN_SCRATCH_SIZE` does the same for
`scratch-size` (the host's system-wide default rides the generated
user config, not the wrapper).

**Enforcement** is per backend. Bubblewrap/nono warn and ignore these
keys so a host-wide setting does not prevent those runs. Rootless
gVisor normally also warns and drops them. The VM paths size the guest
CPU/RAM but do not implement a guest PID controller. Podman-krun drops
a configured PID limit, whereas direct krun and QEMU refuse it.
Dry runs expose the same decisions. The generic direct-VM warning can
misleadingly say the PID limit is ignored before the builder refuses.

| backend | `memory` | `cpus` | `pids-limit` |
| --- | --- | --- | --- |
| `podman-krun` | VM size (`krun.ram_mib`, > 128 MiB) | whole vCPUs (`krun.cpus`; a fraction is refused) | warned, dropped |
| `podman-gvisor` | `--memory` only with cgroups enabled | `--cpus` only with cgroups enabled | `--pids-limit` only with cgroups enabled |
| `krun`, `microvm-qemu` | VM size, whole MiB > 128 | whole vCPUs >= 1 | refused |
| `bubblewrap`, `nono` | warned, ignored | warned, ignored | warned, ignored |

Under rootless podman-gvisor, runsc runs with `ignore-cgroups` by
default: it emits the "limits not enforced, the runtime ignores
cgroups" warning and omits all three limit flags. A `MYSBX_PODMAN_PIDS_LIMIT` pin on
podman-krun is still refused (backends.md D2): an explicit
per-invocation request is not silently dropped.


### D24: nix settings are a `[nix]` table, not `[env]` `NIX_CONFIG`

Nix inside the sandbox is a first-class concern of the sandbox, not a
generic environment variable: the sandbox owns which nix configuration
the payload's nix sees (experimental features, build users, sandboxing
— the settings that make single-user nix work at all inside the box),
exactly like it owns `HOME` and `PATH` (D14). A hand-rolled
`[env] NIX_CONFIG` is therefore REFUSED at the schema edge with a
message naming the replacement — the `workmux` treatment — because two
spellings of the same slot (the generated one and the hand-set one,
the later `--setenv` silently winning) is exactly the ambiguity strict
parsing exists to prevent (D11).

The table is setting-name → string:

```toml
[nix]
experimental-features = "nix-command flakes"
build-users-group = ""      # single-user nix: no build users in the box
```

Merged and rendered like `[env]` (bd myconfig-j23):

- all three layers declare: the repo may introduce keys the user
  config does not set but must not override user-set ones, and the
  sidecar may override repo-set ones (the D7 asymmetry as amended by
  D38 — user-set keys are unoverridable by both later layers)
- the backends render the merged table as `NIX_CONFIG` — `key = value`
  lines, newline-separated — set after the `[env]` layer and before
  the infrastructure variables, so no layer can repoint it
- nix reads `NIX_CONFIG` in addition to its conf files: on the bwrap
  backends it composes with the wrapper-pinned `/etc/nix/nix.conf`
  (which stays the place for store-path pins), and on the direct-krun
  guest it is the only nix configuration there is — the rootfs bakes
  no `/etc/nix/nix.conf`
- a host (or repo) that declares nothing gets no `NIX_CONFIG` at all:
  nix runs on its defaults plus whatever the backend pins

Key grammar: a name must be a usable nix.conf directive name — empty,
`-`-prefixed, or one containing `=`/`#`/`;` is refused at parse time
(a value smuggling a second directive or a comment would corrupt the
generated file). Values are taken verbatim: a value is one setting's
value, not a file format.

### D25: the interactive payload is the HOST's shell, with a rendered sandbox config

The plain interactive payload (`multiplexer = "none"`, the default) is
the shell the user logs into on the host — `users.users.<user>.shell`
(`fish` on myconfig hosts), not a bare `bash` from mysbx's own closure.
A sandbox session is where an operator spends a whole working day, and a
shell without the host's prompt, abbreviations, aliases and functions is
a different tool, not a confined one.

The binary is a store path the wrapper pins (`MYSBX_SHELL`,
`nix/mysbx.nix` `shell` argument): identical to the host's, reachable
inside the sandbox through the read-only `/nix/store` bind, and it is
the same binary the multiplexer entries pin as their pane shell
(`mux-entry-lib.nix` `pinShell`), so a pane and a bare session agree.

**The configuration is rendered, not mounted.** The host's
`~/.config/fish` cannot be handed over as a directory mount, for three
separate reasons:

1. its `config.fish` sources `hm-session-vars.fish`, which carries HOST
   XDG paths and model credentials — mounting it defeats the
   `--clearenv` policy the rest of the base follows;
2. it `source`s absolute HOST-home function files that resolve nowhere
   below `/mysbx-home`;
3. a read-only directory mount is unusable for fish, which writes
   `fish_variables` in `$__fish_config_dir` (universal variables, key
   bindings) and prints `Unable to create temporary file …/fish_variables:
   Read-only file system` on every start.

So the module renders ONE store tree (`nix/shell-config.nix`) of
dereferenced real-file copies from the user's own home-manager
`home.file` entries, and mounts its three paths INDIVIDUALLY:

| mount dest | content |
| --- | --- |
| `/mysbx-home/.config/fish/config.fish` | abbreviations, aliases, interactive/login init of the user's fish — no session-vars source |
| `/mysbx-home/.config/fish/conf.d` | the plugin/hydro startup files the host's fish loads |
| `/mysbx-home/.config/fish/functions` | the user's own fish functions |

The mounts are `ro`; `.config/fish` itself is NOT mounted, so fish's own
state stays on the writable tmpfs home. A host whose user does not run
fish keeps the previous payload: `shell.path = null` pins nothing and
the crate's `bash`/`/bin/sh` fallback applies.

**The right prompt names the sandbox.** The rendered `config.fish` ends
with a block that APPENDS a `mysbx: <backend> via <multiplexer>` segment
to `fish_right_prompt` when the `MYSBX_*` identity variables of D14 are
set — the same variables the pi status extension reads, so a fish
session and a pi session inside the same sandbox agree. The segment is
appended, never substituted: a right prompt from the configuration
(any-nix-shell's `--info-right`, an autoloaded
`functions/fish_right_prompt.fish`) is copied aside with `functions -c`
and called first. The gate is the RUNTIME presence of `MYSBX_BACKEND`:
the same tree is also what a plain shell reads outside a sandbox, where
the block installs nothing. `MYSBX_MULTIPLEXER=none` adds no `via`,
and `MYSBX_HOST` / `MYSBX_SESSION_NAME` are read opportunistically — a
backend that starts exporting them needs no change here.

Consequence, said out loud: the rendered `config.fish` is a
*sandbox-relevant subset* of the host configuration. Anything the host's
`config.fish` does through `hm-session-vars` (host `XDG_*`, credential
exports, `PATH` prefixes) is deliberately absent — inside the sandbox
those variables name paths that do not exist there, and the credentials
must not enter (D6's `[env]`/`forward-env` is the sanctioned way to
carry a variable in).

**The rendered config needs its binaries on the sandbox `PATH`.**
A configuration is only as useful as the programs it names, and the
rendered one names several by bare name:

| named by | program | what breaks without it |
| --- | --- | --- |
| hydro's prompt hook | `fish` | the per-tick `fish --private --command …` re-exec fails on every prompt |
| the `grc` plugin's `conf.d` | `grc` | `You need to install grc!` printed on every shell start |
| the rendered aliases | `eza`, `bat` | `ls`/`ll`/`cat` name a binary that is not there |

`nix/shell-config.nix` therefore returns `runtimePackages` next to the
tree, and the module folds them into `extraTools` (i.e. the dev-tool
closure of `toolsEnv`, which IS the sandbox `PATH`). They come out of
the rendering rather than being a hand-kept list, so a change to what
the config names changes the closure with it. Rendering the config
without them was a live regression: the sandbox had the exact right
fish configuration and none of the tools it calls.

### D26: `store` — which nix store a VM run sees, the host's share or the guest's own disk

```toml
store = "host"            # host | baked
```

One top-level string key, resolved like `backend` (the sidecar may
preselect it, the user config may set a host-wide default; the
built-in default when every layer is silent is below). It decides
what backs `/nix` inside the sandbox. Only the two direct VM backends,
`krun` and `microvm-qemu`, implement the store choice:

| value | the run's `/nix` |
| --- | --- |
| `"host"` | backends.md D3's whole-store share: the host `/nix/store` read-only over virtiofs, what every run did before the key existed |
| `"baked"` | the guest-own store disk (docs/design/guest-store.md): a read-only erofs image of the wrapper's own tool closure — `store/` paths plus a REGISTERED db and gcroots — attached as a second virtio-blk device and mounted at `/nix`; the whole-store share is DROPPED, and the per-run scratch overlay writes new paths on top |

**The built-in default is backend- and pin-shaped.** When every
layer is silent, a run resolves `baked` on the two VM backends when
the wrapper pins the disk (`MYSBX_VM_STORE_DISK` — the host set
`myconfig.ai.dev.mysbx.vm.store.enable`), and `host` everywhere
else: a blanket `baked` default would warn-and-fall-back on every
silent run on the other backends (the key cannot hold there), so
the narrowing flips only where it can hold its promise. A layer
decision always wins over the default — a repo sidecar writes
`store = "host"` to opt a VM run back onto the shared store, and
nothing overrides an explicit choice.

**Why a config key and not a host option.** The host option
(`myconfig.ai.dev.mysbx.vm.store.enable`) BAKES and PINS the
disk (`MYSBX_VM_STORE_DISK`, one pin for both VM backends — the
guest side is shared, backends.md D9) and thereby also sets the
silent default of the two VM backends; an explicit per-run key
still decides usage, so a host can carry the disk and a repo can
opt out, and a repo on a VM backend that wants the narrowing gets
it without writing the key at all. The disk is expensive (a full
copy of the tool closure) — a host that sets the option pays it
once per wrapper rebuild, every VM run uses it by default.

**Refused on a VM, warned-and-degraded elsewhere.** A
`store = "baked"` run without the pin — the host did not opt in —
is refused with a message naming the option (the backend could
attach the disk, none is configured). Every other backend cannot
attach a store disk at all, including `podman-krun`, whose
image-owned store is not this disk mechanism — a `baked` request
there warns and falls back to `host` (lib.rs), so the run proceeds
announced on the shared store rather than being refused.
Degrading a refusal into a silent host-store run would be the
exact inversion of the refuse-or-announce rule, so the fallback
always prints its warning.

**What a baked run no longer sees.** Everything reachable only
through the host store share: a tool resolved by a host store path
outside the baked closure fails with a runtime ENOENT. Set
`store = "host"` explicitly when that visibility is required; it is
not the silent default on a disk-pinned VM wrapper. The image includes
the wrapper's tool closure and configured extra roots. Plain Nix is
always in the direct VM tools; `krun.nix.enable` does not control its
presence. The baked database is registered at image build time, so
baked guests skip host-database reconciliation.

**Writable Nix is a separate axis.** With scratch, either store mode
gets a private writable overlay and Nix state. EROFS is read-only, but
writes in the merged guest store can copy up into scratch. Without
scratch, direct guest init provides no managed writable setup or RAM
fallback. The separate OCI-image guest-Nix wrapper has its own tmpfs
fallback; that is not direct VM behavior.

The module flows `krun.nix.scratchSize` into `config.scratchSize`
(`scratch-size`, D23) whenever `krun.nix.enable` — every arm that
can attach a scratch disk gets one, direct-only and QEMU-only hosts
included (bd myconfig-9svh fixed the old `podman.enable &&
krun.nix.enable` env-pin gate). Scratch is per-run disposable
storage, not a persistent store cache. See the
[store/scratch matrix](../backend-comparison.md#direct-vm-store-and-writable-nix-choices).

The narrowing describes the guest view, not an escaped VMM's view:
the host-side bubblewrap still exposes the host store for launcher
runtime dependencies. Complete baked-store live acceptance remains
unrecorded; see [guest-store.md](./guest-store.md).

### D27: `nested-virt` — opt-in nested virtualization for the direct VM runs

```toml
nested-virt = true       # boolean, off by default
```

One top-level boolean key, tri-state in a layer like `network`:
`Some(true)` on a `microvm-qemu` or `microvm-ch` run hands the guest
hardware virtualization — the launcher boots `-cpu host` with
`accel=kvm` (no TCG fallback), the guest kernel's KVM (built into the
pinned `microvm-qemu.kernel`) exposes `/dev/kvm`, and VMs can be
developed and tested inside the sandbox (microvm-ch, microvm-qemu,
podman-krun).

**Why a config key.** The point of the key is the development loop of
the backend epic itself: a sandbox that runs a nested VM is the test
bed for cloud-hypervisor and qemu work (bd myconfig-9wkp). It is a
config key, not a host option, because the host's part is only the
enabling of nesting (below); the per-run decision is policy.

**Layering: the `network` rule verbatim, across all three layers.**
An EARLIER layer's `nested-virt = false` is a deny no later layer
can lift — re-enabling against it is a hard merge error
(`NestedVirtUpgrade`), for every earlier/later pair. Otherwise any
layer may enable it; the default when every layer is silent is
`false`. Note the asymmetry that remains: a LATER layer's `false`
denies nothing by itself — a sidecar `nested-virt = false` is a
no-op that a user `true` overturns (the boolean mirror of `network`'s
value merge: each layer's "on" side wins; the hard error sits at the
same condition, a later layer trying to lift an earlier one's deny.
A sidecar author cannot pin a repo-wide nested-virt guarantee —
unlike `network`, whose sidecar `false` DOES deny repo-wide). The
`false` default is a
security decision, not a
convenience: nested VMX widens the host KVM attack surface (the
guest can now run its own KVM, and a bug in the host's nested-
virtualization implementation is a new escape path), and `-cpu host`
exposes the host CPU model to the guest — both are documented in
backends.md D9's table.

**A missing feature WARNS, it never blocks.** The two direct VM
backends implement the key. Every other backend drops it with a
warning and the run proceeds (exit 0, no `--nested-virt` in the
argv, no manifest marker) — never accepted-and-ignored, and never a
refusal:

- `krun`: libkrun 1.17.4's `krun_set_nested_virt` is macOS-only,
  and libkrunfw 5.3.0 ships `CONFIG_KVM` unset — the guest cannot
  run a nested VM at all.
- `podman-krun`: same guest kernel gap as `krun`, plus no virtio
  KVM passthrough in the crun/libkrun chain.
- `bubblewrap`, `nono`, `podman-gvisor`: no VM at all, no
  virtualization to nest.

The rule behind it: a run is refused when a key would WEAKEN or
WIDEN a boundary, not when it asks for capability the backend does
not have. A missing feature only ever removes capability, so the run
starts without it, the same way `store = "baked"` falls back to
`host` on a backend with no store disk and the same way D23's
unenforced resource limits warn. Refusals stay where a boundary is at
stake: the `network` narrowing, the merge's `NestedVirtUpgrade`, the
allowlist keys, the credential rules of D28.

The exceptions keep refusing, for their own reasons — none of them
is the missing-feature rule:

- `pids-limit` on the direct VM backends (D23): the key is an
explicit per-invocation LIMIT, and dropping a limit is the less
restrictive direction the boundary rule forbids. A warning covers the
host-wide defaults of the other limits because those are set once for
a whole host; a pin names THIS run.
- `display = "waypipe"` and `multiplexer = "orca"`: not a missing
feature but an unimplemented one — the guest has no channel to carry
the socket (`display`) or none of the tools the payload needs
(`orca`), so the run would start and die mid-session with the cause
far from the effect. Both are first-cut refusals with live work
outstanding (bd myconfig-6di.5.4/6di.5.7, bd myconfig-2m8); they go
away with the implementation, not with a warning.

The warning is printed BEFORE the session clone and shows on
`--dry-run` too, and the pipeline clears the merged key so the host
nesting pre-flight (next paragraph), the launcher argv and the
`--verbose` report all see a run without the feature.

**Host pre-flight and guest refuse-or-announce.** A
`nested-virt = true` run on a backend that HONORS the key requires
the HOST kernel's own nesting enabled:
`/sys/module/kvm_intel/parameters/nested` (or `kvm_amd`'s) must
read `Y` or `1` — the run path refuses otherwise, naming the
parameter (`boot.extraModprobeConfig = "options kvm-intel
nested=1"` is the NixOS spelling). A backend that dropped the key
runs on regardless: it has no nested VM to boot. Inside the guest,
the init refuses early when the manifest marks nested-virt but
`/dev/kvm` is missing (a TCG boot) — the store-disk marker's rule:
fail at the boot, not at the payload's first nested VM launch.
`mysbx doctor` reports the host's nested support as a WARN when it
is off (never a FAIL: the key gates one opt-in, not the backend).

**The kernel pin serves both modes.** The pinned guest kernel builds
KVM, KVM_INTEL and KVM_AMD in (`nix/microvm-qemu-kernel.nix`) — the
static init loads no modules. They are inert without VMX/SVM, so
ONE kernel serves both modes and the plain run's argv stays
byte-identical.

### D28: Credentials under `network = "proxy-only"` (bd myconfig-t24)

`network = "proxy-only"` (D20) is the no-key path: the host LiteLLM
proxy holds the model credential, and the sandbox reaches only that
proxy. The rules below make "no credential in the sandbox" an
enforced property instead of an intention. They apply to the profile
only — `network = "shared"` keeps today's `forward-env` behaviour.
`mysbx check` (cli.md D34) states the credential-shape findings of a
merged config without a run; the refusal here is the run-time half.

**Forward-env is narrowed to the display/locale/editor base.** Under
the profile the forwarded environment is exactly
`TERM COLORTERM LANG LC_ALL EDITOR VISUAL`. Every other name is
dropped, whether it came from a layer's `forward-env` (the generated
user config always carries the private flake's
`myconfig.ai.dev.mysbx.forwardedEnvVars` — model key, token and
base-URL names) or from `MYSBX_FORWARD_ENV`. Each dropped name is
listed in the report as `[dropped — network = "proxy-only", D28]`,
so the narrowing is visible, never silent.

**Credential-shaped `[env]` names are refused.** Every `[env]` name is
split at `_`; a part equal to `KEY`, `TOKEN`, `SECRET`, `PASSWORD`,
`PASSWD`, `CREDENTIAL`, `CREDENTIALS` or `AUTH`, or a name ending in
`APIKEY`, refuses the run (exit `70`, naming the file and the key).
`GIT_AUTHOR_NAME` and `KEYMAP` pass — the split is on `_` parts and
on the `APIKEY` suffix, not on substrings. `[nix]`'s `access-tokens`
and `netrc-file` are refused by the same rule.

**Dropped credential names get a fixed placeholder.** A name dropped
by the forward-env narrowing whose `_` parts match the credential
rule is set to the fixed value `mysbx-proxy-only` by mysbx, AFTER the
`[env]` check (so the injected name is not itself a refusal) and
announced in the report. A base-URL name is dropped without a
placeholder: the agents keep their baked `127.0.0.1:<litellm port>`
URLs, which under the profile resolve to the relay. The local LiteLLM
is keyless, so the placeholder is harmless.

**The D22 SSH key stays bound.** The profile does not remove the
per-repo keypair (D22) the payload can read. Documented residual
risks:

- A secret under an innocent-looking `[env]` name is not caught —
the rule is a heuristic on names, not a proof.
- The agent can read the bound D22 private key, and that key could
leave through the prompts the agent sends via LiteLLM to the model
provider. The profile constrains the sandbox's own sockets; it does
not construe the content the agent chooses to send.
- The supervisor's own environment is a third one; it is closed for
the bubblewrap-built tiers and audited on the podman tiers in the
section below, which also lists what stays open there.

Credential injection into the proxy (the egress broker adding the
LiteLLM master key on approved requests) is later work: bd
myconfig-n8kv.3 and `doc/TODOs/litellm-master-key-hardening.md`.

**The supervisor's own environment (bd myconfig-q8zg).** The forwarding
rules above govern the PAYLOAD's environment (`--clearenv` plus
`--setenv`). They say nothing about the environment of the process that
becomes the sandbox supervisor — and under `bubblewrap` that process is
PID 1 of the payload's pid namespace, so its `/proc/1/environ` is
readable from inside. Until bd myconfig-q8zg, the backend inherited the
invoking shell's whole environment: a credential the operator had
exported was readable from the sandbox with one `read()`, whatever
`forward-env` and `[env]` said.

The supervisor environment is now BUILT, never inherited, in both the
foreground and the detached path:

- `bubblewrap`, `nono` and the VM backends spawn the backend with a
cleared environment (`env_clear` in `lib.rs`). Nothing is re-added: the
backends are argv-driven, and the executable is resolved before the
clear so a bare `bwrap`/`nono` fallback still spawns.
- The detached inner (`detach.rs`) is launched with
`DETACHED_INNER_ENV` — `PATH`, `HOME`, `XDG_RUNTIME_DIR`, `TMPDIR`,
`XDG_CONFIG_HOME`, `WAYLAND_DISPLAY` — plus the `MYSBX_` pin namespace and the run's
narrowed forwarded environment (`collect_host_env`). Each of these is
a value the run itself computed — `WAYLAND_DISPLAY` included: the
inner's `display = "waypipe"` runs spawn the host-side waypipe client,
which needs the host compositor's name, and it is dropped again before
the backend. Nothing is inherited from the
launching shell. The forwarded names are for the PAYLOAD and stop at
the backend: the inner spawns it with a cleared environment (the rule
above), so the supervisor stays empty.

**Per-backend audit.** Whether the supervisor's environment is even
reachable depends on the pid namespace the backend gives the sandbox:

| backend | pid namespace | `/proc/1/environ` inside the sandbox | verdict |
| --- | --- | --- | --- |
| `bubblewrap`, `nono` | `--unshare-all` (own pid ns) | the bwrap supervisor — the process whose environment is cleared above | **closed** |
| `podman-gvisor` | podman default (private): the argv carries no `--pid`, no host `/proc` bind, and `/proc` is a protected mount DEST | the container's own init under `runsc`; the container env is the `--env` list (no `--env-host`) — except the proxy names podman forwards implicitly (bullet below) | **residual: proxy names** |
| `podman-krun` | podman default on the host side; the payload runs in a libkrun guest kernel | the guest's own init; `Env`/`args`/`WorkingDir` cross into the guest — `Env` again includes the proxy names podman forwards implicitly | **residual: proxy names** |
| `krun`, `microvm-qemu`, `microvm-ch` | the launcher's own bwrap view unshares NO pid namespace (see below); the PAYLOAD runs in a real guest kernel | the guest's baked init | **not affected** |

Two other places build a bwrap view. Neither matches the `bubblewrap`
row line for line, and only one of them has the closed property at
all — which is fine, because neither view is where a payload runs:

- The `krun`/`microvm-qemu`/`microvm-ch` wrap (the view the VM launcher
  runs in) emits `--clearenv`, so the launcher's environment is empty
  like any other supervisor's. It does NOT unshare the pid namespace:
  the only `--unshare*` it can emit is `--unshare-net`, and only for a
  run that does not share the network. Its `--proc /proc` therefore
  mounts the HOST's procfs, and host processes' `/proc/<pid>/environ`
  stay readable from the launcher. That does not reopen this finding:
  the PAYLOAD of these backends runs in the guest kernel, never in that
  view, so it cannot reach that procfs — which is all the table's
  `not affected` for these three backends rests on.
- The doctor's `bwrap_probe_argv` emits `--unshare-all` (`--share-net`
  when the run shares the network), so its supervisor shape does match
  the `bubblewrap` row. The CLEARING does not: neither that argv nor
  `run_probe` clears the environment. Nothing reads it back either —
  the probe runs `shell -c 'exit 0'`, a liveness check with no payload
  and no channel to a sandbox.

The podman client keeps mysbx's environment on purpose — it reads its
own runtime dir and registries — and that process lives in the host pid
namespace, invisible to a container with a private one. **Remaining
residual risk, both podman tiers:**

- Podman forwards the host's proxy variables implicitly: `--http-proxy`
  defaults to TRUE (`podman run --help`: "Set proxy environment variables
  in the container based on the host proxy vars (default true)"), and
  the argv mysbx emits does not disable it. The podman client inherits
  mysbx's own environment (the exclusion above), so a host shell's
  `HTTP_PROXY`/`HTTPS_PROXY`/`NO_PROXY` — including an authenticated
  `http://user:password@proxy:port` value — enter the container and
  its `/proc/1/environ` without any `--env` entry and without a
  `forward-env` name. This predates the built supervisor environment
  and stays outside it; closing it means emitting
  `--http-proxy=false` (which would also break the very proxy setups
  the default exists for) or validating the three names at the
  wrapper — both a deliberate operator decision, not taken here.
- The pid-namespace facts are podman's, `runsc`'s and `crun`'s
  defaults, not lines this repo pins: no `--pid` flag is emitted, so a
  host-wide `[containers] default_pid_ns = "host"` (or a runtime flag
  doing the same) would put the container in the host pid namespace. No
  live probe of `/proc/1/environ` under `runsc` is recorded yet.
- mysbx validates mount DESTS, not sources. A trusted layer entry
  `path = "/proc"` with `dest = "/hostproc"` is accepted, and under
  `--userns=keep-id` the host processes of the same uid — including the
  podman client, whose environment is deliberately not cleared — would
  be readable at `/hostproc/<pid>/environ`. This needs an explicit
  operator or sidecar mount; it is not reachable from the default argv.

**Summary.** Closed on `bubblewrap` and `nono` — the supervisor's
environment is built, not inherited, in every run mode, and a
regression test asserts that both the foreground and the detached
`/proc/1/environ` are free of the invoking shell's names
(`run_env_never_reaches_the_backend_supervisor`). Not affected on
`krun`, `microvm-qemu` and `microvm-ch`, for the reasons in the table
and the bullets below it. The podman tiers carry the proxy-name
residual above; the three podman bullets are the residual risk that
stays documented instead of closed.

### D29: `parent` — configuration inheritance

The user and sidecar layers may name another TOML file they inherit
from (the in-repo config is a single file — D38):

```toml
parent = "../shared-mysbx.toml"
```

The value is a path in the D8 spellings — absolute, `~/…` (against
the invoking user's home), or relative to the directory of the file
that declares it. Chains are supported: each parent may name its own
parent, and the whole chain is loaded ancestors-first, then folded
into ONE layer before the merge — `merge` and every backend stay
untouched, and the fold applies the same overwrite rules between
every adjacent (ancestor, child) pair as D7 applies between (user,
sidecar): the child may introduce keys and may tighten `network` /
`nested-virt`, but may not override an ancestor-set `[env]` or `[nix]`
key and may not widen what an ancestor narrowed. Per-file facts
survive the fold: a parent's relative `[[mounts]]` and `git-dirs`
paths resolve against the parent's own directory.

**A missing parent is a hard error.** Unlike the absent base layer
(an empty layer), a `parent` is an explicit reference; a dangling
one is a broken reference, and an unreadable or schema-broken parent
is a hard error naming the file.

**Cycles are refused.** The walk is iterative (no recursion, so a
long chain cannot overflow the stack first) and keeps a seen-set of
CANONICAL paths per chain: a file that re-enters its own chain —
through a symlink or `..` spelling as much as a direct self-reference
— is a hard error listing the chain. The seen-set is per chain: the
same file may legally appear in BOTH chains (a sidecar parent
pointing at the user config's own parent), because the two chains
are independent sequences. Sharing a file with unique-valued keys
(`[env]`) still trips the merge's override refusal — the merge
cannot see that both layers inherited the key — so a shared parent
carries additive keys (lists), not unique-valued ones.

**A parent inside the repo is refused (D3).** The sandbox can write
the repo, so repo content must not decide the configuration: a
parent whose canonical path is inside the repo the sidecar belongs
to is a hard error. The repo root is derived from the sidecar's
`.mysbx`-suffixed directory name (D2); a sidecar without the suffix
(a once-run's ephemeral `<temp>/sidecar`) has no derivable repo, and
the check is skipped rather than guessed.

### D30: `profile` — the launcher a configuration requires, enforced at start

Any layer may name the profile launcher every run of it must
start through (bd myconfig-011r):

```toml
profile = "assistant"
```

The value is a free-form name with a grammar, not a closed enum —
profile names are host-defined (the NixOS module's
`profiles.<name>`, bd myconfig-xl93, whose own `validProfileName`
spells the same `[a-z][a-z0-9-]*` rule the crate validates here):
lowercase alphanumeric with internal hyphens. `once` is refused —
it would collide with the base once entry's argv[0] spelling, and
a profile that collides with an existing binary name cannot work.

**The gate is start-time, not config-time.** The merged `profile`
refuses the run (exit 70, cli.md D8) unless the invocation actually
IS that profile's launcher. It sits at step 4b — post-merge, before
the session clone and before the `--dry-run` early return — so a
dry run audits the refusal too, and it covers every run mode,
including the inner of a detached run and once-mode runs. The verbs
that never start a sandbox (`ssh-pubkey`, `doctor`, `init`, `edit`,
`status`) bypass the gate by construction: they never reach step 4b.
That is intended — the gate polices SANDBOX STARTS, not
administrative reads — and must not be "fixed" into a global check.

**Invocation identity is an env pin, not argv[0].** argv[0] does not
survive a makeBinaryWrapper chain (each `exec` resets it to the
literal program path — the `once.rs` lesson, cli.md D22), so the Nix
wrapper pins `MYSBX_PROFILE` on every flavor launcher it builds; the
base wrapper pins nothing, and an unset variable IS the base
launcher's identity. The argv[0] `mysbx-<name>` parse stays as the
fallback for the unwrapped crate, where argv[0] really is the
symlink the operator typed; under once-mode (`once::active()`) only
the pin counts, because a flavor's once entry `mysbx-<profile>-once`
would misparse. `MYSBX_PROFILE` is unrelated to
`MYSBX_NONO_PROFILE` (a nono backend operator knob naming that
backend's own profile file): the two share a word, nothing else.

**A consistency contract, not a security boundary.** The invoking
user can set `MYSBX_PROFILE` themselves (the same trust level as
`MYSBX_ONCE`); overriding it changes only which launcher the gate
admits, never what runs inside the sandbox — the actual tool closure
is the launcher wrapper's embedded `MYSBX_TOOLS_PATH` either way
(D14). What the gate protects is the accident barrier (D9): a repo
configured for the assistant launcher does not silently run with
the base closure because the operator typed the wrong binary.

**Layering: any layer decides, the later one wins, no hard error**
(the three-layer rule of D38: `sidecar.or(repo).or(user)`). Like
`backend` and `multiplexer` the key is not an access grant, so
there is no `network`-style narrowing rule and no `[env]`-style
override refusal: whichever layer is later in the merge order wins
when several decide (the sidecar over the repo over the user; in a
parent chain, the child — D29), and the fold carries the resolved
value into the merge. A disagreement is resolved, not refused,
deliberately: a user layer may demand a profile host-wide and a
single repo's sidecar or in-repo config may narrow the demand per
repo, exactly as they override `backend`.

**The NixOS module wires both ends.** Each flavor wrapper pins its
own name (`profile = <name>` in ./nix/mysbx.nix, exposed as
`passthru.profile`), and the new `config.profile` option (null
default, `strMatching "[a-z][a-z0-9-]*"`) renders the key into the
generated user config — this is how a host enforces a profile
host-wide. An eval assertion demands a configured profile exist in
`profiles`: demanding a launcher nothing provides would refuse
every run of the user. With `config.profile = null` the generated
config text is byte-identical to the pre-D30 one (the key renders
only when set), and the base wrapper's behaviour is unchanged.

### D32: `default-agent` — the agent an interactive session starts

Any layer may name the agent kind the interactive session of
THIS host or repo starts (bd myconfig-fv4h):

```toml
default-agent = "pi"
```

The value is a FLAT STRING naming a kind of the pinned registry —
never a command and never arguments: D4's "configuration that names
a command is configuration that executes" applies in full, so the
command/argv live only in the NixOS registry
(`myconfig.ai.dev.mysbx.agents.<kind>.command`/`.args`), rendered by
the module into a store file the wrapper pins as
`MYSBX_AGENTS_FILE`, and the kind list itself as
`MYSBX_AGENT_NAMES`. A key naming more than the kind would be host
configuration the sandbox could read but not reach — the same gap
D17 keeps the multiplexer value free of.

**Grammar and resolution.** The kind must match
`[a-z][a-z0-9_-]{0,31}` — a value failing it is a usage error (2)
before the registry is consulted; a well-formed kind the pinned
registry does not carry is a refused run (70) naming the carried
set, the `backend` refusal's shape. Resolution happens at step 3ab
of the interactive pipeline, after the merge and before the argv
build, so `--dry-run` reports the agent a real run would start.

**Precedence: one run beats the layers, the later layer wins.**
`--agent <kind>` (and its `--<kind>` shorthands)
override every layer for one invocation, `--no-agent` starts the
session without one, and any two selections in one invocation are a
usage error naming both (cli.md D32). Between the layers the rule is
`sidecar.or(repo).or(user)` — the sidecar over the in-repo config
over the user config (in a parent chain, the child — D29), exactly
as `backend` and `multiplexer` resolve.

**Scope: interactive payloads only.** A `run -- CMD` starts no
agent — the command IS the payload — and every verb refuses the
flags. The resolved agent reaches the entry scripts as
`MYSBX_AGENT_KIND`, `MYSBX_AGENT_COMMAND`, `MYSBX_AGENT_ARGC` and
`MYSBX_AGENT_ARG1..N`, emitted by every backend's argv builder as
part of the `[env]` segment so no layer can spoof them; the entries
are agent-agnostic (one build serves every choice) and start the
agent only when the env is set — the no-agent run keeps the
byte-identical argv the checks pin.

**The NixOS module wires the defaults.** `defaultAgent` (null
default) renders the key into the generated user config only when
set — a host without a default seeds nothing and the generated
text is byte-identical to the pre-D32 one. Eval assertions
demand a configured kind be registered, match the grammar, and
not collide with a reserved CLI word (the `--<kind>` shorthand
must not shadow `--backend`, `--multiplexer` or the flag words).

### D33: MCP is mounted tooling, not a config key (bd myconfig-9y4c)

The sandbox's MCP server definitions reach the payload the same way
every other agent tooling does — mounts plus PATH plus forwarded env —
with NO dedicated `config-schema` key: `programs.mcp.servers` is
home-manager's single source of truth, rendered into pi's user-level
`.pi/agent/mcp.json` by the shared generator
(`myconfig.ai.dev/programs/pi-mcp-servers.nix`) and mounted read-only
via the user config layer's mounts (`mkSandboxConfig` `extraFiles`,
D6). A stdio server's binary rides `extra-tools`, its secrets ride
`forward-env-vars` — `{env:NAME}` placeholders become `${NAME}` in the
render — and a remote server needs a `network` policy that permits it.
The rendered file is sandbox-only store content; the host's copy stays
runtime-managed (`pi mcp add`). The user-level mount is the trusted
HALF of pi's two-layer registry, not the only one pi loads: the
sandbox's trust extension auto-answers pi's project-trust prompt
(`mysbxTrustExtension` in
`myconfig.ai.dev/programs/programs.pi-coding-agent/default.nix`),
so pi ALSO reads a project-level `.pi/mcp.json` inside the mounted
repo — and a project entry REPLACES a same-named user entry (upstream
docs/mcp.md). That is accepted runtime behavior under the
project-trust doctrine: inside a mysbx jail, trusting the repo grants
nothing the confinement does not already enforce (the same reasoning
that auto-answers the prompt), and the repo could ship its own agent
definitions either way. The drift hazard this design closes: a
subtree listed without its `extraFiles` entry materializes an EMPTY
DIRECTORY named `mcp.json`, which pi fails to parse — hence gate,
path and content come from one shared generator, and
`mysbx-mcp-mounts-test` pins it.

### D34: `host-services` — named HOST loopback forwards for the
### proxy-only channel (bd myconfig-db56)

`[[host-services]]` rows extend the LiteLLM pattern (D20's broker
transport, egress-connect.md E7): a `network = "proxy-only"` run can
reach NAMED services listening on the HOST's loopback — an HTTP MCP
server on the host (the bd myconfig-9y4c use case D33 left open), bd's
own socket, any pinned loopback upstream — through the per-run egress
broker, without the service ever binding a non-loopback address.

A row is `name` + `port`, nothing else spellable:

```toml
[[host-services]]
name = "my-mcp"
port = 8765
```

The TARGET is not a key: a row always forwards to `127.0.0.1:<port>`
on the host (the broker's own netns), because a spellable address would
make the row an address grant — the one thing E9's loopback exemption
exists to prevent. The NAME is the policy, like `allow-domains`:
lower-cased at parse, the payload selects the row by
`CONNECT <name>:<port>`; `localhost` (the in-sandbox relay's own name,
bound over /etc/hosts) and IP-literal names are refused.

The rows ride the broker argv, pinned and never resolved
(`--host-service <name>=127.0.0.1:<port>`, one flag per merged row), so
they earn the E9 loopback exemption the same way the LiteLLM upstream
row does. The Landlock fence (E10) carries every row's target port, and
a wrong port under a row's name is a DENY — the row pins the
name+port conjunction. No proxy variable is injected for a row (E13's
namespace stays the model lane's); the payload reaches the forward by
CONNECTing the name explicitly. Full design:
egress-host-services.md E15.

Pairing (E7's rule on the new key): the rows are legal only on a
Broker-channel backend (`bubblewrap`, `podman-gvisor`, `krun`,
`microvm-qemu`, `microvm-ch`) under `network = "proxy-only"`; next to a
shared, absent or `public` network, or on a backend without the broker
channel (`nono`, `podman-krun`), the run is REFUSED
(EXIT_INFRASTRUCTURE) — never a silently dropped row.

Merge (D15's rule): the user layer's rows first, the later layers'
added (in-repo, then sidecar), deduplicated by name keeping the
first occurrence; a name spelled with DIFFERENT ports in two layers
is a merge refusal, not a
first-win — either silent resolution would drop a row an operator
wrote, and one selector cannot select two forwards. A name repeated
within ONE file is a schema error.

### D35: `must-use-session` — refuse every run that would mount the repo itself

Any layer may demand clone mode (workspace.md D1): a `true`
refuses every run of this configuration that does not carry
`--session NAME`, because a live run's one implicit bind is the
repo itself (D13) — tracked AND untracked files alike:

```toml
must-use-session = true
```

**Why a key at all.** The live mount is the workspace's whole
point (D13: "always mounted read-write at its real host path"),
so it cannot be removed — but it is also the one mount a session
clone does not carry (workspace.md D3: the clone is bound at the
repo's path, the host repo is not mounted at all). A repo holding
secrets that never enter git — `.env` files, git-crypt-encrypted
working copies, key material in untracked scripts — has exactly
one mount shape that keeps them out of the sandbox, and this key
makes that shape mandatory instead of a habit.

**The gate is start-time, not config-time.** Like the profile gate
of D30 the refusal sits at step 4-bis of the pipeline (lib.rs) —
post-merge, before the session clone and before the `--dry-run`
early return — so a dry run audits the refusal too, and it covers
every run mode: the bare form, `run -- CMD`, the inner of a
detached run (the live-repo bind is the one thing they share) and
once-mode, which mounts the live repo and refuses `--session`
outright (cli.md D22) — a host-wide demand (the user layer is the
only one once-mode reads) therefore refuses once-runs with the same
message, and the ephemeral temp sidecar can never demand anything.
The host-side verbs (`status`, `doctor`, the session and worktree
noun groups, `ssh-pubkey`) bypass the gate by construction — they
start no sandbox.

**An accident barrier, not a security boundary.** The invoking
user can edit the sidecar and remove the key (the same trust
level as every configuration, D5); what the gate protects is the
default shape of a run — an agent started bare on such a repo
cannot reach the untracked secrets, and a `--session` run is the
only one that starts. Like `profile` (D30) the key DEMANDS, it
never GRANTS: nothing about the sandbox's confinement changes,
only which workspace it may write.

**Layering: any layer decides, the later one wins, no hard error**
(the three-layer rule of D38: `sidecar.or(repo).or(user)`). Like
`backend` and `profile` the key is not a host-access grant, so
there is no `network`-style narrowing rule: whichever layer is
later in the merge order wins when several decide (the sidecar over
the repo over the user; in a parent chain, the child — D29). A user
layer may demand clone mode host-wide and a single repo's sidecar
or in-repo config may lift it (or the reverse) — the trusted layers
are trusted (D7), the in-repo layer speaks only after hash
acceptance (D38), and the key is an accident barrier either way.

**Scope: `--session` only.** The gate checks `flags.session`
alone: `--ro <path>` additions remain legal next to a session
(workspace.md D4 allows `--ro`, refuses `--rw`), and no other
flag composes a live-repo mount away.

### D36: the repo may ship `.mysbx/config.toml.template`

A repository whose authors already know its policy can carry the initial
config inside the checkout: `.mysbx/config.toml.template`, a file in the
`.mysbx` **directory inside the repo** (the sidecar `<repo>.mysbx` stays a
sibling outside it, D2). When it exists, `mysbx init` (and `mysbx edit`,
which writes the same fresh file, cli.md D12) takes its text **verbatim**
as the body of the fresh sidecar `config.toml` — active keys included —
instead of the built-in template. The repo's sandboxing defaults then
travel with every clone, and the operator reviews a file the repository
author wrote rather than a generic one.

The recorded keys still ride along: the `multiplexer` value recorded from
the user layer (D17) and the `default-agent` (D32) are spliced in at the
root-table insertion point (`toml::layout`) — before the first table
header, above its documenting comments — because a root key appended
after `[env]` would silently belong to that table. A key the template
already decides ACTIVELY is not recorded at all: writing the user layer's
value next to the template's own would emit the key twice, a TOML
duplicate-key error that would make the fresh config unparsable. The
git-dir approvals of `init` (D13) are appended the same way as before.

**A template that does not parse is refused.** The template is repo
content, and repo content is untrusted (D3): a syntax error or unknown
key in it must fail `init`/`edit` loudly, naming the file, rather than
initialize the repository with a config no run can read — or silently
fall back to the built-in template, which would strand the repo's own
defaults. A template that exists but cannot be read (permissions) is the
same kind of refusal.

**What the template decides is policy, by the operator's review.** The
file `init` writes is OUTSIDE the repo (D2): the operator reads it before
the first run, exactly as with the built-in template. Nothing about the
merge order changes — the sidecar still wins over the user layer (D7).

### D37: writable-grant hygiene — `[masked]`, `[protected]`, `deny-paths`, deny-scan

The repo bind is rw and wholesale (D13): the payload can read and write
everything in the repository. That trust covers *code*; it does not have
to cover every secret the operator parked next to it — a `.env` with
deployment tokens, a `credentials.toml`, a stray `id_rsa`. And a granted
ro mount of a *subtree* may carry a credential file inside it, where no
guard looks (D14 refuses home mounts, D15 state-tree policy checks guard
the sidecar — nothing vets arbitrary granted subtrees). This record adds
the three path-based narrowing keys the related-work study distilled from
clampdown and omac (bd myconfig-f852,
ideas/writable-grant-hygiene.md): **masked** and **protected** paths
inside the writable workspace, **deny-paths** inside granted mounts, and
a **deny-scan** report for granted ro mount sources.

#### The keys

```toml
masked = [".env", ".cargo/credentials.toml"]     # repo-relative, workspace-shaped
protected = [".git/config", ".mcp.json"]          # repo-relative, workspace-shaped

[[mounts]]
path = "~/.config/something"
dest = "/mysbx-home/.config/something"
deny-paths = ["~/.config/something/id_rsa"]     # host-shaped, must be inside the mount
```

- **`masked`** = workspace-relative paths bound to `/dev/null` (a
  PRESENT file) or to an empty read-only directory (a present
  directory entry); an ABSENT entry is SKIPPED, never materialized
  (PR-119 round-2 A — the materialization stubs landed on the HOST
  checkout through the rw workspace bind, where they then counted
  as "present" on every later run). Existence at launch is the
  contract: the bind is emitted only over what the operator's tree
  actually carries, so nothing is created on the host and nothing
  pre-exists to be read. A masked path is unreadable AND unwritable
  from inside — writing to it hits the read-only `/dev/null` bind.
- **`protected`** = workspace-relative paths bound READ-ONLY when
  present, SKIPPED when absent (round-2 A — no empty stub may be
  planted on the host checkout either). The payload may *read*
  them (`.git/config` is needed for git to work at all) but never
  *write* them — the session-integrity guard: a file inside a writable
  grant that the operator's *unsandboxed* next run (or host tooling)
  consumes (agent config, git hooks) must not be writable from inside
  the box. PR-119 finding 2 narrowed what argv can promise, and the
  record follows the code: the guard pins the PATH, not the
  directory entry — `.git/config` is ro-bound, but `.git` itself
  stays writable in a plain repository (it is a directory inside
  the rw workspace bind, and no bind mount can refuse the rename of
  an ancestor of a mount point: `mv .git .gitx; mkdir .git` moves
  the protection out of the way and plants a fresh writable
  `.git/config` the next unsandboxed git would read). What the key
  buys is mid-session tampering protection of the named paths
  (plus the launch-time symlink refusal below) — it is NOT a
  host-persistence guarantee against a hostile payload renaming
  directories, and the earlier drafts' "host-persistence guard"
  name promised more than argv can enforce. A repo whose git
  metadata must survive a hostile session intact has the stronger
  tools: `must-use-session` (D35, the host repo is not mounted at
  all) or reviewing before the next unsandboxed git run.
- **Mask wins over protect**: a path in both lists is masked, never
  protected — the stricter bind is the only sound combination. The
  comparison is PATH-BASED, not string-based (PR-119 finding 6):
  the trailing `/` is a shape hint, not a path component, so
  `masked = [".aws/"]` masks a sidecar's `protected = [".aws"]`
  and `protected = [".aws/credentials"]` alike — a repo-side layer
  can never lift a user-layer mask by re-spelling the path. A
  protected entry at or below a masked one collapses into the
  mask (one bind, the stricter source); the resolved set is
  computed once at argv-build time from the merged lists. A
  protect ABOVE a mask no longer unmasks it (PR-119 round-2 C):
  the argv emits every protect FIRST and every mask LAST — later
  binds win — so `protected = [".devcontainer"]` plus
  `masked = [".devcontainer/.env"]` lands the `/dev/null` over the
  secret INSIDE the ro-bound directory, and both orders of
  declaration enforce the same tree.
- **`deny-paths`** = a per-`[[mounts]]` row key vetoing HOST subpaths
  inside that otherwise-granted mount: the row grants the tree, the key
  carves out the one credential file inside it — the missing expression
  between "mount all" and "refuse" (omac's `filesystem.deny`). It does
  NOT apply to the repo (that is `[masked]`); a `deny-paths` entry
  outside its own row's mount source is a schema error, refused at
  parse time. Emitted as `/dev/null` binds AFTER the mount — later
  argv binds win. Unlike `masked`/`protected`, every entry MUST EXIST
  at merge time (D8's rule for host paths, shared with the row's own
  `path`): `canonicalize` refuses an absent entry, so an operator
  cannot pre-veto a credential file that does not exist yet —
  fail-closed and deliberate (bd myconfig-dpab): the merge has no
  host-write hazard to avoid here (the entry names a path OUTSIDE
  the workspace bind), and a skipped veto would be
  accept-and-ignore (D34) — an operator's explicit carve-out
  silently missing from the argv is the worse failure. The
  mask/protect skip-if-absent rule exists for the opposite reason:
  materializing THOSE stubs plants them on the host checkout
  through the rw workspace bind.

**Path grammar.** `masked`/`protected` entries are workspace-relative:
the same spelling rules as `state-dirs` (no leading `/`, no `~/`, no
`.`/`..`), because they name paths *below the workspace bind* (the repo
root in a live run, the clone in a session run — D13/D3), and the
in-sandbox location is exactly `<workspace>/<entry>`. `deny-paths`
entries are HOST paths in the D8 spellings (absolute, `~/…`, relative to
the declaring file), canonicalized eagerly like every other host path,
and each must be at-or-below its own row's canonicalized `path`.

#### Existence-at-launch (no host writes, worktrees included)

Round 1 materialized every absent entry at launch: bwrap's
`--ro-bind /dev/null <dest>` and `--tmpfs <dir>` create the dest's
parents and the dest itself when missing — and under the READ-WRITE
workspace bind, that mkdir lands on the HOST checkout, not the
namespace (PR-119 round-2 A: a dry-run argv run under bwrap 0.9
left `.env` and `.aws/` in the repo, and the stubs then counted as
"present" on the next launch). The emission therefore binds ONLY
what exists at launch:

- **A present masked file** → `/dev/null` ro-bind over it; **a
  present masked directory** → empty tmpfs + `--remount-ro`
  (podman: `type=tmpfs,…,ro`) over it; **a present protected
  entry** → `--ro-bind` of the real path. An absent entry — or
  one whose parent chain is not directories (round-2 B: the old
  `--dir` prerequisites made bwrap abort with `Can't mkdir parents
  … Not a directory` in a real `git worktree add` checkout) — is
  skipped, emitting nothing, creating nothing.
- **A linked worktree's `.git/<rest>` entries target the git
  dirs.** When the workspace's `.git` is a FILE and the run binds
  the git dirs it points at (a live or once run — D13's
  `git_dirs`, rw at their identity paths), `.git/<rest>` names
  `<git-dir>/<rest>` in every bound git dir (the common dir and
  the per-worktree gitdir), plus `<git-dir>/config.worktree` for
  `.git/config`. So `.git/config` protects the common dir's
  `config`, `.git/hooks` protects `<common>/hooks`. The binds are
  identity binds (source = dest) emitted after the git-dir binds,
  so they win; the same existence and symlink rules apply to the
  mapped paths. A clone workspace binds no git dir and keeps the
  workspace-path behavior. A submodule's `.git` FILE takes the same
  path when its gitdir is bound.
- **No symlink is ever followed below the workspace source.** A
  `masked`/`protected` entry whose path (or any parent component
  of it) is a symlink is a REFUSED run: `--ro-bind` resolves its
  source on the host, so a protected bind through
  `.devcontainer -> ../..` would carry host content from OUTSIDE
  the workspace into the sandbox, and a mask through a symlinked
  parent would bind over the redirected path while the real one
  stays exposed.
- **A masked directory tmpfs is read-only.** bwrap's `--tmpfs`
  starts writable; the argv follows it with `--remount-ro` of the
  same dest, so the empty directory is empty for good.
- **Protects come first, masks last** (round-2 C): the argv order
  is the mask-wins enforcement in BOTH directions — a mask below
  a protect lands on top of the protect's ro-bind, and a protect
  below a mask is dropped from the protect set.

**An absent entry is not protected against creation.** Creating the
path later hits the workspace bind, which is rw, so the payload can
write a `.env` or a `.mcp.json` the config meant to mask or protect.
The launcher cannot close that gap without host writes; it detects
it instead:

- Every launch outside a session (dry runs and the detach handoff
  excluded; a detached run's inner launch records) records the masked and protected
  entries that are absent at launch (trailing `/` trimmed, one per
  line) in `<sidecar>/hygiene-absent`, written atomically when the
  sidecar directory exists.
- The next launch reads the previous record first and prints
  `mysbx: warning: <path> did not exist when the previous run
  started and exists now — …` for each recorded entry that exists
  now.
- A `--once` or `run --result` launch, which waits for the payload,
  repeats the check against its own launch set after the payload
  exits (`… when this run started …`). The default exec launch
  replaces the launcher, so only the next launch can report.

The warning is the signal to review the file before a host tool
trusts it; the entry is bound normally from the next launch on,
because it now exists.

#### Layering: the user layer is the baseline, the sidecar may only ADD

Both keys concatenate like `state-dirs` (D15's merge precedent): the
user layer's entries first, the sidecar's added, deduplicated keeping
the first occurrence. A sidecar may add masked/protected entries beyond
the host-wide baseline; it may NOT remove one — the entries are a
*set*, not a list the later layer replaces, so a sidecar "removing" an
entry is a no-op (it was never a list to rewrite), and the merged set
only ever grows. Removal is INEXPRESSIBLE rather than refused (bd
myconfig-dpab): the schema has no override and no deletion spelling —
there is no sidecar syntax an attempted removal could be written in,
so no exit-70 refusal exists to fire. What is pinned instead is the
invariant the acceptance criterion wanted: the merged set is a
SUPERSET of the user layer, per key, no matter what the sidecar
writes (a subset sidecar merges to exactly the user layer; a
merge-test asserts it). This is D13's doctrine in a new spelling:
the repo is rw by design, masking is narrowing the OPERATOR
configures (defaults included), and repo-side configuration (a
sidecar) can never widen it.

#### The default template

The generated user layer (`myconfig.ai.dev.mysbx.config.masked` /
`.protected`, seeded by the NixOS module) ships a curated default set
distilled from clampdown:

- masked: `.env`, `.env.local`, `.npmrc`, `.netrc`, `.pgpass`,
  `.pypirc`, `.aws/`, `.kube/`, `.cargo/credentials.toml`,
  `.docker/config.json`;
- protected: `.git/config`, `.git/hooks`, `.gitmodules`, `.mcp.json`,
  `.devcontainer`.

**The resolved open question — `.envrc` is NOT in the default masked
set.** A masked `.envrc` breaks `direnv` inside the sandbox (direnv
reads `.envrc`; the masked bind hands it `/dev/null`), and direnv
workflows are legitimate inside mysbx (the operator's own nix-based
repos use them; the sandbox home carries a working direnv). The
default therefore EXCLUDES `.envrc` and relies on the deny-scan report
(below) to name it as a warning — an `.envrc` typically *exports
secrets from other files* rather than containing them, and masking it
would deny a working tool to protect a file that usually sources the
already-masked `.env`. A repo that wants it masked writes it in the
sidecar: `masked = [".envrc"]` narrows further, which the merge rule
admits. `allow-domains`-style host-wide config (`…config.masked`)
may of course include it — the default is a *curated* starting set,
not a cap.

**The defaults travel with a provenance marker (PR-119 round-2 D).**
The generated user layer always renders its `masked`/`protected`
values, together with `hygiene-default = true` when (and only
when) they are the curated defaults; the crate honors the marker
from the USER layer only. Round 1 suppressed the defaults at
generation time when the host-wide `backend` was a VM one — but
the refusal the crate applies is per RUN and per resolved backend,
so `--backend krun`, a `--krun` flag or a sidecar
`backend = "krun"` on a bubblewrap host still met a refusal over
keys the host machinery seeded, with an error telling the
repository to drop keys the merge rule forbids it to drop. With
the marker, a VM-resolved run SKIPS the seed (with a note naming
it) and proceeds; an explicit value — a hand-written layer (no
marker) or a sidecar entry (which clears the marker) — still meets
the honest refusal.

#### Per-backend honesty: the refusal matrix

Enforcement is bind-mount-based: Landlock cannot deny a subtree of a
granted rw tree, so the masks/denies ride the argv of the backends
that build bind lists. The `krun`, `microvm-qemu` and `microvm-ch`
backends share their trees over virtiofs, where no per-subpath bind
can be expressed — the D34 per-backend honesty rule applies:

| backend | `masked`/`protected`/`deny-paths` | deny-scan | excluded files |
| --- | --- | --- | --- |
| `bubblewrap` | ✓ (bwrap binds after the repo bind) | ✓ | ✓ |
| `nono` | ✓ (same bwrap view; nono Landlock unchanged) | ✓ | ✓ |
| `podman-gvisor` | ✓ (`--mount type=bind` of `/dev/null` after the mounts) | ✓ | ✓ |
| `podman-krun` | ✓ (same builder; the binds are host-side podman mounts) | ✓ | ✓ |
| `krun` | **refused** (exit 70) | ✓ (host-side walk) | ✓ |
| `microvm-qemu` | **refused** (exit 70) | ✓ | ✓ |
| `microvm-ch` | **refused** (exit 70) | ✓ | ✓ |

**The resolved open question — flat refusal, not
masked-path-exists.** The degraded VM variant ("refuse only when a
masked path exists at launch") was REJECTED: it is a TOCTOU rule
wearing a denial's clothes — the check races the very appearance of
the file that materialization exists to handle, and a config that
is *sometimes* enforced is worse than one that is honestly refused
(the operator switches the backend or removes the key). The refusal
sits at step 4b of the pipeline (lib.rs), BEFORE the session clone
and the `--dry-run` early return, so a dry run audits it too; it
names the backend and the reason (virtiofs shares cannot express
subtree masking), and the keys are never silently dropped
(D34: refuse-or-announce, never accept-and-ignore). The refusal is
gated on the merged set being non-empty; a VM run whose layers
declared NOTHING is a run with no masking policy at all and
proceeds — and the provenance marker above keeps that honest on
module hosts in both directions: a VM run whose only hygiene keys
are the seeded defaults proceeds (the seed is skipped with a
note), while a run whose layers decided hygiene EXPLICITLY — a
hand-written value, or a sidecar entry — meets the refusal, which
is the honest outcome: the operator removes the seeding for
VM-first repos or switches the repo's backend.

#### Deny-scan: the report-only walk

At launch, one walk of the ro mount *sources* (and the workspace for
`.envrc`-shaped files): files whose names match the dotenv/credential
shape (any `.env*` prefix — which subsumes `.envrc`, so it is not
listed — the exact names `.netrc`, `.npmrc`, `.pgpass`, `.pypirc`,
`credentials.toml`, `id_rsa`, `id_ed25519`, or a `.pem`/`.key`/`.p12`/
`.pfx` extension) are listed in the
`--verbose` report as `warning:` lines. Coverage is PATH-BASED (bd
myconfig-dpab): a masked DIRECTORY swallows every shaped file inside
it — the walk reports the gaps, not the coverage. Report-only: no
masking, no refusal — omac's "warn, don't silently pass" without
adopting its dialogs. The walk runs HOST-side before the backend
starts, so it works on every backend.

#### Deliberate non-goals

- **Not content inspection.** Nothing reads the masked files; the masks
  are path-based binds decided by the trusted layers.
- **Not a repo-content trust change.** D13 stands: the repo is rw by
  design; masking is operator-configured narrowing, and repo-side
  configuration can never widen it (the merge rule above).
- **No background re-scan watch.** The launch-time binds make the
  watch unnecessary, and a background scanner is a host-side process
  model mysbx deliberately lacks.
- **Not the repo mount's replacement.** `must-use-session` (D35) stays
  the stronger tool for repos whose *code itself* must stay out; the
  mask set is for the secrets parked next to trusted code.

### D38: the in-repo config — a third layer behind hash acceptance

`<repo>/.mysbx/config.toml` is read by a run: it is the third
configuration layer, between the user config and the sidecar (D1).
It is repo content (D3), so it enters the merge only after the
operator accepted its exact bytes — the acceptance is the marking
that makes untrusted content readable, and it is an operator action,
like every other trust decision of this file (D13's git-dir
approvals, D36's template review).

**The record.** The acceptance lives in the sidecar:
`<sidecar>/accepted-repo-config.txt`, one line in sha256sum style —
the 64-hex sha256, two spaces, `.mysbx/config.toml`. The hash is of
the file's RAW BYTES (the zero-dependency sha256 of `sha256.rs`), not
of the parsed config, so any edit — a comment, a newline — changes
the digest and re-asks. A missing, malformed or unreadable record
reads as "not accepted": the gate fails closed to a re-ask, never to
acceptance. The record itself joins the policy-file guard set (D7):
an `rw` bind that would expose it — including under `--config`, where
the sidecar's own `config.toml` is no longer the guarded file — is
refused, because a policy file the sandbox can write steers the NEXT
run of itself.

**A single file.** A `parent` chain in the in-repo config is refused
at load, naming the declaring file: the record covers exactly one
file, so a chain could slip unaccepted content in behind the
accepted bytes. The D29 chain rules apply to the user and sidecar
layers only.

**The gate.** An absent file has nothing to accept. A file whose hash
matches the record passes silently and writes nothing. A changed (or
first) hash is accepted by `--accept-repo-config` or an explicit
`y`/`Y`/`yes` at a terminal prompt on stderr; without the flag and
without a terminal on stdin the run is refused (`70`, hint
`repo-config-not-accepted`) — the gate never prompts a script. A dry
run prints the acceptance but writes no record: a dry run creates
nothing. The gate sits in the pipeline AFTER the D13 init check and
before the merge — an un-inited repo refuses with the `mysbx init`
hint, never the gate's — so a detached run's foreground pre-flight
runs it too: the acceptance is recorded there, after the operator's
consent, and the inner run passes silently.

**The TOCTOU re-check.** The gate hashes the file, and the loader
re-reads it from disk. After the load the pipeline re-hashes and
compares against the accepted hash: an edit landing in that window
is a refused run, not a silently applied one.

**The merge.** The repo layer follows the layer rules, with one
deliberate asymmetry amending D7:

- `[env]` and `[nix]`: a USER-set key is unoverridable by both later
  layers — D7's rule, unchanged — but the SIDECAR may override a
  repo-set key. The sidecar is the operator's per-repo layer over
  repo content; that the repo may not override the user while the
  sidecar may override the repo is exactly the order of D1's list.
- `network`: stricter-of-all-three — the merged value is the minimum
  across the three layers, so a later layer may tighten an earlier
  one, never widen it, and widening against ANY earlier layer is the
  `NetworkUpgrade` refusal (D20).
- `nested-virt`: an earlier explicit `false` is final — a later
  layer's `true` is the `NestedVirtUpgrade` refusal — but otherwise
  ANY layer's `true` wins: a later layer's `false` denies nothing by
  itself, the mirror of D27's rule (D27).
- scalars (`backend`, `multiplexer`, `display`, `store`, `profile`,
  `default-agent`, `must-use-session`, the resource limits):
  `sidecar.or(repo).or(user)` — the later layer wins, D17's rule
generalized to three layers.
- lists (`[[mounts]]`, `state-dirs`, `forward-env`, `allow-domains`,
  `connect-ports`, `listen-ports`, `[[host-services]]`,
  `masked`/`protected`): concatenated user → repo → sidecar, each
  under its own deduplication rule (mounts keep duplicates and the
  later bind wins; the rest drop duplicates keeping the first
  occurrence).
- `git-dirs`: the repo layer's entries parse and canonicalize like
  any other (a dangling entry is a hard error, D8) but do NOT join
  the approval set — repo-writable content must not be able to grant
  its own `.git` binds (D13: the approvals come from the trusted
  layers only). D28's credential-name scan covers the in-repo file
  like every other layer's.

**mysbx-once reads none of it.** The once run is ephemeral (cli.md
D22): no gate, no in-repo layer, and `--accept-repo-config` is
refused — its temp sidecar has no next run to carry an acceptance.

**The read-only consumers.** `status`, `check`, `doctor`, the `tui`
picker and `ssh-pubkey` load the in-repo layer through one
read-only door — no gate, no prompt, no record write. `status`
renders the acceptance state (absent / accepted / changed / not
accepted / broken) computed fail-closed, and a BROKEN in-repo config
is excluded from the merge and marked rather than silencing the
report: a run would refuse the file, and status shows what is
knowable and says so. `check` and `doctor` keep refusing on ANY
broken layer — validation is their job.
