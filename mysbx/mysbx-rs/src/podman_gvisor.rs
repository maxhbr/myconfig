// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The podman backend argv builder (runsc and crun/libkrun).
//!
//! Precedent: the gvisor tier (modules/myconfig.ai.dev/sandboxes/
//! myconfig.ai.gvisor-agent-sandbox/, tier 3.5) runs rootless podman
//! with the runsc runtime, supports `--mount HOST:DEST[:ro|rw]`,
//! network isolation (`--network=none` or pasta spec), and resource
//! limits (`--memory/--cpus/--pids-limit`).
//!
//! This backend maps the mysbx merged config (mounts, network policy,
//! env, state-dirs, multiplexer payload) onto a podman invocation with
//! a confining OCI runtime. It is the SECOND backend and doubles as the
//! proof that the backend seam is general. It serves TWO backend values
//! (docs/design/backends.md D2): `"podman-gvisor"` runs runsc (gVisor's
//! user-space kernel); `"podman-krun"` runs crun built against libkrun
//! (nixpkgs `crun` withLibkrun) — each run a rootless KVM microVM with
//! its own kernel, mounts over virtio-fs. The krun value is a RUNTIME
//! VARIANT, not a second builder: the argv is the gvisor layout except
//! for the ENUMERATED differences D2 names (`Params::krun` switches
//! them): the `--runtime` value of section 0, the
//! `run.oci.handler=krun` activation annotation of section 1 (crun runs
//! the libkrun VM handler only with it), the two guest-unenforceable
//! hardening flags of section 2 dropped, and the limits of section 8
//! as VM annotations instead of cgroup flags. The gvisor goldens stay
//! byte-identical; the krun golden pins the differences.
//!
//! The argv builder is pure — it canonicalizes nothing and checks no
//! existence (the merge already did that, docs/design/config.md D8) —
//! so tests can assert the exact argument vector without spawning podman.
//!
//! Sections, in fixed order (order is semantic for overlapping binds):
//!
//! 0. `run` and its global args (`--runtime=<Params::runtime>`,
//!    `--runtime-flag` per flag, `--cgroup-manager` when one is set —
//!    from env vars, see below) — WITHOUT the program name: the
//!    returned argv is arguments-only, like bwrap's (`--clearenv`
//!    first there), because lib.rs prepends the backend binary itself
//!    via `Command::new(MYSBX_PODMAN)`.
//! 1. container identity: `--replace`, `--rm`, `--name` (unique per
//!    run), `--label mysbx.repo=<id>`, `--hostname`, `--userns=keep-id`
//!    — plus the `run.oci.handler=krun` activation annotation when
//!    `Params::krun` (without it crun silently runs a plain container,
//!    no VM)
//! 2. base isolation: `--read-only`, `--read-only-tmpfs=true`, and —
//!    gvisor ONLY — `--cap-drop=ALL`, `--security-opt=no-new-privileges`
//!    (the krun handler never execs the OCI process, so the flags would
//!    advertise enforcement that does not exist)
//! 3. working directory: `--workdir` at the repo path (the container's
//!    view of the workspace)
//! 4. container home: a fresh empty `type=tmpfs` mount at
//!    [`CONTAINER_HOME`] — this backend's equivalent of bwrap's
//!    tmpfs `SANDBOX_HOME` (config.md D14): everything the XDG base
//!    dirs name lives on a writable surface without a single host
//!    file entering through it — plus tmpfs mounts at the XDG
//!    `.local/share`/`.local/state` parents
//!    ([`CONTAINER_DATA_HOME`]/[`CONTAINER_STATE_HOME`], bd
//!    myconfig-e50: runsc would create those bind-mountpoint parents
//!    root-owned, and the container user could not create siblings
//!    under them) and at the parent of every `state-dirs` entry that
//!    lives below the home (the same root-owned-mountpoint failure,
//!    generalized from the XDG pair: tmpfs the DEEPEST state
//!    ancestor, never the read-only config surface — bd
//!    myconfig-ixz) — plus one tmpfs at herdr's own config/socket
//!    dir [`HERDR_SOCKET_DIR`] (the `.config` mountpoint itself
//!    stays read-only; see [`herdr_tmpfs_wanted`])
//! 5. workspace bind: the repo (or clone) mounted at its own path
//!    (config.md D13, workspace.md D3), plus git metadata dirs when
//!    approved, plus the worktrees sibling when it exists, plus
//!    state-dirs binds (config.md D15)
//! 6. configured mounts, in declaration order (config.md D7/D8),
//!    `--mount type=bind,src=HOST,dst=DEST,ro|rw`
//!    6b. krun only: the per-run git trust file, bound ro (bd
//!    myconfig-zj2)
//!    6c. krun only: the per-run scratch disk, a sparse host file
//!    bound rw (bd myconfig-0pi; the guest nix wrapper loop-mounts it
//!    as the disk-backed nix scratch)
//! 7. environment: host-forwarded first, then `cfg.env`, then the
//!    backend pins of `MYSBX_PODMAN_ENV`, then infrastructure
//!    variables (`HOME`, the XDG base dirs derived from it, `PATH`,
//!    CA-bundle vars, `TMUX_TMPDIR` for a multiplexer session —
//!    [`MUX_SOCKET_DIR`] on gvisor, [`KRUN_MUX_SOCKET_DIR`] on krun)
//! 8. resource limits: `--pids-limit`, `--memory`, `--cpus` (when
//!    cgroups are not ignored)
//! 9. network: `--network` spec (shared by default, or `none` / pasta
//!    spec when `network = false` or configured)
//! 10. image reference (from config or default)
//! 11. payload — WITHOUT a `--` separator before it: the first token
//!     after the image IS the command (podman, unlike docker, does
//!     not strip a stray `--`); the multiplexer entry (for interactive
//!     sessions) or the image's shell/command
//!
//! Deliberately different from bubblewrap:
//!
//! - Uses a container image instead of host PATH: the image's own
//!   userland provides the shell, the tool `PATH` and the TLS trust
//!   anchors — NOTHING is bind-mounted from the host /nix/store
//!   (the same policy as the gvisor tier: "host binaries must not be
//!   bind-mounted"), and that is why the payload/PATH pins of this
//!   backend are image paths, not the host store paths of bwrap's
//!   `Params` (bd myconfig-wao)
//! - Container runtime lifecycle (podman manages the container)
//! - Container-user identity (via `--userns=keep-id`)
//! - The confining kernel: gVisor's runsc (user-space kernel) for
//!   `podman-gvisor`, or libkrun's microVM kernel via crun for
//!   `podman-krun` — a real guest kernel under KVM. NOT a stronger
//!   boundary than gVisor: the VMM and the guest share one security
//!   context (backends.md D2); the gains are host-kernel-bug
//!   isolation and full kernel compatibility.
//!
//! The backend seam must NOT bake in "argv builder that execs directly
//! as your uid with a bind-mounted CWD" — this backend proves the seam
//! is general.

use crate::bwrap::{
    EgressChannel, Payload, PolicyPath, Waypipe, Workspace, EGRESS_DIR, HERDR_SOCKET_DIR,
};
use crate::config::{Mode, Mount, Multiplexer};
use crate::merge::Merged;
use crate::repo::Repo;
use crate::session::Session;
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::ffi::OsStr;
use std::fmt;
use std::path::{Path, PathBuf};

/// Host environment values the operator chose to forward, keyed by
/// variable name. The builder is pure, so it cannot read `std::env`
/// itself; item 5 collects the forwarded host variables
/// (`FORWARDED_ENV_VARS`, lib.rs — the terminal/locale block plus the
/// model-credential block of bd myconfig-20j, each only when set) into
/// this map.
pub type HostEnv = BTreeMap<String, String>;

/// The sandbox's own home directory (docs/design/config.md D14, the
/// `$HOME` row of the base table in docs/plan.md).
///
/// A path **inside** the container, not a host path: section 4 mounts
/// a fresh empty tmpfs there (the image carries no `/mysbx-home`),
/// and we set `HOME` to it via `--env`. The path deliberately lives
/// outside `/home`, so
/// nothing inside the sandbox can be confused with a host home path:
/// the invariant "no IN-SANDBOX path under `/home/`" (config.md D14)
/// stays literally checkable on the argv's destinations — mount
/// *sources* are host paths and may of course live in the host home.
pub const CONTAINER_HOME: &str = "/mysbx-home";

/// The directory holding the private socket of a multiplexer payload
/// (docs/design/config.md D16, generalized by D17), exported as
/// `TMUX_TMPDIR` and used by the entry scripts as
/// `tmux -S $TMUX_TMPDIR/socket`.
///
/// It is a path **inside** the container home and nothing else:
/// no host path is bound at or below it, and no configuration may
/// make one land there (see [`check_mux_socket`]). The socket is
/// therefore reachable only from this one sandbox — never from
/// another mysbx sandbox of the same repository, never from a tmux
/// server on the host, and it dies with the container. That is the
/// whole isolation claim of the multiplexer integration, and it rests
/// on the path being infrastructure: `TMUX_TMPDIR` is emitted after
/// `[env]`, like `HOME` and `PATH`, so no layer can repoint it at
/// `/tmp/tmux-1000` or at a bound host directory.
///
/// The value is set for EVERY session-starting choice, including the
/// one that is not a tmux server (`herdr`, which keeps its own socket
/// and state under the tmpfs `HOME`): one code path, and a
/// pane that runs plain `tmux` inside such a session lands on this
/// private socket instead of the host default `/tmp/tmux-<uid>`.
pub const MUX_SOCKET_DIR: &str = "/mysbx-home/.mysbx-tmux";

/// The podman-krun counterpart of [`MUX_SOCKET_DIR`]: a directory on
/// the guest's own `/dev/shm` tmpfs. Every podman mount — the home
/// tmpfs included — reaches a krun guest over virtio-fs, where each
/// file is owned by the host user while the payload runs as guest
/// root, so tmux refuses a `TMUX_TMPDIR` there ("unsafe
/// permissions"). `/dev/shm` is guest-native and root-owned inside
/// the VM; no host path reaches it unless a mount lands at or above
/// it, which [`check_mux_socket`] refuses on krun.
pub const KRUN_MUX_SOCKET_DIR: &str = "/dev/shm/mysbx-tmux";

/// The `WAYLAND_DISPLAY` name the guest waypipe server presents its
/// fake compositor socket under (docs/design/config.md D18), the same
/// spelling the bwrap backend uses — a bare name, so the multi-mode
/// server creates it in `$XDG_RUNTIME_DIR`.
pub const WAYPIPE_DISPLAY: &str = "wayland-0";

/// The in-container path of the waypipe display socket:
/// `$XDG_RUNTIME_DIR/<WAYPIPE_DISPLAY>` with `XDG_RUNTIME_DIR` pinned
/// at [`CONTAINER_HOME`] (D18). No bind ever lands at or below it; the
/// socket is created by the multi-mode in-container waypipe server.
pub const WAYPIPE_DISPLAY_PATH: &str = "/mysbx-home/wayland-0";

/// The `XDG_DATA_HOME` path inside the container home (bd
/// myconfig-e50): section 4 mounts a tmpfs at it next to the home
/// tmpfs itself, because runsc CREATES the missing mountpoint dirs
/// of a bind root-owned — a `.local/share` that exists only to host
/// a `state-dirs` bind is then not creatable-in for the container
/// user (`--userns=keep-id`), and the payload shell dies on its
/// first `mkdir` below it (fish: `EACCES` on `$XDG_DATA_HOME/fish`).
/// The same root-owned-mountpoint failure generalizes to the parent
/// of EVERY `state-dirs` entry below the home
/// ([`state_parent_tmpfses`], bd myconfig-ixz).
pub const CONTAINER_DATA_HOME: &str = "/mysbx-home/.local/share";

/// The `XDG_STATE_HOME` path inside the container home — same
/// treatment as [`CONTAINER_DATA_HOME`] (bd myconfig-e50).
pub const CONTAINER_STATE_HOME: &str = "/mysbx-home/.local/state";

/// The `state-dirs` tmpfs rule (bd myconfig-ixz), generalized from
/// the XDG-parent pair of bd myconfig-e50: state dirs are by design
/// "the writable part of the home", and their PARENT in the
/// container must be as writable as the state dir itself, because
/// real tools keep runtime files as SIBLINGS of the state dir — the
/// pi integration persists `.pi/agent/sessions` while pi writes
/// `auth.json` & co. DIRECTLY into `.pi/agent`, and runsc creates
/// the missing bind-mountpoint ancestors root-owned 0755
/// (`--userns=keep-id`: no write bit for the container user), so pi
/// died with EACCES on its very first runtime file
/// (`models.json error: ... open '/mysbx-home/.pi/agent/auth.json'`).
///
/// The rule tmpfses exactly ONE dest per entry: the entry's PARENT
/// (`$HOME/.pi/agent` for `.pi/agent/sessions`). The shallower
/// ancestors (runsc's own root-owned mountpoint chain, e.g. `.pi`)
/// need no tmpfs: the payload never creates files there itself, it
/// only needs x/search through them — 0755 has it — and its +w
/// lands on the tmpfs'd parent itself. `.config` stays excluded:
/// the ro host-config seed mount is the deliberately read-only
/// surface — a parent gets a tmpfs only when a STATE entry makes it
/// the vehicle of a writable bind, and only parents, never a
/// pure-config ro surface. The XDG
/// `.local/share`/`.local/state` parents are covered by their own
/// unconditional tmpfs mounts ([`CONTAINER_DATA_HOME`],
/// [`CONTAINER_STATE_HOME`], bd myconfig-e50), so they are not
/// re-emitted here. Infrastructure, not binds: the tmpfs dests do not
/// pass [`check_hidden_mounts`]/[`check_symlinkable_dests`] — the
/// `state-dirs` binds of section 5a are emitted after them, and
/// both engines sort mounts parents-before-children (podman's
/// stable same-depth sort keeps the later bind the winner), so
/// persistence semantics are unchanged (the e50 commit message
/// asserted that equal-depth stable sort for the exact-dest case).
fn state_parent_tmpfses(entries: &[String]) -> Vec<String> {
    let covered = [CONTAINER_DATA_HOME, CONTAINER_STATE_HOME];
    let mut dests: Vec<String> = Vec::new();
    for entry in entries {
        let parent = match Path::new(entry).parent() {
            // An empty parent (`Some("")`, the single-component
            // entries like the implicit `.ssh`) means the entry sits
            // DIRECTLY below the container home: the home tmpfs of
            // section 4 is its parent already, and a second tmpfs at
            // `{CONTAINER_HOME}/` would shadow it with a trailing
            // slash — and runsc would fail the duplicate anyway.
            Some(p) if p == Path::new("") => continue,
            Some(p) => format!("{}/{}", CONTAINER_HOME, p.to_string_lossy()),
            None => continue,
        };
        if parent == CONTAINER_HOME
            || covered.contains(&parent.as_str())
            || dests.iter().any(|d| *d == parent)
        {
            continue;
        }
        dests.push(parent);
    }
    dests
}

/// The git trust file of a krun run (bd myconfig-zj2): the host path
/// mysbx wrote the per-run gitconfig to (the sidecar's gittrust dir,
/// the waypipe per-run-dir precedent), bound read-only at the
/// container path, and the container path the payload env's
/// GIT_CONFIG_GLOBAL names. The content — git's `safe.directory`
/// entries for exactly the approved workspace paths — is produced by
/// lib.rs from the same repo/workspace facts the section-5 binds use;
/// the builder can only bind and point.
///
/// `host_system_file`/`container_system_file` carry the libgit2 half
/// (bd myconfig-jn0): nix opens git+file flakes through libgit2 with
/// `git_repository_open`, which ignores GIT_CONFIG_GLOBAL and matches
/// `safe.directory` by exact path only (no `/*`). The second file
/// names the approved workspace checkouts by exact path, has no
/// includes, and is bound read-only at `/etc/gitconfig`, the system
/// config both libgit2 and git read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GitTrust {
    pub host_file: String,
    pub container_file: String,
    pub host_system_file: String,
    pub container_system_file: String,
}

/// The per-run scratch disk of a krun run (bd myconfig-0pi): the
/// host-side SPARSE file mysbx truncated to the size cap under
/// `<sidecar>/scratch/`, bound rw at the container path, and the
/// container path the payload env's MYSBX_KRUN_SCRATCH_IMG names.
/// The guest nix wrapper loop-mounts it (losetup + mkfs.ext4) as the
/// disk-backed nix scratch — overlay upper/work, state, logs, cache
/// and TMPDIR — and tries to unlink the path right after the attach
/// (best-effort; mysbx's pid-based sweep and the waited-run cleanup
/// cover a name that stays). A `None` on the gvisor
/// variant is the only working shape: `Some` there is a refused run
/// ([`Error::KrunScratchOnGvisor`]) — the guest-loop machinery is
/// krun's story and the bind would be infrastructure the backend
/// never promised (the same refusal shape as [`GitTrust`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KrunScratch {
    pub host_file: String,
    pub container_file: String,
}

/// The in-container path the scratch image file binds at (bd
/// myconfig-0pi): an infrastructure path in the same class as
/// `/etc/mysbx/gitconfig` (bd myconfig-zj2) — fixed, never
/// configurable, so the guest wrapper and this builder agree on one
/// spelling without threading a second variable.
pub const KRUN_SCRATCH_IMG: &str = "/run/mysbx-scratch.img";

/// Common parameters of every invocation that do not come from a
/// configuration layer. Unlike bwrap's `Params` — whose shell and
/// dev-tool `PATH` are HOST store paths the wrapper pins from its own
/// closure — the payload-relevant ones here are **paths inside the
/// container image**: this backend mounts nothing from the host
/// `/nix/store`, so a host store path would die with `no such file or
/// directory` the moment the payload starts (bd myconfig-wao). The
/// defaults mirror the gVisor agent image's own OCI config
/// (agent-image.nix: `Cmd = "/bin/bash"`, `Env =
/// "PATH=/bin:/usr/bin"`) — the same userland the agent-gvisor
/// sessions run against.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Params<'a> {
    /// Path of the shell used for [`Payload::Shell`] — a path INSIDE
    /// the container (default `/bin/bash`, the agent image's `Cmd`).
    pub shell: &'a str,
    /// The container `PATH` (default `/bin:/usr/bin`, the agent
    /// image's `Env`): the image's own `/bin` toolchain — git, tig,
    /// ripgrep, fd, jq, python3, coreutils, … — never a host store
    /// closure.
    pub tools_path: &'a str,
    /// The **trusted policy files** this run was configured from — the
    /// user config and the sidecar config, exactly as `load_layers_ext`
    /// read them, each with the host paths that must stay unwritable
    /// for it to STAY trusted (see [`PolicyPath`]). Empty when a layer
    /// was absent (an absent file grants nothing and needs no
    /// protection).
    ///
    /// The payload must never be able to write these: the user config
    /// is the host-wide grant layer and the sidecar is the one file a
    /// repository's sandbox runs are steered by, and a writable policy
    /// file makes the NEXT run a widened one — a `git-dirs` approval
    /// can be added by the attacker, and the `.git` pointer rewritten
    /// to match (review-3 item 3). `rw` mount sources that contain one
    /// are therefore refused; the check also covers the repo bind
    /// itself, which is `rw` by definition.
    pub policy_paths: &'a [PolicyPath],
    /// The **multiplexer entry** the interactive payload is replaced
    /// by when the merged configuration selects one
    /// (docs/design/config.md D17, cli.md D11) — the entry of THAT
    /// multiplexer, resolved by the caller from
    /// [`Multiplexer::podman_entry_var`], or `None` when this build
    /// pinned none for it.
    ///
    /// Like [`Params::shell`] this is a path INSIDE the container: the
    /// entry script baked into the image, pinned by the Nix wrapper as
    /// [`Multiplexer::podman_entry_var`] (`MYSBX_PODMAN_MUX_ENTRY_*`).
    /// `None` is a refused run ([`Error::MultiplexerUnavailable`]) —
    /// the same refusal semantics as a bwrap host that carries no
    /// multiplexer: never a silent plain shell, because the operator
    /// asked for a session and getting a bare shell instead would be
    /// discovered only after the work was done in the wrong place.
    pub mux_entry: Option<&'a str>,
    /// The resolved agent of the interactive session (config.md D32,
    /// bd myconfig-fv4h) — the image's entry script reads
    /// `MYSBX_AGENT_*`, emitted as `--env` after the layers' `[env]`
    /// like every infrastructure variable. The command itself came
    /// from the HOST-side registry and is resolved before the
    /// container starts, so nothing in the image can repoint it.
    pub agent: Option<&'a crate::bwrap::Agent>,
    /// The **waypipe channel** of a run whose merged `display` is
    /// `waypipe` (docs/design/config.md D18): the host socket directory
    /// (bound rw at itself, so the in-container waypipe server finds
    /// the socket where the host client created it) and the guest
    /// `waypipe server` binary — a path INSIDE the container image
    /// (`MYSBX_PODMAN_WAYPIPE`, pinned by the wrapper when the image
    /// carries waypipe). `None` when nothing is pinned: a selected
    /// display is a refused run ([`Error::DisplayUnavailable`]) — the
    /// container mounts nothing from the host `/nix/store`, so no
    /// fallback could exist.
    pub waypipe: Option<Waypipe<'a>>,
    /// Whether THIS run is (the inner of) a detached run
    /// (docs/design/detach.md B7): the argv then carries
    /// `--env MYSBX_DETACHABLE=1` after the `[env]` entries, the
    /// podman spelling of bwrap::Params::detachable — no
    /// configuration layer can set or unset it, and foreground runs
    /// pass `false` with a byte-identical argv.
    pub detachable: bool,
    /// Which tree this run works in (workspace.md D1): the live repo
    /// (the default, unchanged) or a named session's clone (D3/D4 —
    /// the argv differences are exactly the workspace's). A
    /// CLI-layer fact, like every other field of `Params`: it does
    /// not come from a configuration layer, and no TOML key can name
    /// it (workspace.md D1).
    pub workspace: Workspace<'a>,
    /// Whether the run attaches the terminal to the container
    /// (`--interactive`): mysbx always execs podman with its own
    /// stdio inherited, so the payload's stdin/stdout/stderr must be
    /// forwarded — without `--interactive` podman closes the
    /// container's stdin and an interactive shell payload reads
    /// instant EOF and exits 0 before any container shows up in
    /// `podman ps` (the f13 silent-exit, bd myconfig-jho). The gvisor
    /// tier's attached runs pass it too (podman.rs `build_run_args`).
    pub interactive: bool,
    /// Whether stdin is a terminal (`--tty`): allocates a pty, so an
    /// interactive payload gets a real terminal instead of a pipe.
    /// Kept separate from [`Params::interactive`] because a one-shot
    /// `run -- CMD` that reads piped stdin must not have a tty
    /// forced on it.
    pub tty: bool,
    /// The container image reference to use (e.g. `localhost/agent-gvisor:latest`).
    /// This is a backend-specific parameter, not part of the generic
    /// merged config — it comes from the backend configuration or a
    /// default. For podman-gvisor, this is the gVisor agent image.
    pub image: &'a str,
    /// The OCI runtime of section 0's `--runtime`: `"runsc"` for
    /// `backend = "podman-gvisor"`, the pinned crun+libkrun store
    /// path for `backend = "podman-krun"` (backends.md D2 — the
    /// krun backend is this builder under a different runtime, so
    /// the gvisor argv stays byte-identical). A wrapper pin like
    /// every other, never a PATH lookup by this builder.
    pub runtime: &'a str,
    /// Whether this build is the krun runtime variant (`backend =
    /// "podman-krun"`, backends.md D2). One fact with
    /// [`Params::runtime`], carried separately because it changes
    /// MORE than the runtime flag: section 8 maps the limits onto
    /// krun VM annotations (`krun.cpus` / `krun.ram_mib`) instead of
    /// cgroup flags, and refuses `--pids-limit` (the guest has no
    /// pids controller wired — an unenforceable limit is never
    /// accepted and silently ignored).
    pub krun: bool,
    /// Podman runtime flags (e.g. `ignore-cgroups`). These come from
    /// environment variables or backend configuration.
    pub runtime_flags: &'a [String],
    /// The podman `--cgroup-manager` value, or `None` to omit the
    /// flag entirely. The gvisor tier's rootless defaults
    /// (rust/src/state.rs) are the precedent: rootless runs pass
    /// `cgroupfs`, root runs omit the flag (the system cgroup manager
    /// — typically systemd — owns the hierarchy).
    pub cgroup_manager: Option<&'a str>,
    /// Whether cgroups are ignored (runtime flag `ignore-cgroups`).
    /// When true, resource limits are not enforced.
    pub ignore_cgroups: bool,
    /// Network specification: `None` means shared (podman default),
    /// `Some("none")` means no network, or a pasta spec for custom
    /// networking.
    pub network_spec: Option<&'a str>,
    /// Backend-specific environment pins (`MYSBX_PODMAN_ENV`), each a
    /// `KEY=VALUE` string. They are emitted AFTER the config layers'
    /// `[env]` (so a pin wins over a configured value) and BEFORE the
    /// infrastructure variables (so no pin can repoint `HOME`, the XDG
    /// base dirs or `PATH`). What needs them is environment that is
    /// only correct under THIS backend, e.g. the container-side URL of
    /// the host's LiteLLM forwarder.
    pub extra_env: &'a [String],
    /// The guest-root git trust file of a krun run (bd myconfig-zj2):
    /// a per-run file mysbx wrote into the sidecar, bound read-only
    /// and exported as the payload's GIT_CONFIG_GLOBAL, granting
    /// git's `safe.directory` exactly to the approved workspace
    /// paths. `None` on the gvisor variant is the ONLY working shape:
    /// `Some` there is a refused run ([`Error::GitTrustOnGvisor`]) —
    /// the gvisor payload runs as the keep-id-mapped user (ownership
    /// matches) and the bind would be an infrastructure mount the
    /// backend never promised.
    pub git_trust: Option<GitTrust>,
    /// The id of this run (the mysbx pid in lib.rs), the suffix that
    /// makes the container name unique per run, so parallel runs in
    /// one checkout coexist (bd myconfig-cad).
    pub run_id: u32,
    /// The per-run scratch disk of a krun run (bd myconfig-0pi): the
    /// sparse host file bound rw at [`KRUN_SCRATCH_IMG`], exported as
    /// the payload env's MYSBX_KRUN_SCRATCH_IMG. `None` on the gvisor
    /// variant is the only working shape — `Some` there is a refused
    /// run ([`Error::KrunScratchOnGvisor`]), the same refusal as
    /// [`Params::git_trust`].
    pub krun_scratch: Option<KrunScratch>,
    /// The `network = "proxy-only"` channel (docs/design/config.md
    /// D20, bd myconfig-eov2 — n8kv.2 C5): `Some` only on the GVISOR
    /// variant, where the profile is now enforced — `--network none`
    /// (the `network_spec` the podman arm already maps a non-shared
    /// network onto) plus this channel: the per-run broker's socket
    /// DIRECTORY bound read-only at [`EGRESS_DIR`], runsc's
    /// `host-uds=open` runtime flag (section 0) so the gofer may
    /// CONNECT the payload to that one socket, the `MYSBX_EGRESS_PROXY`
    /// env (section 7) and the IN-IMAGE relay wrapping the payload
    /// (section 11) — the same channel shape the bwrap backend
    /// serves. `Some` on the krun variant is a refused run
    /// ([`Error::ProxyOnlyRefused`] — the permanent C6 refusal), and a
    /// brokered config WITHOUT a channel on gvisor fails closed
    /// ([`Error::EgressChannelMissing`]) — never a silent shared
    /// network.
    ///
    /// [`EgressChannel::relay_bin`] here must be the IN-IMAGE path
    /// (pinned as `MYSBX_PODMAN_EGRESS_RELAY`, baked into the image via
    /// the module's `podman.imagePackages`) — this backend mounts
    /// nothing from the host `/nix/store`, so the bwrap-side host
    /// relay pin would die with ENOENT inside the container.
    pub egress: Option<&'a EgressChannel<'a>>,
    /// Resource limits from configuration.
    /// Using Cow to allow both borrowed (from env vars) and owned strings.
    pub pids_limit: Option<Cow<'a, str>>,
    pub memory: Option<Cow<'a, str>>,
    pub cpus: Option<Cow<'a, str>>,
    /// C7b: credential-free `.npmrc` (n8kv idea 13, bd
    /// myconfig-f23e): a GENERATED file (registry URL only — the
    /// host's `.npmrc` is never read, it is on the credential
    /// denylist), bound read-only at `$HOME/.npmrc`. The pin names
    /// the package's store path, which resolves inside the image
    /// because `imagePackages` bakes the package (the egress-relay
    /// pin's rule — the container mounts NOTHING from the host
    /// `/nix/store`). `None` means no npmrc is bound.
    pub npmrc: Option<&'a str>,
    /// The major version of the nodejs the agent image carries (the
    /// same WRAPPER-SIDE pin rule as bwrap's, C7b): gates the
    /// `NODE_USE_ENV_PROXY` injection in the container env.
    pub node_major: Option<u32>,
}

/// Build the complete `podman run` argv for `cfg` / `repo` / `payload`.
///
/// See the module-level documentation for the section order and
/// rationale. The function is pure — it does not read the filesystem
/// or environment — so tests can assert the exact argv.
pub fn podman_run_argv(
    cfg: &Merged,
    repo: &Repo,
    payload: &Payload,
    host_env: &HostEnv,
    params: &Params<'_>,
) -> Result<Vec<String>, Error> {
    let root = repo.root.to_string_lossy().into_owned();
    // The state entries a run actually binds (docs/design/config.md
    // D22): the declared `state-dirs` plus the implicit `.ssh` of the
    // unconditional sandbox keypair — computed once, before the guards, so the
    // socket checks, the state-parent tmpfses and the bind emission
    // below all see one list.
    let effective_state_dirs = cfg.effective_state_dirs();
    // `network = "proxy-only"` (docs/design/config.md D20) on the
    // podman backends (bd myconfig-6di.3, lifted for the gvisor
    // variant by bd myconfig-eov2 — n8kv.2 C5): the KRUN variant
    // keeps its PERMANENT refusal (TSI is an unfiltered proxy and
    // AF_UNIX sockets do not cross virtio-fs, bd myconfig-1h9q —
    // defense in depth next to the pipeline's step-4b refusal); the
    // GVISOR variant enforces it through the channel of
    // [`Params::egress`] — `--network none` plus the bound broker
    // socket and runsc's `host-uds=open` — and a brokered config
    // without a channel fails closed here too.
    if cfg.network.is_brokered() {
        if params.krun {
            return Err(Error::ProxyOnlyRefused);
        }
        if params.egress.is_none() {
            return Err(Error::EgressChannelMissing);
        }
    }
    if params.egress.is_some() && params.krun {
        return Err(Error::ProxyOnlyRefused);
    }
    let egress = params.egress;
    // The multiplexer applies to the INTERACTIVE payload only (cli.md
    // D11): `mysbx run -- CMD` is a one-shot, and wrapping it in a
    // multiplexer would leave the command's output in a pane nobody
    // attaches to. So a `run` argv is byte-identical to a
    // `multiplexer = "none"` one — no payload swap, no `TMUX_TMPDIR`,
    // and none of the socket guards below (they guard the socket of a
    // session this run does not start).
    let mux = if *payload == Payload::Shell {
        cfg.multiplexer
    } else {
        Multiplexer::None
    };
    if mux.starts_a_session() {
        check_mux_socket(&cfg.mounts, &effective_state_dirs, params.krun)?;
        if params.mux_entry.is_none() {
            return Err(Error::MultiplexerUnavailable { multiplexer: mux });
        }
    }
    // The display channel applies to EVERY payload form (D18), like
    // on the bwrap backend — a one-shot `run -- CMD` that opens a
    // window needs it just as much as the interactive shell.
    if cfg.display.is_waypipe() {
        check_display_socket(&cfg.mounts, &effective_state_dirs)?;
        if params.waypipe.is_none() {
            return Err(Error::DisplayUnavailable);
        }
    }
    // The git trust file is a krun-only story as well (bd
    // myconfig-zj2): the gvisor payload runs as the keep-id-mapped
    // user — the ownership check it defends against cannot fire — so
    // a Some there is refused, never a silently-mounted infra bind
    // that grants nothing and widens the audit surface.
    if params.git_trust.is_some() && !params.krun {
        return Err(Error::GitTrustOnGvisor);
    }
    // The scratch disk is a krun-only story too (bd myconfig-0pi): the
    // loop-mount machinery it feeds lives in the krun guest's nix
    // wrappers, and a bind on the gvisor variant would be
    // infrastructure nothing consumes — refused, never mounted.
    if params.krun_scratch.is_some() && !params.krun {
        return Err(Error::KrunScratchOnGvisor);
    }

    // 0. podman run with global args — ARGS ONLY, no program name:
    // lib.rs execs `Command::new(MYSBX_PODMAN).args(argv)`, the same
    // convention as bwrap_argv (golden minimal.txt starts with
    // `--clearenv`). A leading `podman` would double the program
    // name and garble podman's flag parsing.
    let mut argv: Vec<String> = Vec::new();
    // Global args: --runtime (the backend's confining kernel,
    // `Params::runtime`: `runsc` for podman-gvisor, the pinned
    // crun+libkrun path for podman-krun, backends.md D2),
    // --runtime-flag per flag, then --cgroup-manager when set. The
    // cgroup manager comes from params: omitted when None, the
    // gvisor tier's shape (a rootless run pins cgroupfs via the env
    // defaults in lib.rs, a root run lets podman's own default
    // apply — hardcoding cgroupfs made runsc configure a cgroup it
    // cannot write, bd myconfig-b13).
    argv.push(format!("--runtime={}", params.runtime));
    for flag in params.runtime_flags {
        argv.extend(["--runtime-flag".into(), flag.clone()]);
    }
    // runsc's `host-uds` level of the proxy-only channel (bd
    // myconfig-eov2 — n8kv.2 C5): with `none` (runsc's default) the
    // gofer refuses every host Unix-socket connect/create (EPERM,
    // one-time warning in the log), with `open` it CONNECTS the
    // host path of the node the application touched — so the reach
    // is exactly the UDS pathnodes the binds carry (the gvisor
    // source audit of the bead: runsc/fsgofer/lisafs.go Connect(),
    // no global UDS namespace exposure). Appended AFTER the
    // operator's flags so an explicit pin wins, krun never sees it
    // (its crun would die on the unknown runsc flag) and every
    // non-brokered gvisor run keeps runsc's default.
    if params.egress.is_some() && !params.krun {
        argv.extend(["--runtime-flag".into(), "host-uds=open".into()]);
    }
    if let Some(manager) = params.cgroup_manager {
        argv.push(format!("--cgroup-manager={manager}"));
    }

    argv.push("run".into());
    argv.push("--replace".into());
    // The container is per run: `--rm` removes it when the payload
    // exits, so finished runs leave nothing behind.
    argv.push("--rm".into());
    // Stdio wiring (bd myconfig-jho): the run execs podman with
    // mysbx's own stdio, so the container must be attached the same
    // way — `--interactive` forwards stdin (without it podman closes
    // the container's stdin and a shell payload exits 0 on instant
    // EOF, the f13 silent immediate exit), `--tty` allocates a pty
    // for an interactive payload on a terminal. The gvisor tier's
    // attached runs pass the same pair (podman.rs
    // `build_run_args`, non-detach branch).
    if params.interactive {
        argv.push("--interactive".into());
    }
    if params.tty {
        argv.push("--tty".into());
    }

    // 1. container identity
    // Container name: the repo basename, a short hash of the repo root
    // path, and the run id. The hash keeps repos that share a
    // basename apart; the run id keeps parallel runs in ONE checkout
    // apart — with a per-repo name `--replace` would silently kill the
    // running sibling (bd myconfig-cad).
    let repo_id = crate::repo::fnv1a10(&root);
    let container_name = format!(
        "mysbx-{}-{}-{}",
        repo.root
            .file_name()
            .unwrap_or_else(|| OsStr::new("unknown"))
            .to_string_lossy()
            .replace(|c: char| !c.is_alphanumeric(), "-"),
        repo_id,
        params.run_id
    );
    argv.extend(["--name".into(), container_name]);
    // The stable per-repo id as a label: the containers of one repo
    // stay findable (`podman ps -a --filter label=mysbx.repo=<id>`),
    // e.g. to remove leftovers of a killed run that `--rm` missed.
    argv.extend(["--label".into(), format!("mysbx.repo={repo_id}")]);
    argv.extend(["--hostname".into(), "mysbx".into()]);
    argv.push("--userns=keep-id".into());
    // The VM's ON switch (bd myconfig-6di.5.4): crun runs the libkrun
    // handler ONLY when the OCI spec carries the annotation
    // `run.oci.handler=krun` (crun src/libcrun/custom-handler.c
    // `find_handler_for_container`: `annotation = find_annotation
    // (container, "run.oci.handler")`). Nothing about `--runtime=<crun>
    // selects it — without the annotation, the pinned crun happily
    // runs a PLAIN container: no VM, no guest kernel, silently weaker
    // than the gvisor backend the variant promises to be a variant
    // of (backends.md D2). The annotation is therefore not optional
    // dressing but the difference between the backend and a lie.
    if params.krun {
        argv.extend(["--annotation".into(), "run.oci.handler=krun".into()]);
    }
    // The supplementary-group preservation of the krun variant (bd
    // myconfig-b5o): the VMM is the container entrypoint process
    // (crun's krun handler runs the VM IN-PROCESS via
    // krun_start_enter), and crun's `libcrun_container_setgroups`
    // sets the OCI config's `additionalGids` — which `--userns=keep-id`
    // runs leave at the mapped user's group only. When /dev/kvm access
    // comes from the host user's supplementary `kvm` GROUP (mode 0660
    // root:kvm), the entrypoint would then be unable to open the
    // device and every run would die inside libkrun with EACCES —
    // while the host-side doctor gate (kvm_available, an O_RDWR open
    // by mysbx's OWN process) sees the group and passes. podman's
    // `--group-add keep-groups` is the documented mechanism
    // (podman-run.1.md.in: "if the user only has access rights via a
    // group, accessing the device from inside a rootless container
    // fails. Use the --group-add keep-groups flag"); podman turns it
    // into the annotation `run.oci.keep_original_groups=1`
    // (cmd/podman/containers/create.go, where it is refused together
    // with any other --group-add), and crun's can_setgroups returns 0
    // for it — setgroups is SKIPPED (linux.c) — so no group is
    // dropped and the VMM keeps the host's supplementary groups.
    // Krun-only: runsc has no /dev/kvm to open; the gvisor argv
    // stays byte-identical. Gvisor-variant runs never pass another
    // --group-add, so keep-groups' "must be the only one" rule holds
    // by construction.
    if params.krun {
        argv.push("--group-add=keep-groups".into());
    }

    // 2. base isolation
    argv.push("--read-only".into());
    argv.push("--read-only-tmpfs=true".into());
    // The two process-hardening flags are gvisor-ONLY (bd
    // myconfig-6di.5.4): crun's krun handler never execs the OCI
    // process — `run_func` starts the VM instead (container.c, the
    // custom-handler branch of the entrypoint) — and the guest init
    // execs the payload as guest root with full capabilities,
    // reading only `Env`/`args`/`WorkingDir` from the OCI config
    // (libkrun init/init.c `config_parse_file` — `process.user`,
    // capabilities and noNewPrivileges are never read). Emitting
    // them on the krun variant would advertise enforcement that
    // does not exist: an operator reading the dry run must not
    // believe a cap-drop protects a payload that is root inside the
    // guest by design (the confinement is the guest kernel, the
    // same boundary every VM backend has). `--read-only` DOES stay:
    // crun applies the ro root remount host-side (linux.c, the
    // `def->root->readonly` remount of the mount phase) and the
    // virtiofs server hands the guest exactly crun's prepared root,
    // so the read-only contract is enforced on the shared tree
    // itself, not on a guest process that never exists.
    if !params.krun {
        argv.push("--cap-drop=ALL".into());
        argv.push("--security-opt=no-new-privileges".into());
    }

    // 3. working directory
    argv.extend(["--workdir".into(), root.clone()]);

    // 4. container home: a fresh empty tmpfs at CONTAINER_HOME, the
    // podman shape of bwrap's tmpfs SANDBOX_HOME (config.md D14).
    //
    // The XDG base-dir variables (section 7) point at
    // `.config`/`.cache`/`.local/{state,share}` under this home, but
    // the container root is read-only (`--read-only` +
    // `--read-only-tmpfs=true`, section 2) and podman's bind copy-up
    // materializes only the FIRST path component of a bind — so
    // without a writable home surface the payload shell dies at
    // startup on its very first state write (`mkdir
    // /mysbx-home/.cache': Read-only file system`, the fish errors of
    // bd myconfig-lpl).
    //
    // Ordering is semantic and verified against the pinned engines,
    // both of which mount PARENTS BEFORE CHILDREN regardless of flag
    // order: podman sorts every user mount by destination depth,
    // stable — "Mounts need to be sorted so paths will not cover
    // other paths" (podman 5.8.6 libpod/util.go sortMounts, called
    // from container_internal_common.go) — and runsc re-sorts the
    // OCI spec's mounts the same way ("Sort the mounts so that we
    // don't place children before parents", runsc/boot/vfs.go
    // prepareMounts; it also CREATES missing mountpoints, so the
    // image needs no /mysbx-home). The tmpfs therefore lands BEFORE
    // every bind under it, and the binds land ON TOP: the ro
    // `~/.config/fish` mount and the state-dirs binds seed the tmpfs
    // exactly like bwrap's section-3 tmpfs does. Emitted before the
    // workspace and state binds anyway (this section) so the argv
    // ALSO reads parents-first — the engines' guarantee is relied
    // on, not required, for an argv-ordered run.
    tmpfs_mount(&mut argv, CONTAINER_HOME);
    // The XDG parent tmpfs mounts (bd myconfig-e50): the base-dir
    // variables of section 7 point at `.local/share`/`.local/state`
    // below the home, but runsc's mount preparation CREATES the
    // missing mountpoint dirs of a bind root-owned 0755 — a parent
    // like `.local/share` that exists only to host the
    // `.local/share/opencode` state bind is then NOT creatable-in
    // for the container user, and fish died with EACCES creating
    // `$XDG_DATA_HOME/fish`. Tmpfs mounts at those parents make them
    // writable; nothing pre-exists in the image at either path, so
    // emitting both unconditionally is harmless (an empty tmpfs dir
    // under the home one). `.config` deliberately gets NO tmpfs: the
    // ro host-config seed mount must stay the visibly-read-only
    // surface (see section 7), and `.cache` needs none — no bind
    // lives under it, so the payload creates it on the home tmpfs
    // itself. A `state-dirs` entry naming one of these parents
    // exactly still works: its bind is emitted in section 5a, LATER
    // than these tmpfs mounts, and podman stable-sorts equal-depth
    // user mounts by argv order — the bind wins, persistence is
    // unchanged.
    tmpfs_mount(&mut argv, CONTAINER_DATA_HOME);
    tmpfs_mount(&mut argv, CONTAINER_STATE_HOME);
    // The state-parent tmpfs mounts (bd myconfig-ixz) — the same
    // root-owned-mountpoint failure, generalized from the XDG pair
    // above: state dirs are by design "the writable part of the
    // home" (D15), and their PARENT in the container must be as
    // writable as the state dir itself, because real tools keep
    // runtime files as SIBLINGS of the state dir. The pi
    // integration persists `.pi/agent/sessions` while pi writes
    // `auth.json`, `settings.json`, `trust.json` and `models.json`
    // DIRECTLY into `.pi/agent` (the ro config binds under it —
    // `extensions/`, `agents/`, `prompts/`, `themes/`,
    // `keybindings.json` — are payload-readable TREES that mount
    // fine on top of a writable parent; `.pi/agent` holds pi's
    // runtime file set, no config file that must stay read-only),
    // and runsc creates the missing bind-mountpoint ancestors
    // root-owned 0755 — with the entry's own bind at
    // `.pi/agent/sessions`, the first sibling write died on f13
    // with
    //     models.json error: Availability refresh: EACCES: permission
    //       denied, open '/mysbx-home/.pi/agent/auth.json'
    // right after the e50 fish fix. The mountpoint parent is a
    // vehicle for the engine, not a readable contract — tmpfs it:
    // ONE dest per entry, the entry's PARENT (the DEEPEST state
    // ancestor). The shallower ones (runsc's own root-owned
    // mountpoint chain, e.g. `.pi` for the `.pi/agent` tmpfs) only
    // need x/search — 0755 has it — while the payload's +w lands on
    // the tmpfs'd parent itself. `.config` stays the
    // deliberately-read-only config surface: only a STATE entry's
    // parent is tmpfsed, never a pure-config ro surface. Clone runs
    // drop the state binds but keep these tmpfses, like the e50
    // pair — nothing pre-exists in the image at any of these paths,
    // an empty tmpfs dir is harmless.
    // Emitted like the e50 pair — section 4, before every bind,
    // infrastructure: no hidden-mount or symlinkable-dest check
    // sees a tmpfs dest, and the state binds land on top in both
    // engines' parents-first sorts (the state-dirs nesting
    // validators of config.rs are untouched: no entry may nest
    // inside another, so at most one tmpfs dest per subtree spine).
    let parent_tmpfses = state_parent_tmpfses(&effective_state_dirs);
    for dest in &parent_tmpfses {
        tmpfs_mount(&mut argv, dest);
    }
    // herdr's config/socket dir: herdr creates `$XDG_CONFIG_HOME/herdr`
    // on its first start, but `.config` is an engine-created, root-owned
    // mountpoint dir (the ro config binds live under it), so the mkdir
    // fails with EACCES — for the keep-id user on gvisor and for the
    // virtiofs server (host uid) behind guest root on krun.
    if herdr_tmpfs_wanted(&cfg.mounts, &effective_state_dirs, &parent_tmpfses) {
        tmpfs_mount(&mut argv, HERDR_SOCKET_DIR);
    }

    // 5. workspace bind
    let (workspace_src, workspace_dest, implicit_rw_sources): (String, String, Vec<PathBuf>) =
        match params.workspace {
            // Bubblewrap-only task uses a temporary directory and no repo.
            Workspace::Task { .. } => {
                bind_mount(&mut argv, &root, &root, true);
                (root.clone(), root.clone(), vec![normalize(&root)])
            }
            Workspace::Live => {
                // Live mode: repo itself, rw, at its real host path
                bind_mount(&mut argv, &root, &root, true);
                for git_dir in &repo.git_dirs {
                    check_git_dir(git_dir, &cfg.git_dirs)?;
                    bind_mount(
                        &mut argv,
                        &git_dir.to_string_lossy(),
                        &git_dir.to_string_lossy(),
                        true,
                    );
                }
                // Worktrees sibling when it exists
                if let Some(worktrees) = &repo.worktrees {
                    bind_mount(
                        &mut argv,
                        &worktrees.to_string_lossy(),
                        &worktrees.to_string_lossy(),
                        true,
                    );
                }
                (
                    root.clone(),
                    root.clone(),
                    std::iter::once(normalize(&root))
                        .chain(
                            repo.git_dirs
                                .iter()
                                .map(|g| normalize(&g.to_string_lossy())),
                        )
                        .chain(
                            repo.worktrees
                                .as_deref()
                                .map(|w| normalize(&w.to_string_lossy()))
                                .into_iter(),
                        )
                        .collect(),
                )
            }
            Workspace::Once { worktrees } => {
                // Once mode: the repo like a live run (state dirs in
                // the ephemeral sidecar included), the TEMP ROOT's
                // worktrees at the sibling's path (cli.md D22).
                bind_mount(&mut argv, &root, &root, true);
                for git_dir in &repo.git_dirs {
                    check_git_dir(git_dir, &cfg.git_dirs)?;
                    bind_mount(
                        &mut argv,
                        &git_dir.to_string_lossy(),
                        &git_dir.to_string_lossy(),
                        true,
                    );
                }
                let dest = Session::worktrees_dest(repo).unwrap_or_else(|| repo.root.clone());
                bind_mount(
                    &mut argv,
                    &worktrees.to_string_lossy(),
                    &dest.to_string_lossy(),
                    true,
                );
                (
                    root.clone(),
                    root.clone(),
                    std::iter::once(normalize(&root))
                        .chain(
                            repo.git_dirs
                                .iter()
                                .map(|g| normalize(&g.to_string_lossy())),
                        )
                        .chain(std::iter::once(normalize(&worktrees.to_string_lossy())))
                        .collect(),
                )
            }
            Workspace::Clone { clone, worktrees } => {
                // Clone mode: session's clone at repo's path
                bind_mount(&mut argv, &clone.to_string_lossy(), &root, true);
                // The session's OWN worktrees directory, rw, at the
                // host's `<repo>__worktrees` path (workspace.md D3:
                // path identity, like the clone at the repo path) —
                // the session never reaches the host's worktrees.
                let worktrees_dest =
                    Session::worktrees_dest(repo).unwrap_or_else(|| repo.root.clone());
                bind_mount(
                    &mut argv,
                    &worktrees.to_string_lossy(),
                    &worktrees_dest.to_string_lossy(),
                    true,
                );
                // The clone and that directory are the ONLY writable
                // binds (D4, D3's session sibling).
                (
                    clone.to_string_lossy().into_owned(),
                    root.clone(),
                    vec![
                        normalize(&clone.to_string_lossy()),
                        normalize(&worktrees.to_string_lossy()),
                    ],
                )
            }
        };

    // 5a-bis. the writable-grant hygiene binds (config.md D37): the
    // same masks/protects the bwrap backend emits, computed by the
    // SAME helper (`workspace_grant_layout`) so the two argv
    // builders cannot drift — a `--mount type=bind` of
    // `/dev/null` for a file entry, an empty read-only tmpfs for a
    // directory one, the existing path ro-bound for a present
    // `protected` entry. Emitted AFTER the workspace bind, like
    // bwrap's, protects before masks — argv order wins, mask beats
    // protect in both directions (PR-119 round-2 C). The same
    // helper skips absent entries (PR-119 round-2 A/B: under the
    // rw workspace bind the mountpoint creation lands on the host
    // checkout — "podman creates the parent chain
    // namespace-locally" was the wrong assumption round 1 made
    // here; the container's view of the bind IS the host tree), and
    // the tmpfs is `ro` at creation (`--mount type=tmpfs,ro`), the
    // fix for bwrap's finding-4 writable-tmpfs gap spelled in this
    // backend's own idiom. A linked worktree's `.git/<rest>` entries
    // map onto the git dirs bound above (`bound_git_dirs`).
    let bound_git_dirs: &[PathBuf] = match params.workspace {
        Workspace::Clone { .. } | Workspace::Task { .. } => &[],
        _ => &repo.git_dirs,
    };
    for entry in
        crate::bwrap::workspace_grant_layout(cfg, &workspace_dest, &workspace_src, bound_git_dirs)
            .map_err(|e| Error::GrantHygiene {
            message: e.to_string(),
        })?
    {
        if let Some(protected) = check_dest(&entry.dest) {
            return Err(Error::ProtectedDest {
                dest: entry.dest,
                protected,
            });
        }
        match entry.source {
            crate::bwrap::GrantSource::Null => {
                bind_mount(&mut argv, "/dev/null", &entry.dest, false)
            }
            crate::bwrap::GrantSource::EmptyDir => mask_tmpfs_mount(&mut argv, &entry.dest),
            crate::bwrap::GrantSource::ExistingReadOnly { src } => {
                bind_mount(&mut argv, &src, &entry.dest, false)
            }
        }
    }

    // 5a. state-dirs binds (config.md D15) — plus the implicit `.ssh`
    // entry of the unconditional sandbox keypair (docs/design/config.md D22): the
    // generated keypair lands at `/mysbx-home/.ssh` in the container,
    // where ssh and git look for it, backed by `<sidecar>/state/.ssh`.
    let state_binds: Vec<(String, String)> = if let Workspace::Clone { .. } = params.workspace {
        Vec::new()
    } else {
        check_state_dirs(&effective_state_dirs)?;
        effective_state_dirs
            .iter()
            .map(|entry| {
                (
                    repo.sidecar
                        .join("state")
                        .join(entry)
                        .to_string_lossy()
                        .into_owned(),
                    format!("{CONTAINER_HOME}/{entry}"),
                )
            })
            .collect()
    };
    for (_src, dest) in &state_binds {
        if let Some(protected) = check_dest(dest) {
            return Err(Error::ProtectedDest {
                dest: dest.clone(),
                protected,
            });
        }
    }
    for (src, dest) in &state_binds {
        bind_mount(&mut argv, src, dest, true);
    }

    // 5b. the waypipe socket bind (D18): the per-run host directory
    // holding `waypipe.sock`, bound rw at ITSELF, right after the
    // state binds — the same implicit-infrastructure placement as on
    // the bwrap backend. The directory holds exactly one socket file
    // and nothing else.
    let waypipe_bind: Option<(String, String)> = cfg.display.is_waypipe().then(|| {
        let dir = params
            .waypipe
            .as_ref()
            .expect("checked at the top of the builder")
            .socket_dir
            .to_owned();
        (dir.clone(), dir)
    });
    if let Some((src, dest)) = &waypipe_bind {
        bind_mount(&mut argv, src, dest, true);
    }

    // 5c. the egress channel bind (bd myconfig-eov2 — n8kv.2 C5): the
    // per-run broker's socket DIRECTORY, bound READ-ONLY at
    // [`EGRESS_DIR`] — the same in-sandbox path the bwrap backend
    // binds, so the payload and the docs share one spelling across
    // the enforcing backends. The DIRECTORY, not the socket file: the
    // broker owns it (mode 0700, egress.md E3/E4) and a ro bind still
    // allows `connect()` — only the listener's owner needs write
    // permission on the socket path. A bind, not a tmpfs: the gofer
    // needs the host pathnode of the socket for `host-uds=open` to
    // connect through. Infrastructure destination like the git trust
    // file, exempt from [`check_dest`] — the guard list protects
    // configuration-controlled dests, and `/run/mysbx-egress` below the
    // read-only container root is created by the bind itself.
    if let Some(channel) = egress {
        bind_mount(&mut argv, channel.socket_dir, EGRESS_DIR, false);
    }

    // Review-3 item 3: policy file protection (same as bwrap)
    for src in cfg
        .mounts
        .iter()
        .filter(|m| m.mode == Mode::Rw && !matches!(params.workspace, Workspace::Clone { .. }))
        .map(|m| normalize(&m.path))
        .chain(implicit_rw_sources.into_iter())
    {
        for policy in params.policy_paths {
            for guarded in &policy.guarded {
                let pol = normalize(&guarded.to_string_lossy());
                if pol.starts_with(&src) {
                    return Err(Error::PolicyFileWritable {
                        source: src.to_string_lossy().into_owned(),
                        policy: policy.path.display().to_string(),
                        exposed: guarded.display().to_string(),
                    });
                }
            }
        }
        for (state_src, _dest) in &state_binds {
            let state_src = normalize(state_src);
            if state_src.starts_with(&src) && state_src != src {
                return Err(Error::StateTreeWritable {
                    source: src.to_string_lossy().into_owned(),
                    state_dir: state_src.to_string_lossy().into_owned(),
                });
            }
        }
    }

    // 6. configured mounts
    for m in &cfg.mounts {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        if let Some(protected) = check_dest(dest) {
            return Err(Error::ProtectedDest {
                dest: dest.to_string(),
                protected,
            });
        }
    }
    // Network check (same as bwrap)
    if !cfg.network.is_shared() {
        const DAEMON_DIR: &str = "/nix/var/nix";
        for src in cfg
            .mounts
            .iter()
            .map(|m| normalize(&m.path))
            .chain(std::iter::once(normalize(&workspace_src)))
        {
            if src.starts_with(DAEMON_DIR) || Path::new(DAEMON_DIR).starts_with(&src) {
                return Err(Error::DaemonUnderDeniedNetwork {
                    source: src.to_string_lossy().into_owned(),
                });
            }
        }
    }
    // Hidden mounts check
    // A clone run binds no git dirs and no state dirs (workspace.md
    // D3/D4), but it does bind ITS OWN worktrees directory, at the
    // same `<repo>__worktrees` dest the live run uses — so the guards
    // below see that path in both modes. An once run is the live set
    // with the temp-root worktrees at the sibling dest (cli.md D22).
    let clone_worktrees_dest: Option<PathBuf> = match params.workspace {
        Workspace::Live | Workspace::Task { .. } => None,
        Workspace::Once { worktrees } | Workspace::Clone { worktrees, .. } => {
            Some(Session::worktrees_dest(repo).unwrap_or_else(|| worktrees.to_path_buf()))
        }
    };
    let (implicit_git_dirs, implicit_worktrees): (&[PathBuf], Option<&Path>) =
        match params.workspace {
            Workspace::Task { .. } => (&[], None),
            Workspace::Live => (&repo.git_dirs, repo.worktrees.as_deref()),
            Workspace::Once { .. } => (&repo.git_dirs, clone_worktrees_dest.as_deref()),
            Workspace::Clone { .. } => (&[], clone_worktrees_dest.as_deref()),
        };
    check_hidden_mounts(
        &cfg.mounts,
        &root,
        implicit_git_dirs,
        implicit_worktrees,
        &state_binds,
        waypipe_bind.as_ref().map(|(s, d)| (s.as_str(), d.as_str())),
    )?;
    check_symlinkable_dests(
        &cfg.mounts,
        &workspace_src,
        &workspace_dest,
        implicit_git_dirs,
        implicit_worktrees,
        &state_binds,
        waypipe_bind.as_ref().map(|(s, d)| (s.as_str(), d.as_str())),
    )?;
    for m in &cfg.mounts {
        // Clone run: force all mounts to read-only (D4)
        let ro = m.mode == Mode::Ro || matches!(params.workspace, Workspace::Clone { .. });
        bind_mount(
            &mut argv,
            &m.path,
            m.dest.as_deref().unwrap_or(&m.path),
            !ro,
        );
        // The row's `deny-paths` vetoes (config.md D37), the podman
        // spelling: a `--mount type=bind,src=/dev/null` AFTER the
        // row (podman applies binds in argument order like bwrap),
        // an empty tmpfs for a directory-shaped entry — the same
        // materialization the bwrap backend emits, computed by the
        // same helper so the two argv builders cannot drift.
        let mount_dest = m.dest.as_deref().unwrap_or(&m.path);
        for denied in &m.deny_paths {
            let rest = denied.strip_prefix(&m.path).unwrap_or(denied.as_str());
            let in_sandbox = if rest.is_empty() {
                mount_dest.to_string()
            } else {
                format!(
                    "{}/{}",
                    mount_dest.trim_end_matches('/'),
                    rest.trim_start_matches('/')
                )
            };
            let dir_shaped = std::fs::symlink_metadata(denied)
                .map(|md| md.is_dir())
                .unwrap_or(false);
            if dir_shaped {
                tmpfs_mount(&mut argv, &in_sandbox);
            } else {
                bind_mount(&mut argv, "/dev/null", &in_sandbox, false);
            }
        }
    }

    // 6b. the guest-root git trust bind (bd myconfig-zj2): the
    // per-run gitconfig mysbx wrote into the sidecar, bound READ-ONLY
    // at the infrastructure path GIT_CONFIG_GLOBAL will name. The
    // content grants git's `safe.directory` to exactly the approved
    // workspace paths — the same set the section-5 binds mount — and
    // includes the two possible in-sandbox user-config paths, so an
    // operator-seeded ~/.gitconfig stays reachable (GIT_CONFIG_GLOBAL
    // REPLACES the user config path, and its XDG fallback with it).
    // Infrastructure destination, exempt from check_dest like the
    // home tmpfs; the ro mode keeps the payload
    // from editing its own trust grant into a wider one DURING the
    // run (a bound-then-rewritten file would make the NEXT git
    // invocation read altered trust — the trust file is not config
    // the payload may steer).
    if let Some(gt) = &params.git_trust {
        bind_mount(&mut argv, &gt.host_file, &gt.container_file, false);
        bind_mount(
            &mut argv,
            &gt.host_system_file,
            &gt.container_system_file,
            false,
        );
    }
    // C7b: credential-free `.npmrc` (n8kv idea 13, bd
    // myconfig-f23e): the generated store-path file bound at the
    // container home (see [`Params::npmrc`]).
    if let Some(npmrc) = params.npmrc {
        // read-only, like every other config bind: the generated
        // file is infrastructure, the payload must not rewrite it
        // (a rw bind over the store would fail EROFS anyway, but
        // the argv states the intent).
        bind_mount(
            &mut argv,
            npmrc,
            format!("{CONTAINER_HOME}/.npmrc").as_str(),
            false,
        );
    }

    // 6c. the per-run scratch disk (bd myconfig-0pi): the sparse host
    // file bound rw at the fixed infrastructure path — a per-RUN
    // file, never shared between parallel runs (no locking, no stale
    // overlay after an image rebuild, no GC), exactly like the git
    // trust file of 6b and the waypipe token dir. The bind is
    // `--userns=keep-id`'s ordinary rw bind of a host file over
    // virtio-fs — the file's BYTES cross, never a live device; the
    // guest wrapper turns them into a real block device (losetup)
    // and the guest kernel's OWN ext4 on it (docs/design/backends.md
    // D2): chown, overlay xattrs and whiteouts work there natively,
    // nothing is proxied over the virtiofs xattr surface. The
    // payload cannot redirect the path — the env var below names it
    // last, the same class as GIT_CONFIG_GLOBAL.
    if let Some(scratch) = &params.krun_scratch {
        bind_mount(&mut argv, &scratch.host_file, &scratch.container_file, true);
    }

    // 7. environment
    // The E13 reserved-name drop (docs/design/egress-connect.md E13,
    // on this transport since bd myconfig-ger7 — n8kv.2 C7a): a
    // table-carrying channel names a broker whose proxy variables
    // THIS builder injects below, so a configured or forwarded
    // HTTP_PROXY must not ride the layers — dropped here like on
    // bwrap, marked `ignored — set by the proxy` in the report
    // (lib.rs `reserved_env` names them for every Broker row).
    let reserved: Vec<String> = if let Some(channel) = egress {
        if !channel.allow_domains.is_empty() || !channel.connect_ports.is_empty() {
            // Exactly the names the injection below sets — with C7b
            // (bd myconfig-f23e) GATE-COUPLED: NODE_USE_ENV_PROXY
            // joins exactly when the node-major pin makes its
            // injection real (the bwrap twin's rule).
            let mut names: Vec<String> = [
                "HTTP_PROXY",
                "HTTPS_PROXY",
                "http_proxy",
                "https_proxy",
                "NO_PROXY",
                "no_proxy",
            ]
            .iter()
            .map(|n| (*n).to_owned())
            .collect();
            if let Some(major) = params.node_major {
                if major >= crate::bwrap::NODE_ENV_PROXY_MIN_MAJOR {
                    names.push("NODE_USE_ENV_PROXY".to_owned());
                }
            }
            names
        } else {
            Vec::new()
        }
    } else {
        Vec::new()
    };
    for (key, value) in host_env {
        if reserved.iter().any(|r| r == key) {
            continue;
        }
        argv.extend(["--env".into(), format!("{key}={value}")]);
    }
    for (key, value) in &cfg.env {
        if reserved.iter().any(|r| r == key) {
            continue;
        }
        argv.extend(["--env".into(), format!("{key}={value}")]);
    }
    // The `[nix]` table as NIX_CONFIG (bd myconfig-j23): after
    // `[env]`, before the pins and the infrastructure variables.
    if let Some(nix_config) = cfg.nix_config() {
        argv.extend(["--env".into(), format!("NIX_CONFIG={nix_config}")]);
    }
    // Backend pins (MYSBX_PODMAN_ENV): after the layers, so a pin wins
    // over a configured value, and before the infrastructure variables
    // below, which stay the last word on `HOME`/`PATH`/the XDG dirs.
    for entry in params.extra_env {
        argv.extend(["--env".into(), entry.clone()]);
    }
    // Infrastructure variables. `PATH` points INSIDE the image
    // (params.tools_path defaults to the agent image's own
    // `/bin:/usr/bin`), and the CA-bundle variables are NOT set at
    // all: the image pins its own bundle in its OCI env
    // (agent-image.nix sets `SSL_CERT_FILE` & co. at
    // `/etc/ssl/certs/ca-bundle.crt`), and a host store path would
    // not exist inside the container anyway (bd myconfig-wao).
    argv.extend(["--env".into(), format!("HOME={CONTAINER_HOME}")]);
    // The sandbox's own identity (bd myconfig-3nn): the merged
    // backend and multiplexer of this run, set with the
    // infrastructure block after the layers so no config entry can
    // spoof them — the same class as `HOME`, and the values are what
    // the merged configuration decided, never hardcoded here.
    argv.extend([
        "--env".into(),
        format!(
            "MYSBX_BACKEND={}",
            cfg.backend.as_deref().unwrap_or_default()
        ),
    ]);
    argv.extend([
        "--env".into(),
        format!("MYSBX_MULTIPLEXER={}", cfg.multiplexer.name()),
    ]);
    // The outer host's name (bd myconfig-5wf): the same infrastructure
    // class as the identity pair above — podman pins the container's
    // own hostname to "mysbx", so nothing inside would tell an agent
    // which physical machine it runs on.
    if let Some(host) = crate::host_hostname() {
        argv.extend(["--env".into(), format!("MYSBX_HOST={host}")]);
    }
    // The merged network policy (bd myconfig-w44l), the same
    // infrastructure class as the identity entries above: `none`,
    // `proxy-only` or `shared`. No endpoint variable on this backend
    // — `proxy-only` is refused here (D20's table), so a shared or
    // empty network has no in-sandbox proxy to name.
    argv.extend([
        "--env".into(),
        format!("MYSBX_NETWORK={}", cfg.network.name()),
    ]);
    // The proxy-only channel's endpoint (bd myconfig-w44l, threaded to
    // this backend by bd myconfig-eov2): the relay's loopback listener,
    // the ONE address a `proxy-only` payload may reach — announced like
    // the policy itself, after `[env]`, so no configuration layer can
    // repoint it. Absent on every other policy: an unset variable IS
    // the honest answer. Same spelling as the bwrap backend's, so an
    // agent reads one name on every enforcing backend.
    if let Some(channel) = egress {
        argv.extend([
            "--env".into(),
            format!("MYSBX_EGRESS_PROXY=http://127.0.0.1:{}", channel.port),
        ]);
        // The E8 proxy-variable injection (docs/design/
        // egress-connect.md E8, on this transport since bd
        // myconfig-ger7 — n8kv.2 C7a): a table-carrying channel
        // names a broker whose CONNECT lane serves the table,
        // through the in-image relay's loopback listener — the
        // same endpoint spelling as the model lane. Announced
        // with the identity entries, after `[env]`, and the
        // reserved-name drop below keeps any layer from silently
        // overriding them.
        if !channel.allow_domains.is_empty() || !channel.connect_ports.is_empty() {
            let proxy = format!("http://127.0.0.1:{}", channel.port);
            for (key, value) in [
                ("HTTP_PROXY", proxy.as_str()),
                ("HTTPS_PROXY", proxy.as_str()),
                ("http_proxy", proxy.as_str()),
                ("https_proxy", proxy.as_str()),
                ("NO_PROXY", "127.0.0.1,localhost"),
                ("no_proxy", "127.0.0.1,localhost"),
            ] {
                argv.extend(["--env".into(), format!("{key}={value}")]);
            }
            // C7b: the toolchain proxy variables (n8kv idea 13, bd
            // myconfig-f23e): the podman-gvisor container inherits
            // the same infrastructure — a table-carrying channel
            // gets NODE_USE_ENV_PROXY injected so proxy-unaware
            // Node honours the lane. Version-gated on the
            // WRAPPER-SIDE pin (the builder is pure), exactly like
            // the bwrap twin; the E13 drop above couples to the
            // same gate.
            if let Some(major) = params.node_major {
                if major >= crate::bwrap::NODE_ENV_PROXY_MIN_MAJOR {
                    argv.extend(["--env".into(), "NODE_USE_ENV_PROXY=1".into()]);
                }
            }
        }
    }
    // The XDG base dirs are infrastructure like `HOME` (config.md D14):
    // they are derived FROM it, and re-anchoring them matters ONLY under
    // this backend — bubblewrap's `HOME` is already its own tmpfs,
    // while here the container root is read-only (`--read-only` +
    // `--read-only-tmpfs=true`, section 2) and podman's bind copy-up
    // materializes only the FIRST path component of a bind. The
    // section-4 tmpfs at the home is what makes every one of the
    // four destinations writable (bd myconfig-lpl); emitting the
    // variables additionally keeps tools off the image's own
    // `/home/agent` paths, which the read-only root leaves as
    // unwritable as the pre-4 home was.
    //
    // Writability comes from the section-4 tmpfs mounts — the home
    // PLUS the two XDG `.local` parents (bd myconfig-e50): runsc
    // would create the bind-mountpoint parents root-owned and the
    // container user could not create siblings under them.
    //
    // The values mirror the gVisor agent image's own OCI env
    // (agent-image.nix), only re-anchored at the mysbx home:
    // `.config` under the read-only host-config mount — a tool that
    // writes there fails with the SAME visible EROFS naming its old
    // `$HOME/<dir>` path, so nothing silently loses state — while
    // `.cache`/`.local` are tmpfs-ephemeral unless a `state-dirs`
    // entry binds a sidecar store over them (D15; nesting rules keep
    // the entries out of each other's binds).
    // Set after the layers, like `HOME` — a later `--env` wins, so no
    // config entry can repoint them.
    argv.extend([
        "--env".into(),
        format!("XDG_CONFIG_HOME={CONTAINER_HOME}/.config"),
    ]);
    argv.extend([
        "--env".into(),
        format!("XDG_CACHE_HOME={CONTAINER_HOME}/.cache"),
    ]);
    argv.extend([
        "--env".into(),
        format!("XDG_STATE_HOME={CONTAINER_STATE_HOME}"),
    ]);
    argv.extend([
        "--env".into(),
        format!("XDG_DATA_HOME={CONTAINER_DATA_HOME}"),
    ]);
    argv.extend(["--env".into(), format!("PATH={}", params.tools_path)]);
    if mux.starts_a_session() {
        let dir = if params.krun {
            KRUN_MUX_SOCKET_DIR
        } else {
            MUX_SOCKET_DIR
        };
        argv.extend(["--env".into(), format!("TMUX_TMPDIR={dir}")]);
    }
    // `MYSBX_DETACHABLE` marks (the inner of) a detached run
    // (detach.md B7) — the podman spelling of the bwrap backend's
    // `--setenv`, emitted after the layers' `[env]` entries like
    // every infrastructure variable, so no configuration layer can
    // set or unset it. Foreground runs pass `detachable: false`
    // and their argv stays byte-identical.
    if params.detachable {
        argv.extend(["--env".into(), "MYSBX_DETACHABLE=1".to_owned()]);
    }
    // The resolved agent (config.md D32): `MYSBX_AGENT_*`, the
    // podman `--env` spelling of the bwrap backend's `--setenv`,
    // after the layers' `[env]` so no layer can spell a command of
    // its own.
    if let Some(agent) = params.agent {
        for entry in agent.env_segment() {
            argv.extend(["--env".into(), entry]);
        }
    }
    // `XDG_RUNTIME_DIR` of a `display = "waypipe"` run (D18):
    // infrastructure like `HOME`, anchoring the guest waypipe
    // server's display socket (a bare `WAYLAND_DISPLAY` name is
    // created in the runtime dir). Set last, so no config entry can
    // repoint it. `WAYLAND_DISPLAY` itself is set by the waypipe
    // server for the wrapped payload.
    if cfg.display.is_waypipe() {
        argv.extend(["--env".into(), format!("XDG_RUNTIME_DIR={CONTAINER_HOME}")]);
    }
    // The guest-root git trust (bd myconfig-zj2): GIT_CONFIG_GLOBAL
    // set LAST, after every config `[env]` entry, so no configuration
    // layer can repoint the trust grant — this variable is the
    // infrastructure that makes git operative under guest root, in
    // the same class as HOME (config.md D14). The file itself is ro
    // (the section-6b bind).
    if let Some(gt) = &params.git_trust {
        argv.extend([
            "--env".into(),
            format!("GIT_CONFIG_GLOBAL={}", gt.container_file),
        ]);
    }
    // The scratch disk's container path (bd myconfig-0pi): set LAST,
    // after every config `[env]` entry, like GIT_CONFIG_GLOBAL — the
    // guest nix wrapper reads it to find the file to loop-mount, and
    // no configuration layer may repoint the scratch at a path a
    // layer mounts. An unset variable IS the announced tmpfs
    // fallback of the guest wrapper: a run without the pin announces
    // it, never silently switching (bd myconfig-0pi's rule).
    if let Some(scratch) = &params.krun_scratch {
        argv.extend([
            "--env".into(),
            format!("MYSBX_KRUN_SCRATCH_IMG={}", scratch.container_file),
        ]);
    }

    // 8. resource limits
    //
    // The krun variant maps them onto VM annotations (backends.md
    // D2): crun's krun handler reads `krun.cpus` / `krun.ram_mib`
    // from the container config annotations
    // (src/libcrun/handlers/krun.c
    // `libkrun_parse_resource_configuration`), and they size the
    // microVM itself — the first limit mechanism of any mysbx
    // backend with no cgroup dependency at all. Three honest
    // consequences, all refused rather than silently ignored:
    //
    // - `--pids-limit` has NO krun equivalent: the "container" is
    //   the whole VM, no pids controller is wired for it, and an
    //   unenforced limit would be a lie. Refused.
    // - `--cpus 1.5` cannot become `krun.cpus` (a whole number of
    //   vCPUs): the krun annotation is parsed with `strtol` and no
    //   fractions exist. A fractional value is refused, never
    //   rounded (a rounded limit is not the limit that was asked
    //   for).
    // - a memory value below the handler's minimum is refused: crun
    //   turns `krun.ram_mib <= 128` into a SILENT default (the OCI
    //   limit or 1024 MiB), which is exactly the
    //   accepted-and-ignored shape this backend must never produce.
    if params.krun {
        if let Some(pids) = &params.pids_limit {
            return Err(Error::KrunPidsLimit {
                pids: pids.to_string(),
            });
        }
        if let Some(cpus) = &params.cpus {
            let vcpus = parse_krun_cpus(cpus)?;
            argv.extend(["--annotation".into(), format!("krun.cpus={vcpus}")]);
        }
        if let Some(mem) = &params.memory {
            let mib = parse_krun_ram_mib(mem)?;
            argv.extend(["--annotation".into(), format!("krun.ram_mib={mib}")]);
        }
    } else if !params.ignore_cgroups {
        if let Some(limit) = &params.pids_limit {
            argv.extend(["--pids-limit".into(), limit.as_ref().into()]);
        }
        if let Some(mem) = &params.memory {
            argv.extend(["--memory".into(), mem.as_ref().into()]);
        }
        if let Some(cpu) = &params.cpus {
            argv.extend(["--cpus".into(), cpu.as_ref().into()]);
        }
    }

    // 9. network
    // Explicitly set network spec:
    // - None: podman uses its default (shared network)
    // - Some("none"): no network access
    // - Some(pasta_spec): custom pasta networking
    if let Some(spec) = params.network_spec {
        argv.extend(["--network".into(), spec.into()]);
    }

    // 10. image
    argv.push(params.image.into());

    // 11. payload — with NO `--` separator before it: docker strips
    // a `--` between the image and the command, podman does NOT — it
    // passes the token through as the container command's argv[0],
    // and runsc then fails with `error finding executable "--"` (bd
    // myconfig-ivp). The first token after the image IS the command.
    // A `display = "waypipe"` run therefore starts with the in-image
    // waypipe (D18): waypipe's OWN `--` separates its command, so
    // mysbx adds none before the image command. All of its flags are
    // ROOT options in waypipe's CLI (the subcommand must come first),
    // and its multi mode is the one that CREATES the display socket
    // for the payload — and one server-conn child per window the
    // payload opens — and it exits when the payload does.
    //
    // The `network = "proxy-only"` relay (bd myconfig-eov2 — n8kv.2
    // C5) wraps the payload FIRST — the innermost position, before
    // waypipe and the image command, the same position it holds on
    // the bwrap backend — so the relay's listener is the first thing
    // that runs and a client connecting immediately never races a
    // half-started relay. It binds `127.0.0.1:<port>` inside the
    // empty netns of `--network none` and forwards each connection to
    // the bound broker socket through the `host-uds=open` gofer
    // channel, then runs the payload as its child and exits with its
    // status. The binary is the IN-IMAGE relay
    // ([`EgressChannel::relay_bin`], pinned as
    // MYSBX_PODMAN_EGRESS_RELAY) — this backend mounts nothing from
    // the host `/nix/store`. podman passes the container command's
    // argv straight to the runtime, so the relay's own `--` separates
    // its command like waypipe's below.
    if let Some(channel) = egress {
        argv.push(channel.relay_bin.into());
        argv.push("--listen".into());
        argv.push(format!("127.0.0.1:{}", channel.port).into());
        argv.push("--connect".into());
        argv.push(format!("{}/{}", EGRESS_DIR, channel.socket).into());
        argv.push("--".into());
    }
    if cfg.display.is_waypipe() {
        let wp = params
            .waypipe
            .as_ref()
            .expect("checked at the top of the builder");
        argv.push(wp.guest_bin.into());
        argv.push("--socket".into());
        argv.push(format!("{}/waypipe.sock", wp.socket_dir).into());
        argv.push("--display".into());
        argv.push(WAYPIPE_DISPLAY.into());
        argv.push("server".into());
        argv.push("--".into());
    }
    match payload {
        Payload::Shell if mux.starts_a_session() => {
            argv.push(params.mux_entry.unwrap_or(params.shell).into())
        }
        Payload::Shell => argv.push(params.shell.into()),
        Payload::Command(args) => argv.extend(args.iter().cloned()),
    }

    Ok(argv)
}

/// Parse a `--cpus`-shaped value into the whole number of vCPUs the
/// `krun.cpus` annotation accepts (crun's krun handler parses it
/// with `strtol` — integers only). Fractional values are REFUSED,
/// never rounded: a rounded limit is not the limit that was asked
/// for, and podman's `--cpus` grammar (which this value shares, it
/// comes from the same pin) admits fractions the annotation cannot
/// express.
pub fn parse_krun_cpus(raw: &str) -> Result<u32, Error> {
    match raw.trim().parse::<f64>() {
        Ok(v) if v.fract() == 0.0 && v >= 1.0 && v <= u32::MAX as f64 => Ok(v as u32),
        _ => Err(Error::KrunLimit {
            key: "krun.cpus",
            raw: raw.to_owned(),
            why: "krun.cpus is a whole number of vCPUs (>= 1)",
        }),
    }
}

/// Parse a `--memory`-shaped value into the whole MiB the
/// `krun.ram_mib` annotation accepts. Podman's `--memory` grammar
/// (byte, `k`/`K`, `m`/`M`, `g`/`G`, decimal or binary `b` suffixes)
/// is accepted because the pin shares it; the MiB result must be a
/// whole number > 128 — crun's handler silently turns
/// `krun.ram_mib <= 128` into a DEFAULT (the OCI memory limit or
/// 1024 MiB, src/libcrun/handlers/krun.c `LIBKRUN_MINIMUM_RAM_MIB`),
/// and a limit that silently becomes a default is exactly the
/// accepted-and-ignored shape this backend refuses.
pub fn parse_krun_ram_mib(raw: &str) -> Result<u64, Error> {
    const MIN_MIB: u64 = 128;
    let trimmed = raw.trim();
    let lower = trimmed.to_ascii_lowercase();
    let (digits, multiplier) = if let Some(d) = lower.strip_suffix("gib") {
        (d, 1024 * 1024 * 1024)
    } else if let Some(d) = lower.strip_suffix('g') {
        (d, 1024 * 1024 * 1024)
    } else if let Some(d) = lower.strip_suffix("mib") {
        (d, 1024 * 1024)
    } else if let Some(d) = lower.strip_suffix('m') {
        (d, 1024 * 1024)
    } else if let Some(d) = lower.strip_suffix("kib") {
        (d, 1024)
    } else if let Some(d) = lower.strip_suffix('k') {
        (d, 1024)
    } else if let Some(d) = lower.strip_suffix('b') {
        (d, 1)
    } else {
        (lower.as_str(), 1)
    };
    let bytes: u64 = match digits.trim().parse::<u64>() {
        Ok(v) => v.checked_mul(multiplier).unwrap_or(u64::MAX),
        Err(_) => {
            return Err(Error::KrunLimit {
                key: "krun.ram_mib",
                raw: raw.to_owned(),
                why: "a memory size (bytes, or K/M/G suffix)",
            })
        }
    };
    if bytes % (1024 * 1024) != 0 {
        return Err(Error::KrunLimit {
            key: "krun.ram_mib",
            raw: raw.to_owned(),
            why: "a whole number of MiB (krun.ram_mib has no byte granularity)",
        });
    }
    let mib = bytes / (1024 * 1024);
    if mib <= MIN_MIB {
        return Err(Error::KrunLimit {
            key: "krun.ram_mib",
            raw: raw.to_owned(),
            why: "more than 128 MiB (crun silently defaults ram_mib <= 128)",
        });
    }
    Ok(mib)
}

/// Add a bind mount to the argv.
fn bind_mount(argv: &mut Vec<String>, src: &str, dest: &str, rw: bool) {
    let mode = if rw { "rw" } else { "ro" };
    argv.extend([
        "--mount".into(),
        format!("type=bind,src={src},dst={dest},{mode}"),
    ]);
}

/// Whether section 4 mounts the tmpfs at [`HERDR_SOCKET_DIR`]: not when
/// a configured mount or `state-dirs` entry lands at or above it (that
/// content must stay visible, not be shadowed by an empty tmpfs), and
/// not when a state-parent tmpfs already sits exactly there.
fn herdr_tmpfs_wanted(mounts: &[Mount], state_dirs: &[String], parent_tmpfses: &[String]) -> bool {
    let herdr = Path::new(HERDR_SOCKET_DIR);
    let covers = |dest: PathBuf| herdr.starts_with(&dest);
    !(mounts
        .iter()
        .any(|m| covers(normalize(m.dest.as_deref().unwrap_or(&m.path))))
        || state_dirs
            .iter()
            .any(|e| covers(normalize(&format!("{CONTAINER_HOME}/{e}"))))
        || parent_tmpfses.iter().any(|d| normalize(d) == herdr))
}

/// Add a tmpfs mount to the argv (section 4): the container home —
/// `--mount` form rather than the `--tmpfs DEST` shorthand so the
/// two mount helpers of this builder stay one flag shape each.
fn tmpfs_mount(argv: &mut Vec<String>, dest: &str) {
    argv.extend(["--mount".into(), format!("type=tmpfs,dst={dest}")]);
}

/// The writable-grant hygiene tmpfs (config.md D37, PR-119 finding
/// 4): READ-ONLY at creation — a mask directory must be unreadable
/// AND un-creatable, and a writable in-memory directory lets the
/// payload plant decoy files at the masked path for the length of
/// the session. The same idiom as [`tmpfs_mount`] plus `ro`, kept
/// separate so the writable tmpfses of the base/state section stay
/// untouched.
fn mask_tmpfs_mount(argv: &mut Vec<String>, dest: &str) {
    argv.extend(["--mount".into(), format!("type=tmpfs,dst={dest},ro")]);
}

/// Normalize a path string: resolve `..` components lexically.
fn normalize(path: &str) -> PathBuf {
    let mut components = Vec::new();
    for comp in Path::new(path).components() {
        match comp {
            std::path::Component::ParentDir => {
                components.pop();
            }
            std::path::Component::Normal(_) => {
                components.push(comp);
            }
            _ => {}
        }
    }
    if path.starts_with('/') {
        let mut result = PathBuf::from("/");
        for comp in components {
            result.push(comp);
        }
        result
    } else {
        components.iter().collect()
    }
}

/// Check a mount destination against protected paths.
fn check_dest(dest: &str) -> Option<&'static str> {
    // Protected sandbox paths (from bwrap base table)
    const PROTECTED: &[&str] = &[
        "/",
        "/nix/store",
        "/usr/bin",
        "/proc",
        "/dev",
        "/etc/localtime",
        "/tmp",
        "/run",
        "/bin/sh",
    ];
    let dest_norm = normalize(dest);
    for prot in PROTECTED {
        let prot_path = Path::new(prot);
        // `/` must match EXACTLY: every absolute dest is at-or-below `/`
        // by construction, so a prefix match would refuse every
        // legitimate dest. Other paths match in BOTH directions.
        let hits = if *prot == "/" {
            dest_norm == *Path::new("/")
        } else {
            dest_norm.starts_with(prot_path) || prot_path.starts_with(&dest_norm)
        };
        if hits {
            return Some(*prot);
        }
    }
    // [`CONTAINER_HOME`] is protected in ONE direction only, the
    // same guard bwrap runs for its tmpfs home (review-2 item 5): a
    // dest EQUAL to it would replace the section-4 tmpfs while
    // `HOME` still names it, seeding the home with content no layer
    // declared. Strict descendants stay allowed — seeding dotfiles
    // into the home by pointing a `dest` below it is the documented
    // shape (config.md D14, the `~/.config/fish` baseline mount) and
    // lands ON TOP of the tmpfs. On component boundaries the home's
    // only ancestor is `/`, already refused above, so this check
    // effectively guards the EQUAL case.
    if Path::new(CONTAINER_HOME).starts_with(&dest_norm) {
        return Some(CONTAINER_HOME);
    }
    None
}

/// Check multiplexer socket isolation (same as bwrap). On krun the
/// socket lives at [`KRUN_MUX_SOCKET_DIR`] as well, so no mount may
/// land at, below or above that directory either.
fn check_mux_socket(mounts: &[Mount], state_dirs: &[String], krun: bool) -> Result<(), Error> {
    for m in mounts {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        if krun {
            let norm = normalize(dest);
            let krun_dir = Path::new(KRUN_MUX_SOCKET_DIR);
            if norm.starts_with(krun_dir) || (krun_dir.starts_with(&norm) && norm != Path::new("/"))
            {
                return Err(Error::KrunMuxSocketDest {
                    dest: dest.to_string(),
                });
            }
        }
        if dest == MUX_SOCKET_DIR || dest.starts_with(&format!("{MUX_SOCKET_DIR}/")) {
            return Err(Error::MuxSocketDest {
                dest: dest.to_string(),
            });
        }
    }
    for entry in state_dirs {
        if format!("{CONTAINER_HOME}/{entry}") == MUX_SOCKET_DIR
            || format!("{CONTAINER_HOME}/{entry}").starts_with(&format!("{MUX_SOCKET_DIR}/"))
        {
            return Err(Error::MuxSocketPersisted {
                entry: entry.clone(),
            });
        }
    }
    Ok(())
}

/// Check the waypipe display socket isolation of a
/// `display = "waypipe"` run (docs/design/config.md D18), mirroring
/// [`check_mux_socket`]: no mount may land at or below
/// [`WAYPIPE_DISPLAY_PATH`], and no `state-dirs` entry may back it.
fn check_display_socket(mounts: &[Mount], state_dirs: &[String]) -> Result<(), Error> {
    for m in mounts {
        let dest = normalize(m.dest.as_deref().unwrap_or(&m.path));
        if dest == normalize(WAYPIPE_DISPLAY_PATH)
            || dest.starts_with(&format!("{WAYPIPE_DISPLAY_PATH}/"))
            || normalize(WAYPIPE_DISPLAY_PATH).starts_with(&format!("{}/", dest.display()))
        {
            return Err(Error::DisplaySocketDest {
                dest: dest.to_string_lossy().into_owned(),
            });
        }
    }
    for entry in state_dirs {
        let dest = normalize(&format!("{CONTAINER_HOME}/{entry}"));
        if dest == normalize(WAYPIPE_DISPLAY_PATH)
            || dest.starts_with(&format!("{WAYPIPE_DISPLAY_PATH}/"))
            || normalize(WAYPIPE_DISPLAY_PATH).starts_with(&format!("{}/", dest.display()))
        {
            return Err(Error::DisplaySocketPersisted {
                entry: entry.clone(),
            });
        }
    }
    Ok(())
}

/// Check git dir approval (same as bwrap).
fn check_git_dir(git_dir: &Path, approved: &[PathBuf]) -> Result<(), Error> {
    if !approved.iter().any(|a| git_dir.starts_with(a)) {
        return Err(Error::GitDirNotApproved {
            gitdir: git_dir.to_owned(),
        });
    }
    Ok(())
}

/// Check state-dirs nesting (same as bwrap).
fn check_state_dirs(entries: &[String]) -> Result<(), Error> {
    for (i, outer) in entries.iter().enumerate() {
        for inner in entries.iter().skip(i + 1) {
            if inner.starts_with(&format!("{outer}/")) {
                return Err(Error::StateDirNesting {
                    outer: outer.clone(),
                    inner: inner.clone(),
                });
            }
        }
    }
    Ok(())
}

/// Check for hidden mounts (same as bwrap).
fn check_hidden_mounts(
    mounts: &[Mount],
    repo_root: &str,
    git_dirs: &[PathBuf],
    worktrees: Option<&Path>,
    state_binds: &[(String, String)],
    waypipe_bind: Option<(&str, &str)>,
) -> Result<(), Error> {
    // Build list of implicit binds
    let mut implicit: Vec<String> = vec![repo_root.to_string()];
    implicit.extend(git_dirs.iter().map(|g| g.to_string_lossy().into_owned()));
    if let Some(wt) = worktrees {
        implicit.push(wt.to_string_lossy().into_owned());
    }
    implicit.extend(state_binds.iter().map(|(_, d)| d.clone()));
    if let Some((_src, dest)) = waypipe_bind {
        implicit.push(dest.to_string());
    }

    // Check each mount against earlier ones and implicit binds
    let mut all_dests: Vec<String> = implicit.clone();
    for (i, m) in mounts.iter().enumerate() {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        let dest_norm = normalize(dest);
        // Check against earlier mounts
        for earlier in &all_dests[..i + implicit.len()] {
            let earlier_norm = normalize(earlier);
            if dest_norm.starts_with(&earlier_norm) || earlier_norm.starts_with(&dest_norm) {
                return Err(Error::HiddenMount {
                    message: format!(
                        "mount dest {dest} would hide or be hidden by earlier bind {earlier}"
                    ),
                });
            }
        }
        all_dests.push(dest.to_string());
    }
    Ok(())
}

/// Check for dests below writable binds (same as bwrap).
fn check_symlinkable_dests(
    mounts: &[Mount],
    workspace_src: &str,
    _workspace_dest: &str,
    git_dirs: &[PathBuf],
    worktrees: Option<&Path>,
    state_binds: &[(String, String)],
    waypipe_bind: Option<(&str, &str)>,
) -> Result<(), Error> {
    // Build writable set
    let mut writable: Vec<String> = vec![workspace_src.to_string()];
    writable.extend(git_dirs.iter().map(|g| g.to_string_lossy().into_owned()));
    if let Some(wt) = worktrees {
        writable.push(wt.to_string_lossy().into_owned());
    }
    writable.extend(state_binds.iter().map(|(s, _)| s.clone()));
    if let Some((src, _dest)) = waypipe_bind {
        writable.push(src.to_string());
    }

    for m in mounts {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        let dest_norm = normalize(dest);
        for w in &writable {
            let w_norm = normalize(w);
            if dest_norm.starts_with(&w_norm) && dest_norm != w_norm {
                return Err(Error::DestBelowWritable {
                    dest: dest.to_string(),
                    writable: w.clone(),
                });
            }
        }
    }
    Ok(())
}

/// Why the argv cannot be built safely.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    /// The mount's `dest` would shadow or overwrite a protected sandbox path.
    ProtectedDest {
        dest: String,
        protected: &'static str,
    },
    /// A later mount's dest hides an earlier bind.
    HiddenMount { message: String },
    /// A `.git` FILE points at git metadata outside the repo that no trusted layer approved.
    GitDirNotApproved { gitdir: PathBuf },
    /// A mount `dest` lies below a writable bind.
    DestBelowWritable { dest: String, writable: String },
    /// A writable bind would expose a trusted policy file.
    PolicyFileWritable {
        source: String,
        policy: String,
        exposed: String,
    },
    /// A writable bind would expose an ancestor of a `state-dirs` backing store.
    StateTreeWritable { source: String, state_dir: String },
    /// A configured mount would carry the nix daemon into a sandbox whose network is denied.
    DaemonUnderDeniedNetwork { source: String },
    /// Two `state-dirs` entries nest.
    StateDirNesting { outer: String, inner: String },
    /// The configuration selects a multiplexer but this build pinned no entry for it.
    MultiplexerUnavailable { multiplexer: Multiplexer },
    /// A mount `dest` is related to [`MUX_SOCKET_DIR`].
    MuxSocketDest { dest: String },
    /// A krun mount `dest` is at, below or above [`KRUN_MUX_SOCKET_DIR`].
    KrunMuxSocketDest { dest: String },
    /// A `state-dirs` entry would make [`MUX_SOCKET_DIR`] sidecar-backed.
    MuxSocketPersisted { entry: String },
    /// A brokered network profile (`network = "proxy-only"`, D20, or
    /// `network = "public"`, bd myconfig-fvi) is refused on the
    /// podman-KRUN backend (bd myconfig-1h9q, a PERMANENT refusal):
    /// libkrun's TSI is an UNFILTERED proxy (any AF_INET/AF_INET6
    /// connect() the guest makes, the VMM dials from the container
    /// netns — no per-domain/port hook exists in the muxer) and
    /// AF_UNIX sockets do not cross virtio-fs, so neither the broker's
    /// socket channel nor any other default-deny transport can reach
    /// the guest. The podman-GVISOR sibling enforces the profile since
    /// bd myconfig-eov2 (`--network none` + the bound broker socket
    /// + runsc `host-uds=open`); this arm is the krun one only.
    ProxyOnlyRefused,
    /// A brokered network profile on the podman-GVISOR backend reached
    /// the argv builder without a channel (bd myconfig-eov2): the
    /// pipeline resolves the channel in step 4b and refuses upstream
    /// when the pins are missing, so this is defense in depth — the
    /// same fail-closed rule as [`Error::MultiplexerUnavailable`],
    /// never a silent shared network.
    EgressChannelMissing,
    /// The configuration selects the waypipe display (D18) but this
    /// build pinned no in-image waypipe (`MYSBX_PODMAN_WAYPIPE`). The
    /// container mounts nothing from the host `/nix/store`, so no
    /// host pin could serve — the refusal names the image.
    DisplayUnavailable,
    /// A mount `dest` is related to [`WAYPIPE_DISPLAY_PATH`].
    DisplaySocketDest { dest: String },
    /// A `state-dirs` entry would back [`WAYPIPE_DISPLAY_PATH`] with
    /// a sidecar directory.
    DisplaySocketPersisted { entry: String },
    /// A resource-limit pin cannot be expressed as a krun VM
    /// annotation (backends.md D2): fractional vCPUs, non-MiB memory
    /// or a value crun would silently default.
    KrunLimit {
        key: &'static str,
        raw: String,
        why: &'static str,
    },
    /// `--pids-limit` on the krun variant: the guest is the whole
    /// microVM, no pids controller is wired for it — an unenforceable
    /// limit is refused, never accepted and silently ignored.
    KrunPidsLimit { pids: String },
    /// The git trust file was asked for on the gvisor variant (bd
    /// myconfig-zj2): the gvisor payload runs as the keep-id-mapped
    /// user, the dubious-ownership check cannot fire, and the bind
    /// would widen the audit surface for nothing. Refused — never
    /// accepted and silently mounted.
    GitTrustOnGvisor,
    /// The scratch disk was asked for on the gvisor variant (bd
    /// myconfig-0pi): the loop-mount machinery lives in the krun
    /// guest's nix wrappers and the bind would be infrastructure
    /// nothing consumes. Refused — never accepted and silently
    /// mounted.
    KrunScratchOnGvisor,
    /// A `masked`/`protected` workspace entry resolves through a
    /// symlink under the workspace source (config.md D37, PR-119
    /// finding 1) — the shared `workspace_grant_layout` refused it;
    /// the message is the bwrap diagnosis, verbatim, so the two
    /// builders cannot drift in what they say about the same
    /// configuration.
    GrantHygiene { message: String },
}

impl Error {
    /// The hint ID of one podman argv-builder refusal (PR-119
    /// round-2 F): the variants that have their own registry row get
    /// it; everything else stays the `mount-invalid` class the call
    /// sites always printed. The bwrap twin is
    /// `crate::hint_for_bwrap_error` — the two enums differ, the
    /// registry rows they map to do not.
    pub fn hint(&self) -> &'static str {
        match self {
            Error::MultiplexerUnavailable { .. } => crate::hints::MULTIPLEXER_UNAVAILABLE,
            Error::PolicyFileWritable { .. } => crate::hints::POLICY_FILE_WRITABLE,
            Error::GitDirNotApproved { .. } => crate::hints::GIT_TRUST_INVALID,
            Error::EgressChannelMissing => crate::hints::EGRESS_CHANNEL_MISSING,
            _ => crate::hints::MOUNT_INVALID,
        }
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::GrantHygiene { message } => f.write_str(&message),
            Error::ProtectedDest { dest, protected } => write!(
                f,
                "mount dest {dest} would shadow or overwrite the protected \
                 sandbox path {protected}"
            ),
            Error::HiddenMount { message } => f.write_str(message),
            Error::GitDirNotApproved { gitdir } => {
                write!(f, "git metadata {} is not approved", gitdir.display())
            }
            Error::DestBelowWritable { dest, writable } => {
                write!(f, "mount dest {dest} lies below {writable}")
            }
            Error::PolicyFileWritable {
                source,
                policy,
                exposed,
            } => write!(
                f,
                "source {source} would expose the policy file {policy} \
                 writable (through {exposed})"
            ),
            Error::StateTreeWritable { source, state_dir } => write!(
                f,
                "source {source} would expose the state directory {state_dir}"
            ),
            Error::DaemonUnderDeniedNetwork { source } => write!(
                f,
                "source {source} is inside or above the nix daemon directory \
                 /nix/var/nix, and this sandbox denies the network"
            ),
            Error::StateDirNesting { outer, inner } => {
                write!(f, "state-dirs entries nest: {outer} contains {inner}")
            }
            Error::MultiplexerUnavailable { multiplexer } => write!(
                f,
                "multiplexer {multiplexer} is selected but no in-image entry is \
                 pinned ({var}; bake the entry into the podman image via \
                 myconfig.ai.dev.mysbx.podman.muxEntries)",
                var = multiplexer
                    .podman_entry_var()
                    .unwrap_or("MYSBX_PODMAN_MUX_ENTRY_*"),
            ),
            Error::KrunMuxSocketDest { dest } => write!(
                f,
                "mount dest {dest} is at, below or above the podman-krun \
                 multiplexer socket directory {KRUN_MUX_SOCKET_DIR}"
            ),
            Error::MuxSocketDest { dest } => write!(
                f,
                "mount dest {dest} is at or below the multiplexer socket \
                 directory {MUX_SOCKET_DIR}"
            ),
            Error::MuxSocketPersisted { entry } => write!(
                f,
                "state-dirs entry {entry} would persist the multiplexer \
                 socket directory {MUX_SOCKET_DIR}"
            ),
            Error::ProxyOnlyRefused => write!(
                f,
                "a brokered network profile is not enforceable on the \
                 podman-krun backend (bd myconfig-1h9q, a PERMANENT refusal): \
                 libkrun's TSI is an UNFILTERED proxy and AF_UNIX sockets do \
                 not cross virtio-fs, so no default-deny transport exists \
                 (docs/design/config.md D20, bd myconfig-6di.3); the run is \
                 refused, never weakened to a shared network"
            ),
            Error::EgressChannelMissing => write!(
                f,
                "network = \"proxy-only\" needs the egress channel \
                 (the per-run broker's socket directory bind and the in-image \
                 relay, MYSBX_PODMAN_EGRESS_RELAY), but this run resolved none \
                 (docs/design/config.md D20, bd myconfig-eov2); the run is \
                 refused, never weakened to a shared network"
            ),
            Error::DisplayUnavailable => write!(
                f,
                "display = \"waypipe\" but no in-image waypipe is pinned \
                 (MYSBX_PODMAN_WAYPIPE) \u{2014} the container would run \
                 headless instead of getting its windows \
                 (docs/design/config.md D18); bake waypipe into the \
                 container image (myconfig.ai.dev.mysbx.display.package), \
                 or set display = \"off\""
            ),
            Error::DisplaySocketDest { dest } => write!(
                f,
                "mount dest {dest} is at or below the waypipe display \
                 socket {WAYPIPE_DISPLAY_PATH}, which the in-container \
                 waypipe server creates inside the container home"
            ),
            Error::DisplaySocketPersisted { entry } => write!(
                f,
                "state-dirs entry {entry} would persist the waypipe \
                 display socket {WAYPIPE_DISPLAY_PATH} in the sidecar"
            ),
            Error::KrunLimit { key, raw, why } => write!(
                f,
                "the krun backend cannot map the limit pin `{raw}` onto the \
                 VM annotation {key} — it requires {why}"
            ),
            Error::KrunPidsLimit { pids } => write!(
                f,
                "the krun backend cannot enforce a pids limit ({pids}): \
                 the container is the whole microVM and no pids controller \
                 is wired for it — drop the pids limit or switch the \
                 backend to `podman-gvisor`"
            ),
            Error::GitTrustOnGvisor => write!(
                f,
                "the guest-root git trust is a podman-krun story (bd \
                 myconfig-zj2): the gvisor payload runs as the keep-id \
                 user, whose uid already owns the repo mounts — the \
                 dubious-ownership trust cannot exist there. Switch the \
                 backend to `podman-krun`"
            ),
            Error::KrunScratchOnGvisor => write!(
                f,
                "the per-run scratch disk is a podman-krun story (bd \
                 myconfig-0pi): the guest nix wrapper loop-mounts it, and \
                 the gvisor variant has no such wrapper — drop the scratch pin \
                 or switch the backend to `podman-krun`"
            ),
        }
    }
}

impl std::error::Error for Error {}
