// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The direct-libkrun backend spec builder (`backend = "krun"`,
//! docs/design/backends.md D3, bd myconfig-dak.3).
//!
//! Precedent: the spike of bd myconfig-dak.1 proved the chain live on
//! f13 — bwrap → mysbx-krun → VM, 282 ms warm boot, ro/rw virtiofs
//! enforcement, exit-code propagation — with no podman, no crun and
//! no OCI image anywhere. This builder turns the mysbx merged config
//! into the argv of THAT launcher binary (../krun-rs, packaged by
//! nix/krun-launcher.nix): lib.rs execs
//! `Command::new(bwrap).args(bwrap_argv_of_krun_argv)`, where the
//! inner argv is what this module produces — the same two-layer
//! convention as the nono backend (backends.md D1: bwrap carries the
//! host-side filesystem view, the confined child builds the VM).
//!
//! The argv is the STABLE TEXT FORM of the spec (the bead's words):
//! one flag per line under `--dry-run`, byte-comparable by the
//! golden tests, and — because the launcher's flags ARE the spec —
//! the dry run prints the very argv a real run execs. Sections, in
//! fixed order:
//!
//! 0. `--cpus N --ram MIB` — `krun_set_vm_config`. The defaults (2
//!    vCPU, 2048 MiB) match the spike's launcher; the config keys
//!    `cpus`/`memory` override them through the same podman-shaped
//!    value grammar `parse_krun_cpus`/`parse_krun_ram_mib` accept
//!    (the keys are backend-agnostic, config.md D23 — a value a VM
//!    cannot express is refused, never rounded, exactly as on
//!    podman-krun). A `--verbose` caller (mysbx forwards its own
//!    flag) adds `--verbose` right after, the launcher's timing and
//!    setup-log switch.
//! 1. `--rootfs DIR` — the Nix-built plain directory shared
//!    read-only over virtiofs as KRUN_FS_ROOT_TAG (D3: it bakes only
//!    the guest entry path — the static busybox, the guest init,
//!    shell symlinks and mountpoints; every toolchain resolves
//!    through the ro store share).
//! 2. `--init PATH` — the guest entry (bd myconfig-dak.5) baked into
//!    the rootfs; it receives the payload as its argv (`$1..`) and
//!    the shares' placement as `MYSBX_VM_SHARES` in the env.
//! 3. `--ro-share`/`--rw-share TAG@DEST=DIR` — one per virtiofs
//!    share. The ro store share (D3's default: the whole host
//!    /nix/store, the same visibility the bwrap tier grants) comes
//!    first, then the workspace, the approved git metadata
//!    directories (live runs, bd myconfig-2ww), the worktrees
//!    sibling (live runs, when it exists), every state-dir backing
//!    store, then every configured mount. The virtiofs SERVER
//!    enforces the ro
//!    flag; the guest kernel cannot remount it (spike probe 2).
//!    DEST is the GUEST path of the share mount — under
//!    `/tmp/mysbx-shares/` on the guest tmpfs, never below another
//!    virtiofs mount (spike finding 9: nesting returns EBUSY); the
//!    payload sees each share at its SANDBOX path through a bind
//!    mount the guest init places (section 5 of the init).
//! 4. `--env K=V` — the payload environment, in the exact order
//!    bwrap.rs/podman_gvisor.rs emit it (config layers, then
//!    infrastructure, then the forwarded host variables). The
//!    launcher passes an ALWAYS-explicit envp: envp=NULL would
//!    inherit the whole (bwrap-cleared) host environment (spike
//!    finding 3).
//! 5. `--chdir DIR` — the payload's working directory
//!    (`krun_set_workdir`): the repo root, where every other
//!    backend's `--chdir`/`--workdir` starts the payload too.
//! 6. `-- CMD [ARGS...]` — the payload, verbatim. The launcher
//!    rides it on the kernel cmdline behind ` -- `; /init.krun
//!    overwrites argv[0] with KRUN_INIT, so the guest entry sees
//!    the payload at `$1..` and `exec "\"$@\"`s it (spike finding 11).
//!
//! Exit codes (cli.md D8): a plain run EXECs bwrap → launcher →
//! VM, so the payload's own code propagates unchanged through every
//! link (live-proven: the spike's exit-42 probe). The links' OWN
//! codes are disjoint from mysbx's `70` by construction: bwrap
//! exits 125 on setup failure, the launcher exits 2 on a usage
//! error and 125 on a libkrun setup failure, and libkrun's implicit
//! init maps its own setup failures to 125 and the payload's exec
//! failure to 126/127 — the same values a payload may exit itself,
//! which is exactly the bwrap backend's property and needs no
//! remapping: mysbx exited before them, its own `70` never rides
//! the chain.
//!
//! Refusals, shaped like the podman ones (`Error` below): a config a
//! VM cannot enforce is refused, never accepted-and-ignored — the
//! same rule as every backend. The builder is pure (no canonicalization,
//! no existence checks — the merge already did them, config.md D8).

use crate::bwrap::{EgressChannel, Payload, Workspace};
use crate::config::Multiplexer;
use crate::merge::Merged;
use crate::podman_gvisor::{parse_krun_cpus, parse_krun_ram_mib};
use crate::repo::Repo;
use crate::session::Session;
use std::borrow::Cow;
use std::path::{Path, PathBuf};

pub type HostEnv = std::collections::BTreeMap<String, String>;

/// The guest-side root of every virtiofs share mount (backends.md
/// D3): the guest init mounts a tmpfs on /tmp (the ro root virtiofs
/// can take no mountpoints below it, and NESTING a second virtiofs
/// device under the root share returns EBUSY — spike finding 9),
/// then mounts every share's tag under this directory keyed by the
/// tag, and bind-mounts each sandbox path the payload sees from its
/// slot.
pub const GUEST_SHARE_ROOT: &str = "/tmp/mysbx-shares";

/// The sandbox-path sentinel of a LINKLESS share (bd myconfig-j23):
/// a share the init consumes directly at its staging slot — no
/// sandbox link is placed. The host nix db ride-along
/// (`nix-var`) is the first: the init copies the db onto the
/// scratch, the payload must not see /nix/var/nix as sandbox
/// layout.
pub const NOLINK_DEST: &str = "-";

/// The guest-side link target of the ro host store share: the share
/// is the `store` SLOT of the staged ro device (the rootfs's
/// `/nix/store` is a symlink to this path, so store paths resolve
/// unchanged once the init mounted the device). The store needs no
/// device of its own — grouping it with the other ro shares keeps
/// the device count at two, and `/nix/store` is ro exactly like
/// every other ro share.
pub const GUEST_STORE: &str = "/tmp/mysbx-shares/stage-ro/store";

/// The device tags of the two STAGED share devices (live finding,
/// first wrapped run): every krun_add_virtiofs3 tag is a full
/// virtiofs device, and libkrun's MMIO budget is 11 slots
/// (arch IRQ_BASE=5..IRQ_MAX=15) minus balloon, rng, the implicit
/// console and the implicit vsock — about 6 fs slots total. One
/// share per device cannot scale; instead the caller stages every
/// share's host dir inside ONE tree per access mode and shares the
/// whole tree as ONE device. The device count is constant, the
/// share count is not.
pub const STAGE_RO_TAG: &str = "stage-ro";
pub const STAGE_RW_TAG: &str = "stage-rw";

/// The device tag of the git trust's IN-MEMORY overlay files (bd
/// myconfig-dak.8) — libkrun's own NullFs the krun launcher
/// registers the trust texts on. Shared with the microvm-qemu
/// renderer (backends.md D9), which maps trust shares onto the RO
/// STAGING TREE instead (bd myconfig-govd: qemu has no in-memory
/// device, the launcher refuses `--krun-overlay`).
pub const TRUSTFS_TAG: &str = "trustfs";

/// The host-side root of the per-run staging trees (inside the
/// bwrap view, never shared into the guest as a sandbox path):
/// `<STAGE_ROOT>/<ro|rw>/<slot>` is the slot dir of one share, the
/// place bwrap binds the share's host dir at. The trees live in the
/// sidecar (`<sidecar>/krun-stage/<pid>/…`), the same per-run
/// lifecycle as the git trust files.
pub const STAGE_ROOT: &str = "/mysbx-krun-stage";

/// The staging slot of the workmux `<repo>__worktrees` sibling.
const WORKTREES_SLOT: &str = "worktrees";

/// The staging slot of an approved git metadata directory (bd
/// myconfig-2ww): the gitdir a repo-writable `.git` FILE points at
/// outside the root (a linked worktree, a submodule) — shared rw
/// at its host path in a LIVE run, exactly like bwrap/podman bind
/// it, because git needs it rw to update refs and the index. The
/// slot is a digest of the path (the mount rule), so the tag stays
/// a stable identity of the share across runs and never carries
/// whitespace or `;` (the MYSBX_VM_SHARES encoding is
/// `;`-separated).
pub fn git_dir_tag(path: &str) -> String {
    format!("g-{}", crate::repo::fnv1a10(path))
}

/// The approved git metadata directories a LIVE run shares into
/// the guest (bd myconfig-2ww): each `repo.git_dirs` entry first
/// passes the SAME approval/protected check bwrap runs
/// ([`crate::bwrap::check_git_dir`]) — a repo-writable pointer is
/// not a mount specification on this backend either — and the
/// survivors are the share list's implicit rw entries. A CLONE run
/// shares NONE: the clone carries its own `.git` DIRECTORY, so
/// there is nothing external to approve (workspace.md D3). Task mode
/// likewise shares none; it is bubblewrap-only and this arm is for
/// exhaustiveness.
fn checked_git_dirs(
    repo: &Repo,
    cfg: &Merged,
    workspace: &Workspace<'_>,
) -> Result<Vec<PathBuf>, Error> {
    if !matches!(workspace, Workspace::Live | Workspace::Once { .. }) {
        return Ok(Vec::new());
    }
    for git_dir in &repo.git_dirs {
        crate::bwrap::check_git_dir(git_dir, &cfg.git_dirs, false).map_err(krun_git_dir_error)?;
    }
    Ok(repo.git_dirs.clone())
}

/// The bwrap refusal of an unapprovable/protected gitdir, mapped
/// onto this backend's `Error`: the krun arms cannot carry
/// `bwrap::Error` through their own `Display` (the report prints
/// the backend's own error verbatim), so the text moves 1:1 — the
/// refusal, its reason and its remedy stay identical to the
/// bwrap/podman ones.
fn krun_git_dir_error(e: crate::bwrap::Error) -> Error {
    Error::GitDirRefused {
        message: e.to_string(),
    }
}

/// The manifest's slot inside the ro stage tree (krun-rootfs.nix's
/// guest init reads it at GUEST_STAGE_RO/manifest; the launcher
/// writes the records there — the cmdline-budget finding).
pub const MANIFEST_SLOT: &str = "manifest";

/// The scratch disk's fixed LAUNCHER-VIEW path (bd myconfig-dak.7):
/// lib.rs creates the per-run sparse file under
/// `<sidecar>/scratch/` and bwrap binds it HERE; the launcher's
/// --scratch takes this path and krun_add_disk2 attaches the file
/// behind it. A launcher-view constant, like STAGE_ROOT — the
/// guest sees only the virtio-blk device, never this path.
pub const SCRATCH_IMG: &str = "/mysbx-krun-scratch.img";

/// The guest-side mount of the ro staging device. All ro shares'
/// sandbox paths link at `<GUEST_STAGE_RO>/<slot>`.
pub const GUEST_STAGE_RO: &str = "/tmp/mysbx-shares/stage-ro";

/// The guest-side mount of the rw staging device.
pub const GUEST_STAGE_RW: &str = "/tmp/mysbx-shares/stage-rw";

/// The default vCPU count of a run (the spike's launcher default;
/// `cpus` in the config overrides it).
pub const DEFAULT_CPUS: u32 = 2;

/// The default RAM of a run, in MiB (the spike's launcher default;
/// `memory` in the config overrides it).
pub const DEFAULT_RAM_MIB: u32 = 2048;

/// Everything lib.rs hands the builder besides the merged config —
/// the pins and resolved layout a run carries (the same shape as
/// bwrap::Params/podman_gvisor::Params).
pub struct Params<'a> {
    /// The rootfs derivation's store path (nix/krun-spike-rootfs.nix's
    /// successor, the baked guest init of bd myconfig-dak.5 inside):
    /// a PLAIN DIRECTORY, shared read-only as KRUN_FS_ROOT_TAG.
    pub rootfs: &'a str,
    /// The payload shell — a store path, resolved through the ro
    /// store share once the guest init has mounted it (D3: nothing
    /// is baked for the payload).
    pub shell: &'a str,
    /// The dev-tool closure on PATH (the same MYSBX_TOOLS_PATH pin
    /// the bwrap backend carries): a host store path, visible
    /// inside the guest through the ro store share.
    pub tools_path: &'a str,
    /// The CA bundle pin (MYSBX_CA_BUNDLE): a host store path whose
    /// `SSL_CERT_FILE`/`GIT_SSL_CAINFO`/`NIX_SSL_CERT_FILE` entries
    /// are infrastructure — set after the config layers, so no
    /// layer can repoint the trust anchors. `None` for an unwrapped
    /// build sets none (the same contract as bwrap::Params).
    pub ca_bundle: Option<&'a str>,
    /// The multiplexer entry, a store path — `None` refuses a config
    /// that selects a session multiplexer, exactly as on the other
    /// backends (`Error::MultiplexerUnavailable`).
    pub mux_entry: Option<&'a str>,
    /// The resolved agent of the interactive session (config.md D32,
    /// bd myconfig-fv4h) — `None` when no agent was selected or the
    /// payload is a command; `Some` emits the `MYSBX_AGENT_*`
    /// segment in `sandbox_env`, the bwrap backend's contract.
    pub agent: Option<&'a crate::bwrap::Agent>,
    /// The live/clone workspace of the run (the repo itself, or the
    /// session clone bound at the repo's own path).
    pub workspace: Workspace<'a>,
    /// The `memory`/`cpus` limits, already env-pin-overridden by
    /// lib.rs (config.md D23): podman-shaped values, parsed with the
    /// SAME grammar the podman-krun annotations use — a value the VM
    /// cannot express is refused, never rounded.
    pub memory: Option<Cow<'a, str>>,
    pub cpus: Option<Cow<'a, str>>,
    /// The guest-root git trust (bd myconfig-zj2's krun twin, bd
    /// myconfig-dak.5): the payload runs as GUEST ROOT over
    /// virtiofs files that keep their host uid, so every ordinary
    /// git command dies with `dubious ownership` without it.
    /// `Some` adds two in-memory overlay files on the root device —
    /// the per-run global config at `/etc/mysbx/gitconfig`
    /// (`GIT_CONFIG_GLOBAL`) and the libgit2 system config at
    /// `/etc/gitconfig` (bd myconfig-jn0) — and sets
    /// `GIT_CONFIG_GLOBAL` last, after every config `[env]`.
    /// `None` (a `--dry-run`, an unwrapped build) trusts nothing.
    pub git_trust: Option<&'a GitTrust>,
    /// The per-run nix scratch disk (bd myconfig-dak.7, backends.md
    /// D7): the LAUNCHER-VIEW path of the host-side sparse raw file
    /// (lib.rs creates it under `<sidecar>/scratch/` and bwrap
    /// binds it at [`SCRATCH_IMG`] — the same fixed-guest-path
    /// shape as the git trust files). `None` attaches no disk: the
    /// run keeps the plain ro store share, no silent RAM fallback.
    pub scratch: Option<&'a str>,
    /// The guest-own nix store disk (docs/design/guest-store.md): the
    /// STORE-VIEW path of the erofs image the Nix wrapper baked from
    /// the tools closure (lib.rs reads it from the
    /// `MYSBX_VM_STORE_DISK` pin — a store path, so the launcher's
    /// bwrap wrap already sees it ro, no extra bind). PRESENCE IS THE
    /// MODE: the run attaches the disk as a second read-only
    /// virtio-blk device and carries NO host store share — the
    /// whole spec follows it (`krun_shares` drops the store slot,
    /// the nix-var ride-along, and the init mounts the image at /nix).
    /// `None` is the `store = "host"` run, byte-identical to the
    /// pre-key argv.
    pub store_disk: Option<&'a str>,
    /// Whether the caller passed `--verbose` (cli.md D10): the argv
    /// forwards it to the launcher, which then logs its phase
    /// timings and setup detail (the dlopen'd lib, the manifest,
    /// the fd limits), escalates libkrun's log to info, and arms
    /// the guest init's timed step trace so the boot gap is
    /// narrated guest-side.
    pub verbose: bool,
    /// Whether THIS run is (the inner of) a detached run
    /// (docs/design/detach.md B7): the guest environment then carries
    /// `MYSBX_DETACHABLE=1`, set after `[env]`/`TMUX_TMPDIR` in
    /// `sandbox_env` — the krun spelling of
    /// bwrap::Params::detachable. Foreground runs pass `false` and
    /// their argv stays byte-identical.
    pub detachable: bool,
    /// The `network = "proxy-only"` channel, MICROVM-QEMU ONLY (bd
    /// myconfig-krab — n8kv.2 C4): `Some` carries the per-run
    /// broker's socket directory/name/port and the HOST relay binary
    /// into the spec, which the qemu renderer maps to SLiRP's
    /// `restrict=on` + a `guestfwd` of the model port onto the
    /// broker socket. The krun and microvm-ch builders never set
    /// it: krun's TSI cannot express the profile, and CH's passt
    /// lift is its own bead (C2) — `spec_of` refuses a brokered
    /// profile without this field ([`Error::ProxyOnlyRefused`])
    /// and a channel without the profile
    /// ([`Error::EgressChannelWithoutProfile`]), so the pair is
    /// total on both sides. The socket PATH is host-side: qemu's
    /// libslirp spawns the relay with the guestfwd connection on
    /// stdio INSIDE the launcher's bwrap view, where lib.rs binds
    /// the broker directory read-only.
    pub egress: Option<&'a EgressChannel<'a>>,
    /// C7b: credential-free `.npmrc` to share into the guest (n8kv
    /// idea 13, bd myconfig-f23e): the wrapper-GENERATED file
    /// (registry URL only — the host's `.npmrc` is on the
    /// credential denylist and never read), staged ro under the
    /// `npmrc` slot and placed at `$HOME/.npmrc` by the guest
    /// init's share loop. `None` means no npmrc is shared.
    pub npmrc: Option<&'a str>,
    /// The major version of the nodejs the tools closure carries
    /// (the same WRAPPER-SIDE pin as bwrap's, C7b): gates the
    /// `NODE_USE_ENV_PROXY` injection in the guest env.
    pub node_major: Option<u32>,
}

impl<'a> Params<'a> {
    /// The run's store mode, from the one field that decides it
    /// (docs/design/guest-store.md): a pinned store disk IS the
    /// baked mode — the launcher-side spelling of the config-side
    /// [`crate::config::Store::is_baked`]; the two doc comments
    /// stay in sync. Every gate that switches on the mode — the
    /// whole-store share, the nix-var db ride-along, the cover
    /// check's exempt slot — reads THIS accessor, never the field,
    /// so a future gate cannot miss half the mode.
    pub fn baked(&self) -> bool {
        self.store_disk.is_some()
    }
}

/// The two trust TEXTS of a run's git trust (bd myconfig-dak.8):
/// the global config (`git_trust_text`'s exact-path entries plus the
/// in-sandbox user-config includes) and the libgit2 system config
/// (`libgit2_trust_text`'s exact entries plus the git-CLI walk
/// forms, bd myconfig-gvk). Registered as IN-MEMORY overlay files
/// on the root device (`krun_fs_add_overlay_file`) — no host file,
/// no sidecar dir, no stage slot, no init placement; the launcher
/// owns the bytes for the VM's whole lifetime.
pub struct GitTrust {
    pub global_text: String,
    pub system_text: String,
}

/// What the direct-krun builder refuses — each a configuration a
/// microVM cannot enforce or express, never accepted-and-ignored.
#[derive(Debug, PartialEq)]
pub enum Error {
    /// The config selects a session multiplexer but no entry is
    /// baked for the guest (the same refusal as bwrap/podman: absent
    /// infrastructure is a loud failure, never a plain-shell
    /// fallback).
    MultiplexerUnavailable { multiplexer: Multiplexer },
    /// A brokered network profile (`network = "proxy-only"`, D20, or
    /// `network = "public"`, bd myconfig-fvi) is refused on the VM
    /// backends: their net device (libkrun TSI, SLiRP, passt's
    /// vhost-user) always has a gateway route, so the profile is
    /// not enforceable here (bd myconfig-6di.3, mo3.2.6); the run is
    /// refused, never weakened to a shared network. The
    /// microvm-qemu twin lifts it for the SLiRP `restrict=on` +
    /// `guestfwd` channel (bd myconfig-krab): this error then means
    /// the channel was absent — a pin failure, still fail-closed.
    ProxyOnlyRefused,
    /// An egress channel on a run whose merged network is NOT a
    /// brokered profile (bd myconfig-krab): the qemu renderer maps
    /// the channel to `--network restricted`, so the pair only
    /// makes sense together — a channel without the profile would
    /// render a restricted net for a shared run.
    EgressChannelWithoutProfile,
    /// A `pids-limit` a whole-VM run cannot express: the VM is the
    /// boundary, no pids controller is wired for it — the same
    /// refusal as the podman-krun variant (backends.md D2).
    PidsLimit { pids: u32 },
    /// The writable-grant hygiene keys (`masked`/`protected`/
    /// `deny-paths`, config.md D37) on a virtiofs VM backend: the
    /// shares cannot express subtree masking, so the narrowing
    /// would be silently unenforced — refused, the D34 rule. The
    /// pipeline's step-4-ter gate refuses first with the richer
    /// message; this variant is the builders' fail-closed twin.
    GrantHygieneRefused,
    /// A `cpus`/`memory` value the VM cannot express (fractional
    /// vCPUs, sub-128-MiB memory) — reused from the podman-krun
    /// parser, whose variants carry the raw value and the expected
    /// shape.
    KrunLimit {
        key: &'static str,
        raw: String,
        why: &'static str,
    },
    /// A configured mount's `dest` (or same-path source) the guest
    /// cannot place: a single-component absolute path (`/data`) —
    /// its link would have to sit on the READ-ONLY root virtiofs
    /// (no new entries, EROFS) and no second virtiofs device may
    /// nest below the root share (EBUSY, spike finding 9). Paths
    /// with a parent get a tmpfs at their first component; paths
    /// at the root itself are refused, never silently mis-placed.
    RootLevelDest { dest: String },
    /// A mount's `dest` collides with the fixed sandbox paths the
    /// rootfs bakes links for (config.md D14/D15): /nix/store and
    /// /mysbx-home are the store share's and the tmpfs home's
    /// contract paths — a share may live UNDER the home
    /// (`/mysbx-home/.cache`, the state-dirs model) but never
    /// replace one of the two roots.
    ProtectedDest { dest: String },
    /// A configured mount's dest sits below a first path component
    /// the rootfs bakes no mountpoint for: the init can only place a
    /// share by mounting a tmpfs OVER the first component (the ro
    /// root cannot grow the mountpoint at run time), so an unbaked
    /// root is a build-time refusal, never a run-time ENOENT.
    UnknownShareRoot { dest: String, root: String },

    /// A configured mount's dest sits below /nix: the init's only
    /// placement for it is a tmpfs OVER /nix, which hides the baked
    /// /nix/store link and every store-backed payload with it. The
    /// store share IS the /nix surface (dak.7's scratch store will
    /// need a deliberate placement of its own, not this hole).
    NixShareRoot { dest: String },
    /// A configured mount's dest is at or above an implicit share
    /// (the workspace, a git metadata directory or a `state-dirs`
    /// entry): the same refusal as
    /// bwrap/podman (`HiddenMount`) — implicit shares are placed
    /// first, so the mount would cover them.
    HiddenMount { dest: String, hidden: String },
    /// A git metadata directory a repo-writable `.git` FILE points
    /// at cannot be shared: not approved by a trusted layer, or
    /// related to a protected sandbox path (bd myconfig-2ww). The
    /// text is the bwrap refusal verbatim — same reason, same
    /// remedy as on the bind backends.
    GitDirRefused { message: String },
    /// A configured mount's dest is at, below or above the guest-native
    /// multiplexer socket directory (docs/design/config.md D17,
    /// [`crate::podman_gvisor::KRUN_MUX_SOCKET_DIR`]): the socket must
    /// stay on the guest's own `/dev/shm` tmpfs, because a socket on
    /// virtiofs is a dead inode to the guest (backends.md D2) and tmux
    /// refuses a dir it does not own. This refusal comes BEFORE the
    /// first-component placement rule ([`Error::UnknownShareRoot`]): the
    /// specific hazard is the diagnosis, not "move it below a baked
    /// root" — moving it would hand the payload a socket it cannot use.
    KrunMuxSocketDest { dest: String },
}

impl Error {
    /// The hint ID of one krun argv-builder refusal (PR-119 round-2
    /// F): the same rule as the podman twin — the variants with
    /// their own registry row get it, everything else stays the
    /// `mount-invalid` class the call sites always printed.
    pub fn hint(&self) -> &'static str {
        match self {
            Error::MultiplexerUnavailable { .. } => crate::hints::MULTIPLEXER_UNAVAILABLE,
            _ => crate::hints::MOUNT_INVALID,
        }
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Error::MultiplexerUnavailable { multiplexer } => write!(
                f,
                "the configuration selects multiplexer `{multiplexer}` but no entry is baked for the krun guest (MYSBX_MUX_ENTRY_{multiplexer:?} unset)"
            ),
            Error::ProxyOnlyRefused => write!(
                f,
                "a brokered network profile is not enforceable on a VM backend: its net \
                 device (libkrun TSI, SLiRP, passt's vhost-user) always has a gateway \
                 route (docs/design/config.md D20, bd myconfig-6di.3, myconfig-fvi); \
                 the run is refused, never weakened to a shared network"
            ),
            Error::EgressChannelWithoutProfile => write!(
                f,
                "an egress channel without a brokered network profile is a contradiction: \
                 the restricted netdev renders only for `proxy-only` (bd myconfig-krab)"
            ),
            Error::PidsLimit { pids } => write!(
                f,
                "pids-limit = {pids} cannot be enforced: a krun run is a whole microVM, no pids controller is wired for it"
            ),
            Error::GrantHygieneRefused => write!(
                f,
                "masked/protected/deny-paths cannot be enforced: a virtiofs share \
                 cannot express subtree masking (docs/design/config.md D37) — the \
                 run is refused, never silently unenforced"
            ),
            Error::KrunLimit { key, raw, why } => {
                write!(f, "{key} = `{raw}` is not {why}")
            }
            Error::RootLevelDest { dest } => write!(
                f,
                "the mount dest `{dest}` sits at the guest root, where the krun backend cannot place a share (the ro root virtiofs takes no new entries and no second virtiofs device may nest below it) — move it below a parent path"
            ),
            Error::ProtectedDest { dest } => write!(
                f,
                "the mount dest `{dest}` collides with a fixed sandbox path (/nix/store, /mysbx-home) — a share may live below the home, never replace one of its roots"
            ),
            Error::NixShareRoot { dest } => write!(
                f,
                "the mount dest `{dest}` sits below /nix, whose only surface is the store share — placing anything else there would mount a tmpfs over /nix and hide the baked /nix/store link, breaking every store-backed payload"
            ),
            Error::HiddenMount { dest, hidden } => write!(
                f,
                "mount {dest} would hide {hidden} — implicit binds are not configuration and always come first, so a dest may not cover them"
            ),
            Error::GitDirRefused { message } => f.write_str(message),
            Error::KrunMuxSocketDest { dest } => write!(
                f,
                "the mount dest `{dest}` is at, below or above the multiplexer socket directory {} — the socket has to stay on the guest's own /dev/shm tmpfs (a virtiofs file is a dead inode to the guest, and tmux refuses a socket dir it does not own), so no share may land there",
                crate::podman_gvisor::KRUN_MUX_SOCKET_DIR
            ),
            Error::UnknownShareRoot { dest, root } => write!(
                f,
                "the mount dest `{dest}` sits below `{root}/`, a first path component the guest rootfs bakes no mountpoint for (the init mounts a tmpfs over it to place the share; the read-only root cannot grow one at run time) — move it below one of the baked roots: {}",
                BAKED_SHARE_ROOTS.join(", ")
            ),
        }
    }
}

/// The fixed sandbox paths the rootfs bakes links for — a share's
/// path may live BELOW the home but never replace one of the roots.
const BAKED_LINK_PATHS: [&str; 2] = ["/nix/store", "/mysbx-home"];

/// The first path components the rootfs bakes MOUNTPOINT dirs for
/// (nix/krun-rootfs.nix's baked list — the same names): the init
/// places a share below one of them by mounting a tmpfs over the
/// component, which needs the mountpoint to exist on the ro root.
/// A dest below anything else is refused (`UnknownShareRoot`):
/// never a run-time ENOENT the init cannot diagnose. `/etc` carries
/// the git trust; `/home` the live repo; the rest are the common
/// mount targets of the config layers.
const BAKED_SHARE_ROOTS: [&str; 7] = ["/etc", "/home", "/srv", "/mnt", "/media", "/opt", "/data"];

/// The sandbox path of the git trust's global config — the same
/// container path the podman variant binds (`GIT_CONFIG_GLOBAL`, bd
/// myconfig-zj2), reached here as an ro virtiofs share.
const GIT_TRUST_GLOBAL_DEST: &str = "/etc/mysbx/gitconfig";
/// The sandbox path of the libgit2 system config — git's own system
/// scope, which libgit2 reads INSTEAD of `GIT_CONFIG_GLOBAL` (bd
/// myconfig-jn0).
const GIT_TRUST_SYSTEM_DEST: &str = "/etc/gitconfig";

/// Whether the guest can place a share at `sandbox_path`, as a plain
/// predicate — the same rule [`check_share_dest`] enforces, exposed so
/// callers that CHOOSE a path (the test harness picks a fixture root)
/// ask the backend instead of re-deriving the table. The roots the
/// guest can place under are the baked ones plus `/tmp` and
/// `/mysbx-home`, whose surfaces are already tmpfs (see
/// [`check_share_root`]); `None` means "below no placeable root".
pub fn placeable_share_root(sandbox_path: &str) -> Option<&'static str> {
    let path = std::path::Path::new(sandbox_path);
    let first = path
        .strip_prefix("/")
        .ok()?
        .components()
        .next()?
        .as_os_str()
        .to_str()?;
    let literal = format!("/{first}");
    if literal == "/nix" {
        return None;
    }
    SHARE_ROOTS.iter().copied().find(|root| *root == literal)
}

/// Every first path component the guest can place a share under:
///
/// - `/tmp` and `/mysbx-home`, whose surfaces are already tmpfs, so the
///   init needs no baked mountpoint there (`/tmp` is the base table's own
///   tmpfs, `/mysbx-home` the baked link to `/tmp/mysbx-home`),
/// - plus the roots the rootfs bakes a mountpoint for
///   ([`BAKED_SHARE_ROOTS`]) — the init mounts a tmpfs OVER the first
///   component, which needs that mountpoint on the ro root.
///
/// The test below pins that this list covers the baked table exactly, so
/// the predicate, the refusal and the rootfs cannot drift apart.
pub const SHARE_ROOTS: [&str; 9] = [
    "/tmp",
    "/mysbx-home",
    "/etc",
    "/home",
    "/srv",
    "/mnt",
    "/media",
    "/opt",
    "/data",
];

/// Whether the guest can place a share at `sandbox_path`: it must
/// have a parent (the link lives on the parent's surface — the
/// tmpfs the init mounts at the first component), it must not
/// collide with the baked links, and its FIRST component must be a
/// root the rootfs bakes a mountpoint for (the init's tmpfs-over-
/// first-component needs the mountpoint on the ro root). The
/// WORKSPACE share runs only the first-component half (the repo
/// path is config-independent: the merge refused a repo at a baked
/// path long ago, and a repo below /tmp is placeable — the guest's
/// /tmp is its own tmpfs); the full check is for CONFIGURED mounts,
/// whose dests are free-form.
fn check_share_dest(sandbox_path: &str) -> Result<(), Error> {
    let path = std::path::Path::new(sandbox_path);
    // The multiplexer socket's hazard is the SPECIFIC one (D17): a share
    // over it hands the payload a dead socket, and the general
    // first-component refusal below would only say "move it below a
    // baked root". Same rule — and same message — as the podman
    // backends' `check_mux_socket`, applied here for every krun run so
    // the diagnosis does not depend on which backend spelling built the
    // argv, nor on whether a multiplexer was selected.
    let normalized = crate::bwrap::normalize(sandbox_path);
    let socket_dir = std::path::Path::new(crate::podman_gvisor::KRUN_MUX_SOCKET_DIR);
    if normalized.starts_with(socket_dir)
        || (socket_dir.starts_with(&normalized) && normalized != std::path::Path::new("/"))
    {
        return Err(Error::KrunMuxSocketDest {
            dest: sandbox_path.to_owned(),
        });
    }
    let parent = path.parent().and_then(|p| p.to_str()).unwrap_or("");
    if parent.is_empty() || parent == "/" {
        return Err(Error::RootLevelDest {
            dest: sandbox_path.to_owned(),
        });
    }
    for baked in BAKED_LINK_PATHS {
        if sandbox_path == baked {
            return Err(Error::ProtectedDest {
                dest: sandbox_path.to_owned(),
            });
        }
    }
    check_share_root(sandbox_path)
}

/// The first-component half of [`check_share_dest`] — the one the
/// workspace share runs too: the init places EVERY non-baked share
/// by mounting a tmpfs over its first component, so a repo below an
/// unbaked root is as unplaceable as a configured mount dest.
fn check_share_root(sandbox_path: &str) -> Result<(), Error> {
    let path = std::path::Path::new(sandbox_path);
    // Paths below /tmp and the home need no first-component
    // mountpoint (their surfaces are already tmpfs).
    if let (Some(_), Some(first)) = (
        path.strip_prefix("/").ok(),
        path.strip_prefix("/")
            .ok()
            .and_then(|p| p.components().next())
            .and_then(|c| c.as_os_str().to_str())
            .map(|c| format!("/{c}")),
    ) {
        if first == "/nix" {
            // The store share's slot is the /nix surface; a tmpfs
            // at /nix (the generic placement) would hide the baked
            // /nix/store link — a refusal, not a silent kill of
            // every store-backed payload (review finding).
            return Err(Error::NixShareRoot {
                dest: sandbox_path.to_owned(),
            });
        }
        if !SHARE_ROOTS.contains(&first.as_str()) {
            return Err(Error::UnknownShareRoot {
                dest: sandbox_path.to_owned(),
                root: first,
            });
        }
    }
    Ok(())
}

/// The built spec — sections in fixed order (the module docs), the
/// argv of the launcher binary plus the shares' guest placement
/// (which rides as `MYSBX_VM_SHARES` in the env, section 4).
/// Shared with the microvm-qemu backend (backends.md D9: the same
/// spec, a different renderer).
/// The channel's render-side record (Spec::egress): the broker
/// socket path (launcher-view — lib.rs ro-binds the broker dir at
/// its own path) and the model port. Shared by both lifted VM
/// twins' renderers.
pub(crate) struct EgressSpec {
    pub(crate) socket: String,
    pub(crate) port: u16,
}

pub(crate) struct Spec {
    pub(crate) cpus: u32,
    pub(crate) ram_mib: u32,
    pub(crate) rootfs: String,
    pub(crate) init: String,
    pub(crate) shares: Vec<Share>,
    pub(crate) env: Vec<(String, String)>,
    /// The payload's working directory (bwrap's `--chdir`
    /// equivalent): the workspace path the shares already placed —
    /// the repo root, where every other backend's payload starts.
    /// The launcher maps it onto `krun_set_workdir`.
    pub(crate) workdir: String,
    pub(crate) payload: Vec<String>,
    /// The merged config's `network` (bd myconfig-dak.6, backends.md
    /// D6): `true` keeps libkrun's implicit vsock (the TSI proxy
    /// dials from the launcher's netns), `false` disables it — no
    /// socket path to the host at all.
    pub(crate) network: bool,
    /// The proxy-only channel's transport record (bd myconfig-krab
    /// C4 / bd myconfig-ild7 C3): the broker socket PATH as the
    /// launcher's bwrap view sees it and the model PORT. `Some`
    /// renders `--network restricted` + the pair — the qemu twin
    /// maps it to SLiRP restrict=on + guestfwd, the krun twin to
    /// the explicit egress vsock. `None` is every non-brokered
    /// run; a brokered profile never reaches here with `None`
    /// (spec_of's ProxyOnlyRefused gate).
    pub(crate) egress: Option<EgressSpec>,
    /// The scratch disk's launcher-view path (bd myconfig-dak.7):
    /// the launcher attaches the file with krun_add_disk2 and
    /// announces the disk in the manifest env so the init finds it.
    pub(crate) scratch: Option<String>,
    /// The guest-own store disk's path (docs/design/guest-store.md):
    /// the launcher attaches the erofs image READ-ONLY
    /// (`krun_add_disk2` with the read-only feature, a second
    /// virtio-blk device) and announces it (`MYSBX_VM_STORE_DISK=1`)
    /// so the init mounts it at /nix. `None` is a host-store run.
    pub(crate) store_disk: Option<String>,
    /// The in-memory overlay files (bd myconfig-dak.8): (guest path,
    /// octal file mode, b64 content) triples the launcher registers
    /// on the ROOT device. The git trust is the first consumer — no
    /// sidecar file, no stage slot, no init placement.
    pub(crate) overlays: Vec<(String, u32, String)>,
    /// Whether the caller passed `--verbose`: forwarded to the
    /// launcher for its phase timings, setup logs and the guest
    /// init's step trace.
    pub(crate) verbose: bool,
}

/// The staging-tree BINDS of a run's shares — one `(host_dir,
/// mode, slot)` triple per share (backends.md D3's chain: the
/// caller creates `<stage>/<ro|rw>/<slot>` and bwrap binds the
/// host dir into it, the staging tree then being the ONE virtiofs
/// device per access mode; the slot budget — see STAGE_RO_TAG).
/// The store share rides in the ro tree like every other ro share:
/// the wrap's own --ro-bind /nix/store (the launcher's runtime)
/// already grants the visibility, this bind only adds the slot.
pub fn stage_binds(
    cfg: &Merged,
    repo: &Repo,
    params: &Params<'_>,
) -> Result<Vec<(String, bool, String)>, Error> {
    let mut binds: Vec<(String, bool, String)> = Vec::new();
    // The store share's slot: a ro bind of /nix/store into the ro
    // tree — the same source the wrap's own --ro-bind /nix/store
    // serves, so this adds no new visibility, only the slot view.
    // SKIPPED in a baked-store run (docs/design/guest-store.md):
    // the disk replaces the share, and the slot would bind a
    // host store the run must not see.
    if !params.baked() {
        binds.push(("/nix/store".to_owned(), true, "store".to_owned()));
    }
    let workspace_dir = match &params.workspace {
        Workspace::Live | Workspace::Once { .. } | Workspace::Task { .. } => repo.root.clone(),
        Workspace::Clone { clone, .. } => clone.to_path_buf(),
    };
    binds.push((
        workspace_dir.to_string_lossy().into_owned(),
        false,
        "workspace".to_owned(),
    ));
    // The approved git metadata directories (bd myconfig-2ww): the
    // gitdir a repo-writable `.git` FILE points at — staged rw like
    // bwrap/podman bind it, so the pointer resolves inside the
    // guest. Checked (approval/protected) once here and once in
    // `krun_shares`; the two must stay in lockstep (the share's
    // backing path names this slot).
    for git_dir in checked_git_dirs(repo, cfg, &params.workspace)? {
        binds.push((
            git_dir.to_string_lossy().into_owned(),
            false,
            git_dir_tag(&git_dir.to_string_lossy()),
        ));
    }
    // The worktrees slot's HOST source: the host sibling in a live run,
    // the session's own worktrees directory in a clone run (its
    // sandbox path is the `<repo>__worktrees` sibling either way),
    // the TEMP ROOT's directory in an once run (same sandbox path,
    // cli.md D22).
    let worktrees_source: Option<&Path> = match &params.workspace {
        Workspace::Live => repo.worktrees.as_deref(),
        Workspace::Once { worktrees } | Workspace::Clone { worktrees, .. } => Some(worktrees),
        Workspace::Task { .. } => None,
    };
    if let Some(worktrees) = worktrees_source {
        binds.push((
            worktrees.to_string_lossy().into_owned(),
            false,
            WORKTREES_SLOT.to_owned(),
        ));
    }
    for mount in &cfg.mounts {
        let sandbox_path = mount.dest.clone().unwrap_or_else(|| mount.path.clone());
        // The forced-ro downgrade of a clone run (workspace.md D4):
        // every `[[mounts]]` entry — rw ones included — lands in the
        // ro staging tree, because the session clone is the only
        // writable bind of a clone run.
        let read_only = matches!(mount.mode, crate::config::Mode::Ro)
            || matches!(params.workspace, Workspace::Clone { .. });
        binds.push((
            mount.path.clone(),
            read_only,
            format!("m-{}", crate::repo::fnv1a10(&sandbox_path)),
        ));
    }
    if !matches!(params.workspace, Workspace::Clone { .. }) {
        for entry in cfg.effective_state_dirs() {
            binds.push((
                repo.sidecar
                    .join("state")
                    .join(&entry)
                    .to_string_lossy()
                    .into_owned(),
                false,
                state_tag(&entry),
            ));
        }
    }
    // The host nix db ride-along (bd myconfig-j23): a LINKLESS ro
    // slot — the init copies the database onto the scratch before
    // the payload execs, so the guest's single-user nix registers
    // the shared store's paths as valid and never re-adds (the live
    // fchmodat2 crash: deleting a lower-layer path through the
    // overlay). Gated on the SAME two conditions as the story
    // itself: the network (the bwrap tier binds /nix/var/nix only
    // when shared — review-2 item 3's daemon-socket reasoning) and
    // the scratch (the db copy needs a writable surface; without
    // one there is no guest nix state at all). A baked-store run
    // needs no host db either: the image carries its own REGISTERED
    // db (the includeNixDB recipe), one that cannot diverge from
    // its store — the mxu reconcile never runs there.
    if cfg.network.is_shared() && params.scratch.is_some() && !params.baked() {
        binds.push(("/nix/var/nix".to_owned(), true, "nix-var".to_owned()));
    }
    // C7b: the credential-free `.npmrc` (n8kv idea 13, bd
    // myconfig-f23e) — staged ro under the `npmrc` slot, in
    // lockstep with the `krun_shares` entry (the two lists must
    // stay in lockstep: the init bind-mounts the share's sandbox
    // path from THIS slot's staging dir). The wrapper-GENERATED
    // store path — never the host's `~/.npmrc` (credential
    // denylist).
    if let Some(npmrc) = params.npmrc {
        binds.push((npmrc.to_owned(), true, "npmrc".to_owned()));
    }
    Ok(binds)
}

/// The run's shares — the exact list [`krun_argv`] renders (store,
/// workspace, worktrees sibling, state dirs, mounts, the two trust
/// files). Extracted so
/// the trust computation can map a SANDBOX path to its BACKING path
/// without re-deriving the layout (bd myconfig-n4b).
fn krun_shares(cfg: &Merged, repo: &Repo, params: &Params<'_>) -> Result<Vec<Share>, Error> {
    // The ro host store share (backends.md D3's default) — DROPPED
    // in a baked-store run (docs/design/guest-store.md): the erofs
    // disk replaces it, and no host store path may enter the guest.
    // The device count drops from 3 to 2 with it (the rootfs's
    // baked /nix/store link targeted the share's mount; the baked
    // disk hides the link entirely, its /nix/store is real).
    let mut shares: Vec<Share> = Vec::new();
    if !params.baked() {
        shares.push(Share {
            slot: "store".to_owned(),
            sandbox_path: "/nix/store".to_owned(),
            read_only: true,
        });
    }
    // The workspace share runs the first-component half of the dest
    // check too: the init places the SANDBOX path (the repo's own
    // path — the clone remap binds the clone there), so a repo
    // below an unbaked root is a refusal, never a run-time ENOENT.
    // The other halves (parent, baked links) are the merge's own
    // old guarantees.
    check_share_root(&repo.root.to_string_lossy())?;
    shares.push(Share {
        slot: "workspace".to_owned(),
        sandbox_path: repo.root.to_string_lossy().into_owned(),
        read_only: false,
    });
    // The approved git metadata directories (bd myconfig-2ww): the
    // gitdir a repo-writable `.git` FILE points at outside the root
    // — an implicit rw share at its host path, the SAME rule as the
    // bwrap/podman bind (git needs the dir rw for refs and index;
    // the init's trust files already name these paths, so the
    // guest-side git ownership check passes too). Approval and
    // protected-path checks run per entry — the same refusals, the
    // same remedies as on the bind backends. Before the worktrees
    // sibling, like bwrap's bind order.
    for git_dir in checked_git_dirs(repo, cfg, &params.workspace)? {
        let sandbox_path = git_dir.to_string_lossy().into_owned();
        check_share_root(&sandbox_path)?;
        shares.push(Share {
            slot: git_dir_tag(&sandbox_path),
            sandbox_path: sandbox_path.clone(),
            read_only: false,
        });
    }
    // The worktrees slot, rw, at the `<repo>__worktrees` path — the
    // same rule as the bwrap/podman binds: in a LIVE run the host's
    // sibling (present when the run created it, config.md D13), in a
    // CLONE run the session's own worktrees directory bound there
    // (workspace.md D3), in an ONCE run the TEMP ROOT's directory
    // (cli.md D22, same dest).
    let worktrees_source: Option<&Path> = match &params.workspace {
        Workspace::Live => repo.worktrees.as_deref(),
        Workspace::Once { worktrees } | Workspace::Clone { worktrees, .. } => Some(worktrees),
        Workspace::Task { .. } => None,
    };
    if let Some(worktrees) = worktrees_source {
        let sandbox_path = match &params.workspace {
            Workspace::Live => worktrees.to_string_lossy().into_owned(),
            Workspace::Once { .. } | Workspace::Clone { .. } => Session::worktrees_dest(repo)
                .unwrap_or_else(|| repo.root.clone())
                .to_string_lossy()
                .into_owned(),
            Workspace::Task { .. } => unreachable!("task is bubblewrap-only"),
        };
        check_share_root(&sandbox_path)?;
        shares.push(Share {
            slot: WORKTREES_SLOT.to_owned(),
            sandbox_path,
            read_only: false,
        });
    }
    // The implicit shares (workspace and worktrees above, state dirs here) come
    // before every configured mount, like bwrap's bind order: the init
    // places the shares in this order, so a mount below a state dir
    // lands on top of it, and a mount at or above one is refused.
    if !matches!(params.workspace, Workspace::Clone { .. }) {
        for entry in cfg.effective_state_dirs() {
            shares.push(Share {
                slot: state_tag(&entry),
                sandbox_path: format!("/mysbx-home/{entry}"),
                read_only: false,
            });
        }
    }
    // Each mount's own placement checks first (root-level, protected,
    // unbaked roots), then the cover check against the implicit shares.
    // The store share is exempt in both modes (a mount over /nix/store
    // is the placement guard's own refusal, not a cover violation) —
    // a positional slice would exempt the WORKSPACE once the store
    // share is gone, so the exemption is by SLOT.
    let mount_shares = cfg
        .mounts
        .iter()
        .map(|m| share_of_mount(m, &params.workspace))
        .collect::<Result<Vec<_>, _>>()?;
    for mount in &cfg.mounts {
        let dest = crate::bwrap::normalize(mount.dest.as_deref().unwrap_or(&mount.path));
        if let Some(hidden) = shares
            .iter()
            .filter(|s| s.slot != "store")
            .find(|s| crate::bwrap::normalize(&s.sandbox_path).starts_with(&dest))
        {
            return Err(Error::HiddenMount {
                dest: dest.to_string_lossy().into_owned(),
                hidden: hidden.sandbox_path.clone(),
            });
        }
    }
    shares.extend(mount_shares);
    // The host nix db ride-along (bd myconfig-j23) — the argv twin
    // of the stage_binds entry, same gate, LINKLESS (NOLINK_DEST).
    // The baked-store run skips it with the same extra gate: its db
    // rides inside the image, registered against its own store.
    if cfg.network.is_shared() && params.scratch.is_some() && !params.baked() {
        shares.push(Share {
            slot: "nix-var".to_owned(),
            sandbox_path: NOLINK_DEST.to_owned(),
            read_only: true,
        });
    }
    // The git trust's GUEST VIEW (bd myconfig-dak.8): two shares of
    // the TRUSTFS virtual device — the content is the launcher's
    // in-memory overlay files (never host files, so no stage bind),
    // the init mounts + links them at the podman contract's paths.
    if params.git_trust.is_some() {
        shares.push(Share {
            slot: "gittrust-global".to_owned(),
            sandbox_path: GIT_TRUST_GLOBAL_DEST.to_owned(),
            read_only: true,
        });
        shares.push(Share {
            slot: "gittrust-system".to_owned(),
            sandbox_path: GIT_TRUST_SYSTEM_DEST.to_owned(),
            read_only: true,
        });
    }
    // C7b: credential-free `.npmrc` (n8kv idea 13, bd myconfig-f23e):
    // the generated store-path file bound at the sandbox home; the
    // guest init script bind-mounts it at `$HOME/.npmrc`.
    if params.npmrc.is_some() {
        shares.push(Share {
            slot: "npmrc".to_owned(),
            sandbox_path: format!("{}/.npmrc", crate::bwrap::SANDBOX_HOME),
            read_only: true,
        });
    }
    Ok(shares)
}

/// The GUEST-side backing path of every share — `<GUEST_SHARE_ROOT>/
/// <stage-device>/<slot>` (the init mounts each device there and
/// bind-mounts each sandbox path from its slot). The device mount
/// stays reachable at that path, so the trust texts name the BACKING
/// path too (bd myconfig-n4b) — exact paths only, never a bare `*`.
pub fn backing_paths(
    cfg: &Merged,
    repo: &Repo,
    params: &Params<'_>,
) -> Result<Vec<(String, String)>, Error> {
    Ok(krun_shares(cfg, repo, params)?
        .into_iter()
        .map(|s| {
            let device = share_device(&s.slot, s.read_only);
            (
                s.sandbox_path,
                format!("{GUEST_SHARE_ROOT}/{device}/{}", s.slot),
            )
        })
        .collect())
}

/// The device tag a share's guest mount lives under: the two
/// staging devices by access mode, the trustfs virtual device for
/// the trust overlay shares (bd myconfig-dak.8). Shared with the
/// microvm-qemu renderer (backends.md D9).
pub(crate) fn share_device(slot: &str, read_only: bool) -> &'static str {
    match slot {
        "gittrust-global" | "gittrust-system" => TRUSTFS_TAG,
        _ if read_only => STAGE_RO_TAG,
        _ => STAGE_RW_TAG,
    }
}

/// One virtiofs share: a SLOT inside its access mode's staging
/// device and the SANDBOX path the payload must see it at. The
/// guest init (bd myconfig-dak.5) mounts each DEVICE once, under
/// [`GUEST_SHARE_ROOT`] keyed by the device tag (nesting a virtiofs
/// device under another virtiofs mount returns EBUSY, spike finding
/// 9, so no DEVICE ever mounts at the sandbox path directly), and
/// then bind-mounts `<device-mount>/<slot>` at each sandbox path, so the
/// payload's contract is the SANDBOX layout, the tmpfs placement is
/// the init's. The `MYSBX_VM_SHARES` encoding the launcher hands
/// the init is one `DEVICE SLOT SANDBOX_PATH ro|rw` entry per share.
pub(crate) struct Share {
    /// The share's slot inside its device's staging tree — distinct
    /// per share (a digest of the sandbox path, like the podman
    /// container names).
    pub(crate) slot: String,
    pub(crate) sandbox_path: String,
    pub(crate) read_only: bool,
}

pub fn krun_argv(
    cfg: &Merged,
    repo: &Repo,
    payload: &Payload,
    host_env: &HostEnv,
    params: &Params<'_>,
) -> Result<Vec<String>, Error> {
    Ok(render(&spec_of(cfg, repo, payload, host_env, params)?))
}

/// The krun spec builder's shared core (backends.md D9): the SAME
/// merged-config-to-spec mapping the `krun` backend renders and the
/// `microvm-qemu` twin re-renders — every refusal, check, env entry
/// and share record lives HERE, so the two backends cannot drift
/// apart. The renderers differ only in what their launchers need.
pub(crate) fn spec_of(
    cfg: &Merged,
    repo: &Repo,
    payload: &Payload,
    host_env: &HostEnv,
    params: &Params<'_>,
) -> Result<Spec, Error> {
    // `network = "proxy-only"` (docs/design/config.md D20, bd
    // myconfig-6di.3): refused on every VM backend — the net device
    // always has a gateway route (libkrun TSI, SLiRP, passt), so the
    // profile is not enforceable. Defense in depth next to the
    // pipeline's step-4b refusal. LIFTED for the microvm-qemu twin
    // (bd myconfig-krab — n8kv.2 C4): a run whose Params carry the
    // egress channel gets SLiRP's `restrict=on` + a `guestfwd` of
    // the model port — the forwards-only shape that IS the profile
    // (the fvi.3 source audit: restricted mode drops ALL outbound
    // TCP except guestfwd targets and blocks UDP). LIFTED for the
    // krun twin (bd myconfig-ild7 — n8kv.2 C3): the channel maps
    // the explicit vsock's ONE port onto the broker socket — the
    // guest has NO net device at all, which is the strictest
    // possible fence. The refusal therefore fires only when the
    // channel is ABSENT: microvm-ch never sets it (its passt lift
    // is C2's own bead), and a qemu/krun run that lost its pins
    // fails closed here instead of sharing the network.
    if cfg.network.is_brokered() && params.egress.is_none() {
        return Err(Error::ProxyOnlyRefused);
    }
    // The inverse gate (bd myconfig-krab): a channel on a
    // non-brokered run is a contradiction — the qemu arm renders
    // `--network restricted` (and the krun arm its explicit-vsock
    // spelling) from the merged profile, so a channel without the
    // profile would miswire the fence. The refusal is builder-level
    // because all twin renderers share this spec.
    if params.egress.is_some() && !cfg.network.is_brokered() {
        return Err(Error::EgressChannelWithoutProfile);
    }
    // The multiplexer applies to the INTERACTIVE payload only (cli.md
    // D11), like on every backend: a one-shot `run -- CMD` is never
    // wrapped. A session multiplexer without a pinned entry is
    // refused — never a plain-shell fallback.
    let mux = if matches!(payload, Payload::Shell) {
        cfg.multiplexer
    } else {
        Multiplexer::None
    };
    if mux.starts_a_session() && params.mux_entry.is_none() {
        return Err(Error::MultiplexerUnavailable { multiplexer: mux });
    }

    // 4. the payload environment (the forwarded host variables,
    // then the config layers, then the infrastructure block last —
    // see sandbox_env): the launcher's --env IS the sandbox
    // environment.
    let mut env = sandbox_env(cfg, host_env, params, mux);
    // The guest init's trace switch (bd myconfig-2n8's live
    // debugging): set on the HOST it rides along as a plain entry,
    // so a silent guest hang leaves console evidence of every init
    // step. A config `[env]` layer may override or drop it — it is
    // a debugging aid, not an infrastructure pin.
    if let Ok(trace) = std::env::var("MYSBX_VM_TRACE") {
        if !env.iter().any(|(k, _)| k == "MYSBX_VM_TRACE") {
            env.push(("MYSBX_VM_TRACE".to_owned(), trace));
        }
    }

    // 0. VM size: the config's resource limits (config.md D23)
    // override the defaults through the same grammar the
    // podman-krun annotations use. `pids-limit` has no VM
    // expression — refused, never dropped silently.
    if let Some(pids) = cfg.pids_limit {
        return Err(Error::PidsLimit { pids });
    }
    // The writable-grant hygiene keys (config.md D37, bd
    // myconfig-f852): defense in depth next to the pipeline's
    // step-4-ter gate — the VM backends share their trees over
    // virtiofs, where no per-subpath bind can be expressed, so the
    // keys are REFUSED here too, never silently dropped. A builder
    // reached with hygiene keys set is a pipeline bug; failing
    // closed is the only honest behavior.
    if !cfg.masked.is_empty()
        || !cfg.protected.is_empty()
        || cfg.mounts.iter().any(|m| !m.deny_paths.is_empty())
    {
        return Err(Error::GrantHygieneRefused);
    }
    let cpus = match &params.cpus {
        Some(raw) => parse_krun_cpus(raw).map_err(krun_limit("cpus"))?,
        None => DEFAULT_CPUS,
    };
    let ram_mib = match &params.memory {
        Some(raw) => parse_krun_ram_mib(raw).map_err(krun_limit("memory"))? as u32,
        None => DEFAULT_RAM_MIB,
    };

    // 4. the environment (the forwarded host variables, then the
    // config layers, then the infrastructure block — computed above
    // with the mux decision; one mux feeds the TMUX_TMPDIR entry and
    // the payload swap alike).

    // 3. the virtiofs shares, in mount order (the repo first, like
    // the implicit binds of every backend):
    //
    // - the ro host store (D3's default: the whole /nix/store, the
    //   same visibility the bwrap tier grants with --ro-bind) —
    //   unless the run carries a store disk (docs/design/
    //   guest-store.md): the erofs image replaces the share, and no
    //   host store path enters the guest;
    // - the workspace (live: the repo root; clone: the session
    //   clone, seen at the repo's own path — the same remap the
    //   other backends bind),
    // - every configured mount, at its sandbox destination (ro/rw as
    //   declared, or forced ro in a clone run — workspace.md D4; the
    //   virtiofs server enforces it),
    // - every state-dir backing store, rw, at its sandbox path
    //   (config.md D15; the implicit .ssh of the unconditional
    //   keypair included via effective_state_dirs).
    //
    // The SANDBOX path is what the payload contract promises; the
    // GUEST mount lives under GUEST_SHARE_ROOT (spike finding 9),
    // and the guest init (bd myconfig-dak.5) links one at the other.
    // The store share keeps its own DEVICE (the rootfs's baked
    // /nix/store link targets it); every other share is a SLOT in
    // one of the two staging devices (the slot budget — see
    // STAGE_RO_TAG), so the device count is a constant 3 regardless
    // of how many mounts a config carries — 2 in a baked-store run,
    // where the disk replaces the store device.
    let shares = krun_shares(cfg, repo, params)?;

    // 5. the payload: the mux entry of a session, else the shell of
    // an interactive run, else the command verbatim.
    let payload_argv: Vec<String> = match payload {
        Payload::Shell if mux.starts_a_session() => {
            vec![params.mux_entry.expect("checked above").to_owned()]
        }
        Payload::Shell => vec![params.shell.to_owned()],
        Payload::Command(args) => args.clone(),
    };

    Ok(Spec {
        cpus,
        ram_mib,
        rootfs: params.rootfs.to_owned(),
        // The guest entry of bd myconfig-dak.5, baked into the
        // rootfs (the spike's /bin/spike-init successor).
        init: "/bin/mysbx-init".to_owned(),
        shares,
        env,
        // The payload works in the repo — the same starting
        // directory every other backend's `--chdir`/`--workdir`
        // gives it. A clone run's shares already remap the repo
        // path to the clone, so the path is the repo root either
        // way.
        workdir: repo.root.to_string_lossy().into_owned(),
        payload: payload_argv,
        // The launcher protocol keeps its bool: a proxy-only run has
        // no route either, so `--network none` is the fence it needs
        // until the krun transport lands (refused at pipeline step 4b
        // anyway).
        network: cfg.network.is_shared(),
        egress: params.egress.map(|e| EgressSpec {
            socket: format!("{}/{}", e.socket_dir, e.socket),
            port: e.port,
        }),
        scratch: params.scratch.map(str::to_owned),
        // The store disk rides the same route as the scratch: the
        // flag names the image, the env announces it, the init mounts
        // it (and the share list above already dropped the host
        // store slot for this run).
        store_disk: params.store_disk.map(str::to_owned),
        overlays: params.git_trust.map(trust_overlays).unwrap_or_default(),
        verbose: params.verbose,
    })
}

/// The `--krun-overlay` flags of the run's git trust (bd
/// myconfig-dak.8): both configs as IN-MEMORY overlay files on the
/// run's DEDICATED virtual device (`trustfs`, a NullFs the launcher
/// adds — the root device's real dirs are INVISIBLE to the overlay
/// resolver, and a virtual `etc` there would shadow the whole real
/// /etc), so the names are the device's ROOT-LEVEL files
/// (`system-gitconfig`, `gitconfig`) with content BASE64. The two
/// SHARE records with the same tag make the guest see them at the
/// podman contract's paths: /etc/gitconfig and
/// GIT_CONFIG_GLOBAL's /etc/mysbx/gitconfig.
pub fn trust_overlays(trust: &GitTrust) -> Vec<(String, u32, String)> {
    // The overlay file's device-tree name IS the share's SLOT: the
    // init links the sandbox path at <GUEST_SHARE_ROOT>/trustfs/
    // <slot>, so the virtual tree must carry the SAME names the
    // share records name (the slot-file mismatch was the live
    // finding: dangling /etc/gitconfig → libgit2 error 7 again).
    [
        (&trust.system_text, "gittrust-system"),
        (&trust.global_text, "gittrust-global"),
    ]
    .into_iter()
    .map(|(text, name)| (name.to_owned(), 0o100644_u32, b64_str(text)))
    .collect()
}

/// Base64 (standard, padded) of arbitrary bytes — the
/// `--krun-overlay` flag's value encoding: the trust texts carry
/// any bytes, the argv must be ONE token. Hand-rolled like the
/// launcher's decoder: the crate is dependency-free.
fn b64_str(data: &str) -> String {
    const TBL: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let bytes = data.as_bytes();
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let b = [
            chunk[0],
            chunk.get(1).copied().unwrap_or(0),
            chunk.get(2).copied().unwrap_or(0),
        ];
        let n = (u32::from(b[0]) << 16) | (u32::from(b[1]) << 8) | u32::from(b[2]);
        out.push(TBL[(n >> 18 & 63) as usize] as char);
        out.push(TBL[(n >> 12 & 63) as usize] as char);
        out.push(if chunk.len() > 1 {
            TBL[(n >> 6 & 63) as usize] as char
        } else {
            '='
        });
        out.push(if chunk.len() > 2 {
            TBL[(n & 63) as usize] as char
        } else {
            '='
        });
    }
    out
}

/// The sandbox environment of a run — the exact entries and order
/// bwrap.rs section 6 applies: the forwarded host variables first,
/// then the config `[env]` layers (which win by being set later),
/// then the infrastructure variables LAST (HOME, the XDG base
/// dirs, PATH, the CA bundle, TMUX_TMPDIR — a later assignment
/// wins, so no layer can repoint them).
fn sandbox_env(
    cfg: &Merged,
    host_env: &HostEnv,
    params: &Params<'_>,
    mux: Multiplexer,
) -> Vec<(String, String)> {
    let mut env: Vec<(String, String)> = Vec::new();
    let mut set = |key: &str, value: String| {
        if let Some((_, existing)) = env.iter_mut().find(|(name, _)| name == key) {
            *existing = value;
        } else {
            env.push((key.to_owned(), value));
        }
    };
    // The E13 reserved-name drop (docs/design/egress-connect.md
    // E13, on the VM transports since bd myconfig-ger7 — n8kv.2
    // C7a): a table-carrying channel names a broker whose proxy
    // variables the infrastructure block below injects, so a
    // configured or forwarded HTTP_PROXY must not ride the layers
    // — dropped here (the injection would overwrite it anyway, but
    // the drop is what the report's `ignored` marking describes;
    // lib.rs `reserved_env` computes the same names for every
    // Broker row).
    let reserved: Vec<String> = if let Some(egress) = params.egress {
        if !egress.allow_domains.is_empty() || !egress.connect_ports.is_empty() {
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
    for (k, v) in host_env {
        if reserved.iter().any(|r| r == k) {
            continue;
        }
        set(k, v.clone());
    }
    for (k, v) in &cfg.env {
        if reserved.iter().any(|r| r == k) {
            continue;
        }
        set(k, v.clone());
    }
    // The `[nix]` table as NIX_CONFIG (bd myconfig-j23): the direct
    // guest's ONLY nix configuration — there is no /etc/nix/nix.conf
    // pin here, the rootfs bakes none. Set after `[env]`, before
    // the infrastructure block, like on every backend.
    if let Some(nix_config) = cfg.nix_config() {
        set("NIX_CONFIG", nix_config);
    }
    // The infrastructure block, set after every layer (config.md
    // D14): HOME names the guest tmpfs the init created, the XDG
    // base dirs derive from it, PATH names the tool closure — all
    // paths THIS backend's layout created or pinned, so a layer
    // that repointed them would break the sandbox, not configure
    // it. Values are the bwrap backend's own constants: the guest
    // init (bd myconfig-dak.5) recreates the same layout inside the
    // VM (tmpfs home, state shares linked under it).
    set("HOME", crate::bwrap::SANDBOX_HOME.to_owned());
    // The sandbox's own identity (bd myconfig-3nn): the merged backend
    // and multiplexer of this run, set inside the infrastructure
    // block after every layer so no config entry can spoof them.
    set("MYSBX_BACKEND", cfg.backend.clone().unwrap_or_default());
    set("MYSBX_MULTIPLEXER", cfg.multiplexer.name().to_owned());
    // The outer host's name (bd myconfig-5wf): the guest kernel has
    // its own UTS namespace, so `hostname` inside the VM names the
    // VM, never the machine it runs on — the same infrastructure
    // class as the identity pair above, riding the manifest env to
    // the init's environment.
    if let Some(host) = crate::host_hostname() {
        set("MYSBX_HOST", host);
    }
    // The merged network policy (bd myconfig-w44l), the same
    // infrastructure class as the identity pair: `none` or
    // `shared` here — a brokered profile without the channel is
    // refused upstream (`spec_of`), and with it the value spells
    // `proxy-only`, whose guest-side endpoint rides the next entry.
    set("MYSBX_NETWORK", cfg.network.name().to_owned());
    // The proxy-only endpoint (bd myconfig-krab — n8kv.2 C4, bd
    // myconfig-ild7 — C3): the GUEST-side spelling of the channel,
    // per backend. The bwrap/podman lanes serve `127.0.0.1:<port>`
    // — their relay listens on the sandbox's own loopback. The
    // qemu channel is SLiRP's `guestfwd`: the guest dials the
    // FIXED SLiRP gateway (`10.0.2.2`), which restricted mode
    // admits for exactly the forwarded port — never `127.0.0.1`
    // (the guest's loopback is its own; nothing would listen
    // there). The krun channel is the guest bridge: the baked
    // static relay listens on the GUEST's own loopback, so
    // `127.0.0.1` is the honest spelling there — the vsock hop
    // behind it is the init's business, not the payload's. Set
    // only with the channel, inside the infrastructure block, so
    // no layer can spoof it.
    if let Some(egress) = params.egress {
        let host = match cfg.backend.as_deref() {
            Some("microvm-qemu") => "10.0.2.2",
            // The krun bridge and the bwrap/podman relays: the
            // sandbox's own loopback.
            _ => "127.0.0.1",
        };
        set(
            "MYSBX_EGRESS_PROXY",
            format!("http://{host}:{}", egress.port),
        );
        // The E8 proxy-variable injection (docs/design/
        // egress-connect.md E8, on the VM transports since bd
        // myconfig-ger7 — n8kv.2 C7a): a table-carrying channel
        // names a broker whose CONNECT lane serves the table, so
        // proxy-aware clients reach it through the SAME endpoint
        // spelling as the model lane. Set in the infrastructure
        // block, after every layer, like the bwrap twin — and the
        // E13 reservation below drops the names from the layers
        // first, so nothing silently overrides the injection.
        // `NO_PROXY` keeps the model lane's baked `127.0.0.1`
        // URLs direct (they are not proxied, they ARE the channel).
        if !egress.allow_domains.is_empty() || !egress.connect_ports.is_empty() {
            let proxy = format!("http://{host}:{}", egress.port);
            for (key, value) in [
                ("HTTP_PROXY", proxy.as_str()),
                ("HTTPS_PROXY", proxy.as_str()),
                ("http_proxy", proxy.as_str()),
                ("https_proxy", proxy.as_str()),
                ("NO_PROXY", "127.0.0.1,localhost"),
                ("no_proxy", "127.0.0.1,localhost"),
            ] {
                set(key, value.to_owned());
            }
            // C7b: the toolchain proxy variables (n8kv idea 13, bd
            // myconfig-f23e): the krun guest inherits the same
            // infrastructure — a table-carrying channel gets
            // NODE_USE_ENV_PROXY injected so proxy-unaware Node
            // honours the lane. Version-gated on the WRAPPER-SIDE
            // pin (the builder is pure), exactly like the bwrap
            // twin; the E13 drop above couples to the same gate.
            if let Some(major) = params.node_major {
                if major >= crate::bwrap::NODE_ENV_PROXY_MIN_MAJOR {
                    set("NODE_USE_ENV_PROXY", "1".to_owned());
                }
            }
        }
    }
    set(
        "XDG_CONFIG_HOME",
        format!("{}/.config", crate::bwrap::SANDBOX_HOME),
    );
    set(
        "XDG_CACHE_HOME",
        format!("{}/.cache", crate::bwrap::SANDBOX_HOME),
    );
    set(
        "XDG_STATE_HOME",
        format!("{}/.local/state", crate::bwrap::SANDBOX_HOME),
    );
    set(
        "XDG_DATA_HOME",
        format!("{}/.local/share", crate::bwrap::SANDBOX_HOME),
    );
    // The CA-bundle pins (bd myconfig-938): a host STORE path, so it
    // resolves inside the guest through the ro store share like
    // every other tool.
    if let Some(ca_bundle) = params.ca_bundle {
        for key in ["SSL_CERT_FILE", "GIT_SSL_CAINFO", "NIX_SSL_CERT_FILE"] {
            set(key, ca_bundle.to_owned());
        }
    }
    // The mux socket dir (config.md D16/D17): a directory inside the
    // tmpfs home the init created — guest-internal, never on a
    // virtiofs share (a host socket cannot cross virtiofs, the
    // spike's finding), never on a host-shared location.
    if mux.starts_a_session() {
        set("TMUX_TMPDIR", crate::bwrap::MUX_SOCKET_DIR.to_owned());
    }
    // The detached-run mark (docs/design/detach.md B7): the krun
    // spelling of the bwrap backend's `--setenv`, set after the
    // layers and the infrastructure block so no configuration layer
    // can set or unset it — foreground runs pass `detachable: false`
    // and their argv stays byte-identical.
    if params.detachable {
        set("MYSBX_DETACHABLE", "1".to_owned());
    }
    // The resolved agent (config.md D32, bd myconfig-fv4h):
    // `MYSBX_AGENT_KIND`/`COMMAND`/`ARGC`/`ARG1..N`, the same
    // after-`[env]` placement the bwrap backend gives them, so no
    // layer can spell a command of its own — the value comes from
    // the wrapper's registry, resolved by the CLI.
    if let Some(agent) = params.agent {
        for entry in agent.env_segment() {
            let (key, value) = entry
                .split_once('=')
                .expect("env_segment formats KEY=value");
            set(key, value.to_owned());
        }
    }
    // PATH LAST of the infrastructure block, like the bwrap
    // backend's own ordering: the tool closure is this wrapper's
    // pin, and no later entry may repoint it.
    set("PATH", params.tools_path.to_owned());
    // The git trust's global config (bd myconfig-zj2): set after
    // PATH, the LAST entry of the block — git reads
    // `safe.directory` only from the protected system+global scope,
    // and the config `[env]` layers must not be able to repoint the
    // trust anchor. The file is the `gittrust-global` share at
    // `/etc/mysbx/gitconfig`, written by this run for exactly the
    // paths it shares.
    // The guest resolver (bd myconfig-dak.6, backends.md D6): TSI
    // dials from the launcher's netns — the host's (!) — but nothing
    // writes /etc/resolv.conf inside the guest (no DHCP on a TSI
    // socket path, no net device at all). The init does, from this
    // entry: the HOST's resolver content, base64'd over the
    // manifest env (newlines must survive; the manifest's env lines
    // are tab-separated). Set ONLY when the network is shared —
    // network = false has no resolver to reach and the entry would
    // advertise one.
    if cfg.network.is_shared() {
        // The tests pin the resolver source to a fixture — the host
        // file itself differs per machine (bd myconfig-dak.6).
        let source =
            std::env::var("MYSBX_RESOLV_SOURCE").unwrap_or_else(|_| "/etc/resolv.conf".to_owned());
        if let Ok(host_resolv) = std::fs::read_to_string(source) {
            // RAW: the launcher's manifest_text b64-encodes every env
            // value itself — a second encode here would hand the guest
            // base64 text as its resolver file (live-run finding on
            // 'thing', bd myconfig-dak.6).
            set("MYSBX_VM_RESOLV", host_resolv);
        }
    }
    // The git trust's global config stays the block's LAST entry
    // (its docs: no layer may repoint the anchor). bd myconfig-7gv:
    // the guarantee is the VALUE, not always the position — a layer
    // that names GIT_CONFIG_GLOBAL in `[env]` inserts the entry at
    // the config-layer position (set-since keeps the first slot;
    // config.md D14 keeps such entries legal, intentionally not an
    // error), and the resolv line may then ride after it. No
    // current consumer depends on the position, and the VALUE is
    // always the anchor: set() overwrites the config-layer entry
    // with GIT_TRUST_GLOBAL_DEST.
    if params.git_trust.is_some() {
        set("GIT_CONFIG_GLOBAL", GIT_TRUST_GLOBAL_DEST.to_owned());
    }
    env
}

/// The virtiofs tag of a state-dir backing share — deterministic per
/// entry, stable across runs (the guest init matches tags to
/// mountpoints by MYSBX_VM_SHARES, but a readable tag is part of
/// the dry-run audit).
fn state_tag(entry: &str) -> String {
    let mut tag = String::from("state-");
    for c in entry.chars() {
        match c {
            'a'..='z' | 'A'..='Z' | '0'..='9' => tag.push(c.to_ascii_lowercase()),
            _ => tag.push('-'),
        }
    }
    tag
}

fn share_of_mount(mount: &crate::config::Mount, workspace: &Workspace) -> Result<Share, Error> {
    let sandbox_path = mount.dest.clone().unwrap_or_else(|| mount.path.clone());
    check_share_dest(&sandbox_path)?;
    // The forced-ro downgrade of a clone run (workspace.md D4):
    // every `[[mounts]]` entry — rw ones included — is shared
    // read-only, because the session clone is the only writable
    // bind of a clone run.
    let read_only = matches!(mount.mode, crate::config::Mode::Ro)
        || matches!(workspace, Workspace::Clone { .. });
    // The slot must not contain whitespace or `;` (the
    // MYSBX_VM_SHARES encoding is `;`-separated) and must be a
    // stable identity of the share across runs — a digest of the
    // sandbox path always satisfies both.
    let slot = format!("m-{}", crate::repo::fnv1a10(&sandbox_path));
    Ok(Share {
        slot,
        sandbox_path,
        read_only,
    })
}

fn krun_limit(key: &'static str) -> impl Fn(crate::podman_gvisor::Error) -> Error {
    move |e| match e {
        crate::podman_gvisor::Error::KrunLimit { raw, why, .. } => {
            Error::KrunLimit { key, raw, why }
        }
        // parse_krun_cpus/parse_krun_ram_mib produce no other
        // variants; the unreachable arm keeps the match exhaustive.
        _ => Error::KrunLimit {
            key,
            raw: String::new(),
            why: "a value the VM can express",
        },
    }
}

/// The spec's stable text form: the launcher argv, sections in fixed
/// order (the module docs). `--dry-run` prints exactly this, one
/// argument per line, and the goldens compare bytes.
fn render(spec: &Spec) -> Vec<String> {
    let mut argv: Vec<String> = vec![
        "--cpus".to_owned(),
        spec.cpus.to_string(),
        "--ram".to_owned(),
        spec.ram_mib.to_string(),
    ];
    // 0b. the caller's verbosity request: mysbx forwards its own
    // `--verbose` so the launcher logs its phase timings and setup
    // detail. FIRST in the argv — a caller reading a dry run sees
    // the mode switch before the size of the VM it configures.
    if spec.verbose {
        argv.push("--verbose".to_owned());
    }
    // 1. the rootfs
    argv.push("--rootfs".to_owned());
    argv.push(spec.rootfs.clone());
    // 2. the guest init
    argv.push("--init".to_owned());
    argv.push(spec.init.clone());
    // 3. the devices and their shares. The DEVICES are the staged
    // trees (one per access mode — the slot budget, STAGE_RO_TAG's
    // docs); the SHARES name a slot in their device and the sandbox
    // path — the payload's contract. The guest init mounts each
    // device under GUEST_SHARE_ROOT keyed by its tag, then links
    // each share's sandbox path at <device-mount>/<slot> (spike
    // finding 9: nothing may mount at the sandbox path directly, it
    // sits on the ro root virtiofs). The store share is a SLOT of
    // the ro device like every other ro share (the rootfs's baked
    // /nix/store link targets GUEST_STORE) — two devices total.
    // THE MANIFEST (the seventh live finding, the x86 2048-byte
    // COMMAND_LINE_SIZE): env, shares and chdir no longer ride the
    // kernel cmdline — the launcher assembles the records from
    // these same flags and writes the file into the ro stage tree
    // (bound rw at STAGE_ROOT for the write; the virtiofs device
    // serves it read-only to the guest), the cmdline carries only
    // the pointer, and the guest init reads it right after mounting
    // stage-ro. The --env/--ro-share/--rw-share flags are the
    // launcher's INPUT; nothing about the argv interface changes.
    let ro_slots = spec.shares.iter().filter(|s| s.read_only).count();
    let rw_slots = spec.shares.iter().filter(|s| !s.read_only).count();
    // The manifest's device: the ro stage tree carries the SHARE
    // slots, and a baked-store run can leave it without a single ro
    // one (the store share was its only mandatory slot, the disk
    // replaces it) — but the MANIFEST itself still needs the device:
    // every env record rides it, and the no-manifest fallback is the
    // kernel cmdline, a route that exists only for cmdline-sized
    // debug runs (the 2048-byte finding). So the device + pointer
    // are emitted whenever the manifest has records to carry — env
    // is never empty in a real run — even with zero ro slots.
    let manifest_needed = ro_slots > 0 || !spec.env.is_empty();
    if manifest_needed {
        argv.push("--ro-device".to_owned());
        argv.push(format!("{STAGE_RO_TAG}={}/ro", STAGE_ROOT));
    }
    if rw_slots > 0 {
        argv.push("--rw-device".to_owned());
        argv.push(format!("{STAGE_RW_TAG}={}/rw", STAGE_ROOT));
    }
    if manifest_needed {
        argv.push("--manifest".to_owned());
        argv.push(format!("{STAGE_ROOT}/ro/{}", MANIFEST_SLOT));
    }
    for share in &spec.shares {
        let device = share_device(share.slot.as_str(), share.read_only);
        argv.push(if share.read_only {
            "--ro-share".to_owned()
        } else {
            "--rw-share".to_owned()
        });
        argv.push(format!(
            "{device}:{}@{} {}",
            share.slot,
            share.sandbox_path,
            if share.read_only { "ro" } else { "rw" }
        ));
    }
    // 4. the environment
    for (k, v) in &spec.env {
        argv.push("--env".to_owned());
        argv.push(format!("{k}={v}"));
    }
    // 3b. the overlay files (bd myconfig-dak.8): the git trust's two
    // configs, registered by the launcher as IN-MEMORY files on the
    // run's DEDICATED virtual device (trustfs — the root device's
    // real dirs are invisible to the overlay resolver's virtual-
    // entry walk, and a virtual `etc` there would shadow the real
    // one). The SHARE records below (gittrust-global/-system slots
    // carrying the trustfs tag) make the init mount + link them at
    // the podman contract's paths. No sidecar dir, no stage bind.
    // The texts ride the argv BASE64 (one token each; the launcher
    // decodes and owns the bytes for the VM's whole lifetime).
    for (path, mode, data) in &spec.overlays {
        argv.push("--krun-overlay".to_owned());
        argv.push(format!("trustfs@{path}:{mode:o}:{data}"));
    }
    // 4b. the network (bd myconfig-dak.6): `none` is the only mode
    // the argv must NAME — shared is the launcher's default (the
    // implicit vsock's TSI). `none` disables the vsock in the
    // launcher AND unshares the net around the whole chain (lib.rs's
    // bwrap --unshare-net): neither the VMM nor the guest could
    // dial out. The RESTRICTED spelling (bd myconfig-ild7 — C3):
    // the proxy-only channel replaces the implicit TSI vsock with
    // the explicit egress one — the launcher maps the model port
    // onto the broker's socket (the muxer connects it per guest
    // connection), and the init starts the baked guest bridge
    // under the MYSBX_KRUN_NET=restricted marker. lib.rs's
    // --unshare-net STAYS: the muxer reaches the broker by
    // pathname (connect(2) needs no net), and the guest has no
    // route out regardless — no net device exists at all.
    match (!spec.network, &spec.egress) {
        (false, _) => {}
        (true, Some(egress)) => {
            argv.push("--env".to_owned());
            argv.push("MYSBX_KRUN_NET=restricted".to_owned());
            argv.push("--network".to_owned());
            argv.push("restricted".to_owned());
            argv.push("--egress-socket".to_owned());
            argv.push(egress.socket.clone());
            argv.push("--egress-port".to_owned());
            argv.push(egress.port.to_string());
        }
        (true, None) => {
            argv.push("--network".to_owned());
            argv.push("none".to_owned());
        }
    }
    // 4c. the scratch disk (bd myconfig-dak.7, backends.md D7): the
    // launcher attaches the file krun_add_disk2 (a REAL virtio-blk
    // device) and the init mkfs+mounts it as the nix scratch. The
    // flag takes the LAUNCHER-VIEW path (lib.rs bwrap-binds the
    // sidecar file at [`SCRATCH_IMG`]); the PRESENCE announcement
    // (`MYSBX_VM_SCRATCH=1`) rides the manifest env — the init
    // identifies the disk as the only /dev/vd*, never by name.
    if let Some(scratch) = &spec.scratch {
        argv.push("--scratch".to_owned());
        argv.push(scratch.clone());
        argv.push("--env".to_owned());
        argv.push("MYSBX_VM_SCRATCH=1".to_owned());
    }
    // 4d. the guest-own store disk (docs/design/guest-store.md): the
    // launcher attaches the erofs image as a SECOND virtio-blk
    // device — READ-ONLY (the ro feature flag; the init identifies
    // this disk by its /sys/block ro flag, the scratch stays the
    // writable vd*). The flag takes the STORE-VIEW path (a store
    // path the wrap already binds ro for the launcher's own
    // runtime, no extra bind); the PRESENCE announcement
    // (`MYSBX_VM_STORE_DISK=1`) rides the manifest env like the
    // scratch's. The share list of this argv carries no store slot
    // — the disk replaces D3's whole-store share for this run.
    if let Some(disk) = &spec.store_disk {
        argv.push("--store-disk".to_owned());
        argv.push(disk.clone());
        argv.push("--env".to_owned());
        argv.push(crate::STORE_DISK_ENV_RECORD.to_owned());
    }
    // 5. the working directory (bwrap's --chdir equivalent:
    // `krun_set_workdir`)
    argv.push("--chdir".to_owned());
    argv.push(spec.workdir.clone());
    // 6. the payload
    argv.push("--".to_owned());
    argv.extend(spec.payload.iter().cloned());
    argv
}
