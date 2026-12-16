// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The three-layer configuration merge (docs/design/config.md D6, D7).
//!
//! Precedence, lowest first: built-in defaults → user config
//! (`$XDG_CONFIG_HOME/mysbx/config.toml`) → in-repo config
//! (`<repo>/.mysbx/config.toml`) → sidecar `config.toml`
//! (`<repo>.mysbx/config.toml`). Command-line flags are applied on top of
//! the `Merged` value by a later item. The built-in defaults are already
//! folded into every `Config` by the parser (`Config::default`), so this
//! module merges exactly the three files.
//!
//! The user config and the sidecar are **trusted** (docs/design/config.md
//! D7); the in-repo config is repo content and therefore less trusted —
//! the sidecar may OVERRIDE keys the repo config set, but neither may
//! override a USER-set key:
//!
//! - **Mounts**: every layer declares mounts directly. The sidecar needs
//!   no covering user-config entry, may name any path and either mode
//!   (`ro` and `rw` alike). The sidecar is not repo content: it lives
//!   outside the repo (D2), is never mounted into the sandbox, and the
//!   operator who cloned the repo is the one who wrote it — the same
//!   person the user config belongs to. What still holds is
//!   docs/design/config.md D9: nothing from the host filesystem is in
//!   the sandbox unless one of the files declared it. All layers'
//!   mounts simply concatenate — user layer first, repo layer second,
//!   sidecar layer last — and duplicates are kept: bubblewrap applies
//!   binds in argv order, so when layers mount the same path with
//!   different modes the later bind wins inside the sandbox.
//! - **Env**: a later layer *may* introduce variables the earlier layers
//!   never mention; the repo config *may not override* a variable the
//!   user config sets, and the sidecar *may not override* one either —
//!   but the sidecar MAY override a repo-set variable (the feature's
//!   core asymmetry: "sidecar config can overwrite in-repo config").
//!   The user-side rule is deliberate: an invented variable is a value
//!   the repo already controls, while overriding a user-set one is how a
//!   repo would redirect a tool at something the user did not choose.
//! - **Backend**: any layer may name a backend
//!   (docs/design/cli.md D7: never auto-detected); presence or absence of
//!   a backend is not a widening concern. `sidecar.or(repo).or(user)`.
//!   The "backend cannot be silently absent" hard error (no layer named
//!   one) is NOT enforced here — it is deferred to the CLI/item that
//!   consumes `Merged` and must start a real backend.
//! - **Network**: a later layer may tighten; it may NOT widen an
//!   earlier layer's decision. A layer that does not mention `network`
//!   decided nothing — an omitted value never counts as an explicit
//!   `true` (the tri-state `Option<bool>` mirrors `backend`), so an
//!   empty/generated layer cannot re-enable what an earlier layer
//!   denied; the shared-by-default `true` of docs/plan.md is applied
//!   only after the layers merged.
//!
//! A violation of the remaining rules (`[env]`, `network`) is a hard
//! error naming the offending key and the two files of the disagreeing
//! layer pair — never a warning.
//!
//! Every path is *resolved* and canonicalized eagerly, before the merge,
//! and fails on a missing path (docs/design/config.md D8) — so the error
//! message points at the layer that wrote the path. Resolution is this
//! module's job because it is the only one that knows both `$HOME` and
//! which file each mount came from:
//!
//! - `~/…` → expanded against `$HOME` (the `home` argument), the same
//!   home for all layers: there is one invoking user.
//! - a relative path → resolved against the **directory of the config
//!   file that declared it**, so a user-config `foo` is
//!   `~/.config/mysbx/foo` while a sidecar `foo` is `<repo>.mysbx/foo`
//!   and an in-repo `foo` is `<repo>/.mysbx/foo`. A path never resolves
//!   against another layer's directory.
//! - an absolute path → taken as is.
//!
//! `..` is allowed in every form: canonicalization resolves it, so what
//! is stored — and later mounted — is the real target of a `../…`,
//! `~/…` or symlinked spelling, never the spelling itself.
//!
//! Mounts are never sorted or deduplicated: mount order is argv order,
//! and a later `rw` bind nested inside an earlier `ro` bind is a real
//! pattern (`../../../fns/bubblewrap-app.nix (as referenced by the spec)` relies on it). Every stored
//! path (user layer and sidecar layer alike) is the canonicalized one:
//! what gets mounted is what the path resolves to
//! (docs/design/config.md D8).
//!
//! `merge_layers` returns a distinct `Merged` type so no later code can
//! accidentally consume an unmerged layer: `Merged` is the only input
//! item 4 (the argv builder) accepts. `Config` values are layer *inputs*
//! and never leave this module's boundary as effective configuration.

use crate::config::{Config, Display, HostServiceRow, Mount, Multiplexer, Network, Store};
use std::collections::BTreeMap;
use std::fmt;
use std::path::{Path, PathBuf};

/// The effective configuration after the configuration layers merged.
/// The only input item 4 (the argv builder) accepts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Merged {
    /// The backend from whichever layer decided it; `None` only when
    /// no layer named one (docs/design/cli.md D7: never
    /// auto-detected).
    pub backend: Option<String>,
    /// The launcher profile the merged configuration requires
    /// (docs/design/config.md D30): resolved once from the layers'
    /// tri-state values, like `backend` — the sidecar wins whenever
    /// it names one, and `None` means no layer did (the gate
    /// admits every launcher). Unlike `network` there is no
    /// narrowing rule: the key is not an access grant, it names
    /// which launcher binary must have started the run — a
    /// disagreement between the layers is resolved, not refused
    /// (the user config may host-wide demand a profile the sidecar
    /// narrows per repo, and vice versa).
    pub profile: Option<String>,
    /// The effective network policy (docs/design/config.md D20),
    /// resolved once from the layers' tri-state values — the stricter
    /// explicit value, with the shared default applied, so nothing
    /// downstream of the merge may re-decide it.
    pub network: Network,
    /// The effective nested-virtualization sense of a `microvm-qemu`
    /// run (docs/design/config.md D27), resolved once from the layers'
    /// tri-state values — a plain `bool` on purpose, like `network`:
    /// the default (off) is already applied, and nothing downstream
    /// of the merge may re-decide it. The same narrowing SHAPE as
    /// `network`'s (a later layer may not widen an earlier one), but
    /// the rule is a boolean one: an earlier layer's `false` is a deny
    /// no later layer may lift (`NestedVirtUpgrade` is the hard
    /// error), otherwise any layer may enable it.
    pub nested_virt: bool,
    /// Which multiplexer the interactive payload is
    /// (docs/design/config.md D17): resolved once from the layers'
    /// tri-state values, like `backend`, so nothing downstream may
    /// re-decide it. Unlike `network` there is no narrowing rule —
    /// the key grants no host access, so the sidecar simply wins
    /// whenever it decides (D17).
    pub multiplexer: Multiplexer,
    /// How a Wayland display reaches the sandbox
    /// (docs/design/config.md D18): resolved once from the layers'
    /// tri-state values, like `multiplexer` — and like it without a
    /// narrowing rule, because the channel it selects is waypipe-
    /// controlled on both ends (the socket directory it binds holds
    /// exactly one waypipe socket) and exposes nothing else of the
    /// host. The sidecar wins whenever it decides; `off` when no
    /// layer said anything.
    pub display: Display,
    /// User-config mounts first (in declaration order), then the
    /// in-repo config's mounts, then the sidecar mounts (in their
    /// declaration order within their file). Never sorted, never
    /// deduplicated — a repeated path is a repeated bind, and the last
    /// bind wins inside the sandbox.
    pub mounts: Vec<Mount>,
    /// Effective environment: user-config variables, plus repo-config
    /// and sidecar variables — a key set by the USER is unoverridable
    /// by either later layer, while the sidecar MAY override a
    /// repo-set key (the sidecar-over-repo asymmetry).
    pub env: BTreeMap<String, String>,
    /// Effective nix settings (the `[nix]` table): the same asymmetry as
    /// `env` — the sidecar may override a repo-set key, neither may
    /// override a user-set one.
    pub nix: BTreeMap<String, String>,
    /// Host directories approved as git metadata targets (review-2
    /// item 1): a repo-writable `.git` FILE may only cause a bind
    /// when its resolved target is at or below one of these. The USER
    /// and SIDECAR layers contribute; the union is the approval set (a
    /// sidecar entry is trusted user policy — D5 — and a user entry is
    /// the host-wide pre-approval). The IN-REPO layer's `git-dirs` key
    /// parses and canonicalizes like any other (a dangling entry is a
    /// hard error, D8) but does NOT enter the approval set: repo
    /// content must not be able to grant its own `.git` binds (the D5
    /// rationale the sidecar's trusted status exempts it from). All
    /// canonicalized eagerly (D8).
    pub git_dirs: Vec<PathBuf>,
    /// State directories (docs/design/config.md D15): every layer's
    /// `state-dirs` entries, user layer first, deduplicated while
    /// keeping the first occurrence (order-stable). Each entry is a
    /// path below the sandbox home (`/mysbx-home/<entry>`); the host
    /// backing directory `<sidecar>/state/<entry>` is synthesized by
    /// the CLI at run time — the merge keeps only the declared shapes.
    /// The parser has already rejected every ambiguous spelling
    /// (absolute, `~/`, `.`/`..`), so no canonicalization happens
    /// here: there is nothing on the host to resolve yet.
    pub state_dirs: Vec<String>,
    /// Host environment variables to forward into the sandbox when set
    /// at launch (the `forward-env` key): every layer's entries, user
    /// layer first, deduplicated keeping the first occurrence — the
    /// same concatenation rule as `state-dirs`. The CLI concatenates
    /// the result onto its built-in default list
    /// (`FORWARDED_ENV_VARS`, lib.rs), so these are ADDITIONS to the
    /// default, never a replacement.
    pub forward_env: Vec<String>,
    /// Domains the sandbox may connect to (`allow-domains`,
    /// bd myconfig-mo3.1): every layer declares, the lists concatenate
    /// user layer first, deduplicated by exact string keeping the
    /// first occurrence (order-stable) — the same rule as
    /// `state-dirs`/`forward-env`. Backend-agnostic policy: a backend
    /// that cannot enforce it refuses the run in the pipeline
    /// (lib.rs), not here.
    pub allow_domains: Vec<String>,
    /// TCP ports the sandbox may connect out to (`connect-ports`,
    /// bd myconfig-mo3.1): every layer's entries, user layer first,
    /// deduplicated numerically keeping the first occurrence — the
    /// same rule as `allow_domains`.
    pub connect_ports: Vec<u16>,
    /// TCP ports the sandbox may listen on (`listen-ports`,
    /// bd myconfig-mo3.1): same concatenation and dedup rule as
    /// [`Merged::connect_ports`].
    pub listen_ports: Vec<u16>,
    /// The `[[host-services]]` rows (docs/design/config.md D34, bd
    /// myconfig-db56): named host loopback forwards, concatenated
    /// user layer first, deduplicated BY NAME keeping the FIRST
    /// occurrence — the D15 rule. A name appearing in two layers
    /// with DIFFERENT ports is a merge REFUSAL (the run is refused,
    /// exit 70): two forwards for one selector is a policy the argv
    /// cannot express, and a silent first-win would hide a
    /// disagreement the operator must see.
    pub host_services: Vec<HostServiceRow>,
    /// Resource limits (`memory`, `cpus`, `pids-limit`,
    /// docs/design/config.md D23): each from the sidecar when it
    /// decided, else the repo config, else the user layer — like
    /// `multiplexer`, no narrowing rule, a limit grants no host
    /// access. `None` when no layer set it. The `MYSBX_PODMAN_*` env
    /// pins override them per invocation (lib.rs).
    pub memory: Option<String>,
    /// The per-run nix scratch disk cap (`scratch-size`): same
    /// layering as `memory`; `None` when no layer set it. The
    /// `MYSBX_KRUN_SCRATCH_SIZE` env pin overrides every layer.
    pub scratch_size: Option<String>,
    pub cpus: Option<String>,
    pub pids_limit: Option<u32>,
    /// Which nix store the sandbox sees (`store`, docs/design/
    /// guest-store.md): the layer decision — the sidecar wins when
    /// it decided, else the repo config, else the user layer —
    /// `None` when no layer decided. The built-in
    /// default is applied by [`Merged::resolved_store`], never here:
    /// it depends on the effective backend (only the two VM backends
    /// can attach a store disk) and the wrapper's
    /// `MYSBX_VM_STORE_DISK` pin, facts the merge does not own.
    pub store: Option<Store>,
    /// Which agent the interactive session starts (`default-agent`,
    /// docs/design/config.md D32): the layer decision — the sidecar
    /// wins when it decided, like `multiplexer`, because the key
    /// selects an agent of the pinned registry and grants no host
    /// access. `None` when no layer decided: no agent starts.
    /// The CLI resolves the kind against the wrapper's
    /// `MYSBX_AGENT_NAMES`/`MYSBX_AGENTS_FILE` pins and applies the
    /// `--agent`/`--no-agent` overrides; the resolved kind reaches
    /// the sandbox as the `MYSBX_AGENT_*` environment the entry
    /// scripts read.
    pub default_agent: Option<String>,
    /// The merged [`Config::must_use_session`] demand (config.md
    /// D35): resolved once from the layers' tri-state values — the
    /// later layer wins where it decided, like `backend` — and
    /// `false` when no layer demanded it, so nothing downstream
    /// of the merge may re-decide it. Enforced at start (step 4-bis
    /// in lib.rs): a `true` refuses every run without `--session`.
    pub must_use_session: bool,
    /// Workspace-relative paths bound to `/dev/null` (files) or an
    /// empty read-only directory (directories), materialized at
    /// launch whether or not present (config.md D37): every layer's
    /// entries, user layer first, deduplicated keeping the first
    /// occurrence — the D15 concatenation rule, so a later layer may
    /// only ADD (narrow), never remove. Mask wins over protect: a
    /// path in both lists is masked (the argv builders consult the
    /// masked set first). Enforced per backend (the refusal matrix
    /// of D37): bind-based on bwrap/nono/podman, refused on the
    /// virtiofs VM backends.
    pub masked: Vec<String>,
    /// Workspace-relative paths bound READ-ONLY when present and
    /// empty-materialized when absent (config.md D37): the same
    /// layer rule as `masked`. A path in both lists is MASKED — the
    /// argv builders check `masked` first.
    pub protected: Vec<String>,
    /// The merged hygiene sets are the USER layer's NIX-SEEDED
    /// DEFAULTS and nothing else (PR-119 round-2 D): the marker
    /// from the user layer, cleared when the SIDECAR declared any
    /// hygiene of its own — a sidecar entry is an explicit repo
    /// decision the defaults must not absorb. A VM backend consults
    /// exactly this to proceed (skipping the seed) where an
    /// explicit entry still refuses: comparing lists cannot tell
    /// the two apart, provenance can.
    pub hygiene_default: bool,
}

impl Merged {
    /// The effective store of a run: the layer decision when one
    /// made it; else the built-in default — `baked` on the two VM
    /// backends (`krun`, `microvm-qemu`) when the wrapper pins the
    /// guest-own store disk (`MYSBX_VM_STORE_DISK`, baked by the
    /// Nix wrapper when the host sets
    /// `myconfig.ai.dev.mysbx.vm.store.enable`), `host` everywhere
    /// else. The default must stay backend-shaped: a blanket `baked`
    /// would warn-and-fall-back on every silent run on the other
    /// backends (no disk can attach there), so the narrowing flips
    /// only where it can hold its promise.
    pub fn resolved_store(&self) -> Store {
        match self.store {
            Some(s) => s,
            None => {
                // The two VM backends that can attach the disk — asked
                // of the registry (bd myconfig-9wkp.2), never a local
                // name list.
                let vm = self
                    .backend
                    .as_deref()
                    .and_then(crate::backends::find)
                    .is_some_and(|row| row.store_disk);
                let pinned = std::env::var_os("MYSBX_VM_STORE_DISK").is_some_and(|v| !v.is_empty());
                if vm && pinned {
                    Store::Baked
                } else {
                    Store::Host
                }
            }
        }
    }

    /// The merged `[nix]` settings as a `NIX_CONFIG` value — `key =
    /// value` lines, NEWLINE-separated (nix reads the variable IN
    /// ADDITION to its conf files, so on the bwrap backends this
    /// composes with the wrapper-pinned `/etc/nix/nix.conf`). Empty
    /// when no layer declared anything — no `NIX_CONFIG` is
    /// set at all then, so nix runs on its defaults (plus the pin).
    /// The key grammar was validated at the schema edge
    /// (config.rs `nix_settings`), the values are taken verbatim —
    /// a value is one nix setting's value, not a file format.
    pub fn nix_config(&self) -> Option<String> {
        if self.nix.is_empty() {
            return None;
        }
        Some(
            self.nix
                .iter()
                .map(|(k, v)| format!("{k} = {v}"))
                .collect::<Vec<_>>()
                .join("\n"),
        )
    }

    /// The state-directory entries a run actually binds: the merged
    /// `state-dirs` declarations, plus the implicit `.ssh` entry of
    /// the sandbox's own SSH keypair (docs/design/config.md D22) — a
    /// declared entry of the same name wins (identical semantics: the
    /// backing store is the same `<sidecar>/state/.ssh`, and the
    /// generation step targets it either way). Every backend's argv
    /// builder consumes THIS list, so the ssh bind flows through the
    /// same guards as a declared one (nesting, hidden mounts,
    /// symlinkable dests, the state-tree policy checks).
    pub fn effective_state_dirs(&self) -> Vec<String> {
        // The implicit entry goes FIRST, like every implicit bind (the
        // repo precedes the configured mounts): nono's nesting check
        // is directional — it sees only an outer-before-inner pair —
        // so a declared `.ssh/sub` must meet `.ssh` as its PREDECESSOR
        // to be refused as nesting instead of tripping the later
        // state-tree guard with a confusing message.
        let mut entries = Vec::with_capacity(self.state_dirs.len() + 1);
        if !self.state_dirs.iter().any(|e| e == ".ssh") {
            entries.push(".ssh".to_owned());
        }
        entries.extend(self.state_dirs.iter().cloned());
        entries
    }

    /// The host backing directory of the sandbox SSH keypair (D22):
    /// `<sidecar>/state/.ssh`, the state tree the `state-dirs` entries
    /// live in (D15) — created symlink-free at run time, never by a
    /// `--dry-run`.
    pub fn ssh_store_dir(&self, sidecar: &Path) -> PathBuf {
        sidecar.join("state").join(".ssh")
    }

    /// Whether ONE masked entry covers `rel` (config.md D37, bd
    /// myconfig-97ue): a mask at or below covers `rel` when `rel` IS
    /// it or lies under it — the trim-trailing-`/` + path-containment
    /// question the deny-scan walk, the argv builder's
    /// mask-wins-over-protect filter, the run report and `check`
    /// all ask, compared as PATHS so a `.aws/` vs `.aws` spelling
    /// difference never lets anything slip past. The one idiom lives
    /// here, on the merged set every consumer reads.
    pub fn masked_covers(&self, rel: &str) -> bool {
        let rel = std::path::Path::new(rel.trim_end_matches('/'));
        self.masked
            .iter()
            .map(|e| e.trim_end_matches('/'))
            .any(|m| rel.starts_with(m))
    }

    /// The configured allowlist keys by their config spelling (D20/
    /// D21, bd myconfig-97ue): `allow-domains`/`connect-ports`/
    /// `listen-ports`, in that order, only when non-empty — the ONE
    /// list the run pipeline's pairing gates and `check`'s pairing
    /// findings print, so a key added to the schema reaches both or
    /// neither, never one.
    pub fn allowlist_keys(&self) -> Vec<&'static str> {
        [
            (!self.allow_domains.is_empty()).then_some("allow-domains"),
            (!self.connect_ports.is_empty()).then_some("connect-ports"),
            (!self.listen_ports.is_empty()).then_some("listen-ports"),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

/// How a mount source relates to the invoking user's home directory
/// (review-3 item 4): `~` is not a valid mount source, and neither is
/// any host directory that contains it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HomeRelation {
    /// The source IS the home directory (`path = "~/"` or a symlink
    /// resolving to it).
    Equal,
    /// The source CONTAINS the home directory (`path = "/home"`, or a
    /// checkout root the home lives below).
    Contains,
}

/// Why the configuration layers could not be merged or loaded.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    /// A path in one of the layers could not be canonicalized. Which file
    /// wrote the path is part of the message (D8: fail in the layer).
    Canonicalize {
        file: PathBuf,
        key: String,
        /// The path exactly as written in the file, before `~/`
        /// expansion and relative resolution — what the user has to
        /// search for in their editor.
        raw: String,
        /// The resolved (absolute, not yet canonicalized) path.
        path: PathBuf,
        source: String,
    },
    /// A mount source is — or contains — the invoking user's home
    /// directory, which the sandbox's base design keeps out entirely
    /// (docs/design/config.md D14: `HOME` is a fresh tmpfs, and the
    /// report says "the host home is not mounted"). A mount that
    /// re-exposes it would make that line false (review-3 item 4).
    HomeExposed {
        /// The mount source, canonicalized.
        source: PathBuf,
        /// How the source relates to the home directory.
        relation: HomeRelation,
    },
    /// A later layer's `[env]`/`[nix]` entry overrides a variable an
    /// earlier layer set (the user layer blocks both later layers;
    /// the repo layer blocks only the repo config, which the sidecar
    /// may override).
    EnvOverride { key: String, message: String },
    /// A later layer re-enables the network an earlier layer set to
    /// `false`.
    NetworkUpgrade { message: String },
    /// A later layer re-enables nested virtualization an earlier layer
    /// set to `false` (docs/design/config.md D27) — the same narrowing
    /// violation as [`Error::NetworkUpgrade`].
    NestedVirtUpgrade { message: String },
    /// Two layers disagree over one `[[host-services]]` name
    /// (docs/design/config.md D34, bd myconfig-db56): the same selector
    /// with two different ports. A merge refusal — either silent
    /// resolution would drop a row the operator wrote. The two files
    /// are named so the operator sees WHICH layers disagree.
    HostServiceConflict {
        name: String,
        earlier_port: u16,
        later_port: u16,
        earlier_file: PathBuf,
        later_file: PathBuf,
    },
    /// A `deny-paths` entry (docs/design/config.md D37) resolves
    /// outside its own `[[mounts]]` row's canonicalized source: a
    /// veto outside the granted tree can never bind as a `/dev/null`
    /// bind after the mount, so it is refused in the layer that
    /// wrote it — a hard error, never a silent no-op.
    DenyPathOutsideMount {
        file: PathBuf,
        raw: String,
        mount: PathBuf,
        resolved: PathBuf,
    },
    /// Reading or parsing one of the layers failed.
    Load(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Canonicalize {
                file,
                key,
                raw,
                path,
                source,
            } => write!(
                f,
                "{}: `{}`: cannot canonicalize `{}`{} — every path must exist and resolve (docs/design/config.md D8): {}",
                file.display(),
                key,
                raw,
                if Path::new(raw) == path {
                    String::new()
                } else {
                    format!(" (resolved to {})", path.display())
                },
                source,
            ),
            Error::HomeExposed { source, relation } => write!(
                f,
                "[[mounts]] path {} {} the invoking user's home directory — \
                 the sandbox keeps the host home out entirely (`HOME` is a \
                 fresh tmpfs, and the report says it is not mounted, \
                 docs/design/config.md D14); grant the specific \
                 subdirectory instead (review-3 item 4)",
                source.display(),
                match relation {
                    HomeRelation::Equal => "is",
                    HomeRelation::Contains => "contains",
                },
            ),
            Error::EnvOverride { key, message } => write!(f, "{message} (key: `{key}`)"),
            Error::NetworkUpgrade { message } => f.write_str(message),
            Error::NestedVirtUpgrade { message } => f.write_str(message),
            Error::HostServiceConflict {
                name,
                earlier_port,
                later_port,
                earlier_file,
                later_file,
            } => write!(
                f,
                "{} names the host service `{name}` port {later_port}, but {} \
                 names it port {earlier_port} — different ports for one name, and \
                 a row's name selects exactly one forward — align the rows or drop \
                 one (docs/design/config.md D34)",
                later_file.display(),
                earlier_file.display()
            ),
            Error::DenyPathOutsideMount {
                file,
                raw,
                mount,
                resolved,
            } => write!(
                f,
                "{}: deny-paths `{raw}` resolves to {}, which is not inside the \
                 mount source {} — a veto outside the granted tree can never bind \
                 (docs/design/config.md D37)",
                file.display(),
                resolved.display(),
                mount.display()
            ),
            Error::Load(m) => f.write_str(m),
        }
    }
}

impl std::error::Error for Error {}

/// Fold one adjacent (ancestor, child) pair of the parent chain
/// (docs/design/config.md D29) into a single `Config` — the SAME
/// per-key rules `merge` applies to (user, sidecar): the child plays
/// the sidecar's role (it may introduce keys, it must not override
/// ancestor-set ones, it may tighten `network`/`nested-virt`, never
/// widen), so one chain folds into exactly the layer shape `merge`
/// already consumes. The result's `parent` is `None` — the chain is
/// consumed by the fold.
///
/// Deliberately NOT a shared helper with `merge` (the bead's review
/// constraint): `merge` also applies the Shared/off/store DEFAULTS and
/// canonicalizes against the host; folding a chain must keep every
/// tri-state `None` untouched so the LATER merge decides defaults.
fn fold_two(
    earlier: Config,
    later: Config,
    earlier_file: &Path,
    later_file: &Path,
) -> Result<Config, Error> {
    if let (Some(earlier_net), Some(later_net)) = (earlier.network, later.network) {
        if later_net > earlier_net {
            return Err(Error::NetworkUpgrade {
                message: format!(
                    "{}: network = \"{}\" widens the network the parent config {} set to \"{}\" — a child may tighten the network, never widen it (docs/design/config.md D20, D29)",
                    later_file.display(),
                    later_net,
                    earlier_file.display(),
                    earlier_net,
                ),
            });
        }
    }
    if earlier.nested_virt == Some(false) && later.nested_virt == Some(true) {
        return Err(Error::NestedVirtUpgrade {
            message: format!(
                "{}: nested-virt = true re-enables the nested virtualization the parent config {} denied with `nested-virt = false` — a child may deny it, never re-enable it (docs/design/config.md D27, D29)",
                later_file.display(),
                earlier_file.display(),
            ),
        });
    }
    for (key, value) in &later.env {
        if let Some(earlier_value) = earlier.env.get(key) {
            return Err(Error::EnvOverride {
                key: key.clone(),
                message: format!(
                    "{}: [env] {} = {:?} overrides the parent config {}, which sets it to {:?} — a child may introduce new variables but must not override parent-set ones (docs/design/config.md D29)",
                    later_file.display(),
                    key,
                    value,
                    earlier_file.display(),
                    earlier_value,
                ),
            });
        }
    }
    for (key, value) in &later.nix {
        if let Some(earlier_value) = earlier.nix.get(key) {
            return Err(Error::EnvOverride {
                key: format!("nix.{key}"),
                message: format!(
                    "{}: [nix] {} = {:?} overrides the parent config {}, which sets it to {:?} — a child may introduce new settings but must not override parent-set ones (docs/design/config.md D29)",
                    later_file.display(),
                    key,
                    value,
                    earlier_file.display(),
                    earlier_value,
                ),
            });
        }
    }
    let mut env = earlier.env;
    env.extend(later.env);
    let mut nix = earlier.nix;
    nix.extend(later.nix);
    Ok(Config {
        backend: later.backend.or(earlier.backend),
        network: match (earlier.network, later.network) {
            (Some(a), Some(b)) => Some(a.min(b)),
            (Some(a), None) | (None, Some(a)) => Some(a),
            (None, None) => None,
        },
        nested_virt: match (earlier.nested_virt, later.nested_virt) {
            (Some(true), _) | (_, Some(true)) => Some(true),
            (Some(false), _) | (_, Some(false)) => Some(false),
            (None, None) => None,
        },
        multiplexer: later.multiplexer.or(earlier.multiplexer),
        display: later.display.or(earlier.display),
        // mounts and git-dirs: plain concat, earlier first — the later
        // bind/entry wins inside the sandbox, exactly like the sidecar's
        // over the user's. Paths are already canonicalized per file.
        mounts: {
            let mut m = earlier.mounts;
            m.extend(later.mounts);
            m
        },
        env,
        nix,
        git_dirs: {
            let mut g = earlier.git_dirs;
            g.extend(later.git_dirs);
            g
        },
        state_dirs: dedupe_first_wins(&earlier.state_dirs, &later.state_dirs),
        forward_env: dedupe_first_wins(&earlier.forward_env, &later.forward_env),
        allow_domains: dedupe_first_wins(&earlier.allow_domains, &later.allow_domains),
        connect_ports: dedupe_first_wins(&earlier.connect_ports, &later.connect_ports),
        listen_ports: dedupe_first_wins(&earlier.listen_ports, &later.listen_ports),
        host_services: {
            let earlier_rows: Vec<(HostServiceRow, PathBuf)> = earlier
                .host_services
                .iter()
                .map(|r| (r.clone(), earlier_file.to_path_buf()))
                .collect();
            let later_rows: Vec<(HostServiceRow, PathBuf)> = later
                .host_services
                .iter()
                .map(|r| (r.clone(), later_file.to_path_buf()))
                .collect();
            merge_host_services(&earlier_rows, &later_rows)?
                .into_iter()
                .map(|(row, _file)| row)
                .collect()
        },
        memory: later.memory.or(earlier.memory),
        scratch_size: later.scratch_size.or(earlier.scratch_size),
        cpus: later.cpus.or(earlier.cpus),
        pids_limit: later.pids_limit.or(earlier.pids_limit),
        store: later.store.or(earlier.store),
        // profile (config.md D30): the later (child) layer wins
        // where it decided, like `backend` — the same sidecar-wins
        // rule `merge` applies.
        profile: later.profile.or(earlier.profile),
        // default-agent (config.md D32): the later layer wins where it
        // decided, like `multiplexer` — the key selects an agent of
        // the pinned registry, never a command, so a disagreement is
        // resolved, never refused.
        default_agent: later.default_agent.or(earlier.default_agent),
        // must-use-session (config.md D35): the later file wins
        // where it decided, like `backend` — the key refuses a
        // session-less run, an accident barrier over which mount the
        // run writes, so a disagreement within the pair is resolved,
        // never refused (the child may demand what the ancestor does
        // not, and the reverse — D29).
        must_use_session: later.must_use_session.or(earlier.must_use_session),
        // masked/protected (config.md D37): the D15 concatenation
        // rule — the child (sidecar/child in a chain) may only ADD,
        // never remove; dedup keeps the first occurrence so the
        // declaration order stays visible.
        masked: dedupe_first_wins(&earlier.masked, &later.masked),
        protected: dedupe_first_wins(&earlier.protected, &later.protected),
        // The provenance marker of the hygiene seed (PR-119
        // round-2 D) folds with the sets: the child inherits the
        // parent's seed only while it ADDS NOTHING of its own —
        // any hygiene entry of the child's own is explicit and
        // clears the marker (a seed cannot absorb an explicit
        // narrowing, in a chain exactly as in the two-layer merge).
        hygiene_default: earlier.hygiene_default
            && later.hygiene_default
            && later.masked.is_empty()
            && later.protected.is_empty(),
        // The chain is consumed by the fold: the folded layer has no
        // parent of its own.
        parent: None,
    })
}

/// Merge the `[[host-services]]` rows of two layers (docs/design/
/// config.md D34, bd myconfig-db56): the D15 rule — the earlier
/// (user/parent) layer first, the later (sidecar/child) layer's rows
/// added, deduplicated BY NAME keeping the FIRST occurrence. A name
/// spelled in BOTH layers with DIFFERENT ports is a REFUSAL: either
/// silent resolution would drop a row the operator wrote, and two
/// forwards for one selector is a policy the broker argv cannot
/// express. Identical rows in both layers are the same row — the
/// first occurrence wins and nothing is lost. Rows travel attributed
/// to the file that wrote them, so the refusal names BOTH files.
fn merge_host_services(
    earlier: &[(HostServiceRow, PathBuf)],
    later: &[(HostServiceRow, PathBuf)],
) -> Result<Vec<(HostServiceRow, PathBuf)>, Error> {
    let mut rows: Vec<(HostServiceRow, PathBuf)> = Vec::new();
    let push = |(row, file): &(HostServiceRow, PathBuf),
                rows: &mut Vec<(HostServiceRow, PathBuf)>| {
        if let Some((existing, existing_file)) = rows.iter().find(|(r, _)| r.name == row.name) {
            if existing.port != row.port {
                return Err(Error::HostServiceConflict {
                    name: row.name.clone(),
                    earlier_port: existing.port,
                    later_port: row.port,
                    earlier_file: existing_file.clone(),
                    later_file: file.clone(),
                });
            }
            return Ok(());
        }
        rows.push((row.clone(), file.clone()));
        Ok(())
    };
    for row in earlier.iter().chain(later.iter()) {
        push(row, &mut rows)?;
    }
    Ok(rows)
}

/// The load every production path uses: the user config lives at
/// `$XDG_CONFIG_HOME/mysbx/config.toml`, falling back to
/// `~/.config/mysbx/config.toml` when `XDG_CONFIG_HOME` is unset; a
/// file that does not exist is an *empty layer*, a file that exists
/// but cannot be read or parsed is a hard error. Plus the `--config
/// <path>` override (cli.md D31) and the in-repo config layer.
/// `config_override` names the file whose
/// parsed layer REPLACES the
/// sidecar layer — the sidecar directory itself (state, clones,
/// `result.json`) is not redirected, only where the second
/// configuration layer is read from. `None` is the derived
/// `<sidecar>/config.toml`, as ever. The override keeps the override's
/// own layer name — "sidecar" — in every error and attribution, so the
/// refusal messages name the layer the operator overrode, never the
/// file it did not come from. The repo-root derivation for the D3
/// containment check of `parent` still comes from `sidecar_dir`: the
/// REPO is what must not decide the configuration, and the repo does
/// not move with the config file.
///
/// `repo_config` names the in-repo `<repo>/.mysbx/config.toml` layer.
/// `None` loads an EMPTY repo layer. `Some` is only allowed after the
/// acceptance gate (the gate in `sandbox_pipeline`, lib.rs) has
/// authorized reading this exact file: passing `Some` ungated would
/// apply unaccepted config — the read-only reports are the deliberate
/// exception (they report the layer without applying it; see
/// `load_layers_read_only`). An absent file named by `Some` is the empty layer with the
/// nominal path (the existing absent-file rule). v1: the in-repo config
/// must be a SINGLE file — a `parent` (any chain file beyond the top)
/// is a hard load error, because the acceptance record covers exactly
/// the one file a chain must not slip through.
pub fn load_layers_ext(
    home: &Path,
    xdg_config_home: Option<&str>,
    sidecar_dir: &Path,
    config_override: Option<&Path>,
    repo_config: Option<&Path>,
) -> Result<LoadedLayers, Error> {
    let user_path = user_config_path(home, xdg_config_home);
    let sidecar_path = config_override
        .map(|p| p.to_path_buf())
        .unwrap_or_else(|| sidecar_dir.join("config.toml"));
    // The repo the sidecar belongs to (D2: `<repo>.mysbx`), for the D3
    // containment refusal of `parent` — a file the sandbox can write
    // must not decide the configuration. Derived by stripping the
    // `.mysbx` suffix; a sidecar dir without the suffix has no derivable
    // repo, and the check degrades to "skipped" rather than guessing.
    let repo_root: Option<PathBuf> = sidecar_dir
        .file_name()
        .and_then(|n| n.to_str())
        .and_then(|n| n.strip_suffix(".mysbx"))
        .map(|n| sidecar_dir.with_file_name(n));
    let user = load_layer_chain(&user_path, "user", home, repo_root.as_deref())?;
    let repo = match repo_config {
        Some(p) => load_repo_layer(p, home, repo_root.as_deref())?,
        None => ChainLoaded {
            config: Config::default(),
            top: PathBuf::new(),
            top_text: String::new(),
            parents: Vec::new(),
            files: Vec::new(),
        },
    };
    let sidecar = load_layer_chain(&sidecar_path, "sidecar", home, repo_root.as_deref())?;
    Ok(LoadedLayers {
        user: (user.config, user.top),
        repo: (repo.config, repo.top),
        sidecar: (sidecar.config, sidecar.top),
        user_parents: user.parents,
        repo_parents: repo.parents,
        sidecar_parents: sidecar.parents,
        user_files: user.files,
        repo_files: repo.files,
        sidecar_files: sidecar.files,
    })
}

/// The read-only consumers' load (check, doctor, the tui picker,
/// ssh-pubkey): the same three layers a run computes, with the
/// in-repo config ALWAYS participating. Read-only means no acceptance
/// gate and no record write — a report must answer even before the
/// config is accepted. A refused repo layer (v1: a `parent` chain)
/// surfaces as the load error any broken file gives, the same
/// refusal every run path prints — deliberately, so a report never
/// claims a merge the run would refuse.
pub(crate) fn load_layers_read_only(
    home: &Path,
    xdg_config_home: Option<&str>,
    repo: &crate::repo::Repo,
) -> Result<LoadedLayers, Error> {
    load_layers_ext(
        home,
        xdg_config_home,
        &repo.sidecar,
        None,
        Some(&crate::repoconfig::config_path(&repo.root)),
    )
}

/// Load the in-repo `<repo>/.mysbx/config.toml` layer (`repo_config`
/// of [`load_layers_ext`]) — the ONE door into the repo layer. After
/// the generic chain load, a `parent` chain is refused HERE, and the
/// refusal is DELIBERATE: the acceptance record covers exactly this
/// one file, so a parent chain must not slip through (v1).
pub(crate) fn load_repo_layer(
    path: &Path,
    home: &Path,
    repo_root: Option<&Path>,
) -> Result<ChainLoaded, Error> {
    let loaded = load_layer_chain(path, "repo", home, repo_root)?;
    // v1: the acceptance record covers exactly one file, so a
    // chain in the in-repo config is refused HERE, after the
    // generic chain load — naming the file that declared it.
    if !loaded.parents.is_empty() {
        return Err(Error::Load(format!(
            "{} (repo config): names a parent — the in-repo config is a single accepted file, and the acceptance record covers exactly this one file, so a parent chain must not slip through",
            loaded.top.display()
        )));
    }
    Ok(loaded)
}

/// The loaded layers with the exact paths they were loaded from, so
/// callers pass truthful file paths to [`merge_layers`] (whose violation messages
/// name them) without re-implementing the `$XDG_CONFIG_HOME` fallback —
/// plus each layer's parent-chain ancestors (docs/design/config.md D29),
/// in load order (deepest ancestor first), for the consumers that must
/// attribute a key to the file that wrote it.
pub struct LoadedLayers {
    pub user: (Config, PathBuf),
    /// The in-repo `<repo>/.mysbx/config.toml` layer; the empty layer
    /// with an empty path when the caller passed no repo config.
    pub repo: (Config, PathBuf),
    pub sidecar: (Config, PathBuf),
    pub user_parents: Vec<PathBuf>,
    /// Always empty in v1: the repo layer refuses a parent chain.
    pub repo_parents: Vec<PathBuf>,
    pub sidecar_parents: Vec<PathBuf>,
    /// Every file of each chain with its own parsed config, in load
    /// order (ancestors first, the top file LAST) — for the
    /// attribution consumers that must name the file that wrote a
    /// key. The top file is included; an absent layer has no files.
    pub user_files: Vec<(PathBuf, Config)>,
    /// The repo layer's files: zero (no repo config, or an absent one)
    /// or one (the accepted file). A chain never appears — v1 refuses it
    /// at load time.
    pub repo_files: Vec<(PathBuf, Config)>,
    pub sidecar_files: Vec<(PathBuf, Config)>,
}

// `Debug` is required by tests that `unwrap_err()` a `load_layers_ext` result.
impl std::fmt::Debug for LoadedLayers {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LoadedLayers")
            .field("user", &self.user.1)
            .field("user_parents", &self.user_parents)
            .field("repo", &self.repo.1)
            .field("repo_parents", &self.repo_parents)
            .field("sidecar", &self.sidecar.1)
            .field("sidecar_parents", &self.sidecar_parents)
            .finish()
    }
}

impl LoadedLayers {
    /// Fold an in-repo chain the caller loaded itself into the set — the
    /// `status` path loads the repo layer on its own so its acceptance
    /// verdict and the merge it prints come from the same bytes.
    pub(crate) fn with_repo_chain(mut self, chain: ChainLoaded) -> LoadedLayers {
        self.repo = (chain.config, chain.top);
        self.repo_parents = chain.parents;
        self.repo_files = chain.files;
        self
    }

    /// The loaded layers as [`merge_layers`] consumes them, in
    /// precedence order — the repo layer always present (empty when
    /// the caller named no repo config).
    pub fn layers(&self) -> LayerSet {
        LayerSet::new(
            (&self.user.1, self.user.0.clone()),
            Some((&self.repo.1, self.repo.0.clone())),
            (&self.sidecar.1, self.sidecar.0.clone()),
        )
    }
}

/// One layer's configuration, folded from its whole parent chain
/// (docs/design/config.md D29): [`ChainLoaded::config`] behaves exactly
/// like a single-file layer — `merge` and every consumer downstream stay
/// untouched — while [`ChainLoaded::parents`] records which files took
/// part, in load order.
pub struct ChainLoaded {
    pub config: Config,
    /// The chain's own file, the path the caller named (not canonicalized
    /// — `LoadedLayers` passes it on to `merge` verbatim).
    pub top: PathBuf,
    /// The text of [`Self::top`] exactly as THIS load read it — empty
    /// when the file was absent. Consumers that must derive facts from
    /// the same bytes the load parsed (the acceptance verdict's digest)
    /// reuse this instead of reading the file a second time.
    pub top_text: String,
    /// The chain's ancestors in load order: the deepest ancestor first,
    /// the top's own parent last — the sequence the files were read in.
    /// Empty when the top file names no parent.
    pub parents: Vec<PathBuf>,
    /// Every file of the chain with its OWN parsed config, in load order
    /// — ancestors first, the top file LAST. The fold collapses the
    /// configs into [`Self::config`], but attribution consumers (the
    /// credential offences, the report) must name the file that WROTE a
    /// key, not the top file that inherited it.
    pub files: Vec<(PathBuf, Config)>,
}

// Required by the tests that `unwrap_err()` a chain load.
impl std::fmt::Debug for ChainLoaded {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ChainLoaded")
            .field("top", &self.top)
            .field("parents", &self.parents)
            .finish()
    }
}

/// Load one layer WITH its parent chain (docs/design/config.md D29):
/// the top file's `parent` names another TOML loaded directly before
/// itself, chains are supported, and the same overwrite rules apply
/// between every adjacent (ancestor, child) pair as between the user
/// config and the sidecar — the child may tighten, never widen, and may
/// not override a key the ancestor set.
///
/// An absent top file is the all-defaults layer with no chain (the
/// existing `load_optional` rule); an explicitly NAMED parent that is
/// missing, unreadable or schema-broken is a hard error — unlike the
/// absent base layer, a parent is referenced, so its absence is a
/// broken reference, not an empty layer.
///
/// `repo_root` enables the D3 containment refusal: a parent whose
/// canonical path is inside the repo is content the sandbox can write,
/// so it must not decide the configuration. `None` skips the check
/// (the caller has no repo context); a `repo_root` that cannot be
/// canonicalized skips it too — never a false refusal.
pub fn load_layer_chain(
    start: &Path,
    layer: &str,
    home: &Path,
    repo_root: Option<&Path>,
) -> Result<ChainLoaded, Error> {
    if !start.exists() {
        return Ok(ChainLoaded {
            config: Config::default(),
            top: start.to_path_buf(),
            top_text: String::new(),
            parents: Vec::new(),
            files: Vec::new(),
        });
    }
    // The walk is ITERATIVE: a chain may be arbitrarily deep, and a
    // recursive walk would overflow the stack on a maliciously long
    // one before any cycle detection could even run.
    let mut walk: Vec<(Config, PathBuf)> = Vec::new();
    // Cycle detection by CANONICAL path: the same file reached through
    // two spellings (a symlink, `..`) is still the same file, and the
    // seen-set is per chain — the same file may legally appear in BOTH
    // chains (a sidecar parent pointing at the user config's parent
    // shares it, without being a cycle).
    let mut seen: Vec<PathBuf> = Vec::new();
    let repo_canon = repo_root.and_then(|r| std::fs::canonicalize(r).ok());
    let mut current = start.to_path_buf();
    let mut top_text = String::new();
    loop {
        let canon = std::fs::canonicalize(&current).map_err(|e| {
            Error::Load(format!(
                "{} ({} config): cannot canonicalize: {e}",
                current.display(),
                layer
            ))
        })?;
        if seen.contains(&canon) {
            let mut chain: Vec<String> = seen.iter().map(|p| p.display().to_string()).collect();
            chain.push(canon.display().to_string());
            return Err(Error::Load(format!(
                "{} ({} config): parent chain is a cycle: {} — every parent is loaded before its child, so a file cannot be its own ancestor (docs/design/config.md D29)",
                current.display(),
                layer,
                chain.join(" -> ")
            )));
        }
        seen.push(canon);
        let (mut cfg, text) = load_optional(&current, layer)?;
        if current.as_path() == start {
            top_text = text;
        }
        // Per-file facts are preserved during the fold: a parent's
        // RELATIVE paths resolve against the parent's own directory,
        // not the top file's — so each file's mounts and git-dirs are
        // canonicalized HERE, against the file being read. merge()
        // canonicalizes again, idempotently for absolute paths.
        cfg.mounts = canonicalize_layer(&cfg, &current, home)?
            .into_iter()
            .map(|(canon, m)| Mount {
                path: canon.to_string_lossy().into_owned(),
                dest: m.dest,
                mode: m.mode,
                file: m.file,
                deny_paths: m.deny_paths,
            })
            .collect();
        cfg.git_dirs = canonicalize_git_dirs(&cfg, &current, home)?
            .into_iter()
            .map(|p| p.to_string_lossy().into_owned())
            .collect();
        let parent_raw = cfg.parent.take();
        walk.push((cfg, current.clone()));
        match parent_raw {
            Some(raw) => {
                let dir = current.parent().unwrap_or(Path::new("."));
                let resolved = resolve_path(&raw, home, dir);
                let parent_canon = std::fs::canonicalize(&resolved).map_err(|e| {
                    Error::Load(format!(
                        "{} ({} config): parent `{}` cannot be resolved (resolved to {}: {e}) — an explicitly named parent must exist and be readable, unlike the absent base layer (docs/design/config.md D29)",
                        current.display(),
                        layer,
                        raw,
                        resolved.display()
                    ))
                })?;
                if let Some(root) = &repo_canon {
                    if parent_canon.starts_with(root) {
                        return Err(Error::Load(format!(
                            "{} ({} config): parent {} is inside the repository {} — the sandbox can write the repo, so repo content must not decide the configuration (docs/design/config.md D3, D29)",
                            current.display(),
                            layer,
                            parent_canon.display(),
                            root.display()
                        )));
                    }
                }
                current = parent_canon;
            }
            None => break,
        }
    }
    // The walk collected child -> ancestor; the LOAD order is the
    // reverse, and the fold must follow the load order.
    walk.reverse();
    let top = walk.last().expect("start exists").1.clone();
    let parents = walk[..walk.len() - 1]
        .iter()
        .map(|(_, p)| p.clone())
        .collect();
    let files = walk
        .iter()
        .map(|(cfg, p)| (p.clone(), cfg.clone()))
        .collect();
    let mut iter = walk.into_iter();
    let (mut folded, mut earlier_file) = iter.next().expect("start exists");
    for (cfg, file) in iter {
        folded = fold_two(folded, cfg, &earlier_file, &file)?;
        earlier_file = file;
    }
    Ok(ChainLoaded {
        config: folded,
        top,
        top_text,
        parents,
        files,
    })
}

/// The user config path (docs/design/config.md D6): `$XDG_CONFIG_HOME` if
/// set (a non-absolute value is treated as unset, per the XDG base-dir
/// spec), otherwise `~/.config`.
///
/// Public because [`load_layers_ext`] is not the only reader: `mysbx init`
/// copies the user layer's `multiplexer` into the sidecar template
/// (config.md D17) and must resolve the very same path — a second,
/// hand-written `$XDG_CONFIG_HOME` fallback would be a bug waiting to
/// diverge.
pub fn user_config_path(home: &Path, xdg_config_home: Option<&str>) -> PathBuf {
    match xdg_config_home {
        Some(x) if !x.is_empty() && Path::new(x).is_absolute() => {
            Path::new(x).join("mysbx").join("config.toml")
        }
        _ => home.join(".config").join("mysbx").join("config.toml"),
    }
}

/// Load one layer; an absent file yields the all-defaults config. Any
/// other I/O error, and any schema or TOML error, is a hard error that
/// names the file.
fn load_optional(path: &Path, layer: &str) -> Result<(Config, String), Error> {
    match std::fs::read_to_string(path) {
        Ok(text) => Config::parse(&text)
            .map(|config| (config, text))
            .map_err(|e| Error::Load(format!("{} ({} config): {e}", path.display(), layer))),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            Ok((Config::default(), String::new()))
        }
        Err(e) => Err(Error::Load(format!(
            "{} ({} config): cannot read: {e}",
            path.display(),
            layer
        ))),
    }
}

/// Resolve one `[[mounts]]` path as written into an absolute host path
/// (docs/design/config.md D8):
///
/// - `~/…` → against `home` (the invoking user's home; every layer sees
///   the same one),
/// - relative → against `config_dir`, the directory of the config file
///   that declared the path,
/// - absolute → unchanged.
///
/// The result is not canonicalized yet (`..` and symlinks survive); that
/// is the caller's next step.
fn resolve_path(raw: &str, home: &Path, config_dir: &Path) -> PathBuf {
    if let Some(rest) = raw.strip_prefix("~/") {
        // `~/` alone cannot occur: the parser rejects every `~` spelling
        // but the `~/` prefix (config.rs).
        home.join(rest)
    } else if Path::new(raw).is_absolute() {
        PathBuf::from(raw)
    } else {
        config_dir.join(raw)
    }
}

/// Resolve and canonicalize every `[[mounts]]` path of one layer,
/// eagerly, failing on a missing path (docs/design/config.md D8); the
/// error points at the file that wrote the path, so it is produced
/// before the merge starts.
///
/// Relative paths resolve against `file`'s own directory — the per-layer
/// rule: the sidecar's `../secrets` is relative to `<repo>.mysbx/`, never
/// to the user config's directory.
///
/// `dest` is deliberately NOT canonicalized: it is an in-sandbox path,
/// so canonicalizing it against the host filesystem would be wrong. Do
/// not "fix" this.
fn canonicalize_layer(
    cfg: &Config,
    file: &Path,
    home: &Path,
) -> Result<Vec<(PathBuf, Mount)>, Error> {
    let config_dir = file.parent().unwrap_or(Path::new("."));
    cfg.mounts
        .iter()
        .enumerate()
        .map(|(i, m)| {
            let resolved = resolve_path(&m.path, home, config_dir);
            let canon = std::fs::canonicalize(&resolved).map_err(|e| Error::Canonicalize {
                file: file.to_owned(),
                key: format!("[[mounts]] #{}", i + 1),
                raw: m.path.clone(),
                path: resolved.clone(),
                source: e.to_string(),
            })?;
            // The source KIND travels with the canonicalized path (bd
            // myconfig-2pv): directory versus single file decides the
            // nono grant flag later. Symlinks are already resolved by
            // the canonicalize, so metadata reports the real target's
            // kind — a mount never grants a thing it does not bind.
            let is_file = std::fs::symlink_metadata(&canon)
                .map(|md| !md.is_dir())
                .unwrap_or(false);
            let mut m = m.clone();
            m.file = is_file;
            // The row's `deny-paths` vetoes (config.md D37): the same
            // D8 treatment as the row's own path — resolved against
            // this layer's directory and canonicalized — plus the
            // containment rule: a veto outside the row's source can
            // never bind, so it is a hard error here, in the layer
            // that wrote it, rather than a silent no-op later.
            m.deny_paths = m
                .deny_paths
                .iter()
                .enumerate()
                .map(|(j, raw)| {
                    let at = format!("[[mounts]] #{}: deny-paths #{}", i + 1, j + 1);
                    let resolved = resolve_path(raw, home, config_dir);
                    let canon_denied =
                        std::fs::canonicalize(&resolved).map_err(|e| Error::Canonicalize {
                            file: file.to_owned(),
                            key: at.clone(),
                            raw: raw.clone(),
                            path: resolved.clone(),
                            source: e.to_string(),
                        })?;
                    if !canon_denied.starts_with(&canon) {
                        return Err(Error::DenyPathOutsideMount {
                            file: file.to_owned(),
                            raw: raw.clone(),
                            mount: canon.clone(),
                            resolved: canon_denied,
                        });
                    }
                    Ok(canon_denied.to_string_lossy().into_owned())
                })
                .collect::<Result<Vec<String>, Error>>()?;
            Ok((canon, m))
        })
        .collect()
}

/// Resolve and canonicalize one layer's `git-dirs` approval entries
/// (review-2 item 1) — same D8 treatment as `[[mounts]]` paths: `~/…`
/// expands against `home`, relative resolves against the config file's
/// own directory, and a path that does not resolve is a hard error
/// naming the file that wrote it.
fn canonicalize_git_dirs(cfg: &Config, file: &Path, home: &Path) -> Result<Vec<PathBuf>, Error> {
    let config_dir = file.parent().unwrap_or(Path::new("."));
    cfg.git_dirs
        .iter()
        .enumerate()
        .map(|(i, raw)| {
            let resolved = resolve_path(raw, home, config_dir);
            std::fs::canonicalize(&resolved).map_err(|e| Error::Canonicalize {
                file: file.to_owned(),
                key: format!("git-dirs #{}", i + 1),
                raw: raw.clone(),
                path: resolved.clone(),
                source: e.to_string(),
            })
        })
        .collect()
}

/// Which configuration layer a [`Layer`] plays (docs/design/config.md
/// D6: user, then the in-repo config, then the sidecar).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayerName {
    /// `$XDG_CONFIG_HOME/mysbx/config.toml` (or `~/.config/mysbx/…`).
    User,
    /// The in-repo `<repo>/.mysbx/config.toml` layer.
    Repo,
    /// The sidecar `<repo>.mysbx/config.toml` — or the `--config`
    /// override, which keeps its role and name (cli.md D31).
    Sidecar,
}

impl LayerName {
    /// The role's phrase as the EARLIER layer of a violation — what
    /// the refusal messages splice in after "the".
    fn earlier_phrase(self) -> &'static str {
        match self {
            LayerName::User => "user config",
            LayerName::Repo => "repo config",
            LayerName::Sidecar => "sidecar",
        }
    }

    /// The role's phrase as the LATER (violating) layer, the subject
    /// of the rule sentence. The user layer is never a violator: it
    /// is the first layer, and nothing precedes it to override.
    fn later_phrase(self) -> &'static str {
        match self {
            LayerName::User => "the user config",
            LayerName::Repo => "the in-repo config",
            LayerName::Sidecar => "the sidecar",
        }
    }
}

/// One configuration layer: the role it plays, the file it was
/// loaded from (named in every violation message, D8), its config.
#[derive(Debug, Clone)]
pub struct Layer {
    pub name: LayerName,
    pub file: PathBuf,
    pub config: Config,
}

impl Layer {
    pub fn new(name: LayerName, file: impl AsRef<Path>, config: Config) -> Layer {
        Layer {
            name,
            file: file.as_ref().to_path_buf(),
            config,
        }
    }
}

/// The three layers [`merge_layers`] merges, in position: the user
/// config, the in-repo config (optional — an absent repo layer
/// contributes nothing), and the sidecar. A struct instead of a slice
/// fixes the layer count: no length to miscount, no slot to leave
/// empty by accident.
#[derive(Debug, Clone)]
pub struct LayerSet {
    pub user: Layer,
    /// The in-repo layer; `None` when the caller named no repo config.
    pub repo: Option<Layer>,
    pub sidecar: Layer,
}

impl LayerSet {
    /// Build the set from (file, config) pairs, assigning each layer
    /// its [`LayerName`] from its position — the names
    /// [`merge_layers`] attributes messages by. A caller building the
    /// struct directly must set `Layer.name` itself (only the
    /// debug_asserts notice a wrong one).
    pub fn new(
        user: (impl AsRef<Path>, Config),
        repo: Option<(impl AsRef<Path>, Config)>,
        sidecar: (impl AsRef<Path>, Config),
    ) -> LayerSet {
        let (user_file, user_config) = user;
        let (sidecar_file, sidecar_config) = sidecar;
        LayerSet {
            user: Layer::new(LayerName::User, user_file, user_config),
            repo: repo.map(|(file, config)| Layer::new(LayerName::Repo, file, config)),
            sidecar: Layer::new(LayerName::Sidecar, sidecar_file, sidecar_config),
        }
    }

    /// The "user layer only" set: the user config, no repo layer,
    /// and an empty sidecar (defaults) sharing the user's file path.
    pub fn user_only(file: impl AsRef<Path>, config: Config) -> LayerSet {
        LayerSet::new(
            (file.as_ref(), config),
            None::<(&Path, Config)>,
            (file.as_ref(), Config::default()),
        )
    }
}

/// The layer pairs the narrowing rules (`network`/`nested-virt`)
/// compare, in the order the refusals were written: (user, repo),
/// (repo, sidecar), (user, sidecar). The order is BEHAVIOR: the
/// first pair in this order that widens is the one that errors, and
/// its message names that pair's two files — a fold over adjacent
/// pairs alone would answer some inputs with a different message.
const NARROWING_PAIRS: [(usize, usize); 3] = [(0, 1), (1, 2), (0, 2)];

/// One `[table]` key-family of the override rule — `[env]` or
/// `[nix]`: they share the rule, differing only in the message
/// spelling and the noun the refusal names.
#[derive(Clone, Copy)]
enum KeyTable {
    Env,
    Nix,
}

impl KeyTable {
    /// The table's message spelling and the noun the refusal names.
    fn table_and_noun(self) -> (&'static str, &'static str) {
        match self {
            KeyTable::Env => ("env", "variables"),
            KeyTable::Nix => ("nix", "settings"),
        }
    }

    fn of(self, config: &Config) -> &BTreeMap<String, String> {
        match self {
            KeyTable::Env => &config.env,
            KeyTable::Nix => &config.nix,
        }
    }

    /// The [`Error::EnvOverride`] key spelling: the bare key for
    /// `[env]`, the `nix.`-qualified key for `[nix]`.
    fn error_key(self, key: &str) -> String {
        match self {
            KeyTable::Env => key.to_owned(),
            KeyTable::Nix => format!("nix.{key}"),
        }
    }
}

/// The `[env]`/`[nix]` override rule (module docs: the sidecar-over-
/// repo asymmetry), written once for every later layer: a USER-set
/// key is unoverridable; a repo-set key is overridable by the
/// sidecar. Returns the merged map, user keys first.
fn merge_key_table(
    user: &Layer,
    later: &[&Layer],
    table: KeyTable,
) -> Result<BTreeMap<String, String>, Error> {
    let user_table = table.of(&user.config);
    let mut merged = user_table.clone();
    for layer in later {
        for (key, value) in table.of(&layer.config) {
            if let Some(user_value) = user_table.get(key) {
                let (name, noun) = table.table_and_noun();
                // The sidecar's refusals carry the D7 citation; the
                // repo layer's refusal does not — the wording the
                // tests assert.
                let note = match layer.name {
                    LayerName::Sidecar => " (docs/design/config.md D7)",
                    _ => "",
                };
                return Err(Error::EnvOverride {
                    key: table.error_key(key),
                    message: format!(
                        "{}: [{name}] {key} = {value:?} overrides the user config {}, which sets it to {user_value:?} — {} may introduce new {noun} but must not override user-set ones{note}",
                        layer.file.display(),
                        user.file.display(),
                        layer.name.later_phrase(),
                    ),
                });
            }
        }
        merged.extend(
            table
                .of(&layer.config)
                .iter()
                .map(|(k, v)| (k.clone(), v.clone())),
        );
    }
    Ok(merged)
}

/// The scalar-layer rule (backend, profile, multiplexer, display,
/// memory, scratch_size, cpus, pids-limit, store, default-agent,
/// must-use-session): the LATER layer wins where it decided —
/// `sidecar.or(repo).or(user)`. No narrowing rule: these keys grant
/// no host access (cli.md D7, config.md D17, D18, D23, D30, D32,
/// D35), so a disagreement is resolved, never refused. `None` when
/// no layer decided — the per-key default is applied at the field.
fn layer_decision<'a, T>(
    layers: [&'a Layer; 3],
    get: impl Fn(&'a Config) -> Option<&'a T>,
) -> Option<&'a T> {
    layers.iter().rev().filter_map(|l| get(&l.config)).next()
}

/// The D15 concatenating-list fold (bd myconfig-97ue): user layer
/// first, later layers' entries added, duplicates dropped keeping the
/// FIRST occurrence; a later layer may only ADD (narrow), never
/// remove.
fn fold_list<T: Clone + PartialEq>(layers: [&Layer; 3], get: impl Fn(&Config) -> &[T]) -> Vec<T> {
    layers
        .iter()
        .fold(Vec::new(), |acc, l| dedupe_first_wins(&acc, get(&l.config)))
}

/// Merge the layers (docs/design/config.md D6, D7).
///
/// `set` is the layers in precedence order: user, repo (optional —
/// an absent repo layer contributes nothing, so every key resolves
/// exactly as the two-layer merge did), sidecar. Each layer carries
/// the path it was loaded from; the paths appear in every violation
/// message so the user can see which file to fix.
///
/// Any file may be absent (then that layer contributes nothing) —
/// absence was already turned into the empty default layer by
/// `load_layers_ext`. An absent user config is NOT a restriction on the
/// sidecar: it declares its mounts by itself (D7).
///
/// `home` is the invoking user's home, used to expand `~/…` paths in
/// *all* layers; relative paths resolve against each layer's own config
/// file directory (see the module docs).
pub fn merge_layers(set: LayerSet, home: &Path) -> Result<Merged, Error> {
    // The empty repo layer an absent repo config stands in for: the
    // default config with the nominal empty path.
    let empty_repo = Layer::new(LayerName::Repo, PathBuf::new(), Config::default());
    let repo = set.repo.as_ref().unwrap_or(&empty_repo);
    let three: [&Layer; 3] = [&set.user, repo, &set.sidecar];
    // Pair ordering, git-dirs approval exclusion and the empty-layer
    // slot are positional while the message phrasing comes from
    // `Layer.name`: a mis-ordered caller must fail loudly in debug
    // builds instead of silently mis-attributing messages.
    debug_assert_eq!(set.user.name, LayerName::User);
    debug_assert_eq!(repo.name, LayerName::Repo);
    debug_assert_eq!(set.sidecar.name, LayerName::Sidecar);

    // D8: resolve and canonicalize every path eagerly, before the
    // merge, so error messages point at the layer that wrote the
    // path — one pass over the layers, in layer order.
    let mut canon_mounts = Vec::with_capacity(three.len());
    for layer in three {
        canon_mounts.push(canonicalize_layer(&layer.config, &layer.file, home)?);
    }

    // git-dirs (review-2 item 1): the USER and SIDECAR layers join
    // the approval set, in layer order. The repo layer's entries get
    // the same D8 validation (a dangling entry is a hard error
    // naming the file) but are validated LAST and do NOT join the
    // approval set: repo-writable content must not be able to grant
    // its own `.git` binds (see `Merged::git_dirs`).
    let mut approved_git_dirs = Vec::new();
    for layer in [three[0], three[2]] {
        approved_git_dirs.extend(canonicalize_git_dirs(&layer.config, &layer.file, home)?);
    }
    canonicalize_git_dirs(&three[1].config, &three[1].file, home)?;

    // review-3 item 4: the host home is not mounted — not whole, not
    // through an ancestor. `HOME` inside the sandbox is a fresh tmpfs
    // and the report literally says the host home is not mounted
    // (config.md D14); a `path = "~/"` (or a source containing the
    // home, like `/home`) would make that claim false in any
    // layer — this runs on ALL layers, because a user-config entry
    // is just as capable of breaking the report's truth as a sidecar
    // one. The comparison must be canonicalized on BOTH sides: the
    // caller passes the raw `$HOME` value, which may be a symlink
    // (`/var/usrhome` → `/home/mhuber`), while a `~/` source
    // canonicalizes to the real directory — comparing against the
    // raw value would let a whole-home grant slip past. If `home`
    // itself cannot be canonicalized (a stale `$HOME`), compare
    // against the raw value: the sources are canonical either way, so
    // only the exotic symlinked-home case narrows, never widens.
    let home_canon = std::fs::canonicalize(home).unwrap_or_else(|_| home.to_path_buf());
    for (canon, _m) in canon_mounts.iter().flatten() {
        check_home_exposure(canon, &home_canon)?;
    }

    // network (docs/design/config.md D20; the `public` value, bd
    // myconfig-fvi, sits in the order's middle): ONE key with four
    // values ordered `none < proxy-only < public < shared`. ONE rule
    // over the layer pairs ([`NARROWING_PAIRS`]): a later layer may
    // tighten, never widen an EARLIER layer's decision — a widening
    // is the `NetworkUpgrade` hard error, the message naming the
    // actual file pair. A layer that does not mention `network`
    // decided nothing (`None`), so the shared default is applied
    // AFTER the layers, never inside one.
    for (i, j) in NARROWING_PAIRS {
        let (earlier, later) = (three[i], three[j]);
        if let (Some(earlier_net), Some(later_net)) = (earlier.config.network, later.config.network)
        {
            if later_net > earlier_net {
                return Err(Error::NetworkUpgrade {
                    message: format!(
                        "{}: network = \"{}\" widens the network the {} {} set to \"{}\" — {} may tighten the network, never widen it (docs/design/config.md D20)",
                        later.file.display(),
                        later_net,
                        earlier.name.earlier_phrase(),
                        earlier.file.display(),
                        earlier_net,
                        later.name.later_phrase(),
                    ),
                });
            }
        }
    }
    let network = three
        .iter()
        .filter_map(|l| l.config.network)
        .min()
        .unwrap_or(Network::Shared);

    // nested-virt (docs/design/config.md D27): the SAME layer rule
    // as `network` over the SAME pairs — an earlier layer's `false`
    // is a deny no later layer may lift (re-enabling is the
    // NestedVirtUpgrade hard error), an omitted layer decided
    // nothing, and otherwise any layer may enable it. The
    // off-by-default of D27 applies AFTER the layers, never inside
    // one — exactly like `network`'s shared.
    for (i, j) in NARROWING_PAIRS {
        let (earlier, later) = (three[i], three[j]);
        if earlier.config.nested_virt == Some(false) && later.config.nested_virt == Some(true) {
            return Err(Error::NestedVirtUpgrade {
                message: format!(
                    "{}: nested-virt = true re-enables the nested virtualization the {} {} denied with `nested-virt = false` — {} may deny it, never re-enable it (docs/design/config.md D27)",
                    later.file.display(),
                    earlier.name.earlier_phrase(),
                    earlier.file.display(),
                    later.name.later_phrase(),
                ),
            });
        }
    }
    let nested_virt = three.iter().any(|l| l.config.nested_virt == Some(true));

    // env + nix: the override rule, once per key-family
    // ([`merge_key_table`]) — user layer first, the repo and sidecar
    // layers checked against the USER map and extending it in order.
    let env = merge_key_table(three[0], &three[1..], KeyTable::Env)?;
    let nix = merge_key_table(three[0], &three[1..], KeyTable::Nix)?;

    // mounts: every layer declares directly (D7 — the sidecar is
    // trusted), so they simply concatenate. Mount order is argv
    // order; user mounts keep their order, the repo mounts follow,
    // then the sidecar mounts in their order — no sorting, no
    // deduplication, so when layers name the same path the later
    // bind wins inside the sandbox. All stored paths are the
    // canonicalized ones (D8): what gets mounted is what the path
    // resolves to.
    let mounts: Vec<Mount> = canon_mounts
        .iter()
        .flatten()
        .map(|(canon, m)| Mount {
            path: canon.to_string_lossy().into_owned(),
            dest: m.dest.clone(),
            mode: m.mode,
            file: m.file,
            deny_paths: m.deny_paths.clone(),
        })
        .collect();

    // The concatenating list families — the D15 fold ([`fold_list`],
    // bd myconfig-97ue): user layer first, duplicates dropped
    // keeping the FIRST occurrence; a later layer may only ADD
    // (narrow), never remove.
    //
    // - state-dirs (D15): unlike mounts a repeated entry is NOT two
    //   binds — the two would target the same sidecar directory
    //   twice. The entries carry no host paths (the parser rejected
    //   every ambiguous spelling), so nothing canonicalizes here.
    // - forward-env: environment variable NAMES, additive onto the
    //   built-in default (`FORWARDED_ENV_VARS`, lib.rs) at launch,
    //   never a replacement.
    // - allow-domains / connect-ports / listen-ports (bd
    //   myconfig-mo3.1): backend-agnostic — enforcement (or the
    //   refusal of a backend that cannot enforce the policy) happens
    //   in the pipeline, not in the merge.
    // - masked / protected (config.md D37): the hygiene sets; mask
    //   wins over protect, and repo-side configuration cannot lift a
    //   host-wide mask.
    let state_dirs = fold_list(three, |c| &c.state_dirs);
    let forward_env = fold_list(three, |c| &c.forward_env);
    let allow_domains = fold_list(three, |c| &c.allow_domains);
    let connect_ports = fold_list(three, |c| &c.connect_ports);
    let listen_ports = fold_list(three, |c| &c.listen_ports);
    let masked = fold_list(three, |c| &c.masked);
    let protected = fold_list(three, |c| &c.protected);

    // host-services (docs/design/config.md D34, bd myconfig-db56):
    // the D15 rule — user layer first, later layers add, dedupe by
    // NAME keeping the first occurrence. A name in TWO layers with
    // different ports is a REFUSAL, not a first-win: the disagreement
    // is over one selector, and either resolution would silently drop
    // a row the operator wrote. The layers feed the same
    // conflict-checking accumulation in order (rows attributed to the
    // file that wrote them, so the refusal names both files), so every
    // accumulated row is conflict-checked exactly as before.
    let host_services: Vec<HostServiceRow> = three
        .iter()
        .try_fold(Vec::new(), |acc, l| {
            let later_rows: Vec<(HostServiceRow, PathBuf)> = l
                .config
                .host_services
                .iter()
                .map(|r| (r.clone(), l.file.clone()))
                .collect();
            merge_host_services(&acc, &later_rows)
        })?
        .into_iter()
        .map(|(row, _file)| row)
        .collect();

    Ok(Merged {
        // backend (cli.md D7: never auto-detected) and every other
        // scalar: the later layer wins where it decided
        // ([`layer_decision`]); `Merged`'s field docs carry each key's
        // rationale.
        backend: layer_decision(three, |c| c.backend.as_ref()).cloned(),
        network,
        nested_virt,
        multiplexer: layer_decision(three, |c| c.multiplexer.as_ref())
            .copied()
            .unwrap_or(Multiplexer::None),
        display: layer_decision(three, |c| c.display.as_ref())
            .copied()
            .unwrap_or(Display::Off),
        mounts,
        env,
        nix,
        git_dirs: approved_git_dirs,
        state_dirs,
        forward_env,
        allow_domains,
        connect_ports,
        listen_ports,
        host_services,
        memory: layer_decision(three, |c| c.memory.as_ref()).cloned(),
        scratch_size: layer_decision(three, |c| c.scratch_size.as_ref()).cloned(),
        cpus: layer_decision(three, |c| c.cpus.as_ref()).cloned(),
        pids_limit: layer_decision(three, |c| c.pids_limit.as_ref()).copied(),
        store: layer_decision(three, |c| c.store.as_ref()).copied(),
        profile: layer_decision(three, |c| c.profile.as_ref()).cloned(),
        default_agent: layer_decision(three, |c| c.default_agent.as_ref()).cloned(),
        must_use_session: layer_decision(three, |c| c.must_use_session.as_ref())
            .copied()
            .unwrap_or(false),
        masked,
        protected,
        // The provenance of the merged hygiene sets (PR-119 round-2
        // D): the user layer's marker, invalidated the moment a
        // later layer declared a hygiene entry of its own — the seed
        // cannot absorb a repo's explicit narrowing.
        hygiene_default: three[0].config.hygiene_default
            && three[1..]
                .iter()
                .all(|l| l.config.masked.is_empty() && l.config.protected.is_empty()),
    })
}

/// Concatenate two layers' list entries with the D15 rule (bd
/// myconfig-97ue): earlier layer first, later layer's entries
/// added, dedup keeping the FIRST occurrence, so a later layer may
/// only ADD (narrow), never remove. One fold serves every
/// concatenating family (`state-dirs`, `forward-env`,
/// `allow-domains`, `connect-ports`, `listen-ports`, `masked`,
/// `protected`), in [`merge_layers`] via [`fold_list`] and in the
/// two-layer [`fold_two`]. The hygiene entries are workspace-relative
/// paths the parser validated, so nothing canonicalizes against the
/// host here (the same no-op as `state-dirs`).
fn dedupe_first_wins<T: PartialEq + Clone>(earlier: &[T], later: &[T]) -> Vec<T> {
    let mut seen: Vec<T> = Vec::new();
    earlier
        .iter()
        .chain(later.iter())
        .filter(|e| {
            if seen.contains(e) {
                false
            } else {
                seen.push((*e).clone());
                true
            }
        })
        .cloned()
        .collect()
}

/// Resolve, canonicalize and validate one host path of a run flag
/// (`--ro <path>` / `--rw <path>`, cli.md D16): the same D8 treatment
/// a `[[mounts]]` path gets — `~/…` expands against `home`, a relative
/// path resolves against `cwd` (the directory the operator typed
/// the command in; a config file resolves against its own directory,
/// and the command line's "own directory" is the cwd), and the result
/// must exist and canonicalize. `key` is the flag spelling used in
/// the error message.
/// The home-exposure refusal (review-3 item 4) applies to the command
/// line exactly as it applies to either config layer: a flag that
/// re-exposes the host home would falsify the same report line.
pub fn resolve_cli_path(raw: &str, flag: &str, home: &Path, cwd: &Path) -> Result<PathBuf, Error> {
    let resolved = expand_cli_path(raw, home, cwd);
    let canon = std::fs::canonicalize(&resolved).map_err(|e| Error::Canonicalize {
        file: cwd.to_owned(),
        key: flag.to_owned(),
        raw: raw.to_owned(),
        path: resolved.clone(),
        source: e.to_string(),
    })?;
    let home_canon = std::fs::canonicalize(home).unwrap_or_else(|_| home.to_path_buf());
    check_home_exposure(&canon, &home_canon)?;
    Ok(canon)
}

/// The `~/…` / relative / absolute spelling shared by
/// [`resolve_cli_path`] and [`resolve_cli_new_path`].
fn expand_cli_path(raw: &str, home: &Path, cwd: &Path) -> PathBuf {
    if let Some(rest) = raw.strip_prefix("~/") {
        home.join(rest)
    } else if Path::new(raw).is_absolute() {
        PathBuf::from(raw)
    } else {
        cwd.join(raw)
    }
}

/// Resolve a run-flag path that is allowed NOT to exist yet — the
/// `--dir` of a task names an output directory the run creates on
/// demand (task.md T2). The longest existing ancestor is canonicalized
/// and the missing remainder is carried as literal components, so the
/// final path is what `create_dir_all` would produce and the caller's
/// lexical checks (the protected-destination refusal, the overlap
/// comparison) see the exact target. The home-exposure refusal applies
/// to that final path like it does to an existing one.
pub fn resolve_cli_new_path(
    raw: &str,
    flag: &str,
    home: &Path,
    cwd: &Path,
) -> Result<PathBuf, Error> {
    let resolved = expand_cli_path(raw, home, cwd);
    let mut prefix = resolved.clone();
    let mut suffix: Vec<std::ffi::OsString> = Vec::new();
    let canonical = loop {
        match std::fs::canonicalize(&prefix) {
            Ok(canonical) => break canonical,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                let Some(name) = prefix.file_name().map(|n| n.to_owned()) else {
                    return Err(Error::Canonicalize {
                        file: cwd.to_owned(),
                        key: flag.to_owned(),
                        raw: raw.to_owned(),
                        path: resolved.clone(),
                        source: e.to_string(),
                    });
                };
                suffix.push(name);
                prefix.pop();
            }
            Err(e) => {
                return Err(Error::Canonicalize {
                    file: cwd.to_owned(),
                    key: flag.to_owned(),
                    raw: raw.to_owned(),
                    path: resolved.clone(),
                    source: e.to_string(),
                });
            }
        }
    };
    let full = suffix.iter().rev().fold(canonical, |mut path, name| {
        path.push(name);
        path
    });
    let home_canon = std::fs::canonicalize(home).unwrap_or_else(|_| home.to_path_buf());
    check_home_exposure(&full, &home_canon)?;
    Ok(full)
}

/// The home-exposure refusal shared by the merge and [`resolve_cli_path`]:
/// a mount source may neither be the invoking user's home directory nor
/// contain it (review-3 item 4, config.md D14). `home_canon` must be
/// canonicalized (or the raw value when that failed — see `merge`).
fn check_home_exposure(source: &Path, home_canon: &Path) -> Result<(), Error> {
    if source == home_canon {
        return Err(Error::HomeExposed {
            source: source.to_path_buf(),
            relation: HomeRelation::Equal,
        });
    }
    if home_canon.starts_with(source) {
        return Err(Error::HomeExposed {
            source: source.to_path_buf(),
            relation: HomeRelation::Contains,
        });
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::Network;
    use crate::config::{Config, Mode};

    /// A fresh temporary directory per test; hand-rolled, the crate has
    /// no dependencies.
    fn tmpdir(name: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("mysbx-merge-test-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn cfg(toml: &str) -> Config {
        Config::parse(toml).unwrap()
    }

    /// Display-only file names for the error-message assertions; the
    /// tests call `merge` on parsed configs, not on real files.
    fn user_file() -> PathBuf {
        PathBuf::from("/tmp/fake-user-config.toml")
    }

    fn sidecar_file() -> PathBuf {
        PathBuf::from("/tmp/fake-repo.mysbx/config.toml")
    }

    /// The in-repo config layer's file name: distinct from
    /// the sidecar's so the error-message assertions can tell the two
    /// apart.
    fn repo_file() -> PathBuf {
        PathBuf::from("/tmp/fake-in-repo/.mysbx/config.toml")
    }

    /// The home for tests whose paths are all absolute: `~/` expansion
    /// must not be reachable there, so a path that does not exist makes
    /// an accidental expansion fail loudly.
    fn no_home() -> PathBuf {
        PathBuf::from("/nonexistent-home")
    }

    /// Build real directories under `base` (so canonicalization works)
    /// and return their canonical paths.
    fn dir(base: &Path, parts: &[&str]) -> PathBuf {
        let mut p = base.to_owned();
        for part in parts {
            p = p.join(part);
            std::fs::create_dir_all(&p).unwrap();
        }
        std::fs::canonicalize(&p).unwrap()
    }

    fn mount_toml(p: &Path, mode: &str) -> String {
        format!(
            "[[mounts]]\npath = \"{}\"\nmode = \"{mode}\"\n",
            p.display()
        )
    }

    /// The tests' historical argument shape, delegating to
    /// [`merge_layers`]; an absent repo layer is the empty default.
    fn merge(
        user: Config,
        repo: Option<(Config, &Path)>,
        sidecar: Config,
        user_file: &Path,
        sidecar_file: &Path,
        home: &Path,
    ) -> Result<Merged, Error> {
        merge_layers(
            LayerSet {
                user: Layer::new(LayerName::User, user_file, user),
                repo: repo.map(|(config, file)| Layer::new(LayerName::Repo, file, config)),
                sidecar: Layer::new(LayerName::Sidecar, sidecar_file, sidecar),
            },
            home,
        )
    }

    #[test]
    fn user_layer_path_failure_names_the_user_config() {
        // Eager canonicalization (D8) runs for the user layer itself: a
        // granted path that does not exist must fail with the USER config
        // named, before the merge even looks at the sidecar.
        let base = tmpdir("user-canon-fail");
        let ghost = base.join("does-not-exist");
        let e = merge(
            cfg(&mount_toml(&ghost, "ro")),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        match e {
            Error::Canonicalize {
                ref file, ref path, ..
            } => {
                assert_eq!(file, &user_file());
                assert_eq!(path, &ghost);
            }
            other => panic!("wrong error: {other}"),
        }
        assert!(e.to_string().contains("fake-user-config.toml"), "{e}");
    }

    #[test]
    fn sidecar_path_failure_names_the_sidecar() {
        // The layer that wrote a broken path is the layer that gets
        // blamed (D8); the merge never starts.
        let base = tmpdir("sidecar-canon-fail");
        let good = dir(&base, &["granted"]);
        let ghost = base.join("missing");
        let u = cfg(&mount_toml(&good, "rw"));
        let s = cfg(&mount_toml(&ghost, "ro"));
        let e = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        match e {
            Error::Canonicalize {
                ref file, ref path, ..
            } => {
                assert_eq!(file, &sidecar_file());
                assert_eq!(path, &ghost);
            }
            other => panic!("wrong error: {other}"),
        }
        assert!(e.to_string().contains("config.toml"), "{e}");
        assert!(!e.to_string().contains("not at or below"), "{e}");
    }

    #[test]
    fn identical_mount_in_both_layers_is_kept_twice() {
        // No deduplication: the same path in both layers is two binds,
        // in layer order (the later one wins inside the sandbox).
        let base = tmpdir("identical");
        let granted = dir(&base, &["some", "path"]);
        let u = cfg(&mount_toml(&granted, "rw"));
        let s = cfg(&mount_toml(&granted, "rw"));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert!(merged
            .mounts
            .iter()
            .all(|x| x.path == granted.to_string_lossy() && x.mode == Mode::Rw));
    }

    #[test]
    fn unrelated_sidecar_mounts_are_accepted() {
        // The trust change (D7): a sidecar mount needs no covering user
        // entry. Neither a sibling of a user mount nor a path in a
        // completely different tree is special — both are mounted.
        let base = tmpdir("unrelated");
        let user_mount = dir(&base, &["user-tree"]);
        let sibling = dir(&base, &["abc"]);
        let elsewhere = dir(&base, &["far", "away"]);

        let u = cfg(&mount_toml(&user_mount, "rw"));
        let stoml = mount_toml(&sibling, "ro") + &mount_toml(&elsewhere, "rw");
        let merged = merge(
            u,
            None,
            cfg(&stoml),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.mounts.len(), 3);
        assert_eq!(merged.mounts[1].path, sibling.to_string_lossy());
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
        assert_eq!(merged.mounts[2].path, elsewhere.to_string_lossy());
        assert_eq!(merged.mounts[2].mode, Mode::Rw);
    }

    #[test]
    fn deep_subpath_accepted() {
        let base = tmpdir("deep");
        let outer = dir(&base, &["home", "user"]);
        let deep = dir(&outer, &["data", "sub"]);
        let u = cfg(&mount_toml(&outer, "rw"));
        let s = cfg(&mount_toml(&deep, "ro"));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[1].path, deep.to_string_lossy());
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
    }

    #[test]
    fn sidecar_rw_needs_no_user_entry() {
        // The strongest form of the trust change: a sidecar `rw` mount
        // of a path the user config never mentions (not even ro) is a
        // valid configuration, not an "upgrade".
        let base = tmpdir("sidecar-rw");
        let readonly = dir(&base, &["ro-tree"]);
        let below = dir(&readonly, &["sub"]);

        let u = cfg(&mount_toml(&readonly, "ro"));
        let s = cfg(&mount_toml(&below, "rw"));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[0].mode, Mode::Ro);
        assert_eq!(merged.mounts[1].mode, Mode::Rw);
        assert_eq!(merged.mounts[1].path, below.to_string_lossy());
    }

    #[test]
    fn sidecar_ro_under_a_user_rw_mount_is_accepted() {
        let base = tmpdir("downgrade");
        let outer = dir(&base, &["outer"]);
        let below = dir(&outer, &["sub"]);

        let u = cfg(&mount_toml(&outer, "rw"));
        let s = cfg(&mount_toml(&below, "ro"));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[0].mode, Mode::Rw);
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
        assert_eq!(merged.mounts[1].path, below.to_string_lossy());
    }

    #[test]
    fn sidecar_only_env_accepted() {
        // The deliberate asymmetry: the sidecar may introduce new
        // variables the user config never mentions.
        let mut u = Config::default();
        u.env.insert("USER_ONLY".to_owned(), "u".to_owned());
        let s = cfg("[env]\nSIDECAR_NEW = \"invented\"\n");

        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.env.len(), 2);
        assert_eq!(merged.env.get("SIDECAR_NEW").unwrap(), "invented");
        assert_eq!(merged.env.get("USER_ONLY").unwrap(), "u");
    }

    #[test]
    fn nix_settings_merge_and_the_sidecar_cannot_override() {
        // The [nix] table (bd myconfig-j23): the same D7 asymmetry as
        // [env] — the sidecar introduces, it must not override.
        let mut u = Config::default();
        u.nix.insert(
            "experimental-features".to_owned(),
            "nix-command flakes".to_owned(),
        );
        let s = cfg("[nix]\nsandbox = \"false\"\n");
        let m = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(m.nix.len(), 2);
        assert_eq!(m.nix["sandbox"], "false");

        // the override refusal, with the [nix] spelling in the message
        let mut u = Config::default();
        u.nix.insert("sandbox".to_owned(), "true".to_owned());
        let s = cfg("[nix]\nsandbox = \"false\"\n");
        let e = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        match e {
            Error::EnvOverride { ref key, .. } => assert_eq!(key, "nix.sandbox"),
            other => panic!("wrong error: {other}"),
        }
    }

    #[test]
    fn nix_config_renders_setting_lines_and_none_when_empty() {
        let mut u = Config::default();
        u.nix.insert(
            "experimental-features".to_owned(),
            "nix-command flakes".to_owned(),
        );
        u.nix.insert("build-users-group".to_owned(), String::new());
        let m = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            m.nix_config(),
            Some("build-users-group = \nexperimental-features = nix-command flakes".to_owned())
        );
        // no [nix] entries at all: no NIX_CONFIG, nix runs on defaults
        let m = merge(
            Config::default(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(m.nix_config(), None);
    }

    #[test]
    fn env_override_rejected() {
        let mut u = Config::default();
        u.env.insert("EDITOR".to_owned(), "system-nvim".to_owned());
        let s = cfg("[env]\nEDITOR = \"repo-nvim\"\n");

        let e = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        match e {
            Error::EnvOverride { ref key, .. } => assert_eq!(key, "EDITOR"),
            other => panic!("wrong error: {other}"),
        }
        let msg = e.to_string();
        assert!(msg.contains("config.toml"), "{msg}");
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("must not override"), "{msg}");
    }

    #[test]
    fn network_upgrade_rejected() {
        use crate::config::Network;
        let mut u = Config::default();
        u.network = Some(Network::None);
        let mut s = Config::default();
        s.network = Some(Network::Shared); // the sidecar widens: hard error

        let e = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        assert!(matches!(e, Error::NetworkUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("network"), "{msg}");
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("config.toml"), "{msg}");
    }

    #[test]
    fn nested_virt_upgrade_rejected() {
        // D27's narrowing rule, the network twin: a user-config `false`
        // is a host-wide deny the sidecar cannot lift.
        let mut u = Config::default();
        u.nested_virt = Some(false);
        let mut s = Config::default();
        s.nested_virt = Some(true);
        let e = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        assert!(matches!(e, Error::NestedVirtUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("nested-virt"), "{msg}");
        assert!(msg.contains("D27"), "{msg}");
    }

    #[test]
    fn nested_virt_merge_table_and_default_off() {
        // The explicit table: any true enables, only explicit falses
        // keep it off, and all layers silent default to false (D27).
        let merged = merge(
            Config::default(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(!merged.nested_virt, "off by default");

        let mut u = Config::default();
        u.nested_virt = Some(true);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.nested_virt, "a user-config true enables");

        let mut s = Config::default();
        s.nested_virt = Some(true);
        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.nested_virt, "a sidecar true enables (no user deny)");

        let mut u = Config::default();
        u.nested_virt = Some(false);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(!merged.nested_virt, "a user-config false stays off");

        // An omitted sidecar is not an explicit anything (the network
        // lesson): a user deny survives a silent sidecar untouched.
        let mut u = Config::default();
        u.nested_virt = Some(false);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(!merged.nested_virt);
    }

    #[test]
    fn must_use_session_merges_later_layer_wins_and_default_off() {
        // D35: like `backend` — any layer may set it, the later layer
        // wins where it decided (`sidecar.or(repo).or(user)`), and all
        // layers silent default to false.
        let merged = merge(
            Config::default(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(!merged.must_use_session, "off by default");

        let mut u = Config::default();
        u.must_use_session = Some(true);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.must_use_session, "a user-config true demands");

        let mut s = Config::default();
        s.must_use_session = Some(true);
        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.must_use_session, "a sidecar true demands");

        // The later layer wins when several decide
        // (`sidecar.or(repo).or(user)`) — the sidecar's false lifts a
        // user-config true here, and a repo may demand clone mode even
        // when the host-wide layer does not (the trusted layers are
        // trusted, D7; the in-repo layer speaks after hash acceptance,
        // D38; the key is an accident barrier, not a host-access
        // grant).
        let mut u = Config::default();
        u.must_use_session = Some(true);
        let mut s = Config::default();
        s.must_use_session = Some(false);
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert!(!merged.must_use_session, "the sidecar's false wins");
    }

    #[test]
    fn omitted_sidecar_network_is_not_an_explicit_true() {
        // The review-1 P1 case: a user config that denies plus a sidecar
        // that says NOTHING (absent file, or a comment-only `init`
        // config) must merge to denied — not trip the NetworkUpgrade
        // guard, which the old bool-with-default-true layers did.
        let mut u = Config::default();
        u.network = Some(Network::None);
        let merged = merge(
            u.clone(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.network.is_none());

        // Symmetric: a user config that says nothing plus an explicit
        // sidecar deny is still a deny (D7: the sidecar may narrow).
        let mut s = Config::default();
        s.network = Some(Network::None);
        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.network.is_none());
    }

    #[test]
    fn omitted_network_in_both_layers_defaults_to_shared() {
        // No layer mentions `network`: the shared-by-default of
        // docs/plan.md applies — after the merge, not inside a layer.
        let merged = merge(
            Config::default(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.network.is_shared());

        // And the fourth combination of the explicit table: both layers
        // say `true` — shared, with the guard silent (nothing was
        // re-enabled; the post-merge default already is `true`).
        let mut u = Config::default();
        u.network = Some(Network::Shared);
        let mut s = Config::default();
        s.network = Some(Network::Shared);
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert!(merged.network.is_shared());
    }

    #[test]
    fn resource_limits_come_from_the_sidecar_else_the_user_layer() {
        // config.md D23: like `multiplexer`, the sidecar wins per key.
        let m = merge(
            cfg("memory = \"8g\"\ncpus = 4\npids-limit = 100\nscratch-size = \"64g\"\n"),
            None,
            cfg("memory = \"2g\"\nscratch-size = \"16g\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(m.memory.as_deref(), Some("2g"));
        assert_eq!(m.cpus.as_deref(), Some("4"));
        assert_eq!(m.pids_limit, Some(100));
        assert_eq!(m.scratch_size.as_deref(), Some("16g"));
        let none = merge(
            Config::default(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            (none.memory, none.cpus, none.pids_limit),
            (None, None, None)
        );
    }

    #[test]
    fn the_multiplexer_defaults_to_none_and_the_sidecar_wins() {
        // docs/design/config.md D17: the plain shell by default, any
        // layer may decide, the later one wins
        // (`sidecar.or(repo).or(user)`, like `backend`) — there is no
        // narrowing rule, because the key grants no host access, it
        // only selects the interactive payload.
        let m = |u: Option<Multiplexer>, s: Option<Multiplexer>| {
            let mut user = Config::default();
            user.multiplexer = u;
            let mut sidecar = Config::default();
            sidecar.multiplexer = s;
            merge(
                user,
                None,
                sidecar,
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap()
            .multiplexer
        };
        assert_eq!(m(None, None), Multiplexer::None);
        assert_eq!(m(Some(Multiplexer::Workmux), None), Multiplexer::Workmux);
        assert_eq!(m(None, Some(Multiplexer::Herdr)), Multiplexer::Herdr);
        // The sidecar may pick another one for one repository, switch
        // it off entirely, or ask for a session where the user config
        // said nothing — every direction, no error.
        assert_eq!(
            m(Some(Multiplexer::Workmux), Some(Multiplexer::Aoe)),
            Multiplexer::Aoe
        );
        assert_eq!(
            m(Some(Multiplexer::Workmux), Some(Multiplexer::None)),
            Multiplexer::None
        );
        assert_eq!(
            m(Some(Multiplexer::None), Some(Multiplexer::Tmux)),
            Multiplexer::Tmux
        );
    }

    #[test]
    fn the_default_agent_is_none_by_default_and_the_sidecar_wins() {
        // config.md D32: no agent by default, any layer may decide
        // the KIND, the later one wins (`sidecar.or(repo).or(user)`,
        // like `multiplexer`) — there is no narrowing rule, because the
        // key selects an agent of the pinned registry, never a command.
        let m = |u: Option<&str>, s: Option<&str>| {
            let mut user = Config::default();
            user.default_agent = u.map(str::to_owned);
            let mut sidecar = Config::default();
            sidecar.default_agent = s.map(str::to_owned);
            merge(
                user,
                None,
                sidecar,
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap()
            .default_agent
        };
        assert_eq!(m(None, None), None);
        assert_eq!(m(Some("pi"), None).as_deref(), Some("pi"));
        assert_eq!(m(None, Some("opencode")).as_deref(), Some("opencode"));
        // The sidecar may pick another agent for one repository —
        // every direction, no error.
        assert_eq!(m(Some("pi"), Some("opencode")).as_deref(), Some("opencode"));
    }

    #[test]
    fn the_display_defaults_to_off_and_the_sidecar_wins() {
        // docs/design/config.md D18: headless by default, any layer
        // may decide, the later one wins (`sidecar.or(repo).or(user)`,
        // like `backend` and `multiplexer`) — no narrowing rule, because
        // the channel the key selects is waypipe-controlled on both ends
        // and exposes nothing else of the host.
        let m = |u: Option<Display>, s: Option<Display>| {
            let mut user = Config::default();
            user.display = u;
            let mut sidecar = Config::default();
            sidecar.display = s;
            merge(
                user,
                None,
                sidecar,
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap()
            .display
        };
        assert_eq!(m(None, None), Display::Off);
        assert_eq!(m(Some(Display::Waypipe), None), Display::Waypipe);
        assert_eq!(m(None, Some(Display::Waypipe)), Display::Waypipe);
        // The sidecar may switch the display off again for one repo, or
        // ask for one where the user config said nothing — every
        // direction, no error.
        assert_eq!(m(Some(Display::Waypipe), Some(Display::Off)), Display::Off);
        assert_eq!(
            m(Some(Display::Off), Some(Display::Waypipe)),
            Display::Waypipe
        );
    }

    #[test]
    fn network_false_narrowing_accepted() {
        let mut u = Config::default();
        u.network = Some(Network::Shared);
        let mut s = Config::default();
        s.network = Some(Network::None);

        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert!(merged.network.is_none());
    }

    /// Every (user, sidecar) pair of [`Network`] values: the merge
    /// takes the STRICTER one, and a sidecar wider than the user value
    /// is the `NetworkUpgrade` hard error (docs/design/config.md D20).
    #[test]
    fn the_network_merge_takes_the_stricter_value() {
        use Network::{None as N, ProxyOnly as P, Shared as S};
        // (user, sidecar) -> Ok(stricter) | Err(widening)
        let cases = [
            (N, N, Ok(N)),
            (N, P, Err(())),
            (N, S, Err(())),
            (P, N, Ok(N)),
            (P, P, Ok(P)),
            (P, S, Err(())),
            (S, N, Ok(N)),
            (S, P, Ok(P)),
            (S, S, Ok(S)),
        ];
        for (user, sidecar, want) in cases {
            let mut u = Config::default();
            u.network = Some(user);
            let mut s = Config::default();
            s.network = Some(sidecar);
            let got = merge(u, None, s, &user_file(), &sidecar_file(), &no_home());
            match want {
                Ok(w) => {
                    let merged = got.unwrap_or_else(|e| {
                        panic!("{user:?} + {sidecar:?} must merge to {w:?}: {e}")
                    });
                    assert_eq!(
                        merged.network, w,
                        "{user:?} + {sidecar:?} must take the stricter value"
                    );
                }
                Err(()) => {
                    let e = got.err().unwrap_or_else(|| {
                        panic!("{user:?} + {sidecar:?} widens and must be refused")
                    });
                    assert!(
                        matches!(e, Error::NetworkUpgrade { .. }),
                        "{user:?} + {sidecar:?}: {e}"
                    );
                    let msg = e.to_string();
                    assert!(msg.contains(user.name()), "{msg}");
                    assert!(msg.contains(sidecar.name()), "{msg}");
                }
            }
        }
    }

    #[test]
    fn network_false_in_both_stays_false() {
        let mut u = Config::default();
        u.network = Some(Network::None);
        let mut s = Config::default();
        s.network = Some(Network::None);

        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert!(merged.network.is_none());
    }

    #[test]
    fn missing_user_config_sidecar_mount_accepted() {
        // The reported scenario: NO user config at all (the empty
        // default layer), a sidecar that mounts an unrelated host
        // directory ro. That is a valid configuration since D7 — the
        // sidecar is trusted and declares mounts by itself.
        let base = tmpdir("no-user");
        let wanted = dir(&base, &["some", "data"]);

        for mode in ["ro", "rw"] {
            let merged = merge(
                Config::default(),
                None,
                cfg(&mount_toml(&wanted, mode)),
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap();
            assert_eq!(merged.mounts.len(), 1);
            assert_eq!(merged.mounts[0].path, wanted.to_string_lossy());
            assert_eq!(
                merged.mounts[0].mode,
                if mode == "ro" { Mode::Ro } else { Mode::Rw }
            );
        }
    }

    #[test]
    fn missing_user_config_env_and_network_deny_allowed() {
        // With an absent user config, env introduction and network denial
        // stay allowed too — the empty user layer restricts nothing.
        let mut s = Config::default();
        s.network = Some(Network::None);
        let merged = merge(
            Config::default(),
            None,
            cfg("[env]\nFOO = \"1\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.env.get("FOO").unwrap(), "1");

        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.network.is_none());
        assert!(merged.mounts.is_empty());
    }

    #[test]
    fn a_symlinked_mount_path_is_stored_resolved() {
        // D8: what is mounted is what the path RESOLVES to, in both
        // layers. A symlink is followed before the path reaches
        // `Merged`, so no later stage ever sees the link.
        let base = tmpdir("symlink");
        let real = dir(&base, &["real", "data"]);
        let elsewhere = dir(&base, &["links"]);
        let link = elsewhere.join("data-link");
        std::os::unix::fs::symlink(&real, &link).unwrap();

        let u = cfg(&mount_toml(&link, "rw"));
        let s = cfg(&mount_toml(&link, "ro"));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[0].path, real.to_string_lossy());
        assert_eq!(merged.mounts[1].path, real.to_string_lossy());
    }

    #[test]
    fn mounts_keep_declaration_order() {
        // Mount order is argv order; a later rw bind nested inside an
        // earlier ro bind is a real pattern
        // (../../../fns/bubblewrap-app.nix (as referenced by the spec) relies on it). No sorting, no
        // deduplication.
        let base = tmpdir("order");
        let outer = dir(&base, &["outer"]);
        let inner = dir(&outer, &["nested"]);

        let u = cfg(&mount_toml(&outer, "rw"));
        let s = cfg(&(mount_toml(&outer, "ro") + &mount_toml(&inner, "rw")));
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.mounts.len(), 3);
        assert_eq!(merged.mounts[0].path, outer.to_string_lossy());
        assert_eq!(merged.mounts[0].mode, Mode::Rw);
        assert_eq!(merged.mounts[1].path, outer.to_string_lossy());
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
        assert_eq!(merged.mounts[2].path, inner.to_string_lossy());
        assert_eq!(merged.mounts[2].mode, Mode::Rw);
    }

    #[test]
    fn backend_passes_through_from_either_layer() {
        // Backend is not a widening concern (cli.md D7): whichever layer
        // named one decides; when both do, the sidecar layer wins by
        // layer precedence (D6: later layers override earlier ones).
        let mut u = Config::default();
        u.backend = Some("bubblewrap".to_owned());
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.backend.as_deref(), Some("bubblewrap"));

        let mut s = Config::default();
        s.backend = Some("qemu".to_owned());
        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.backend.as_deref(), Some("qemu"));

        let mut u = Config::default();
        u.backend = Some("bubblewrap".to_owned());
        let mut s = Config::default();
        s.backend = Some("microvm".to_owned());
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.backend.as_deref(), Some("microvm"));
    }

    /// The env is process-global (cargo runs the unit tests in
    /// threads): every `resolved_store` default test takes the lock
    /// for its duration, the same serialization idiom doctor.rs's
    /// `with_enabled_backends` uses, so a save/set/restore triple is
    /// never interleaved with another test's.
    static STORE_ENV_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    /// Run `f` with `MYSBX_VM_STORE_DISK` set to `pinned`, restoring
    /// the previous value afterwards.
    fn with_store_disk_pin<T>(pinned: bool, f: impl FnOnce() -> T) -> T {
        let _guard = STORE_ENV_LOCK.lock().unwrap_or_else(|e| e.into_inner());
        let old = std::env::var_os("MYSBX_VM_STORE_DISK");
        if pinned {
            unsafe { std::env::set_var("MYSBX_VM_STORE_DISK", "/synth/store-disk.img") };
        } else {
            unsafe { std::env::remove_var("MYSBX_VM_STORE_DISK") };
        }
        let out = f();
        match old {
            Some(x) => unsafe { std::env::set_var("MYSBX_VM_STORE_DISK", x) },
            None => unsafe { std::env::remove_var("MYSBX_VM_STORE_DISK") },
        }
        out
    }

    #[test]
    fn store_passes_through_from_either_layer() {
        // Like `backend`: whichever layer decided wins, the sidecar
        // over the user layer (D6) — never a default.
        let mut u = Config::default();
        u.store = Some(Store::Baked);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.store, Some(Store::Baked));

        let mut s = Config::default();
        s.store = Some(Store::Host);
        let mut u = Config::default();
        u.store = Some(Store::Baked);
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &no_home()).unwrap();
        assert_eq!(merged.store, Some(Store::Host));
    }

    #[test]
    fn resolved_store_defaults_baked_only_on_a_pinned_vm_run() {
        // The built-in default (docs/design/guest-store.md): `baked`
        // where the run can attach the disk — a VM backend on a host
        // whose wrapper pins MYSBX_VM_STORE_DISK (the
        // `vm.store.enable` wiring) — `host` everywhere else. A
        // blanket `baked` would refuse every silent bubblewrap run on
        // a pinned host (the lib.rs non-VM gate), so the backend and
        // the pin are both load-bearing.
        let vm = |backend: &str| {
            let mut u = Config::default();
            u.backend = Some(backend.to_owned());
            merge(
                u,
                None,
                Config::default(),
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap()
        };
        with_store_disk_pin(true, || {
            assert!(vm("krun").resolved_store().is_baked());
            assert!(vm("microvm-qemu").resolved_store().is_baked());
            assert!(!vm("bubblewrap").resolved_store().is_baked());
            assert!(!vm("podman-gvisor").resolved_store().is_baked());
        });
        with_store_disk_pin(false, || {
            assert!(!vm("krun").resolved_store().is_baked());
            assert!(!vm("microvm-qemu").resolved_store().is_baked());
        });
        // A layer decision bypasses the default entirely: `host` on a
        // pinned VM run, `baked` on an unpinned bubblewrap merge (the
        // lib.rs gate refuses the latter AT RUN TIME — resolved here
        // it must not be silently flipped).
        with_store_disk_pin(true, || {
            let mut u = Config::default();
            u.backend = Some("krun".to_owned());
            u.store = Some(Store::Host);
            let merged = merge(
                u,
                None,
                Config::default(),
                &user_file(),
                &sidecar_file(),
                &no_home(),
            )
            .unwrap();
            assert!(!merged.resolved_store().is_baked());
        });
        let mut u = Config::default();
        u.store = Some(Store::Baked);
        let merged = merge(
            u,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.resolved_store().is_baked());
    }

    #[test]
    fn load_layers_reads_both_files_and_merges() {
        // End-to-end through `load_layers_ext`: real files in a fake XDG
        // home and sidecar, then merge.
        let base = tmpdir("load-layers");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        let granted = dir(&base, &["data"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);

        std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
        std::fs::write(
            xdg.join("mysbx").join("config.toml"),
            format!("{}\n[env]\nEDITOR = \"nvim\"\n", mount_toml(&granted, "rw")),
        )
        .unwrap();
        let below = dir(&granted, &["sub"]);
        std::fs::write(
            sd.join("config.toml"),
            format!("{}\n[env]\nPROJECT = \"x\"\n", mount_toml(&below, "ro")),
        )
        .unwrap();

        let layers = load_layers_ext(&home, Some(&xdg.to_string_lossy()), &sd, None, None).unwrap();
        assert_eq!(layers.user.1, xdg.join("mysbx").join("config.toml"));
        assert_eq!(layers.sidecar.1, sd.join("config.toml"));
        let merged = merge(
            layers.user.0,
            None,
            layers.sidecar.0,
            &layers.user.1,
            &layers.sidecar.1,
            &home,
        )
        .unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.env.len(), 2);
        assert_eq!(merged.env.get("EDITOR").unwrap(), "nvim");
        assert_eq!(merged.env.get("PROJECT").unwrap(), "x");
        assert!(merged.network.is_shared());
    }

    #[test]
    fn load_layers_missing_user_file_is_empty_layer() {
        let base = tmpdir("load-missing-user");
        let home = dir(&base, &["home"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);
        std::fs::write(sd.join("config.toml"), "network = false\n").unwrap();

        // No XDG_CONFIG_HOME: fall back to ~/.config/mysbx/config.toml,
        // which does not exist here — the user layer is EMPTY, not an
        // error.
        let layers = load_layers_ext(&home, None, &sd, None, None).unwrap();
        assert_eq!(layers.user.0, Config::default());
        assert_eq!(layers.sidecar.0.network, Some(Network::None));

        // An XDG_CONFIG_HOME pointing at a directory without a mysbx
        // config: also an empty user layer.
        let layers = load_layers_ext(
            &home,
            Some(&home.join(".config").to_string_lossy()),
            &sd,
            None,
            None,
        )
        .unwrap();
        assert_eq!(layers.user.0, Config::default());
        assert_eq!(layers.sidecar.0.network, Some(Network::None));
    }

    #[test]
    fn load_layers_missing_sidecar_file_is_empty_layer() {
        // Item 2 guarantees the sidecar exists, but the
        // absent-file-is-empty-layer rule is symmetric for both layers.
        let base = tmpdir("load-missing-sidecar");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);

        let layers = load_layers_ext(&home, Some(&xdg.to_string_lossy()), &sd, None, None).unwrap();
        assert_eq!(layers.user.0, Config::default());
        assert_eq!(layers.sidecar.0, Config::default());
    }

    #[test]
    fn load_layers_broken_user_file_is_a_hard_error() {
        // "File absent" is an empty layer; "file present but broken" is
        // not silent — it is a hard error naming the file.
        let base = tmpdir("load-broken-user");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);
        std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
        std::fs::write(xdg.join("mysbx").join("config.toml"), "unknown_key = 1\n").unwrap();

        let e = load_layers_ext(&home, Some(&xdg.to_string_lossy()), &sd, None, None).unwrap_err();
        assert!(matches!(e, Error::Load(_)), "{e}");
        assert!(e.to_string().contains("user config"), "{e}");
        assert!(e.to_string().contains("config.toml"), "{e}");
    }

    // ---- load_layers_read_only: the read-only consumers' load -------

    /// A `repo::Repo` over `root` with the conventional sibling
    /// sidecar `<root>.mysbx` — the shape `resolve_cwd` produces.
    fn read_only_repo(base: &Path, name: &str) -> crate::repo::Repo {
        let root = dir(base, &[name]);
        let sidecar = dir(base, &[&format!("{name}.mysbx")]);
        crate::repo::Repo {
            root,
            sidecar,
            git_dirs: Vec::new(),
            worktrees: None,
        }
    }

    #[test]
    fn load_layers_read_only_applies_the_unaccepted_repo_layer() {
        // The read-only exception to the acceptance gate: the in-repo
        // layer participates WITHOUT any record — a report answers
        // even before the config is accepted.
        let base = tmpdir("ro-layers-accepted");
        let home = dir(&base, &["home"]);
        let repo = read_only_repo(&base, "repo");
        std::fs::create_dir_all(repo.root.join(".mysbx")).unwrap();
        std::fs::write(
            repo.root.join(".mysbx").join("config.toml"),
            "backend = \"nono\"\n[env]\nFROM_REPO = \"1\"\n",
        )
        .unwrap();
        std::fs::write(repo.sidecar.join("config.toml"), "network = false\n").unwrap();

        let layers = load_layers_read_only(&home, None, &repo).unwrap();
        assert_eq!(layers.repo.0.backend.as_deref(), Some("nono"));
        assert_eq!(layers.repo.0.env.get("FROM_REPO").unwrap(), "1");
        assert_eq!(layers.repo.1, repo.root.join(".mysbx").join("config.toml"));
        assert_eq!(layers.sidecar.0.network, Some(Network::None));
    }

    #[test]
    fn with_repo_chain_folds_the_callers_chain_into_the_set() {
        // The status path loads the repo layer on its own; folding it
        // in must fill EVERY repo field, not just the pair the merge
        // consumes — otherwise a future repo field stays silently empty.
        let base = tmpdir("with-repo-chain");
        let home = dir(&base, &["home"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);

        let mut layers = load_layers_ext(&home, None, &sd, None, None).unwrap();
        assert_eq!(layers.repo.0, Config::default());
        assert!(layers.repo_parents.is_empty());
        assert!(layers.repo_files.is_empty());

        let repo_config_path = base.join("repo-config.toml");
        let parent_path = base.join("parent.toml");
        std::fs::write(&parent_path, "backend = \"nono\"\n").unwrap();
        std::fs::write(
            &repo_config_path,
            format!(
                "parent = \"{}\"\n[env]\nFROM_CHAIN = \"1\"\n",
                parent_path.display()
            ),
        )
        .unwrap();
        let chain = load_layer_chain(&repo_config_path, "repo", &home, None).unwrap();

        layers = layers.with_repo_chain(chain);
        assert_eq!(layers.repo.0.backend.as_deref(), Some("nono"));
        assert_eq!(layers.repo.0.env.get("FROM_CHAIN").unwrap(), "1");
        assert_eq!(layers.repo.1, repo_config_path);
        assert_eq!(layers.repo_parents, vec![parent_path.clone()]);
        assert_eq!(layers.repo_files.len(), 2);
        assert_eq!(layers.repo_files[0].0, parent_path);
        assert_eq!(layers.repo_files[1].0, repo_config_path);

        let set = layers.layers();
        let repo = set.repo.expect("repo layer must be present");
        assert_eq!(repo.file, repo_config_path);
        assert_eq!(repo.config, layers.repo.0);
    }

    #[test]
    fn load_layers_read_only_absent_repo_config_is_the_empty_layer() {
        // No `.mysbx/config.toml`: the repo layer is the empty layer
        // with the nominal path — never an error (the gate's "absent"
        // state, the status line says so).
        let base = tmpdir("ro-layers-absent");
        let home = dir(&base, &["home"]);
        let repo = read_only_repo(&base, "repo");
        std::fs::create_dir_all(&repo.root).unwrap();
        std::fs::create_dir_all(&repo.sidecar).unwrap();

        let layers = load_layers_read_only(&home, None, &repo).unwrap();
        assert_eq!(layers.repo.0, Config::default());
        assert!(layers.repo_parents.is_empty());
    }

    #[test]
    fn load_layers_read_only_broken_repo_config_is_a_hard_error() {
        // Read-only does not mean lenient: a parse error in the
        // in-repo config is the same load refusal every run path
        // prints — the read-only consumer decides how to REPORT it
        // (status marks the file broken; check/doctor refuse).
        let base = tmpdir("ro-layers-broken");
        let home = dir(&base, &["home"]);
        let repo = read_only_repo(&base, "repo");
        std::fs::create_dir_all(repo.root.join(".mysbx")).unwrap();
        std::fs::write(
            repo.root.join(".mysbx").join("config.toml"),
            "unknown_key = 1\n",
        )
        .unwrap();

        let e = load_layers_read_only(&home, None, &repo).unwrap_err();
        assert!(matches!(e, Error::Load(_)), "{e}");
        assert!(e.to_string().contains("repo"), "{e}");
    }

    #[test]
    fn load_layers_read_only_repo_parent_chain_is_refused() {
        // The v1 single-file rule fires in the read-only load too: the
        // acceptance record covers exactly one file, so a `parent`
        // chain in the in-repo config is refused, naming the file.
        let base = tmpdir("ro-layers-parent");
        let home = dir(&base, &["home"]);
        let repo = read_only_repo(&base, "repo");
        std::fs::create_dir_all(repo.root.join(".mysbx")).unwrap();
        // The parent lives OUTSIDE the repo root, so the refusal under
        // test is the single-file rule, not the D3 containment check.
        std::fs::create_dir_all(base.join("outside")).unwrap();
        std::fs::write(base.join("outside").join("p.toml"), "backend = \"nono\"\n").unwrap();
        std::fs::write(
            repo.root.join(".mysbx").join("config.toml"),
            format!(
                "parent = \"{}\"\n",
                base.join("outside").join("p.toml").display()
            ),
        )
        .unwrap();

        let e = load_layers_read_only(&home, None, &repo).unwrap_err();
        assert!(e.to_string().contains("names a parent"), "{e}");
    }

    #[test]
    fn user_config_path_prefers_xdg() {
        // $XDG_CONFIG_HOME set → $XDG_CONFIG_HOME/mysbx/config.toml.
        assert_eq!(
            user_config_path(Path::new("/home/u"), Some("/custom/xdg")),
            PathBuf::from("/custom/xdg/mysbx/config.toml")
        );
        // Unset → ~/.config/mysbx/config.toml.
        assert_eq!(
            user_config_path(Path::new("/home/u"), None),
            PathBuf::from("/home/u/.config/mysbx/config.toml")
        );
    }

    #[test]
    fn user_config_path_ignores_relative_xdg() {
        // A non-absolute $XDG_CONFIG_HOME is treated as unset (XDG
        // base-dir spec); a relative value would resolve the user
        // config against the CWD, where nobody looks for it.
        assert_eq!(
            user_config_path(Path::new("/home/u"), Some("relative/dir")),
            PathBuf::from("/home/u/.config/mysbx/config.toml")
        );
        assert_eq!(
            user_config_path(Path::new("/home/u"), Some("")),
            PathBuf::from("/home/u/.config/mysbx/config.toml")
        );
    }

    #[test]
    fn nested_mounts_of_both_layers_keep_their_modes() {
        // No mode is derived from a surrounding entry any more (D7):
        // each entry carries its own mode into argv, whatever encloses
        // it in any layer. Order decides what wins in the sandbox.
        let base = tmpdir("nested-modes");
        let outer = dir(&base, &["outer"]);
        let secret = dir(&outer, &["secret"]);
        let sub = dir(&secret, &["sub"]);

        let u = cfg(&format!(
            "{}{}",
            mount_toml(&outer, "rw"),
            mount_toml(&secret, "ro")
        ));
        let merged = merge(
            u,
            None,
            cfg(&mount_toml(&sub, "rw")),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.mounts.len(), 3);
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
        assert_eq!(merged.mounts[2].path, sub.to_string_lossy());
        assert_eq!(merged.mounts[2].mode, Mode::Rw);
    }

    // ---- the host home is never mounted (review-3 item 4) ----------

    #[test]
    fn a_tilde_grant_of_the_whole_home_is_refused() {
        // The review's exact case: `path = "~/"` (or an absolute or
        // symlinked spelling of the same tree) would mount the host
        // home while the report still says it is not. The comparison
        // is on canonicalized paths, so every spelling is caught.
        let base = tmpdir("home-exposed");
        let home = dir(&base, &["home"]);
        let u = cfg("[[mounts]]\npath = \"~/\"\nmode = \"ro\"\n");
        let e = merge(u, None, cfg(""), &user_file(), &sidecar_file(), &home).unwrap_err();
        assert!(
            matches!(
                e,
                Error::HomeExposed {
                    relation: HomeRelation::Equal,
                    ..
                }
            ),
            "{e}"
        );
    }

    #[test]
    fn a_grant_containing_the_home_is_refused() {
        // `path = "/home"` — an ancestor — is the same exposure; the
        // review's report-line claim must survive this spelling too.
        let base = tmpdir("home-contained");
        let home = dir(&base, &["home"]);
        // A REAL host-`/home`-shaped ancestor: the parent of the home.
        let parent = home.parent().unwrap().to_path_buf();
        let u = cfg(&mount_toml(&parent, "ro"));
        let e = merge(u, None, cfg(""), &user_file(), &sidecar_file(), &home).unwrap_err();
        assert!(
            matches!(
                e,
                Error::HomeExposed {
                    relation: HomeRelation::Contains,
                    ..
                }
            ),
            "{e}"
        );
    }

    #[test]
    fn a_symlink_to_the_home_grant_is_caught_by_canonicalization() {
        // D8's canonicalization is what makes the guard spelling-proof:
        // a symlink pointing AT the home resolves to the home before
        // the comparison — and the guard canonicalizes BOTH sides
        // (see the `home_canon` note in `merge`), so a symlinked
        // `$HOME` is caught too. An absolute link spelling is used
        // here; the `~/` spelling is covered by
        // `a_tilde_grant_of_the_whole_home_is_refused`.
        let base = tmpdir("home-symlink");
        let home = dir(&base, &["home"]);
        let link = base.join("elsewhere");
        std::os::unix::fs::symlink(&home, &link).unwrap();
        let u = cfg(&mount_toml(&link, "ro"));
        let e = merge(u, None, cfg(""), &user_file(), &sidecar_file(), &home).unwrap_err();
        assert!(
            matches!(
                e,
                Error::HomeExposed {
                    relation: HomeRelation::Equal,
                    ..
                }
            ),
            "{e}"
        );
    }

    #[test]
    fn a_subdirectory_of_the_home_stays_grantable() {
        // The carve-out D6 has always relied on: `~/.config/git` and
        // friends grant subdirectories of the home, not the home. The
        // guard must not refuse the baseline pattern.
        let base = tmpdir("home-subdir");
        let home = dir(&base, &["home"]);
        let sub = dir(&home, &[".config", "git"]);
        let u = cfg(&mount_toml(&sub, "ro"));
        merge(u, None, cfg(""), &user_file(), &sidecar_file(), &home).unwrap();
    }

    #[test]
    fn a_symlinked_home_value_is_canonicalized_before_the_comparison() {
        // The reviewer hole: `merge` used to compare canonicalized
        // sources against the RAW `$HOME` value. When `$HOME` is a
        // symlink (`/var/usrhome` -> `/home/mhuber`), a `~/` grant
        // canonicalizes to the real directory and the equality
        // failed — the whole-home grant slipped through. The guard
        // now canonicalizes both sides.
        let base = tmpdir("home-raw-symlink");
        let real = dir(&base, &["home", "mhuber"]);
        let alias = base.join("usrhome");
        std::os::unix::fs::symlink(&real, &alias).unwrap();
        let u = cfg("[[mounts]]\npath = \"~/\"\nmode = \"ro\"\n");
        let e = merge(
            u,
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            // `$HOME` spells the SYMLINK, not the real directory.
            &alias,
        )
        .unwrap_err();
        assert!(
            matches!(
                e,
                Error::HomeExposed {
                    relation: HomeRelation::Equal,
                    ..
                }
            ),
            "{e}"
        );
    }

    #[test]
    fn a_root_grant_is_refused_as_a_home_exposure() {
        // Review-3 item 4 makes `path = "/"` unsatisfiable for a
        // mount: the host home is always somewhere below it, so the
        // whole-host grant can never pass — the report's "the host
        // home is not mounted" stays true.
        let u = cfg(&mount_toml(Path::new("/"), "ro"));
        let e = merge(u, None, cfg(""), &user_file(), &sidecar_file(), &no_home()).unwrap_err();
        assert!(
            matches!(
                e,
                Error::HomeExposed {
                    relation: HomeRelation::Contains,
                    ..
                }
            ),
            "{e}"
        );
    }

    // ---- path resolution (docs/design/config.md D8) -------------------

    #[test]
    fn resolve_path_covers_the_three_spellings() {
        let home = Path::new("/home/u");
        let dir = Path::new("/etc/xdg/mysbx");
        assert_eq!(
            resolve_path("~/.config/git", home, dir),
            PathBuf::from("/home/u/.config/git")
        );
        assert_eq!(
            resolve_path("sub/data", home, dir),
            PathBuf::from("/etc/xdg/mysbx/sub/data")
        );
        assert_eq!(
            resolve_path("../secrets", home, dir),
            PathBuf::from("/etc/xdg/mysbx/../secrets")
        );
        assert_eq!(resolve_path("/abs", home, dir), PathBuf::from("/abs"));
    }

    #[test]
    fn tilde_expands_against_home_in_both_layers() {
        // One home for every layer: there is one invoking user.
        let base = tmpdir("tilde-both");
        let home = dir(&base, &["home", "u"]);
        let granted = dir(&home, &[".config", "git"]);

        let u = cfg("[[mounts]]\npath = \"~/.config/git\"\nmode = \"rw\"\n");
        let s = cfg("[[mounts]]\npath = \"~/.config/git\"\nmode = \"ro\"\n");
        let merged = merge(u, None, s, &user_file(), &sidecar_file(), &home).unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[0].path, granted.to_string_lossy());
        assert_eq!(merged.mounts[1].path, granted.to_string_lossy());
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
    }

    #[test]
    fn relative_paths_resolve_per_layer() {
        // The key per-layer rule: the same relative string in the two
        // layers resolves against two different directories \u2014 each
        // layer's own config file directory.
        let base = tmpdir("relative-per-layer");
        let user_dir = dir(&base, &["xdg", "mysbx"]);
        let sidecar_dir = dir(&base, &["repo.mysbx"]);
        let user_rel = dir(&user_dir, &["granted"]);
        let sidecar_rel = dir(&sidecar_dir, &["granted"]);
        let ufile = user_dir.join("config.toml");
        let sfile = sidecar_dir.join("config.toml");

        // The same relative string in both layers, resolved against two
        // different directories.
        let u = cfg("[[mounts]]\npath = \"granted\"\nmode = \"rw\"\n");
        let s = cfg("[[mounts]]\npath = \"granted\"\nmode = \"ro\"\n");
        let merged = merge(u, None, s, &ufile, &sfile, &no_home()).unwrap();
        assert_eq!(merged.mounts[0].path, user_rel.to_string_lossy());
        assert_eq!(
            merged.mounts[1].path,
            sidecar_rel.to_string_lossy(),
            "a sidecar relative path must resolve against the sidecar directory"
        );
    }

    #[test]
    fn sidecar_relative_path_does_not_borrow_the_user_directory() {
        // The negative half of the per-layer rule: a relative path that
        // exists next to the USER config is not found next to the
        // sidecar config, and fails there \u2014 with the sidecar named.
        let base = tmpdir("relative-not-shared");
        let user_dir = dir(&base, &["xdg", "mysbx"]);
        let sidecar_dir = dir(&base, &["repo.mysbx"]);
        let only_user_side = dir(&user_dir, &["only-here"]);
        let ufile = user_dir.join("config.toml");
        let sfile = sidecar_dir.join("config.toml");

        let u = cfg("[[mounts]]\npath = \"only-here\"\nmode = \"rw\"\n");
        let s = cfg("[[mounts]]\npath = \"only-here\"\nmode = \"ro\"\n");
        let e = merge(u, None, s, &ufile, &sfile, &no_home()).unwrap_err();
        match e {
            Error::Canonicalize {
                ref file,
                ref raw,
                ref path,
                ..
            } => {
                assert_eq!(file, &sfile);
                assert_eq!(raw, "only-here");
                assert_eq!(path, &sidecar_dir.join("only-here"));
                assert_ne!(path, &only_user_side);
            }
            other => panic!("wrong error: {other}"),
        }
        // The message names the path as written AND the resolved one.
        let msg = e.to_string();
        assert!(msg.contains("`only-here`"), "{msg}");
        assert!(msg.contains("resolved to"), "{msg}");
    }

    #[test]
    fn a_sidecar_tilde_path_mounts_what_it_resolves_to() {
        // The `~/` spelling is expanded against the invoking user's
        // home in the sidecar layer too, and the resolved path is what
        // is mounted — no user-config entry involved (D7).
        let base = tmpdir("tilde-sidecar");
        let home = dir(&base, &["home", "u"]);
        let secret = dir(&home, &[".ssh"]);

        let s = cfg("[[mounts]]\npath = \"~/.ssh\"\nmode = \"ro\"\n");
        let merged = merge(
            Config::default(),
            None,
            s,
            &user_file(),
            &sidecar_file(),
            &home,
        )
        .unwrap();
        assert_eq!(merged.mounts.len(), 1);
        assert_eq!(merged.mounts[0].path, secret.to_string_lossy());
    }

    #[test]
    fn dotdot_is_resolved_to_the_real_target() {
        // `..` is allowed and canonicalizes away; what lands in
        // `Merged` is the real target, inside or outside the sidecar
        // directory alike.
        let base = tmpdir("dotdot");
        let sidecar_dir = dir(&base, &["repo.mysbx"]);
        let state = dir(&base, &["repo.mysbx", "state"]);
        let outside = dir(&base, &["outside"]);
        let sfile = sidecar_dir.join("config.toml");

        let inside = cfg("[[mounts]]\npath = \"../repo.mysbx/state\"\nmode = \"ro\"\n");
        let merged = merge(
            Config::default(),
            None,
            inside,
            &user_file(),
            &sfile,
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.mounts[0].path, state.to_string_lossy());

        let escaping = cfg("[[mounts]]\npath = \"../outside\"\nmode = \"ro\"\n");
        let merged = merge(
            Config::default(),
            None,
            escaping,
            &user_file(),
            &sfile,
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.mounts[0].path, outside.to_string_lossy());
    }

    #[test]
    fn load_layers_and_merge_resolve_tilde_and_relative() {
        // End-to-end through `load_layers_ext`: the user config uses `~/`,
        // the sidecar a path relative to its own directory.
        let base = tmpdir("load-resolve");
        let home = dir(&base, &["home"]);
        let granted = dir(&home, &["data"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);
        let below = dir(&granted, &["sub"]);

        std::fs::create_dir_all(home.join(".config").join("mysbx")).unwrap();
        std::fs::write(
            home.join(".config").join("mysbx").join("config.toml"),
            "[[mounts]]\npath = \"~/data\"\nmode = \"rw\"\n",
        )
        .unwrap();
        // `../home/data/sub`, relative to `<base>/fake-repo.mysbx/`.
        std::fs::write(
            sd.join("config.toml"),
            "[[mounts]]\npath = \"../home/data/sub\"\nmode = \"ro\"\n",
        )
        .unwrap();

        let layers = load_layers_ext(&home, None, &sd, None, None).unwrap();
        let merged = merge(
            layers.user.0,
            None,
            layers.sidecar.0,
            &layers.user.1,
            &layers.sidecar.1,
            &home,
        )
        .unwrap();
        assert_eq!(merged.mounts.len(), 2);
        assert_eq!(merged.mounts[0].path, granted.to_string_lossy());
        assert_eq!(merged.mounts[1].path, below.to_string_lossy());
    }

    // ---- the parent chain (docs/design/config.md D29) -------------------

    /// A minimal chain fixture: writes `name.toml` with the given body
    /// into `base` and returns its path.
    fn write_cfg(base: &Path, name: &str, body: &str) -> PathBuf {
        let p = base.join(name);
        std::fs::write(&p, body).unwrap();
        p
    }

    #[test]
    fn chain_order_ancestor_first_and_parents_recorded() {
        // The whole point of D29: the parent is loaded BEFORE its child
        // and the fold is ancestor-first, so the child overrides the
        // scalars the parent set and keeps what only the parent set.
        let base = tmpdir("chain-order");
        let parent = write_cfg(
            &base,
            "parent.toml",
            "backend = \"nono\"\n[env]\nFROM_PARENT = \"yes\"\n",
        );
        let child = write_cfg(
            &base,
            "child.toml",
            "parent = \"parent.toml\"\nbackend = \"bwrap\"\n[env]\nFROM_CHILD = \"yes\"\n",
        );
        let loaded = load_layer_chain(&child, "user", &no_home(), None).unwrap();
        assert_eq!(loaded.top, child);
        assert_eq!(loaded.parents, vec![parent]);
        assert_eq!(loaded.config.backend.as_deref(), Some("bwrap"));
        assert_eq!(loaded.config.env.len(), 2);
        assert_eq!(loaded.config.parent, None, "the chain is consumed");
    }

    #[test]
    fn grandparent_deep_chain_loads_ancestor_first() {
        // Chains are supported: grandparent -> parent -> child, folded
        // ancestor-first — the child keeps every ancestor's keys and
        // the nearest child wins the SCALARS (an `[env]` key may never
        // be overridden, only introduced).
        let base = tmpdir("chain-grandparent");
        write_cfg(&base, "gp.toml", "backend = \"nono\"\n[env]\nA = \"gp\"\n");
        write_cfg(
            &base,
            "p.toml",
            "parent = \"gp.toml\"\nbackend = \"podman-gvisor\"\n[env]\nB = \"p\"\n",
        );
        write_cfg(
            &base,
            "c.toml",
            "parent = \"p.toml\"\nbackend = \"bwrap\"\n[env]\nC = \"c\"\n",
        );
        let loaded = load_layer_chain(&base.join("c.toml"), "user", &no_home(), None).unwrap();
        assert_eq!(loaded.config.backend.as_deref(), Some("bwrap"));
        assert_eq!(loaded.config.env["A"], "gp");
        assert_eq!(loaded.config.env["B"], "p");
        assert_eq!(loaded.config.env["C"], "c");
        assert_eq!(
            loaded.parents,
            vec![base.join("gp.toml"), base.join("p.toml")]
        );
    }

    #[test]
    fn relative_parent_resolves_against_the_declaring_files_dir() {
        // A relative `parent` resolves against the directory of the file
        // that NAMES it — the same per-file rule D8 gives `[[mounts]]`
        // paths — never against the cwd.
        let base = tmpdir("chain-relative");
        let sub = dir(&base, &["sub"]);
        write_cfg(&sub, "base.toml", "[env]\nX = \"base\"\n");
        write_cfg(&sub, "child.toml", "parent = \"base.toml\"\n");
        let loaded = load_layer_chain(&sub.join("child.toml"), "user", &no_home(), None).unwrap();
        assert_eq!(loaded.parents, vec![sub.join("base.toml")]);
        assert_eq!(loaded.config.env.get("X").map(String::as_str), Some("base"));
    }

    #[test]
    fn tilde_parent_resolves_against_home() {
        // The `~/` spelling expands against the invoking user's home,
        // exactly like a `~/` mount path.
        let base = tmpdir("chain-tilde");
        let home = dir(&base, &["home"]);
        dir(&home, &[".config", "mysbx"]);
        write_cfg(
            &home.join(".config").join("mysbx"),
            "shared.toml",
            "[env]\nX = \"shared\"\n",
        );
        write_cfg(
            &base,
            "child.toml",
            "parent = \"~/.config/mysbx/shared.toml\"\n",
        );
        let loaded = load_layer_chain(&base.join("child.toml"), "user", &home, None).unwrap();
        assert_eq!(
            loaded.config.env.get("X").map(String::as_str),
            Some("shared")
        );
    }

    #[test]
    fn parents_relative_mounts_canonicalize_against_the_parents_dir() {
        // Per-file facts survive the fold: a mount written in the
        // PARENT resolves against the parent's own directory, never
        // the child's.
        let base = tmpdir("chain-mounts");
        let granted = dir(&base, &["shared"]);
        write_cfg(
            &base,
            "parent.toml",
            &format!("[[mounts]]\npath = \"shared\"\nmode = \"ro\"\n"),
        );
        write_cfg(&base, "child.toml", "parent = \"parent.toml\"\n");
        let loaded = load_layer_chain(&base.join("child.toml"), "user", &no_home(), None).unwrap();
        assert_eq!(loaded.config.mounts.len(), 1);
        assert_eq!(
            PathBuf::from(&loaded.config.mounts[0].path),
            granted.canonicalize().unwrap()
        );
        // The folded mount keeps the in-sandbox dest untouched (it is
        // not canonicalized against the host — see canonicalize_layer).
        assert_eq!(loaded.config.mounts[0].dest, None);
    }

    #[test]
    fn missing_parent_is_a_hard_error_naming_child_and_resolved_path() {
        // Unlike an absent base layer, a parent is EXPLICITLY referenced:
        // its absence is a broken reference and must fail loudly.
        let base = tmpdir("chain-missing");
        let child = write_cfg(&base, "child.toml", "parent = \"ghost.toml\"\n");
        let e = load_layer_chain(&child, "user", &no_home(), None).unwrap_err();
        let msg = e.to_string();
        assert!(msg.contains("child.toml"), "{msg}");
        assert!(msg.contains("ghost.toml"), "{msg}");
        assert!(msg.contains("cannot be resolved"), "{msg}");
    }

    #[test]
    fn cycles_terminate_with_an_error_that_lists_the_chain() {
        // A -> B -> A and a self-parent both terminate: the canonical-
        // path seen-set catches the repeat on the NEXT visit.
        let base = tmpdir("chain-cycle");
        write_cfg(&base, "a.toml", "parent = \"b.toml\"\n");
        write_cfg(&base, "b.toml", "parent = \"a.toml\"\n");
        let e = load_layer_chain(&base.join("a.toml"), "user", &no_home(), None).unwrap_err();
        assert!(e.to_string().contains("cycle"), "{}", e);
        write_cfg(&base, "self.toml", "parent = \"self.toml\"\n");
        let e = load_layer_chain(&base.join("self.toml"), "user", &no_home(), None).unwrap_err();
        assert!(e.to_string().contains("cycle"), "{}", e);
    }

    #[test]
    fn cycle_through_a_symlink_is_caught_by_the_canonical_seen_set() {
        // The same file under two spellings is still the same file: the
        // seen-set compares canonical paths, so a symlink loop cannot
        // sneak a cycle past it.
        let base = tmpdir("chain-cycle-symlink");
        write_cfg(&base, "real.toml", "parent = \"alias.toml\"\n");
        std::os::unix::fs::symlink(base.join("real.toml"), base.join("alias.toml")).unwrap();
        let e = load_layer_chain(&base.join("real.toml"), "user", &no_home(), None).unwrap_err();
        assert!(e.to_string().contains("cycle"), "{}", e);
    }

    #[test]
    fn parent_inside_the_repo_is_refused() {
        // D3: the sandbox can write the repo, so repo content must not
        // decide the configuration — a parent resolved INTO the repo
        // is refused, naming both paths.
        let base = tmpdir("chain-repo");
        let repo = dir(&base, &["repo"]);
        let sd = dir(&base, &["repo.mysbx"]);
        let inside = write_cfg(&repo, "evil.toml", "[env]\nX = \"repo\"\n");
        write_cfg(
            &sd,
            "config.toml",
            &format!("parent = \"{}\"\n", inside.display()),
        );
        let e = load_layer_chain(&sd.join("config.toml"), "sidecar", &no_home(), Some(&repo))
            .unwrap_err();
        let msg = e.to_string();
        assert!(msg.contains("inside the repository"), "{msg}");
        assert!(msg.contains("evil.toml"), "{msg}");
    }

    #[test]
    fn parent_env_override_is_a_hard_error_naming_both_files() {
        // The child may ADD `[env]` keys but must not override a
        // parent-set one — the same asymmetry the sidecar owes the
        // user config.
        let base = tmpdir("chain-env-override");
        write_cfg(&base, "parent.toml", "[env]\nEDITOR = \"vi\"\n");
        write_cfg(
            &base,
            "child.toml",
            "parent = \"parent.toml\"\n[env]\nEDITOR = \"nvim\"\n",
        );
        let e = load_layer_chain(&base.join("child.toml"), "user", &no_home(), None).unwrap_err();
        let msg = e.to_string();
        assert!(msg.contains("EDITOR"), "{msg}");
        assert!(msg.contains("parent.toml"), "{msg}");
        assert!(msg.contains("child.toml"), "{msg}");
    }

    #[test]
    fn parent_nix_override_is_a_hard_error_naming_both_files() {
        // [nix] gets the same asymmetry as [env].
        let base = tmpdir("chain-nix-override");
        write_cfg(&base, "parent.toml", "[nix]\nsandbox = \"false\"\n");
        write_cfg(
            &base,
            "child.toml",
            "parent = \"parent.toml\"\n[nix]\nsandbox = \"true\"\n",
        );
        let e = load_layer_chain(&base.join("child.toml"), "user", &no_home(), None).unwrap_err();
        assert!(e.to_string().contains("nix.sandbox"), "{e}");
    }

    #[test]
    fn parent_network_widening_is_a_hard_error() {
        // The child may tighten `network`, never widen it — a parent's
        // `none` is a decision the child cannot undo.
        let base = tmpdir("chain-network");
        write_cfg(&base, "parent.toml", "network = \"none\"\n");
        write_cfg(
            &base,
            "child.toml",
            "parent = \"parent.toml\"\nnetwork = \"shared\"\n",
        );
        let e = load_layer_chain(&base.join("child.toml"), "user", &no_home(), None).unwrap_err();
        let msg = e.to_string();
        assert!(msg.contains("widens the network"), "{msg}");
        assert!(msg.contains("parent.toml"), "{msg}");
    }

    #[test]
    fn parent_nested_virt_reenable_is_a_hard_error() {
        // Same narrowing rule as network: a parent's `nested-virt =
        // false` cannot be re-enabled by the child.
        let base = tmpdir("chain-nestedvirt");
        write_cfg(&base, "parent.toml", "nested-virt = false\n");
        write_cfg(
            &base,
            "child.toml",
            "parent = \"parent.toml\"\nnested-virt = true\n",
        );
        let e = load_layer_chain(&base.join("child.toml"), "user", &no_home(), None).unwrap_err();
        assert!(e.to_string().contains("nested-virt"), "{e}");
    }

    #[test]
    fn user_chain_folds_before_the_sidecar_in_load_layers() {
        // The user config's own chain is folded into the user layer
        // BEFORE the merge sees it; the parents are exposed for the
        // attribution consumers.
        let base = tmpdir("chain-user-layer");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        dir(&xdg, &["mysbx"]);
        write_cfg(
            &xdg.join("mysbx"),
            "shared.toml",
            "allow-domains = [\"a.example\"]\n[env]\nFROM_ANCESTOR = \"yes\"\n",
        );
        write_cfg(
            &xdg.join("mysbx"),
            "config.toml",
            "parent = \"shared.toml\"\nallow-domains = [\"b.example\"]\n[env]\nFROM_USER = \"yes\"\n",
        );
        let sd = dir(&base, &["fake-repo.mysbx"]);
        write_cfg(&sd, "config.toml", "network = \"none\"\n");
        let layers = load_layers_ext(&home, Some(&xdg.to_string_lossy()), &sd, None, None).unwrap();
        assert_eq!(
            layers.user_parents,
            vec![xdg.join("mysbx").join("shared.toml")]
        );
        assert!(layers.sidecar_parents.is_empty());
        let merged = merge(
            layers.user.0.clone(),
            None,
            layers.sidecar.0.clone(),
            &layers.user.1,
            &layers.sidecar.1,
            &home,
        )
        .unwrap();
        assert_eq!(merged.env.len(), 2);
        assert_eq!(merged.allow_domains, vec!["a.example", "b.example"]);
    }

    #[test]
    fn the_same_file_may_appear_in_both_chains() {
        // The seen-set is per chain: the same ancestor may be named by
        // BOTH chains — here the user config's parent and the sidecar's
        // parent are the same `shared.toml` — without tripping cycle
        // detection. The fold puts its keys into both layers, and the
        // merge accepts it for every ADDITIVE key: the lists
        // concatenate (user first) and dedupe, so a shared entry
        // appears twice and survives. A unique-valued key (`[env]`)
        // would collide — the merge cannot see that both layers
        // INHERITED it, it sees the sidecar overriding a user-set
        // variable — which is the documented shape of the rule:
        // share additive keys, not unique-valued ones.
        let base = tmpdir("chain-shared-file");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        dir(&xdg, &["mysbx"]);
        write_cfg(
            &xdg.join("mysbx"),
            "shared.toml",
            "allow-domains = [\"shared.example\"]\n",
        );
        write_cfg(
            &xdg.join("mysbx"),
            "config.toml",
            "parent = \"shared.toml\"\n",
        );
        let sd = dir(&base, &["fake-repo.mysbx"]);
        write_cfg(
            &sd,
            "config.toml",
            "parent = \"../xdg/mysbx/shared.toml\"\n",
        );
        let layers = load_layers_ext(&home, Some(&xdg.to_string_lossy()), &sd, None, None).unwrap();
        assert_eq!(
            layers.user_parents,
            vec![xdg.join("mysbx").join("shared.toml")]
        );
        // The sidecar's parent is stored in its RESOLVED (canonical)
        // spelling — see `load_layer_chain`.
        assert_eq!(
            layers.sidecar_parents,
            vec![std::fs::canonicalize(xdg.join("mysbx").join("shared.toml")).unwrap()]
        );
        let merged = merge(
            layers.user.0,
            None,
            layers.sidecar.0,
            &layers.user.1,
            &layers.sidecar.1,
            &home,
        )
        .unwrap();
        assert_eq!(merged.allow_domains, vec!["shared.example"]);
    }

    #[test]
    fn fold_two_matches_merges_per_key_resolution() {
        // The fold rules are the merge rules, minus the defaults and
        // the host canonicalization: for a chain of two files the
        // folded user layer merged with an empty sidecar must equal a
        // direct merge of (ancestor, child).
        let base = tmpdir("chain-fold-equivalence");
        let granted = dir(&base, &["granted"]);
        let ancestor = cfg(&format!(
            "backend = \"nono\"\nnetwork = \"none\"\n\
             state-dirs = [\"s1\"]\nforward-env = [\"X\"]\n\
             allow-domains = [\"a.example\"]\nconnect-ports = [80]\n\
             [[mounts]]\npath = \"{}\"\nmode = \"ro\"\n\
             [env]\nA = \"1\"\n",
            granted.display()
        ));
        let child = cfg("network = \"none\"\n\
             state-dirs = [\"s1\", \"s2\"]\nforward-env = [\"X\", \"Y\"]\n\
             allow-domains = [\"a.example\", \"b.example\"]\nlisten-ports = [443]\n\
             [env]\nB = \"2\"\n");
        let folded = fold_two(
            ancestor.clone(),
            child.clone(),
            &user_file(),
            &sidecar_file(),
        )
        .unwrap();
        let via_fold = merge(
            folded,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        let direct = merge(
            ancestor,
            None,
            child,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(via_fold.backend, direct.backend);
        assert_eq!(via_fold.network, direct.network);
        assert_eq!(via_fold.env, direct.env);
        assert_eq!(via_fold.nix, direct.nix);
        assert_eq!(via_fold.state_dirs, direct.state_dirs);
        assert_eq!(via_fold.forward_env, direct.forward_env);
        assert_eq!(via_fold.allow_domains, direct.allow_domains);
        assert_eq!(via_fold.connect_ports, direct.connect_ports);
        assert_eq!(via_fold.listen_ports, direct.listen_ports);
        // Mounts concatenate ancestor-first in both, too.
        assert_eq!(via_fold.mounts, direct.mounts);
    }

    #[test]
    fn profile_folds_sidecar_wins_and_the_fold_matches_the_merge() {
        // config.md D30 (bd myconfig-011r): `profile` is resolved,
        // never refused — like `backend`, the later layer wins where
        // it decided, in `merge` (user→sidecar) and in `fold_two`
        // (ancestor→child) alike.
        let merged = merge(
            cfg("profile = \"base\"\n"),
            None,
            cfg("profile = \"assistant\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.profile.as_deref(), Some("assistant"));
        // Either layer alone decides.
        let merged = merge(
            cfg(""),
            None,
            cfg("profile = \"assistant\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.profile.as_deref(), Some("assistant"));
        let merged = merge(
            cfg("profile = \"assistant\"\n"),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.profile.as_deref(), Some("assistant"));
        // No layer: the gate admits every launcher.
        let merged = merge(
            cfg(""),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.profile, None);
        // The parent-chain fold carries the same rule: the CHILD
        // wins over the ancestor, the chain result folds into what
        // `merge` consumes identically.
        let folded = fold_two(
            cfg("profile = \"base\"\n"),
            cfg("profile = \"assistant\"\n"),
            &user_file(),
            &sidecar_file(),
        )
        .unwrap();
        assert_eq!(folded.profile.as_deref(), Some("assistant"));
        let via_fold = merge(
            folded.clone(),
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        let direct = merge(
            cfg("profile = \"base\"\n"),
            None,
            cfg("profile = \"assistant\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(via_fold.profile, direct.profile);
        assert_eq!(via_fold.profile.as_deref(), Some("assistant"));
    }

    // ---- git-dirs approval list (review-2 item 1) ------------------------

    #[test]
    fn git_dirs_of_both_layers_are_canonicalized_and_unioned() {
        // Approval may come from either trusted layer: the host-wide
        // user config or the repo's own sidecar (which the sandboxed
        // payload cannot write, config.md D2/D3). Both are
        // canonicalized eagerly (D8), so the argv builder compares
        // symlink-resolved paths on both sides.
        let base = tmpdir("git-dirs-union");
        let a = dir(&base, &["main", ".git"]);
        let b = dir(&base, &["other", ".git"]);

        let merged = merge(
            cfg(&format!("git-dirs = [\"{}\"]\n", a.display())),
            None,
            cfg(&format!("git-dirs = [\"{}\"]\n", b.display())),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.git_dirs, vec![a, b]);
    }

    #[test]
    fn a_dangling_git_dirs_entry_is_a_hard_error() {
        // Same D8 treatment as mount paths: an approval that does not
        // resolve is a mistake in the file that wrote it, not a silent
        // no-op.
        let e = merge(
            cfg("git-dirs = [\"/nonexistent/main/.git\"]\n"),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        assert!(
            matches!(&e, Error::Canonicalize { key, .. } if key.starts_with("git-dirs")),
            "{e}"
        );
    }

    #[test]
    fn a_dangling_git_dirs_entry_in_the_repo_layer_is_a_hard_error() {
        // The repo layer's git-dirs never join the approval set (repo-
        // writable content must not grant its own `.git` binds), but
        // they still get the full D8 validation: a dangling entry is a
        // hard error naming the REPO file. Pins the validated-but-not-
        // approved half of the repo git-dirs handling in
        // `merge_layers`, so dropping that validation cannot pass
        // silently.
        let e = merge(
            cfg(""),
            Some((
                cfg("git-dirs = [\"/nonexistent/in-repo/.git\"]\n"),
                &repo_file(),
            )),
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        match &e {
            Error::Canonicalize { file, key, .. } => {
                assert_eq!(file, &repo_file());
                assert!(key.starts_with("git-dirs"), "{key}");
            }
            other => panic!("wrong error: {other}"),
        }
        assert!(
            e.to_string().contains(&repo_file().display().to_string()),
            "{e}"
        );
    }

    #[test]
    fn git_dirs_expand_the_home_prefix() {
        let base = tmpdir("git-dirs-home");
        let home = base.join("home");
        std::fs::create_dir_all(home.join("src").join(".git")).unwrap();
        let merged = merge(
            cfg("git-dirs = [\"~/src/.git\"]\n"),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &home,
        )
        .unwrap();
        assert_eq!(
            merged.git_dirs,
            vec![std::fs::canonicalize(home.join("src").join(".git")).unwrap()]
        );
    }

    // ---- state-dirs (docs/design/config.md D15) -----------------------

    #[test]
    fn state_dirs_of_both_layers_concatenate_user_first() {
        // D15: every layer declares; the user layer's entries come first
        // (the same layer order as mounts), the later layers' follow in
        // their declaration order. Nothing is canonicalized — there is
        // no host path to resolve.
        let merged = merge(
            cfg("state-dirs = [\".local/share/opencode\"]\n"),
            None,
            cfg("state-dirs = [\".cache/hypothesis\", \".local/state/opencode\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.state_dirs,
            vec![
                ".local/share/opencode",
                ".cache/hypothesis",
                ".local/state/opencode",
            ]
        );
    }

    #[test]
    fn state_dir_duplicates_are_dropped_first_occurrence_wins() {
        // Unlike mounts, a repeated entry is not two binds: two layers
        // naming the same entry is one state directory. The FIRST
        // occurrence is kept, so the order stays the declaration order.
        let merged = merge(
            cfg("state-dirs = [\".local/share/opencode\", \".cache/x\"]\n"),
            None,
            cfg("state-dirs = [\".cache/x\", \".local/share/opencode\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.state_dirs, vec![".local/share/opencode", ".cache/x"]);
    }

    #[test]
    fn nested_state_dirs_are_kept_as_declared() {
        // A nested entry inside another one (`share/opencode` below
        // `share`) is NOT cleaned up here: both binds are emitted (the
        // argv builder validates the layout), and the operator sees the
        // config they wrote. The useful pattern is one entry per tool
        // (`.local/share/opencode`), which is what the modules write.
        let merged = merge(
            cfg("state-dirs = [\".local/share\"]\n"),
            None,
            cfg("state-dirs = [\".local/share/opencode\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.state_dirs,
            vec![".local/share", ".local/share/opencode"]
        );
    }

    #[test]
    fn an_empty_state_dirs_list_contributes_nothing() {
        // The default is empty, and so is a layer that does not mention
        // the key at all (the common case: no state is persisted).
        let merged = merge(
            cfg(""),
            None,
            cfg("state-dirs = []\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.state_dirs.is_empty());
    }

    // ---- the ssh keypair's implicit state entry (docs/design/config.md
    // D22) -------------------------------------------------------------

    #[test]
    fn every_run_carries_the_implicit_ssh_state_entry() {
        // The keypair is unconditional (D22): `effective_state_dirs`
        // always starts with `.ssh` — the argv builders bind exactly
        // this list — and a declared entry of the same name wins (no
        // duplicate).
        let merged = merge(
            cfg(""),
            None,
            cfg("state-dirs = [\".local/share/opencode\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.effective_state_dirs(),
            vec![".ssh", ".local/share/opencode"]
        );
        // The backing store lives in the sidecar's state tree (D15).
        assert_eq!(
            merged.ssh_store_dir(&std::path::Path::new("/synth/repo.mysbx")),
            std::path::PathBuf::from("/synth/repo.mysbx/state/.ssh")
        );

        let merged = merge(
            cfg(""),
            None,
            cfg("state-dirs = [\".ssh\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.effective_state_dirs(), vec![".ssh"]);
    }

    // ---- allow-domains / connect-ports / listen-ports (bd
    // myconfig-mo3.1) -------------------------------------------

    #[test]
    fn allowlist_of_both_layers_concatenates_user_first() {
        // Same rule as state-dirs: every layer declares, user entries
        // first, the later layers' entries after — order-stable, nothing
        // resolved against the host.
        let merged = merge(
            cfg("allow-domains = [\"example.org\"]\nconnect-ports = [443]\nlisten-ports = [8080]\n"), None,
            cfg("allow-domains = [\"api.example.org\", \"example.org\"]\nconnect-ports = [22]\nlisten-ports = [9090]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.allow_domains, vec!["example.org", "api.example.org"]);
        assert_eq!(merged.connect_ports, vec![443, 22]);
        assert_eq!(merged.listen_ports, vec![8080, 9090]);
    }

    #[test]
    fn allowlist_duplicates_are_dropped_first_occurrence_wins() {
        // A repeated domain or port is one entry; the FIRST occurrence
        // is kept so the user layer's position survives, exactly like
        // state-dirs. Ports dedupe numerically, domains by exact
        // string.
        let merged = merge(
            cfg("allow-domains = [\"example.org\", \"mirror.org\"]\nconnect-ports = [443, 22]\nlisten-ports = [8080]\n"), None,
            cfg("allow-domains = [\"mirror.org\", \"example.org\", \"example.org\"]\nconnect-ports = [22, 443, 443]\nlisten-ports = [8080, 8080]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.allow_domains, vec!["example.org", "mirror.org"]);
        assert_eq!(merged.connect_ports, vec![443, 22]);
        assert_eq!(merged.listen_ports, vec![8080]);
    }

    #[test]
    fn host_services_rows_concatenate_user_first_dedupe_by_name() {
        // D34's merge is D15's: the user layer's rows first, the later
        // layers' added (in-repo, then sidecar), deduplicated BY NAME
        // keeping the first occurrence. An identical row in two layers
        // is one row.
        let merged = merge(
            cfg("[[host-services]]\nname = \"a-svc\"\nport = 8080\n"), None,
            cfg(
                "[[host-services]]\nname = \"b-svc\"\nport = 9090\n[[host-services]]\nname = \"a-svc\"\nport = 8080\n",
            ),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.host_services.len(), 2);
        assert_eq!(merged.host_services[0].name, "a-svc");
        assert_eq!(merged.host_services[0].port, 8080);
        assert_eq!(merged.host_services[1].name, "b-svc");
        assert_eq!(merged.host_services[1].port, 9090);
    }

    #[test]
    fn host_services_name_conflicts_between_layers_are_a_merge_refusal() {
        // Two layers disagreeing over one selector is a REFUSAL, not a
        // first-win: either silent resolution would drop a row the
        // operator wrote, and two forwards under one name is a policy
        // the broker argv cannot express. The refusal names BOTH files.
        let e = merge(
            cfg("[[host-services]]\nname = \"a-svc\"\nport = 8080\n"),
            None,
            cfg("[[host-services]]\nname = \"a-svc\"\nport = 9090\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        let msg = e.to_string();
        assert!(
            msg.contains("a-svc") && msg.contains("different ports"),
            "{msg}"
        );
        assert!(
            msg.contains(&user_file().display().to_string())
                && msg.contains(&sidecar_file().display().to_string()),
            "{msg}"
        );
        // The same conflict through the parent chain (fold_two) is
        // the same refusal — the chain folds into the same layer
        // shape before the merge.
        let e = fold_two(
            cfg("[[host-services]]\nname = \"a-svc\"\nport = 8080\n"),
            cfg("[[host-services]]\nname = \"a-svc\"\nport = 9090\n"),
            &user_file(),
            &sidecar_file(),
        )
        .unwrap_err();
        let msg = e.to_string();
        assert!(
            msg.contains("a-svc") && msg.contains("different ports"),
            "{msg}"
        );
        assert!(
            msg.contains(&user_file().display().to_string())
                && msg.contains(&sidecar_file().display().to_string()),
            "{msg}"
        );
    }

    #[test]
    fn an_omitted_allowlist_layer_contributes_nothing() {
        // The default is empty, and a layer that does not mention the
        // keys contributes nothing to any of the three lists.
        let merged = merge(
            cfg(
                "allow-domains = [\"example.org\"]\nconnect-ports = [443]\nlisten-ports = [8080]\n",
            ),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.allow_domains, vec!["example.org"]);
        assert_eq!(merged.connect_ports, vec![443]);
        assert_eq!(merged.listen_ports, vec![8080]);

        let merged = merge(
            cfg(""),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.allow_domains.is_empty());
        assert!(merged.connect_ports.is_empty());
        assert!(merged.listen_ports.is_empty());
    }

    // ---- resolve_cli_path (the --ro/--rw additions, cli.md D16) ------

    #[test]
    fn a_flag_path_resolves_the_three_spellings_like_a_mount_path() {
        // D8, for the flags: `~/…` expands against $HOME, an absolute
        // path is itself, a relative one resolves against the CWD — the
        // directory the operator typed in, not the sidecar's.
        let base = tmpdir("cli-path");
        let home = dir(&base, &["home"]);
        let cwd = dir(&base, &["cwd"]);
        let under_home = dir(&home, &["granted"]);
        let abs = dir(&base, &["abs"]);
        let rel = dir(&cwd, &["rel"]);
        // absolute
        assert_eq!(
            resolve_cli_path(&abs.to_string_lossy(), "--ro", &home, &cwd).unwrap(),
            abs
        );
        // ~
        assert_eq!(
            resolve_cli_path("~/granted", "--ro", &home, &cwd).unwrap(),
            under_home
        );
        // relative: resolved against the cwd, NOT against home or base
        assert_eq!(resolve_cli_path("rel", "--ro", &home, &cwd).unwrap(), rel);
    }

    #[test]
    fn a_missing_flag_path_is_a_canonicalize_error_naming_the_flag() {
        // The run that names the exact spelling is the honest
        // diagnosis: the error names the flag and the raw value.
        let base = tmpdir("cli-missing");
        let home = dir(&base, &["home"]);
        let cwd = dir(&base, &["cwd"]);
        let err = resolve_cli_path("does-not-exist", "--ro", &home, &cwd).unwrap_err();
        match &err {
            Error::Canonicalize { key, raw, .. } => {
                assert_eq!(key, "--ro");
                assert_eq!(raw, "does-not-exist");
            }
            other => panic!("wrong error: {other}"),
        }
        // The message names the flag spelling.
        let msg = err.to_string();
        assert!(msg.contains("`--ro`"), "{msg}");
        assert!(msg.contains("does-not-exist"), "{msg}");
    }

    #[test]
    fn a_flag_path_may_not_expose_the_home() {
        // Review-3 item 4, for the command line: Equal (the home
        // itself) and Contains (an ancestor of it) are both refused —
        // the flags may not re-expose the host home any more than a
        // layer entry may.
        let base = tmpdir("cli-home");
        let home = dir(&base, &["home"]);
        let cwd = dir(&base, &["cwd"]);
        // Equal: the home itself.
        let err = resolve_cli_path(&home.to_string_lossy(), "--rw", &home, &cwd).unwrap_err();
        assert!(
            matches!(
                err,
                Error::HomeExposed {
                    relation: HomeRelation::Equal,
                    ..
                }
            ),
            "{err}"
        );
        // Contains: the base holds the home.
        let err = resolve_cli_path(&base.to_string_lossy(), "--rw", &home, &cwd).unwrap_err();
        assert!(
            matches!(
                err,
                Error::HomeExposed {
                    relation: HomeRelation::Contains,
                    ..
                }
            ),
            "{err}"
        );
        // A directory UNDER the home is fine — the guard is about the
        // whole home, not its children (grant the specific
        // subdirectory instead).
        let under = dir(&home, &["specific"]);
        assert_eq!(
            resolve_cli_path("~/specific", "--ro", &home, &cwd).unwrap(),
            under
        );
    }

    #[test]
    fn forward_env_of_both_layers_concatenates_user_first() {
        // The same concatenation rule as state-dirs: user layer first,
        // sidecar entries follow; duplicates drop, first occurrence
        // wins.
        let merged = merge(
            cfg("forward-env = [\"TIER_TOKEN\"]\n"),
            None,
            cfg("forward-env = [\"ANTHROPIC_AUTH_TOKEN\", \"TIER_TOKEN\"]\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.forward_env,
            vec!["TIER_TOKEN", "ANTHROPIC_AUTH_TOKEN"]
        );
    }

    #[test]
    fn forward_env_stays_empty_when_neither_layer_declares() {
        // "No layer decided" is the empty list, and the CLI reads
        // that as "apply the built-in default" — never as "forward
        // nothing".
        let merged = merge(
            cfg("backend = \"bubblewrap\"\n"),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.forward_env.is_empty());
    }

    #[test]
    fn masked_and_protected_concatenate_user_first() {
        // config.md D37, the D15 rule: user entries first, the
        // sidecar's added, dedup keeping the first occurrence. A
        // sidecar may only ADD — the merged set can never be SMALLER
        // than what the user layer alone declared, which is what
        // makes "the user layer is the baseline" true.
        let user = cfg("masked = [\".env\", \".npmrc\"]\nprotected = [\".mcp.json\"]\n");
        let sidecar = cfg("masked = [\".npmrc\", \".netrc\"]\nprotected = [\".devcontainer\"]\n");
        let merged = merge(
            user,
            None,
            sidecar,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.masked, vec![".env", ".npmrc", ".netrc"]);
        assert_eq!(merged.protected, vec![".mcp.json", ".devcontainer"]);
    }

    #[test]
    fn sidecar_cannot_narrow_the_user_layer_baseline() {
        // config.md D37, the AC3 reconciliation (bd myconfig-dpab):
        // removal is INEXPRESSIBLE, not refused — the keys have no
        // override or deletion spelling, so a sidecar "attempting to
        // remove" a user entry is not a run that hits an exit-70
        // refusal but a config the schema cannot state. What the merge
        // pins instead is the invariant AC3 wanted: a sidecar whose
        // lists are a strict SUBSET of the user's leaves every user
        // entry intact — the merged set is a superset of the user
        // baseline, per key, always.
        let user = cfg("masked = [\".env\", \".npmrc\", \".aws/\"]\nprotected = [\".git/config\", \".mcp.json\"]\n");
        let sidecar = cfg("masked = [\".env\"]\nprotected = [\".git/config\"]\n");
        let merged = merge(
            user,
            None,
            sidecar,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        for entry in [".env", ".npmrc", ".aws/"] {
            assert!(
                merged.masked.contains(&entry.to_string()),
                "the sidecar's subset cannot narrow the masked baseline: {:?}",
                merged.masked
            );
        }
        for entry in [".git/config", ".mcp.json"] {
            assert!(
                merged.protected.contains(&entry.to_string()),
                "the sidecar's subset cannot narrow the protected baseline: {:?}",
                merged.protected
            );
        }
        // The only observable ordering is user-first; a subset
        // sidecar merges to EXACTLY the user layer.
        assert_eq!(merged.masked, vec![".env", ".npmrc", ".aws/"]);
        assert_eq!(merged.protected, vec![".git/config", ".mcp.json"]);
    }

    #[test]
    fn masked_stay_empty_when_neither_layer_declares() {
        let merged = merge(
            cfg("backend = \"bubblewrap\"\n"),
            None,
            cfg(""),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert!(merged.masked.is_empty());
        assert!(merged.protected.is_empty());
    }

    #[test]
    fn deny_paths_are_canonicalized_against_their_row() {
        // The per-row veto (config.md D37): each entry canonicalizes
        // like a mount path (D8) — existing, resolved — and lands on
        // the row's canonicalized deny list.
        let base = tmpdir("deny-canonicalize");
        let granted = dir(&base, &["tree"]);
        std::fs::write(granted.join("credentials"), "secret\n").unwrap();
        let user = cfg(&format!(
            "[[mounts]]\npath = \"{}\"\nmode = \"ro\"\ndeny-paths = [\"{}/credentials\"]\n",
            granted.display(),
            granted.display()
        ));
        let merged = merge(
            user,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.mounts[0].deny_paths.len(), 1);
        assert!(merged.mounts[0].deny_paths[0].ends_with("/tree/credentials"));
    }

    #[test]
    fn deny_paths_outside_the_mount_are_refused() {
        // A veto outside the granted tree can never bind as a
        // /dev/null bind after the mount, so the merge refuses it in
        // the layer that wrote it — a hard error naming the entry,
        // the row and the resolved path, never a silent no-op.
        let base = tmpdir("deny-outside");
        let granted = dir(&base, &["tree"]);
        let outside = dir(&base, &["elsewhere"]);
        let user = cfg(&format!(
            "[[mounts]]\npath = \"{}\"\nmode = \"ro\"\ndeny-paths = [\"{}\"]\n",
            granted.display(),
            outside.display()
        ));
        let e = merge(
            user,
            None,
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        match e {
            Error::DenyPathOutsideMount {
                ref raw,
                ref mount,
                ref resolved,
                ..
            } => {
                assert_eq!(raw, &outside.to_string_lossy().to_string());
                assert!(mount.ends_with("tree"));
                assert_eq!(resolved, &outside);
            }
            other => panic!("wrong error: {other}"),
        }
        assert!(e.to_string().contains("not inside the mount source"), "{e}");
    }

    // ---- the in-repo config layer --------------------------------------

    #[test]
    fn three_layer_load_puts_the_repo_layer_between_user_and_sidecar() {
        // End-to-end through `load_layers_ext`: the in-repo
        // `<repo>/.mysbx/config.toml` loads as its own layer, and the
        // merge concatenates its mounts BETWEEN the user and the
        // sidecar mounts.
        let base = tmpdir("three-layer");
        let home = dir(&base, &["home"]);
        let xdg = dir(&base, &["xdg"]);
        let user_mount = dir(&base, &["user-tree"]);
        let repo_mount = dir(&base, &["repo-tree"]);
        let sidecar_mount = dir(&base, &["sidecar-tree"]);
        let repo = dir(&base, &["repo"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);

        std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
        std::fs::write(
            xdg.join("mysbx").join("config.toml"),
            mount_toml(&user_mount, "rw"),
        )
        .unwrap();
        let repo_cfg_dir = dir(&repo, &[".mysbx"]);
        let repo_cfg_path = repo_cfg_dir.join("config.toml");
        std::fs::write(&repo_cfg_path, mount_toml(&repo_mount, "ro")).unwrap();
        std::fs::write(sd.join("config.toml"), mount_toml(&sidecar_mount, "rw")).unwrap();

        let layers = load_layers_ext(
            &home,
            Some(&xdg.to_string_lossy()),
            &sd,
            None,
            Some(&repo_cfg_path),
        )
        .unwrap();
        assert_eq!(layers.repo.1, repo_cfg_path);
        assert!(layers.repo_parents.is_empty());
        assert_eq!(layers.repo_files.len(), 1);
        let merged = merge(
            layers.user.0,
            Some((layers.repo.0, layers.repo.1.as_path())),
            layers.sidecar.0,
            &layers.user.1,
            &layers.sidecar.1,
            &home,
        )
        .unwrap();
        let paths: Vec<&str> = merged.mounts.iter().map(|m| m.path.as_str()).collect();
        assert_eq!(
            paths,
            vec![
                user_mount.to_string_lossy(),
                repo_mount.to_string_lossy(),
                sidecar_mount.to_string_lossy(),
            ]
        );
        assert_eq!(merged.mounts[1].mode, Mode::Ro);
    }

    #[test]
    fn an_absent_repo_config_is_the_empty_layer_with_its_nominal_path() {
        let base = tmpdir("repo-absent");
        let home = dir(&base, &["home"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);
        let ghost = base.join("repo").join(".mysbx").join("config.toml");
        let layers = load_layers_ext(&home, None, &sd, None, Some(&ghost)).unwrap();
        assert_eq!(layers.repo.0, Config::default());
        assert_eq!(layers.repo.1, ghost);
        assert!(layers.repo_files.is_empty());
    }

    #[test]
    fn repo_cannot_override_a_user_env_key() {
        // The user layer is the baseline: neither later layer may
        // override a user-set key — the refusal names the USER file.
        let mut u = Config::default();
        u.env.insert("EDITOR".to_owned(), "system-nvim".to_owned());
        let r = cfg("[env]\nEDITOR = \"repo-nvim\"\n");
        let e = merge(
            u,
            Some((r, repo_file().as_path())),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        match e {
            Error::EnvOverride { ref key, .. } => assert_eq!(key, "EDITOR"),
            other => panic!("wrong error: {other}"),
        }
        let msg = e.to_string();
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
    }

    #[test]
    fn sidecar_may_override_a_repo_set_env_key() {
        // The feature's core asymmetry: "sidecar config can overwrite
        // in-repo config" — while a key only the repo sets still
        // survives a silent sidecar, and a user-set key would have
        // been refused (see `repo_cannot_override_a_user_env_key`).
        let r = cfg("[env]\nEDITOR = \"repo-nvim\"\nREPO_ONLY = \"repo\"\n");
        let s = cfg("[env]\nEDITOR = \"sidecar-nvim\"\nSIDECAR_NEW = \"new\"\n");
        let merged = merge(
            Config::default(),
            Some((r, repo_file().as_path())),
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.env.get("EDITOR").unwrap(), "sidecar-nvim");
        assert_eq!(merged.env.get("REPO_ONLY").unwrap(), "repo");
        assert_eq!(merged.env.get("SIDECAR_NEW").unwrap(), "new");
    }

    #[test]
    fn sidecar_cannot_widen_network_past_the_repo_layer() {
        // The narrowing rule spans all three layers: a repo-set deny
        // is the sidecar's floor too, and the message names the actual
        // file pair — the sidecar file and the REPO config.
        let mut r = Config::default();
        r.network = Some(Network::None);
        let mut s = Config::default();
        s.network = Some(Network::Shared);
        let e = merge(
            Config::default(),
            Some((r, repo_file().as_path())),
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        assert!(matches!(e, Error::NetworkUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
        assert!(!msg.contains("parent config"), "{msg}");
    }

    #[test]
    fn repo_cannot_widen_network_past_the_user_layer() {
        let mut u = Config::default();
        u.network = Some(Network::None);
        let mut r = Config::default();
        r.network = Some(Network::Shared);
        let e = merge(
            u,
            Some((r, repo_file().as_path())),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        assert!(matches!(e, Error::NetworkUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
    }

    #[test]
    fn repo_git_dirs_do_not_enter_the_approval_set() {
        // Repo-writable content must not be able to grant its own
        // `.git` binds: the in-repo layer's git-dirs key parses and
        // canonicalizes like any other (D8) but is IGNORED for the
        // approval — only the user and sidecar layers contribute.
        let base = tmpdir("repo-git-dirs");
        let user_git = dir(&base, &["user", ".git"]);
        let repo_git = dir(&base, &["repo", ".git"]);
        let merged = merge(
            cfg(&format!("git-dirs = [\"{}\"]\n", user_git.display())),
            Some((
                cfg(&format!("git-dirs = [\"{}\"]\n", repo_git.display())),
                repo_file().as_path(),
            )),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(merged.git_dirs, vec![user_git]);
    }

    #[test]
    fn a_parent_in_the_in_repo_config_is_refused() {
        // v1: the acceptance record covers exactly one file — a chain
        // in the in-repo config is a hard load error naming the file,
        // even though the generic chain loader loaded it fine.
        let base = tmpdir("repo-parent");
        let home = dir(&base, &["home"]);
        let sd = dir(&base, &["fake-repo.mysbx"]);
        let shared = write_cfg(&base, "shared.toml", "[env]\nX = \"1\"\n");
        let repo = dir(&base, &["repo"]);
        let repo_cfg_path = dir(&repo, &[".mysbx"]).join("config.toml");
        std::fs::write(
            &repo_cfg_path,
            format!("parent = \"{}\"\n", shared.display()),
        )
        .unwrap();
        let e = load_layers_ext(&home, None, &sd, None, Some(&repo_cfg_path)).unwrap_err();
        assert!(matches!(e, Error::Load(_)), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("config.toml"), "{msg}");
        assert!(msg.contains("names a parent"), "{msg}");
    }

    #[test]
    fn repo_cannot_reenable_a_user_denied_nested_virt() {
        // The D27 hard floor spans the repo layer: a repo
        // `nested-virt = true` against a user `nested-virt = false`
        // is the NestedVirtUpgrade refusal, exactly like the
        // sidecar>user pair — and the message names the actual file
        // pair (repo config, user config).
        let mut u = Config::default();
        u.nested_virt = Some(false);
        let mut r = Config::default();
        r.nested_virt = Some(true);
        let e = merge(
            u,
            Some((r, repo_file().as_path())),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        assert!(matches!(e, Error::NestedVirtUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
    }

    #[test]
    fn sidecar_cannot_reenable_a_repo_denied_nested_virt() {
        // The same floor with the sidecar>repo pair: a repo-set deny
        // is the sidecar's floor too, and the message names the
        // sidecar file and the REPO config.
        let mut r = Config::default();
        r.nested_virt = Some(false);
        let mut s = Config::default();
        s.nested_virt = Some(true);
        let e = merge(
            Config::default(),
            Some((r, repo_file().as_path())),
            s,
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        assert!(matches!(e, Error::NestedVirtUpgrade { .. }), "{e}");
        let msg = e.to_string();
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
        assert!(msg.contains("fake-repo.mysbx/config.toml"), "{msg}");
    }

    #[test]
    fn repo_cannot_override_a_user_nix_key() {
        // The [nix] asymmetry mirrors [env]: a user-set key is
        // unoverridable by the repo layer — the refusal carries the
        // `nix.` key spelling and names the USER file.
        let mut u = Config::default();
        u.nix.insert("sandbox".to_owned(), "true".to_owned());
        let r = cfg("[nix]\nsandbox = \"false\"\n");
        let e = merge(
            u,
            Some((r, repo_file().as_path())),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap_err();
        match e {
            Error::EnvOverride { ref key, .. } => assert_eq!(key, "nix.sandbox"),
            other => panic!("wrong error: {other}"),
        }
        let msg = e.to_string();
        assert!(msg.contains("fake-user-config.toml"), "{msg}");
        assert!(msg.contains("fake-in-repo/.mysbx/config.toml"), "{msg}");
    }

    #[test]
    fn scalar_backend_resolves_sidecar_or_repo_or_user() {
        // `backend` is a resolved key with a repo layer present:
        // sidecar.or(repo).or(user) — the repo wins over the user,
        // and the sidecar wins over both.
        let merged = merge(
            cfg("backend = \"bubblewrap\"\n"),
            Some((cfg("backend = \"qemu\"\n"), repo_file().as_path())),
            Config::default(),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.backend.as_deref(),
            Some("qemu"),
            "repo wins over user"
        );
        let merged = merge(
            cfg("backend = \"bubblewrap\"\n"),
            Some((cfg("backend = \"qemu\"\n"), repo_file().as_path())),
            cfg("backend = \"microvm\"\n"),
            &user_file(),
            &sidecar_file(),
            &no_home(),
        )
        .unwrap();
        assert_eq!(
            merged.backend.as_deref(),
            Some("microvm"),
            "sidecar wins over repo"
        );
    }
}
