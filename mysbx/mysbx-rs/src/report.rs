// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The `--verbose` run report (docs/design/cli.md D10).
//!
//! One pure function over the values the pipeline already computed:
//! the resolved repository, the configuration layers with the paths
//! they were loaded from, the merged result, the runtime parameters
//! (`MYSBX_*` after their fallbacks) and the payload. It performs no I/O
//! and reads no environment — the caller passes everything in, so the
//! report can be asserted line by line in a unit test.
//!
//! Every line carries the `## ` stdout prefix (cli.md D9), which is what
//! keeps the report separable from the `--dry-run` argv: the argv block
//! is the only unprefixed thing on stdout, so
//! `mysbx --verbose --dry-run | grep -v '^## '` is byte-identical to the
//! plain `mysbx --dry-run` output.
//!
//! `[env]` values are printed **verbatim, not redacted** (cli.md D10):
//! `--dry-run` already prints them as `--setenv KEY VALUE`, so hiding
//! them here would buy no secrecy while making the report lie about the
//! run. Whoever can run `mysbx --verbose` can also read both config
//! files.

use crate::bwrap::{
    HostEnv, Params, Payload, Workspace, MUX_SOCKET_DIR, SANDBOX_HOME, WAYPIPE_DISPLAY,
};
use crate::config::{Display, Mode, Multiplexer};
use crate::host_hostname;
use crate::merge::Merged;
use crate::repo::Repo;
use crate::session::Session;
use std::path::{Path, PathBuf};

/// The repo-config report line's three states. "Exists on disk" and
/// "was read" are different facts in once mode (cli.md D22/D38): it
/// reads no in-repo layer, so the report must never claim `loaded`
/// for a file it never opened.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RepoConfigLine {
    /// The file is present and this run loaded it as the repo layer.
    Loaded,
    /// No `.mysbx/config.toml` in the repo.
    Absent,
    /// This run never opened the in-repo layer (once mode); whether
    /// the file exists on disk is not this run's fact.
    NotRead,
}

/// One configuration file the report shows, with the presence fact
/// the renderer needs next to its path.
pub struct LayerView<'a> {
    pub path: &'a Path,
    pub exists: bool,
}

/// The in-repo config's report view: the file and the state THIS run
/// put it in — see [`RepoConfigLine`].
pub struct RepoConfigView<'a> {
    pub path: &'a Path,
    pub state: RepoConfigLine,
}

/// Everything the report shows. Borrowed, so building it costs nothing
/// and cannot drift from the values the pipeline actually uses.
pub struct Report<'a> {
    pub repo: &'a Repo,
    /// Whether the sidecar directory exists. On a sandbox run this is
    /// always true (cli.md D13: an uninitialized repo is refused before
    /// the report is built); the flag stays because the renderer is
    /// used by tests with synthetic reports too.
    /// The report cannot say *how* the repo was
    /// resolved — `repo::resolve` does not return that — so it says what
    /// it does know: the two paths and whether the sidecar is there.
    pub sidecar_exists: bool,
    /// The user configuration layer: the path `load_layers_ext` used,
    /// and whether that file exists (an absent file is an empty layer,
    /// not an error).
    pub user_config: LayerView<'a>,
    /// The in-repo configuration path `<repo>/.mysbx/config.toml` and
    /// what THIS run did with it — see [`RepoConfigLine`].
    pub repo_config: RepoConfigView<'a>,
    pub sidecar_config: LayerView<'a>,
    /// The parent-chain ancestors that took part in this run's
    /// configuration, in load order (user chain first, then sidecar
    /// chain, deepest ancestor first within each — the sequence the
    /// files were read in). Empty when no layer names a parent.
    pub parent_configs: &'a [PathBuf],
    /// The merged, effective configuration.
    pub merged: &'a Merged,
    /// Whether `merged.backend` was set by `--backend` for THIS run
    /// (cli.md D18, bd myconfig-veg) instead of arriving from a config
    /// layer. The backend line's provenance tag — the report marks
    /// every command-line contribution (`[command line]` mounts,
    /// D16) so it never claims a decision came from a file the
    /// operator never opened.
    pub backend_from_cli: bool,
    /// How many of `merged.mounts` came from the user layer. The merge
    /// puts the user mounts first, in declaration order, then the
    /// accepted sidecar mounts — so this single number attributes every
    /// mount to its layer without re-deriving the merge.
    pub user_mount_count: usize,
    /// How many of `merged.mounts` came after both config layers —
    /// the `--ro`/`--rw` additions of the command line (cli.md D16),
    /// appended by the pipeline after the merge. The last
    /// `cli_mount_count` mounts are attributed to the command line,
    /// the ones before them split at `user_mount_count`.
    pub cli_mount_count: usize,
    /// The forwarded host variables (already filtered to the ones that
    /// were actually set).
    pub host_env: &'a HostEnv,
    /// The forward-env names a `proxy-only` run DROPPED (docs/design/
    /// config.md D28 rule 6a). Empty under every other network policy.
    pub dropped_env: &'a [String],
    /// The subset of [`Self::dropped_env`] whose NAME matched the
    /// credential shape and therefore received the fixed placeholder
    /// (`mysbx::PROXY_ONLY_PLACEHOLDER`, D28 rule 6d). The rest were
    /// dropped bare (a base-URL name keeps its baked value).
    pub placeholder_env: &'a [String],
    /// The proxy-control names this run RESERVES (backends.md D1's
    /// caveat, implemented — bd myconfig-ew9s E13): nono injects them
    /// in domain-allowlist mode, so a configured or forwarded value
    /// is dropped and marked `[config/host, ignored — set by the
    /// proxy]` instead of silently overwriting the proxy
    /// configuration. Empty under every other mode.
    pub reserved_env: &'a [String],
    pub params: &'a Params<'a>,
    /// The backend binary that would be executed (`MYSBX_BWRAP` /
    /// `MYSBX_PODMAN` / `MYSBX_NONO` after their fallbacks).
    pub bwrap_bin: &'a str,
    /// The configured backend name (`bubblewrap`, `podman-gvisor` or
    /// `nono`). The report labels the backend line with it (`bwrap:` /
    /// `podman:` / `nono:`) — the label is what an operator greps for, and a
    /// nono run claiming a `bwrap:` binary would lie.
    pub backend: &'a str,
    /// The container image of a podman-gvisor run
    /// (`MYSBX_PODMAN_IMAGE`). `None` on bubblewrap, where the line
    /// is not printed at all — a bwrap run has no image, and printing
    /// `(none)` for it would suggest a missing pin instead of an
    /// inapplicable one.
    pub image: Option<&'a str>,
    pub payload: &'a Payload,
    /// Whether this run stops before `exec` — said out loud, so the
    /// report never claims a command ran that did not.
    pub dry_run: bool,
    /// Whether this run waits and records a result (cli.md D17, bd
    /// myconfig-0ql) instead of exec'ing — the `mode:` line must not
    /// say "executing" for a run whose outcome is interpreted.
    pub result: bool,
    /// The deny-scan findings (config.md D37): dotenv/credential-
    /// shaped file paths found by the launch-time host-side walk of
    /// the ro mount sources and the workspace, pre-rendered as
    /// report lines (the walk itself lives in lib.rs — this module
    /// is pure, so the caller passes the strings in). Report-only:
    /// no masking, no refusal.
    pub deny_scan: Vec<String>,
}

/// Render the report as `## `-prefixed stdout lines, without trailing
/// newlines (the caller prints them one per line).
pub fn lines(r: &Report<'_>) -> Vec<String> {
    let mut out = Vec::new();
    let mut p = |s: String| out.push(format!("## {s}"));

    p(format!("mysbx {} — run configuration", crate::VERSION));
    p(format!("repo root:      {}", r.repo.root.display()));
    // Review-1 finding 4: git metadata a `.git` FILE points at is bound
    // rw into the sandbox — it must be said out loud, like the rest of
    // the run configuration, because it is host state outside the repo
    // the sandbox can write.
    for g in &r.repo.git_dirs {
        p(format!("git metadata:   {} (bound rw)", g.display()));
    }
    // The worktrees sibling is an implicit rw bind too, discovered per
    // run (see [`crate::repo::Repo::worktrees`]): what the report must
    // say is THAT it is bound and WHY the operator never wrote a
    // `[[mounts]]` entry for it.
    if let Some(worktrees) = &r.repo.worktrees {
        p(format!(
            "worktrees:      {} (bound rw, implicit — exists next to the repo)",
            worktrees.display()
        ));
    }
    p(format!(
        "sidecar:        {} ({})",
        r.repo.sidecar.display(),
        if r.sidecar_exists {
            "exists"
        } else {
            "missing"
        }
    ));
    p(format!(
        "user config:    {} ({})",
        r.user_config.path.display(),
        present(r.user_config.exists)
    ));
    p(format!(
        "repo config:    {} ({})",
        r.repo_config.path.display(),
        match r.repo_config.state {
            RepoConfigLine::Loaded => "loaded",
            RepoConfigLine::Absent => "absent — empty layer",
            RepoConfigLine::NotRead => "not read (once mode)",
        }
    ));
    p(format!(
        "sidecar config: {} ({})",
        r.sidecar_config.path.display(),
        present(r.sidecar_config.exists)
    ));
    // The parent chains (config.md D29): the report names every file
    // that decided the run — an inherited key is invisible otherwise,
    // its writer never opened by the operator.
    for path in r.parent_configs {
        p(format!("parent config:   {} (loaded)", path.display()));
    }
    p(format!(
        "backend:        {}{}",
        r.merged.backend.as_deref().unwrap_or("(none)"),
        if r.backend_from_cli {
            "  [--backend]"
        } else {
            ""
        }
    ));
    // The shared and denied strings are byte-identical to the pre-D20
    // output (the goldens depend on it); proxy-only names its channel.
    match r.merged.network {
        crate::config::Network::Shared => {
            p("network:        shared (--share-net)".to_string());
        }
        crate::config::Network::None => {
            p("network:        denied (--unshare-all, no --share-net)".to_string());
        }
        crate::config::Network::ProxyOnly => {
            match &r.params.egress {
                // The SOURCE names where the channel comes from: the
                // run's own directory under a broker (docs/design/egress.md
                // E3/E4), the host's static forwarder directory without
                // one. The in-sandbox destination is fixed either way.
                // The qemu VM backend's channel is guestfwd (bd
                // myconfig-krab): the guest dials the SLiRP gateway,
                // not a loopback the payload could reach — the
                // spelling must not lie about where the fence sits.
                // The krun VM backend's channel is the explicit
                // vsock (bd myconfig-ild7 — C3): the guest has NO
                // net device at all, and the baked bridge serves
                // the payload's loopback URLs over AF_VSOCK — named
                // so the fence's shape is visible next to qemu's.
                Some(e) if r.backend == "microvm-qemu" => p(format!(
                    "network:        proxy-only (restricted NIC; 10.0.2.2:{} -> {}/{} via the guestfwd relay from {})",
                    e.port,
                    crate::bwrap::EGRESS_DIR,
                    e.socket,
                    e.socket_dir,
                )),
                Some(e) if r.backend == "krun" => p(format!(
                    "network:        proxy-only (no net device; 127.0.0.1:{} -> {}/{} via the guest vsock bridge from {})",
                    e.port,
                    crate::bwrap::EGRESS_DIR,
                    e.socket,
                    e.socket_dir,
                )),
                // The microvm-ch channel is the hybrid vsock (bd
                // myconfig-fo1r — C2): the same no-NIC guest shape
                // as the krun twin's, but the host half is a relay
                // LISTENER the VMM connects to (CH's mux socket
                // convention), not the VMM's own connect — named
                // so the two vsock fences stay distinguishable.
                Some(e) if r.backend == "microvm-ch" => p(format!(
                    "network:        proxy-only (no net device; 127.0.0.1:{} -> {}/{} via the guest vsock bridge and the host relay from {})",
                    e.port,
                    crate::bwrap::EGRESS_DIR,
                    e.socket,
                    e.socket_dir,
                )),
                Some(e) => p(format!(
                    "network:        proxy-only (unshared netns; 127.0.0.1:{} -> {}/{} via the relay from {})",
                    e.port,
                    crate::bwrap::EGRESS_DIR,
                    e.socket,
                    e.socket_dir,
                )),
                // Unreachable for a runnable run (the builder refuses a
                // channel-less profile); said out loud rather than
                // guessed if a caller ever builds a report without one.
                None => p(
                    "network:        proxy-only (no enforced channel — the run is refused)"
                        .to_string(),
                ),
            }
        }
        // The fvi public profile (bd myconfig-fvi): the same unshared
        // netns and relay channel, with the broker's public CONNECT
        // lane — the report says what the lane's rule is.
        crate::config::Network::Public => {
            match &r.params.egress {
                Some(e) => p(format!(
                    "network:        public (unshared netns; 127.0.0.1:{} -> {}/{} via the relay from {}; CONNECT gated by the deny set)",
                    e.port,
                    crate::bwrap::EGRESS_DIR,
                    e.socket,
                    e.socket_dir,
                )),
                None => p(
                    "network:        public (no enforced channel — the run is refused)"
                        .to_string(),
                ),
            }
        }
    }
    // The D21 allowlist, when a layer declared one: it narrows a SHARED
    // network only (proxy-only/denied refuse it earlier), so the line
    // appears exactly when it governs the run.
    let allow: Vec<String> = [
        (!r.merged.allow_domains.is_empty())
            .then(|| format!("domains {}", r.merged.allow_domains.join(", "))),
        (!r.merged.connect_ports.is_empty()).then(|| {
            format!(
                "connect-ports {}",
                r.merged
                    .connect_ports
                    .iter()
                    .map(u16::to_string)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        }),
        (!r.merged.listen_ports.is_empty()).then(|| {
            format!(
                "listen-ports {}",
                r.merged
                    .listen_ports
                    .iter()
                    .map(u16::to_string)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        }),
    ]
    .into_iter()
    .flatten()
    .collect();
    // The D21 allowlist line: printed only when a layer set an allowlist
    // key or the network rides the broker (proxy-only's model-endpoint
    // lane; the public profile's deny-set lane names its rule too), so
    // a shared config without one keeps its `--verbose` output.
    if !allow.is_empty() || r.merged.network.is_brokered() {
        p(format!(
            "allowlist:      {}",
            if allow.is_empty() {
                match r.merged.network {
                    crate::config::Network::Public => {
                        "the public lane: every target, gated by the deny set (RFC1918, CGNAT, 240/4, ULA, metadata)".to_owned()
                    }
                    _ => "none (proxy-only grants only the model endpoint)".to_owned(),
                }
            } else {
                allow.join("; ")
            }
        ));
    }
    // The D34 host-service rows, when a layer declared them: they
    // ride the broker channel the report just named, and the
    // operator should see which named host loopback forwards this
    // run carries without cross-referencing the broker argv block.
    if !r.merged.host_services.is_empty() {
        p(format!(
            "host-services:  {}",
            r.merged
                .host_services
                .iter()
                .map(|row| format!("{}:{}", row.name, row.port))
                .collect::<Vec<_>>()
                .join(", ")
        ));
    }
    // The D28 rule 6a drop list: every forward-env name beyond the
    // terminal/locale/editor base, said out loud rather than silently
    // narrowed. A name that got the rule-6d placeholder says so; the
    // rest are dropped bare.
    for name in r.dropped_env {
        if r.placeholder_env.iter().any(|n| n == name) {
            p(format!(
                "env dropped:    {name} [dropped — set to placeholder \"{}\", D28]",
                crate::PROXY_ONLY_PLACEHOLDER
            ));
        } else {
            p(format!(
                "env dropped:    {name} [dropped — network = \"proxy-only\", D28]"
            ));
        }
    }

    // The nix store this run sees (docs/design/guest-store.md): said
    // out loud like the network — which store backs the sandbox is a
    // property of every run, and a baked VM is a materially different
    // machine than a shared-store one (no host store path at all).
    // The resolved value includes the baked DEFAULT of a pinned
    // host's VM run, so a silent config reports what actually runs.
    p(format!(
        "store:          {}",
        if r.merged.resolved_store().is_baked() {
            "baked — the guest-own store disk (no host store path)"
        } else {
            "host — the whole read-only /nix/store share"
        }
    ));

    // Nested virt (docs/design/config.md D27), VM backends only:
    // said out loud because a repo sidecar ALONE can enable it — a
    // user who never wrote the key still gets a materially
    // different machine (the host's CPU model exposed by -cpu host,
    // its own /dev/kvm, a widened host KVM attack surface), and the
    // report is where that difference must surface, not in a boot
    // failure. A backend that cannot hand the guest the feature has
    // already CLEARED the merged key (lib.rs) and prints its own
    // warning, so `false` needs no qualifier here.
    if r.merged.nested_virt {
        p(format!(
            "nested-virt:    on — the guest gets /dev/kvm and the host CPU model \
           ({}, D27)",
            r.backend
        ));
    }

    // The clone-mode demand (config.md D35): said out loud for the
    // same reason the profile gate's refusal is — a sidecar ALONE
    // can set it, and the operator who typed a bare `mysbx` and got
    // a refusal reads here what the configuration demands. On an
    // admitted run (a clone run) the line names the demand too, so
    // the report of the run states which mount shape it enforces.
    if r.merged.must_use_session {
        p(
            "must-use-session: on — only `--session` clone runs are admitted \
           (D35)"
                .to_string(),
        );
    }

    // The writable-grant hygiene sets (config.md D37): listed like
    // the mounts are — a masked path is the one place the run's
    // repo mount is narrower than "rw and wholesale", and the
    // operator reading the report must see it. Mask wins over
    // protect: a path in both sets is masked only — compared as
    // PATHS, so a trailing-`/` spelling difference never lets a
    // protect slip past a mask (PR-119 finding 6).
    if !r.merged.masked.is_empty() {
        // Existence at launch is the contract (PR-119 round-2 A): an
        // absent entry is skipped, never materialized — under the rw
        // workspace bind the stub would land on the host checkout —
        // so the payload can create it; the launcher warns when it
        // appears.
        p(format!(
            "masked:         {} (present entries bound to /dev/null or an empty ro dir; absent ones skipped and creatable, warned about once created — D37)",
            r.merged.masked.join(", ")
        ));
    }
    if !r.merged.protected.is_empty() {
        let protected_only: Vec<String> = r
            .merged
            .protected
            .iter()
            // Path-based containment (PR-119 finding 6): a protect at
            // or below a mask is covered by the mask (`Merged::masked_covers`,
            // the one shared idiom) — the report and the argv must not
            // disagree about which one wins.
            .filter(|e| !r.merged.masked_covers(e))
            .cloned()
            .collect();
        if !protected_only.is_empty() {
            // PR-119 round-2 C: a protect ABOVE a mask is still
            // emitted (first), with the masked subpath carved out by
            // the mask's later bind — the line says so, so the report
            // cannot read as if the whole directory were opaque.
            let shown: Vec<String> = protected_only
                .iter()
                .map(|e| {
                    let dir = std::path::Path::new(e.trim_end_matches('/'));
                    let below: Vec<&str> = r
                        .merged
                        .masked
                        .iter()
                        .filter(|m| std::path::Path::new(m.trim_end_matches('/')).starts_with(dir))
                        .map(|m| m.trim_end_matches('/'))
                        .collect();
                    if below.is_empty() {
                        e.to_string()
                    } else {
                        format!("{e} (masked below: {})", below.join(", "))
                    }
                })
                .collect();
            p(format!(
                "protected:      {} (present entries bound ro, absent ones skipped and creatable, warned about once created — D37)",
                shown.join(", ")
            ));
        }
    }
    // The per-row `deny-paths` vetoes: one line per row that carries
    // any, the same one-per-entry shape the mounts get.
    for m in &r.merged.mounts {
        if !m.deny_paths.is_empty() {
            p(format!(
                "deny-paths:     {} (bound to /dev/null inside the mount of {} — D37)",
                m.deny_paths.join(", "),
                m.path
            ));
        }
    }
    // The deny-scan findings (config.md D37): report-only warnings
    // from the launch-time walk of the ro mount sources and the
    // workspace — dotenv/credential-shaped files the configuration
    // did NOT mask. One `warning:` line each, never a refusal and
    // never a mask: the report is where the operator reads what the
    // run is about to expose.
    for finding in &r.deny_scan {
        p(format!("warning:        {finding}"));
    }

    // The workspace of this run (workspace.md D1): the live repo —
    // the default, said out loud like the multiplexer is, because
    // "which tree does this run write" is a property of every run —
    // or the named session's clone (D3: bound rw at the repo's own
    // path, host repo not mounted, every configured mount forced ro
    // by D4). The clone-creation state is the caller's business; the
    // report describes the run as it stands.
    match r.params.workspace {
        Workspace::Task { dir } => p(format!(
            "workspace:      task — explicit directory {} bound rw (no repository discovered)",
            dir.display()
        )),
        Workspace::Live => {
            p("workspace:      live — the repo itself, bound rw (the default)".to_string())
        }
        Workspace::Once { worktrees } => p(format!(
            "workspace:      once — the repo itself, bound rw; the ephemeral worktrees {} bound rw at the host's `<repo>__worktrees` path",
            worktrees.display(),
        )),
        Workspace::Clone { clone, .. } => p(format!(
            "workspace:      clone run — {} bound rw at {} (the host repo is not mounted)",
            clone.display(),
            r.repo.root.display(),
        )),
    }

    // Mounts, in argv order: the implicit workspace bind first (the
    // repo in a live run, config.md D13; the session's clone at the
    // repo's own path in a clone run, workspace.md D3), then the
    // worktrees sibling (implicit, when it exists — a live run only,
    // D3), then the configured mounts in declaration order. In a
    // clone run every configured mount is forced ro (D4), and the
    // report marks every downgraded entry — the operator must see
    // which entries the mode narrowed, not just a changed letter.
    let clone_run = matches!(r.params.workspace, Workspace::Clone { .. });
    p(format!(
        "mounts:         {} (in declaration order)",
        r.merged.mounts.len()
            + 1
            + if clone_run {
                1
            } else {
                r.repo.worktrees.iter().count()
            }
    ));
    match r.params.workspace {
        Workspace::Task { dir } => p(format!(
            "  rw {} -> {}  [task directory]",
            dir.display(),
            dir.display()
        )),
        Workspace::Live | Workspace::Once { .. } => p(format!(
            "  rw {} -> {}  [repo, implicit]",
            r.repo.root.display(),
            r.repo.root.display()
        )),
        Workspace::Clone { clone, .. } => p(format!(
            "  rw {} -> {}  [session clone, implicit]",
            clone.display(),
            r.repo.root.display()
        )),
    }
    match r.params.workspace {
        // A live run binds the host's sibling — created by this run when
        // it was an interactive one (config.md D13).
        Workspace::Task { .. } => {}
        Workspace::Live => {
            if let Some(worktrees) = &r.repo.worktrees {
                p(format!(
                    "  rw {} -> {}  [worktrees, implicit]",
                    worktrees.display(),
                    worktrees.display()
                ));
            }
        }
        // An once run binds the TEMP ROOT's worktrees directory at the
        // host sibling's path (cli.md D22) — the host path is never
        // touched.
        Workspace::Once { worktrees } => {
            let dest = Session::worktrees_dest(r.repo).unwrap_or_else(|| worktrees.to_path_buf());
            p(format!(
                "  rw {} -> {}  [once worktrees, implicit]",
                worktrees.display(),
                dest.display()
            ));
        }
        // A clone run binds the SESSION's own worktrees directory at the
        // host's sibling path (workspace.md D3) — never the host's.
        Workspace::Clone { worktrees, .. } => {
            let dest = Session::worktrees_dest(r.repo).unwrap_or_else(|| worktrees.to_path_buf());
            p(format!(
                "  rw {} -> {}  [session worktrees, implicit]",
                worktrees.display(),
                dest.display()
            ));
        }
    }
    for (i, m) in r.merged.mounts.iter().enumerate() {
        let layer = if i < r.user_mount_count {
            "user config"
        } else if i + r.cli_mount_count >= r.merged.mounts.len() {
            "command line"
        } else {
            "sidecar config"
        };
        // D4: a clone run downgrades every rw entry to ro. The report
        // shows the EFFECTIVE mode and marks the downgrade, so a
        // configured `mode = "rw"` never silently reads as if it
        // applied.
        let (mode, downgrade) = if clone_run && m.mode == Mode::Rw {
            ("ro", ", downgraded — clone run")
        } else {
            (
                match m.mode {
                    Mode::Ro => "ro",
                    Mode::Rw => "rw",
                },
                "",
            )
        };
        p(format!(
            "  {mode} {} -> {}  [{layer}{downgrade}]",
            m.path,
            m.dest.as_deref().unwrap_or(&m.path),
        ));
    }

    // The sandbox's own home (config.md D14): a tmpfs, not a bind, so it
    // is not part of the mount list above — but an operator reading the
    // report must see where `$HOME` points and that it is not the host's.
    // State dirs (D15) bind subdirectories of it to sidecar-backed
    // stores, so with any declared entry the parenthetical says so
    // instead of implying an all-ephemeral home — EXCEPT in a clone
    // run, where the state-dirs are not handled at all (workspace.md
    // D4): the home stays all-ephemeral and the report must not claim
    // a persistence the run does not perform.
    //
    // The nono backend needs no special case (docs/design/
    // backends.md D1): it is layered on the bubblewrap layout, so
    // the home is the same tmpfs and the same state binds.
    let effective_state_dirs = r.merged.effective_state_dirs();
    if effective_state_dirs.is_empty() || clone_run {
        p(format!(
            "home:           {SANDBOX_HOME} (tmpfs; the host home is not mounted)"
        ));
    } else {
        p(format!(
            "home:           {SANDBOX_HOME} (tmpfs + {} state dir(s) persisted in the sidecar; the host home is not mounted)",
            effective_state_dirs.len(),
        ));
    }

    // State dirs (config.md D15), in declaration order: what the sandbox
    // persists across runs and where the backing store lives. They are
    // implicit binds like the repo, so they belong with the mount
    // listing's provenance, not buried in prose. The implicit `.ssh`
    // of the unconditional keypair (config.md D22) is listed like a
    // declared one
    // — it IS a state entry, and the ssh-key line below names the
    // keypair itself. In a clone run the state dirs (the implicit
    // `.ssh` included) are OFF (workspace.md D4) — said out loud when
    // anything was declared, so the difference to a live run is visible
    // instead of implied by absence.
    if !effective_state_dirs.is_empty() && clone_run {
        p(format!(
            "state dirs:     off in a clone run ({} declared, not handled — workspace.md D4)",
            effective_state_dirs.len()
        ));
    }
    if !effective_state_dirs.is_empty() && !clone_run {
        p(format!(
            "state dirs:     {} (rw, persisted in the sidecar)",
            effective_state_dirs.len()
        ));
        // The in-sandbox path in full (`/mysbx-home/<entry>`), not the
        // bare entry: the report is read against the argv, where the
        // dest is spelled out, and `/<entry>` would read like a path at
        // the sandbox root.
        for entry in &effective_state_dirs {
            p(format!(
                "  {SANDBOX_HOME}/{entry} <-> {}  [state]",
                r.repo.sidecar.join("state").join(entry).display()
            ));
        }
    }

    // The sandbox's own SSH keypair (docs/design/config.md D22): a
    // run binds `<sidecar>/state/.ssh` at the sandbox `~/.ssh`
    // — an implicit state entry, so its provenance belongs here next to
    // the state dirs, not buried in prose. The PRIVATE key never
    // leaves the sidecar/sandbox; the line names the paths so the
    // operator can check the bind against the argv.
    if !clone_run {
        p(format!(
            "ssh key:        {SANDBOX_HOME}/.ssh <-> {}  [generated, ed25519]",
            r.merged.ssh_store_dir(&r.repo.sidecar).display()
        ));
    }

    // Environment. Values are shown verbatim; see the module docs for
    // why they are not redacted.
    p(format!(
        "env:            {} forwarded from the host, {} from [env] (values shown verbatim — they may be secrets)",
        r.host_env.len(),
        r.merged.env.len(),
    ));
    let display_on = r.merged.display.is_waypipe();
    for (k, v) in r.host_env {
        // Both sections are printed in argv order (host first, `[env]`
        // second), and the argv builder lets the later `--setenv` win —
        // so a host variable that `[env]` also sets never reaches the
        // payload. Say so, instead of listing the same name twice with
        // two values and no hint which one applies.
        if r.reserved_env.iter().any(|n| n == k) {
            p(format!("  {k}={v}  [host, ignored — set by the proxy]"));
        } else if infrastructure(k, display_on) {
            p(format!("  {k}={v}  [host, ignored — set by mysbx]"));
        } else if r.merged.env.contains_key(k) {
            p(format!("  {k}={v}  [host, overridden by [env]]"));
        } else {
            p(format!("  {k}={v}  [host]"));
        }
    }
    for (k, v) in &r.merged.env {
        if r.reserved_env.iter().any(|n| n == k) {
            p(format!("  {k}={v}  [config, ignored — set by the proxy]"));
        } else if infrastructure(k, display_on) {
            // `HOME` and `PATH` are set after `[env]` (config.md D14), so
            // a layer that names them never reaches the payload.
            p(format!("  {k}={v}  [config, ignored — set by mysbx]"));
        } else {
            p(format!("  {k}={v}  [config]"));
        }
    }
    // `HOME` is infrastructure (config.md D14) on every backend that
    // builds a sandbox home: bwrap and podman point it at the tmpfs,
    // and the layered nono backend builds on the same bubblewrap
    // layout (docs/design/backends.md D1) — its pinned `env` applies
    // the same value between nono and the payload.
    p(format!("  HOME={SANDBOX_HOME}  [sandbox home]"));
    p(format!("  PATH={}  [tools]", r.params.tools_path));
    // The sandbox's own identity (bd myconfig-3nn): the merged
    // backend and multiplexer, exported to the payload as
    // MYSBX_BACKEND / MYSBX_MULTIPLEXER — reported here like HOME and
    // PATH so the operator sees what the in-sandbox agent reads.
    p(format!(
        "  MYSBX_BACKEND={}  [merged backend]",
        r.merged.backend.as_deref().unwrap_or_default()
    ));
    p(format!(
        "  MYSBX_MULTIPLEXER={}  [merged multiplexer]",
        r.merged.multiplexer.name()
    ));
    // The outer host's name (bd myconfig-5wf): exported as
    // MYSBX_HOST, reported here like the identity pair above so the
    // operator sees the machine name the in-sandbox agent reads.
    if let Some(host) = host_hostname() {
        p(format!("  MYSBX_HOST={host}  [outer host]"));
    }
    // The merged network policy (bd myconfig-w44l), reported like
    // the identity entries above so the operator sees what the
    // in-sandbox agent reads about its own connectivity.
    p(format!(
        "  MYSBX_NETWORK={}  [merged network]",
        r.merged.network.name()
    ));
    // The pinned CA bundle belongs in the report for the same reason
    // as the nix.conf and `/bin/sh` lines below: which trust anchors
    // the sandbox's TLS tools use — the wrapper's own `nss-cacert`, or
    // whatever the host `/etc` layout serves via the resolver binds —
    // is a property of the run (bd myconfig-938).
    for (k, v) in [
        ("SSL_CERT_FILE", r.params.ca_bundle),
        ("GIT_SSL_CAINFO", r.params.ca_bundle),
        ("NIX_SSL_CERT_FILE", r.params.ca_bundle),
    ] {
        if let Some(b) = v {
            p(format!("  {k}={b}  [pinned CA bundle]"));
        }
    }

    // The backend binary, labeled by the backend itself: `bwrap:` for
    // the bubblewrap backend, `podman:` for podman-gvisor (which also
    // names its image — the container the run starts is as much a
    // property of the run as the binary a bwrap run execs), `nono:`
    // for the nono backend — which is layered on the bubblewrap
    // layout (docs/design/backends.md D1), so the executed binary IS
    // bwrap and the label is what keeps the report honest: the argv
    // it describes wraps `nono run` inside the bwrap argv.
    match r.backend {
        "podman-gvisor" | "podman-krun" => {
            p(format!("podman:         {}", r.bwrap_bin));
            if let Some(image) = r.image {
                p(format!("image:          {image}"));
            }
        }
        // The direct-libkrun backend (backends.md D3): layered like
        // nono — bwrap builds the host-side view, the mysbx-krun
        // launcher inside it starts the VM — so the label names the
        // chain, exactly like the nono line does. The qemu (D9) and
        // CH (D11) twins chain the same way with their own launchers.
        "krun" => p(format!(
            "krun:           {} (layered — bwrap builds the view, mysbx-krun starts the VM)",
            r.bwrap_bin
        )),
        "microvm-qemu" => p(format!(
            "microvm-qemu:   {} (layered — bwrap builds the view, mysbx-microvm-qemu starts the VM)",
            r.bwrap_bin
        )),
        "microvm-ch" => p(format!(
            "microvm-ch:     {} (layered — bwrap builds the view, mysbx-microvm-ch starts the VM)",
            r.bwrap_bin
        )),
        "nono" => p(format!(
            "nono:           {} (layered — bwrap builds the view, nono runs inside)",
            r.bwrap_bin
        )),
        _ => p(format!("bwrap:          {}", r.bwrap_bin)),
    }
    p(format!("shell:          {}", r.params.shell));
    p(format!("tools PATH:     {}", r.params.tools_path));
    // Review-2 item 3: the host's /etc/nix/nix.conf is never mounted
    // (it may hold access-tokens); what the sandbox sees is the
    // generated, credential-free file the wrapper pins — or nothing.
    // Both states belong in the report: "nix reads no configuration"
    // is as much a property of the run as which shell it starts.
    // Under podman-gvisor there is no nix inside the sandbox at all
    // (the image ships none; a writable-store mechanism like the
    // gvisor tier's `--nix` volume is deliberately out of scope for
    // this backend), so the line says that instead of implying nix
    // would merely read its defaults.
    p(format!(
        "nix.conf:       {}",
        match (r.backend, r.params.nix_conf) {
            ("podman-gvisor", _) | ("podman-krun", _) => "(none — no nix inside the sandbox)",
            (_, Some(conf)) => conf,
            (_, None) => "(none — nix uses its defaults)",
        }
    ));
    // The `/bin/sh` state belongs in the report for the same reason
    // as the nix.conf line above: whether tmux `run-shell` jobs and
    // `#!/bin/sh` shebangs can run at all inside this sandbox is a
    // property of the run, not packaging detail — an unwrapped build
    // (or a host that pins nothing) gets a sandbox without `/bin/sh`,
    // and the failing hooks that follow are diagnosable from here.
    // Under podman-gvisor there is no `/bin/sh` pin at all: the image
    // provides its own (bd myconfig-wao), so the line says so instead
    // of claiming the sandbox has none.
    p(format!(
        "/bin/sh:        {}",
        match (r.backend, r.params.bin_sh) {
            ("podman-gvisor", _) | ("podman-krun", _) => "(the container image's own /bin/sh)",
            (_, Some(sh)) => sh,
            (_, None) => "(none — no /bin/sh inside the sandbox)",
        }
    ));
    // The CA bundle is a pin like `MYSBX_NIX_CONF`: named in the
    // report both ways — the pinned store path when the wrapper set
    // one, the honest absence when it did not (the run then relies on
    // the resolver binds of `/etc/ssl` + `/etc/static` alone).
    // Under podman-gvisor there is no pin either: the image carries
    // its own bundle in its OCI env (bd myconfig-wao).
    p(format!(
        "ca-bundle:      {}",
        match (r.backend, r.params.ca_bundle) {
            ("podman-gvisor", _) | ("podman-krun", _) => "(the container image's own CA bundle)",
            (_, Some(b)) => b,
            (_, None) => "(none — TLS trust anchors come from the /etc/ssl bind)",
        }
    ));
    // The multiplexer (config.md D17 / cli.md D11): which one was
    // selected, what replaces the shell, where its private socket
    // lives, and — for the `run` form — that this run keeps the plain
    // payload after all. Saying the socket path out loud is the point:
    // "the socket is inside the sandbox" is the isolation claim, and
    // the report is where an operator checks it against the argv.
    // Printed for `none` too: which payload an interactive run starts
    // is a property of every run, and the value now has six possible
    // answers rather than a silent "off".
    let mux = r.merged.multiplexer;
    if !mux.starts_a_session() {
        p("multiplexer:    none — no session is started".to_string());
    } else {
        match r.payload {
            Payload::Shell => {
                if r.backend == "podman-krun" {
                    p(format!(
                        "multiplexer:    {mux} — private socket dir {} (the guest's own /dev/shm tmpfs; no host tmux server is reachable)",
                        crate::podman_gvisor::KRUN_MUX_SOCKET_DIR
                    ));
                } else {
                    p(format!(
                        "multiplexer:    {mux} — private socket dir {MUX_SOCKET_DIR} (inside the sandbox home tmpfs; no host tmux server is reachable)"
                    ));
                }
                p(format!(
                    "  entry:        {}",
                    r.params
                        .mux_entry
                        .unwrap_or("(none pinned — the run is refused)")
                ));
                // herdr places worktrees in the workmux sibling
                // (D13/D17): the entry points herdr's `[worktrees]`
                // directory at `<repo>__worktrees` when the argv
                // builder bound it, so the report says where a
                // herdr-spawned worktree lands — the placement claim,
                // checked against the `worktrees:` bind line above.
                // Clone runs mount no sibling (workspace.md D3), so
                // there the entry finds no directory and herdr keeps
                // its default — the report says that too, rather than
                // claiming a placement the sandbox cannot make.
                if mux == Multiplexer::Herdr {
                    match (
                        &r.repo.worktrees,
                        r.params.workspace.clone(),
                    ) {
                        (Some(worktrees), Workspace::Live) => p(format!(
                            "  worktrees:    {} — herdr's worktree root (checkouts land below <repo>/<branch-slug>)",
                            worktrees.display()
                        )),
                        (_, Workspace::Live) => p(
                            "  worktrees:    herdr keeps its own default — no worktrees sibling exists next to the repo (config.md D13)"
                                .to_string(),
                        ),
                        (_, Workspace::Clone { .. }) => p(
                            "  worktrees:    herdr keeps its own default — a clone run binds no __worktrees sibling (workspace.md D3)"
                                .to_string(),
                        ),
                        (_, Workspace::Once { .. }) => p(
                            "  worktrees:    the once-run's temp worktrees are bound at `<repo>__worktrees` — herdr's checkouts land there and vanish with the run (cli.md D22)"
                                .to_string(),
                        ),
                        // Task uses a Command payload; this arm keeps the match total.
                        (_, Workspace::Task { .. }) => p(
                            "  worktrees:    task mode binds no repository worktrees (task.md T2)"
                                .to_string(),
                        ),
                    }
                }
            }
            Payload::Command(_) => p(format!(
                "multiplexer:    {mux}, but not applied — it replaces the INTERACTIVE payload only (cli.md D11)"
            )),
        }
    }

    // The display channel (config.md D18): which one a run uses, where
    // its guest socket lands, and — when nothing is pinned — that the
    // run is refused. The host client binary and the in-sandbox socket
    // path are the two facts an operator checks the argv against.
    match r.merged.display {
        Display::Off => p("display:         off — the run is headless".to_string()),
        Display::Waypipe => match r.params.waypipe.as_ref() {
            Some(wp) => {
                p(format!(
                        "display:         waypipe — socket {}/waypipe.sock (host side), guest display {} under {SANDBOX_HOME}",
                        wp.socket_dir,
                        WAYPIPE_DISPLAY,
                    ));
                p(format!("  guest bin:    {}", wp.guest_bin));
            }
            None => p(
                "display:         waypipe, refused — no waypipe pinned (MYSBX_WAYPIPE)".to_string(),
            ),
        },
    }

    match r.payload {
        Payload::Shell if mux.starts_a_session() => p(format!(
            "payload:        {mux} session {}",
            r.params.mux_entry.unwrap_or("(none pinned)")
        )),
        Payload::Shell => p(format!("payload:        shell {}", r.params.shell)),
        // Space-joined for readability only; the exact, unambiguous
        // argument vector is what `--dry-run` prints.
        Payload::Command(args) => p(format!("payload:        command {}", args.join(" "))),
    }
    // The resolved agent (config.md D32, bd myconfig-fv4h): the
    // one line every run gets, `none` included — the parity guard
    // of the bead (a seeded `default-agent = "pi"` must behave like
    // the baked script) starts with being able to SEE what resolved.
    // A one-shot has no agent by construction, so its line names the
    // payload form, not a refusal.
    match r.payload {
        Payload::Shell => match r.params.agent {
            Some(agent) => p(format!(
                "agent:           {} (command {}{})",
                agent.kind,
                agent.command,
                if agent.args.is_empty() {
                    String::new()
                } else {
                    format!(" {}", agent.args.join(" "))
                }
            )),
            None => p("agent:           none — the session starts a plain shell".to_string()),
        },
        Payload::Command(_) => {
            p("agent:           none — `run -- CMD` starts no agent (cli.md D11)".to_string())
        }
    }
    p(if r.dry_run {
        "mode:           dry run — the argv follows, nothing is executed".into()
    } else if r.result {
        "mode:           waiting for the payload, the outcome is recorded in result.json"
            .to_string()
    } else {
        "mode:           executing".to_string()
    });
    out
}

/// The variables `bwrap_argv` sets last and no layer can override
/// (config.md D14).
fn infrastructure(key: &str, display_on: bool) -> bool {
    // `SSL_CERT_FILE`/`GIT_SSL_CAINFO`/`NIX_SSL_CERT_FILE` are set after
    // `[env]` when a bundle is pinned (bd myconfig-938), so a layer that
    // names them never reaches the payload — the same treatment
    // `HOME` and `PATH` get.
    // `XDG_RUNTIME_DIR` and `WAYLAND_DISPLAY` join the set only for a
    // run whose display is on (config.md D18): the argv pins the first
    // at the sandbox home, and the guest `waypipe server` mysbx wraps
    // the payload in sets the second for it — a later `--setenv`-like
    // win, so a layer that names either never reaches the payload
    // THEN. With the display off neither variable is infrastructure,
    // and a forwarded or configured value reaches the payload like
    // any other.
    key == "HOME"
        || key == "PATH"
        || key == "MYSBX_BACKEND"
        || key == "MYSBX_MULTIPLEXER"
        || key == "MYSBX_HOST"
        || key == "MYSBX_NETWORK"
        || key == "MYSBX_EGRESS_PROXY"
        // The resolved agent (config.md D32) is set after `[env]`
        // on every backend, so a layer cannot spoof a command into
        // the entry scripts — `MYSBX_AGENT_ARG<N>` covered by the
        // prefix test.
        || key == "MYSBX_AGENT_KIND"
        || key == "MYSBX_AGENT_COMMAND"
        || key.starts_with("MYSBX_AGENT_ARG")
        || key == "SSL_CERT_FILE"
        || key == "GIT_SSL_CAINFO"
        || key == "NIX_SSL_CERT_FILE"
        || (display_on && (key == "XDG_RUNTIME_DIR" || key == "WAYLAND_DISPLAY"))
}

fn present(exists: bool) -> &'static str {
    if exists {
        "loaded"
    } else {
        "absent — empty layer"
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::{Display, Mount, Multiplexer};
    use std::collections::BTreeMap;
    use std::path::PathBuf;

    fn fixture_report() -> (Repo, Merged, HostEnv) {
        let repo = Repo {
            root: PathBuf::from("/synth/repo"),
            sidecar: PathBuf::from("/synth/repo.mysbx"),
            git_dirs: Vec::new(),
            worktrees: None,
        };
        let mut env = BTreeMap::new();
        env.insert("EDITOR".to_owned(), "nvim".to_owned());
        let merged = Merged {
            backend: Some("bubblewrap".into()),
            network: crate::config::Network::None,
            nested_virt: false,
            mounts: vec![
                Mount {
                    file: false,
                    path: "/synth/shared".into(),
                    dest: None,
                    mode: Mode::Rw,
                    deny_paths: Vec::new(),
                },
                Mount {
                    file: false,
                    path: "/synth/shared/sub".into(),
                    dest: Some("/inside".into()),
                    mode: Mode::Ro,
                    deny_paths: Vec::new(),
                },
            ],
            env,
            nix: BTreeMap::new(),
            git_dirs: Vec::new(),
            state_dirs: Vec::new(),
            forward_env: Vec::new(),
            allow_domains: Vec::new(),
            connect_ports: Vec::new(),
            listen_ports: Vec::new(),
            host_services: Vec::new(),
            memory: None,
            scratch_size: None,
            cpus: None,
            pids_limit: None,
            store: None,
            profile: None,
            default_agent: None,
            must_use_session: false,
            masked: Vec::new(),
            protected: Vec::new(),
            hygiene_default: false,
            multiplexer: Multiplexer::None,
            display: Display::Off,
        };
        let mut host = HostEnv::new();
        host.insert("TERM".to_owned(), "xterm".to_owned());
        (repo, merged, host)
    }

    fn render(dry_run: bool, payload: &Payload) -> Vec<String> {
        let (repo, merged, host) = fixture_report();
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: false,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "/synth/bin/bwrap",
            backend: "bubblewrap",
            image: None,
            payload,
            dry_run,
            result: false,
            deny_scan: Vec::new(),
        })
    }

    #[test]
    fn every_line_carries_the_stdout_prefix() {
        // The property the --dry-run compatibility rests on (cli.md D10):
        // no report line may be mistaken for an argv line.
        for line in render(true, &Payload::Shell) {
            assert!(line.starts_with("## "), "unprefixed: {line}");
        }
    }

    #[test]
    fn reports_paths_backend_network_mounts_env_and_payload() {
        let joined = render(true, &Payload::Command(vec!["ls".into(), "-x".into()])).join("\n");
        assert!(joined.contains("repo root:      /synth/repo"), "{joined}");
        assert!(joined.contains("/synth/repo.mysbx (exists)"), "{joined}");
        assert!(
            joined.contains("/synth/xdg/mysbx/config.toml (loaded)"),
            "{joined}"
        );
        assert!(
            joined.contains("/synth/repo/.mysbx/config.toml (absent — empty layer)"),
            "{joined}"
        );
        assert!(
            joined.contains("/synth/repo.mysbx/config.toml (absent — empty layer)"),
            "{joined}"
        );
        assert!(joined.contains("backend:        bubblewrap"), "{joined}");
        assert!(joined.contains("network:        denied"), "{joined}");
        assert!(joined.contains("store:          host"), "{joined}");
        // The implicit repo mount plus both configured ones, attributed
        // to their layer, in declaration order.
        assert!(
            joined.contains("rw /synth/repo -> /synth/repo  [repo, implicit]"),
            "{joined}"
        );
        assert!(
            joined.contains("rw /synth/shared -> /synth/shared  [user config]"),
            "{joined}"
        );
        assert!(
            joined.contains("ro /synth/shared/sub -> /inside  [sidecar config]"),
            "{joined}"
        );
        assert!(joined.contains("TERM=xterm  [host]"), "{joined}");
        assert!(joined.contains("EDITOR=nvim  [config]"), "{joined}");
        // The host EDITOR is not shadowed here (the fixture forwards
        // only TERM), so nothing claims an override.
        assert!(!joined.contains("overridden"), "{joined}");
        assert!(joined.contains("PATH=/synth/bin  [tools]"), "{joined}");
        // The sandbox home is reported, and it is not the host's.
        // The keypair's implicit `.ssh` entry (D22) persists in the
        // sidecar even with nothing declared, so the home line counts
        // it.
        assert!(
            joined.contains(&format!(
                "home:           {SANDBOX_HOME} (tmpfs + 1 state dir(s) persisted in the sidecar; the host home is not mounted)"
            )),
            "{joined}"
        );
        assert!(
            joined.contains(&format!("  HOME={SANDBOX_HOME}  [sandbox home]")),
            "{joined}"
        );
        assert!(
            joined.contains("bwrap:          /synth/bin/bwrap"),
            "{joined}"
        );
        assert!(
            joined.contains("shell:          /synth/bin/bash"),
            "{joined}"
        );
        assert!(joined.contains("payload:        command ls -x"), "{joined}");
        assert!(joined.contains("dry run"), "{joined}");
    }

    #[test]
    fn a_host_variable_that_env_also_sets_is_marked_overridden() {
        // The argv sets `[env]` last, so `[env]` wins; the report must
        // not present the host value as if it reached the payload.
        let (repo, merged, mut host) = fixture_report();
        host.insert("EDITOR".to_owned(), "host-vi".to_owned());
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains("EDITOR=host-vi  [host, overridden by [env]]"),
            "{joined}"
        );
        assert!(joined.contains("EDITOR=nvim  [config]"), "{joined}");
        assert!(joined.contains("TERM=xterm  [host]"), "{joined}");
    }

    #[test]
    fn an_env_home_is_reported_as_ignored() {
        // config.md D14: `[env] HOME` (or `PATH`) does not reach the
        // payload — the report must not pretend it does.
        let (repo, mut merged, mut host) = fixture_report();
        merged
            .env
            .insert("HOME".to_owned(), "/synth/evil".to_owned());
        host.insert("HOME".to_owned(), "/synth/host-home".to_owned());
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains("HOME=/synth/evil  [config, ignored — set by mysbx]"),
            "{joined}"
        );
        assert!(
            joined.contains("HOME=/synth/host-home  [host, ignored — set by mysbx]"),
            "{joined}"
        );
        assert!(
            joined.contains(&format!("  HOME={SANDBOX_HOME}  [sandbox home]")),
            "{joined}"
        );
    }

    #[test]
    fn the_proxy_only_channel_line_names_the_backend_transport() {
        // The channel's spelling must not lie about where the fence
        // sits: the bwrap tiers fence an unshared netns with a
        // loopback relay (127.0.0.1), microvm-qemu fences the SLiRP
        // NIC (bd myconfig-krab) whose guest dials the 10.0.2.2
        // gateway through ONE guestfwd mapping, and krun fences a
        // guest with NO net device at all (bd myconfig-ild7 — C3)
        // whose baked bridge serves 127.0.0.1 over the explicit
        // vsock — microvm-ch (bd myconfig-fo1r — C2) is the same
        // no-NIC shape with the host relay listener the VMM
        // connects — the same Report code renders all of them,
        // the backend name picks the transport.
        let (repo, mut merged, host) = fixture_report();
        merged.network = crate::config::Network::ProxyOnly;
        let socket_dir = "/run/user/1000/mysbx-egress/1234";
        let channel = crate::bwrap::EgressChannel {
            socket_dir,
            socket: "litellm.sock",
            port: 4000,
            relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
            etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
            allow_domains: &[],
            connect_ports: &[],
            public: false,
        };
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            npmrc: None,
            node_major: None,
            inner: None,
            detachable: false,
            egress: Some(channel.clone()),
        };
        for (backend, needle) in [
            ("bubblewrap", "unshared netns; 127.0.0.1:4000"),
            ("microvm-qemu", "restricted NIC; 10.0.2.2:4000"),
            ("krun", "no net device; 127.0.0.1:4000"),
            (
                "microvm-ch",
                "via the guest vsock bridge and the host relay",
            ),
        ] {
            let joined = lines(&Report {
                repo: &repo,
                sidecar_exists: true,
                user_config: LayerView {
                    path: Path::new("/synth/xdg/mysbx/config.toml"),
                    exists: true,
                },
                sidecar_config: LayerView {
                    path: Path::new("/synth/repo.mysbx/config.toml"),
                    exists: false,
                },
                repo_config: RepoConfigView {
                    path: Path::new("/synth/repo/.mysbx/config.toml"),
                    state: RepoConfigLine::Absent,
                },
                parent_configs: &[],
                merged: &merged,
                backend_from_cli: false,
                user_mount_count: 1,
                cli_mount_count: 0,
                host_env: &host,
                dropped_env: &[],
                placeholder_env: &[],
                reserved_env: &[],
                params: &params,
                bwrap_bin: "bwrap",
                backend,
                image: None,
                payload: &Payload::Shell,
                dry_run: true,
                result: false,
                deny_scan: Vec::new(),
            })
            .join("\n");
            assert!(
                joined.contains(needle),
                "{backend} must name its own transport ({needle}): {joined}"
            );
            assert!(
                joined.contains(&format!(
                    "/run/mysbx-egress/litellm.sock via the relay from {socket_dir}"
                )) || joined.contains(&format!("via the guestfwd relay from {socket_dir}"))
                    || joined.contains(&format!("via the guest vsock bridge from {socket_dir}"))
                    || joined.contains(&format!(
                        "via the guest vsock bridge and the host relay from {socket_dir}"
                    )),
                "{backend} names the channel source: {joined}"
            );
        }
    }

    #[test]
    fn a_reserved_proxy_name_is_reported_as_set_by_the_proxy() {
        // The D1 caveat's marking (bd myconfig-ew9s E13): a reserved
        // name is shown with `[config/host, ignored — set by the
        // proxy]`, so an operator reading the report sees WHY their
        // HTTPS_PROXY entry did not reach the payload instead of
        // hunting for a silently dropped variable.
        let (repo, mut merged, mut host) = fixture_report();
        merged.env.insert(
            "HTTPS_PROXY".to_owned(),
            "http://config.example:3128".to_owned(),
        );
        host.insert(
            "http_proxy".to_owned(),
            "http://host.example:3128".to_owned(),
        );
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &["HTTPS_PROXY".to_owned(), "http_proxy".to_owned()],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains(
                "HTTPS_PROXY=http://config.example:3128  [config, ignored — set by the proxy]"
            ),
            "{joined}"
        );
        assert!(
            joined.contains(
                "http_proxy=http://host.example:3128  [host, ignored — set by the proxy]"
            ),
            "{joined}"
        );
    }

    #[test]
    fn network_shared_and_exec_mode_are_said_out_loud() {
        let (repo, mut merged, host) = fixture_report();
        merged.network = crate::config::Network::Shared;
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: false,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: false,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 2,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: false,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(joined.contains("network:        shared"), "{joined}");
        assert!(joined.contains("mode:           executing"), "{joined}");
        assert!(joined.contains("/synth/repo.mysbx (missing)"), "{joined}");
        assert!(
            joined.contains("payload:        shell /synth/bin/bash"),
            "{joined}"
        );
        // With user_mount_count == 2 both mounts belong to the user layer.
        assert!(!joined.contains("[sidecar config]"), "{joined}");
        // A plain shared config gets NEITHER the allowlist nor the
        // env-drop line.
        assert!(!joined.contains("allowlist:"), "{joined}");
        assert!(!joined.contains("env dropped:"), "{joined}");
    }

    #[test]
    fn state_dirs_are_listed_with_their_sidecar_backing_store() {
        // config.md D15: the report must show what persists across runs
        // and where it lives — the entry below the sandbox home and the
        // backing store below the sidecar, one line per entry. With an
        // entry declared, the home line must also stop implying an
        // all-ephemeral tmpfs.
        let (repo, mut merged, host) = fixture_report();
        merged.state_dirs.push(".local/share/opencode".to_string());
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 2,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains("state dirs:     2 (rw, persisted in the sidecar)"),
            "{joined}"
        );
        assert!(
            joined.contains("  /mysbx-home/.local/share/opencode <-> /synth/repo.mysbx/state/.local/share/opencode  [state]"),
            "{joined}"
        );
        assert!(
            joined.contains("state dir(s) persisted in the sidecar"),
            "{joined}"
        );
    }

    #[test]
    fn without_state_dirs_the_home_line_names_the_implicit_ssh_entry() {
        // The keypair is unconditional (D22): even with nothing
        // declared, the implicit `.ssh` entry persists in the sidecar,
        // so the home line names it — a bare tmpfs home is a clone
        // run's shape only.
        let (repo, merged, host) = fixture_report();
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 2,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains(&format!(
                "home:           {SANDBOX_HOME} (tmpfs + 1 state dir(s) persisted in the sidecar; the host home is not mounted)"
            )),
            "{joined}"
        );
        assert!(
            joined.contains("state dirs:     1 (rw, persisted in the sidecar)"),
            "{joined}"
        );
    }

    #[test]
    fn the_multiplexer_is_reported_with_its_in_sandbox_socket_and_only_for_the_shell() {
        // cli.md D10/D11: the report is where an operator checks the
        // isolation claim, so the socket path is spelled out — and the
        // `run` form says out loud that the session is NOT started.
        for mux in [
            Multiplexer::Tmux,
            Multiplexer::Workmux,
            Multiplexer::Herdr,
            Multiplexer::Aoe,
            Multiplexer::Orca,
        ] {
            let (repo, mut merged, host) = fixture_report();
            merged.multiplexer = mux;
            let params = Params {
                shell: "/synth/bin/bash",
                tools_path: "/synth/bin",
                bin_sh: None,
                nix_conf: None,
                ca_bundle: None,
                policy_paths: &[],
                mux_entry: Some("/synth/bin/mysbx-mux-entry"),
                agent: None,
                waypipe: None,
                workspace: Workspace::Live,
                npmrc: None,
                node_major: None,
                inner: None,
                detachable: false,
                egress: None,
            };
            let report_of = |payload: &Payload| {
                lines(&Report {
                    repo: &repo,
                    sidecar_exists: true,
                    user_config: LayerView {
                        path: Path::new("/synth/xdg/mysbx/config.toml"),
                        exists: true,
                    },
                    sidecar_config: LayerView {
                        path: Path::new("/synth/repo.mysbx/config.toml"),
                        exists: false,
                    },
                    repo_config: RepoConfigView {
                        path: Path::new("/synth/repo/.mysbx/config.toml"),
                        state: RepoConfigLine::Absent,
                    },
                    parent_configs: &[],
                    merged: &merged,
                    backend_from_cli: false,
                    user_mount_count: 1,
                    cli_mount_count: 0,
                    host_env: &host,
                    dropped_env: &[],
                    placeholder_env: &[],
                    reserved_env: &[],
                    params: &params,
                    bwrap_bin: "bwrap",
                    backend: "bubblewrap",
                    image: None,
                    payload,
                    dry_run: true,
                    result: false,
                    deny_scan: Vec::new(),
                })
                .join("\n")
            };

            let shell = report_of(&Payload::Shell);
            // The selected multiplexer is named, and so is the private
            // socket directory it runs on.
            assert!(
                shell.contains(&format!("multiplexer:    {mux} —")),
                "{shell}"
            );
            assert!(
                shell.contains(&format!("private socket dir {MUX_SOCKET_DIR}")),
                "{shell}"
            );
            assert!(
                shell.contains(&format!(
                    "payload:        {mux} session /synth/bin/mysbx-mux-entry"
                )),
                "{shell}"
            );

            let cmd = report_of(&Payload::Command(vec!["ls".into()]));
            assert!(cmd.contains("but not applied"), "{cmd}");
            assert!(cmd.contains("payload:        command ls"), "{cmd}");
            assert!(!cmd.contains("private socket dir"), "{cmd}");
        }

        // With `none` (the shared fixture) the report says so instead
        // of staying silent: which payload an interactive run starts
        // has five possible answers now, so every run states it.
        let plain = render(true, &Payload::Shell).join("\n");
        assert!(
            plain.contains("multiplexer:    none — no session is started"),
            "{plain}"
        );
        assert!(!plain.contains("private socket dir"), "{plain}");
        assert!(
            plain.contains("payload:        shell /synth/bin/bash"),
            "{plain}"
        );
    }

    #[test]
    fn the_herdr_report_names_the_worktree_root_it_will_configure() {
        // config.md D17: with `multiplexer = "herdr"` and a live
        // workspace, the entry points herdr's `[worktrees]` directory
        // at the `<repo>__worktrees` sibling when the argv builder
        // bound it — the report says where a herdr-spawned worktree
        // lands, checked against the `worktrees:` bind line. Without
        // the sibling (and in a clone run, which mounts none) it says
        // herdr keeps its own default instead of claiming a placement
        // the sandbox cannot make.
        fn herdr_params<'a>(workspace: Workspace<'a>) -> Params<'a> {
            Params {
                shell: "/synth/bin/bash",
                tools_path: "/synth/bin",
                bin_sh: None,
                nix_conf: None,
                ca_bundle: None,
                policy_paths: &[],
                mux_entry: Some("/synth/bin/mysbx-herdr-entry"),
                agent: None,
                waypipe: None,
                workspace,
                npmrc: None,
                node_major: None,
                inner: None,
                detachable: false,
                egress: None,
            }
        }
        let report_of = |repo: Repo, workspace: Workspace| {
            let (_, mut merged, host) = fixture_report();
            merged.multiplexer = Multiplexer::Herdr;
            lines(&Report {
                repo: &repo,
                sidecar_exists: true,
                user_config: LayerView {
                    path: Path::new("/synth/xdg/mysbx/config.toml"),
                    exists: true,
                },
                sidecar_config: LayerView {
                    path: Path::new("/synth/repo.mysbx/config.toml"),
                    exists: false,
                },
                repo_config: RepoConfigView {
                    path: Path::new("/synth/repo/.mysbx/config.toml"),
                    state: RepoConfigLine::Absent,
                },
                parent_configs: &[],
                merged: &merged,
                backend_from_cli: false,
                user_mount_count: 1,
                cli_mount_count: 0,
                host_env: &host,
                dropped_env: &[],
                placeholder_env: &[],
                reserved_env: &[],
                params: &herdr_params(workspace),
                bwrap_bin: "bwrap",
                backend: "bubblewrap",
                image: None,
                payload: &Payload::Shell,
                dry_run: true,
                result: false,
                deny_scan: Vec::new(),
            })
            .join("\n")
        };

        // Live run WITH the sibling: the placement line names the
        // sibling, exactly the directory the argv binds.
        let (repo, _, _) = fixture_report();
        let repo_with = Repo {
            worktrees: Some(PathBuf::from("/synth/repo__worktrees")),
            ..repo.clone()
        };
        let with = report_of(repo_with, Workspace::Live);
        assert!(
            with.contains(
                "  worktrees:    /synth/repo__worktrees — herdr's worktree root (checkouts land below <repo>/<branch-slug>)"
            ),
            "{with}"
        );

        // Live run WITHOUT the sibling: no placement is claimed.
        let without = report_of(repo.clone(), Workspace::Live);
        assert!(
            without.contains(
                "  worktrees:    herdr keeps its own default — no worktrees sibling exists next to the repo (config.md D13)"
            ),
            "{without}"
        );

        // Clone run: the sibling is never mounted (workspace.md D3),
        // so the entry cannot configure it.
        let clone = report_of(
            repo,
            Workspace::Clone {
                clone: Path::new("/synth/repo.mysbx/clones/fix-1"),
                worktrees: Path::new("/synth/repo.mysbx/clones/fix-1__worktrees"),
            },
        );
        assert!(
            clone.contains(
                "  worktrees:    herdr keeps its own default — a clone run binds no __worktrees sibling (workspace.md D3)"
            ),
            "{clone}"
        );
    }

    #[test]
    fn the_display_is_reported_with_its_channel_and_refusals() {
        // cli.md D10: the report is where an operator checks the display
        // channel against the argv — the host-side socket path, the
        // guest display name, the guest binary, and the refusal note
        // when nothing is pinned. `off` is stated like `none` is: which
        // display a run has is a property of every run.
        let (repo, mut merged, host) = fixture_report();
        merged.display = Display::Waypipe;
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: Some(crate::bwrap::Waypipe {
                socket_dir: "/synth/repo.mysbx/waypipe/1234",
                guest_bin: "/synth/bin/waypipe",
            }),
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let report_of = |payload: &Payload| {
            lines(&Report {
                repo: &repo,
                sidecar_exists: true,
                user_config: LayerView {
                    path: Path::new("/synth/xdg/mysbx/config.toml"),
                    exists: true,
                },
                sidecar_config: LayerView {
                    path: Path::new("/synth/repo.mysbx/config.toml"),
                    exists: false,
                },
                repo_config: RepoConfigView {
                    path: Path::new("/synth/repo/.mysbx/config.toml"),
                    state: RepoConfigLine::Absent,
                },
                parent_configs: &[],
                merged: &merged,
                backend_from_cli: false,
                user_mount_count: 1,
                cli_mount_count: 0,
                host_env: &host,
                dropped_env: &[],
                placeholder_env: &[],
                reserved_env: &[],
                params: &params,
                bwrap_bin: "bwrap",
                backend: "bubblewrap",
                image: None,
                payload,
                dry_run: true,
                result: false,
                deny_scan: Vec::new(),
            })
            .join("\n")
        };
        let shell = report_of(&Payload::Shell);
        assert!(
            shell.contains(
                "display:         waypipe — socket /synth/repo.mysbx/waypipe/1234/waypipe.sock"
            ),
            "{shell}"
        );
        assert!(
            shell.contains(&format!(
                "guest display {WAYPIPE_DISPLAY} under {SANDBOX_HOME}"
            )),
            "{shell}"
        );
        assert!(
            shell.contains("  guest bin:    /synth/bin/waypipe"),
            "{shell}"
        );
        // The env-provenance marks apply with the display on: a layer
        // or a forwarded host variable naming XDG_RUNTIME_DIR or
        // WAYLAND_DISPLAY never reaches the payload.
        let mut with_env = merged.clone();
        with_env
            .env
            .insert("XDG_RUNTIME_DIR".into(), "/synth/evil".into());
        let mut forwarded = HostEnv::new();
        forwarded.insert("WAYLAND_DISPLAY".into(), "host-0".into());
        let marked = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: false,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &with_env,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &forwarded,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            marked.contains("XDG_RUNTIME_DIR=/synth/evil  [config, ignored — set by mysbx]"),
            "{marked}"
        );
        assert!(
            marked.contains("WAYLAND_DISPLAY=host-0  [host, ignored — set by mysbx]"),
            "{marked}"
        );

        // Without the pin the report says the run is refused.
        let mut unrefused = params.clone();
        unrefused.waypipe = None;
        let refused = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: false,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &unrefused,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            refused.contains("display:         waypipe, refused — no waypipe pinned"),
            "{refused}"
        );

        // And the default: `off` is stated out loud, and the env marks
        // do NOT apply — a configured XDG_RUNTIME_DIR reaches the
        // payload when no display channel overrides it.
        let plain = render(true, &Payload::Shell).join("\n");
        assert!(
            plain.contains("display:         off — the run is headless"),
            "{plain}"
        );
    }

    #[test]
    fn the_report_attributes_cli_additions_to_the_command_line() {
        // cli.md D16/D10: the `--ro`/`--rw` additions are the LAST
        // mounts of the merged list, so the last `cli_mount_count`
        // ones are labeled `command line` — a distinct provenance from
        // both config layers, so the report never claims a grant came
        // from a file the operator never edited.
        let (repo, mut merged, host) = fixture_report();
        merged.mounts.push(Mount {
            file: false,
            path: "/synth/granted".into(),
            dest: None,
            mode: Mode::Ro,
            deny_paths: Vec::new(),
        });
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let payload = Payload::Shell;
        let out = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: false,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 1,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "/synth/bin/bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &payload,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        });
        assert!(
            out.contains(&"##   ro /synth/granted -> /synth/granted  [command line]".to_owned()),
            "{out:?}"
        );
        // The layers keep their labels.
        assert!(
            out.contains(&"##   rw /synth/shared -> /synth/shared  [user config]".to_owned()),
            "{out:?}"
        );
        assert!(
            out.contains(&"##   ro /synth/shared/sub -> /inside  [sidecar config]".to_owned()),
            "{out:?}"
        );
    }

    #[test]
    fn a_result_run_names_its_mode_instead_of_claiming_an_exec() {
        // cli.md D17: a `--result` run WAITS for the payload — the
        // `mode:` line must say so. Claiming "executing" would be the
        // same lie as a dry run claiming it: the exit code of a waited
        // run is interpreted, not passed through.
        let (repo, merged, host) = fixture_report();
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Command(vec!["ls".into()]),
            dry_run: false,
            result: true,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains("mode:           waiting for the payload"),
            "{joined}"
        );
        assert!(!joined.contains("executing"), "{joined}");
    }

    // ---- the clone runs of the workspace model (workspace.md D3/D4) ----------

    #[test]
    fn a_clone_run_report_names_the_workspace_and_marks_downgraded_mounts() {
        // D3/D4 in the report: the workspace line says WHICH tree is
        // bound (the clone, at the repo's own path) and that the host
        // repo is not mounted; every downgraded mount is marked, the
        // implicit bind is the session clone, and the state-dirs of
        // the fixture are OFF in a clone run (D4) instead of claimed
        // as persisted.
        let (repo, mut merged, host) = fixture_report();
        merged.state_dirs.push(".local/share/opencode".to_string());
        let clone = PathBuf::from("/synth/repo.mysbx/clones/fix-1");
        let clone_worktrees = PathBuf::from("/synth/repo.mysbx/clones/fix-1__worktrees");
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: crate::bwrap::Workspace::Clone {
                clone: &clone,
                worktrees: &clone_worktrees,
            },
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains(
                "workspace:      clone run — /synth/repo.mysbx/clones/fix-1 bound rw at /synth/repo (the host repo is not mounted)",
            ),
            "{joined}"
        );
        // The implicit bind is the session clone at the repo path,
        // not the repo.
        assert!(
            joined.contains(
                "  rw /synth/repo.mysbx/clones/fix-1 -> /synth/repo  [session clone, implicit]"
            ),
            "{joined}"
        );
        assert!(!joined.contains("[repo, implicit]"), "{joined}");
        // The rw mount of the fixture is downgraded AND marked (D4 +
        // cli.md D10), never silently narrowed.
        assert!(
            joined.contains(
                "  ro /synth/shared -> /synth/shared  [user config, downgraded — clone run]"
            ),
            "{joined}"
        );
        // The ro mount keeps its mode and its plain provenance.
        assert!(
            joined.contains("  ro /synth/shared/sub -> /inside  [sidecar config]"),
            "{joined}"
        );
        // The state dirs are OFF (D4), said out loud — and the home
        // line does not claim the sidecar persistence a live run
        // would show. The count includes the implicit `.ssh` entry.
        assert!(
            joined.contains(
                "state dirs:     off in a clone run (2 declared, not handled — workspace.md D4)"
            ),
            "{joined}"
        );
        assert!(
            joined.contains(&format!(
                "home:           {SANDBOX_HOME} (tmpfs; the host home is not mounted)"
            )),
            "{joined}"
        );
        assert!(!joined.contains("persisted in the sidecar"), "{joined}");
    }

    #[test]
    fn a_live_run_report_stays_the_live_one() {
        // D1: the live default is untouched — the workspace line says
        // live, the repo bind keeps its [repo, implicit] line, and an
        // rw mount is NOT marked downgraded.
        let (repo, merged, host) = fixture_report();
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let joined = lines(&Report {
            repo: &repo,
            sidecar_exists: true,
            user_config: LayerView {
                path: Path::new("/synth/xdg/mysbx/config.toml"),
                exists: true,
            },
            sidecar_config: LayerView {
                path: Path::new("/synth/repo.mysbx/config.toml"),
                exists: true,
            },
            repo_config: RepoConfigView {
                path: Path::new("/synth/repo/.mysbx/config.toml"),
                state: RepoConfigLine::Absent,
            },
            parent_configs: &[],
            merged: &merged,
            backend_from_cli: false,
            user_mount_count: 1,
            cli_mount_count: 0,
            host_env: &host,
            dropped_env: &[],
            placeholder_env: &[],
            reserved_env: &[],
            params: &params,
            bwrap_bin: "bwrap",
            backend: "bubblewrap",
            image: None,
            payload: &Payload::Shell,
            dry_run: true,
            result: false,
            deny_scan: Vec::new(),
        })
        .join("\n");
        assert!(
            joined.contains("workspace:      live — the repo itself, bound rw (the default)"),
            "{joined}"
        );
        assert!(
            joined.contains("rw /synth/repo -> /synth/repo  [repo, implicit]"),
            "{joined}"
        );
        assert!(
            joined.contains("rw /synth/shared -> /synth/shared  [user config]"),
            "{joined}"
        );
        assert!(!joined.contains("downgraded"), "{joined}");
    }

    #[test]
    fn host_service_rows_get_a_verbose_report_line() {
        // D34: the named host loopback forwards are part of the run's
        // visible policy, like the D21 allowlist line — one line
        // naming every row, printed only when a layer declared rows.
        let (repo, mut merged, host) = fixture_report();
        merged.network = crate::config::Network::ProxyOnly;
        merged.host_services = vec![
            crate::config::HostServiceRow {
                name: "my-mcp".to_owned(),
                port: 8765,
            },
            crate::config::HostServiceRow {
                name: "bd".to_owned(),
                port: 9999,
            },
        ];
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let render = |merged: &Merged| {
            lines(&Report {
                repo: &repo,
                sidecar_exists: true,
                user_config: LayerView {
                    path: Path::new("/synth/xdg/mysbx/config.toml"),
                    exists: true,
                },
                sidecar_config: LayerView {
                    path: Path::new("/synth/repo.mysbx/config.toml"),
                    exists: false,
                },
                repo_config: RepoConfigView {
                    path: Path::new("/synth/repo/.mysbx/config.toml"),
                    state: RepoConfigLine::Absent,
                },
                parent_configs: &[],
                merged,
                backend_from_cli: false,
                user_mount_count: 1,
                cli_mount_count: 0,
                host_env: &host,
                dropped_env: &[],
                placeholder_env: &[],
                reserved_env: &[],
                params: &params,
                bwrap_bin: "bwrap",
                backend: "bubblewrap",
                image: None,
                payload: &Payload::Shell,
                dry_run: true,
                result: false,
                deny_scan: Vec::new(),
            })
            .join("\n")
        };
        let joined = render(&merged);
        assert!(
            joined.contains("host-services:  my-mcp:8765, bd:9999"),
            "{joined}"
        );
        merged.host_services.clear();
        let joined = render(&merged);
        assert!(
            !joined.contains("host-services:"),
            "no rows, no line: {joined}"
        );
    }

    #[test]
    fn grant_hygiene_sets_and_deny_scan_findings_get_report_lines() {
        // config.md D37: the merged sets are part of the run's visible
        // policy — `masked:`/`protected:` lines like the mounts get,
        // one `deny-paths:` line per row that carries any, and one
        // `warning:` line per deny-scan finding. Mask wins over
        // protect: a path in both sets appears as masked only.
        let (repo, mut merged, host) = fixture_report();
        merged.masked = vec![".env".to_owned(), ".git/config".to_owned()];
        merged.protected = vec![".git/config".to_owned(), ".mcp.json".to_owned()];
        merged.mounts[1].deny_paths = vec!["/synth/shared/sub/token".to_owned()];
        let params = Params {
            shell: "/synth/bin/bash",
            tools_path: "/synth/bin",
            bin_sh: None,
            nix_conf: None,
            ca_bundle: None,
            policy_paths: &[],
            mux_entry: None,
            agent: None,
            waypipe: None,
            workspace: Workspace::Live,
            inner: None,
            detachable: false,
            egress: None,
            npmrc: None,
            node_major: None,
        };
        let render = |merged: &Merged, deny_scan: Vec<String>| {
            lines(&Report {
                repo: &repo,
                sidecar_exists: true,
                user_config: LayerView {
                    path: Path::new("/synth/xdg/mysbx/config.toml"),
                    exists: true,
                },
                sidecar_config: LayerView {
                    path: Path::new("/synth/repo.mysbx/config.toml"),
                    exists: false,
                },
                repo_config: RepoConfigView {
                    path: Path::new("/synth/repo/.mysbx/config.toml"),
                    state: RepoConfigLine::Absent,
                },
                parent_configs: &[],
                merged,
                backend_from_cli: false,
                user_mount_count: 1,
                cli_mount_count: 0,
                host_env: &host,
                dropped_env: &[],
                placeholder_env: &[],
                reserved_env: &[],
                params: &params,
                bwrap_bin: "bwrap",
                backend: "bubblewrap",
                image: None,
                payload: &Payload::Shell,
                dry_run: true,
                result: false,
                deny_scan,
            })
            .join("\n")
        };
        let joined = render(
            &merged,
            vec![
                "/synth/repo holds a dotenv/credential-shaped file the configuration does not mask: .env.production".to_owned(),
            ],
        );
        assert!(
            joined.contains("masked:         .env, .git/config"),
            "{joined}"
        );
        assert!(
            joined.contains("protected:      .mcp.json"),
            "a path in both sets is masked only: {joined}"
        );
        assert!(
            joined.contains("deny-paths:     /synth/shared/sub/token"),
            "{joined}"
        );
        assert!(
            joined.contains("warning:        /synth/repo holds"),
            "{joined}"
        );
        // The masked-below note is per entry and path-based: `.dev`
        // is not an ancestor of `.devcontainer/secret`.
        merged.masked = vec![".devcontainer/secret".to_owned()];
        merged.protected = vec![".dev".to_owned(), ".devcontainer".to_owned()];
        let joined = render(&merged, Vec::new());
        assert!(
            joined.contains(
                "protected:      .dev, .devcontainer (masked below: .devcontainer/secret) ("
            ),
            "{joined}"
        );
    }
}
