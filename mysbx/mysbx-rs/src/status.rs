// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx status` (cli.md D19) — the one-command overview of a
//! repo's mysbx setup: the init state, the effective configuration
//! and the two registries, on stdout with the `## ` prefix (D9).
//!
//! Host-side like the handoff and noun-group verbs: no sandbox is
//! started, the repo is the one the cwd resolves to (D1). Every line
//! it prints is a fact another verb already owns — the init state is
//! `require_initialized_sidecar`'s question, the effective
//! configuration is the merge of the layers the run's own loaders
//! produce, and the session/worktree rows are the SAME lines
//! `session list` /
//! `worktree list` print ([`crate::sessionverbs::list_lines`],
//! [`crate::worktreeverbs::list_lines`]) — so the overview cannot
//! drift from the verbs it summarizes.
//!
//! The verb takes no nested verbs: a stray argument is a usage error
//! naming the bare shape. `--verbose` is refused (no run to report
//! on, like the handoff verbs); `--dry-run` is accepted and behaves
//! as a plain print — the verb has no side effects to preview, the
//! same precedent the list verbs set.
//!
//! When the sidecar is not inited the sidecar layer is empty (an
//! absent file loads as one), so the effective configuration still
//! answers from the user layer — with a line naming the state and
//! the run refusal (D13) it implies.

use crate::merge;
use crate::repo;
use crate::sessionverbs;
use crate::worktreeverbs;
use std::path::Path;

/// The verb's own usage line, printed by its usage errors (the same
/// pairing rule usage.txt follows, cli.md D5).
const USAGE_STATUS: &str = "usage: mysbx status";

/// Which layer contributed the backend: the merge takes the sidecar's
/// value over the repo's over the user's (config.md D6), so the
/// attribution is exactly the layers' own answers.
fn attribution(layers: &merge::LoadedLayers) -> &'static str {
    if layers.sidecar.0.backend.is_some() {
        "sidecar config"
    } else if layers.repo.0.backend.is_some() {
        "repo config"
    } else {
        "user config"
    }
}

/// One `detached:` line of the listing (detach.md B9): the workspace
/// (`live` or the session name), the state, the backend, the
/// multiplexer and the start time. The state is liveness-first: a
/// live socket is `running`, a non-terminal state without one is
/// `lost`, and a finished state names its outcome with the exit code.
fn detached_line(l: &crate::detach::Listed) -> String {
    let workspace = match &l.workspace {
        crate::detach::Workspace::Live => "live".to_owned(),
        crate::detach::Workspace::Session(name) => name.clone(),
    };
    let state = match l.status {
        crate::detach::Status::Live => "running".to_owned(),
        crate::detach::Status::Lost => "lost".to_owned(),
        crate::detach::Status::Finished => match l.record.state {
            crate::detach::State::Exited => {
                format!("exited({})", l.record.exit_code.unwrap_or(0))
            }
            // A `failed` record is a startup refusal (no signal, no
            // exit code) or a death by signal (`signal`, B5 — the
            // cli.md D17 payloadSignal precedent).
            crate::detach::State::Failed => {
                if let Some(signal) = l.record.signal.as_deref() {
                    format!("failed(signal {signal})")
                } else {
                    "failed".to_owned()
                }
            }
            crate::detach::State::Cancelled => "cancelled".to_owned(),
            // classify's probe-first contract means a non-terminal
            // state with no live socket is Lost, never Finished —
            // handled defensively here.
            crate::detach::State::Starting | crate::detach::State::Running => "lost".to_owned(),
        },
    };
    format!(
        "{workspace}  {state}  backend={}  multiplexer={}  started={}",
        l.record.backend,
        l.record.multiplexer,
        crate::result::iso8601(l.record.started_at)
    )
}

/// `mysbx status` (D19): print the `## `-prefixed overview and exit
/// `0` — a listing of facts, not a verdict; even a not-inited repo
/// is a successfully reported state, never a failure.
///
/// Exit codes (cli.md D8): `2` for a wrong command line, `70` when
/// the repo the cwd resolves to could not be resolved (the inside-
/// clone refusal fires there) or when a USER or SIDECAR configuration
/// file is broken — the overview refuses to show a merge it cannot
/// compute. A broken IN-REPO config is the deliberate exception: its
/// acceptance line carries a broken marker and the merge simply
/// excludes the layer, because status's posture is to answer without
/// a refused run (validation is check/doctor's job — they keep
/// refusing on any broken layer).
pub fn run(args: &[String], dry_run: bool) -> i32 {
    // `--dry-run` is accepted and ignored: the verb has no side
    // effects, so there is nothing to preview — the same precedent
    // the list verbs' plain print sets. Refusing it would suggest a
    // side effect that does not exist.
    let _ = dry_run;
    if let Some(arg) = args.first() {
        eprintln!("mysbx status: unexpected argument: {arg}");
        eprintln!("{USAGE_STATUS}");
        return 2;
    }
    let repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };

    // The init state: the config FILE is what a run requires (D13),
    // so it is what "inited" means here too.
    let sidecar_config = repo.sidecar.join("config.toml");
    let inited = sidecar_config.is_file();
    let sidecar_exists = repo.sidecar.is_dir();

    let mut out: Vec<String> = Vec::new();
    let mut p = |s: String| out.push(format!("## {s}"));

    // 1. repo + sidecar: the resolved paths and the init state.
    p(format!("repo:            {}", repo.root.display()));
    p(format!(
        "sidecar:         {} ({})",
        repo.sidecar.display(),
        if inited {
            "inited"
        } else {
            "not inited (run: mysbx init)"
        }
    ));
    if !inited {
        // A sidecar directory without a config.toml is named for
        // what it is: D13 requires the FILE, and status is the
        // command that says so without a refused run.
        if sidecar_exists {
            p(format!(
                "sidecar config:  {} missing — the config file is what a run requires (cli.md D13)",
                sidecar_config.display()
            ));
        }
    }

    // 2. the effective configuration: the merge a run would compute.
    // With the sidecar not inited the sidecar layer is EMPTY (an
    // absent file loads as the empty layer), so the merge still
    // answers from the user layer — what IS known — while the
    // heading says the sidecar is not inited and a run would be
    // refused (D13).
    //
    // A broken IN-REPO config does NOT silence status: the verb's
    // posture is to answer without a refused run. Its acceptance line
    // (below) carries a broken marker and the merge computes WITHOUT
    // the in-repo layer — a run would refuse the file, so no run merge
    // exists to show; status shows what is knowable and says so. A
    // broken USER or SIDECAR config still refuses with `70`: those
    // layers have no acceptance gate to blame, and there is no merge
    // without them. (check/doctor keep refusing on ANY broken layer —
    // validation is their job.)
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let repo_config_path = crate::repoconfig::config_path(&repo.root);
    // The in-repo config is loaded ONCE: its bytes decide the Broken
    // state, feed the acceptance verdict's hash, AND are the layer
    // folded into the merge below — the printed state and the printed
    // merge can never come from different bytes of a file an editor
    // could change in between. Read-only throughout — no prompt, no
    // record write.
    let repo_layer = merge::load_repo_layer(
        &repo_config_path,
        Path::new(&home),
        Some(repo.root.as_path()),
    );
    let (repo_config_state, repo_chain) =
        crate::repoconfig::acceptance_state(&repo.root, &repo.sidecar, repo_layer);
    let mut layers =
        match merge::load_layers_ext(Path::new(&home), xdg.as_deref(), &repo.sidecar, None, None) {
            Ok(l) => l,
            Err(e) => {
                let hint = crate::hint_for_merge_error(&e);
                return crate::hints::refuse(e, hint);
            }
        };
    // Fold in the already-loaded in-repo layer. A Broken state carries
    // no chain: the broken file is reported in its acceptance line
    // instead of a merge it cannot parse, and the empty layer stays.
    if let Some(chain) = repo_chain {
        layers.repo = (chain.config, chain.top);
        layers.repo_parents = chain.parents;
        layers.repo_files = chain.files;
    }
    let merged = match merge::merge_layers(layers.layers(), Path::new(&home)) {
        Ok(m) => m,
        Err(e) => {
            let hint = crate::hint_for_merge_error(&e);
            return crate::hints::refuse(e, hint);
        }
    };
    if !inited {
        p("configuration:  effective from the user layer only — the sidecar is not inited, a run would be refused".to_string());
    }
    // The acceptance state line: what a run's gate would decide about
    // this exact file. `Changed` is deliberately phrased "re-ask or
    // refuse": a NON-interactive run refuses, `--accept-repo-config`
    // accepts silently — "would prompt" would be true only of the
    // interactive case.
    let state_text = match &repo_config_state {
        crate::repoconfig::RepoConfigState::Absent => "absent".to_owned(),
        crate::repoconfig::RepoConfigState::Accepted => "accepted".to_owned(),
        crate::repoconfig::RepoConfigState::Changed => {
            "changed — a run would re-ask or refuse".to_owned()
        }
        crate::repoconfig::RepoConfigState::NotAccepted => "not accepted".to_owned(),
        // The reason never repeats the path: the `repo config:` line
        // prints it itself.
        crate::repoconfig::RepoConfigState::Broken(b) => {
            format!(
                "broken: {} — excluded from the merge; a run would refuse",
                b.reason
            )
        }
    };
    p(format!(
        "repo config:     {} ({state_text})",
        repo_config_path.display()
    ));

    // Which layer contributed the backend: the merge takes the
    // sidecar's value over the repo's over the user's (config.md D6),
    // so the attribution is exactly the layers' own answers.
    let backend_line = match merged.backend {
        Some(_) => format!(
            "backend:         {} [{}]",
            merged.backend.as_deref().unwrap_or_default(),
            attribution(&layers)
        ),
        None => "backend:         (none — a run would be refused: no layer names one)".to_string(),
    };
    p(backend_line);
    p(format!("multiplexer:     {}", merged.multiplexer.name()));
    // The display channel (config.md D18), right after the
    // multiplexer: the effective selection plus — when waypipe is
    // selected — whether this build could actually open it (the
    // wrapper's `MYSBX_WAYPIPE` pin; a run would refuse the selection
    // without it). The pin probed here is the BWRAP backend's; the
    // podman-gvisor backend's image pin (`MYSBX_PODMAN_WAYPIPE`) is
    // checked at run time by the refusal path, not here — status does
    // not know which backend a run will use.
    p(match merged.display {
        crate::config::Display::Off => "display:         off".to_string(),
        crate::config::Display::Waypipe => {
            let pinned = std::env::var("MYSBX_WAYPIPE")
                .ok()
                .filter(|v| !v.is_empty())
                .is_some();
            if pinned {
                "display:         waypipe".to_string()
            } else {
                "display:         waypipe (refused: no waypipe pinned — set myconfig.ai.dev.mysbx.display.package)".to_string()
            }
        }
    });
    p(format!(
        "network:         {}",
        match merged.network {
            crate::config::Network::Shared => "shared (--share-net)",
            crate::config::Network::None => "denied (--unshare-all, no --share-net)",
            crate::config::Network::ProxyOnly => {
                "proxy-only (unshared netns, the model endpoint is the only reach)"
            }
            crate::config::Network::Public => {
                "public (unshared netns, the broker's CONNECT lane gated by the deny set)"
            }
        }
    ));
    // The nix store a run of this repo would see (docs/design/
    // guest-store.md), right after the network sense: a `baked` VM
    // run is a materially different machine than a shared-store
    // one, and the operator should see that before starting one.
    // The resolved value includes the baked DEFAULT of a pinned
    // host's VM run (a silent config still runs it), while a layer
    // decision keeps full precedence over the default. A non-VM
    // backend cannot attach a store disk: a `baked` request there
    // warns and runs on `host` (lib.rs), so status reports that
    // fallback instead of a baked state that cannot hold.
    {
        let pinned = std::env::var_os("MYSBX_VM_STORE_DISK").is_some();
        let vm_backend = merged
            .backend
            .as_deref()
            .and_then(crate::backends::find)
            .is_some_and(|row| row.store_disk);
        let state = if merged.resolved_store().is_baked() && vm_backend {
            if pinned {
                "baked — the guest-own store disk (pinned)".to_string()
            } else {
                "baked — NO store image pinned (a VM run would be refused: \
MYSBX_VM_STORE_DISK)"
                    .to_owned()
            }
        } else {
            "host — the whole read-only /nix/store share".to_string()
        };
        p(format!("store:           {state}"));
    }
    // The sandbox's own ssh keypair (config.md D22), right after the
    // network sense: whether a run generates one, and whether the
    // keypair already exists in the sidecar state (an operator can
    // check registration state without starting a sandbox —
    // `mysbx ssh-pubkey` prints the key itself).
    {
        let private = merged.ssh_store_dir(&repo.sidecar).join("id_ed25519");
        let state = if private.is_file() {
            "keypair present"
        } else {
            "keypair missing (the next run generates it)"
        };
        p(format!(
            "ssh key:         {} ({})",
            state,
            private.display()
        ));
    }

    // 3. sessions: the SAME lines `session list` prints (D19's
    // reuse rule — the listing formats are the list verbs'
    // contract).
    let sessions = sessionverbs::list_lines(&repo);
    if sessions.len() > 1 {
        p("sessions:".to_string());
        for line in &sessions {
            p(format!("  {line}"));
        }
    } else {
        p("sessions:        none (the clones/ registry is empty)".to_string());
    }

    // 4. worktrees: the SAME lines `worktree list` prints.
    let worktrees = worktreeverbs::list_lines(&repo);
    if worktrees.len() > 1 {
        p("worktrees:".to_string());
        for line in &worktrees {
            p(format!("  {line}"));
        }
    } else {
        p("worktrees:       none (no __worktrees sibling or an empty registry)".to_string());
        p(
            "  the sibling appears on the first interactive `mysbx` run (config.md D13)"
                .to_string(),
        );
    }

    // 5. detached runs (detach.md B9): the read-only listing of the
    // runtime-root registry — one line per entry, or `none` when the
    // registry is unset or empty. Status never takes a lock, writes
    // or removes anything (list_records only reads).
    let detached = match crate::detach::runtime_root_from_env() {
        Ok(root) => crate::detach::list_records(&root, &repo.root),
        Err(_) => Vec::new(),
    };
    if detached.is_empty() {
        p("detached:        none (no detached runs registered)".to_string());
    } else {
        p("detached:".to_string());
        for l in &detached {
            p(format!("  {}", detached_line(l)));
        }
    }

    // 6. the gvisor image pin, when this build carries one: the
    // trivial tail of D19 — the wrapper's pin, or its absence, is
    // what a `podman-gvisor` run would consume.
    if let Ok(image) = std::env::var("MYSBX_PODMAN_IMAGE") {
        if !image.is_empty() {
            p(format!("gvisor image:    {image} [wrapper pin]"));
        }
    }

    for line in &out {
        println!("{line}");
    }
    0
}
