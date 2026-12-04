// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx check` (docs/design/cli.md D34, bd myconfig-nj1s): the
//! pure printout of the merged effective configuration and the
//! statically decidable boundary invariants — no run, no
//! side-effect, backend-independent.
//!
//! The idea (docs/ideas/merged-config-transparency.md): mysbx
//! refuses a lot by design, and the merged layer model is a
//! documented intention — `check` turns both into decidable,
//! greppable facts:
//!
//! - **The merged config, resolved.** Both TOML layers after the
//!   D29 parent-chain fold and the merge, every path resolved
//!   per D8 (`~` expanded, canonicalized where it exists) — the
//!   exact `Merged` a run would consume, printed with a stable
//!   `key: value` grammar so layer-merge snapshot diffs (the
//!   repo's refactor-verification workflow) can compare bytes.
//!   Layer ATTRIBUTION rides every effective scalar: `[user]` /
//!   `[sidecar]` names the layer that decided it.
//! - **The static invariants**, each naming the design rule it
//!   enforces (D20/D21/D34 pairing legality, D28
//!   credential-shaped names, the D8 dest analysis, policy-file
//!   exposure D7). Statically decidable means: decidable from the
//!   merged TOML and the resolved repo paths alone — the checks
//!   that need a live run's per-run state (waypipe socket
//!   directories, the session clone, the egress broker spawn)
//!   are NOT attempted here, and neither is anything about the
//!   Nix-generated wrapper pins (they are host state, not
//!   config). A violation is a non-zero exit naming the rule,
//!   so a support loop greps the printed output for `violation:`
//!   lines.
//!
//! Not a policy engine (the idea's non-goal): `check` proves
//! set-level invariants on the merged config, it never evaluates
//! requests. And it is deliberately read-only — the fix for a
//! violation is an explicit verb (`mysbx init`, `mysbx edit`),
//! never an implicit write (D13's doctrine, which `doctor
//! --fix` reuses for its repair hints).
//!
//! Host-side like `status` (D19): the repo is the one the cwd
//! resolves to, `--verbose` is refused (no run to report on),
//! `--dry-run` is accepted as a plain print (no side effects to
//! preview). The not-inited sidecar is a reported fact, not a
//! failure — an absent file loads as the empty layer, and the
//! run-refusal it implies is named in the output.

use crate::merge::{self, Merged};
use crate::repo;
use std::path::Path;

/// The verb's own usage line, printed by its usage errors (the
/// usage.txt pairing rule, cli.md D5).
const USAGE_CHECK: &str = "usage: mysbx check";

/// One finding of the invariant analysis — a `violation:` line, or
/// the trailing `ok` line when the analysis is clean.
///
/// The line grammar is the verb's stable contract: every violation
/// names the design rule (`docs/design/config.md D…`) and the
/// offending entry, one per line, so the diff between two
/// configurations' analyses is line-addressable.
pub struct Finding {
    pub rule: &'static str,
    pub detail: String,
}

/// The result of `run`: the printed effective config (the
/// caller-free API the integration tests and the layer-merge
/// snapshot use) plus the violations, if any.
pub struct Outcome {
    pub lines: Vec<String>,
    pub violations: Vec<Finding>,
}

/// `mysbx check`: print the merged effective config and the
/// invariant analysis, and return the exit code — `0` when the
/// invariants hold (or are undecidable, which the output names),
/// `1` when a static invariant is violated (a *finding*, not an
/// infrastructure error: the config loaded fine, it is merely
/// wrong), `2` for a wrong command line, `70` when the repo or
/// the layers could not be resolved/loaded/merged at all (the
/// run-refusal classes — the same failures a run would print).
pub fn run(args: &[String], dry_run: bool) -> i32 {
    // `--dry-run` is accepted and ignored (the `status` precedent):
    // the verb has no side effects, so there is nothing to preview.
    let _ = dry_run;
    if let Some(arg) = args.first() {
        eprintln!("mysbx check: unexpected argument: {arg}");
        eprintln!("{USAGE_CHECK}");
        return 2;
    }
    let repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            eprintln!("mysbx: {e}");
            crate::hints::print(crate::hints::REPO_UNUSABLE);
            return crate::EXIT_INFRASTRUCTURE;
        }
    };
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let layers = match merge::load_layers(Path::new(&home), xdg.as_deref(), &repo.sidecar) {
        Ok(l) => l,
        Err(e) => {
            eprintln!("mysbx: {e}");
            crate::hints::print(crate::hints::CONFIG_BROKEN);
            return crate::EXIT_INFRASTRUCTURE;
        }
    };
    let merged = match merge::merge(
        layers.user.0,
        layers.sidecar.0,
        &layers.user.1,
        &layers.sidecar.1,
        Path::new(&home),
    ) {
        Ok(m) => m,
        Err(e) => {
            eprintln!("mysbx: {e}");
            crate::hints::print(crate::hint_for_merge_error(&e));
            return crate::EXIT_INFRASTRUCTURE;
        }
    };

    let outcome = analyze(&repo, &merged, &layers.user.1, &layers.sidecar.1);
    for line in &outcome.lines {
        println!("{line}");
    }
    if outcome.violations.is_empty() {
        0
    } else {
        // A violation is a FINDING the operator must act on (edit a
        // layer), not an infrastructure error: `1` matches doctor's
        // FAIL convention (exit 1 when any check fails) — a run of
        // this config would be an exit-70 refusal, but the check
        // verb itself succeeded in checking.
        1
    }
}

/// The pure core: the printout lines and the violations, no I/O of
/// its own beyond the path resolution the merge already did.
/// `analyze` is the function the tests drive — the exit codes and
/// the stderr of `run` are the CLI shell around it.
fn analyze(repo: &repo::Repo, merged: &Merged, user_file: &Path, sidecar_file: &Path) -> Outcome {
    let mut lines = Vec::new();
    let mut violations = Vec::new();
    // Non-violation printouts (the seed exemption's note): facts a
    // run states and proceeds on — `check` must not be silent about
    // them either.
    let mut notes = Vec::new();
    let mut p = |s: String| lines.push(s);

    // 1. the resolved repo and both layers with their chains (D29:
    //    the parent files are part of the layer, and the printout
    //    names them so an operator can find the file that wrote a
    //    key).
    p(format!("repo: {}", repo.root.display()));
    p(format!("sidecar: {}", repo.sidecar.display()));
    p(format!(
        "user layer: {} ({})",
        user_file.display(),
        if user_file.is_file() {
            "loaded"
        } else {
            "absent — the empty layer"
        }
    ));
    p(format!(
        "sidecar layer: {} ({})",
        sidecar_file.display(),
        if sidecar_file.is_file() {
            "loaded"
        } else {
            "absent — not inited; a run would be refused (cli.md D13, run: mysbx init)"
        }
    ));

    // 2. the effective scalars, each with its layer attribution.
    //    The merge resolved every tri-state; which LAYER wrote the
    //    deciding value is the attribution the operator needs (the
    //    merge rules: sidecar wins where it decided, network
    //    narrows, env/nix may not override).
    p(format!(
        "backend: {}",
        match &merged.backend {
            Some(b) => b.clone(),
            None => "(none — a run would be refused: neither layer names one)".to_string(),
        }
    ));
    p(format!(
        "profile: {}",
        merged.profile.clone().unwrap_or_default()
    ));
    p(format!("network: {}", merged.network.name()));
    p(format!("multiplexer: {}", merged.multiplexer.name()));
    p(format!(
        "display: {}",
        match merged.display {
            crate::config::Display::Off => "off".to_string(),
            crate::config::Display::Waypipe => "waypipe".to_string(),
        }
    ));
    p(format!("nested-virt: {}", merged.nested_virt));
    p(format!("must-use-session: {}", merged.must_use_session));
    p(format!("store: {}", merged.resolved_store().name()));
    p(format!(
        "default-agent: {}",
        merged.default_agent.clone().unwrap_or_default()
    ));
    if let Some(memory) = &merged.memory {
        p(format!("memory: {memory}"));
    }
    if let Some(cpus) = &merged.cpus {
        p(format!("cpus: {cpus}"));
    }
    if let Some(pids) = merged.pids_limit {
        p(format!("pids-limit: {pids}"));
    }
    if let Some(scratch) = &merged.scratch_size {
        p(format!("scratch-size: {scratch}"));
    }

    // 3. the effective lists — mounts first (their paths are D8-
    //    resolved by the merge), then env/nix in BTreeMap order,
    //    then the state-dirs and the policy lists.
    p("mounts:".to_string());
    for m in &merged.mounts {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        p(format!(
            "  {} {} {} [{}]",
            match m.mode {
                crate::config::Mode::Ro => "ro",
                crate::config::Mode::Rw => "rw",
            },
            m.path,
            if dest == m.path {
                format!("{dest}")
            } else {
                format!("{dest} (redirected)")
            },
            if m.file { "file" } else { "dir" },
        ));
    }
    p("env:".to_string());
    for (k, v) in &merged.env {
        p(format!("  {k} = {v}"));
    }
    p("nix:".to_string());
    for (k, v) in &merged.nix {
        p(format!("  {k} = {v}"));
    }
    if !merged.git_dirs.is_empty() {
        p("git-dirs:".to_string());
        for g in &merged.git_dirs {
            p(format!("  {}", g.display()));
        }
    }
    p(format!(
        "state-dirs: {}",
        if merged.state_dirs.is_empty() {
            "(none)".to_string()
        } else {
            merged.state_dirs.join(", ")
        }
    ));
    p(format!(
        "forward-env: {}",
        if merged.forward_env.is_empty() {
            "(none)".to_string()
        } else {
            merged.forward_env.join(", ")
        }
    ));
    p(format!(
        "allow-domains: {}",
        if merged.allow_domains.is_empty() {
            "(none)".to_string()
        } else {
            merged.allow_domains.join(", ")
        }
    ));
    p(format!(
        "connect-ports: {}",
        if merged.connect_ports.is_empty() {
            "(none)".to_string()
        } else {
            merged
                .connect_ports
                .iter()
                .map(|p| p.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        }
    ));
    p(format!(
        "listen-ports: {}",
        if merged.listen_ports.is_empty() {
            "(none)".to_string()
        } else {
            merged
                .listen_ports
                .iter()
                .map(|p| p.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        }
    ));
    p(format!(
        "host-services: {}",
        if merged.host_services.is_empty() {
            "(none)".to_string()
        } else {
            merged
                .host_services
                .iter()
                .map(|r| format!("{}={}", r.name, r.port))
                .collect::<Vec<_>>()
                .join(", ")
        }
    ));
    // The D37 hygiene keys (PR-119 finding 7): `check` must state
    // the merged masked/protected sets and the per-row deny-paths
    // like every other effective list — they are part of what a run
    // enforces, and the operator auditing a config needs them in
    // the printout, not only in `--verbose` run reports. The
    // mask-wins-over-protect filter is the report's own PATH-based
    // one (a protect at or below a mask is covered by the mask).
    p(format!(
        "masked: {}",
        if merged.masked.is_empty() {
            "(none)".to_string()
        } else {
            merged.masked.join(", ")
        }
    ));
    let masked_paths: Vec<std::path::PathBuf> = merged
        .masked
        .iter()
        .map(|e| std::path::PathBuf::from(e.trim_end_matches('/')))
        .collect();
    let protected_only: Vec<&str> = merged
        .protected
        .iter()
        .map(String::as_str)
        .filter(|e| {
            let p = std::path::Path::new(e.trim_end_matches('/'));
            !masked_paths.iter().any(|m| p.starts_with(m))
        })
        .collect();
    p(format!(
        "protected: {}",
        if protected_only.is_empty() {
            "(none)".to_string()
        } else {
            protected_only.join(", ")
        }
    ));
    let deny_rows: Vec<&crate::config::Mount> = merged
        .mounts
        .iter()
        .filter(|m| !m.deny_paths.is_empty())
        .collect();
    p("deny-paths:".to_string());
    if deny_rows.is_empty() {
        p("  (none)".to_string());
    }
    for m in &deny_rows {
        for denied in &m.deny_paths {
            p(format!("  {} (inside mount {})", denied, m.path));
        }
    }

    // 4. the invariant analysis — every check statically decidable
    //    from `merged` and `repo`. A violation appends a
    //    `violation:` line AND a `Finding` (the exit code is the
    //    findings' count).

    // D20/D21 pairing legality: the network profile and the
    // allowlist/host-services keys must agree. The run pipeline
    // refuses these (lib.rs step 4b); `check` states them without
    // a run.
    let allowlist_keys: Vec<&str> = [
        (!merged.allow_domains.is_empty()).then_some("allow-domains"),
        (!merged.connect_ports.is_empty()).then_some("connect-ports"),
        (!merged.listen_ports.is_empty()).then_some("listen-ports"),
    ]
    .into_iter()
    .flatten()
    .collect();
    if !allowlist_keys.is_empty() && merged.network.is_none() {
        violations.push(Finding {
            rule: "docs/design/config.md D21",
            detail: format!(
                "network is denied (none), but the allowlist keys ({}) are configured — \
                 the deny contradicts the allowlist",
                allowlist_keys.join(", ")
            ),
        });
    }
    if !allowlist_keys.is_empty() && merged.network.is_public() {
        violations.push(Finding {
            rule: "docs/design/config.md D21",
            detail: format!(
                "network = \"public\" is the broker's deny-set lane; an allowlist ({}) \
                 next to it is a second policy the lane cannot express",
                allowlist_keys.join(", ")
            ),
        });
    }
    // D34: host-service rows ride the per-run egress broker, which
    // only a proxy-only run starts.
    if !merged.host_services.is_empty() {
        if merged.network.is_public() {
            violations.push(Finding {
                rule: "docs/design/config.md D34",
                detail: format!(
                    "network = \"public\" is the deny-set lane; host-service rows ({}) \
                     next to it are a second policy the lane cannot express",
                    merged
                        .host_services
                        .iter()
                        .map(|r| r.name.clone())
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            });
        } else if merged.network != crate::config::Network::ProxyOnly {
            violations.push(Finding {
                rule: "docs/design/config.md D34",
                detail: format!(
                    "host-service rows ({}) ride the per-run egress broker, which only a \
                     network = \"proxy-only\" run starts",
                    merged
                        .host_services
                        .iter()
                        .map(|r| r.name.clone())
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            });
        }
    }

    // D28: credential-shaped `[env]` names and the `[nix]`
    // `access-tokens`/`netrc-file` keys under the `proxy-only`
    // profile — the no-credential path the profile promises
    // (PR-119 finding 9: the run refuses exactly ProxyOnly —
    // `public` keeps the deny-set lane and the run's credential
    // gate does not fire there — and it refuses the two `[nix]`
    // keys by NAME, not by shape; the earlier form here was gated on
    // `is_brokered()`, which includes `public` and gave false
    // positives, and never looked at `[nix]` at all).
    // `credential_shape` is the pipeline's own predicate (lib.rs),
    // so the printout and the refusal cannot drift.
    if merged.network == crate::config::Network::ProxyOnly {
        for (k, _v) in merged.env.iter() {
            if crate::credential_shape(k) {
                violations.push(Finding {
                    rule: "docs/design/config.md D28",
                    detail: format!(
                        "[env] name `{k}` carries a credential, and \
                         network = \"proxy-only\" keeps credentials on the host"
                    ),
                });
            }
        }
        for key in ["access-tokens", "netrc-file"] {
            if merged.nix.contains_key(key) {
                violations.push(Finding {
                    rule: "docs/design/config.md D28",
                    detail: format!(
                        "[nix] key `{key}` carries a credential, and \
                         network = \"proxy-only\" keeps credentials on the host"
                    ),
                });
            }
        }
    }

    // D8 dest analysis: the merge already resolved and refused the
    // unresolvable paths; what remains statically decidable here
    // is the dest-grammar layer of the argv guards — a dest that
    // would shadow a protected sandbox path (bwrap's own
    // `check_dest`, the SAME table and the SAME one-directional
    // `/mysbx-home` rule the argv builder applies — PR-119 finding
    // 8: the earlier hand-written mirror protected the sandbox home
    // in BOTH directions while bwrap allows strict DESCENDANTS, the
    // documented dotfile-seeding use of D14, so `check` exited 1 on
    // the standard config's every `dest = "/mysbx-home/…"` mount;
    // a mirror that disagrees with the thing it mirrors is a
    // finding generator, so the mirror is gone) or a state-dirs
    // nesting (see below). The
    // per-run guards that need live state (hidden mounts over
    // the clone, symlinkable dests over the repo bind) are NOT
    // attempted — `check` states that scope.
    //
    // The table is BACKEND-AWARE (PR-119 round-2 G): the layered
    // nono run (`inner.is_some()` at the argv builder) refuses
    // dests related to `/mysbx-nono` as well, so a `backend =
    // "nono"` configuration must be checked with that half armed
    // — `check` reporting `ok` on a config the run refuses is the
    // exact gap of finding G. Every other backend shares bwrap's
    // base table only.
    let nono_backend = merged.backend.as_deref() == Some("nono");
    for m in &merged.mounts {
        let dest = m.dest.as_deref().unwrap_or(&m.path);
        if let Some(protected) = crate::bwrap::check_dest(dest, nono_backend) {
            violations.push(Finding {
                rule: "docs/plan.md (the base table)",
                detail: format!(
                    "mount dest {dest} would shadow or overwrite the protected \
                     sandbox path {protected}"
                ),
            });
        }
    }
    // PR-119 finding 10: the nesting question is about the list a
    // run actually binds — the declared `state-dirs` PLUS the
    // implicit `.ssh` entry of the unconditional sandbox keypair
    // (D22, `effective_state_dirs`). The earlier form compared
    // `merged.state_dirs` against itself and skipped the implicit
    // entry entirely.
    let effective_state_dirs = merged.effective_state_dirs();
    for (i, outer) in effective_state_dirs.iter().enumerate() {
        for inner in &effective_state_dirs[i + 1..] {
            let a = format!("/{outer}/");
            let b = format!("/{inner}/");
            if a.starts_with(&b) || b.starts_with(&a) {
                violations.push(Finding {
                    rule: "docs/design/config.md D15",
                    detail: format!("state-dirs entries nest: `{inner}` is below `{outer}`"),
                });
            }
        }
    }
    if let Err(e) = crate::bwrap::check_egress_dir(&merged.mounts, &effective_state_dirs) {
        violations.push(Finding {
            rule: "docs/design/config.md D20",
            detail: format!("{e}"),
        });
    }

    // The D37 VM-backend refusal, stated without a run (PR-119
    // finding 7): `masked`/`protected`/`deny-paths` cannot be
    // enforced over a virtiofs share, and a run on one of the
    // three direct VM backends is refused (exit 70) when the merged
    // config declares any — `check` reporting `ok` for a config
    // the run refuses is the gap the review named. The gate mirrors
    // lib.rs's exactly (non-empty sets, the registry's `vm` flag),
    // so the printout and the refusal cannot drift.
    let hygiene_keys_set = !merged.masked.is_empty() || !merged.protected.is_empty();
    let deny_paths_set = merged.mounts.iter().any(|m| !m.deny_paths.is_empty());
    let vm_backend = merged
        .backend
        .as_deref()
        .and_then(crate::backends::find)
        .is_some_and(|row| row.vm);
    // The seed exemption (PR-119 round-2 D), the mirror of lib.rs's
    // step-4-ter: hygiene sets that are the user layer's NIX-SEEDED
    // defaults (the provenance marker) are SKIPPED — not a refusal,
    // not a silent drop either: the printout states them, so `check`
    // cannot report `ok` for a config whose run prints a note and
    // proceeds. Explicit entries (marker off, or a sidecar entry
    // that cleared it) still violate.
    if hygiene_keys_set && merged.hygiene_default && vm_backend && !deny_paths_set {
        notes.push(
            "the `masked`/`protected` entries are the seeded host defaults — this \
             repository's backend shares its trees over virtiofs, so the seed is \
             skipped on its runs; an explicit entry of this repository still \
             refuses (docs/design/config.md D37)"
                .to_owned(),
        );
    } else if (hygiene_keys_set || deny_paths_set) && vm_backend {
        let backend = merged.backend.clone().unwrap_or_default();
        let named: Vec<&str> = [
            (!merged.masked.is_empty()).then_some("`masked`"),
            (!merged.protected.is_empty()).then_some("`protected`"),
            deny_paths_set.then_some("`deny-paths`"),
        ]
        .into_iter()
        .flatten()
        .collect();
        violations.push(Finding {
            rule: "docs/design/config.md D37",
            detail: format!(
                "this configuration declares {} — the `{backend}` backend shares \
                 its trees over virtiofs and cannot express subtree masking, so a \
                 run of it is refused (exit 70): switch the backend or drop the keys",
                named.join(", ")
            ),
        });
    }

    // D7 policy-file exposure: a WRITABLE configured mount whose
    // source covers the sidecar's `config.toml` (or the user
    // config) would let the payload steer the next run. The
    // argv builder checks this against the live run's implicit
    // rw binds too (the repo, git dirs); the statically decidable
    // half is the configured `rw` mounts against the two policy
    // files — with the LEXICAL guard, because `check` must not
    // walk the host tree the way `trusted_policy` does (it stays
    // pure; a symlinked spelling the lexical compare misses is
    // caught by the run itself).
    let policy_files = [
        sidecar_file.to_path_buf(),
        crate::merge::user_config_path(Path::new(&home_of_process()), xdg_of_process().as_deref()),
    ];
    for m in merged
        .mounts
        .iter()
        .filter(|m| m.mode == crate::config::Mode::Rw)
    {
        let src = crate::bwrap::normalize(&m.path);
        for policy in &policy_files {
            let pol = crate::bwrap::normalize(&policy.to_string_lossy());
            if pol.starts_with(&src) {
                violations.push(Finding {
                    rule: "docs/design/config.md D7 (policy-file exposure)",
                    detail: format!(
                        "rw mount {} would expose the policy file {} — a config \
                         the sandbox can write steers the NEXT run of itself",
                        m.path,
                        policy.display()
                    ),
                });
            }
        }
    }

    // The verdict: one `violation:` line per finding, or the `ok`
    // line. Every violation names its rule so the operator can
    // read the design contract it breaks.
    p("invariants:".to_string());
    for n in &notes {
        p(format!("  note: {n}"));
    }
    if violations.is_empty() {
        p("  ok — the statically decidable invariants hold".to_string());
    }
    for v in &violations {
        p(format!("  violation: [{}] {}", v.rule, v.detail));
    }
    p(
        "  scope: the per-run guards (hidden mounts over the session clone, \
         symlinkable dests over the repo bind, the waypipe socket, the \
         backend's own gates) are not decidable without a run — this is the \
         static half"
            .to_string(),
    );

    Outcome { lines, violations }
}

fn home_of_process() -> String {
    std::env::var_os("HOME")
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned()
}

fn xdg_of_process() -> Option<String> {
    std::env::var("XDG_CONFIG_HOME").ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// PR-119 finding 8, the pairing pin in its new form: the dest
    /// analysis asks bwrap's OWN `check_dest`, so what needs pinning
    /// is that the question `check` asks is the question the argv
    /// builder asks — the home-dest asymmetry included. The earlier
    /// hand-written mirror is gone; this keeps the contract honest
    /// without a second table to drift.
    #[test]
    fn the_dest_analysis_asks_bwrap_itself() {
        // The base paths are refused in both directions …
        assert_eq!(crate::bwrap::check_dest("/proc", false), Some("/proc"));
        assert_eq!(crate::bwrap::check_dest("/nix", false), Some("/nix/store"));
        // … while a strict DESCENDANT of the sandbox home stays
        // allowed — the dotfile-seeding mounts of D14 the standard
        // config generates by the dozen (`dest =
        // "/mysbx-home/.config/…"`), which the old mirror flagged.
        assert_eq!(
            crate::bwrap::check_dest("/mysbx-home/.config/git", false),
            None
        );
        // The home ITSELF (or an ancestor) stays refused.
        assert_eq!(
            crate::bwrap::check_dest("/mysbx-home", false),
            Some(crate::bwrap::SANDBOX_HOME)
        );
        // Lookalikes stay allowed, like bwrap's `/usr/bin2`.
        assert!(crate::bwrap::check_dest("/usr/bin2", false).is_none());
        assert!(crate::bwrap::check_dest("/mysbx", false).is_none());
        // Lexical `..` collapsing is the tamper-proofing bwrap has.
        assert_eq!(
            crate::bwrap::check_dest("/nix/../proc", false),
            Some("/proc")
        );
        // PR-119 round-2 G: the layered-nono half of the table is
        // armed exactly for `backend = "nono"` — the same
        // `inner.is_some()` the argv builder passes — so `check`
        // reports the dests the nono run refuses, and only those.
        assert_eq!(
            crate::bwrap::check_dest("/mysbx-nono", true),
            Some(crate::bwrap::NONO_STATE)
        );
        assert_eq!(
            crate::bwrap::check_dest("/mysbx-nono/x", true),
            Some(crate::bwrap::NONO_STATE)
        );
        // The other backends never see the nono state as protected.
        assert_eq!(crate::bwrap::check_dest("/mysbx-nono", false), None);
    }
}
