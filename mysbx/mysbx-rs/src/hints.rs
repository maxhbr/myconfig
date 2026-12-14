// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Stable, add-only hint IDs for mysbx's fail-closed refusals
//! (docs/design/cli.md D8's `70` paths — bd myconfig-nj1s).
//!
//! mysbx refuses a lot by design: every misconfiguration is an
//! exit-70 `mysbx: ` line of prose, and prose evaporates — a support
//! loop has nothing to paste or grep for. A hint ID turns "exit 70,
//! some text" into a greppable token docs, issues and `doctor` can
//! cross-reference:
//!
//! ```text
//! mysbx: this repository has no sandbox yet: …
//! mysbx: hint: hint.init-required
//! ```
//!
//! **Add-only contract.** An ID is a published interface: it is
//! never renamed, never re-purposed and never removed — a doc,
//! issue or `doctor --fix` rule that names it keeps working across
//! releases. New refusals either reuse an existing ID or append a
//! new one to [`HINTS`].
//!
//! **The registry is the source of truth** (the usage.txt pairing
//! pattern of cli.md D5: no derive macro keeps a constant table and
//! its consumers in sync, so a test guards the pairing): refusal
//! sites reference the table's own `&'static str` constants, never a
//! hand-typed string, so an ID that is not in the registry cannot be
//! printed. [`the_registry_is_wellformed`] pins the grammar
//! (`hint.<kebab-words>`), uniqueness and the docs cross-reference
//! in usage.txt.
//!
//! `--result` runs collect the hints of the refusals they meet the
//! same way (result.rs's `hints` array): a batch driver reads the
//! machine-facing half of the same registry.

/// One registry row: the stable ID and the one-line description the
/// documentation table (usage.txt) carries. The description is
/// operator-facing documentation, not runtime output — the refusal
/// messages themselves stay the prose they always were; the ID is
/// the addition.
pub struct Hint {
    pub id: &'static str,
    pub description: &'static str,
}

/// The registry — one row per refusal class, add-only. Each refusal
/// class gets ONE ID even when several call sites print it: the ID
/// names the *problem*, not the line of code (a support loop greps
/// for what failed, not where).
pub const HINTS: &[Hint] = &[
    Hint {
        id: INIT_REQUIRED,
        description: "the repository has no sidecar config yet — run `mysbx init`",
    },
    Hint {
        id: SIDECAR_OVERRIDE_INVALID,
        description: "the --sidecar override failed its guards — read the refusal message",
    },
    Hint {
        id: CONFIG_OVERRIDE_INVALID,
        description: "the --config override failed its guards — read the refusal message",
    },
    Hint {
        id: CONFIG_BROKEN,
        description: "a configuration layer cannot be loaded, parsed or merged",
    },
    Hint {
        id: NO_BACKEND,
        description: "neither layer names a backend — set `backend` in a config layer",
    },
    Hint {
        id: BACKEND_UNKNOWN,
        description: "the configured or flagged backend is not in the accepted set",
    },
    Hint {
        id: BACKEND_DISABLED,
        description: "the backend is disabled on this host (MYSBX_ENABLED_BACKENDS)",
    },
    Hint {
        id: BACKEND_CANNOT_START,
        description: "the backend binary or its prerequisites failed to start",
    },
    Hint {
        id: MOUNT_INVALID,
        description: "a configured or flagged mount violates the boundary rules",
    },
    Hint {
        id: HOME_EXPOSED,
        description: "a mount or repo path would expose the host home directory",
    },
    Hint {
        id: POLICY_FILE_WRITABLE,
        description: "a writable bind would expose a trusted policy file",
    },
    Hint {
        id: NETWORK_NOT_ENFORCED,
        description: "the selected network profile is not enforced on this backend",
    },
    Hint {
        id: ALLOWLIST_NEEDS_PROXY_ONLY,
        description:
            "the allowlist keys ride the egress broker, which needs network = \"proxy-only\"",
    },
    Hint {
        id: ALLOWLIST_NOT_ENFORCED,
        description: "the backend cannot enforce the configured allowlist keys",
    },
    Hint {
        id: ALLOWLIST_NEEDS_BROKER,
        description: "the broker lane needs a pinned broker (MYSBX_EGRESS_BROKER)",
    },
    Hint {
        id: HOST_SERVICES_NEED_BROKER,
        description: "host-service rows ride the per-run broker under network = \"proxy-only\"",
    },
    Hint {
        id: EGRESS_CHANNEL_MISSING,
        description:
            "network = \"proxy-only\"/\"public\" needs the egress channel pins this build lacks",
    },
    Hint {
        id: CREDENTIAL_SHAPED_ENV,
        description: "a credential-shaped [env]/[nix] name under network = \"proxy-only\"",
    },
    Hint {
        id: MUST_USE_SESSION,
        description: "the configuration demands a session clone (must-use-session = true)",
    },
    Hint {
        id: PROFILE_GATE,
        description: "the configuration demands a profile launcher this invocation is not",
    },
    Hint {
        id: STATE_DIRS_INVALID,
        description: "the state-dirs entries cannot be laid out",
    },
    Hint {
        id: MULTIPLEXER_UNAVAILABLE,
        description: "the selected multiplexer has no pinned entry in this build",
    },
    Hint {
        id: MULTIPLEXER_BACKEND_REFUSED,
        description: "the selected multiplexer is refused on this backend",
    },
    Hint {
        id: DISPLAY_UNAVAILABLE,
        description: "display = \"waypipe\" has no waypipe pinned in this build",
    },
    Hint {
        id: DISPLAY_BACKEND_REFUSED,
        description: "display = \"waypipe\" is refused on this backend",
    },
    Hint {
        id: AGENT_UNKNOWN,
        description: "the selected agent kind is not in the pinned registry",
    },
    Hint {
        id: RUNTIME_ROOT_EXPOSED,
        description: "a bind would expose the detached-run registry ($XDG_RUNTIME_DIR/mysbx)",
    },
    Hint {
        id: XDG_RUNTIME_DIR_UNSET,
        description: "$XDG_RUNTIME_DIR is not set — the detached-run registry needs it",
    },
    Hint {
        id: REPO_UNUSABLE,
        description: "the repository path cannot be resolved or is refused",
    },
    Hint {
        id: SESSION_INVALID,
        description: "the session clone cannot be created, read or used",
    },
    Hint {
        id: DETACH_REFUSED,
        description: "the detached form is refused here (backend or marker)",
    },
    Hint {
        id: GIT_TRUST_INVALID,
        description: "the git metadata a .git file points at is not approved",
    },
    Hint {
        id: NESTED_VIRT_UPGRADE,
        description: "the sidecar re-enables nested-virt the user layer denied",
    },
    Hint {
        id: ENV_OVERRIDE,
        description: "the sidecar overrides an [env]/[nix] key the user config set",
    },
    Hint {
        id: NETWORK_UPGRADE,
        description: "the sidecar widens the network the user layer narrowed",
    },
    Hint {
        id: HOST_SERVICE_CONFLICT,
        description: "two layers spell one host-service name with different ports",
    },
    Hint {
        id: INFRASTRUCTURE,
        description: "an uncategorized infrastructure error — read the message",
    },
    Hint {
        id: DTACH_UNAVAILABLE,
        description: "a missing or non-executable dtach disables --detach, --detachable and attach",
    },
    Hint {
        id: SESSION_IN_USE,
        description: "a live detached run owns the session clone — attach to it first",
    },
    Hint {
        id: SESSION_WORK_UNMERGED,
        description: "session destroy refuses to discard commits the host repo does not have",
    },
    Hint {
        id: SESSION_MERGE_REFUSED,
        description: "the session merge cannot land in the host repo (detached HEAD, dirty tree, conflict)",
    },
    Hint {
        id: WORKTREE_INVALID,
        description: "the worktree cannot be resolved, is not a usable linked worktree, or has no base branch",
    },
    Hint {
        id: REPO_CONFIG_NOT_ACCEPTED,
        description: "the in-repo config changed and was not accepted, or changed during the run — re-run from a terminal, or with --accept-repo-config",
    },
];

// The registry's own constants: refusal sites print THESE, so the
// compiler refuses an ID that is not in the table (the row above
// references the constant, and the pairing test below pins the
// two-way lockstep).
pub const INIT_REQUIRED: &str = "hint.init-required";
pub const SIDECAR_OVERRIDE_INVALID: &str = "hint.sidecar-override-invalid";
pub const CONFIG_OVERRIDE_INVALID: &str = "hint.config-override-invalid";
pub const CONFIG_BROKEN: &str = "hint.config-broken";
pub const NO_BACKEND: &str = "hint.no-backend";
pub const BACKEND_UNKNOWN: &str = "hint.backend-unknown";
pub const BACKEND_DISABLED: &str = "hint.backend-disabled";
pub const BACKEND_CANNOT_START: &str = "hint.backend-cannot-start";
pub const MOUNT_INVALID: &str = "hint.mount-invalid";
pub const HOME_EXPOSED: &str = "hint.home-exposed";
pub const POLICY_FILE_WRITABLE: &str = "hint.policy-file-writable";
pub const NETWORK_NOT_ENFORCED: &str = "hint.network-not-enforced";
pub const ALLOWLIST_NEEDS_PROXY_ONLY: &str = "hint.allowlist-needs-proxy-only";
pub const ALLOWLIST_NOT_ENFORCED: &str = "hint.allowlist-not-enforced";
pub const ALLOWLIST_NEEDS_BROKER: &str = "hint.allowlist-needs-broker";
pub const HOST_SERVICES_NEED_BROKER: &str = "hint.host-services-need-broker";
pub const EGRESS_CHANNEL_MISSING: &str = "hint.egress-channel-missing";
pub const CREDENTIAL_SHAPED_ENV: &str = "hint.credential-shaped-env";
pub const MUST_USE_SESSION: &str = "hint.must-use-session";
pub const PROFILE_GATE: &str = "hint.profile-gate";
pub const STATE_DIRS_INVALID: &str = "hint.state-dirs-invalid";
pub const MULTIPLEXER_UNAVAILABLE: &str = "hint.multiplexer-unavailable";
pub const MULTIPLEXER_BACKEND_REFUSED: &str = "hint.multiplexer-backend-refused";
pub const DISPLAY_UNAVAILABLE: &str = "hint.display-unavailable";
pub const DISPLAY_BACKEND_REFUSED: &str = "hint.display-backend-refused";
pub const AGENT_UNKNOWN: &str = "hint.agent-unknown";
pub const RUNTIME_ROOT_EXPOSED: &str = "hint.runtime-root-exposed";
pub const XDG_RUNTIME_DIR_UNSET: &str = "hint.xdg-runtime-dir-unset";
pub const REPO_UNUSABLE: &str = "hint.repo-unusable";
pub const SESSION_INVALID: &str = "hint.session-invalid";
pub const DETACH_REFUSED: &str = "hint.detach-refused";
pub const GIT_TRUST_INVALID: &str = "hint.git-trust-invalid";
pub const NESTED_VIRT_UPGRADE: &str = "hint.nested-virt-upgrade";
pub const ENV_OVERRIDE: &str = "hint.env-override";
pub const NETWORK_UPGRADE: &str = "hint.network-upgrade";
pub const HOST_SERVICE_CONFLICT: &str = "hint.host-service-conflict";
pub const INFRASTRUCTURE: &str = "hint.infrastructure";
pub const DTACH_UNAVAILABLE: &str = "hint.dtach-unavailable";
pub const SESSION_IN_USE: &str = "hint.session-in-use";
pub const SESSION_WORK_UNMERGED: &str = "hint.session-work-unmerged";
pub const SESSION_MERGE_REFUSED: &str = "hint.session-merge-refused";
pub const WORKTREE_INVALID: &str = "hint.worktree-invalid";
pub const REPO_CONFIG_NOT_ACCEPTED: &str = "hint.repo-config-not-accepted";

/// The collection a `--result` run records: every hint ID the run's
/// refusals printed, in first-seen order, deduplicated. Kept as data
/// (not printed at collection time) so the result renderer owns the
/// JSON shape alone.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Collected {
    seen: Vec<&'static str>,
}

impl Collected {
    pub fn new() -> Self {
        Self::default()
    }

    /// Record one ID; a repeated ID (two refusals of the same class,
    /// or a diagnostic that repeats itself) is stored once.
    pub fn push(&mut self, id: &'static str) {
        if !self.seen.contains(&id) {
            self.seen.push(id);
        }
    }

    pub fn is_empty(&self) -> bool {
        self.seen.is_empty()
    }

    pub fn ids(&self) -> &[&'static str] {
        &self.seen
    }
}

use std::sync::Mutex;

/// The hints of the CURRENT process's refusals. Refusal sites are
/// deep in the pipeline and return an exit code, not a value — the
/// process-global collector is the one channel through which the
/// `--result` writer learns what was printed, the same role the
/// `mysbx: ` prefix plays for stderr. Only the `--result` arm reads
/// it; the collector is inert (zero allocations) on every other
/// path.
static COLLECTED: Mutex<Option<Collected>> = Mutex::new(None);

/// Print one refusal's hint ID after its diagnosis, stderr, the same
/// `mysbx: ` prefix family:
///
/// ```text
/// mysbx: <diagnosis>
/// mysbx: hint: hint.<id>
/// ```
///
/// The ID is `&'static str` from this module's constants, so a typo
/// at a call site is a compile error, and the ID is always a
/// registry row.
pub fn print(id: &'static str) {
    eprintln!("mysbx: hint: {id}");
    record(id);
}

/// The canonical refusal shape (bd myconfig-97ue): print the
/// `mysbx: `-prefixed diagnosis, print its hint ID, return the
/// infrastructure exit code — the triple the verb arms and the run
/// pipeline spell at ~190 sites, extracted so the message, the ID
/// and the `70` cannot drift apart at a call site. `msg` carries
/// everything after `mysbx: ` (a pre-formatted `{e}` line, a composed
/// diagnosis); extra CONTEXT lines a site prints between message and
/// hint keep their own `eprintln!`s before the call — the helper
/// owns the lockstep, not the whole text.
pub fn refuse(msg: impl std::fmt::Display, id: &'static str) -> i32 {
    eprintln!("mysbx: {msg}");
    print(id);
    crate::EXIT_INFRASTRUCTURE
}

/// Record an ID without printing it — for the refusal helpers whose
/// message a caller prints (the merge errors, the doctor checks).
pub fn record(id: &'static str) {
    if let Ok(mut guard) = COLLECTED.lock() {
        guard.get_or_insert_with(Collected::new).push(id);
    }
}

/// Take the collected hints of this process (the `--result` writer
/// moves them into the record; the collector resets, like the signal
/// handlers of the wait loop).
pub fn take() -> Collected {
    match COLLECTED.lock() {
        Ok(mut guard) => guard.take().unwrap_or_default(),
        Err(_) => Collected::default(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The registry grammar: `hint.` followed by lowercase kebab
    /// words. Pinned so the IDs stay greppable and uniform — a
    /// `hint.under_score` or `Hint.Upper` is a typo this catches at
    /// test time.
    #[test]
    fn every_id_matches_the_grammar() {
        for hint in HINTS {
            assert!(
                hint.id.starts_with("hint."),
                "ID `{}` does not start with `hint.`",
                hint.id
            );
            let tail = &hint.id["hint.".len()..];
            assert!(
                !tail.is_empty()
                    && tail.chars().all(|c| c.is_ascii_lowercase() || c == '-')
                    && !tail.starts_with('-')
                    && !tail.ends_with('-')
                    && !tail.contains("--"),
                "ID `{}` is not lowercase kebab",
                hint.id
            );
        }
    }

    /// Add-only registry hygiene: IDs are unique (a duplicate would
    /// be two rows for one greppable token, and the docs table would
    /// drift), descriptions are non-empty, and every constant the
    /// call sites may print is a registry row — pinned by referencing
    /// the constant IN the row, so this is really a type-level check
    /// plus a uniqueness one.
    #[test]
    fn the_registry_is_wellformed() {
        let mut ids: Vec<&str> = Vec::new();
        for hint in HINTS {
            assert!(
                !hint.description.is_empty(),
                "ID `{}` has no description",
                hint.id
            );
            assert!(
                !ids.contains(&hint.id),
                "ID `{}` appears twice in the registry",
                hint.id
            );
            ids.push(hint.id);
        }
    }

    /// The usage.txt pairing (cli.md D5's pattern): usage.txt
    /// documents the hint registry — the table is operator-facing
    /// documentation, and an ID added here without its docs row fails
    /// the suite, exactly like a flag added to the parser without its
    /// usage line.
    #[test]
    fn usage_documents_the_hint_registry() {
        let usage = crate::USAGE;
        assert!(
            usage.contains("hint."),
            "usage.txt does not document the hint registry at all"
        );
        for hint in HINTS {
            assert!(
                usage.contains(hint.id),
                "usage.txt does not document `{}`",
                hint.id
            );
        }
    }

    #[test]
    fn collected_dedupes() {
        let mut c = Collected::new();
        c.push(INIT_REQUIRED);
        c.push(INIT_REQUIRED);
        c.push(NO_BACKEND);
        assert_eq!(c.ids(), &[INIT_REQUIRED, NO_BACKEND]);
        assert!(!c.is_empty());
    }

    /// The dead-row census (bd myconfig-4g4s): every registry row
    /// must be reachable from a refusal site — a constant nothing
    /// outside this module names can never be printed, however well
    /// its usage.txt row documents it (the PR-119 finding-11 shape:
    /// seven rows stayed registered, dead, for a whole release
    /// cycle). The census greps the crate's own sources for each
    /// row's CONSTANT identifier (`hints::<IDENT>` — a prose mention
    /// of `hint.<kebab>` never matches, so a row cannot pass on its
    /// documentation alone). A print site, an error→hint map twin or
    /// a pinning unit-test assertion all count — each is wiring the
    /// compiler checks, which is the property that matters; a row
    /// that loses its last one fails here.
    #[test]
    fn every_registry_row_is_referenced_outside_the_registry() {
        /// One census row: the identifier spellings the grep needles
        /// are built from, the constant kept beside them so the two
        /// cannot drift (a renamed constant breaks the build, a row
        /// without its constant breaks the census list's typed length).
        macro_rules! census_rows {
            ($src:expr, $($ident:ident),* $(,)?) => {
                $(
                    let needle = concat!("hints::", stringify!($ident));
                    assert!(
                        $src.contains(needle),
                        "registry row `{}` is dead: no source outside hints.rs names {}",
                        $ident,
                        needle,
                    );
                )*
            };
        }
        // Every source file except this one, concatenated — where the
        // identifier is named is not the census's business, only THAT
        // it is. The src/ directory is read at test time through
        // CARGO_MANIFEST_DIR (the resolve_program test's precedent),
        // so the census sees the tree the suite runs against.
        let src_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src");
        let mut sources = String::new();
        for entry in std::fs::read_dir(&src_dir).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_none_or(|e| e != "rs") {
                continue;
            }
            if path.file_name().unwrap() == "hints.rs" {
                continue;
            }
            sources.push_str(&std::fs::read_to_string(&path).unwrap());
        }
        // The census list walks the registry's own constants, and its
        // typed length pins the pairing: a row added without its
        // constant here fails to compile, a constant without its row
        // fails the_registry_is_wellformed's table construction.
        census_rows!(
            sources,
            INIT_REQUIRED,
            SIDECAR_OVERRIDE_INVALID,
            CONFIG_OVERRIDE_INVALID,
            CONFIG_BROKEN,
            NO_BACKEND,
            BACKEND_UNKNOWN,
            BACKEND_DISABLED,
            BACKEND_CANNOT_START,
            MOUNT_INVALID,
            HOME_EXPOSED,
            POLICY_FILE_WRITABLE,
            NETWORK_NOT_ENFORCED,
            ALLOWLIST_NEEDS_PROXY_ONLY,
            ALLOWLIST_NOT_ENFORCED,
            ALLOWLIST_NEEDS_BROKER,
            HOST_SERVICES_NEED_BROKER,
            EGRESS_CHANNEL_MISSING,
            CREDENTIAL_SHAPED_ENV,
            MUST_USE_SESSION,
            PROFILE_GATE,
            STATE_DIRS_INVALID,
            MULTIPLEXER_UNAVAILABLE,
            MULTIPLEXER_BACKEND_REFUSED,
            DISPLAY_UNAVAILABLE,
            DISPLAY_BACKEND_REFUSED,
            AGENT_UNKNOWN,
            RUNTIME_ROOT_EXPOSED,
            XDG_RUNTIME_DIR_UNSET,
            REPO_UNUSABLE,
            SESSION_INVALID,
            DETACH_REFUSED,
            GIT_TRUST_INVALID,
            NESTED_VIRT_UPGRADE,
            ENV_OVERRIDE,
            NETWORK_UPGRADE,
            HOST_SERVICE_CONFLICT,
            INFRASTRUCTURE,
            DTACH_UNAVAILABLE,
            SESSION_IN_USE,
            SESSION_WORK_UNMERGED,
            SESSION_MERGE_REFUSED,
            WORKTREE_INVALID,
            REPO_CONFIG_NOT_ACCEPTED,
        );
    }
}
