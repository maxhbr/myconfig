// Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The `mysbx` CLI surface (docs/design/cli.md):
//!
//! ```text
//! mysbx [FLAGS]                     enter an interactive sandbox shell
//! mysbx run [FLAGS] -- CMD...       run one command in the sandbox
//! mysbx init                        create the sidecar (idempotent)
//! mysbx edit                        edit the sidecar config in $EDITOR
//! mysbx version | help
//! ```
//!
//! The bare form is the primary action (cli.md D2): it resolves the repo,
//! requires an already initialized sidecar (D13: `mysbx init` is the only
//! command that creates one) and execs the backend's argv. `--dry-run`
//! and `--verbose` are *global* flags (before
//! the subcommand, in any order): `--dry-run` runs the whole pipeline —
//! resolve, guards, load, merge, backend check, argv build — and stops
//! immediately before `exec`, printing the backend executable followed
//! by the argv, one argument per line, on stdout; `--verbose` prints the
//! `## `-prefixed run report before that (cli.md D10). `--multiplexer
//! <mux>` (cli.md D14) is a global flag of the bare form only: it
//! overrides the merged `multiplexer` of the layers for THIS run —
//! per D6's precedence, a flag wins over the configuration.

pub mod backends;
pub mod bwrap;
pub mod check;
pub mod config;
pub mod detach;
pub mod diagnose;
pub mod doctor;
pub mod handoff;
pub mod hints;
pub mod krun;
pub mod landlock;
pub mod loadimage;
pub mod merge;
pub mod microvm_ch;
pub mod microvm_qemu;
pub mod nono;
pub mod once;
pub mod podman_gvisor;
pub mod profile;
pub mod repo;
pub mod repoconfig;
pub mod report;
pub mod result;
pub mod session;
pub mod sessionverbs;
pub mod sha256;
pub mod status;

use std::path::Path;
pub mod toml;
pub mod tui;
pub mod watch;
pub mod worktreeverbs;

/// The usage text.
pub const USAGE: &str = include_str!("usage.txt");
pub const VERSION: &str = env!("CARGO_PKG_VERSION");

/// The exit code of mysbx's own runtime failure (cli.md D8, bd
/// myconfig-0ql): the command line was fine, but the run it named
/// could not happen — the repo could not be resolved, the sidecar is
/// missing, a configuration cannot be parsed or laid out, the backend
/// cannot be started or waited for.
///
/// `70` (agent-microvm's `infrastructure-error`), not `1`: `1` is a
/// PAYLOAD's own failure — under the passthrough of a plain run and
/// as the `failed` state of a `--result` run — and a tool that runs
/// payloads must not be able to forge its own infrastructure failures
/// into that code. Public so the tests assert the contract, not a
/// hand-copied number.
pub const EXIT_INFRASTRUCTURE: i32 = 70;

/// The manifest env record that announces the guest-own store disk
/// to the shared guest init (docs/design/guest-store.md): BOTH VM
/// renderers — krun and microvm-qemu — attach the erofs image and
/// must announce it with the IDENTICAL record, so the string lives
/// here once. The init reads it as the disk's announce-or-refuse
/// contract: an unannounced read-only vd* is a refused boot.
pub(crate) const STORE_DISK_ENV_RECORD: &str = "MYSBX_VM_STORE_DISK=1";

/// Print the usage to stdout.
pub fn usage() {
    print!("{USAGE}");
}

/// Host environment variables forwarded into the sandbox — exactly this
/// default list, each only when actually set in the process environment
/// (docs/plan.md, "Environment"). Nothing else is forwarded implicitly.
/// Public so the integration tests assert against the same list the
/// pipeline reads, not a hand-copied one.
///
/// The default carries ONLY technical variables — terminal, locale and
/// editor — that a payload needs for convenience or correctness.
/// Credentials are deliberately absent: no secret is forwarded unless a
/// layer names it explicitly in `forward-env`, so a sandbox never
/// inherits a host token by accident. Which key, token and base-URL
/// variables a deployment forwards is its own configuration (in this
/// tree: the private flake's `myconfig.ai.dev.mysbx.forwardedEnvVars`),
/// not a name hard-coded here.
///
/// The list is the BASE of every run — `forwarded_env_vars` layers
/// the merged `forward-env` key of the configuration layers
/// (`~/.config/mysbx/config.toml` + sidecar, both declare, lists
/// concatenate — the host-wide extension point the NixOS module seeds
/// via `myconfig.ai.dev.mysbx.forwardedEnvVars`) and the wrapper's
/// `MYSBX_FORWARD_ENV` pin on top of it, so each extension point ADDS
/// names (e.g. a model credential) without restating this default.
pub const FORWARDED_ENV_VARS: &[&str] =
    &["TERM", "COLORTERM", "LANG", "LC_ALL", "EDITOR", "VISUAL"];

/// The OUTER host's hostname, exported to the payload as `MYSBX_HOST`
/// (bd myconfig-5wf): the sandbox's own name is per-backend and
/// meaningless for an agent that wants to know which physical machine
/// it runs on — bwrap keeps the host's, the podman variants pin
/// `mysbx`, and a krun guest has the VM kernel's. Read once per run
/// with `gethostname(3)` — the crate's zero-dependency libc pattern
/// (doctor.rs's `landlock_abi`), no hostname crate, no std API (still
/// unstable). Infrastructure of the same class as `MYSBX_BACKEND` /
/// `MYSBX_MULTIPLEXER` (bd myconfig-3nn): each backend emits it AFTER
/// the config `[env]` block, so no layer can spoof the machine's name.
/// Unset only when the libc call fails, in which case the variable is
/// omitted rather than set empty — an empty `MYSBX_HOST` would read as
/// a value.
pub fn host_hostname() -> Option<String> {
    use std::os::raw::c_char;
    // 256 is large enough for a Linux hostname (the kernel caps the
    // UTS name at 64 bytes; HOST_NAME_MAX-style buffers are
    // conventionally 256, and gethostname truncates instead of
    // failing when the buffer is short).
    let mut buffer = [0 as c_char; 256];
    extern "C" {
        fn gethostname(name: *mut c_char, len: usize) -> i32;
    }
    let rc = unsafe { gethostname(buffer.as_mut_ptr(), buffer.len()) };
    if rc != 0 {
        return None;
    }
    let bytes = buffer.iter().take_while(|&&c| c != 0).map(|&c| c as u8);
    let name = String::from_utf8(bytes.collect()).ok()?;
    if name.is_empty() {
        None
    } else {
        Some(name)
    }
}

/// Dispatch on the argument list (without argv[0]); returns the exit code.
///
/// Exit codes (cli.md D8, extended by bd myconfig-0ql): `0` success,
/// `2` usage error, `70` mysbx's own runtime failure — the old `1`,
/// renumbered (agent-microvm's `infrastructure-error`) so a payload's
/// own `1` can never be mistaken for the tool's failure — plus `124`
/// timed out and `130`/`143` cancelled for a `--result` run, whose
/// `failed` state is `1`. A payload's own exit code propagates
/// unchanged in a plain run — the exec replaces this process — while
/// a `--result` run waits and interprets instead (cli.md D17).
pub fn run(args: Vec<String>) -> i32 {
    // Once-mode (cli.md D22): `mysbx-once` IS this binary under
    // another name — the whole dispatcher below runs for it, with
    // the once gate refusing the forms whose state the temp root
    // cannot carry and the run arms routing to
    // [`RunMode::Once`].
    let once = once::active();
    // The global flags are accepted only BEFORE the subcommand / bare
    // form; anything after `--` is payload and never parsed (cli.md D4,
    // D5, D10). `gui` takes no `--`: its whole argument tail is the
    // payload of the inner `mysbx` (D15) and passes through verbatim.
    let (flags, selections, rest) = match split_global_flags_traced(&args) {
        Ok(x) => x,
        Err(code) => return code,
    };
    // The once gate (cli.md D22): the forms whose STATE the temp
    // root cannot carry are refused with a `mysbx-once:` message
    // (exit `70`, D8 — the command line is fine, the form it names
    // does not exist here). The run-scoped flags that name
    // outcome/registry state first, then the verb list.
    if once {
        if let Some(code) = once_gate(&flags, rest) {
            return code;
        }
    }
    match rest.first().map(String::as_str) {
        // detach.md B2: `--detach` and `--detachable` are two ways
        // to start one detached run — never both in one invocation,
        // the same one-run rule every selection flag follows (D5).
        None if flags.detach && flags.detachable => {
            eprintln!("mysbx: --detach and --detachable are two ways to start one detached run");
            eprintln!("  pick one — --detach returns after the startup, --detachable attaches the current terminal");
            eprintln!("try `mysbx --help`");
            2
        }
        // The composition form (B2) and the plain detach form are
        // dispatched below, after the shared refusal arms.
        //
        // B4 step 3: the dtach child is the INNER mysbx of one
        // detached run — a nested `--detach` or `--detachable` would
        // start a second one for the same workspace, which B3 refuses
        // anyway. The marker names the socket the state file is keyed
        // by; refusing here keeps the marker unforgeable as a
        // redirection.
        None if (flags.detach || flags.detachable)
            && std::env::var_os("MYSBX_DETACHED").is_some_and(|v| !v.is_empty()) =>
        {
            eprintln!(
                "mysbx: {} is not valid inside a detached run (MYSBX_DETACHED is set)",
                if flags.detachable {
                    "--detachable"
                } else {
                    "--detach"
                }
            );
            eprintln!("try `mysbx --help`");
            2
        }
        // The inner mysbx of a detached run (B4 step 3): the bare
        // form under a set `MYSBX_DETACHED` marker. It runs the same
        // pipeline for real and waits for the backend, recording the
        // outcome in the registry state file (B5).
        None if std::env::var_os("MYSBX_DETACHED").is_some_and(|v| !v.is_empty()) => {
            detach::drive_inner(flags)
        }
        // The outer mysbx of `--detach`/`--detachable` (B4 steps
        // 1-2): the full run pipeline as a pre-flight — every
        // refusal in the foreground, no side effects — then the
        // registry, the lock and the dtach launch (B2/B3/B6). The
        // one-shot outcome flags are refused FIRST, with the bare
        // form's own message: `--result` and `--timeout` name the
        // outcome of a payload run, and a detached run's outcome is
        // the registry record, not a result.json — never
        // accepted-and-ignored.
        None if (flags.detach || flags.detachable) && (flags.result || flags.timeout.is_some()) => {
            eprintln!(
                "mysbx: {} names the outcome of a payload run — a detached run's outcome is its registry record; use it with `run -- CMD`",
                flags.first_run_scoped_name()
            );
            eprintln!("try `mysbx --help`");
            2
        }
        None if flags.detach => sandbox(flags, bwrap::Payload::Shell, RunMode::Detached),
        // `--detachable` (detach.md B2): the composition form —
        // `--detach` then `attach` in one invocation. The tty is a
        // pre-flight requirement HERE (the attach half relays this
        // terminal into the run, so an invocation without one could
        // never talk to the run it starts): refused with `70`, the
        // environment refusal attach's own no-tty case gives too.
        // `--dry-run` is exempt — it prints exactly what
        // `--detach --dry-run` prints and touches nothing (B9), so
        // it needs no terminal either.
        None if flags.detachable && !flags.dry_run && !stdin_is_tty() => {
            eprintln!(
                "mysbx: --detachable needs a terminal on stdin — it attaches the current terminal to the run it starts"
            );
            eprintln!(
                "  start a run without one with --detach instead, and reattach later with `mysbx attach`"
            );
            crate::hints::print(crate::hints::DETACH_REFUSED);
            EXIT_INFRASTRUCTURE
        }
        None if flags.detachable => sandbox(flags, bwrap::Payload::Shell, RunMode::Detachable),
        // Bare `mysbx` is the primary action (docs/design/cli.md D2): enter
        // the sandbox for the current repository. The one-shot flags
        // of the D8/D17 extension are refused here too (bd
        // myconfig-0ql): `--result`/`--timeout` name the outcome of a
        // payload run, and an interactive shell has no consumable one —
        // the usage error teaches the flag belongs to `run -- CMD`
        // instead of silently ignoring it.
        None if flags.result || flags.timeout.is_some() => {
            eprintln!(
                "mysbx: {} names the outcome of a payload run — use it with `run -- CMD`",
                flags.first_run_scoped_name()
            );
            eprintln!("try `mysbx --help`");
            2
        }
        // The bare ONCE form is the picker (T8, docs/design/tui.md):
        // `mysbx-once` typed with NOTHING at all — no verb, no flag
        // — opens the session picker instead of the shell, seeded
        // from the user layer alone (the sidecar layer is empty by
        // construction, D22; `RunMode::Once` skips the D13 gate,
        // so T5's not-inited confirmation does not exist here). A
        // bare once form WITH flags (`mysbx-once --backend krun`)
        // never opens it: the flags ARE the decisions, already
        // typed, and dispatch straight into `RunMode::Once` (D22's
        // allowed list). `Flags::default()` — which `Flags` derives
        // `PartialEq` for, and which `split_global_flags_traced`
        // starts from — is exactly the fully bare invocation, so
        // the identity comparison is the bare-vs-flagful branch;
        // a traced selection always shows up in a field, never in
        // `Selections` alone. The repo is resolved by
        // `resolve_repo_or_refuse`, shared with the `tui` verb arm:
        // a cwd that is not a repo is the same `70` refusal before
        // any row renders. On Esc/`q` the picker
        // returns `0` — nothing was started, and no temp root
        // exists to tear down (the root is `sandbox()`'s Once arm's
        // to create, only after Enter).
        None if once && flags == Flags::default() => match resolve_repo_or_refuse() {
            Ok(repo) => tui::run(flags, &repo, RunMode::Once),
            Err(code) => code,
        },
        // Bare `mysbx` is the primary action (docs/design/cli.md D2): enter
        // the sandbox for the current repository.
        None if once => sandbox(flags, bwrap::Payload::Shell, RunMode::Once),
        None => sandbox(flags, bwrap::Payload::Shell, RunMode::Exec),
        // The run-scoped flags are refused with the verb before any
        // verb arm runs (D14 for `--multiplexer`, D16 for
        // `--ro`/`--rw`, the D8/D17 extension for `--result`/
        // `--timeout`, the D1 `--session` for the handoff verbs of
        // workspace.md D6, nested under `session` — a handoff names
        // its session positionally,
        // and is not a run; detach.md B2 for `--detach`/
        // `--detachable` — a detached run is the bare form's
        // interactive payload, and no other verb starts one; `attach`
        // takes `--session` (B2: it selects which workspace's run to
        // attach to) but no other run-scoped flag): they name the
        // mounts, the payload or the
        // outcome of a run, and no OTHER verb has one to choose or
        // add. `--multiplexer` is refused for `run` too (D11: a
        // one-shot never starts a session), and so is the D32 agent
        // group `--agent`/`--<kind>`/`--no-agent` (bd
        // myconfig-fv4h): a one-shot starts no agent — the flags
        // select the interactive session's payload. `--ro`/`--rw` and
        // `--backend` (cli.md D18) are accepted before `run` exactly
        // like `--dry-run` is (D10: one position rule for all global
        // flags) — `run_command` appends to the same lists, so both
        // spellings are the same run. `--detach`/`--detachable` are
        // refused for `run` here too: the BEFORE-verb spelling is
        // this arm's; an `--detach` typed after the verb is
        // `run_command`'s unexpected-argument refusal, the same exit 2
        // either way (B2's `run -- CMD` row).
        Some(other)
            if (flags.multiplexer.is_some()
                || flags.agent.is_some()
                || (flags.backend.is_some() && other != "run")
                || (flags.session.is_some() && other != "run" && other != "attach")
                || (flags.sidecar.is_some() && other != "run")
                || (flags.config.is_some() && other != "run")
                || (flags.accept_repo_config && other != "run")
                || ((flags.result || flags.timeout.is_some()) && other != "run")
                || ((!flags.ro.is_empty() || !flags.rw.is_empty()) && other != "run")
                || flags.detach
                || flags.detachable)
                && matches!(
                    other,
                    "run"
                        | "gui"
                        | "init"
                        | "edit"
                        | "version"
                        | "help"
                        | "session"
                        | "worktree"
                        | "status"
                        | "check"
                        | "doctor"
                        | "ssh-pubkey"
                        | "attach"
                        | "tui"
                        | "podman-load-image"
                        | "gvisor-load-image"
                ) =>
        {
            eprintln!(
                "mysbx: {} is not valid with `{other}`",
                flags.first_run_scoped_name()
            );
            eprintln!("try `mysbx --help`");
            2
        }
        Some("run") => run_command(flags, &selections, &rest[1..]),
        Some("gui") => {
            // cli.md D15: `mysbx gui ARG...` re-invokes `mysbx` — the SAME
            // executable, by absolute path, so a PATH lookup cannot find
            // a different one — inside a terminal window, from the current
            // directory, with the whole argument tail passed verbatim. It
            // is NOT a sandbox run itself: nothing of `sandbox` runs here,
            // the inner `mysbx` is the run and reports its own errors in
            // the window it opens. That is also why the global flags are
            // rejected with the verb in the arms below: `--dry-run` would
            // have nothing to print — the argv this form builds is the
            // terminal's, not the sandbox's — and `--multiplexer` belongs
            // to the INNER invocation (`mysbx gui --multiplexer herdr`
            // passes it through verbatim).
            gui(flags, &rest[1..])
        }
        // The session noun group (workspace.md D7) — the one CLOSED
        // nested-verb exception to cli.md D3, seven verbs, not an open
        // tree. Host-side like the handoff verbs of workspace.md D6
        // (`fetch`/`merge`/`push`/`diff` live here now): no sandbox is
        // started, the repo is the one the cwd resolves to, `--dry-run`
        // prints the exact commands (cli.md D9) and `--verbose` is
        // refused — there is no run to report on.
        Some("session") if flags.verbose => reject_verbose("session"),
        // The worktree noun group (docs/design/worktree.md, W1) — the
        // second closed nested-verb exception to cli.md D3, beside
        // `session`. Host-side like the handoff verbs: no sandbox is
        // started, the repo is the one the cwd resolves to, `--dry-run`
        // prints the exact commands (cli.md D9) and `--verbose` is
        // refused — there is no run to report on.
        Some("worktree") if flags.verbose => reject_verbose("worktree"),
        // `status` (cli.md D19) is host-side like the handoff verbs:
        // no sandbox is started, so `--verbose` — the report of a
        // RUN — has nothing to report on here; `--dry-run` is
        // accepted as a plain print (the verb's output is its whole
        // job and has no side effects to preview, the list verbs'
        // precedent).
        Some("status") if flags.verbose => reject_verbose("status"),
        Some("status") => status::run(&rest[1..], flags.dry_run),
        // `check` (cli.md D34, bd myconfig-nj1s) is host-side like
        // `status`: the merged-config printout and the static
        // invariant analysis — no run, no side effect. `--verbose` is
        // refused (no run to report on) and `--dry-run` is a plain
        // print (nothing to preview), the `status` precedent. The
        // run-scoped flags are refused by the shared arm above
        // (`check` sits in its verb list).
        Some("check") if flags.verbose => reject_verbose("check"),
        Some("check") => check::run(&rest[1..], flags.dry_run),
        // `diagnose egress` (docs/design/egress.md E4, bd
        // myconfig-n8kv.1.4) reads the broker's decision log back. It only
        // READS — no sandbox, no sidecar writes, no pins — so `--verbose`
        // widens the report instead of being refused, and `--dry-run` is a
        // plain print (the `status` precedent). Both arms sit BEFORE the
        // generic run-scoped refusal below, which is what makes the
        // before-the-verb spellings reach the verb at all.
        // `diagnose` sits outside the big refusal arm's verb list
        // (its flags are its own, D29); a run-scoped `--sidecar`,
        // `--config` or `--accept-repo-config` before the verb must not
        // fall through to it and be silently ignored — refused like
        // every other non-run verb (cli.md D30, D31, D36).
        Some("diagnose") if flags.sidecar.is_some() => {
            eprintln!("mysbx: --sidecar is not valid with `diagnose`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("diagnose") if flags.config.is_some() => {
            eprintln!("mysbx: --config is not valid with `diagnose`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("diagnose") if flags.accept_repo_config => {
            eprintln!("mysbx: --accept-repo-config is not valid with `diagnose`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("diagnose") => {
            match rest.get(1).map(String::as_str) {
                Some("egress") => diagnose::run(&rest[2..], flags.verbose),
                // The group is open (cli.md D29): a later diagnosis joins
                // here without growing the top-level verb list, so an
                // unknown member names the one that exists rather than
                // pretending a closed set.
                Some(other) => {
                    eprintln!("mysbx diagnose: unknown sub-verb: {other}");
                    eprintln!("try `mysbx diagnose egress`");
                    2
                }
                None => {
                    eprintln!("mysbx diagnose: a sub-verb is required: egress");
                    eprintln!("{usage}", usage = diagnose::USAGE);
                    2
                }
            }
        }
        // `mysbx watch egress` (docs/design/cli.md D33, bd
        // myconfig-whpt) — the fourth nested-verb group beside
        // `diagnose`, the same read-only position in the verb list:
        // it tail-follows the broker's decision sources instead of
        // summarizing them, so a brokered run can be watched live.
        // Like `diagnose` it only READS — no sandbox, no sidecar
        // writes, no pins — so `--verbose` widens the report
        // instead of being refused (the raw JSONL line beside the
        // pretty one) and `--dry-run` is a plain no-op print (the
        // `status`/`diagnose` precedent). Run-scoped `--sidecar`,
        // `--config` and `--accept-repo-config` are refused before it
        // like on `diagnose`, so the verb reads the sidecar the repo
        // derives.
        Some("watch") if flags.sidecar.is_some() => {
            eprintln!("mysbx: --sidecar is not valid with `watch`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("watch") if flags.config.is_some() => {
            eprintln!("mysbx: --config is not valid with `watch`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("watch") if flags.accept_repo_config => {
            eprintln!("mysbx: --accept-repo-config is not valid with `watch`");
            eprintln!("try `mysbx --help`");
            2
        }
        Some("watch") => {
            match rest.get(1).map(String::as_str) {
                Some("egress") => watch::run(&rest[2..], flags.verbose),
                // The group is open like `diagnose`'s (D29): a later
                // watch target joins here without growing the
                // top-level verb list, so an unknown member names
                // the one that exists.
                Some(other) => {
                    eprintln!("mysbx watch: unknown sub-verb: {other}");
                    eprintln!("try `mysbx watch egress`");
                    2
                }
                None => {
                    eprintln!("mysbx watch: a sub-verb is required: egress");
                    eprintln!("{usage}", usage = watch::USAGE);
                    2
                }
            }
        }
        // `ssh-pubkey` (docs/design/config.md D22): host-side like the
        // handoff verbs — print the sandbox keypair's PUBLIC key so
        // the operator can register it (GitHub deploy key, gitolite
        // keydir). Reads an existing keypair or generates one when the
        // key is enabled and the pair is missing — the same
        // create/recreate lifecycle a run performs, WITHOUT starting
        // a sandbox. `--verbose` has no run to report on;
        // `--dry-run` prints what a real run would create/leave
        // untouched, generating nothing.
        Some("ssh-pubkey") if flags.verbose => reject_verbose("ssh-pubkey"),
        Some("ssh-pubkey") => ssh_pubkey(&rest[1..], flags.dry_run),
        // `mysbx attach` (detach.md B2, B5, B6) — host-side like
        // `status`: no sandbox is started, the repo is the one the
        // cwd resolves to (D1). It connects this terminal to the
        // detached run of the live repo or of `--session NAME`, and
        // ends in an exec of dtach so the terminal and the exit code
        // are the run's. `--verbose` is refused like on the other
        // host-side verbs (no run to report on); the run-scoped
        // flags are refused by the arm above (`--session` exempt —
        // it selects the workspace); the tail is `detach::attach`'s
        // own — it parses the after-verb `--session NAME` and
        // `--dry-run` (B2's `mysbx attach --session NAME` spelling,
        // the `run_command` merge precedent, D10) and refuses
        // everything else.
        Some("attach") if flags.verbose => reject_verbose("attach"),
        Some("attach") => detach::attach(&rest[1..], flags.session.as_deref(), flags.dry_run),
        Some("worktree") => {
            match rest.get(1).map(String::as_str) {
                Some("list") => worktreeverbs::list(&rest[2..], flags.dry_run),
                Some("diff") => worktreeverbs::diff(&rest[2..], flags.dry_run),
                Some("hunk") => worktreeverbs::hunk(&rest[2..], flags.dry_run),
                // The group is closed: a fourth verb is a decision,
                // not a given — unknown members are usage errors
                // naming the three that exist (W1).
                Some(other) => {
                    eprintln!("mysbx worktree: unknown worktree verb: {other}");
                    eprintln!("  the worktree group is closed: list, diff, hunk (docs/design/worktree.md W1)");
                    eprintln!("try `mysbx --help`");
                    2
                }
                None => {
                    eprintln!("mysbx worktree: a verb is required: list, diff or hunk");
                    eprintln!("try `mysbx --help`");
                    2
                }
            }
        }
        Some("session") => {
            match rest.get(1).map(String::as_str) {
                Some("list") => sessionverbs::list(&rest[2..], flags.dry_run),
                Some("destroy") => sessionverbs::destroy(&rest[2..], flags.dry_run),
                Some("hunk") => sessionverbs::hunk(&rest[2..], flags.dry_run),
                // The handoff verbs of workspace.md D6, nested here
                // now (the flat spellings are gone): `rest[2..]` —
                // past `session` and the sub-verb — is the tail
                // `handoff::verb` parses.
                Some("fetch") => handoff::verb(&rest[2..], handoff::Kind::Fetch, flags.dry_run),
                Some("merge") => handoff::verb(&rest[2..], handoff::Kind::Merge, flags.dry_run),
                Some("push") => handoff::verb(&rest[2..], handoff::Kind::Push, flags.dry_run),
                Some("diff") => handoff::verb(&rest[2..], handoff::Kind::Diff, flags.dry_run),
                // The group is closed: an eighth verb is a decision,
                // not a given — unknown members are usage errors
                // naming the seven that exist (D7).
                Some(other) => {
                    eprintln!("mysbx session: unknown session verb: {other}");
                    eprintln!(
                        "  the session group is closed: list, destroy, hunk, fetch, merge, push, diff (workspace.md D7)"
                    );
                    eprintln!("try `mysbx --help`");
                    2
                }
                None => {
                    eprintln!(
                        "mysbx session: a verb is required: list, destroy, hunk, fetch, merge, push or diff"
                    );
                    eprintln!("try `mysbx --help`");
                    2
                }
            }
        }
        // The run-scoped flags mean nothing here either: `--dry-run`
        // would promise side-effect-freeness while the verb's whole job
        // is a side effect (loading an image into the local store), and
        // `--verbose` has no run to report on. Refused like on the other
        // non-run verbs (usage error, exit 2).
        // The hidden deprecated alias of `podman-load-image`: the same
        // dispatch with a one-line notice pointing at the new name, never
        // a silent change of behavior. Not in usage.txt — it is not
        // documented — and it matches via a binding so the checks' verb
        // extraction of usage.txt is not confused by it.
        Some(verb) if verb == "gvisor-load-image" && flags.any() => {
            eprintln!("mysbx: gvisor-load-image is deprecated; use podman-load-image instead");
            eprintln!(
                "mysbx: {} is not valid with `gvisor-load-image`",
                flags.first_name()
            );
            eprintln!("try `mysbx --help`");
            2
        }
        Some(verb) if verb == "gvisor-load-image" => {
            eprintln!("mysbx: gvisor-load-image is deprecated; use podman-load-image instead");
            loadimage::run(&rest[1..])
        }
        Some("podman-load-image") if flags.any() => {
            eprintln!(
                "mysbx: {} is not valid with `podman-load-image`",
                flags.first_name()
            );
            eprintln!("try `mysbx --help`");
            2
        }
        Some("podman-load-image") => loadimage::run(&rest[1..]),
        // The run-scoped flags are only meaningful for the bare form and
        // `run`: on `init` `--dry-run` would promise side-effect-freeness
        // while files are still created, and there is no run to report on
        // for `help`/`version` — reject them instead (usage error, D8).
        Some(other) if flags.any() => {
            eprintln!("mysbx: {} is not valid with `{other}`", flags.first_name());
            eprintln!("try `mysbx --help`");
            2
        }
        // `mysbx tui` — the session picker (docs/design/tui.md, bd
        // myconfig-dm7b): the full-screen form before a launch, seeded
        // from the merged layers (T3) and composed into the one-run
        // override flags on Enter (T4). Every flag refusal is the
        // arms' above, inherited by placement: the run-scoped flags
        // (`--backend`, `--multiplexer`, `--agent`, `--session`,
        // `--sidecar`, `--config`, `--result`/`--timeout`, `--ro`/
        // `--rw`, `--detach`/`--detachable`) by the shared rejection
        // arm that lists the verb (T7 — the picker IS the interactive
        // replacement for exactly those flags), `--dry-run`/`--verbose`
        // by the generic `flags.any()` arm this arm sits AFTER: the
        // verb's whole job is an interactive side effect, so `--dry-run`
        // has no argv to print and `--verbose` no report before Enter
        // (T7's own-reason refusal, the podman-load-image precedent).
        // The tail is closed the same way: an argument after the verb
        // is a usage error, never a flag the picker would accept and
        // ignore. The repo is resolved like on the other verbs that
        // need one (`init`, D1): a cwd that is not a repo is the same
        // `70` refusal before any row renders. The once gate allows
        // the verb (T8), so `mysbx-once tui` reaches this arm too and
        // seeds from the user layer alone — the `RunMode::Once` the
        // bare once form dispatches into, the `run_command` precedent.
        Some("tui") if rest.len() > 1 => {
            eprintln!("mysbx tui: unexpected argument: {}", rest[1]);
            eprintln!("try `mysbx --help`");
            2
        }
        Some("tui") => match resolve_repo_or_refuse() {
            Ok(repo) => {
                let mode = if once { RunMode::Once } else { RunMode::Exec };
                tui::run(flags, &repo, mode)
            }
            Err(code) => code,
        },
        Some("help") | Some("-h") | Some("--help") => {
            usage();
            0
        }
        Some("version") | Some("-V") | Some("--version") => {
            println!("mysbx {VERSION}");
            0
        }
        Some("init") => init(&rest[1..]),
        Some("edit") => edit(&rest[1..]),
        // `doctor` probes the backends host-side; the run-scoped flags and
        // `--dry-run`/`--verbose` are refused by the arms above.
        Some("doctor") => doctor::run(&rest[1..]),
        Some(other) => {
            eprintln!("mysbx: unknown command: {other}");
            eprintln!("try `mysbx --help`");
            2
        }
    }
}

/// The once-mode gate (cli.md D22): `Some(code)` refuses the
/// invocation, `None` lets it run. Called once from [`run`] after
/// the global flags parsed, BEFORE any verb arm — the gate owns the
/// whole once refusal surface, so each rule lives in one place:
///
/// * `--session` creates the session clone in the temp sidecar —
///   the clone (and its branch handoff) would vanish with the root,
///   and the session registry is host state once-mode must not
///   touch.
/// * `--sidecar` names a HOST sidecar directory, but the once run's
///   sidecar is the temp root — the named directory would be read by
///   no one and written by no one; refusing says that instead of
///   accepting and ignoring.
/// * `--accept-repo-config` records an acceptance in the temp
///   sidecar — deleted with it before the next run could read it;
///   the in-repo config stays unaccepted.
/// * `--result`/`--timeout` write result.json into the temp
///   sidecar — deleted with it before anyone could read it. No
///   consumable outcome, refused rather than accepted-and-deleted.
/// * `--detach`/`--detachable` start a run whose teardown has no
///   owner: the dtach master outlives the mysbx-once parent, and a
///   dead parent cannot remove the temp root after the detached
///   run ends.
/// * The host-side verbs (`init`, `edit`, `status`, the session and
///   worktree noun groups — including the session fetch/merge/push/
///   diff handoff verbs and their flat spellings, kept as guard
///   entries of [`crate::once::REFUSED`]), `attach`, `ssh-pubkey`)
///   read or write the HOST sidecar and the
///   host repo's session/worktree state — exactly what once-mode
///   promises not to touch.
///
/// Everything else — the bare form, `run -- CMD`, `tui`, `gui`,
/// `doctor`, `diagnose egress`, `version`/`help`, `--dry-run`,
/// `--multiplexer` (a session in the
/// temp root is as ephemeral as the run itself) — runs: `version`/
/// `help` and `doctor` are host-side read-only, `gui` opens the
/// terminal that runs the ONCE form's own inner invocation (the
/// inner re-invokes the same argv[0], so it stays in once-mode by
/// itself).
/// The repo of the cwd, or the refusal the picker's two arms share
/// (the `tui` verb and the bare once form, T1/T8): a cwd that is
/// not a repo is `70` — `mysbx: {e}` — before any row renders,
/// the `init`-needs-a-repo precedent (D1).
fn resolve_repo_or_refuse() -> Result<repo::Repo, i32> {
    repo::resolve_cwd().map_err(|e| crate::hints::refuse(e, crate::hints::REPO_UNUSABLE))
}

fn once_gate(flags: &Flags, rest: &[String]) -> Option<i32> {
    let what: Option<String> = if flags.session.is_some() {
        Some("--session is refused in once-mode".to_owned())
    } else if flags.sidecar.is_some() {
        Some("--sidecar is refused in once-mode".to_owned())
    } else if flags.config.is_some() {
        Some("--config is refused in once-mode".to_owned())
    } else if flags.accept_repo_config {
        Some("--accept-repo-config is refused in once-mode".to_owned())
    } else if flags.result {
        Some("--result is refused in once-mode".to_owned())
    } else if flags.timeout.is_some() {
        Some("--timeout is refused in once-mode".to_owned())
    } else if flags.detach || flags.detachable {
        Some("--detach/--detachable are refused in once-mode".to_owned())
    } else {
        match rest.first().map(String::as_str) {
            Some(verb) if once::REFUSED.contains(&verb) => Some(match verb {
                "session" => "the `session` group is refused in once-mode".to_owned(),
                "worktree" => "the `worktree` group is refused in once-mode".to_owned(),
                other => format!("`{other}` is refused in once-mode"),
            }),
            _ => None,
        }
    };
    what.map(|w| once::refuse(&w))
}

/// The `--agent`/`--<kind>`/`--no-agent` selection (config.md D32,
/// bd myconfig-fv4h): the agent the INTERACTIVE session starts, one
/// run only. A three-state fact — `Kind` selects one of the names
/// the build pins (`MYSBX_AGENT_NAMES`), `None` refuses the agent for
/// this run (`--no-agent`), and an unset `Flags::agent` means the
/// configuration layers decide (`merged.default_agent`, sidecar over
/// user). The one-run rule spans every spelling: any two selections
/// are a usage error naming both, like the multiplexer's (D5).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AgentSelection {
    Kind(String),
    None,
}

/// The global flags of a sandbox run (cli.md D9, D10, D14, D16).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Flags {
    pub dry_run: bool,
    pub verbose: bool,
    /// The `--multiplexer <name>` override (cli.md D14, config.md
    /// D17): the multiplexer of THIS interactive run, replacing the
    /// merged `multiplexer` of the configuration layers. `None` means
    /// the flag was not given and the configuration decides.
    pub multiplexer: Option<config::Multiplexer>,
    /// The `--agent <kind>`/`--<kind>`/`--no-agent` override
    /// (config.md D32, bd myconfig-fv4h): the agent the interactive
    /// session of THIS run starts, replacing the merged
    /// `default-agent` of the configuration layers. `None` (the
    /// field, not the variant) means no agent flag was given and the
    /// configuration decides; `Some(AgentSelection::None)` is the
    /// explicit `--no-agent`. Interactive-payload-only like
    /// `--multiplexer` (D11): refused for `run -- CMD` and every
    /// host-side verb.
    pub agent: Option<AgentSelection>,
    /// The `--ro <path>` additions (cli.md D16): host paths bound
    /// read-only into THIS run's sandbox, on top of the merged
    /// mounts. The raw spellings as typed; the pipeline resolves and
    /// canonicalizes them like a `[[mounts]]` path (D8), a relative
    /// one against the cwd.
    pub ro: Vec<String>,
    /// The `--rw <path>` additions (cli.md D16): the same, read-write.
    pub rw: Vec<String>,
    /// The `--timeout <seconds>` budget of a `--result` run (bd
    /// myconfig-0ql, the D8 extension): when set, a run whose backend
    /// outlives it is killed and recorded as `timed-out`. `None`
    /// means no budget — the run may wait forever. Accepted before
    /// the verb (for `run`) and after it, the same position rule as
    /// every run-scoped flag (D10/D16); `run_command` merges the two
    /// spellings.
    pub timeout: Option<u64>,
    /// The `--result` mode of a run (bd myconfig-0ql, the D8/D17
    /// extension): wait for the backend and record the outcome in
    /// the sidecar's `result.json` instead of exec'ing. Accepted
    /// before the verb and after `run` like `--timeout`; refused
    /// for every other verb by the dispatcher — only a one-shot has
    /// a consumable outcome.
    pub result: bool,
    /// The `--backend <name>` override (bd myconfig-veg): the sandbox
    /// backend of THIS run, replacing the merged `backend` of the
    /// configuration layers (cli.md D18). `None` means the flag was
    /// not given and the configuration decides. The value is checked
    /// only against the pipeline's backend set (step 4): an unknown
    /// name is a refused run there (`70`), not a parse-time usage
    /// error — the command line is fine, the backend it names does
    /// not exist.
    pub backend: Option<String>,
    /// The one-run resource overrides of the session picker's typed
    /// rows (docs/design/tui.md T10): TUI-ONLY, no CLI spelling — the
    /// dispatcher never parses them, `any()`/`first_name()`/`once_gate`
    /// never read them, and the bare-once branch compares against
    /// `Flags::default()` so they cannot open the picker from a
    /// command line. Each is Some ONLY for a row the operator touched
    /// AND validated at Enter through config.rs's own grammar
    /// parsers; `None` means the configuration layers decide (D6).
    /// The pipeline applies them where `--backend` already overrides
    /// the merge, with no per-backend support matrix in the picker —
    /// the existing gates decide, unchanged (T4).
    pub cpus: Option<String>,
    /// The picker's typed `memory` row: podman's `--memory` grammar
    /// (the config.rs parser's), TUI-only like `cpus` (T10).
    pub memory: Option<String>,
    /// The picker's typed `pids-limit` row: a positive integer, TUI-
    /// only like `cpus` (T10).
    pub pids_limit: Option<u32>,
    /// The picker's cycled `nested-virt` row (T11): `Some(true)` is
    /// the `on` spelling, `Some(false)` the explicit `off` — both
    /// override the merge for this run; the `inherit` spelling never
    /// composes a field (the layers decide, like an untouched row).
    /// TUI-only like `cpus` (T10). No CLI spelling. `on` over a
    /// user-layer deny is refused at the override site with the
    /// merge's own `NestedVirtUpgrade` message shape — the deny
    /// re-check the pipeline composes like `--backend`'s validation.
    pub nested_virt: Option<bool>,
    /// The picker's cycled `store` row (T12): `inherit` never composes
    /// a field (the layers and `resolved_store()` decide); `host`/
    /// `baked` override the merge for this run, `config::Store`'s own
    /// spellings. TUI-only like `cpus` (T10).
    pub store: Option<config::Store>,
    /// The `--session NAME` flag (workspace.md D1): select clone mode
    /// — the named session's clone at `<repo>.mysbx/clones/NAME` is
    /// the workspace of this run, bound rw at the repo's own path
    /// while the host repo is not mounted at all (D3). `None` means
    /// the live mode, the default — and there is NO TOML surface for
    /// it (D1): the flag is the whole switch.
    pub session: Option<String>,
    /// The `--sidecar <path>` override (cli.md D30): the sidecar
    /// directory of THIS invocation, replacing the derived
    /// `<repo>.mysbx` sibling — the repository itself is still the
    /// one the cwd resolves to, and nothing downstream knows which of
    /// the two produced the sidecar. The raw spelling as typed; the
    /// pipeline resolves it with the same treatment as a `--ro`/`--rw`
    /// path (D16/D8) and re-runs the git-metadata guard's sidecar half
    /// against it. `None` means the flag was not given and the
    /// sidecar is derived, as always. Bare form and `run` only —
    /// every other verb refuses the flag, and so does once-mode.
    pub sidecar: Option<String>,
    /// The `--config <path>` override (cli.md D31): the file whose
    /// parsed layer REPLACES the sidecar layer of THIS invocation —
    /// the sidecar itself (state, clones, result.json, the ssh
    /// keypair) stays the derived or `--sidecar`-named one, only the
    /// configuration comes from the named file. The raw spelling as
    /// typed; the pipeline resolves it like a `--ro`/`--rw` path
    /// (D16/D8), refuses a file inside the repo (config.md D3) and
    /// uses it in place of `<sidecar>/config.toml` for the layer
    /// load. `None` means the flag was not given. Bare form and
    /// `run` only — every other verb refuses the flag, and so does
    /// once-mode.
    pub config: Option<String>,
    /// The `--accept-repo-config` flag: the non-interactive answer of
    /// the in-repo config acceptance gate (repoconfig) — accept
    /// `<repo>/.mysbx/config.toml` as it stands and record its
    /// sha256 in the sidecar, so later runs use the config until it
    /// changes again. Parsed exactly where `--config` is (before the
    /// verb; bare form and `run`); refused by once-mode, whose temp
    /// sidecar has no next run to carry an acceptance.
    pub accept_repo_config: bool,
    /// The `--detach` flag (docs/design/detach.md B2, cli.md D21):
    /// start the bare form's run under a host-side `dtach` master
    /// and return once the sandbox runs (B4). Bare form only — with
    /// any verb it is a usage error, and a detached one-shot is not
    /// decided here (B2's `run -- CMD` row). Not valid inside a
    /// detached run (`MYSBX_DETACHED` is set): the inner invocation
    /// is the run, not a launcher of another one.
    pub detach: bool,
    /// The `--detachable` flag (detach.md B2): the "start working
    /// now, detach later" composition `--detach && attach` under
    /// one lock (dispatched as [`RunMode::Detachable`]). The
    /// session picker's T14 row composes it too — the attach-the-
    /// terminal shape only, never `--detach` (B2: the two are two
    /// ways to start ONE detached run, never both).
    pub detachable: bool,
}

impl Flags {
    fn any(&self) -> bool {
        self.dry_run || self.verbose || !self.ro.is_empty() || !self.rw.is_empty()
    }

    /// Set the backend, checking the one-run rule first: a backend
    /// was already selected — by the long form or by a shorthand —
    /// is a usage error naming BOTH spellings (bd myconfig-6tt:
    /// never silently last-wins, like every repeated flag, D5).
    /// `previous` is the flag the earlier selection was typed with,
    /// `usage` the line the refusal ends with (the bare form points
    /// at `--help`, the `run` form at its usage line).
    fn set_backend(
        &mut self,
        name: &str,
        flag: &str,
        previous: Option<&str>,
        where_: &str,
        usage: &str,
    ) -> Result<(), i32> {
        if let Some(previous_flag) = previous {
            if previous_flag == flag {
                eprintln!("mysbx: repeated flag: {flag}");
            } else {
                eprintln!(
                    "{where_}: {flag} selects the backend `{name}`, but {previous_flag} already selected `{}`",
                    self.backend.as_deref().unwrap_or("")
                );
                eprintln!("  one run starts exactly one backend — pick one");
            }
            eprintln!("{usage}");
            return Err(2);
        }
        self.backend = Some(name.to_string());
        Ok(())
    }

    /// Set the multiplexer, the same one-run rule as the backend
    /// (bd myconfig-6tt).
    fn set_multiplexer(
        &mut self,
        mux: config::Multiplexer,
        flag: &str,
        previous: Option<&str>,
        where_: &str,
        usage: &str,
    ) -> Result<(), i32> {
        if let Some(previous_flag) = previous {
            if previous_flag == flag {
                eprintln!("mysbx: repeated flag: {flag}");
            } else {
                eprintln!(
                    "{where_}: {flag} selects the multiplexer `{}`, but {previous_flag} already selected `{}`",
                    mux.name(),
                    self.multiplexer.map(|m| m.name()).unwrap_or("")
                );
                eprintln!("  one run starts exactly one session — pick one");
            }
            eprintln!("{usage}");
            return Err(2);
        }
        self.multiplexer = Some(mux);
        Ok(())
    }

    /// Set the agent selection, the one-run rule of the multiplexer
    /// (bd myconfig-6tt) carried over to the D32 flag: `--agent pi
    /// --pi`, `--pi --opencode`, `--agent pi --no-agent` — any two
    /// selections in one invocation are a usage error naming BOTH
    /// spellings, never a silently last-wins. `--no-agent` selects
    /// "no agent" exactly like a kind selects one, so it conflicts
    /// with a kind the same way.
    fn set_agent(
        &mut self,
        selection: AgentSelection,
        flag: &str,
        previous: Option<&str>,
        where_: &str,
        usage: &str,
    ) -> Result<(), i32> {
        if let Some(previous_flag) = previous {
            if previous_flag == flag {
                eprintln!("mysbx: repeated flag: {flag}");
            } else {
                eprintln!(
                    "{where_}: {flag} selects {}, but {previous_flag} already selected {}",
                    match &selection {
                        AgentSelection::Kind(kind) => format!("the agent `{kind}`"),
                        AgentSelection::None => "no agent".to_owned(),
                    },
                    self.agent
                        .as_ref()
                        .map(|a| match a {
                            AgentSelection::Kind(kind) => format!("the agent `{kind}`"),
                            AgentSelection::None => "no agent".to_owned(),
                        })
                        .unwrap_or_default()
                );
                eprintln!("  one run starts exactly one agent — pick one");
            }
            eprintln!("{usage}");
            return Err(2);
        }
        self.agent = Some(selection);
        Ok(())
    }

    /// The flag named in the "not valid with `<verb>`" usage error —
    /// whichever was set, `--dry-run` first (it is the older, more
    /// dangerous-sounding promise), then `--verbose`, then the run-
    /// scoped `--ro`/`--rw`. `--multiplexer` is not listed:
    /// it is run-scoped, not a promise about the output, and the
    /// refusal names the flags that are.
    fn first_name(&self) -> &'static str {
        if self.dry_run {
            "--dry-run"
        } else if self.verbose {
            "--verbose"
        } else if !self.ro.is_empty() {
            "--ro"
        } else {
            "--rw"
        }
    }

    /// The run-scoped flag named in the dispatcher's verb refusal —
    /// `--multiplexer` first (it is the older flag), then `--backend`,
    /// then the first `--ro`/`--rw` addition, then `--timeout`/`--result`.
    /// `--timeout`
    /// and `--result` are parsed here so they follow the one position
    /// rule of D10 (before the verb and after it, for `run` only), and
    /// the dispatcher names whichever was set when another verb is
    /// typed with them.
    fn first_run_scoped_name(&self) -> &'static str {
        if self.multiplexer.is_some() {
            "--multiplexer"
        } else if self.agent.is_some() {
            "--agent"
        } else if self.backend.is_some() {
            "--backend"
        } else if self.session.is_some() {
            "--session"
        } else if self.sidecar.is_some() {
            "--sidecar"
        } else if self.config.is_some() {
            "--config"
        } else if self.accept_repo_config {
            "--accept-repo-config"
        } else if !self.ro.is_empty() {
            "--ro"
        } else if !self.rw.is_empty() {
            "--rw"
        } else if self.timeout.is_some() {
            "--timeout"
        } else if self.detach {
            "--detach"
        } else if self.detachable {
            "--detachable"
        } else {
            "--result"
        }
    }
}

/// Split the leading global flags off the argument list. They may appear
/// in any order but never twice: a repeated flag is a typo, not an
/// intensifier, and staying strict keeps the surface honest (D5: the
/// parser is hand-written, so every accepted spelling is a deliberate
/// one). Returns the exit code of the usage error on rejection.
///
/// `--multiplexer` takes its value from the following argument and is
/// accepted here only BEFORE the subcommand — the same position rule
/// as `--dry-run`/`--verbose` (D10), so one rule governs all three
/// (D14). An unknown multiplexer spelling is a usage error (`2`, D8):
/// the command line is wrong, not the world it names.
#[cfg(test)]
fn split_global_flags(args: &[String]) -> Result<(Flags, &[String]), i32> {
    split_global_flags_traced(args).map(|(flags, _, rest)| (flags, rest))
}

/// The spelling that made the backend selection of
/// [`split_global_flags_traced`] — long form or `--<value>` shorthand
/// as typed (bd myconfig-6tt). The dispatcher threads it into
/// `run_command` so the one-run conflict rule names BOTH flags
/// exactly, even when they sit in different positions.
#[derive(Debug, Clone, Default)]
struct Selections {
    backend: Option<String>,
}

fn split_global_flags_traced(args: &[String]) -> Result<(Flags, Selections, &[String]), i32> {
    let mut flags = Flags::default();
    // The flag spellings that made the two selections — the conflict
    // message of `set_backend`/`set_multiplexer` names the earlier
    // one as typed, long form or shorthand (bd myconfig-6tt).
    let mut backend_set_by: Option<String> = None;
    let mut mux_set_by: Option<String> = None;
    let mut agent_set_by: Option<String> = None;
    let mut rest = args;
    while let Some((first, tail)) = rest.split_first() {
        match first.as_str() {
            "--dry-run" => {
                if flags.dry_run {
                    eprintln!("mysbx: repeated flag: --dry-run");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.dry_run = true;
            }
            "--verbose" => {
                if flags.verbose {
                    eprintln!("mysbx: repeated flag: --verbose");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.verbose = true;
            }
            "--multiplexer" => {
                if mux_set_by.as_deref() == Some("--multiplexer") {
                    eprintln!("mysbx: repeated flag: --multiplexer");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --multiplexer requires a value");
                        eprintln!(
                            "  one of: {}",
                            config::Multiplexer::NAMES
                                .iter()
                                .map(|n| format!("`{n}`"))
                                .collect::<Vec<_>>()
                                .join(" ")
                        );
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                let mux = match config::Multiplexer::parse_cli(value) {
                    Ok(m) => m,
                    Err(msg) => {
                        eprintln!("mysbx: {msg}");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                // The one-run rule spans the long form and the
                // `--<mux>` shorthands (bd myconfig-6tt): any two
                // selections in one invocation are a usage error
                // naming both, never a silently last-wins.
                flags.set_multiplexer(
                    mux,
                    "--multiplexer",
                    mux_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                mux_set_by = Some("--multiplexer".to_string());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            first
                if first.starts_with("--") && config::Multiplexer::NAMES.contains(&&first[2..]) =>
            {
                // bd myconfig-6tt: the `--<mux>` shorthands of the
                // D14 flag — `--tmux`, `--workmux`, `--herdr`,
                // `--aoe`, `--orca`, `--none` == `--multiplexer
                // <mux>`. Pure aliases: they parse into the SAME
                // `Flags::multiplexer` field with the same closed
                // set (`config::Multiplexer::NAMES` — iterated, never
                // re-listed), so every later rule — the bare-form
                // position rule, the dispatcher's verb refusals, the
                // pipeline's application — governs them unchanged.
                let mux = config::Multiplexer::parse_cli(&first[2..])
                    .expect("the arm matched a NAME, so parse_cli accepts it");
                flags.set_multiplexer(
                    mux,
                    first,
                    mux_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                mux_set_by = Some(first.to_string());
            }
            "--agent" => {
                if agent_set_by.as_deref() == Some("--agent") {
                    eprintln!("mysbx: repeated flag: --agent");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --agent requires a value");
                        eprintln!("  one of: {}", pinned_agent_names().join(" "));
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                match parse_agent_kind(value, "--agent", "try `mysbx --help`") {
                    Ok(kind) => flags.set_agent(
                        AgentSelection::Kind(kind),
                        "--agent",
                        agent_set_by.as_deref(),
                        "mysbx",
                        "try `mysbx --help`",
                    )?,
                    Err(code) => return Err(code),
                }
                agent_set_by = Some("--agent".to_string());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            "--no-agent" => {
                flags.set_agent(
                    AgentSelection::None,
                    "--no-agent",
                    agent_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                agent_set_by = Some("--no-agent".to_string());
            }
            first
                if first.starts_with("--")
                    && pinned_agent_names().iter().any(|n| n == &first[2..]) =>
            {
                // The `--<kind>` shorthands of the D32 flag, validated
                // against the pinned `MYSBX_AGENT_NAMES` — the same
                // alias pattern as the multiplexer's (bd
                // myconfig-6tt): they parse into the SAME
                // `Flags::agent` field, so every later rule — the
                // verb refusals, the pipeline's application — governs
                // them unchanged. The arm sits AFTER the multiplexer
                // shorthand arm, so a name the registries share can
                // never shadow one (the Nix layer asserts no
                // collision with the reserved words, this is the
                // runtime half of that contract).
                let kind = first[2..].to_string();
                flags.set_agent(
                    AgentSelection::Kind(kind.clone()),
                    first,
                    agent_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                agent_set_by = Some(first.to_string());
            }
            "--ro" | "--rw" => {
                // cli.md D16: a value-taking, REPEATABLE run flag. The
                // same three-path spellings as a `[[mounts]]` path
                // (D8) are accepted — absolute, `~/…` and relative
                // (resolved against the cwd later, by the pipeline
                // that knows it). A `~` that is not the `~/` prefix
                // cannot be resolved by anything, so it is the
                // parser's own refusal like it is the config
                // parser's; everything else is resolved — and
                // existence-checked — by `resolve_cli_path`.
                let flag = first.as_str();
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: {flag} requires a path");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                if value.is_empty() {
                    eprintln!("mysbx: {flag} must not be empty");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                if value.starts_with('~') && !value.starts_with("~/") {
                    eprintln!("mysbx: {flag}: only the `~/` prefix is supported, not `~` alone or `~user`: `{value}`");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                if flag == "--ro" {
                    flags.ro.push(value.clone());
                } else {
                    flags.rw.push(value.clone());
                }
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            "--backend" => {
                // bd myconfig-veg: the backend of THIS run (cli.md
                // D18). A value-taking, run-scoped flag like
                // `--multiplexer`/`--session`: before the verb here,
                // accepted again after `run` by `run_command`, refused
                // elsewhere by the dispatcher. The VALUE is not
                // validated here: the pipeline's backend check (step
                // 4) owns the accepted set and refuses an unknown
                // name as a run refusal (`70`), listing the valid
                // ones — the command line is fine, the backend it
                // names does not exist. A missing value is still a
                // usage error (`2`), like every value-taking flag.
                if flags.backend.is_some() && backend_set_by.as_deref() == Some("--backend") {
                    eprintln!("mysbx: repeated flag: --backend");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!(
                            "mysbx: --backend requires a value — one of: {}",
                            doctor::BACKENDS
                                .iter()
                                .map(|n| format!("`{n}`"))
                                .collect::<Vec<_>>()
                                .join(", ")
                        );
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                flags.set_backend(
                    value,
                    "--backend",
                    backend_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                backend_set_by = Some("--backend".to_string());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            first if first.starts_with("--") && doctor::BACKENDS.contains(&&first[2..]) => {
                // bd myconfig-6tt: the `--<backend>` shorthands of the
                // D18 flag — `--bubblewrap`, `--podman-gvisor`,
                // `--nono`, `--podman-krun`, `--krun` == `--backend
                // <name>`. Pure aliases into the SAME
                // `Flags::backend` field; the accepted names iterate
                // `doctor::BACKENDS` (the same set the pipeline
                // enforces), so a value arriving by shorthand can
                // never be an unknown one. The conflict rule spans
                // both spellings (see `set_backend`).
                flags.set_backend(
                    &first[2..],
                    first,
                    backend_set_by.as_deref(),
                    "mysbx",
                    "try `mysbx --help`",
                )?;
                backend_set_by = Some(first.to_string());
            }
            "--session" => {
                // workspace.md D1/D2: `--session NAME` selects clone
                // mode for this run. The value is validated HERE, at
                // parse time — a bad NAME grammar is a usage error
                // (D2: "anything else is a usage error at parse
                // time, cli.md D8, like every schema edge") — so no
                // run form can reach the pipeline with a name that
                // could ever become a path component. Not
                // repeatable: a repeated flag is a typo (D5), and
                // two sessions in one run is not a thing — the flag
                // names THE workspace of the run.
                if flags.session.is_some() {
                    eprintln!("mysbx: repeated flag: --session");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --session requires a name");
                        eprintln!("  the grammar is [A-Za-z0-9][A-Za-z0-9._-]{{0,63}} — no slashes, no leading dot");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                if !session::valid_name(value) {
                    eprintln!("mysbx: --session: invalid session name `{value}`");
                    eprintln!("  the grammar is [A-Za-z0-9][A-Za-z0-9._-]{{0,63}} — no slashes, no leading dot");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.session = Some(value.clone());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            "--sidecar" => {
                // cli.md D30: the sidecar directory of THIS
                // invocation, overriding the derived `<repo>.mysbx`
                // sibling. The same value treatment as `--ro`/`--rw`
                // (D16): the three path spellings — absolute, `~/…`
                // and relative to the cwd — resolved and
                // canonicalized by the pipeline, which knows the home;
                // a `~` that is not the `~/` prefix is the parser's
                // own refusal. Not repeatable (D5): one run has
                // exactly one sidecar.
                if flags.sidecar.is_some() {
                    eprintln!("mysbx: repeated flag: --sidecar");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --sidecar requires a path");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                if value.is_empty() {
                    eprintln!("mysbx: --sidecar must not be empty");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                if value.starts_with('~') && !value.starts_with("~/") {
                    eprintln!("mysbx: --sidecar: only the `~/` prefix is supported, not `~` alone or `~user`: `{value}`");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.sidecar = Some(value.clone());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            "--config" => {
                // cli.md D31: the config file whose layer replaces the
                // sidecar layer of THIS invocation. The same value
                // treatment as `--sidecar` (D30): the three path
                // spellings — absolute, `~/…` and relative to the cwd —
                // resolved and canonicalized by the pipeline, which
                // knows the home; a `~` that is not the `~/` prefix is
                // the parser's own refusal. Not repeatable (D5): one
                // run has exactly one sidecar layer, wherever it is
                // read from.
                if flags.config.is_some() {
                    eprintln!("mysbx: repeated flag: --config");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --config requires a path");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                if value.is_empty() {
                    eprintln!("mysbx: --config must not be empty");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                if value.starts_with('~') && !value.starts_with("~/") {
                    eprintln!("mysbx: --config: only the `~/` prefix is supported, not `~` alone or `~user`: `{value}`");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.config = Some(value.clone());
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            "--accept-repo-config" => {
                // The acceptance gate's one-shot answer (repoconfig):
                // accept the in-repo `<repo>/.mysbx/config.toml` as it
                // stands — the gate records its sha256 in the sidecar.
                // The same position rule as `--config` (before the
                // verb, and after it for `run`).
                if flags.accept_repo_config {
                    eprintln!("mysbx: repeated flag: --accept-repo-config");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.accept_repo_config = true;
            }
            "--result" => {
                // bd myconfig-0ql (the D8/D17 extension): the run mode
                // itself, so it follows the one position rule of D10 —
                // before the verb and after it for `run`, refused for
                // every other verb by the dispatcher.
                if flags.result {
                    eprintln!("mysbx: repeated flag: --result");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.result = true;
            }
            "--detach" => {
                // detach.md B2: the bare form starts its run under a
                // host-side dtach master. A bare boolean flag, not
                // repeatable — a repeated flag is a typo (D5), and one
                // run is started detached or not, never twice.
                if flags.detach {
                    eprintln!("mysbx: repeated flag: --detach");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.detach = true;
            }
            "--detachable" => {
                // detach.md B2: the "start working now, detach later"
                // form. Parsed — and refused by the dispatcher with
                // the bead that implements it (bd myconfig-7ioq.5) —
                // so the flag is never silently accepted and ignored.
                // Not repeatable, like `--detach` (D5).
                if flags.detachable {
                    eprintln!("mysbx: repeated flag: --detachable");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                flags.detachable = true;
            }
            "--timeout" => {
                // The budget of a `--result` run, the same position
                // rule as `--result` (bd myconfig-0ql). A repeated
                // flag is a typo (D5), a bad value is a usage error —
                // the command line is wrong, not the world it names
                // (D8).
                if flags.timeout.is_some() {
                    eprintln!("mysbx: repeated flag: --timeout");
                    eprintln!("try `mysbx --help`");
                    return Err(2);
                }
                let value = match tail.split_first() {
                    Some((v, _)) => v,
                    None => {
                        eprintln!("mysbx: --timeout requires a positive whole number of seconds");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                };
                flags.timeout = Some(match value.parse::<u64>() {
                    Ok(secs) if secs > 0 => secs,
                    _ => {
                        eprintln!("mysbx: --timeout requires a positive whole number of seconds, got `{value}`");
                        eprintln!("try `mysbx --help`");
                        return Err(2);
                    }
                });
                // The value argument is consumed with the flag.
                rest = tail.split_first().map(|(_, t)| t).unwrap_or(&[]);
                continue;
            }
            _ => break,
        }
        rest = tail;
    }
    Ok((
        flags,
        Selections {
            backend: backend_set_by,
        },
        rest,
    ))
}

/// The `--verbose` refusal of the handoff verbs (workspace.md D6):
/// they start no sandbox, so there is no run report to print — the
/// same reason `init`/`help` reject the flag (cli.md D10), with the
/// verb named like every other flag/verb refusal.
fn reject_verbose(verb: &str) -> i32 {
    eprintln!("mysbx: --verbose is not valid with `{verb}`");
    if verb == "session" || verb == "worktree" {
        eprintln!("  it reports a run's configuration — the {verb} verbs start no sandbox");
    } else if verb == "status" {
        eprintln!("  it reports a run's configuration — status starts no sandbox");
    } else {
        eprintln!("  it reports a run's configuration — a handoff starts no sandbox");
    }
    eprintln!("try `mysbx --help`");
    2
}

/// `mysbx run [--dry-run] [--verbose] -- CMD...` — parse the `run`
/// arguments and hand the payload to the same pipeline as the bare form
/// (spec "Watch out": one code path, two entry points).
///
/// Everything after `--` is the payload, verbatim — including things that
/// look like flags (cli.md D4). The global flags are accepted before `--`
/// only; `run` without `--` or without a command is a usage error (`2`),
/// not an empty sandbox.
fn run_command(global: Flags, selections: &Selections, args: &[String]) -> i32 {
    let mut flags = global;
    // The structured-result mode (bd myconfig-0ql, the D8/D17
    // extension): `--result` asks for a waited run that records its
    // outcome in the sidecar's `result.json`, `--timeout <seconds>`
    // bounds it. Both are `run`-only — the bare form is interactive,
    // nobody consumes its result — so they are parsed here too, in the
    // same position rule as the flags D10 already accepts after the
    // verb, and refused everywhere else by the dispatcher (never
    // accept-and-ignore: an operator typing `mysbx --result` must
    // learn the flag does not do that for a shell).
    let mut idx = 0;
    // The same spelling trackers as `split_global_flags` (bd
    // myconfig-6tt): the after-verb spellings merge with the
    // before-verb ones into the same conflict rule — one invocation,
    // one selection, both spellings named.
    let mut backend_set_by = selections.backend.clone();
    while let Some(arg) = args.get(idx) {
        match arg.as_str() {
            "--dry-run" => {
                flags.dry_run = true;
                idx += 1;
            }
            "--verbose" => {
                flags.verbose = true;
                idx += 1;
            }
            "--result" => {
                if flags.result {
                    eprintln!("mysbx run: repeated flag: --result");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                flags.result = true;
                idx += 1;
            }
            "--timeout" => {
                if flags.timeout.is_some() {
                    eprintln!("mysbx run: repeated flag: --timeout");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --timeout requires a number of seconds");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                flags.timeout = Some(match value.parse::<u64>() {
                    Ok(secs) if secs > 0 => secs,
                    _ => {
                        eprintln!("mysbx run: --timeout requires a positive whole number of seconds, got `{value}`");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                });
                idx += 2;
            }
            "--multiplexer" => {
                // cli.md D11/D14: `run -- CMD` never starts a session, so
                // there is no interactive payload for the flag to select —
                // accept-and-ignore would let an operator believe the
                // one-shot ran inside a session it did not.
                eprintln!("mysbx run: --multiplexer is not valid with `run`");
                eprintln!("  it selects the interactive payload only: `mysbx --multiplexer <mux>` starts the session");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
            arg if arg.starts_with("--") && config::Multiplexer::NAMES.contains(&&arg[2..]) => {
                // bd myconfig-6tt: the `--<mux>` shorthands get the
                // SAME refusal as the long form (D11) — a one-shot
                // starts no session, whichever spelling named one.
                eprintln!("mysbx run: {arg} is not valid with `run`");
                eprintln!("  it is the shorthand of `--multiplexer {}`, which selects the interactive payload only:",
                    &arg[2..]);
                eprintln!("  `mysbx {arg}` starts the session");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
            "--agent" => {
                // config.md D32 (bd myconfig-fv4h): the one-shot's twin
                // of the multiplexer refusal above — `run -- CMD`
                // starts no agent, so accept-and-ignore would let an
                // operator believe the one-shot started one.
                eprintln!("mysbx run: --agent is not valid with `run`");
                eprintln!("  it selects the interactive session's agent only: `mysbx --agent <kind>` starts the session");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
            "--no-agent" => {
                eprintln!("mysbx run: --no-agent is not valid with `run`");
                eprintln!("  it selects the interactive session's agent only: `mysbx --no-agent` starts the session without one");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
            arg if arg.starts_with("--") && pinned_agent_names().iter().any(|n| n == &arg[2..]) => {
                // The `--<kind>` shorthands get the SAME refusal (D32)
                // — a one-shot starts no agent, whichever spelling
                // named one.
                eprintln!("mysbx run: {arg} is not valid with `run`");
                eprintln!("  it is the shorthand of `--agent {}`, which selects the interactive session's agent only:",
                    &arg[2..]);
                eprintln!("  `mysbx {arg}` starts the session");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
            "--backend" => {
                // bd myconfig-veg: the same flag after the verb, the
                // same one position rule as `--ro`/`--rw` (cli.md
                // D18) — one rule for every run-scoped flag, both
                // spellings one run. Not repeatable: a repeated flag
                // is a typo (D5), and one run starts exactly one
                // backend.
                if flags.backend.is_some() && backend_set_by.as_deref() == Some("--backend") {
                    eprintln!("mysbx run: repeated flag: --backend");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!(
                            "mysbx run: --backend requires a value — one of: {}",
                            doctor::BACKENDS
                                .iter()
                                .map(|n| format!("`{n}`"))
                                .collect::<Vec<_>>()
                                .join(", ")
                        );
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                if let Err(code) = flags.set_backend(
                    &value,
                    "--backend",
                    backend_set_by.as_deref(),
                    "mysbx run",
                    &format!("usage: {RUN_USAGE}"),
                ) {
                    return code;
                }
                backend_set_by = Some("--backend".to_string());
                idx += 2;
            }
            arg if arg.starts_with("--") && doctor::BACKENDS.contains(&&arg[2..]) => {
                // bd myconfig-6tt: the `--<backend>` shorthands after
                // the verb — the same position rule the long form
                // follows (D18), the same conflict rule across both
                // spellings and both positions (one run, one
                // backend).
                if let Err(code) = flags.set_backend(
                    &arg[2..],
                    arg,
                    backend_set_by.as_deref(),
                    "mysbx run",
                    &format!("usage: {RUN_USAGE}"),
                ) {
                    return code;
                }
                backend_set_by = Some(arg.to_string());
                idx += 1;
            }
            "--ro" => {
                // cli.md D16: the additions are run flags, so `run`
                // accepts them too — the same one pipeline runs both
                // forms. Repeatable, like the bare form.
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --ro requires a path");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                flags.ro.push(value);
                idx += 2;
            }
            "--rw" => {
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --rw requires a path");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                flags.rw.push(value);
                idx += 2;
            }
            "--session" => {
                // workspace.md D1: the same flag after the verb, the
                // same position rule as `--ro`/`--rw` (D10/D16) — one
                // rule for every run-scoped flag, both spellings one
                // run. The grammar refusal is identical to the one
                // before the verb.
                if flags.session.is_some() {
                    eprintln!("mysbx run: repeated flag: --session");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --session requires a name");
                        eprintln!("  the grammar is [A-Za-z0-9][A-Za-z0-9._-]{{0,63}} — no slashes, no leading dot");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                if !session::valid_name(&value) {
                    eprintln!("mysbx run: --session: invalid session name `{value}`");
                    eprintln!("  the grammar is [A-Za-z0-9][A-Za-z0-9._-]{{0,63}} — no slashes, no leading dot");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                flags.session = Some(value);
                idx += 2;
            }
            "--sidecar" => {
                // cli.md D30: the same flag after the verb, the same
                // position rule as `--ro`/`--rw` (D10/D16) — one rule
                // for every run-scoped flag, both spellings one run.
                // Not repeatable in EITHER position (D5); the `~`
                // grammar refusal is identical to the one before the
                // verb.
                if flags.sidecar.is_some() {
                    eprintln!("mysbx run: repeated flag: --sidecar");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --sidecar requires a path");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                if value.is_empty() {
                    eprintln!("mysbx run: --sidecar must not be empty");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                if value.starts_with('~') && !value.starts_with("~/") {
                    eprintln!("mysbx run: --sidecar: only the `~/` prefix is supported, not `~` alone or `~user`: `{value}`");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                flags.sidecar = Some(value);
                idx += 2;
            }
            "--config" => {
                // cli.md D31: the same flag after the verb, the same
                // position rule as `--sidecar` (D30/D10/D16) — one rule
                // for every run-scoped flag, both spellings one run.
                // Not repeatable in EITHER position (D5); the `~`
                // grammar refusal is identical to the one before the
                // verb.
                if flags.config.is_some() {
                    eprintln!("mysbx run: repeated flag: --config");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                let value = match args.get(idx + 1) {
                    Some(v) => v.clone(),
                    None => {
                        eprintln!("mysbx run: --config requires a path");
                        eprintln!("usage: {RUN_USAGE}");
                        return 2;
                    }
                };
                if value.is_empty() {
                    eprintln!("mysbx run: --config must not be empty");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                if value.starts_with('~') && !value.starts_with("~/") {
                    eprintln!("mysbx run: --config: only the `~/` prefix is supported, not `~` alone or `~user`: `{value}`");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                flags.config = Some(value);
                idx += 2;
            }
            "--accept-repo-config" => {
                // The same flag after the verb, the same position
                // rule as `--config` (D30/D10/D16). Not repeatable in
                // EITHER position (D5).
                if flags.accept_repo_config {
                    eprintln!("mysbx run: repeated flag: --accept-repo-config");
                    eprintln!("usage: {RUN_USAGE}");
                    return 2;
                }
                flags.accept_repo_config = true;
                idx += 1;
            }
            "--" => {
                idx += 1;
                break;
            }
            other => {
                eprintln!("mysbx run: unexpected argument: {other}");
                eprintln!("usage: {RUN_USAGE}");
                return 2;
            }
        }
    }
    let cmd = &args[idx..];
    if cmd.is_empty() {
        eprintln!("mysbx run: no command given after `--`");
        eprintln!("usage: {RUN_USAGE}");
        return 2;
    }
    // The once gate runs a SECOND time here (cli.md D22): the
    // run-only flags parsed AFTER the verb (`--result`,
    // `--timeout`, `--session`) were not on the command line when
    // [`run`]'s first pass refused the once forms, so this run's own
    // parse result must pass the same gate before the pipeline
    // starts. `rest` is the verb-less tail — the gate only looks at
    // its first word, and the verb is known here.
    if once::active() {
        if let Some(code) = once_gate(&flags, &[]) {
            return code;
        }
    }
    // A timeout without the result mode is the one combination the
    // flags allow syntactically but cannot act on: a plain run ends
    // in an `exec`, there is no mysbx left to enforce a budget. It
    // is a usage error (the command line promises a behaviour no
    // form of this invocation has), not a runtime failure.
    if flags.timeout.is_some() && !flags.result {
        eprintln!("mysbx run: --timeout is not valid without --result");
        eprintln!(
            "  a plain run ends in an exec — the payload's code propagates and no budget can apply"
        );
        eprintln!("usage: {RUN_USAGE}");
        return 2;
    }
    let mode = if once::active() {
        RunMode::Once
    } else if flags.result {
        RunMode::Result
    } else {
        RunMode::Exec
    };
    sandbox(flags, bwrap::Payload::Command(cmd.to_vec()), mode)
}

/// The usage line every `run` error prints — the run flags of D8's
/// extension included, so an operator reading a refusal sees the full
/// accepted set without opening the help (the same pairing rule
/// usage.txt follows, D5).
const RUN_USAGE: &str =
    "mysbx run [--dry-run] [--verbose] [--result] [--timeout <seconds>] [--backend <name>] [--session <name>] [--sidecar <path>] [--ro <path>]... [--rw <path>]... -- COMMAND...";

/// How a sandbox run hands the terminal — and the exit code — over
/// (cli.md D8/D17): exec, or wait-and-record.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum RunMode {
    /// The default: `exec` the backend argv, the payload's own exit
    /// code propagates unchanged.
    Exec,
    /// `run --result`: spawn the backend, wait (bounded by
    /// `Flags::timeout`), record the outcome in the sidecar's
    /// `result.json` and exit by the interpreted contract.
    Result,
    /// `--detach`, the OUTER mysbx (docs/design/detach.md B4): the
    /// whole pipeline as a pre-flight — every refusal in the
    /// foreground, no side effects — then the registry, the
    /// workspace lock and the `dtach` launch, handed to
    /// `detach::launch_outer`.
    Detached,
    /// `--detachable`, the outer of the composition form (detach.md
    /// B2/B4): the same pre-flight, launch and handshake as
    /// [`RunMode::Detached`], except the Running handshake execs
    /// `dtach -a` — the "start working now, detach later" form, the
    /// exact composition `--detach && attach` under one lock (B6).
    Detachable,
    /// The INNER mysbx of a detached run (detach.md B4): the dtach
    /// child under `MYSBX_DETACHED`. The pipeline runs for real —
    /// clone creation, waypipe client, git trust, staging — and the
    /// backend is spawned and waited for (not exec'd), so the run's
    /// outcome is recorded in the registry state file (B5) and the
    /// per-run host state is cleaned up after it.
    DetachedInner,
    /// Once-mode (`mysbx-once`, cli.md D22): the whole pipeline with
    /// the sidecar and worktrees redirected at a TEMP ROOT, and the
    /// backend spawned and WAITED for (not exec'd) so the temp root
    /// can be torn down after the payload — the data-loss guard, the
    /// host-repo worktree prune and the removal — before exiting
    /// with the payload's own code (D8 unchanged).
    Once,
}

/// `mysbx gui ARG...` — start the terminal emulator and run `mysbx`
/// (the same executable) inside it, from the current directory, with
/// `ARG...` passed verbatim (cli.md D15).
///
/// The argv built here is the TERMINAL's, not the sandbox's: the inner
/// `mysbx` builds the sandbox argv itself, so the outer invocation takes
/// no global flags — a `--dry-run` before `gui` is rejected by the
/// dispatcher, and everything after the verb is passed through
/// unparsed (the same rule `--` gives `run`, D4 — including flags the
/// inner invocation understands, like `--multiplexer`).
///
/// The terminal is pinned by the Nix wrapper as `MYSBX_TERMINAL`
/// (the `alacritty` of `myconfig.ai.mysbx.terminal.package`); the
/// `alacritty` fallback keeps a plain `cargo run` working unwrapped,
/// like `MYSBX_BWRAP`'s `bwrap` fallback. `--working-directory`,
/// `--hold` and `--command` are alacritty's own options — the terminal
/// is a GUI program, so this is one place the crate knowingly names
/// another program's command line rather than re-exec'ing itself.
/// `--hold` keeps the window open after the inner mysbx exits, so the
/// log it printed stays readable instead of vanishing with the window.
/// The window does not go silent either: the inner invocation is wrapped
/// in a shell ([`gui_final_message_argv`]) that prints a last line naming
/// the exit status once the sandbox is gone — with `--hold` that line is
/// what tells the operator the run ended by itself and the window may be
/// closed (no message at all means the window's shell is still in it).
///
/// That wrapping shell is `MYSBX_GUI_SHELL` (a POSIX `sh` from the
/// wrapper's own closure), NOT `MYSBX_SHELL`: the latter is the sandbox
/// PAYLOAD shell, which is the host's own shell — fish on myconfig
/// hosts. A fish cannot run the POSIX script below at all (`status=$?`
/// is a syntax error there), so reusing the payload pin for it breaks
/// `gui` on exactly the hosts whose payload the pin exists for.
///
/// The `gui` form waits for neither the sandbox nor the terminal: it
/// forks ([`gui_detached`]) and the parent returns as soon as the
/// window was started — detached like `mysbx gui & disown`. Only a
/// terminal that cannot be started at all is reported synchronously
/// (`1`), naming it; one that starts and fails afterwards is as silent
/// as the `& disown` form.
fn gui(flags: Flags, args: &[String]) -> i32 {
    // The dispatcher's `gui` arm sits BEFORE the generic `flags.any()`
    // arm on purpose: `gui` owns its refusal message, because unlike
    // `init`/`edit` there IS a position where the flags are valid —
    // after the verb, passed to the inner invocation. The hint says
    // so instead of the generic "not valid with `gui`" wording.
    if flags.any() {
        eprintln!(
            "mysbx gui: {} is not valid before `gui`",
            flags.first_name()
        );
        eprintln!("  pass flags after the verb instead: `mysbx gui --dry-run`");
        eprintln!("usage: mysbx gui [ARG...] — start mysbx in a terminal window");
        return 2;
    }
    let terminal = env_or("MYSBX_TERMINAL", "alacritty");
    // The inner mysbx is THIS mysbx: `current_exe` (never argv[0], which
    // a wrapper or symlink can change to name something else) resolves
    // the real binary — under Nix, the wrapped store path with its
    // `MYSBX_*` pins, so the sandbox the window opens is the one the
    // operator configured.
    let self_exe = match std::env::current_exe() {
        Ok(p) => p.to_string_lossy().into_owned(),
        Err(e) => {
            eprintln!("mysbx gui: cannot locate my own executable: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    let cwd = match std::env::current_dir() {
        Ok(d) => d.to_string_lossy().into_owned(),
        Err(e) => {
            eprintln!("mysbx gui: cannot determine current directory: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    // The shell that runs the inner mysbx AND prints its closing
    // message: the wrapper's `MYSBX_GUI_SHELL` pin (a POSIX `sh` of the
    // mysbx closure), so the window's top-level command does not depend
    // on the host `$SHELL`; the `sh` fallback is the PATH lookup the
    // unwrapped crate makes everywhere. Deliberately NOT `MYSBX_SHELL`:
    // that pin names the payload shell (fish on myconfig hosts) and the
    // script below is POSIX.
    let shell = env_or("MYSBX_GUI_SHELL", "sh");
    let mut cmd = std::process::Command::new(&terminal);
    // Once-mode survives the re-invocation (cli.md D22): the inner
    // mysbx the window runs is located by `current_exe`, which loses
    // the `mysbx-once` argv[0] spelling — the marker carries the mode
    // instead, exactly like a test invocation does.
    if once::active() {
        cmd.env("MYSBX_ONCE", "1");
    }
    cmd.arg("--working-directory")
        .arg(&cwd)
        // `--hold` keeps the window open after the inner mysbx exits,
        // so the sandbox's own output (an interactive run's final
        // lines, a refused backend's error, the closing message below)
        // stays readable instead of vanishing with the window.
        // Alacritty's own option, like the two around it.
        .arg("--hold")
        .arg("--command")
        .args(gui_final_message_argv(&shell, &self_exe, args))
        // Detached from THIS terminal: the window opens on the desktop,
        // not as a child of the shell the command was typed in. The
        // inner mysbx is alacritty's child, and inherits its env — which
        // is what passes the wrapper's `MYSBX_*` pins through.
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null());
    gui_detached(cmd, &terminal)
}

/// The command the terminal runs: `SHELL -c SCRIPT MYSBX ARG...`. The
/// POSIX script executes the inner mysbx with the argument tail passed
/// verbatim (`"$0" "$@"` — the shell's `$0` is the inner executable, so
/// a tail entry needs no quoting of its own) and then prints the
/// closing message naming the exit status (cli.md D15).
///
/// `shell` is [`gui`]'s `MYSBX_GUI_SHELL` pin — a POSIX shell, never
/// the `MYSBX_SHELL` payload pin: see [`GUI_FINAL_MESSAGE_SCRIPT`].
///
/// The message is what makes a held window readable as FINISHED: the
/// sandbox's own payload is gone by then, and without a last line an
/// operator looks at a silent window and cannot tell a completed run
/// from a hung one. A window with no such line still has a live
/// process in it.
///
/// The inner invocation is not nested deeper than before — it is the
/// same `mysbx ARG...` the terminal ran directly, now the child of one
/// `sh` — so a multiplexer payload (`mysbx gui --multiplexer herdr`)
/// gets the same terminal and the same environment, and exits the same
/// way. The script exits with the inner status, so the terminal's exit
/// code stays the run's.
fn gui_final_message_argv(shell: &str, self_exe: &str, args: &[String]) -> Vec<String> {
    let mut argv = vec![
        shell.to_owned(),
        "-c".to_owned(),
        GUI_FINAL_MESSAGE_SCRIPT.to_owned(),
        self_exe.to_owned(),
    ];
    argv.extend(args.iter().cloned());
    argv
}

/// The body of [`gui_final_message_argv`]'s script. `$?` is the
/// payload's own code (or `128 + signal`), and `exit "$status"` keeps
/// it — the message is additive, never a replacement for the code a
/// wrapping script or a test asserts. The two branches say what an
/// operator needs to know before closing the window: whether the run
/// succeeded, and which status a failed one ended with.
///
/// POSIX on purpose, and the reason it gets its own shell pin: the
/// script runs in `MYSBX_GUI_SHELL`, which the Nix wrapper points at a
/// `sh` of the mysbx closure. Running it under `MYSBX_SHELL` would make
/// the message a casualty of the payload shell — with fish, `gui` failed
/// outright on `status=$?` before the window even started, i.e. on every
/// host whose payload is fish.
const GUI_FINAL_MESSAGE_SCRIPT: &str = concat!(
    "\"$0\" \"$@\"\n",
    "status=$?\n",
    "if [ \"$status\" -eq 0 ]; then\n",
    "printf '\\nmysbx: finished successfully — this window can be closed\\n'\n",
    "else\n",
    "printf '\\nmysbx: finished with status %s — this window can be closed\\n' \"$status\"\n",
    "fi\n",
    "exit \"$status\""
);

/// The one-byte verdicts [`gui_detached_child`] sends its parent through
/// the report pipe: the terminal was started, or a failure whose message
/// follows the byte until EOF.
const GUI_STARTED: u8 = 0;
const GUI_FAILED: u8 = 1;

/// The detach half of `mysbx gui` (cli.md D15): fork the terminal off the
/// invoking shell, exactly what `mysbx gui & disown` would give.
///
/// The parent half returns as soon as it knows whether the terminal was
/// STARTED — the shell gets its prompt back with the window open, not
/// when the window closes. The forked half ([`gui_detached_child`])
/// becomes a session leader (`setsid`, so no controlling terminal is
/// inherited), ignores `SIGHUP` (a terminal closing under the old session
/// cannot take the window with it), points its stdin/stdout/stderr at
/// `/dev/null` (the descriptors of the invoking terminal are released)
/// and then waits for the terminal the way the foreground process did
/// before the detach — the background job the shell never has to reap.
///
/// The pipe carries the launch outcome to the parent, because that one
/// failure must stay synchronous: a `$MYSBX_TERMINAL` that cannot be
/// executed is a runtime failure (`1`) naming it, reported on the
/// invoking shell's stderr. A terminal that STARTS and fails afterwards
/// (no Wayland socket, say) is silent — nobody waits for its status,
/// the same as the `& disown` form.
fn gui_detached(cmd: std::process::Command, terminal: &str) -> i32 {
    use std::io::Read;
    use std::os::unix::net::UnixStream;

    // Both opened BEFORE the fork, so the child needs nothing from the
    // allocator until its process context is reorganized — the standard
    // daemonization discipline.
    let (mut parent_end, child_end) = match UnixStream::pair() {
        Ok(pair) => pair,
        Err(e) => {
            eprintln!("mysbx gui: cannot detach: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    let null = match std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/null")
    {
        Ok(f) => f,
        Err(e) => {
            eprintln!("mysbx gui: cannot open /dev/null: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    match unsafe { libc_fork() } {
        0 => unsafe { gui_detached_child(cmd, terminal, child_end, null) },
        -1 => {
            eprintln!("mysbx gui: cannot fork to detach");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            EXIT_INFRASTRUCTURE
        }
        _ => {
            // The shell's half: NOT waiting for the child is the point —
            // it is orphaned here and reaped by init when the window
            // closes. Close OUR copy of the child's end first, so the
            // message read below sees EOF as soon as the child is done.
            drop(child_end);
            let mut status = [0u8; 1];
            match parent_end.read(&mut status) {
                Ok(1) if status[0] == GUI_STARTED => 0,
                Ok(1) => {
                    let mut msg = String::new();
                    let _ = parent_end.read_to_string(&mut msg);
                    eprintln!("mysbx gui: {}", msg.trim_end());
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    EXIT_INFRASTRUCTURE
                }
                // The child writes exactly one byte before anything
                // else; a clean EOF means it died before it could
                // report, i.e. the terminal was never started.
                Ok(_) => {
                    eprintln!(
                        "mysbx gui: the detached starter died before the terminal was started"
                    );
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    EXIT_INFRASTRUCTURE
                }
                Err(e) => {
                    eprintln!("mysbx gui: cannot detach: {e}");
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    EXIT_INFRASTRUCTURE
                }
            }
        }
    }
}

/// The detached half of [`gui_detached`], running in the forked child.
/// Never returns: it reports the launch outcome through `report`, waits
/// for the terminal (the window's lifetime is the starter's) and exits —
/// its status is observed by nobody, which is the detach.
unsafe fn gui_detached_child(
    mut cmd: std::process::Command,
    terminal: &str,
    mut report: std::os::unix::net::UnixStream,
    null: std::fs::File,
) -> ! {
    use std::io::Write;
    use std::os::unix::io::AsRawFd;

    // A new session drops the controlling terminal. `setsid` only
    // fails for a process group leader, which a fresh fork never is;
    // the SIGHUP ignore below is the second line of defense anyway.
    libc_setsid();
    // Survive the closing of the terminal the command was typed in.
    libc_signal_ignore(SIGHUP);
    // The report write below must not kill us if the parent is gone
    // already (the default action on a broken pipe would).
    libc_signal_ignore(SIGPIPE);
    // Release the invoking terminal's descriptors: the starter holds
    // no fd of the shell's terminal open, and the wait below can never
    // block on an interactive stream.
    let null_fd = null.as_raw_fd();
    libc_dup2(null_fd, 0);
    libc_dup2(null_fd, 1);
    libc_dup2(null_fd, 2);
    match cmd.spawn() {
        Ok(mut child) => {
            // The window is up: tell the parent, then keep waiting —
            // reaping the terminal is this process's one job, and it
            // makes the starter live exactly as long as the window,
            // the process `& disown` would have backgrounded.
            let _ = report.write_all(&[GUI_STARTED]);
            drop(report);
            let _ = child.wait();
            std::process::exit(0);
        }
        Err(e) => {
            let _ = report.write_all(&[GUI_FAILED]);
            let _ = report.write_all(format!("cannot start {terminal}: {e}").as_bytes());
            std::process::exit(1);
        }
    }
}

// The four libc calls of the `gui` detach, as raw externs in the
// zero-dependency style of main.rs's `signal(2)`: the crate is
// dependency-free by design (Cargo.toml), and none of these needs a
// type beyond plain integers. The signal numbers are the usual Linux
// ones (the crate targets NixOS/Linux only).
const SIGHUP: i32 = 1;
const SIGPIPE: i32 = 13;
const SIG_IGN: usize = 1;

unsafe fn libc_fork() -> i32 {
    extern "C" {
        fn fork() -> i32;
    }
    fork()
}

unsafe fn libc_setsid() -> i32 {
    extern "C" {
        fn setsid() -> i32;
    }
    setsid()
}

unsafe fn libc_signal_ignore(signum: i32) {
    #[allow(non_snake_case)]
    extern "C" {
        fn signal(signum: i32, handler: usize) -> usize;
    }
    signal(signum, SIG_IGN);
}

unsafe fn libc_dup2(from: i32, to: i32) {
    extern "C" {
        fn dup2(oldfd: i32, newfd: i32) -> i32;
    }
    dup2(from, to);
}

/// The real effective UID (libc `geteuid`) — the same zero-dependency
/// raw extern as the `gui` detach block above; the gvisor tier's
/// state.rs uses the identical idiom.
unsafe fn libc_geteuid() -> u32 {
    extern "C" {
        fn geteuid() -> u32;
    }
    geteuid()
}

/// Whether stdin is a terminal (libc `isatty`) — decides the podman
/// backend's `--tty` (bd myconfig-jho) and the attach exec's terminal
/// requirement (detach.md B2). The same zero-dependency raw extern
/// idiom as `libc_geteuid`.
pub(crate) fn stdin_is_tty() -> bool {
    extern "C" {
        fn isatty(fd: i32) -> i32;
    }
    // SAFETY: `isatty` only inspects the fd, it has no side effects.
    // The return is nonzero on a terminal — not specified to be 1.
    unsafe { isatty(0) != 0 }
}

/// The caller's terminal size, `ROWSxCOLS` (bd myconfig-a2uq): the
/// microvm-qemu guest console is the ISA 16550 serial port
/// (backends.md D9, bd myconfig-mbib), which carries NO winsize — the
/// guest ctty reports a 0x0 grid, so herdr refuses to attach and fish
/// renders blind. The pipeline reads the caller's winsize here and
/// rides it through the manifest env
/// (MYSBX_MICROVM_CONSOLE_SIZE=ROWSxCOLS); the guest init stty's the
/// console from it. `None` when no fd 0/1/2 is a sized terminal — a
/// piped run forwards no marker and the init skips its stty step.
/// The same zero-dependency raw-extern idiom as `landlock_abi`
/// (doctor.rs): TIOCGWINSZ only writes the 8-byte struct.
pub(crate) fn console_size() -> Option<String> {
    use std::os::raw::c_long;
    #[repr(C)]
    struct Winsize {
        ws_row: u16,
        ws_col: u16,
        ws_xpixel: u16,
        ws_ypixel: u16,
    }
    extern "C" {
        fn syscall(num: c_long, ...) -> c_long;
    }
    #[cfg(target_arch = "x86_64")]
    const SYS_IOCTL: c_long = 16;
    #[cfg(target_arch = "aarch64")]
    const SYS_IOCTL: c_long = 29;
    const TIOCGWINSZ: u64 = 0x5413;
    for fd in [0, 1, 2] {
        let mut ws = Winsize {
            ws_row: 0,
            ws_col: 0,
            ws_xpixel: 0,
            ws_ypixel: 0,
        };
        // SAFETY: the ioctl writes only the 8-byte struct at `ws` and
        // reads only the fd number; a non-tty fd returns -1 and writes
        // nothing.
        let rc = unsafe { syscall(SYS_IOCTL, fd as c_long, TIOCGWINSZ, &mut ws) };
        if rc == 0 && ws.ws_row > 0 && ws.ws_col > 0 {
            return Some(format!("{}x{}", ws.ws_row, ws.ws_col));
        }
    }
    None
}

/// The git trust paths of a run (bd myconfig-zj2): exactly what the
/// argv's section-5 workspace binds mount. `/*` suffix entries cover
/// git repos the workspace contains (submodules, worktree checkouts
/// under the repo root or inside the worktrees sibling); the exact
/// entries cover the worktree/gitdir tops themselves. The approved
/// git-dir list carries NO `/*` form — a gitdir is git metadata, not
/// a workspace tree to walk — but the trust file must always name
/// the paths the builder binds, so the trust never outruns a bind.
fn podman_trusted_git_paths(
    repo: &crate::repo::Repo,
    workspace: bwrap::Workspace<'_>,
) -> Result<Vec<String>, String> {
    use std::path::Path;
    let mut paths = Vec::new();
    let push = |paths: &mut Vec<String>, p: &Path| {
        let s = p.to_string_lossy().into_owned();
        if !paths.contains(&s) {
            paths.push(s.clone());
            paths.push(format!("{s}/*"));
        }
    };
    match workspace {
        bwrap::Workspace::Live => {
            // git dirs are APPROVED lists (config.md D16: every entry
            // must be approved by a trusted config layer) — the same
            // assumption the argv builder's `check_git_dir` makes
            // (the gitdirs resolve from the repo's own pointers; an
            // unapproved relation is the builder's refusal).
            push(&mut paths, &repo.root);
            for git_dir in &repo.git_dirs {
                let s = git_dir.to_string_lossy().into_owned();
                if !paths.contains(&s) {
                    paths.push(s);
                }
            }
            if let Some(worktrees) = &repo.worktrees {
                push(&mut paths, worktrees);
            }
        }
        bwrap::Workspace::Once { .. } => {
            // The live set plus the worktrees bind's DEST: the temp
            // root's directory is bound at the host sibling's path
            // (cli.md D22), and a worktree the payload adds there is
            // git-trusted under that spelling.
            push(&mut paths, &repo.root);
            for git_dir in &repo.git_dirs {
                let s = git_dir.to_string_lossy().into_owned();
                if !paths.contains(&s) {
                    paths.push(s);
                }
            }
            if let Some(dest) = crate::session::Session::worktrees_dest(repo) {
                if dest != repo.root {
                    push(&mut paths, &dest);
                }
            }
        }
        bwrap::Workspace::Clone { worktrees, .. } => {
            // The clone is bound AT the repo's own path (bd
            // myconfig-6di.5.4) — one workspace surface — and the
            // session's own worktrees directory at the host's
            // `<repo>__worktrees` path (workspace.md D3). Both are
            // workspace trees, so both get the `/*` walk form.
            push(&mut paths, &repo.root);
            if let Some(dest) = crate::session::Session::worktrees_dest(repo) {
                if dest != repo.root {
                    push(&mut paths, &dest);
                }
            }
            // The sidecar SOURCE of that bind is a workspace surface
            // too: a `git worktree add` inside the sandbox writes it.
            push(&mut paths, worktrees);
        }
    }
    Ok(paths)
}

/// The BACKING-path variants of a krun run's trusted paths (bd
/// myconfig-n4b): the guest init bind-mounts each sandbox path from
/// its staging device's slot, and the device mount stays reachable at
/// the backing path — so every trusted path that IS a share gains its
/// backing spelling in both trust files. The map is krun::backing_paths' (sandbox -> backing).
fn krun_trusted_with_backing(paths: &[String], backing: &[(String, String)]) -> Vec<String> {
    let mut out = paths.to_vec();
    for p in paths {
        if let Some((_, b)) = backing.iter().find(|(sandbox, _)| sandbox == p) {
            if !out.contains(b) {
                out.push(b.clone());
            }
        }
    }
    out
}

/// The libgit2 trust paths of a run (bd myconfig-jn0): the checkouts
/// the run binds, by exact path. libgit2 compares `safe.directory`
/// only exactly against the workdir (repository.c
/// `validate_ownership_cb`, no `/*` prefix form), so the worktrees
/// sibling contributes each direct child that is a checkout (has a
/// `.git`) at launch time. Worktrees created during the run are not
/// covered for libgit2 (nix) until the next launch.
fn libgit2_trusted_paths(repo: &repo::Repo, workspace: bwrap::Workspace<'_>) -> Vec<String> {
    let mut paths = vec![repo.root.to_string_lossy().into_owned()];
    // The sibling whose checkouts are trusted: the host's in a live run,
    // the session's own in a clone run — bound at the host path there, so
    // its checkouts are seen at `<repo>__worktrees>/<handle>` (workspace.md
    // D3). Only existing checkouts are named, by exact path.
    let (sibling, prefix) = match workspace {
        bwrap::Workspace::Live => (repo.worktrees.as_deref(), None),
        bwrap::Workspace::Once { worktrees } => (
            Some(worktrees),
            crate::session::Session::worktrees_dest(repo),
        ),
        bwrap::Workspace::Clone { worktrees, .. } => (
            Some(worktrees),
            crate::session::Session::worktrees_dest(repo),
        ),
    };
    if let Some(worktrees) = sibling {
        let mut checkouts: Vec<String> = std::fs::read_dir(worktrees)
            .into_iter()
            .flatten()
            .flatten()
            .map(|e| e.path())
            .filter(|p| p.is_dir() && p.join(".git").exists())
            .map(|p| match &prefix {
                // A clone run sees the session's checkouts under the
                // HOST path they are bound at, not their sidecar path.
                Some(dest) => dest.join(p.file_name().unwrap_or_default()),
                None => p,
            })
            .map(|p| p.to_string_lossy().into_owned())
            .filter(|s| !paths.contains(s))
            .collect();
        checkouts.sort();
        paths.extend(checkouts);
    }
    paths
}

/// One gitconfig `safe.directory` line: double-quoted with backslash
/// and quote escaped; git's pathname parser keeps the rest verbatim.
/// Unquoted values would end at `;`/`#`.
fn safe_directory_line(path: &str) -> String {
    format!(
        "\tdirectory = \"{}\"\n",
        path.replace('\\', "\\\\").replace('"', "\\\"")
    )
}

/// The content of a run's libgit2 trust file (bd myconfig-jn0), bound
/// at `/etc/gitconfig`: the exact `safe.directory` entries libgit2
/// matches (it honors nothing else), then the git-CLI trust list's
/// `/*` walk forms — libgit2 ignores a non-exact value, while an
/// env-stripped git (workmux's git subprocesses drop
/// GIT_CONFIG_GLOBAL, bd myconfig-gvk) reads ONLY this system file,
/// so a worktree created during the run lands under the same walk
/// trust a later launch would grant it. No includes: git reads this
/// system file AND the GIT_CONFIG_GLOBAL file, so an include here
/// would load the user config twice.
fn libgit2_trust_text(trusted: &[String], git_cli_trusted: &[String]) -> String {
    let mut text = String::from(
        "# Generated by mysbx for this run (bd myconfig-jn0) â do not edit.\n\
# libgit2 (nix's git+file fetcher) ignores GIT_CONFIG_GLOBAL and matches\n\
# safe.directory by exact path only; this system config names the\n\
# checkouts this run bound (the exact entries below), then the git-CLI\n\
# walk forms for git â an env-stripped git (workmux's) reads only this\n\
# file (bd myconfig-gvk). Never a bare `*`.\n\
[safe]\n",
    );
    for path in trusted {
        text.push_str(&safe_directory_line(path));
    }
    // The `/*` walk forms of the git-CLI trust list, appended AFTER
    // the exact entries: libgit2 ignores a non-exact value, git walks
    // it — a worktree the run creates under a trusted workspace surface
    // is trusted the moment it lands (bd myconfig-gvk).
    for path in git_cli_trusted.iter().filter(|p| p.ends_with("/*")) {
        if !trusted.contains(path) {
            text.push_str(&safe_directory_line(path));
        }
    }
    text
}

/// The content of a run's git trust file (bd myconfig-zj2): includes
/// of the two in-sandbox user-config paths (GIT_CONFIG_GLOBAL replaces
/// the user config AND its XDG fallback — without them a seeded
/// ~/.gitconfig would be silently hidden), then one `safe.directory`
/// entry per trusted path, in order. Never a bare `*`.
fn git_trust_text(trusted: &[String]) -> String {
    let mut text = String::from(
        "# Generated by mysbx for this run (bd myconfig-zj2) — do not edit.\n\
# The podman-krun payload runs as guest root while the repo mounts keep their\n\
# host ownership; git's protected config reads safe.directory ONLY from the\n\
# global scope, so this file (bound read-only, GIT_CONFIG_GLOBAL) grants\n\
# trust to EXACTLY the paths this run bound. Never a bare `*`.\n\
[include]\n\
\tpath = /mysbx-home/.gitconfig\n\
\tpath = /mysbx-home/.config/git/config\n\
[safe]\n",
    );
    for path in trusted {
        text.push_str(&safe_directory_line(path));
    }
    text
}

/// Whether `/dev/kvm` is openable read-write by THIS user (the krun
/// backend's doctor check, backends.md D2, bd myconfig-6di.5.2). A
/// real `O_RDWR` open, never a mode-bit guess: udev's seat ACLs
/// (uaccess) grant per-session rw that the mode bits do not show.
/// The opened fd is dropped immediately — access, not ownership.
fn kvm_available() -> bool {
    std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/kvm")
        .is_ok()
}

/// Whether the HOST kernel exposes nested virtualization
/// (docs/design/config.md D27): the `nested` module parameter of
/// kvm-intel or kvm-amd must read `Y` or `1` (the shared parse of
/// [`doctor::nested_virt_check`], so the refusal and doctor can
/// never disagree). `false` when neither module parameter is
/// readable (no /dev/kvm host, or nesting disabled) — a
/// `nested-virt = true` run is refused then, never booted into a
/// guest whose VMX/SVM would be missing.
fn nested_virt_supported() -> bool {
    doctor::nested_virt_check(
        std::fs::read_to_string("/sys/module/kvm_intel/parameters/nested")
            .ok()
            .as_deref(),
        std::fs::read_to_string("/sys/module/kvm_amd/parameters/nested")
            .ok()
            .as_deref(),
    )
    .level
        == doctor::Level::Ok
}

/// Parse a `--memory`-shaped size (the same grammar as
/// [`podman_gvisor::parse_krun_ram_mib`]) into bytes for the scratch
/// file's `truncate` cap (bd myconfig-0pi). Empty/garbage is an
/// error naming the pin — never a silent default, the same rule the
/// krun limit pins follow.
fn parse_scratch_bytes(raw: &str) -> Result<u64, String> {
    let lower = raw.trim().to_ascii_lowercase();
    let (digits, multiplier) = if let Some(d) = lower.strip_suffix("gib") {
        (d, 1024u64 * 1024 * 1024)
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
    let bytes = digits
        .trim()
        .parse::<u64>()
        .ok()
        .and_then(|v| v.checked_mul(multiplier))
        .ok_or_else(|| {
            format!("MYSBX_KRUN_SCRATCH_SIZE `{raw}` is not a size (bytes, or K/M/G suffix)")
        })?;
    if bytes < 64 * 1024 * 1024 {
        return Err(format!(
            "MYSBX_KRUN_SCRATCH_SIZE `{raw}` is below 64 MiB — an ext4 that small cannot serve as the nix scratch"
        ));
    }
    Ok(bytes)
}

/// Create the per-run scratch file (bd myconfig-0pi): a SPARSE file
/// truncated to the cap — creation costs no disk space, only the
/// guest's writes fill it. The parent directory is created when
/// absent (the first krun + nix run of a repo); the file itself is
/// per-run and pid-named, never reused.
fn create_krun_scratch(file: &std::path::Path, size_pin: &str) -> Result<(), String> {
    let bytes = parse_scratch_bytes(size_pin)?;
    if let Some(dir) = file.parent() {
        std::fs::create_dir_all(dir)
            .map_err(|e| format!("cannot create the scratch directory {}: {e}", dir.display()))?;
    }
    let f = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(file)
        .map_err(|e| format!("cannot create the scratch file {}: {e}", file.display()))?;
    // ftruncate(2) to the cap on the fresh file: the sparse form.
    if let Err(e) = f.set_len(bytes) {
        let _ = std::fs::remove_file(file);
        return Err(format!(
            "cannot size the scratch file {}: {e}",
            file.display()
        ));
    }
    Ok(())
}

/// Sweep the scratch dir of dead runs (bd myconfig-0pi's crash gap):
/// remove every `<pid>.img` whose mysbx process is gone. The pid is
/// the mysbx process, which stays alive for the whole run in both
/// run modes (exec keeps the pid; `--result` waits), so a parallel
/// run's file is never swept, whether or not its guest already
/// unlinked the name. Names that do not parse as `<pid>.img` are not
/// ours and stay. Removal errors do not fail the run: the fresh file
/// is pid-named and cannot collide with debris.
fn sweep_krun_scratch(dir: &std::path::Path) -> Result<(), String> {
    let entries = match std::fs::read_dir(dir) {
        Ok(entries) => entries,
        // No dir: nothing to sweep (the first run creates it).
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => {
            return Err(format!(
                "cannot read the scratch dir {}: {e}",
                dir.display()
            ))
        }
    };
    for entry in entries.flatten() {
        let name = entry.file_name().to_string_lossy().into_owned();
        let Some(Ok(stale_pid)) = name.strip_suffix(".img").map(str::parse::<u32>) else {
            continue;
        };
        if pid_gone(stale_pid) {
            let _ = std::fs::remove_file(entry.path());
        }
    }
    Ok(())
}

fn sweep_krun_run_dirs(dir: &std::path::Path) -> Result<(), String> {
    let entries = match std::fs::read_dir(dir) {
        Ok(entries) => entries,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => {
            return Err(format!(
                "cannot read krun run directory {}: {e}",
                dir.display()
            ))
        }
    };
    for entry in entries.flatten() {
        let name = entry.file_name().to_string_lossy().into_owned();
        let Some(stale_pid) = name.parse::<u32>().ok() else {
            continue;
        };
        if pid_gone(stale_pid) {
            let _ = std::fs::remove_dir_all(entry.path());
        }
    }
    Ok(())
}

/// The shared pipeline of the bare form and `run`: resolve the repo, run
/// the guards, require an initialized sidecar, load and merge the
/// configuration layers, check the backend, build the argv — then
/// print it (`--dry-run`) or exec it.
///
/// Nothing here creates the sidecar (cli.md D13): a run that finds no
/// sidecar config fails with the `mysbx init` hint.
fn sandbox(flags: Flags, payload: bwrap::Payload, mode: RunMode) -> i32 {
    // Once-mode's lifecycle wrapper (cli.md D22): the temp root must
    // not outlive THIS process on ANY path — the early failure
    // returns of the pipeline below (no backend configured, a
    // refused mount, ssh-keygen missing, …) would otherwise leak
    // it. The pipeline owns the root once it reaches the backend
    // spawn (the Once arm waits, then tears down); every return
    // before that lands HERE, where a root that a payload never
    // populated is removed unconditionally (the dirty-worktree
    // guard could not find work to lose — nothing ran).
    if !matches!(mode, RunMode::Once) {
        // PR-119 finding 11 (round-2 E): a `--result` run's exit-70
        // refusals are the run's OUTCOME, not a vanished run — a
        // batch driver polling `result.json` needs the refusal
        // record (state `infrastructure-error`, the refusal's hint
        // IDs, no payload exit) or it cannot tell a refused run
        // from a machine that never started one. Every early
        // `EXIT_INFRASTRUCTURE` return of the pipeline is funneled
        // through this wrapper, which records BEFORE propagating
        // the code. A deeper layer that already wrote its own
        // record — the spawn-side failure of `run_with_result` —
        // wins, so the wrapper does not overwrite the richer
        // record with its refusal sketch. A DRY run records
        // nothing (D9: a dry run creates nothing — the refusal
        // prints on stderr, that is its whole report). The TARGET
        // is the one the pipeline would write to: `--session NAME`
        // records to `clones/NAME.json` (workspace.md D5 — the
        // live file is another session's), and `--sidecar ALT`
        // redirects like every other sidecar use (D30) — the
        // wrapper resolves both the same way the pipeline does,
        // from the flags it already holds. A repo the resolution
        // cannot place has no sidecar to write to: that refusal
        // is the one class with no record, and the driver's "no
        // result file" is the honest answer for it.
        result::reset_recorded();
        let exit = sandbox_pipeline(flags.clone(), payload.clone(), mode, None, &mut false);
        if mode == RunMode::Result
            && exit == EXIT_INFRASTRUCTURE
            && !flags.dry_run
            && !result::recorded()
        {
            record_refusal_result(&flags, &payload);
        }
        return exit;
    }
    if flags.dry_run {
        // A dry run creates nothing (D9): the placeholder paths
        // only. It cannot fail after this point in a way a root
        // would outlive.
        return sandbox_pipeline(
            flags,
            payload,
            mode,
            Some(once::TempRoot::placeholder()),
            &mut false,
        );
    }
    let temp = match once::TempRoot::create() {
        Ok(t) => t,
        Err(msg) => {
            eprintln!("{msg}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    let mut kept = false;
    let exit = sandbox_pipeline(flags, payload, mode, Some(temp.clone()), &mut kept);
    // The pipeline's teardown either removed the root (a real run:
    // its Once arm owns the dirty-worktree guard and the removal)
    // or KEPT it for the operator (a dirty worktree — *kept* is the
    // guard's answer, never removed here), or the run never reached
    // the backend (an early failure return: the root is empty of
    // payload work, removed unconditionally).
    if !kept && temp.root.exists() {
        if let Err(e) = std::fs::remove_dir_all(&temp.root) {
            eprintln!(
                "mysbx-once: cannot remove the temp root {}: {e}",
                temp.root.display()
            );
        }
    }
    exit
}

/// The in-repo config acceptance gate (repoconfig): the
/// `<repo>/.mysbx/config.toml` layer is read only once its exact
/// bytes are accepted — the acceptance (the sha256 of the raw file)
/// lives in the sidecar, so an edit re-asks. An absent file has
/// nothing to accept. The known-hash case passes silently; a changed
/// hash — or no record at all — is accepted by `--accept-repo-config`
/// (the record write skipped under `--dry-run`, which creates
/// nothing), by an explicit `y`/`yes` at the terminal prompt, or
/// refused. The refusal/prompt wording comes from the same
/// [`repoconfig::record_verdict`] that feeds `status`' acceptance
/// line, so run and `status` name the no-record vs changed-record
/// state identically. On success the accepted sha256 comes back
/// (`Ok(None)` when there is no file to accept) so the caller can
/// re-verify the file after loading it.
fn gate_repo_config(
    repo_root: &Path,
    sidecar_dir: &Path,
    accept: bool,
    dry_run: bool,
    interactive: bool,
) -> Result<Option<String>, String> {
    let config_path = repoconfig::config_path(repo_root);
    let verdict = match repoconfig::record_verdict(repo_root, sidecar_dir)? {
        None => return Ok(None),
        Some(repoconfig::RecordVerdict::Accepted { digest }) => return Ok(Some(digest)),
        Some(v) => v,
    };
    // The state wording, the same one `status` prints for this state:
    // "changed" when a record exists but differs, "not accepted" when
    // there is no record at all.
    let (state, accepted_display, hash) = match &verdict {
        repoconfig::RecordVerdict::Changed { accepted, digest } => {
            ("changed", accepted.as_str(), digest)
        }
        repoconfig::RecordVerdict::NotAccepted { digest } => ("is not accepted", "none", digest),
        repoconfig::RecordVerdict::Accepted { .. } => unreachable!("handled above: {verdict:?}"),
    };
    if !accept {
        if !interactive {
            return Err(format!(
                "the in-repo config {} {state} and cannot be accepted non-interactively — re-run from a terminal, or with --accept-repo-config",
                config_path.display()
            ));
        }
        eprintln!("the in-repo config {} {state}:", config_path.display());
        eprintln!("  accepted: {accepted_display}");
        eprintln!("  new:      {hash}");
        eprint!("accept these changes? [y/N] ");
        let mut answer = String::new();
        // EOF or a read error leaves the answer empty — the match
        // below refuses (fail closed).
        let _ = std::io::stdin().read_line(&mut answer);
        if !matches!(answer.trim(), "y" | "Y" | "yes") {
            return Err(format!(
                "the in-repo config {} was not accepted — re-run with --accept-repo-config to accept it",
                config_path.display()
            ));
        }
    }
    // A dry run creates nothing: the record is skipped, the print
    // stays — the next real run asks again.
    if !dry_run {
        repoconfig::write_accepted(sidecar_dir, &hash)?;
    }
    println!("## accepted {} (sha256 {})", config_path.display(), hash);
    Ok(Some(hash.clone()))
}

/// The TOCTOU re-check of the acceptance gate (cli.md D36): the gate
/// hashed the config and authorized reading it, the loader re-read it
/// from disk — hash it a second time and compare against the accepted
/// hash: an edit landing in the window between the two reads is a
/// refused run, not a silently applied one. The second hash arrives
/// as its `Result` so a unit test can drive the mismatch (and the
/// unreadable) branch without reproducing the race itself.
fn recheck_repo_config_hash(
    config_path: &Path,
    accepted: &str,
    rehash: Result<String, String>,
) -> Result<(), String> {
    let now = match rehash {
        Ok(h) => h,
        Err(e) => {
            return Err(format!(
                "the in-repo config {} changed during the run and can no longer be read: {e}",
                config_path.display()
            ));
        }
    };
    if now != accepted {
        return Err(format!(
            "the in-repo config {} changed during the run (accepted {}, now {}) — re-run to accept it",
            config_path.display(),
            accepted,
            now
        ));
    }
    Ok(())
}

/// The pipeline every run mode shares — [`sandbox`] above owns the
/// once-mode lifecycle around it.
fn sandbox_pipeline(
    flags: Flags,
    payload: bwrap::Payload,
    mode: RunMode,
    mut once: Option<once::TempRoot>,
    once_kept: &mut bool,
) -> i32 {
    let dry_run = flags.dry_run;
    // The outer mysbx of `--detach`/`--detachable` (docs/design/
    // detach.md B4) runs the same pipeline a dry run runs — every
    // refusal, no side effect: the INNER run under dtach creates
    // the session clone, the state dirs and the staging trees,
    // never the outer. Prints that are a dry run's whole job (the
    // clone commands, the argv) stay gated on `dry_run` alone, so
    // a real outer stays quiet.
    let preflight_only = dry_run || matches!(mode, RunMode::Detached | RunMode::Detachable);
    // workspace.md D4: `--rw` in a clone run is a REFUSED run (exit
    // `70`, cli.md D8) naming the flag and the mode — never a silent
    // downgrade: an operator who believes a directory is writable
    // while the payload meets `EROFS` is the worse failure. The
    // refusal fires before anything else of the pipeline: the flag
    // combination is wrong as a unit, no matter what the layers or
    // the filesystem say. `--ro` behaves as usual.
    if flags.session.is_some() && !flags.rw.is_empty() {
        eprintln!(
            "mysbx: --rw is refused in a clone run (workspace.md D4): every mount is forced read-only, the session clone is the only writable bind"
        );
        eprintln!("  use --ro instead, or run without --session for the live repo");
        crate::hints::print(crate::hints::MOUNT_INVALID);
        return EXIT_INFRASTRUCTURE;
    }
    // The `--multiplexer` override (cli.md D14): the run flag wins over
    // the merged `multiplexer` of the layers, per the precedence of D6
    // (flags > sidecar > user > defaults). Applied AFTER the merge so
    // the report and the argv below see one effective value — and only
    // for the interactive payload it can select (D11): a `run -- CMD`
    // never starts a session, and the dispatcher already refuses the
    // combination for `run`, so the guard here is structural, not a
    // second parser.
    let cli_mux = if let bwrap::Payload::Shell = payload {
        flags.multiplexer
    } else {
        None
    };
    // 1. repo resolution and guards (repo.rs, docs/design/workspace.md).
    // The guard runs BEFORE anything is created, so a `$HOME`-resolved run
    // never even creates a sidecar on disk.
    let mut repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };
    // 1b. the `--sidecar <path>` override (cli.md D30): the named
    // directory replaces the derived `<repo>.mysbx` for THIS
    // invocation — the repository is still the one the cwd resolves
    // to, and everything after this line (the config layer and its
    // parent chain, the state-dirs, the session clones, result.json,
    // the egress logs, the run report) follows `repo.sidecar` and
    // needs no change of its own. The same path treatment as
    // `--ro`/`--rw` (D16/D8): `~/…` expands against $HOME, a relative
    // path against the cwd, the result must exist — and the
    // home-exposure refusal applies as well (a sidecar that IS or
    // CONTAINS the home is refused, review-3 item 4). The
    // git-metadata guard's sidecar half is re-run against the
    // REPLACED sidecar: `resolve` checked it with the derived one
    // (review-2 item 1).
    if let Some(raw) = &flags.sidecar {
        let cwd = match std::env::current_dir() {
            Ok(c) => c,
            Err(e) => {
                return crate::hints::refuse(
                    format_args!("cannot determine current directory: {e}"),
                    crate::hints::SIDECAR_OVERRIDE_INVALID,
                );
            }
        };
        // `resolve_cwd` above refused a missing `$HOME`, so it is set.
        let home = std::env::var_os("HOME").expect("resolve_cwd requires $HOME");
        let sidecar = match merge::resolve_cli_path(raw, "--sidecar", Path::new(&home), &cwd) {
            Ok(p) => p,
            Err(e) => {
                return crate::hints::refuse(e, crate::hints::SIDECAR_OVERRIDE_INVALID);
            }
        };
        if let Err(e) = repo::check_git_dirs_against_sidecar(&repo.git_dirs, &sidecar) {
            return crate::hints::refuse(e, crate::hints::SIDECAR_OVERRIDE_INVALID);
        }
        repo.sidecar = sidecar;
    }
    // 1c. the `--config <path>` override (cli.md D31): the named
    // file's layer REPLACES the sidecar layer of THIS invocation —
    // the sidecar itself (state, clones, result.json, the ssh
    // keypair, the egress logs) stays the derived or named one, only
    // the configuration is read from elsewhere. The same path
    // treatment as `--sidecar` (D30/D16/D8): `~/…` expands against
    // $HOME, a relative path against the cwd, the file must exist —
    // a missing named config is a canonicalize error naming it, not
    // D13's `mysbx init` hint: the operator named the file, the
    // hint's command would write a DIFFERENT one. The home-exposure
    // refusal applies as to a `[[mounts]]` entry (review-3 item 4):
    // a config at the home itself would follow the same symlink
    // games the user config's walker already guards. And the D3
    // containment refusal runs against the repo: the payload can
    // write the repo, so a config inside it would be content the
    // sandbox decided — the `parent` key's own rule (config.md
    // D3/D29), applied to the flag.
    let config_override = match &flags.config {
        Some(raw) => {
            let cwd = match std::env::current_dir() {
                Ok(c) => c,
                Err(e) => {
                    return crate::hints::refuse(
                        format_args!("cannot determine current directory: {e}"),
                        crate::hints::CONFIG_OVERRIDE_INVALID,
                    );
                }
            };
            // `resolve_cwd` above refused a missing `$HOME`, so it is set.
            let home = std::env::var_os("HOME").expect("resolve_cwd requires $HOME");
            let path = match merge::resolve_cli_path(raw, "--config", Path::new(&home), &cwd) {
                Ok(p) => p,
                Err(e) => {
                    return crate::hints::refuse(e, crate::hints::CONFIG_OVERRIDE_INVALID);
                }
            };
            let repo_canon =
                std::fs::canonicalize(&repo.root).unwrap_or_else(|_| repo.root.clone());
            if path.starts_with(&repo_canon) {
                return crate::hints::refuse(format_args!("the --config file {} is inside the repository {} — the sandbox can write the repo, so repo content must not decide the configuration (docs/design/config.md D3)", path.display(),
                    repo_canon.display()), crate::hints::CONFIG_OVERRIDE_INVALID);
            }
            Some(path)
        }
        None => None,
    };
    // 1a-once. the temp-root redirect of once-mode (cli.md D22): the
    // sidecar the rest of the pipeline sees is the EPHEMERAL one and
    // the worktrees sibling the TEMP directory, so the host's
    // `<repo>.mysbx/` and `<repo>__worktrees` are neither read nor
    // written. A `--dry-run` redirects nothing — it creates no temp
    // root (D9) and prints the argv with the placeholder paths the
    // resolution found. The admin-ownership roots are captured HERE,
    // before anything the payload could influence exists on disk:
    // the teardown's canonicalization gate must trust the
    // PRE-payload filesystem, never the payload-writable repo.
    if let Some(temp) = &mut once {
        temp.capture_admin_roots(&repo);
        temp.redirect(&mut repo);
    }
    // 1a. the session of a clone run (workspace.md D1/D2): the named
    // clone and its derived paths, from the resolved repo. A run
    // without `--session` never constructs one and stays in the
    // live mode — the default that D1 leaves untouched.
    let session = flags
        .session
        .as_deref()
        .map(|name| session::Session::new(&repo, name));

    // 2. the sidecar must already exist (cli.md D13). A run — real or
    // dry — creates nothing: `mysbx init` is the one command that
    // writes to the host filesystem here. The check runs for
    // `--dry-run` too, so the argv a dry run prints is always the argv
    // of a run that could actually happen. ONCE-mode is D13's
    // explicit exception (cli.md D22): a real once-run carries its
    // own ephemeral config (created above), and a once `--dry-run`
    // skips the check — the argv it prints is the argv of a run that
    // needs no host sidecar at all.
    if !matches!(mode, RunMode::Once) {
        if let Err(msg) = require_initialized_sidecar(&repo) {
            return crate::hints::refuse(msg, crate::hints::INIT_REQUIRED);
        }
    }
    // Always true past the check; kept as the value the report shows so
    // the report keeps describing what the run FOUND.
    let sidecar_existed = repo.sidecar.is_dir();

    // 2b. the in-repo config acceptance gate (repoconfig): the
    // `<repo>/.mysbx/config.toml` layer is read below only once its
    // exact bytes are accepted — the acceptance (sha256) lives in the
    // sidecar, so an edit re-asks. The detached pre-flight runs this
    // pipeline in the foreground too, so the acceptance is recorded
    // before the inner mysbx spawns and the inner run passes
    // silently. ONCE mode reads nothing persistent (cli.md D22): no
    // gate, no in-repo layer at all — `--accept-repo-config` was
    // already refused before the pipeline.
    let repo_config_path = repoconfig::config_path(&repo.root);
    let accepted_repo_config_hash = if matches!(mode, RunMode::Once) {
        None
    } else {
        match gate_repo_config(
            &repo.root,
            &repo.sidecar,
            flags.accept_repo_config,
            dry_run,
            stdin_is_tty(),
        ) {
            Ok(hash) => hash,
            Err(msg) => return crate::hints::refuse(msg, crate::hints::REPO_CONFIG_NOT_ACCEPTED),
        }
    };

    // 3. the layers, merged (merge.rs, docs/design/config.md D7). Merge
    // errors (broken paths, unparseable files, an `[env]` override) are
    // runtime failures: the full validation still runs under --dry-run —
    // a dry run that skipped it would exercise the wrong function. The
    // `--config` override (cli.md D31) replaces the sidecar layer's
    // FILE — the sidecar-derived state binds below are untouched, only
    // the configuration is read from the named file. In once-mode
    // there is no override: the gate refused the flag before the
    // pipeline, so the temp root's own config is the layer.
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let layers = match merge::load_layers_ext(
        std::path::Path::new(&home),
        xdg.as_deref(),
        &repo.sidecar,
        config_override.as_deref(),
        // The acceptance gate above authorized reading the in-repo
        // config: the same path it hashed is the layer, loaded through
        // the repo-layer door (merge.rs, config.md D3). Once mode ran
        // no gate, so it passes `None` — no in-repo layer.
        accepted_repo_config_hash
            .as_ref()
            .map(|_| repo_config_path.as_path()),
    ) {
        Ok(l) => l,
        Err(e) => {
            // The merge refusal carries its own hint ID (PR-119 finding
            // 11: `HOME_EXPOSED`, `ENV_OVERRIDE`, `NETWORK_UPGRADE`,
            // `HOST_SERVICE_CONFLICT` were registered but never
            // emitted — every merge error collapsed to
            // `config-broken`, so the registry row and the printed ID
            // disagreed). `hint_for_merge_error` maps the errors that
            // have their own row; everything else stays the generic
            // `config-broken` class.
            let hint = hint_for_merge_error(&e);
            return crate::hints::refuse(e, hint);
        }
    };
    // The gate hashed the file above; `load_layers_ext` re-read it
    // from disk. Close the TOCTOU window: re-hash and compare against
    // the hash the gate accepted — an edit landing in the window is a
    // refused run, not a silently applied one.
    if let Some(accepted) = accepted_repo_config_hash.as_deref() {
        if let Err(msg) = recheck_repo_config_hash(
            &repo_config_path,
            accepted,
            repoconfig::hash_repo_config(&repo_config_path),
        ) {
            return crate::hints::refuse(msg, crate::hints::REPO_CONFIG_NOT_ACCEPTED);
        }
    }
    // Kept for the report before the configs are consumed by the merge:
    // which files were loaded, and how many mounts the user layer
    // contributed (the merge keeps them first and in order, so this one
    // number attributes every merged mount to its layer).
    let user_config_path = layers.user.1.clone();
    let sidecar_config_path = layers.sidecar.1.clone();
    let user_config_exists = user_config_path.exists();
    let sidecar_config_exists = sidecar_config_path.exists();
    let user_mount_count = layers.user.0.mounts.len();
    // The parent chains (config.md D29), in load order, for the report
    // and the per-file attribution below.
    let mut parent_configs: Vec<std::path::PathBuf> = layers.user_parents.clone();
    parent_configs.extend(layers.sidecar_parents.iter().cloned());
    // `home` is also what `~/…` mount paths expand against (config.md
    // D8) — on the HOST, before bwrap runs, so the sandbox's own
    // (cleared) environment never enters the resolution.
    // The D28 credential-name refusals name the FILE each offending key
    // came from, but the merge consumes the layers — so the per-file
    // offenders are recorded here, before it. Every file of every
    // layer takes part (config.md D29): an offence folded out of a
    // parent names the parent that wrote it, not the top file that
    // inherited it, and the in-repo file names itself.
    let mut credential_offences: Vec<(std::path::PathBuf, String, String)> = Vec::new();
    for (path, cfg) in layers
        .user_files
        .iter()
        .chain(layers.repo_files.iter())
        .chain(layers.sidecar_files.iter())
    {
        if let Some(bad) = credential_env_key(&cfg.env) {
            credential_offences.push((path.clone(), "env".to_owned(), bad.to_owned()));
        }
        for key in ["access-tokens", "netrc-file"] {
            if cfg.nix.contains_key(key) {
                credential_offences.push((path.clone(), "nix".to_owned(), key.to_owned()));
            }
        }
    }
    // The USER layer's nested-virt tri-state (config.md D27), read
    // before the merge consumes the configs: the picker's one-run
    // `on` override (tui.md T11) must meet the same deny a sidecar
    // layer would — a user-config `nested-virt = false` is a
    // host-wide deny NO layer (and no one-run override) may lift,
    // and the merge's own `NestedVirtUpgrade` check cannot see a
    // flag that arrives after it ran. The re-check lives at the
    // override site below, composed like `--backend`'s validation.
    let user_nested_virt = layers.user.0.nested_virt;
    let user_nested_virt_file = layers.user.1.clone();
    let mut merged = match merge::merge_layers(layers.layers(), std::path::Path::new(&home)) {
        Ok(m) => m,
        Err(e) => {
            // The merge refusal carries its own hint ID (PR-119
            // finding 11, round-2 F): the error-to-hint map, never
            // the generic class — this call site is the one that
            // produces HomeExposed, EnvOverride, NetworkUpgrade and
            // HostServiceConflict.
            let hint = hint_for_merge_error(&e);
            return crate::hints::refuse(e, hint);
        }
    };

    let mut cli_set_backend = false;
    // 3a: the `--backend` override (cli.md D18, bd myconfig-veg): the
    // flag wins over the merged `backend` of every layer, the same
    // precedence every flag has (D6: flags > sidecar > in-repo > user >
    // defaults) — the CLI is the outermost layer for this key. The
    // layers stay untouched: the override lives for THIS run only,
    // and the next `mysbx` uses the configuration again. The run is
    // refused HERE, before the session clone (step 4a, which a
    // broken configuration must not precede) and before the argv:
    // the accepted set is the pipeline's (step 4's), the source a
    // flag is not — so the refusal names the flag and lists the
    // valid values (D8: the command line was fine, the backend it
    // names does not exist).
    if let Some(name) = &flags.backend {
        // The accepted set is the REGISTRY's (bd myconfig-9wkp.2) — one
        // table instead of a hard-coded name list.
        if backends::find(name).is_none() {
            return crate::hints::refuse(
                format_args!(
                    "unknown backend `{name}` (from --backend) — available: {}",
                    backends::names_backticked()
                ),
                crate::hints::BACKEND_UNKNOWN,
            );
        }
        // The availability gate (MYSBX_ENABLED_BACKENDS, pinned by the
        // Nix wrapper from the module's opt-in flags): a disabled
        // backend is refused HERE — before the session clone and before
        // the argv — and never reaches the backend arms below. For
        // `podman-krun` this is load-bearing: its bare-`crun` PATH
        // fallback would otherwise silently run an ordinary container.
        if !doctor::enabled_backends().contains(&name.as_str()) {
            return doctor::refuse_disabled(name);
        }
        merged.backend = Some(name.clone());
        cli_set_backend = true;
    }

    // 3a. the `--multiplexer` override (cli.md D14): the flag wins over
    // the merged `multiplexer` of every layer, the same precedence every
    // flag has (D6: flags > sidecar > in-repo > user > defaults). The layers stay
    // untouched — the override lives for THIS run only, and the next
    // `mysbx` starts whatever the configuration says again. The value
    // was validated by the parser (one of `Multiplexer::NAMES`), so it
    // can be assigned directly.
    if let Some(mux) = cli_mux {
        merged.multiplexer = mux;
    }

    // 3a-p: the picker's typed/cycled one-run overrides
    // (docs/design/tui.md T10/T11/T12): TUI-only `Flags` fields with
    // no CLI spelling, composed by the picker's Enter from rows the
    // operator touched — the same D6 precedence every flag has
    // (flags > sidecar > user > defaults), applied at the same site
    // `--backend`/`--multiplexer` apply theirs. The values were
    // validated by config.rs's own grammar parsers at Enter, so
    // they assign directly; the pipeline's per-backend gates — the
    // unenforced-limits warnings, the krun `PidsLimit` refusal, the
    // `baked` store fallback, the nested-virt pre-flights — are
    // untouched and stay the single decision surface (T4: the
    // picker adds no matrix of its own).
    if let Some(cpus) = flags.cpus.clone() {
        merged.cpus = Some(cpus);
    }
    if let Some(memory) = flags.memory.clone() {
        merged.memory = Some(memory);
    }
    if let Some(pids) = flags.pids_limit {
        merged.pids_limit = Some(pids);
    }
    if let Some(nv) = flags.nested_virt {
        // The D27 deny re-check (tui.md T11): the merge's own
        // `NestedVirtUpgrade` guard fired BEFORE this override
        // existed (it sees only the two layers), so the one
        // widening shape the merge would refuse for a sidecar is
        // re-checked here for the picker's one-run `on` — a
        // user-config `nested-virt = false` is a host-wide deny no
        // layer and no override may lift. The message is the
        // merge's own shape, with the picker's flag in the sidecar's
        // role, so the two refusal paths read identically (exit
        // `70`, nothing dispatched — the same D8 boundary a refused
        // `--backend` meets). NOT a per-backend matrix: the
        // warn-and-drop and host pre-flight gates below are
        // untouched and stay the only backend-shaped decisions.
        if nv && user_nested_virt == Some(false) {
            return crate::hints::refuse(
                format_args!(
                    "the picker's nested-virt = on re-enables the nested virtualization \
                 the user config {} denied with `nested-virt = false` — the picker may deny \
                 it for this run, never re-enable it (docs/design/config.md D27, \
                 docs/design/tui.md T11)",
                    user_nested_virt_file.display(),
                ),
                crate::hints::NESTED_VIRT_UPGRADE,
            );
        }
        merged.nested_virt = nv;
    }
    if let Some(store) = flags.store {
        merged.store = Some(store);
    }

    // 3ab. the agent resolution (config.md D32, bd myconfig-fv4h):
    // the CLI flag wins over the merged `default-agent` of both
    // layers (D6: flags > sidecar > user > defaults), and
    // `--no-agent` refuses one for this run. The INTERACTIVE
    // payload only (D11): a `run -- CMD` starts no agent, and the
    // dispatcher already refuses the flags for it. The kind is
    // then resolved against the wrapper's pins: it must be a name
    // of `MYSBX_AGENT_NAMES` and have an entry in
    // `MYSBX_AGENTS_FILE` — an unknown or unpinned kind is a
    // refused run (`70`, like an unknown backend), because the
    // command line is fine, the agent it names is not installed.
    // `--dry-run` resolves too, so the report shows what WOULD
    // start; `None` (no flag, no key, or `--no-agent`) starts none
    // — byte-identical to the pre-D32 argv.
    let agent: Option<bwrap::Agent> = if let bwrap::Payload::Shell = payload {
        let selected = match &flags.agent {
            Some(AgentSelection::Kind(kind)) => Some(kind.clone()),
            Some(AgentSelection::None) => None,
            None => merged.default_agent.clone(),
        };
        match selected {
            Some(kind) => match resolve_agent(&kind) {
                Ok(agent) => Some(agent),
                Err(msg) => {
                    return crate::hints::refuse(msg, crate::hints::AGENT_UNKNOWN);
                }
            },
            None => None,
        }
    } else {
        None
    };

    // 3aa. the `--ro`/`--rw` additions (cli.md D16): appended to the
    // merged mounts, after every configured entry — every `--ro`
    // addition before every `--rw` one, the values of each flag in
    // the order they were given, so `--rw` wins a same-path tie no
    // matter the typing order. Mount order is
    // argv order and a later bind wins inside the sandbox, so the
    // flags that override nothing a layer decided and apply on top
    // of everything are the LAST binds — the same precedence D6
    // gives every flag (flags > sidecar > user > defaults). Like a
    // `[[mounts]]` path each value is resolved and canonicalized
    // eagerly (D8): `~/…` against `$HOME`, a relative path against
    // the cwd (a config file resolves against its own directory; the
    // command line's "own directory" is the one it was typed in),
    // and a path that does not exist is a runtime failure — bwrap
    // would refuse it anyway, and the run that names the exact
    // spelling is the honest diagnosis. The home-exposure refusal
    // (review-3 item 4) applies too: the flags may not re-expose the
    // host home any more than a layer entry may.
    if !flags.ro.is_empty() || !flags.rw.is_empty() {
        let cwd = match std::env::current_dir() {
            Ok(d) => d,
            Err(e) => {
                return crate::hints::refuse(
                    format_args!("cannot determine the current directory: {e}"),
                    crate::hints::MOUNT_INVALID,
                );
            }
        };
        for (flag, values, mode) in [
            ("--ro", &flags.ro, config::Mode::Ro),
            ("--rw", &flags.rw, config::Mode::Rw),
        ] {
            for raw in values {
                let canon =
                    match merge::resolve_cli_path(raw, flag, std::path::Path::new(&home), &cwd) {
                        Ok(p) => p,
                        Err(e) => {
                            return crate::hints::refuse(e, crate::hints::MOUNT_INVALID);
                        }
                    };
                merged.mounts.push(config::Mount {
                    // The CLI kind is set here, not by the parser (bd
                    // myconfig-2pv): the resolved path's file-ness —
                    // the same symlink_metadata the merge's
                    // canonicalization uses — decides the nono grant
                    // flag, so `--ro somefile.json` grants the file
                    // single-file kind, not a directory grant that
                    // nono would refuse.
                    file: std::fs::symlink_metadata(&canon)
                        .map(|md| !md.is_dir())
                        .unwrap_or(false),
                    path: canon.to_string_lossy().into_owned(),
                    dest: None,
                    mode,
                    deny_paths: Vec::new(),
                });
            }
        }
    }
    // How many of the merged mounts came from the command line — the
    // report's provenance cut, one past the last configured entry.
    let cli_mount_count = flags.ro.len() + flags.rw.len();

    // 3ab. the runtime-root exposure refusal (detach.md B8): a
    // process that can connect to a dtach socket can type into
    // that terminal, so a source that is
    // `$XDG_RUNTIME_DIR/mysbx` — or below or above it — would let
    // the sandbox reach the registry of detached runs, including
    // runs of other repos with other grants. Every run is refused,
    // detached or not (a foreground run could reach detached ones
    // just the same), before the backend check and before the
    // `--dry-run` early return, so a dry run audits the refusal
    // too. An unset or relative `$XDG_RUNTIME_DIR` passes: there
    // is no runtime root to expose.
    //
    // The refusal covers EVERY effective bind source, not just the
    // configured mounts: the implicit binds the argv assembles in
    // section 4 are rw sources just the same, and the repo bind —
    // the ancestor of a runtime dir placed inside the repo — would
    // expose the registry through a source no `[[mounts]]` entry
    // ever names. In a live run that is the workspace (the repo
    // root itself), the approved git-dirs, the `__worktrees`
    // sibling, the state-dir backings under `<sidecar>/state/` and
    // — for a waypipe run — the per-run socket dir
    // `<sidecar>/waypipe/<pid>`; in a clone run (workspace.md D3)
    // the workspace bind is the session's clone instead, and the
    // git-dirs and state backings are NOT bound — the session's
    // worktrees directory IS, beside the clone. The waypipe socket
    // dir is the BIND source under the sidecar, not the in-sandbox
    // `$XDG_RUNTIME_DIR/<display>` sibling, which is never a bind and
    // stays allowed.
    //
    // The implicit sources are lexical joins — but bwrap resolves a
    // bind source through symlinks, so what the check must compare is
    // the RESOLVED source: a symlinked state-dir backing or a symlinked
    // session clone pointing into the runtime root would rw-bind it
    // although the stored lexical path is outside. The configured
    // mounts are already canonical (merge.rs D8), the git-dirs are
    // canonical from repo resolution, and the `__worktrees` sibling
    // is a plain directory by construction (resolution and
    // `ensure_worktrees` refuse a symlink or stray file), so those
    // pass through unchanged; a source that cannot be canonicalized
    // (missing at preflight time, before the run creates it) is
    // checked as stored.
    let canon_bind_source = |p: &std::path::Path| -> std::path::PathBuf {
        std::fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf())
    };
    let mut exposure_sources: Vec<std::path::PathBuf> = merged
        .mounts
        .iter()
        .map(|m| std::path::PathBuf::from(&m.path))
        .collect();
    match &session {
        Some(s) => {
            exposure_sources.push(canon_bind_source(&s.clone));
            exposure_sources.push(canon_bind_source(&s.worktrees));
        }
        None => {
            exposure_sources.push(repo.root.clone());
            exposure_sources.extend(repo.git_dirs.iter().cloned());
            if let Some(worktrees) = &repo.worktrees {
                exposure_sources.push(canon_bind_source(worktrees));
            }
            for entry in merged.effective_state_dirs() {
                exposure_sources.push(canon_bind_source(&repo.sidecar.join("state").join(entry)));
            }
        }
    }
    if merged.display.is_waypipe() {
        exposure_sources.push(waypipe_socket_dir(&repo, std::process::id()));
    }
    if let Err(e) =
        detach::check_source_exposure(detach::runtime_dir_from_env().as_deref(), &exposure_sources)
    {
        return crate::hints::refuse(e, crate::hints::RUNTIME_ROOT_EXPOSED);
    }

    // 4. the backend is explicit, never auto-detected (cli.md D7): a
    // silently downgraded isolation level would be a security bug.
    // The accepted set is enforced here for BOTH sources — a config
    // layer and `--backend` (cli.md D18) put the value into
    // `merged.backend` alike; the flag's own refusal one merge above
    // echoed it early, this arm is the authoritative one.
    let backend = match merged.backend.as_deref() {
        // The accepted set is the REGISTRY's for both sources alike
        // (bd myconfig-9wkp.2): a config layer and `--backend` put the
        // value into `merged.backend` identically.
        Some(name) if backends::find(name).is_some() => {
            let name = merged.backend.as_deref().unwrap();
            // The authoritative availability gate: the early flag check
            // above already refused a disabled --backend, this arm covers
            // the config layers (user layer and sidecar) and the
            // --<backend> shorthands routed through `doctor::BACKENDS`.
            if !doctor::enabled_backends().contains(&name) {
                return doctor::refuse_disabled(name);
            }
            name
        }
        Some(other) => {
            return crate::hints::refuse(
                format_args!(
                    "unsupported backend `{other}` — available: {}",
                    backends::names_backticked()
                ),
                crate::hints::BACKEND_UNKNOWN,
            );
        }
        None => {
            return crate::hints::refuse(
                format_args!(
                    "no backend configured — set {} in the user or sidecar config",
                    backends::REGISTRY
                        .iter()
                        .map(|b| format!("`backend = \"{}\"`", b.name))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
                crate::hints::NO_BACKEND,
            );
        }
    };

    // 4-ab. the profile launcher gate (config.md D30, bd
    // myconfig-011r): the merged `profile` names the launcher this
    // configuration requires — a run started through any OTHER
    // launcher (plain `mysbx` included) is refused. The detection is
    // the `MYSBX_PROFILE` env pin the wrapper sets per flavor (the
    // argv[0] fallback covers the unwrapped crate only; once-mode
    // relies on the pin alone — the once.rs lesson, argv[0] does not
    // survive a wrapper chain). Like every 4-series refusal this
    // sits BEFORE the session clone and BEFORE the `--dry-run`
    // early return, so a dry run audits the refusal too — and it
    // covers all run modes, including the INNER of a detached run
    // (the pin is inherited through the wrapper re-exec).
    if let Some(wanted) = merged.profile.as_deref() {
        let invoked = profile::invoked();
        if invoked.as_deref() != Some(wanted) {
            return profile::refuse(wanted, invoked.as_deref());
        }
    }

    // 4-bis. the must-use-session gate (config.md D35): the merged
    // demand refuses every run that would mount the LIVE repo —
    // a live run's repo bind (workspace.md D1) is the one mount a
    // session clone does not carry (D3: the host repo is not
    // mounted at all), so the key is how a repo with untracked
    // secrets (`.env`, git-crypt files) keeps them out of the
    // sandbox. Like every 4-series refusal this sits BEFORE the
    // session clone and BEFORE the `--dry-run` early return, so a
    // dry run audits the refusal too — and it covers all run
    // modes: a `run -- CMD` without `--session` is refused like the
    // bare form (the live-repo bind is the one thing they share),
    // and so is ONCE-mode — it mounts the live repo too, refuses
    // `--session` outright (cli.md D22), and its temp sidecar is no
    // escape: the USER layer is still the real one, so a host-wide
    // demand refuses once-runs with the same message (the temp
    // sidecar can never demand anything, only the user layer
    // reaches once-mode).
    if merged.must_use_session && flags.session.is_none() {
        eprintln!(
            "mysbx: this repository's configuration demands a session clone \
             (must-use-session = true, docs/design/config.md D35): a live run would \
             mount the repo itself, including untracked files the configuration \
             means to keep out of the sandbox"
        );
        eprintln!(
            "  start one with: mysbx --session <name>, or remove/comment the `must-use-session` key"
        );
        crate::hints::print(crate::hints::MUST_USE_SESSION);
        return EXIT_INFRASTRUCTURE;
    }

    // 4-ter. the writable-grant hygiene backend gate (config.md D37,
    // bd myconfig-f852): `masked`/`protected`/`deny-paths` are
    // BIND-MOUNT keys, and the three direct VM backends share their
    // trees over virtiofs, where no per-subpath bind can be expressed
    // — the D34 per-backend honesty rule applies: the keys are
    // REFUSED, never silently dropped. The refusal sits here — before
    // the session clone and the `--dry-run` early return — so a dry
    // run audits it too. The "refuse only when a masked path exists"
    // degraded variant was REJECTED in the record: it races the very
    // appearance of the file that materialization exists to handle;
    // a config that is sometimes enforced is worse than one that is
    // honestly refused. A run whose layers declared NOTHING has no
    // masking policy at all and proceeds (the default-template
    // exemption of the record).
    let mut hygiene_keys_set = !merged.masked.is_empty() || !merged.protected.is_empty();
    let deny_paths_set = merged.mounts.iter().any(|m| !m.deny_paths.is_empty());
    // The seed exemption (PR-119 round-2 D): when the merged
    // hygiene sets are the user layer's NIX-SEEDED defaults and
    // nothing else (`Merged::hygiene_default`, the provenance
    // marker the generator writes), the host's backend choice —
    // bubblewrap — was the reason the seed was rendered at all, so
    // a run that resolves to a VM backend by FLAG or sidecar
    // cannot be refused over keys the host machinery owns: the
    // sets are DROPPED for this run (with a note) and the run
    // proceeds. An explicit spelling — a hand-written layer or a
    // sidecar entry, which clears the marker — still refuses:
    // nothing can absorb an operator's narrowing.
    if hygiene_keys_set && !deny_paths_set && merged.hygiene_default {
        if backends::find(backend).is_some_and(|row| row.vm) {
            eprintln!(
                "mysbx: the `masked`/`protected` entries are the seeded host \
                 defaults, not a decision of this repository — the `{backend}` \
                 backend cannot express them, so they are skipped for this run \
                 (docs/design/config.md D37)"
            );
            merged.masked.clear();
            merged.protected.clear();
            hygiene_keys_set = false;
        }
    }
    if (hygiene_keys_set || deny_paths_set) && backends::find(backend).is_some_and(|row| row.vm) {
        eprintln!(
            "mysbx: this configuration declares {} — the `{backend}` backend \
             shares its trees over virtiofs and cannot express subtree masking, \
             so the narrowing would be silently unenforced (docs/design/config.md D37)",
            [
                if merged.masked.is_empty() {
                    ""
                } else {
                    "`masked`"
                },
                if merged.protected.is_empty() {
                    ""
                } else {
                    "`protected`"
                },
                if deny_paths_set { "`deny-paths`" } else { "" },
            ]
            .into_iter()
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
            .join(", ")
        );
        eprintln!(
            "  switch the backend to `bubblewrap`, `nono`, `podman-gvisor` or `podman-krun`, \
             or drop the keys for this repository"
        );
        // The same refusal class the argv builders' GrantHygieneRefused
        // twins print (krun.rs/podman_gvisor.rs `hint()`).
        crate::hints::print(crate::hints::MOUNT_INVALID);
        return EXIT_INFRASTRUCTURE;
    }

    // 4h. the podman backends' `--detach` refusal (detach.md B9,
    // bd myconfig-cad): the container name is per repo root and
    // the argv carries `--replace`, so any later podman run in the
    // same checkout kills a detached one — a detached run must be
    // safe from the runs that follow it. Not gated on `--dry-run`:
    // `--detach --dry-run` audits the refusal too. Covers the INNER
    // of a detached run as well (a config changed between the outer
    // pre-flight and the inner run must not spawn what the outer
    // refused).
    if matches!(
        mode,
        RunMode::Detached | RunMode::Detachable | RunMode::DetachedInner
    ) && backends::find(backend).is_some_and(|row| row.detach_refused)
    {
        eprintln!(
            "mysbx: {} is not supported on the `{backend}` backend \
             (bd myconfig-cad, docs/design/detach.md B9)",
            if mode == RunMode::Detachable {
                "--detachable"
            } else {
                "--detach"
            }
        );
        eprintln!(
            "  the container name is per repo root and the argv carries --replace, so any \
             later podman run in the same checkout would kill the detached run"
        );
        eprintln!(
            "  switch the backend to `bubblewrap` for a detached run, or run it in the foreground"
        );
        crate::hints::print(crate::hints::DETACH_REFUSED);
        return EXIT_INFRASTRUCTURE;
    }

    // 4b. allowlist enforcement (bd myconfig-mo3.1/myconfig-6di.2): the
    // merged `allow-domains`/`connect-ports`/`listen-ports` are
    // backend-agnostic policy — only the nono backend can enforce
    // them today (per-domain via nono's proxy, per-port via
    // Landlock/seccomp). A finer policy that a backend silently
    // ACCEPTS-AND-IGNORES would be a security bug, so the run is
    // refused: bubblewrap shares or unshares the whole network
    // namespace (`--share-net`/nothing) — it cannot filter per
    // domain or port; podman-gvisor's pasta does not filter by
    // domain either (bd myconfig-6di.3). The refusal sits BEFORE the
    // session clone (a broken configuration must create nothing)
    // and BEFORE the `--dry-run` early return, so a dry run audits
    // the refusal too.
    // Resource limits (config.md D23) the selected backend cannot
    // enforce: a warning, not a refusal — the user layer sets them
    // host-wide, and a bubblewrap run must not fail over a limit
    // meant for the podman backends. `pids-limit` on podman-krun is
    // dropped below, where the krun limits are mapped.
    let unenforced_limits: Vec<&str> = match backend {
        "podman-gvisor" => Vec::new(),
        // The VM tiers (backends.md D2/D3/D9) enforce memory/cpus
        // (they size the VM itself, krun.rs) and REFUSE pids-limit
        // in the builder (no pids controller is wired for a whole
        // VM) — no warning arm, the builder's refusal is the audit.
        // Asked of the registry (bd myconfig-9wkp.2).
        b if backends::find(b).is_some_and(|row| row.sizes_sandbox) => {
            [merged.pids_limit.is_some().then_some("pids-limit")]
                .into_iter()
                .flatten()
                .collect()
        }
        _ => [
            merged.memory.is_some().then_some("memory"),
            merged.cpus.is_some().then_some("cpus"),
            merged.pids_limit.is_some().then_some("pids-limit"),
        ]
        .into_iter()
        .flatten()
        .collect(),
    };
    if !unenforced_limits.is_empty() {
        eprintln!(
            "mysbx: warning: the `{backend}` backend does not enforce {}; ignored",
            unenforced_limits
                .iter()
                .map(|k| format!("`{k}`"))
                .collect::<Vec<_>>()
                .join(", ")
        );
    }

    // The store-disk mode gate (docs/design/guest-store.md): `baked`
    // asks for the guest-own store disk — only the two VM backends
    // can attach one (the virtio-blk device of krun_add_disk2; D9
    // keeps the qemu twin on the same guest contract). A backend
    // that cannot attach the disk warns and falls back to the host
    // store rather than refusing the run. `resolved_store()` never
    // defaults `baked` onto a non-VM backend, so reaching this gate
    // `baked` means a layer asked for it (or a VM run took the baked
    // default).
    if merged.resolved_store().is_baked()
        && !backends::find(backend).is_some_and(|row| row.store_disk)
    {
        eprintln!(
            "mysbx: warning: store = \"baked\" needs a store disk the sandbox owns — only the `krun` and `microvm-qemu` backends attach one; the `{backend}` backend cannot"
        );
        eprintln!(
            "  falling back to `store = \"host\"` — switch the backend to a VM one to get the narrowing"
        );
        merged.store = Some(config::Store::Host);
    }

    let allowlist_keys = merged.allowlist_keys();
    // The proxy-only profile (docs/design/config.md D20, bd
    // myconfig-mo3.2.3): `network = "proxy-only"` grants only the host
    // model endpoint. It is enforced by the backends whose registry
    // row says so
    // ([`backends::Backend::network_proxy_only`]) and REFUSED by every
    // other backend with a backend-specific
    // reason, before the session clone and before the `--dry-run`
    // return (a dry run audits the refusal too). The cross-layer
    // allowlist contradiction is refused here as well — EXCEPT the
    // bubblewrap pairing (docs/design/egress-connect.md E7, bd
    // myconfig-ew9s): the keys ride the profile's broker transport as
    // CONNECT-table rows, they do not widen the network (the netns
    // stays empty). The SAME-file form is a schema error on every
    // backend EXCEPT bubblewrap (config.rs).
    // The broker pin, read ONCE here for the GATE (E12): the
    // registry's `Broker` arm asks it — "enforceable only with a
    // broker pinned" — so the allowlist decision sees the transport
    // before, not after, the profile's `resolve_egress` below (the
    // same environment cannot change between the two reads; the
    // value itself is still read there, where the channel is
    // built).
    let broker_pinned = env_opt("MYSBX_EGRESS_BROKER").is_some();
    // Whether THIS run is the bubblewrap pairing: the keys ride the
    // broker's CONNECT lane (E7). The registry's `Broker` arm says the
    // backend CAN enforce them this way; the pin says the transport
    // exists; the profile says the netns is the empty one.
    let broker_pairing = merged.network == config::Network::ProxyOnly
        && !allowlist_keys.is_empty()
        && matches!(
            backends::find(backend).map(|row| row.allowlist),
            Some(backends::Allowlist::Broker)
        )
        && broker_pinned;
    // The fvi public profile (bd myconfig-fvi): `network = "public"`
    // rides the SAME transport as `proxy-only` (the empty netns and
    // the per-run broker), so the registry decides who may run it —
    // and an allowlist under it is REFUSED on every backend: the
    // public lane's rule is the deny set, a table next to it would be
    // a second policy the broker's argv cannot even express
    // (`--public` and the table flags are mutually exclusive).
    // Refused before the session clone and before the `--dry-run`
    // return, like every network gate.
    if merged.network == config::Network::Public {
        if !allowlist_keys.is_empty() {
            return crate::hints::refuse(format_args!("network = \"public\" is the broker's deny-set lane; an allowlist ({}) next to it is a second policy the lane cannot express — drop the keys or use network = \"shared\" (docs/design/config.md D21)", allowlist_keys
                    .iter()
                    .map(|k| format!("`{k}`"))
                    .collect::<Vec<_>>()
                    .join(", ")), crate::hints::ALLOWLIST_NEEDS_PROXY_ONLY);
        }
        if !backends::find(backend).is_some_and(|row| row.network_public) {
            let reason = match backend {
                // Enforced proxy-only since bd myconfig-eov2 (n8kv.2
                // C5), but the PUBLIC lane stays bubblewrap-only (bd
                // myconfig-fvi's registry decision): the lane is the
                // broker's `--public` CONNECT mode, and only the
                // bubblewrap backend carries that lane today.
                "podman-gvisor" => {
                    "the public lane is the broker's --public CONNECT mode, carried only by the bubblewrap backend (bd myconfig-fvi); the proxy-only transport is not a public transport"
                }
                "podman-krun" | "krun" => {
                    "libkrun's TSI is an UNFILTERED proxy: the VMM dials whatever the guest connects to, from a netns with a default route"
                }
                // bd myconfig-nakf investigated the two candidate
                // mechanisms and both were refused by design: SLiRP's
                // restrict=on drops ALL outbound (a forwards-only
                // shape, not internet-without-LAN), passt's
                // --no-map-gw only stops the gateway-to-host remap
                // (the guest still NATs to the LAN). The denial set
                // needs a per-run netns with nftables (n8kv.2's
                // default-deny transports) — until then the refusal
                // is the honest answer.
                "microvm-qemu" => {
                    "the SLiRP net device always has a gateway route; SLiRP's restrict=on cannot express the lane (it drops all outbound, not the LAN only)"
                }
                "microvm-ch" => {
                    "passt's vhost-user net device always has a gateway route; --no-map-gw only stops the gateway remap, the guest would still reach the LAN"
                }
                "nono" => {
                    "the layered tier maps its own grant model over the netns; its argv builder cannot express the deny set"
                }
                _ => "the backend cannot express a public-internet-without-LAN network",
            };
            eprintln!(
                "mysbx: network = \"public\" is not enforced on the `{backend}` backend — {reason} (bd myconfig-fvi, docs/design/config.md D21); the run is refused, never weakened to a shared network"
            );
            eprintln!(
                "  switch the backend to `bubblewrap` for the profile, or drop network = \"public\""
            );
            crate::hints::print(crate::hints::NETWORK_NOT_ENFORCED);
            return EXIT_INFRASTRUCTURE;
        }
    }

    if merged.network == config::Network::ProxyOnly {
        // The bubblewrap pairing is exempt from the contradiction
        // refusal (E7): there the keys are the broker's TABLE, not a
        // second network policy — the pin-vs-no-pin distinction is
        // the registry gate's to make below (E12: the `Broker` arm asks
        // the pin), so this block must not eat it.
        let broker_row = matches!(
            backends::find(backend).map(|row| row.allowlist),
            Some(backends::Allowlist::Broker)
        );
        if !allowlist_keys.is_empty() && !broker_row {
            return crate::hints::refuse(format_args!("network = \"proxy-only\" grants only the host model endpoint; an allowlist ({}) contradicts it — the allowlist keys describe a shared network (docs/design/config.md D20/D21); drop the keys or share the network", allowlist_keys
                    .iter()
                    .map(|k| format!("`{k}`"))
                    .collect::<Vec<_>>()
                    .join(", ")), crate::hints::ALLOWLIST_NEEDS_PROXY_ONLY);
        }
        if !backends::find(backend).is_some_and(|row| row.network_proxy_only) {
            let reason = match backend {
                // The podman-gvisor profile is ENFORCED since bd
                // myconfig-eov2 (n8kv.2 C5); this arm is unreachable
                // for it — the registry row admits it upstream and the
                // channel resolution below fails closed on the pins.
                // Kept as a named arm so a registry regression names
                // the transport, not a generic "cannot express".
                "podman-gvisor" => {
                    "the egress channel did not resolve (MYSBX_PODMAN_EGRESS_RELAY / the broker pins); the refusal is fail-closed, never a shared network"
                }
                // bd myconfig-n8kv.2 C6: the podman-krun refusal is
                // PERMANENT — not a "not yet" like the direct-VM
                // transports (whose C2-C4/C5 beads may still lift
                // theirs). TSI has no per-domain/port hook, and a
                // broker socket cannot cross virtio-fs.
                "podman-krun" => {
                    "libkrun's TSI is an UNFILTERED proxy: the VMM dials whatever the guest connects to, from a netns with a default route — and AF_UNIX sockets do not cross virtio-fs, so no default-deny transport exists (a permanent refusal)"
                }
                // The krun profile is ENFORCED since bd
                // myconfig-ild7 (n8kv.2 C3); this arm is unreachable
                // for it — the registry row admits it upstream and
                // `spec_of` fails closed when the channel is absent
                // (a run that lost its broker pins never reaches
                // the explicit-vsock argv).
                "krun" => {
                    "the egress channel did not resolve (the broker pins); the refusal is fail-closed, never a shared network"
                }
                // The microvm-qemu profile is ENFORCED since bd
                // myconfig-krab (n8kv.2 C4); this arm is unreachable
                // for it — the registry row admits it upstream and
                // `spec_of` fails closed when the channel is absent.
                // Kept as a named arm so a registry regression names
                // the transport, not a generic "cannot express".
                "microvm-qemu" => {
                    "the egress channel did not resolve (the broker pins); the refusal is fail-closed, never a shared network"
                }
                // The microvm-ch profile is ENFORCED since bd
                // myconfig-fo1r (n8kv.2 C2); this arm is unreachable
                // for it — the registry row admits it upstream and
                // `spec_of` fails closed when the channel is absent
                // (a run that lost its broker pins never reaches
                // the vsock argv). Kept as a named arm so a registry
                // regression names the transport, not a generic
                // "cannot express".
                "microvm-ch" => {
                    "the egress channel did not resolve (the broker pins); the refusal is fail-closed, never a shared network"
                }
                _ => "the backend cannot express a default-deny network",
            };
            eprintln!(
                "mysbx: network = \"proxy-only\" is not enforced on the `{backend}` backend — {reason} (docs/design/config.md D20); the run is refused, never weakened to a shared network"
            );
            eprintln!(
                "  switch the backend to `bubblewrap` (or `nono`) for the profile, or drop `network = \"proxy-only\"`"
            );
            crate::hints::print(crate::hints::NETWORK_NOT_ENFORCED);
            return EXIT_INFRASTRUCTURE;
        }
    }

    if !allowlist_keys.is_empty() {
        // Asked of the registry (bd myconfig-mo3.2.1, restructured bd
        // myconfig-ew9s): the row's `allowlist` is D21's enforcement
        // table. `NonosEgress` enforces the keys itself.
        // `Broker` names the bwrap-built tiers whose per-run egress
        // broker enforces them through its CONNECT lane — the E7
        // pairing: only under `network = "proxy-only"` (the empty
        // netns; under a shared network a proxy is advisory — probed
        // live, `curl --noproxy '*'` walks past it) and only with a
        // broker pinned (no broker, no transport; the run is
        // refused, never advisory). `Refused` refuses outright.
        // Never accepted-and-ignored in any arm.
        let enforcing = match backends::find(backend).map(|row| row.allowlist) {
            Some(backends::Allowlist::NonosEgress) => true,
            Some(backends::Allowlist::Broker) => broker_pairing,
            _ => false,
        };
        if !enforcing {
            // The Broker row's two refusals get their own reasons: the
            // transport and the spelling each name the fix.
            if matches!(
                backends::find(backend).map(|row| row.allowlist),
                Some(backends::Allowlist::Broker)
            ) {
                if merged.network.is_shared() {
                    eprintln!(
                        "mysbx: the configuration sets {} — the `{backend}` backend enforces them only through the per-run egress broker's CONNECT lane, which needs the empty netns of network = \"proxy-only\"; a proxy next to a shared network is advisory (curl --noproxy '*' walks past it)",
                        allowlist_keys
                            .iter()
                            .map(|k| format!("`{k}`"))
                            .collect::<Vec<_>>()
                            .join(", ")
                    );
                    eprintln!(
                        "  set network = \"proxy-only\" (docs/design/egress-connect.md E7) or drop the keys"
                    );
                } else {
                    eprintln!(
                        "mysbx: the configuration sets {} — the `{backend}` backend enforces them through the per-run egress broker, but this build pinned no broker (MYSBX_EGRESS_BROKER); a run without the transport is refused, never advisory",
                        allowlist_keys
                            .iter()
                            .map(|k| format!("`{k}`"))
                            .collect::<Vec<_>>()
                            .join(", ")
                    );
                    eprintln!(
                        "  enable the broker (myconfig.ai.dev.mysbx pins MYSBX_EGRESS_BROKER) or drop the keys"
                    );
                }
            } else {
                eprintln!(
                    "mysbx: the configuration sets {} — the `nono` backend enforces them itself, the `bubblewrap` backend through its egress broker (a pin and network = \"proxy-only\"); the `{backend}` backend can do neither (the podman backends dial from an unfiltered netns — pasta on `podman-gvisor`, libkrun's TSI proxy on `podman-krun`, bd myconfig-6di.3/myconfig-6di.5.5)",
                    allowlist_keys
                        .iter()
                        .map(|k| format!("`{k}`"))
                        .collect::<Vec<_>>()
                        .join(", ")
                );
                eprintln!("  a finer network policy is refused, never accepted-and-ignored — switch the backend, or drop the keys");
            }
            crate::hints::print(crate::hints::ALLOWLIST_NOT_ENFORCED);
            return EXIT_INFRASTRUCTURE;
        }
        // The same contradiction the nono argv builder refuses as
        // defense in depth (Error::AllowlistUnderDeniedNetwork),
        // refused here for EVERY backend: `network = none` denies
        // the network, an allowlist names what may be reached — both
        // cannot hold at once.
        if merged.network.is_none() {
            return crate::hints::refuse(format_args!("network = false denies the network; an allowlist ({}) contradicts it — drop the keys or share the network", allowlist_keys
                    .iter()
                    .map(|k| format!("`{k}`"))
                    .collect::<Vec<_>>()
                    .join(", ")), crate::hints::ALLOWLIST_NEEDS_PROXY_ONLY);
        }
        // The allowlist honesty rules (bd myconfig-a14,
        // bd myconfig-6di.4.4), generalized to every ENFORCING backend
        // (bd myconfig-ew9s, egress-connect.md E9): `listen-ports`
        // alone does not restrict outbound — an allowlist that does
        // not restrict is a lie — and URL/path-form
        // `allow-domains` entries would need TLS interception no
        // enforcing backend has. Both are REFUSED here, before the
        // session clone, so a broken configuration creates nothing.
        // The nono argv builder re-runs the same pure predicate as
        // defense in depth; the broker's own table validation is the
        // second layer on the bubblewrap path.
        if enforcing {
            if let Err(e) = nono::validate_allowlist(&merged) {
                return crate::hints::refuse(e, crate::hints::ALLOWLIST_NOT_ENFORCED);
            }
            // The broker table's own honesty rule (bd myconfig-ew9s,
            // egress-connect.md E10 CORRECTED by review finding 3):
            // the table's two axes are the HOST (allow-domains) and
            // the PORT (connect-ports), and a table naming only hosts
            // is refused — the unrestricted port axis it implied
            // cannot be expressed in the Landlock fence, so the fence
            // would grant only the upstream port while claiming the
            // widening. The broker re-runs the same refusal
            // fail-closed (exit 70, before its socket) as defense in
            // depth; this gate keeps the refusal ahead of the session
            // clone and the dry-run return.
            if broker_pairing && !merged.allow_domains.is_empty() && merged.connect_ports.is_empty()
            {
                return crate::hints::refuse(
                    format_args!(
                        "allow-domains ({}) names the CONNECT lane's HOST axis, \
                     but no connect-ports names its PORT axis — a domains-only table \
                     promised an unrestricted port axis the Landlock fence cannot \
                     express; name the ports too (e.g. [443, 80]) \
                     (docs/design/egress-connect.md E10)",
                        merged.allow_domains.join(", ")
                    ),
                    crate::hints::ALLOWLIST_NEEDS_PROXY_ONLY,
                );
            }
        }
    }

    // The `[[host-services]]` rows (bd myconfig-db56, docs/design/
    // egress-host-services.md E15, config.md D34): rows reach the
    // host ONLY through the per-run broker's forward, so the key is
    // legal only next to the transport that terminates at one —
    // `network = "proxy-only"` on a Broker-row backend. Every other
    // combination is refused before the session clone and before the
    // `--dry-run` return (a dry run audits it), with the reason
    // naming the row class: a forward next to a shared network is
    // nothing at all (the payload would reach the host directly),
    // next to `public` it is a second policy the lane cannot express,
    // and on nono/podman-krun it has no broker to ride.
    if !merged.host_services.is_empty() {
        let broker_row = matches!(
            backends::find(backend).map(|row| row.allowlist),
            Some(backends::Allowlist::Broker)
        );
        let names = merged
            .host_services
            .iter()
            .map(|r| format!("`{}`", r.name))
            .collect::<Vec<_>>()
            .join(", ");
        if !broker_row {
            eprintln!(
                "mysbx: the configuration names host services ({names}) — the `{backend}` backend has no per-run egress broker to forward them through; the nono backend enforces its own allowlist lane and libkrun's TSI is an unfiltered proxy (docs/design/config.md D34, open decision 12)"
            );
            eprintln!(
                "  switch the backend to `bubblewrap` (or another broker-channel backend) with network = \"proxy-only\", or drop the rows"
            );
            crate::hints::print(crate::hints::HOST_SERVICES_NEED_BROKER);
            return EXIT_INFRASTRUCTURE;
        }
        if merged.network.is_public() {
            return crate::hints::refuse(format_args!("network = \"public\" is the broker's deny-set lane; host-service rows ({names}) next to it are a second policy the lane cannot express — drop the rows or use network = \"proxy-only\" (docs/design/config.md D34)"), crate::hints::HOST_SERVICES_NEED_BROKER);
        }
        if merged.network != config::Network::ProxyOnly {
            eprintln!(
                "mysbx: the configuration names host services ({names}) — a row's forward rides the per-run egress broker, which only a network = \"proxy-only\" run starts; next to a shared or absent network the payload reaches the host directly and the rows are nothing at all (docs/design/config.md D34)"
            );
            eprintln!(
                "  set network = \"proxy-only\" (docs/design/egress-host-services.md E15) or drop the rows"
            );
            crate::hints::print(crate::hints::HOST_SERVICES_NEED_BROKER);
            return EXIT_INFRASTRUCTURE;
        }
    }

    // The `network = "proxy-only"` channel (docs/design/config.md D20,
    // bd myconfig-mo3.2.6): resolve and validate the wrapper's pins in
    // step 4b — BEFORE the session clone (step 4a) and before the
    // `--dry-run` return — so a broken configuration creates nothing.
    // The missing-setting, path-shape and — for a REAL run only —
    // socket-existence refusals live here; the argv builder later takes
    // the same values as a `bwrap::EgressChannel`.
    let egress: Option<EgressPins> = match resolve_egress(
        merged.network,
        backend,
        dry_run,
        // The CONNECT-lane table, threaded for the E7 pairing (bd
        // myconfig-ew9s): non-empty only when the gates above already
        // admitted keys + `proxy-only` on the broker backends; every
        // other run resolves the channel without a table.
        if matches!(
            backends::find(backend).map(|row| row.allowlist),
            Some(backends::Allowlist::Broker)
        ) {
            merged.allow_domains.clone()
        } else {
            Vec::new()
        },
        merged.connect_ports.clone(),
        merged.host_services.clone(),
    ) {
        Ok(pins) => pins,
        Err(()) => return EXIT_INFRASTRUCTURE,
    };
    // Nothing may mount or persist over the directory the channel binds.
    // The argv builder checks this too; checking it here as well keeps
    // the refusal ahead of the state dirs, the SSH key and the clone.
    if egress.is_some() {
        if let Err(e) = bwrap::check_egress_dir(&merged.mounts, &merged.effective_state_dirs()) {
            return crate::hints::refuse(e, crate::hints::MOUNT_INVALID);
        }
    }

    // The credential rules of `network = "proxy-only"` (docs/design/config.md
    // D28, bd myconfig-t24): the profile is the no-key path — the host
    // LiteLLM proxy holds the model credential — so no config layer may
    // put one into the sandbox. Refused here, before the session clone
    // and before the `--dry-run` early return (a dry run audits it too).
    // The forward-env DROP (rule 6a/6d) happens later, in
    // `collect_host_env`; this only refuses what it cannot drop.
    if merged.network == config::Network::ProxyOnly {
        // The refusal names the FILE and the KEY, from the offenders
        // recorded before the merge.
        if let Some((path, table, key)) = credential_offences.first() {
            if table == "env" {
                eprintln!(
                    "mysbx: {}: [env] {key} looks like a model credential, and \
                     network = \"proxy-only\" keeps credentials on the host \
                     (docs/design/config.md D28) — the host LiteLLM proxy holds \
                     the model key; drop the entry",
                    path.display()
                );
            } else {
                eprintln!(
                    "mysbx: {}: [nix] {key} carries a credential, and \
                     network = \"proxy-only\" keeps credentials on the host \
                     (docs/design/config.md D28) — drop the setting",
                    path.display()
                );
            }
            crate::hints::print(crate::hints::CREDENTIAL_SHAPED_ENV);
            return EXIT_INFRASTRUCTURE;
        }
    }

    // The nested-virt backend gate (docs/design/config.md D27), the
    // feature axis: `nested-virt = true` is a FEATURE request, and a
    // backend that does not have the feature WARNS and drops the key
    // — the run proceeds, exactly like the `store = "baked"`
    // fallback and the D23 unenforced limits below. It is never a
    // refusal: a missing feature only ever removes capability, and
    // only a key that would weaken or widen a BOUNDARY refuses (a
    // network narrowing, an allowlist, the merge's user-deny
    // upgrade). The two direct VM backends honor the key; on krun the
    // guest kernel has no KVM at all (libkrunfw 5.3.0 ships
    // CONFIG_KVM unset, libkrun 1.17.4's krun_set_nested_virt is
    // macOS-only), and the container/bwrap tiers have no VM to nest.
    // A dropped key never reaches a later stage — the host's nested
    // pre-flight below, the launcher argv and the `--verbose` report
    // all read `merged.nested_virt`, so clearing it here is what
    // makes "warned" mean "this run does not have the feature". The
    // warning sits BEFORE the session clone and shows on `--dry-run`
    // too.
    if merged.nested_virt
        && backends::find(backend)
            .is_some_and(|row| row.nested_virt == backends::MissingFeature::WarnAndDrop)
    {
        eprintln!(
            "mysbx: warning: the `{backend}` backend cannot hand the guest nested \
             virtualization (docs/design/config.md D27); nested-virt = true is dropped"
        );
        eprintln!(
            "  the key switches the microvm-qemu / microvm-ch launcher to -cpu host with \
             accel=kvm, so the guest gets its own /dev/kvm; the krun backends ship guests \
             without KVM (libkrunfw 5.3.0 has CONFIG_KVM unset, and libkrun's \
             krun_set_nested_virt is macOS-only in the pinned 1.17.4) and the \
             container/bwrap tiers have no VM to nest"
        );
        eprintln!(
            "  switch the backend to `microvm-qemu` or `microvm-ch` to get nested \
             virtualization, or drop the key"
        );
        merged.nested_virt = false;
    }

    // 4c. the orca multiplexer's backend support (bd myconfig-2m8):
    // `multiplexer = "orca"` is the one value whose payload is not a
    // terminal — the Orca runtime server, an Electron app shipped as
    // an AppImage and started through `appimage-run` with its own
    // Xvfb auto-start (nix/orca-entry.nix). That payload needs what
    // only the bubblewrap backend provides: the real device set,
    // `--dev`'s pty/`/dev/shm` surface and an unmediated syscall
    // stream. The nono backend would accept the selection today — its
    // grants cover the mux socket dirs, not the Electron/X11 socket
    // and syscall surface the runtime actually touches (the waypipe
    // audit of bd myconfig-6di.4.6 covered waypipe's syscalls, never
    // Electron's) — so the session would die mid-startup, a broken
    // half-run discovered only after the fact; and on the podman
    // backends even an in-image orca entry could not run: the image
    // carries no AppImage runtime, no Xvfb, no Electron closure, and
    // runsc has no X/display story. A selection a backend cannot
    // deliver is refused here — exit 70, before the session clone (a
    // broken configuration creates nothing) and before the `--dry-run`
    // early return (a dry run audits the refusal too) — the same
    // accepted-never-ignored rule the allowlist refusal above follows.
    // `run -- CMD` never starts a session (cli.md D11), so the
    // refusal sees only the interactive payload's choice.
    if matches!(payload, bwrap::Payload::Shell)
        && merged.multiplexer == config::Multiplexer::Orca
        && backend != "bubblewrap"
    {
        eprintln!(
            "mysbx: multiplexer = \"orca\" is not supported on the `{backend}` backend \
             (bd myconfig-2m8)"
        );
        eprintln!(
            "  the orca payload is the Orca runtime server — an Electron AppImage \
             started via appimage-run with its own Xvfb; the nono backend's \
             grants do not cover the Electron/X11 socket and syscall surface, \
             and the gvisor image ships no AppImage/Xvfb runtime at all"
        );
        eprintln!(
            "  switch the backend to `bubblewrap` for an orca session, or select \
             another multiplexer"
        );
        crate::hints::print(crate::hints::MULTIPLEXER_BACKEND_REFUSED);
        return EXIT_INFRASTRUCTURE;
    }

    // 4d. the podman-krun backend's first-cut refusals (docs/design/
    // backends.md D2, bd myconfig-6di.5.3): the waypipe display is
    // refused until its host-client socket bind over virtio-fs under
    // a libkrun guest is verified — the runsc audit does not carry
    // over, a virtio-fs bind is a different mount path than runsc's
    // gofer, and a feature that cannot be verified is never accepted
    // and silently ignored (the same rule every backend follows).
    // Multiplexer sessions need no arm here: they run the in-image
    // entry script (`MYSBX_PODMAN_MUX_ENTRY_*`), whose sockets stay
    // guest-internal (the tmux socket dir is the guest's /dev/shm on
    // krun, podman_gvisor.rs `KRUN_MUX_SOCKET_DIR`); an unpinned one
    // is refused by the argv builder (`MultiplexerUnavailable`).
    // AF_UNIX-over-virtio-fs is why the
    // socket-touching features stay refused on krun (verified
    // against the libkrun sources in bd myconfig-6di.5.4): the
    // virtiofs server passes INODES (passthrough.rs forwards
    // stat/read/write/mknod calls), never live socket objects — a
    // socket file created on the host reaches the guest as a dead
    // inode, and a guest bind()/connect() has no host socket object
    // to reach, so any feature built on a socket crossing the
    // virtiofs root would half-run and die. Sockets must live on
    // guest tmpfs — which needs an in-image entry and a live-
    // validated mount, both still outstanding (bd myconfig-6di.5.7).
    // The refusal sits BEFORE the session clone (a broken
    // configuration creates nothing) and before the `--dry-run`
    // early return, so a dry run audits the refusal too.
    // The microvm-qemu backend shares the refusal (backends.md D9):
    // its virtiofsd servers are the SAME passthrough kind, so the
    // AF_UNIX-over-virtio-fs gap applies verbatim.
    if merged.display.is_waypipe() && backends::find(backend).is_some_and(|row| row.waypipe_refused)
    {
        eprintln!(
            "mysbx: display = \"waypipe\" is not supported on the `{backend}` backend \
             (first cut, docs/design/backends.md D2)"
        );
        eprintln!(
            "  the waypipe channel needs an AF_UNIX socket that crosses virtio-fs, \
             which passes inodes, not live socket objects — the socket must live \
             on guest tmpfs, which needs an in-image entry (bd myconfig-6di.5.4, \
             live validation bd myconfig-6di.5.7)"
        );
        eprintln!("  set display = \"off\", or switch the backend to `podman-gvisor`");
        crate::hints::print(crate::hints::DISPLAY_BACKEND_REFUSED);
        return EXIT_INFRASTRUCTURE;
    }

    // State and keys are CREATED only after every refusal above (bd
    // myconfig-mo3.2.6): a broken configuration must leave nothing
    // behind — no state directories, no SSH key, no clone.
    // The state-dir backing stores (docs/design/config.md D15): one
    // directory per merged `state-dirs` entry under
    // `<sidecar>/state/`, so the rw binds of the argv have an existing
    // source (bwrap needs one) and the payload's writes persist there
    // across runs. After the merge (the entries come from every layer)
    // and after every refusal above (a broken configuration creates
    // nothing), and only for a real run — `--dry-run` stays
    // side-effect-free and prints the argv with the would-be sources.
    // Creation is idempotent; a failure is a runtime error like the
    // sidecar creation above.
    //
    // A run with `ssh-key` additionally generates the keypair under
    // `<sidecar>/state/.ssh/` — the same state tree, the same
    // live-runs-only gate: the dry run audits the bind, the real run
    // ends with a usable keypair. The keypair is unconditional
    // (docs/design/config.md D22): every run binds it.
    //
    // In a CLONE run the `state-dirs` are NOT handled at all
    // (workspace.md D4): no backing store is created, nothing is
    // bound — per-session versus shared agent state is deliberately
    // deferred to a follow-up bead. Scratch space stays the tmpfs
    // home and `/tmp`, as in any run.
    if !preflight_only && session.is_none() {
        if let Err(msg) = ensure_state_dirs(&repo, &merged.state_dirs) {
            return crate::hints::refuse(msg, crate::hints::STATE_DIRS_INVALID);
        }
        // The `ssh-keygen` of the run: the wrapper's pin
        // (`MYSBX_SSH_KEYGEN`, this build's own closure) with the
        // PATH fallback of the unwrapped crate — the same idiom as
        // `MYSBX_BWRAP`. Refused, not ignored: a run whose keypair
        // it cannot generate must not continue with an `~/.ssh`
        // bind that does not exist.
        let keygen = env_or("MYSBX_SSH_KEYGEN", "ssh-keygen");
        if let Err(msg) = ensure_ssh_key(&repo, &repo.sidecar.join("state"), &keygen) {
            return crate::hints::refuse(msg, crate::hints::STATE_DIRS_INVALID);
        }
    }

    // 4a. the session clone (workspace.md D2): the FIRST `--session`
    // run creates it — the one deliberate exception to "a run creates
    // nothing" (cli.md D13), because `--session NAME` is an explicit
    // operator decision that names the thing to be created, like
    // `init` names the sidecar. It creates exactly one thing, at a
    // derived path, reported before the run starts. The refusals
    // name the offending fact (D2): an empty host repo has nothing
    // to clone; a host branch literally named `agent` collides with
    // the reserved `refs/heads/agent/mysbx/*` namespace.
    //
    // `--dry-run` prints the exact `git` commands instead — side
    // effect-free like everything else it prints (cli.md D9), in the
    // same one-argument-per-line format, before the bwrap argv — so
    // the dry run of a first session audits the creation too.
    // Checked AFTER the merge and the backend check, so a broken
    // configuration creates nothing.
    if let Some(session) = &session {
        match session.plan(&repo) {
            session::Plan::Exists => {}
            session::Plan::Create(steps) => {
                if dry_run {
                    session::print_steps(&steps);
                } else if !preflight_only {
                    if let Err(msg) = session::execute(session, &steps) {
                        return crate::hints::refuse(msg, crate::hints::SESSION_INVALID);
                    }
                }
            }
            session::Plan::EmptyHostRepo => {
                return crate::hints::refuse(format_args!("cannot create the session clone: {} has no commits — there is nothing to clone (workspace.md D2)", repo.root.display()), crate::hints::SESSION_INVALID);
            }
            session::Plan::AgentBranch => {
                return crate::hints::refuse(format_args!("cannot create the session clone: {} has a branch named `agent`, which collides with the reserved agent/mysbx/* namespace of the session branches (workspace.md D2)", repo.root.display()), crate::hints::SESSION_INVALID);
            }
        }
    }

    // 4a-bis. the worktrees sibling of a run that STARTS A SESSION
    // (config.md D13, workspace.md D3). Two shapes, one rule — the
    // directory is created when it is missing, so it can be bound:
    //
    //   * a LIVE run: `<repo>__worktrees` beside the repo, the
    //     workmux convention. The bind is what lets `workmux add` and
    //     `git worktree add` work inside the sandbox at all.
    //   * a CLONE run: the SESSION's own
    //     `<sidecar>/clones/NAME__worktrees`, created with the clone
    //     (4a) and bound at the same `<repo>__worktrees` host path.
    //     The host's own sibling is never reached from a session.
    //
    // Only a run that starts an INTERACTIVE session creates: `run --
    // CMD` is a one-shot (cli.md D11, D13) and `--dry-run` is
    // side-effect-free (D9) — both keep whatever the resolution found,
    // so a checkout without a sibling still gives them the narrow
    // sandbox. `--detach` writes through the INNER run, so the outer's
    // `preflight_only` never creates here. Checked after the merge
    // and the backend refusals, like the session clone, so a broken
    // configuration creates nothing.
    if !preflight_only
        && session.is_none()
        && once.is_none()
        && matches!(payload, bwrap::Payload::Shell)
    {
        match repo::ensure_worktrees(&mut repo) {
            Ok(Some(worktrees)) => {
                println!("## created: {} (worktrees sibling)", worktrees.display())
            }
            Ok(None) => {}
            Err(e) => {
                return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
            }
        }
    }

    // 4g. the krun backends' per-run dir sweep (bd myconfig-6xl):
    // BOTH krun variants write pid-named per-run dirs under the
    // sidecar — `gittrust/<pid>/` on podman-krun AND the direct
    // backend, plus `krun-stage/<pid>/` on the direct one — and the
    // previous placement (inside the direct arm only) left
    // podman-krun's debris reclaimed only when a later DIRECT run
    // happened along. Hoisted ABOVE the arm dispatch so either
    // variant's next run sweeps its own and the sibling's debris:
    // the lifecycle comment's claim ("swept by the next run")
    // becomes true for both. Same probe semantics as before — a
    // pid-named dir is removed only when `pid_gone` says the pid is
    // gone (ESRCH): a LIVE parallel run's dirs are never touched,
    // and the sweep is !dry_run-gated (a dry run creates and
    // removes nothing).
    // The sweep runs for every backend with krun-stage debris of its
    // own — the registry's VM-runtime tier (podman-krun's crun/libkrun
    // and the two direct VMs; the predicate keeps the same set the
    // old match arm listed, bd myconfig-9wkp.2).
    if backends::find(backend).is_some_and(|row| row.sizes_sandbox) && !preflight_only {
        for dir in [
            repo.sidecar.join("gittrust"),
            repo.sidecar.join("krun-stage"),
            // The GC-root dirs (bd myconfig-mxu): the same
            // pid-named debris contract — a crashed exec run's
            // roots are released by the next run.
            repo.sidecar.join("gcroots"),
        ] {
            if let Err(msg) = sweep_krun_run_dirs(&dir) {
                return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
            }
        }
    }

    // 5. the argv — its single source is `bwrap::bwrap_argv` (mvp-4).
    let dropped_env: Vec<String> = dropped_forward_env(&merged);
    // The subset that got the D28 rule-6d placeholder (its name matched
    // the credential shape) — the report names them differently from
    // the bare drops.
    let placeholder_env: Vec<String> = dropped_env
        .iter()
        .filter(|n| credential_shape(n))
        .cloned()
        .collect();
    let mut host_env = collect_host_env(&merged);
    // C7b: the tools closure's nodejs MAJOR version, pinned by the
    // Nix wrapper as `MYSBX_NODE_MAJOR` (n8kv idea 13, bd
    // myconfig-f23e). A WRAPPER-SIDE fact — the builders never
    // probe the binary (they are pure, and `node` is not on the
    // sandbox PATH anyway; the pi wrapper execs a store-path
    // node). Unset means the closure carries no nodejs and no
    // injection happens; a set-but-invalid pin is refused, never
    // silently treated as absent.
    let node_major: Option<u32> = match env_opt("MYSBX_NODE_MAJOR") {
        None => None,
        Some(raw) => match raw.trim().parse::<u32>() {
            Ok(major) => Some(major),
            Err(_) => {
                return crate::hints::refuse(
                    format_args!("MYSBX_NODE_MAJOR = `{raw}` is not a valid nodejs major version"),
                    crate::hints::INFRASTRUCTURE,
                );
            }
        },
    };

    // The proxy-variable reservation (backends.md D1's caveat,
    // implemented — bd myconfig-ew9s E13), both halves: the nono
    // domain-allowlist run (nono injects the names, the pinned `env`
    // applies the payload env after that injection) and the
    // bubblewrap E7 pairing (mysbx itself injects `HTTP(S)_PROXY` /
    // `NO_PROXY` after `[env]` for the CONNECT lane). Both filter the
    // same names out of the argv's env segment — computed here from
    // the merged config so the report and the argv cannot drift apart.
    // The pairing's condition mirrors the argv builder's gate exactly:
    // the profile plus a non-empty table (the gate above already
    // refused every other keys-under-profile combination).
    let reserved_env: Vec<String> = {
        let mut names = nono::reserved_proxy_env(&merged, &host_env);
        if merged.network == config::Network::ProxyOnly
            && backends::find(backend)
                .is_some_and(|row| row.allowlist == backends::Allowlist::Broker)
            && (!merged.allow_domains.is_empty() || !merged.connect_ports.is_empty())
        {
            // Exactly the names bwrap.rs injects (E8): nono's control
            // names are not injected under bubblewrap, so they are not
            // reserved there either.
            for name in [
                "HTTP_PROXY",
                "HTTPS_PROXY",
                "http_proxy",
                "https_proxy",
                "NO_PROXY",
                "no_proxy",
            ] {
                if !names.iter().any(|n| n == name) {
                    names.push(name.to_owned());
                }
            }
            // C7b: the toolchain proxy variable rides the same
            // reservation (n8kv idea 13, bd myconfig-f23e) — but
            // only where it is INJECTED: the builder gates the
            // `NODE_USE_ENV_PROXY=1` injection on the wrapper-side
            // nodejs major pin (`MYSBX_NODE_MAJOR`), so a closure
            // whose node is older (or absent) does not reserve the
            // name — an override would be honest there, exactly
            // like nono's control names are not reserved under
            // bubblewrap. The nono backend reserves the name itself
            // (nono::RESERVED_PROXY_NAMES) for its own lane.
            if node_major.is_some_and(|m| m >= bwrap::NODE_ENV_PROXY_MIN_MAJOR) {
                if !names.iter().any(|n| n == "NODE_USE_ENV_PROXY") {
                    names.push("NODE_USE_ENV_PROXY".to_owned());
                }
            }
        }
        names
    };
    // The console size marker (bd myconfig-a2uq, backends.md D9): the
    // qemu guest's serial console carries no winsize, so the caller's
    // terminal size rides the manifest env instead — the init stty's
    // the guest console from it before exec-ing the payload. Only the
    // microvm-qemu backend reads and forwards it: the krun console
    // (libkrun's proxy) carries a real size, and the bwrap/podman
    // tiers set the pty size themselves. A run without a sized
    // terminal (piped, cron) forwards no marker — the init skips its
    // stty step and the one-shot probes stay unchanged.
    if backend == "microvm-qemu" {
        if let Some(size) = console_size() {
            host_env.insert("MYSBX_MICROVM_CONSOLE_SIZE".to_owned(), size);
        }
    }
    // Without the Nix wrapper (item 6 pins MYSBX_SHELL and
    // MYSBX_TOOLS_PATH) the fallbacks are silent and deliberate: /bin/sh
    // for the interactive shell, /usr/bin (a base-bound path) for PATH —
    // so a plain `cargo run` still produces a sane argv. An empty value
    // counts as unset (the same treatment XDG_CONFIG_HOME gets in
    // merge.rs): `MYSBX_BWRAP=""` must not become `Command::new("")`.
    let shell = env_or("MYSBX_SHELL", "/bin/sh");
    let tools_path = env_or("MYSBX_TOOLS_PATH", "/usr/bin");
    // The sanitized nix client configuration (review-2 item 3). There
    // is no fallback on purpose: unset means "bind no nix.conf", never
    // "bind the host's" — that file may carry access-tokens, and a
    // read-only bind hands them to the payload all the same. Under
    // nono the pin is consumed as `NIX_CONF_DIR = <parent of the
    // file>`, which nix reads as a directory containing `nix.conf`
    // — so the pin must be a file NAMED `nix.conf` inside a directory
    // (bd myconfig-bf2); under bwrap the file is bound at
    // /etc/nix/nix.conf regardless of its name.
    let nix_conf = env_opt("MYSBX_NIX_CONF");
    // The multiplexer entry (docs/design/config.md D17): the
    // interactive payload of a run that selected one. Exactly the pin
    // of the SELECTED multiplexer is read (`entry_var`), so a host
    // that carries workmux but not herdr cannot accidentally start
    // the wrong payload. No fallback either — unset means "this build
    // has no such integration", and the argv builder refuses the run
    // instead of quietly starting a plain shell where a session was
    // asked for.
    let mux_entry = merged.multiplexer.entry_var().and_then(env_opt);
    // The podman backends' counterpart: the entry baked into the image
    // (`MYSBX_PODMAN_MUX_ENTRY_*`) — the host store path of
    // `mux_entry` is not mounted there.
    let podman_mux_entry = merged.multiplexer.podman_entry_var().and_then(env_opt);
    // The waypipe pins (docs/design/config.md D18): the host-side
    // `waypipe client` binary, from this build's own closure, and —
    // for the podman-gvisor backend — the in-image `waypipe server`
    // path (`MYSBX_PODMAN_WAYPIPE`, set by the wrapper when the image
    // carries waypipe; the container mounts nothing from the host
    // store, so the host pin cannot serve there). No fallback on
    // purpose: unset means "this build carries no display channel",
    // and a selected display is refused instead of running headless.
    let waypipe_client = env_opt("MYSBX_WAYPIPE");
    let gvisor_waypipe = env_opt("MYSBX_PODMAN_WAYPIPE");
    // `/bin/sh` for the sandbox (see [`bwrap::Params::bin_sh`]):
    // a pin like `MYSBX_NIX_CONF` — unset means "no `/bin/sh` bind",
    // never "the host's" (a host `/bin/sh` is outside mysbx's own
    // closure, so what it resolves to is not reproducible). The Nix
    // wrapper pins bash's `bin/sh`; an unwrapped build runs without
    // the bind, and tmux `run-shell` jobs & co. then fail like they
    // did before the pin existed.
    let bin_sh = env_opt("MYSBX_BINSH");
    // The pinned CA bundle (bd myconfig-938), a pin like
    // `MYSBX_NIX_CONF`: unset means "no env variables are set", never
    // "point at the host's" — the resolver binds of `/etc/ssl` +
    // `/etc/static` carry the host's bundle already, and inventing a
    // path here would point every `SSL_CERT_FILE`-honoring tool at a
    // nonexistent file. The Nix wrapper pins `nss-cacert`'s
    // `ca-bundle.crt` from mysbx's own closure, so the sandbox's TLS
    // trust anchors are reproducible and independent of the host's
    // `/etc` layout.
    let ca_bundle = env_opt("MYSBX_CA_BUNDLE");
    // C7b: credential-free `.npmrc` (n8kv idea 13, bd myconfig-f23e):
    // the file the Nix wrapper GENERATES (registry URL only — the
    // host's `.npmrc` is on the credential denylist and is never
    // read, stripped or whole). Unset means "no npmrc pin", never
    // "point at the host's".
    let npmrc = env_opt("MYSBX_NPMRC");
    // The podman spelling of the same pin: the same store path,
    // which resolves inside the image because imagePackages bakes
    // the package (the egress-relay pin's rule — the container
    // mounts nothing from the host /nix/store).
    let podman_npmrc = env_opt("MYSBX_PODMAN_NPMRC");
    // The podman-gvisor backend's own payload pins (bd
    // myconfig-wao): the container mounts NOTHING from the host
    // `/nix/store`, so the host pins above cannot serve as its
    // payload — the image's own userland does. The defaults are the
    // gVisor agent image's OCI config (agent-image.nix):
    // `/bin/bash` (`Cmd`) and `/bin:/usr/bin` (`Env`), the same
    // userland agent-gvisor sessions run against. Both are
    // operator-overridable per invocation for other images.
    let gvisor_shell = env_or("MYSBX_PODMAN_SHELL", "/bin/bash");
    let gvisor_tools_path = env_or("MYSBX_PODMAN_TOOLS_PATH", "/bin:/usr/bin");
    // Review-3 item 3: the trusted policy files of THIS run, handed to
    // the argv builder so it can refuse any `rw` bind that would expose
    // one to the payload.
    //
    // Only files that exist are named: an absent file granted nothing,
    // so exposing its would-be location writes nothing this run — and
    // the check is not thereby bypassable, because the run that FOLLOWS
    // a payload-created `config.toml` sees an existing file and refuses
    // the very `rw` source that allowed creating it. Steering the next
    // run requires the next run to launch with the policy writable —
    // and that is exactly what this guard forbids.
    //
    // Each path is walked, not merely canonicalized (review-4 item 1):
    // the resolved target AND every directory entry the next run
    // traverses to find it are protected — see [`trusted_policy`] and
    // [`bwrap::PolicyPath`]. Canonicalizing alone would protect the
    // Nix-store target of a Home-Manager-generated user config while
    // leaving the symlink that names it replaceable.
    // The acceptance record (config.md D38): a `--config` override
    // leaves the sidecar's own `config.toml` unguarded, so the record —
    // which turns untrusted repo content into a config layer — must be
    // guarded on its own (D7). Once mode reads no repo config, so the
    // record is irrelevant there.
    let acceptance_record_path = repoconfig::record_path(&repo.sidecar);
    let acceptance_record_guard = (!matches!(mode, RunMode::Once)).then(|| {
        (
            acceptance_record_path.exists(),
            acceptance_record_path.as_path(),
        )
    });
    let policy_paths: Vec<bwrap::PolicyPath> = [
        Some((user_config_exists, user_config_path.as_path())),
        Some((sidecar_config_exists, sidecar_config_path.as_path())),
        acceptance_record_guard,
    ]
    .into_iter()
    .flatten()
    .filter(|(exists, _)| *exists)
    .map(|(_, path)| trusted_policy(path))
    .collect();
    // Build argv based on backend
    // Also determine workspace for the report. Once-mode (cli.md D22)
    // is a third shape beside live and clone: the repo bound rw like
    // a live run, the TEMP ROOT's worktrees at the sibling path.
    let workspace = match (&session, &once) {
        (_, Some(temp)) => bwrap::Workspace::Once {
            worktrees: &temp.worktrees,
        },
        (Some(s), _) => bwrap::Workspace::Clone {
            clone: &s.clone,
            worktrees: &s.worktrees,
        },
        (None, None) => bwrap::Workspace::Live,
    };
    // The report renders the common run parameters (shell, tool PATH,
    // pins) through the bwrap-shaped `Params` — every backend shares
    // those fields, so one struct serves both, and the backend-specific
    // extras (the container image) travel as separate fields below.
    // Under podman-gvisor those fields carry the backend's IMAGE pins
    // (bd myconfig-wao), not the bwrap host pins: the report must not
    // describe a shell/PAYH the argv never sets, and its `nix.conf` /
    // `/bin/sh` / `ca-bundle` absence lines would be false inside an
    // image that provides all three. The multiplexer pin is the same
    // `None` the argv builder gets.
    //
    // The waypipe channel of a `display = "waypipe"` run (D18): the
    // per-run token directory `<sidecar>/waypipe/<pid>` — computed
    // here, ONCE, because the argv builder, the report AND the
    // host-side client spawn below must agree on one path (the socket
    // file is always `<dir>/waypipe.sock`). The backend picks which
    // guest binary wraps the payload: the host closure's waypipe for
    // bubblewrap (`MYSBX_WAYPIPE`, also the client), the in-image waypipe
    // for podman-gvisor (`MYSBX_PODMAN_WAYPIPE`). A backend with no
    // guest binary pinned passes `None` and the argv builder refuses.
    let pid = std::process::id();
    // The detached-run mark of the argv (docs/design/detach.md B7):
    // `MYSBX_DETACHABLE=1` rides the argv of (the inner of) a
    // detached run only — a foreground run's argv stays
    // byte-identical, and no configuration layer can set or unset it
    // (it is emitted after `[env]` in every backend).
    let detachable = matches!(
        mode,
        RunMode::Detached | RunMode::Detachable | RunMode::DetachedInner
    );
    let waypipe_socket_dir = waypipe_socket_dir(&repo, pid);
    let waypipe_socket_dir_str = waypipe_socket_dir.to_string_lossy().into_owned();
    // The guest-root git trust of the krun variant (bd myconfig-zj2):
    // the payload runs as guest root while the repo mounts keep their
    // host ownership (keep-id maps the HOST-side prep only; virtiofs
    // does not rewrite reported ownership), so every ordinary `git`
    // command inside the sandbox fails with `detected dubious
    // ownership`. git's fix is the `safe.directory` config — and it is
    // PROTECTED config: git reads it ONLY from system + global config
    // (config.c read_protected_config: ignore_repo, ignore_worktree,
    // ignore_cmdline — the GIT_CONFIG_COUNT env block is ignored for
    // this key by design), so the only container-channel that works is
    // a config FILE + GIT_CONFIG_GLOBAL. mysbx writes one per run into
    // the sidecar (the waypipe per-run-dir precedent) granting trust
    // EXACTLY to the paths this run binds — the workspace, its
    // approved git-dirs and the worktrees sibling — never `*`
    // (the microvm launcher's same finding, launcher.nix). The file
    // is bound read-only and the payload env points GIT_CONFIG_GLOBAL
    // at it; `[include]` entries keep an operator-seeded global
    // config reachable (GIT_CONFIG_GLOBAL REPLACES the user config
    // path and suppresses the XDG fallback — without the includes a
    // seeded ~/.gitconfig would be silently hidden).
    //
    // Krun-only by construction: the other podman variant's payload
    // is the keep-id-mapped user (uid == host uid), so the ownership
    // check would never fire; setting the trust there would widen
    // nothing yet still be argv noise — a `Some` on the gvisor side
    // is refused by the builder (`GitTrustOnGvisor`).
    //
    // The file is written INSIDE the podman arm, after the /dev/kvm
    // gate: a refused run must not leave sidecar debris (a krun run
    // on a host without /dev/kvm is refused pre-exec, and the trust
    // file would be pure leftovers). The cleanup of a REAL waited
    // run happens after the backend exits, from this same Option.
    let mut git_trust_file: Option<std::path::PathBuf> = None;
    // The per-run krun staging tree (bd myconfig-xpq): the host-side
    // root of the two staged virtiofs devices, created inside the
    // krun arm and cleaned up with the git trust dir's lifecycle.
    let mut krun_stage_dir: Option<std::path::PathBuf> = None;
    // The per-run scratch file of a krun + guest-nix run (bd
    // myconfig-0pi), same lifecycle as the git trust file above:
    // written inside the podman arm, cleaned up after a waited run,
    // swept by the next run otherwise (an exec-mode run cannot clean
    // up — the pid-named file is the waypipe debris model).
    let mut krun_scratch_file: Option<std::path::PathBuf> = None;
    // The per-run GC-root dir of a krun run (bd myconfig-mxu): the
    // session-lifetime store pins above, same lifecycle as the
    // staging tree — cleaned up after a waited run, swept by the
    // next run otherwise.
    let mut krun_gcroot_dir: Option<std::path::PathBuf> = None;
    let waypipe_params: Option<bwrap::Waypipe<'_>> = if merged.display.is_waypipe() {
        // Under podman-krun a waypipe display is refused upstream
        // (step 4d, first cut) — the krun arm of this conditional is
        // unreachable for a refused run and treats the backend like
        // gvisor for the in-image pin either way.
        let guest_bin = if backends::find(backend).is_some_and(|row| row.podman()) {
            gvisor_waypipe.as_deref()
        } else {
            waypipe_client.as_deref()
        };
        guest_bin.map(|guest_bin| bwrap::Waypipe {
            socket_dir: &waypipe_socket_dir_str,
            guest_bin,
        })
    } else {
        None
    };
    let report_waypipe: Option<bwrap::Waypipe<'_>> = waypipe_params.clone();
    // The `network = "proxy-only"` channel (docs/design/config.md D20,
    // bd myconfig-mo3.2.6): step 4b already validated the pins and
    // refused every backend that does not enforce the profile, so the
    // channel is built from those values — the `map` keeps the
    // conversion total without an `expect`.
    // The run binds ITS OWN per-run directory (docs/design/egress.md
    // E3/E4), created a few steps below; the static forwarder unit is
    // gone (E6), so the broker's directory is the only channel source.
    let egress_bind_dir: Option<String> = egress
        .as_ref()
        .map(|pinned| pinned.broker_dir.to_string_lossy().into_owned());
    let egress_params: Option<bwrap::EgressChannel<'_>> =
        match (egress.as_ref(), egress_bind_dir.as_deref()) {
            (Some(pinned), Some(socket_dir)) => Some(bwrap::EgressChannel {
                socket_dir,
                socket: &pinned.socket,
                port: pinned.port,
                relay_bin: &pinned.relay_bin,
                etc_dir: &pinned.etc_dir,
                allow_domains: &pinned.allow_domains,
                connect_ports: &pinned.connect_ports,
                public: pinned.public,
            }),
            _ => None,
        };
    // The podman-gvisor twin of the channel (bd myconfig-eov2 — n8kv.2
    // C5): the SAME per-run broker directory and socket name, but the
    // relay binary is the IN-IMAGE one (`MYSBX_PODMAN_EGRESS_RELAY`,
    // the `MYSBX_PODMAN_WAYPIPE` idiom — this backend mounts nothing
    // from the host `/nix/store`, so the host relay pin would die with
    // ENOENT inside the container) and the look-up files are NOT
    // bound: the image carries its own `/etc`, and podman's `--network
    // none` leaves the container's `hosts` file to podman. `None`
    // whenever the bwrap channel is `None` — the same pins gate both
    // (step 4b), and an unset image-relay pin FAILS CLOSED right
    // here rather than producing a channel whose payload wrap would
    // die at exec time with the container running.
    let podman_egress_relay: Option<String> =
        if egress.is_some() && backends::find(backend).is_some_and(|row| row.podman()) {
            match env_opt("MYSBX_PODMAN_EGRESS_RELAY") {
                Some(relay) => Some(relay),
                None => {
                    return crate::hints::refuse(
                        "network = \"proxy-only\" on the podman-gvisor backend \
                     needs the in-image egress relay (MYSBX_PODMAN_EGRESS_RELAY), \
                     but this build pinned none — bake mysbx-egress-relay into \
                     the container image (myconfig.ai.dev.mysbx.podman.imagePackages \
                     carries it when the host runs LiteLLM) and rebuild, or switch \
                     the backend (docs/design/config.md D20, bd myconfig-eov2)",
                        crate::hints::EGRESS_CHANNEL_MISSING,
                    );
                }
            }
        } else {
            None
        };
    let podman_egress_params: Option<bwrap::EgressChannel<'_>> =
        match (egress.as_ref(), egress_bind_dir.as_deref()) {
            (Some(pinned), Some(socket_dir)) => {
                podman_egress_relay
                    .as_deref()
                    .map(|relay| bwrap::EgressChannel {
                        socket_dir,
                        socket: &pinned.socket,
                        port: pinned.port,
                        relay_bin: relay,
                        etc_dir: &pinned.etc_dir,
                        allow_domains: &pinned.allow_domains,
                        connect_ports: &pinned.connect_ports,
                        public: pinned.public,
                    })
            }
            _ => None,
        };
    let (report_shell, report_tools_path, report_mux_entry) =
        if backends::find(backend).is_some_and(|row| row.podman()) {
            (
                gvisor_shell.clone(),
                gvisor_tools_path.clone(),
                podman_mux_entry.clone(),
            )
        } else {
            (shell.clone(), tools_path.clone(), mux_entry.clone())
        };
    let report_params = bwrap::Params {
        shell: &report_shell,
        tools_path: &report_tools_path,
        bin_sh: if backends::find(backend).is_some_and(|row| row.podman()) {
            None
        } else {
            bin_sh.as_deref()
        },
        nix_conf: if backends::find(backend).is_some_and(|row| row.podman()) {
            None
        } else {
            nix_conf.as_deref()
        },
        ca_bundle: if backends::find(backend).is_some_and(|row| row.podman()) {
            None
        } else {
            ca_bundle.as_deref()
        },
        policy_paths: &policy_paths,
        mux_entry: report_mux_entry.as_deref(),
        agent: agent.as_ref(),
        waypipe: report_waypipe.clone(),
        workspace: workspace.clone(),
        // C7b: credential-free .npmrc on this path (C7b, bd
        // myconfig-f23e): podman has no npmrc pin; bubblewrap
        // carries the wrapper's sanitized copy.
        npmrc: if backends::find(backend).is_some_and(|row| row.podman()) {
            None
        } else {
            npmrc.as_deref()
        },
        node_major,
        // The same `Params` the argv builder takes: the report reads
        // the fields it shows (shell, tools PATH, workspace, …) and
        // leaves `detachable` alone — the verbose report does NOT
        // print the detached mark (B7); the mark is the argv's, and
        // a detached run's report is the outer's pre-flight one.
        detachable,
        inner: None,
        // The egress channel the report's `network:` line describes;
        // the bubblewrap arm below consumes the same value — and a
        // podman run's report names the PODMAN channel (the same
        // directory, socket and port; the relay is the image's), so
        // one line stays honest on every enforcing backend.
        egress: if backends::find(backend).is_some_and(|row| row.podman()) {
            podman_egress_params.clone()
        } else {
            egress_params.clone()
        },
    };
    // The backend dispatch produces the backend binary, the argv and
    // — for podman-gvisor — the container image. Every backend's
    // environment is argv-owned (bwrap's `--clearenv`/`--setenv`,
    // podman's `--env` flags); the layered nono backend builds on
    // bwrap's argv (docs/design/backends.md D1), so it inherits the
    // same mechanism: bwrap carries nono's infrastructure
    // environment, a pinned `env` between nono and the payload
    // applies the payload environment.
    let (backend_bin, argv, image): (_, _, Option<String>) = match backend {
        "bubblewrap" => {
            let params = bwrap::Params {
                shell: &shell,
                tools_path: &tools_path,
                bin_sh: bin_sh.as_deref(),
                nix_conf: nix_conf.as_deref(),
                ca_bundle: ca_bundle.as_deref(),
                policy_paths: &policy_paths,
                mux_entry: mux_entry.as_deref(),
                agent: agent.as_ref(),
                waypipe: waypipe_params.clone(),
                workspace: workspace.clone(),
                // C7b: credential-free .npmrc on this path (C7b, bd
                // myconfig-f23e): the Nix wrapper generates and pins
                // a sanitized copy when one is needed.
                npmrc: npmrc.as_deref(),
                node_major,
                detachable,
                inner: None,
                egress: egress_params.clone(),
            };
            let argv = match bwrap::bwrap_argv(&merged, &repo, &payload, &host_env, &params) {
                Ok(a) => a,
                Err(e) => {
                    eprintln!("mysbx: {e}");
                    crate::hints::print(hint_for_bwrap_error(&e));
                    return EXIT_INFRASTRUCTURE;
                }
            };
            let bwrap_bin = env_or("MYSBX_BWRAP", "bwrap");
            // bwrap's --clearenv + --setenv own the environment.
            (bwrap_bin, argv, None::<String>)
        }
        // The podman-gvisor and podman-krun backends share one argv
        // builder (podman_gvisor.rs): the krun value is a RUNTIME
        // VARIANT (docs/design/backends.md D2) — same layout, same
        // image pinning, only `--runtime` differs (runsc vs the
        // pinned crun+libkrun path).
        "podman-gvisor" | "podman-krun" => {
            use std::borrow::Cow;

            if refuse_renamed_podman_pins("mysbx") {
                return 2;
            }

            // The /dev/kvm doctor check of the krun variant (backends.md
            // D2, bd myconfig-6di.5.2): crun+libkrun starts each run as
            // a KVM microVM through `/dev/kvm`, and a user without rw
            // access (the `kvm` group) gets a host where every krun run
            // would die inside crun with a raw KVM error — a refused
            // run naming `/dev/kvm` is the honest diagnosis. Refused
            // BEFORE the argv and before the `--dry-run` return, so a
            // dry run audits it too. The check is REAL access (an
            // O_RDWR open), never a mode-bit guess: udev ACLs (uaccess)
            // grant per-seat rw outside the mode bits.
            if backend == "podman-krun" && !dry_run && !kvm_available() {
                eprintln!("mysbx: podman-krun: /dev/kvm is not readable+writable for this user");
                eprintln!(
                    "  crun+libkrun starts every run as a KVM microVM through /dev/kvm; \
                     a host without rw access cannot run this backend"
                );
                eprintln!(
                    "  add the user to the `kvm` group (or enable the seat udev ACL), \
                     or switch the backend to `podman-gvisor`"
                );
                crate::hints::print(crate::hints::INFRASTRUCTURE);
                return EXIT_INFRASTRUCTURE;
            }

            // The image reference the runs use — the same pin
            // podman-load-image loads (MYSBX_PODMAN_IMAGE, set by the Nix
            // wrapper when the host builds a gVisor agent image; see
            // loadimage.rs). No fallback: an invented `localhost/…` ref
            // would run a nonexistent image and mislead the operator
            // (bd myconfig-xrt). The krun variant runs the SAME image —
            // the container image is runtime-agnostic.
            let Some(gvisor_image) = env_opt("MYSBX_PODMAN_IMAGE") else {
                eprintln!("mysbx: {backend}: no container image configured");
                eprintln!(
                    "  the Nix wrapper pins MYSBX_PODMAN_IMAGE when the host \
                     builds a gVisor agent image; an unwrapped build sets none"
                );
                if !doctor::enabled_backends()
                    .iter()
                    .filter_map(|name: &&str| crate::backends::find(name))
                    .any(crate::backends::Backend::podman)
                {
                    eprintln!(
                        "  the podman backends are disabled on this host — enable \
                         myconfig.ai.dev.mysbx.podman.enable and rebuild"
                    );
                }
                eprintln!("  set MYSBX_PODMAN_IMAGE <ref>, or switch backends");
                crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                return EXIT_INFRASTRUCTURE;
            };

            // Runtime flags and cgroup manager, mirroring the gvisor
            // tier's rootless defaults (rust/src/state.rs
            // `Env::from_euid` in ../../sandboxes/
            // myconfig.ai.gvisor-agent-sandbox/): a rootless runsc
            // cannot write the (non-delegated) cgroup of its pod, so
            // it must run with the `ignore-cgroups` runtime flag under
            // the cgroupfs manager — without it, runsc fails with
            // "cannot set up cgroup for root: configuring cgroup: …
            // permission denied" (bd myconfig-b13). A root run
            // configures cgroups normally: no runtime flags, and the
            // cgroup-manager flag omitted (podman's own default,
            // usually systemd, owns the hierarchy). Both are
            // operator-overridable per invocation.
            //
            // The krun variant CANNOT share runsc's flags (bd
            // myconfig-6di.5.6): `--runtime-flag` passes the flag to
            // the OCI runtime binary, and crun — unlike runsc — has
            // no `ignore-cgroups` option; the gvisor default would
            // make crun die on an unknown flag. The krun pins are
            // their own variables (MYSBX_KRUN_*), defaulting to no
            // flags; the limits do not depend on cgroups under krun
            // (they are VM annotations, section 8 of the builder),
            // so no rootless special case is needed for them.
            let krun = backend == "podman-krun";
            // The guest-root git trust file (bd myconfig-zj2): a
            // krun run writes it — the payload's only git-side way to
            // trust the approved workspace paths. A --dry-run audits
            // the argv (bind + GIT_CONFIG_GLOBAL) and creates
            // NOTHING; a gvisor run writes nothing and binds
            // NOTHING (the keep-id payload already owns the mounts).
            let git_trust_params = if krun {
                // The approved workspace paths, the same set the
                // argv's section-5 binds mount (bd myconfig-6di.5.4):
                // live = the repo root + its approved git-dirs + the
                // worktrees sibling; clone = the repo path the clone
                // is bound at. `/*` suffixes cover git repos the
                // workspace CONTAINS (submodules, worktree checkouts)
                // — git matches the `/*` form by prefix; the exact
                // entries cover the worktree tops of this repo
                // itself.
                let trusted = match podman_trusted_git_paths(&repo, workspace.clone()) {
                    Ok(paths) => paths,
                    Err(e) => {
                        return crate::hints::refuse(e, crate::hints::GIT_TRUST_INVALID);
                    }
                };
                let libgit2_trusted = libgit2_trusted_paths(&repo, workspace.clone());
                // The share BACKING variants (bd myconfig-n4b): the
                // init bind-mounts each sandbox path from its staging
                // device's slot, and the device mount stays reachable
                // at the backing path. Both trust files name
                // both spellings of every trusted path that IS a
                // share: the same exact-path trust, two views of one
                // tree. The params carry the run's WORKSPACE (the
                // share layout's only input that matters here); the
                // dummy strings fill fields backing_paths never
                // reads, and git_trust is None because the trust
                // files themselves are never trusted paths.
                let trust_params = krun::Params {
                    rootfs: "",
                    shell: "",
                    tools_path: "",
                    ca_bundle: None,
                    mux_entry: None,
                    agent: None,
                    workspace: workspace.clone(),
                    memory: None,
                    cpus: None,
                    git_trust: None,
                    scratch: None,
                    store_disk: None,
                    verbose: false,
                    // The dummy params fill fields backing_paths
                    // never reads — no argv is built from them, so
                    // the detached mark has nothing to reach.
                    detachable: false,
                    egress: None,
                    // C7b: dummy params don't need npmrc.
                    npmrc: None,
                    node_major: None,
                };
                let backing = match krun::backing_paths(&merged, &repo, &trust_params) {
                    Ok(map) => map,
                    Err(e) => {
                        return crate::hints::refuse(e, crate::hints::GIT_TRUST_INVALID);
                    }
                };
                let trusted = krun_trusted_with_backing(&trusted, &backing);
                let libgit2_trusted = krun_trusted_with_backing(&libgit2_trusted, &backing);
                let dir = repo.sidecar.join("gittrust").join(pid.to_string());
                let file = dir.join("gitconfig");
                let system_file = dir.join("system-gitconfig");
                // A --dry-run audits the argv (bind + env) and
                // creates NOTHING; the container path is what a real
                // run would bind.
                if !preflight_only {
                    if let Err(e) = std::fs::create_dir_all(&dir) {
                        return crate::hints::refuse(
                            format_args!(
                                "cannot create the git trust directory {}: {e}",
                                dir.display()
                            ),
                            crate::hints::INFRASTRUCTURE,
                        );
                    }
                    if let Err(e) = std::fs::write(&file, git_trust_text(&trusted)) {
                        return crate::hints::refuse(
                            format_args!("cannot write the git trust file {}: {e}", file.display()),
                            crate::hints::INFRASTRUCTURE,
                        );
                    }
                    git_trust_file = Some(file.clone());
                    let system_text = libgit2_trust_text(&libgit2_trusted, &trusted);
                    if let Err(e) = std::fs::write(&system_file, system_text) {
                        eprintln!(
                            "mysbx: cannot write the git trust file {}: {e}",
                            system_file.display()
                        );
                        let _ = std::fs::remove_dir_all(&dir);
                        crate::hints::print(crate::hints::INFRASTRUCTURE);
                        return EXIT_INFRASTRUCTURE;
                    }
                }
                Some(podman_gvisor::GitTrust {
                    host_file: file.to_string_lossy().into_owned(),
                    container_file: "/etc/mysbx/gitconfig".to_owned(),
                    host_system_file: system_file.to_string_lossy().into_owned(),
                    container_system_file: "/etc/gitconfig".to_owned(),
                })
            } else {
                None
            };

            // The per-run scratch disk of the krun + guest-nix run
            // (bd myconfig-0pi): the guest nix wrappers loop-mount a
            // disk-backed ext4 as the nix scratch so new store paths
            // stop costing VM RAM — the tmpfs scratch of bd
            // myconfig-pz6 becomes the ANNOUNCED fallback. The host
            // half runs only when the wrapper pins a size
            // (`MYSBX_KRUN_SCRATCH_SIZE`, set by the Nix wrapper when
            // `krun.nix.enable` — the same host that bakes
            // e2fsprogs + the loop-mounting guest wrapper into the
            // image). One sparse file per run under
            // `<sidecar>/scratch/`, truncated to the cap (a sparse
            // file: creation costs no disk space, only the guest's
            // writes fill it) and never shared between parallel
            // runs (each run has its own pid-named file — no
            // locking, no stale overlay after an image rebuild).
            //
            // NOT on tmpfs: the file lives in the sidecar, next to
            // the state tree — the whole point is that the bytes
            // reach the DISK, not the RAM. The sweep first: it
            // removes the files of runs whose mysbx pid is gone
            // (crashed or exec-mode runs), never a live parallel
            // run's. A --dry-run audits the bind + env and creates
            // NOTHING.
            let krun_scratch_params = if backend == "podman-krun" {
                // The pin overrides the config layers' `scratch-size`
                // (the same precedence as the direct arm above).
                match env_opt("MYSBX_KRUN_SCRATCH_SIZE").or_else(|| merged.scratch_size.clone()) {
                    Some(size) => {
                        let dir = repo.sidecar.join("scratch");
                        if !preflight_only {
                            if let Err(msg) = sweep_krun_scratch(&dir) {
                                return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                            }
                            let file = dir.join(format!("{pid}.img"));
                            if let Err(msg) = create_krun_scratch(&file, &size) {
                                return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                            }
                            krun_scratch_file = Some(file.clone());
                        }
                        Some(podman_gvisor::KrunScratch {
                            host_file: dir
                                .join(format!("{pid}.img"))
                                .to_string_lossy()
                                .into_owned(),
                            container_file: podman_gvisor::KRUN_SCRATCH_IMG.to_owned(),
                        })
                    }
                    None => None,
                }
            } else {
                None
            };

            let rootless = unsafe { libc_geteuid() != 0 };
            let (cgroup_manager_env, runtime_flags_env, runtime_flags_default) = if krun {
                ("MYSBX_KRUN_CGROUP_MANAGER", "MYSBX_KRUN_RUNTIME_FLAGS", "")
            } else {
                (
                    "MYSBX_GVISOR_CGROUP_MANAGER",
                    "MYSBX_GVISOR_RUNTIME_FLAGS",
                    if rootless { "ignore-cgroups" } else { "" },
                )
            };
            let cgroup_manager = match env_opt(cgroup_manager_env) {
                Some(manager) => Some(manager),
                None if rootless => Some("cgroupfs".to_owned()),
                None => None,
            };
            let runtime_flags_raw = env_or(runtime_flags_env, runtime_flags_default);
            let runtime_flags: Vec<String> = runtime_flags_raw
                .split_whitespace()
                .map(|s| s.to_string())
                .filter(|s| !s.is_empty())
                .collect();

            // Resource limits (only applied when cgroups are enabled on
            // the gvisor variant; the krun variant maps them onto VM
            // annotations regardless, section 8 of the builder).
            // SHARED pins (MYSBX_PODMAN_*): one "resource limits of
            // the sandbox" setting per host, consumed by both variants
            // — gvisor as cgroup flags, krun as VM annotations. What a
            // variant cannot express is refused by the builder, so
            // the sharing never becomes accept-and-ignore.
            // Using Cow to handle both borrowed and owned strings
            // The env pins override the config keys (config.md D23)
            // per invocation. A configured `pids-limit` on krun was
            // warned about above and is dropped; the env pin still
            // reaches the builder, which refuses it.
            let pids_limit = env_opt("MYSBX_PODMAN_PIDS_LIMIT")
                .or_else(|| merged.pids_limit.filter(|_| !krun).map(|n| n.to_string()))
                .map(Cow::from);
            let memory = env_opt("MYSBX_PODMAN_MEMORY")
                .or_else(|| merged.memory.clone())
                .map(Cow::from);
            let cpus = env_opt("MYSBX_PODMAN_CPUS")
                .or_else(|| merged.cpus.clone())
                .map(Cow::from);

            // Cgroups handling: when ignore-cgroups flag is set, skip resource limits
            let ignore_cgroups = runtime_flags.iter().any(|f| f == "ignore-cgroups");
            if !krun
                && ignore_cgroups
                && (pids_limit.is_some() || memory.is_some() || cpus.is_some())
            {
                eprintln!(
                    "mysbx: warning: memory/cpu/pids limits not enforced, \
                     the runtime ignores cgroups"
                );
            }

            // Backend-specific environment pins (MYSBX_PODMAN_ENV): a
            // space-separated list of `KEY=VALUE` entries the Nix
            // wrapper bakes for the podman-gvisor path alone — the
            // model endpoint the host's LiteLLM forwarder serves is
            // reachable under a DIFFERENT URL inside a container than
            // on the host (pasta's `--map-guest-addr` target instead of
            // the host loopback), so it cannot live in the config
            // `[env]` the other backends share. Entries without a `=` are
            // ignored rather than turned into an empty variable name.
            let gvisor_env: Vec<String> = env_or("MYSBX_PODMAN_ENV", "")
                .split_whitespace()
                .filter(|entry| entry.contains('='))
                .map(|entry| entry.to_owned())
                .collect();

            // Network spec: explicit "none" when network is denied, otherwise podman default (shared)
            let pasta_spec = env_opt("MYSBX_PODMAN_PASTA_SPEC");
            let network_spec: Option<&str> = if !merged.network.is_shared() {
                Some("none")
            } else {
                pasta_spec.as_deref()
            };

            // The confining runtime of section 0 (backends.md D2):
            // gvisor runs runsc, the krun variant runs crun built
            // against libkrun (nixpkgs `crun` withLibkrun — the Nix
            // wrapper pins the store path as `MYSBX_KRUN_RUNTIME`;
            // the bare `crun` default serves an unwrapped build's
            // PATH lookup, the same convention as MYSBX_BWRAP's).
            let runtime = if krun {
                env_or("MYSBX_KRUN_RUNTIME", "crun")
            } else {
                "runsc".to_owned()
            };

            // The backend's payload pins are the image's own userland
            // (bd myconfig-wao), never the host store paths of the
            // bwrap pins: `MYSBX_SHELL` & co. name host `/nix/store`
            // paths this backend deliberately does not mount, so the
            // container would die with `no such file or directory` on
            // the first run. The multiplexer entry is likewise the
            // in-image pin (`MYSBX_PODMAN_MUX_ENTRY_*`), never the host
            // `MYSBX_MUX_ENTRY_*`; unpinned, the argv builder refuses
            // the session (`MultiplexerUnavailable`).
            let params = podman_gvisor::Params {
                shell: &gvisor_shell,
                tools_path: &gvisor_tools_path,
                policy_paths: &policy_paths,
                mux_entry: podman_mux_entry.as_deref(),
                agent: agent.as_ref(),
                waypipe: waypipe_params.clone(),
                // The shared workspace of the run — once-mode
                // included (cli.md D22): the podman builders take
                // the same Live/Clone/Once fact every backend gets,
                // never their own recomputation of it.
                workspace: workspace.clone(),
                // Stdio wiring (bd myconfig-jho): the backend is exec'd
                // with mysbx's own stdio, so the container must be
                // attached — `--interactive` always (a one-shot
                // `run -- CMD` may read piped stdin too), `--tty`
                // only when stdin is a real terminal, so a piped
                // one-shot is not forced onto a pty. A detached run
                // is different (docs/design/detach.md B4): the
                // payload always has a terminal — the dtach pty —
                // whatever the outer's stdin was, so the argv
                // (which the inner recomputes) carries `--tty` for
                // both detached modes.
                interactive: true,
                tty: stdin_is_tty() || detachable,
                detachable,
                // Podman-gvisor specific params
                image: &gvisor_image,
                runtime: &runtime,
                krun,
                runtime_flags: &runtime_flags,
                cgroup_manager: cgroup_manager.as_deref(),
                ignore_cgroups,
                network_spec,
                extra_env: &gvisor_env,
                git_trust: git_trust_params,
                run_id: pid,
                krun_scratch: krun_scratch_params,
                // The proxy-only channel of the gvisor variant (bd
                // myconfig-eov2): the in-image relay bind/wrap/env of
                // the lift. `None` on krun by construction (the profile
                // is refused upstream), and the builder re-refuses a
                // channel on the krun variant as defense in depth.
                egress: podman_egress_params.as_ref(),
                pids_limit,
                memory,
                cpus,
                // C7b: credential-free .npmrc on the podman-gvisor
                // path (bd myconfig-f23e): the store path resolves
                // inside the image because imagePackages bakes the
                // package (the egress-relay pin's rule — the
                // container mounts nothing from the host).
                npmrc: podman_npmrc.as_deref(),
                node_major,
            };
            let argv = match podman_gvisor::podman_run_argv(
                &merged, &repo, &payload, &host_env, &params,
            ) {
                Ok(a) => a,
                Err(e) => {
                    eprintln!("mysbx: {e}");
                    // The builder's own row (PR-119 round-2 F), never
                    // the blanket mount-invalid the site printed.
                    crate::hints::print(e.hint());
                    return EXIT_INFRASTRUCTURE;
                }
            };
            let podman_bin = env_or("MYSBX_PODMAN", "podman");
            // podman's --env flags own the environment.
            (podman_bin, argv, Some(gvisor_image))
        }
        // The direct-libkrun backend (backends.md D3, bd
        // myconfig-dak.3/.4): bwrap wraps the mysbx-krun launcher
        // (nix/krun-launcher.nix, dlopen of the pinned libkrun) with
        // only the rootfs, the host store and the shares' host
        // directories visible — the same chain the spike proved live
        // on f13 (bd myconfig-dak.1) — and the launcher starts the
        // VM. The KrunSpec argv (krun.rs) is the launcher's, and it
        // is the INNER argv: the outer argv here is bwrap's, so the
        // `--dry-run` audit shows both layers, like the nono
        // backend's (backends.md D1).
        "krun" | "microvm-qemu" | "microvm-ch" => {
            use std::borrow::Cow;

            // The backend's own spelling of the two launchers' pins
            // (backends.md D9): the microvm-qemu and microvm-ch
            // variants name their own launcher, their own rootfs
            // and the kernel libkrun bundles — the same no-fallback
            // pin rule for all three.
            let (launcher_pin, rootfs_pin, kernel_pin) = match backend {
                "microvm-qemu" => (
                    "MYSBX_MICROVM_QEMU_LAUNCHER",
                    "MYSBX_MICROVM_QEMU_ROOTFS",
                    true,
                ),
                "microvm-ch" => ("MYSBX_MICROVM_CH_LAUNCHER", "MYSBX_MICROVM_CH_ROOTFS", true),
                _ => ("MYSBX_KRUN_LAUNCHER", "MYSBX_KRUN_ROOTFS", false),
            };

            // The /dev/kvm pre-flight (the spike's finding 7: libkrun
            // ABORTS — exit 134, no return code to map — when
            // /dev/kvm cannot be opened; the check is the same real
            // O_RDWR probe the podman-krun variant runs, never a
            // mode-bit guess). Refused before the argv and before
            // the `--dry-run` return, so a dry run audits it too.
            // The qemu variant shares the gate: its default is
            // KVM too (D9's kvm:tcg is the launcher's own fallback
            // mode, a diagnosis — the run pipeline keeps requiring
            // the accelerator a supported run needs).
            if !dry_run && !kvm_available() {
                eprintln!("mysbx: {backend}: /dev/kvm is not readable+writable for this user");
                eprintln!(
                    "  the {backend} backend starts every run as a KVM microVM through /dev/kvm; \
                     a host without rw access cannot run this backend"
                );
                eprintln!(
                    "  add the user to the `kvm` group (or enable the seat udev ACL), \
                     or switch the backend to `bubblewrap` or `podman-gvisor`"
                );
                crate::hints::print(crate::hints::INFRASTRUCTURE);
                return EXIT_INFRASTRUCTURE;
            }
            // The nested-virt pre-flight (docs/design/config.md D27):
            // a nested-virt run needs the HOST kernel's own nesting
            // enabled — /sys/module/kvm_intel/parameters/nested (or
            // kvm_amd) must read Y/1. Skipped by a --dry-run like the
            // /dev/kvm gate above (the audit contract); a real run
            // refuses, naming the sysfs parameter the host must flip —
            // a run that booted the guest without VMX would die at the
            // first nested VM launch, not at the launch where the
            // cause belongs.
            if merged.nested_virt && !dry_run && !nested_virt_supported() {
                eprintln!(
                    "mysbx: {backend}: nested-virt is set but the host kernel does \
                     not enable nested KVM"
                );
                eprintln!(
                    "  /sys/module/kvm_intel/parameters/nested (or \
                     /sys/module/kvm_amd/parameters/nested) must read Y or 1 — set \
                     `boot.extraModprobeConfig = \"options kvm-intel nested=1\"` (kvm-amd \
                     on AMD) and reload the kvm module"
                );
                eprintln!("  drop `nested-virt` from the config, or enable nesting on the host");
                crate::hints::print(crate::hints::INFRASTRUCTURE);
                return EXIT_INFRASTRUCTURE;
            }
            // The launcher and rootfs pins of the Nix wrapper
            // (dak.4's packaging): no fallbacks — an unwrapped
            // build has no launcher binary to find on a PATH.
            let Some(krun_launcher) = env_opt(launcher_pin) else {
                eprintln!("mysbx: {backend}: no launcher configured ({launcher_pin})");
                eprintln!(
                    "  the Nix wrapper pins {launcher_pin} when the host \
                     builds the {backend} launcher; an unwrapped build sets none"
                );
                crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                return EXIT_INFRASTRUCTURE;
            };
            let Some(krun_rootfs) = env_opt(rootfs_pin) else {
                eprintln!("mysbx: {backend}: no rootfs configured ({rootfs_pin})");
                eprintln!(
                    "  the Nix wrapper pins {rootfs_pin} when the host \
                     builds the guest rootfs; an unwrapped build sets none"
                );
                crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                return EXIT_INFRASTRUCTURE;
            };
            // The microvm-qemu kernel pin (D9): libkrun bundles its
            // kernel, qemu needs one handed over — the one
            // qemu-specific refusal of the backend.
            let Some(microvm_qemu_kernel) = (if kernel_pin {
                env_opt(if backend == "microvm-ch" {
                    "MYSBX_MICROVM_CH_KERNEL"
                } else {
                    "MYSBX_MICROVM_QEMU_KERNEL"
                })
            } else {
                Some(String::new())
            }) else {
                eprintln!("mysbx: {backend}: no kernel configured (MYSBX_MICROVM_QEMU_KERNEL / MYSBX_MICROVM_CH_KERNEL)");
                eprintln!(
                    "  the Nix wrapper pins the kernel env when the host \
                     builds the microvm-qemu or microvm-ch backend \
                     (myconfig.ai.dev.mysbx.microvm-qemu.kernel / microvm-ch.kernel); \
                     an unwrapped build sets none"
                );
                crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                return EXIT_INFRASTRUCTURE;
            };
            // The pin must name the bzImage FILE, not the kernel
            // package (a directory is EISDIR at qemu's -kernel):
            // the same rule doctor applies (bd myconfig-q3se).
            if kernel_pin && !std::path::Path::new(&microvm_qemu_kernel).is_file() {
                eprintln!("mysbx: {backend}: the kernel pin is not a file: {microvm_qemu_kernel}");
                eprintln!("  pin the image (\"${{kernel}}/bzImage\"), not the kernel package");
                crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                return EXIT_INFRASTRUCTURE;
            }
            // The session-lifetime GC roots (bd myconfig-mxu): the
            // guest sees the LIVE host store, so pin every store
            // path this run resolves through it — the launcher and
            // rootfs (the VM's own two inputs), the shell, tools
            // tree, mux entry and waypipe client the payload PATH
            // carries, and the /bin/sh, nix.conf and ca-bundle
            // binds. Skipped by a --dry-run like every sidecar
            // write (the audit contract).
            if !preflight_only {
                let mut krun_pins = vec![
                    krun_launcher.clone(),
                    krun_rootfs.clone(),
                    shell.clone(),
                    tools_path.clone(),
                ];
                if kernel_pin {
                    krun_pins.push(microvm_qemu_kernel.clone());
                }
                krun_pins.extend(mux_entry.iter().cloned());
                krun_pins.extend(waypipe_client.iter().cloned());
                krun_pins.extend(bin_sh.iter().cloned());
                krun_pins.extend(nix_conf.iter().cloned());
                krun_pins.extend(ca_bundle.iter().cloned());
                match ensure_krun_gc_roots(&repo, pid, &krun_pins) {
                    Ok(dir) => krun_gcroot_dir = Some(dir),
                    Err(msg) => {
                        return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                    }
                }
            }
            // The guest-root git trust (bd myconfig-zj2, the direct
            // backend's twin of the podman arm's files): the payload
            // runs as GUEST ROOT over virtiofs files that keep their
            // host uid, so git refuses every ordinary command with
            // `dubious ownership` without it. The SAME trusted-path
            // computation as the podman arm, but the content rides
            // IN MEMORY: bd myconfig-dak.8 registers the two configs
            // as root-device overlay files from the argv — no
            // sidecar dir, no per-run files, no sweep for this
            // backend's pair. A --dry-run audits the argv (the
            // overlay flags + GIT_CONFIG_GLOBAL) and creates
            // NOTHING.
            let krun_git_trust_paths: Option<(String, String)> = {
                // The computation is PURE (no files): a --dry-run
                // audits the rendered overlay flags with the SAME
                // content a real run would register (the
                // no-sidecar-files contract makes the old !dry_run
                // gate meaningless for this backend).
                let trusted = match podman_trusted_git_paths(&repo, workspace.clone()) {
                    Ok(paths) => paths,
                    Err(e) => {
                        return crate::hints::refuse(e, crate::hints::GIT_TRUST_INVALID);
                    }
                };
                let libgit2_trusted = libgit2_trusted_paths(&repo, workspace.clone());
                // The share BACKING variants (bd myconfig-n4b): the
                // init bind-mounts each sandbox path from its staging
                // device's slot, and the device mount stays reachable
                // at the backing path. Both trust files name
                // both spellings of every trusted path that IS a
                // share: the same exact-path trust, two views of one
                // tree. The params carry the run's WORKSPACE (the
                // share layout's only input that matters here); the
                // dummy strings fill fields backing_paths never
                // reads, and git_trust is None because the trust
                // files themselves are never trusted paths.
                let trust_params = krun::Params {
                    rootfs: "",
                    shell: "",
                    tools_path: "",
                    ca_bundle: None,
                    mux_entry: None,
                    agent: None,
                    workspace: workspace.clone(),
                    memory: None,
                    cpus: None,
                    git_trust: None,
                    scratch: None,
                    store_disk: None,
                    verbose: false,
                    // The dummy params fill fields backing_paths
                    // never reads — no argv is built from them, so
                    // the detached mark has nothing to reach.
                    detachable: false,
                    egress: None,
                    // C7b: dummy params don't need npmrc.
                    npmrc: None,
                    node_major: None,
                };
                let backing = match krun::backing_paths(&merged, &repo, &trust_params) {
                    Ok(map) => map,
                    Err(e) => {
                        return crate::hints::refuse(e, crate::hints::GIT_TRUST_INVALID);
                    }
                };
                let trusted = krun_trusted_with_backing(&trusted, &backing);
                let libgit2_trusted = krun_trusted_with_backing(&libgit2_trusted, &backing);
                // bd myconfig-dak.8: the texts stay IN MEMORY — the
                // git trust rides the ROOT DEVICE as overlay files
                // the launcher registers from the argv (b64). No
                // sidecar dir, no per-run files, no sweep for this
                // backend's pair. A --dry-run renders the same flags
                // and creates nothing (the texts are values, not
                // files).
                Some((
                    git_trust_text(&trusted),
                    libgit2_trust_text(&libgit2_trusted, &trusted),
                ))
            };
            let krun_git_trust: Option<krun::GitTrust> =
                krun_git_trust_paths
                    .as_ref()
                    .map(|(global_text, system_text)| krun::GitTrust {
                        global_text: global_text.clone(),
                        system_text: system_text.clone(),
                    });
            // The per-run scratch disk of the DIRECT krun backend (bd
            // myconfig-dak.7, backends.md D7): the SAME sidecar file
            // contract as podman-krun's (bd myconfig-0pi) — one
            // sparse raw file per run under `<sidecar>/scratch/`,
            // swept of dead-run debris first, never reused — but a
            // REAL virtio-blk attach (krun_add_disk2), not the
            // loop-mount of the crun-constrained podman arm. The
            // SAME size resolution drives both — the `scratch-size`
            // config key (the host default, seeded from
            // `krun.nix.scratchSize` when `krun.nix.enable`, bd
            // myconfig-9svh) or the MYSBX_KRUN_SCRATCH_SIZE
            // override. The
            // bwrap tier binds the file at krun::SCRATCH_IMG below.
            // A --dry-run audits the flags and creates NOTHING.
            // The scratch size (config.md D23): the shell's
            // MYSBX_KRUN_SCRATCH_SIZE override beats the config
            // layers — the same precedence as MYSBX_PODMAN_MEMORY
            // over `memory` — so a host pins the ceiling the layers
            // may not lift, and the user config's `scratch-size` is
            // the default a run falls back to.
            let scratch_size =
                env_opt("MYSBX_KRUN_SCRATCH_SIZE").or_else(|| merged.scratch_size.clone());
            let krun_scratch_params_direct = match scratch_size {
                Some(size) => {
                    let dir = repo.sidecar.join("scratch");
                    if !preflight_only {
                        if let Err(msg) = sweep_krun_scratch(&dir) {
                            return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                        }
                        let file = dir.join(format!("{pid}.img"));
                        if let Err(msg) = create_krun_scratch(&file, &size) {
                            return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                        }
                        krun_scratch_file = Some(file.clone());
                    }
                    Some(krun::SCRATCH_IMG.to_owned())
                }
                None => None,
            };
            // The guest-own store disk (docs/design/guest-store.md):
            // the run's `store = "baked"` — the layer decision or
            // the baked default of a pinned host — resolves to this
            // pin: the erofs image the Nix wrapper bakes at BUILD
            // time from the tools closure (rootfs-shaped: store/,
            // var/nix/ db, gcroots). No fallbacks, like every
            // wrapper pin: an unwrapped build has no image, and a
            // baked run without one is refused, never a silent
            // host-store run. The path is a STORE path, so the
            // launcher's bwrap wrap already sees it ro (its own
            // runtime's --ro-bind /nix/store) — no extra bind,
            // unlike the scratch's fixed-guest-path file.
            // `store = "host"` (a layer decision, or the default on
            // an unpinned host) reads no pin and keeps the share.
            let krun_store_disk: Option<String> = if merged.resolved_store().is_baked() {
                match env_opt("MYSBX_VM_STORE_DISK") {
                    Some(path) => Some(path),
                    None => {
                        eprintln!(
                            "mysbx: {backend}: store = \"baked\" but no store image configured (MYSBX_VM_STORE_DISK)"
                        );
                        eprintln!(
                            "  the Nix wrapper pins MYSBX_VM_STORE_DISK when the host \
                             builds the guest-own store disk; a PROFILE launcher \
                             (mysbx-<profile>) never pins one, and an unwrapped \
                             build sets none — write `store = \"host\"` for the \
                             shared store"
                        );
                        crate::hints::print(crate::hints::BACKEND_CANNOT_START);
                        return EXIT_INFRASTRUCTURE;
                    }
                }
            } else {
                None
            };
            // The multiplexer entry pin of the guest: the SAME host
            // store path the bwrap tier pins (MYSBX_MUX_ENTRY_*) —
            // unlike the podman image, the krun guest sees the host
            // store through the ro share, so the entry resolves like
            // every other store binary.
            // The egress channel of the microvm-qemu proxy-only lift
            // (bd myconfig-krab — n8kv.2 C4): the SAME per-run broker
            // the bwrap/podman lanes serve, re-expressed per VM
            // twin: qemu maps the model port onto SLiRP's
            // `restrict=on` + a `guestfwd` (the relay connecting
            // the broker socket per guest connection); krun maps it
            // onto the EXPLICIT vsock's one port (bd myconfig-ild7
            // — n8kv.2 C3) — the muxer itself connects the
            // socket, no relay binary; microvm-ch maps it onto
            // the HYBRID vsock (bd myconfig-fo1r — n8kv.2 C2) —
            // CH's muxer connects the egress relay's listener
            // per guest connection, the relay carries them to the
            // broker socket (the network.nix rootless precedent).
            // The HOST relay pin (`MYSBX_EGRESS_RELAY`) serves the
            // qemu twin; the CH launcher's relay pin rides ITS
            // wrapper (`MYSBX_MICROVM_CH_EGRESS_RELAY`), because
            // bwrap's --clearenv keeps this pipeline's env from
            // reaching the launcher's children. A brokered run
            // that reaches this arm WITHOUT a channel fails closed
            // in `spec_of` (`ProxyOnlyRefused`), never a shared
            // net.
            let vm_egress_params: Option<bwrap::EgressChannel<'_>> =
                if (backend == "microvm-qemu" || backend == "krun" || backend == "microvm-ch")
                    && egress.is_some()
                {
                    egress_params.clone()
                } else {
                    None
                };
            let krun_params = krun::Params {
                rootfs: &krun_rootfs,
                shell: &shell,
                tools_path: &tools_path,
                ca_bundle: ca_bundle.as_deref(),
                mux_entry: mux_entry.as_deref(),
                agent: agent.as_ref(),
                workspace: workspace.clone(),
                memory: merged.memory.clone().map(Cow::from),
                cpus: merged.cpus.clone().map(Cow::from),
                git_trust: krun_git_trust.as_ref(),
                scratch: krun_scratch_params_direct.as_deref(),
                store_disk: krun_store_disk.as_deref(),
                detachable,
                egress: vm_egress_params.as_ref(),
                // The caller's `--verbose` rides through to the
                // launcher: its `--verbose` flag makes the boot log
                // its phase timings and setup detail (the dlopen'd
                // lib, the manifest, the fd limits).
                verbose: flags.verbose,
                // C7b: credential-free .npmrc on the VM path (C7b,
                // bd myconfig-f23e): the Nix wrapper generates the
                // sanitized copy and pins it here.
                npmrc: npmrc.as_deref(),
                node_major,
            };
            let krun_argv = if backend == "microvm-ch" {
                // Backend-specific env pins (MYSBX_MICROVM_CH_ENV, the
                // qemu twin's rule): the passt guest's loopback is its
                // own, so the model endpoint rides the pin repointed
                // at the 10.0.2.2 gateway.
                let ch_env: Vec<String> = env_or("MYSBX_MICROVM_CH_ENV", "")
                    .split_whitespace()
                    .filter(|entry| entry.contains('='))
                    .map(|entry| entry.to_owned())
                    .collect();
                match microvm_ch::microvm_ch_argv(
                    &merged,
                    &repo,
                    &payload,
                    &host_env,
                    &krun_params,
                    &microvm_qemu_kernel,
                    &ch_env,
                ) {
                    Ok(a) => a,
                    Err(e) => {
                        eprintln!("mysbx: {e}");
                        if let Some(f) = &git_trust_file {
                            let _ = std::fs::remove_dir_all(
                                f.parent().expect("trust file lives in its dir"),
                            );
                        }
                        // The builder's own row (PR-119 round-2 F),
                        // never the blanket mount-invalid.
                        crate::hints::print(e.hint());
                        return EXIT_INFRASTRUCTURE;
                    }
                }
            } else if backend == "microvm-qemu" {
                // Backend-specific env pins (MYSBX_MICROVM_QEMU_ENV, bd
                // myconfig-mzys): the qemu twin of the podman arm's
                // MYSBX_PODMAN_ENV below — the SLiRP guest's loopback
                // is its own, so the model endpoint cannot live in the
                // config `[env]` the other backends share. Entries
                // without a `=` are ignored rather than turned into an
                // empty variable name.
                let qemu_env: Vec<String> = env_or("MYSBX_MICROVM_QEMU_ENV", "")
                    .split_whitespace()
                    .filter(|entry| entry.contains('='))
                    .map(|entry| entry.to_owned())
                    .collect();
                match microvm_qemu::microvm_qemu_argv(
                    &merged,
                    &repo,
                    &payload,
                    &host_env,
                    &krun_params,
                    &microvm_qemu_kernel,
                    &qemu_env,
                ) {
                    Ok(a) => a,
                    Err(e) => {
                        eprintln!("mysbx: {e}");
                        if let Some(f) = &git_trust_file {
                            let _ = std::fs::remove_dir_all(
                                f.parent().expect("trust file lives in its dir"),
                            );
                        }
                        // The builder's own row (PR-119 round-2 F),
                        // never the blanket mount-invalid.
                        crate::hints::print(e.hint());
                        return EXIT_INFRASTRUCTURE;
                    }
                }
            } else {
                match krun::krun_argv(&merged, &repo, &payload, &host_env, &krun_params) {
                    Ok(a) => a,
                    Err(e) => {
                        eprintln!("mysbx: {e}");
                        if let Some(f) = &git_trust_file {
                            let _ = std::fs::remove_dir_all(
                                f.parent().expect("trust file lives in its dir"),
                            );
                        }
                        // The builder's own row (PR-119 round-2 F),
                        // never the blanket mount-invalid.
                        crate::hints::print(e.hint());
                        return EXIT_INFRASTRUCTURE;
                    }
                }
            };
            // The bwrap wrap: --ro-bind /nix/store (the launcher's
            // own runtime — its bash wrapper, libkrun.so, the rootfs
            // symlinks), the rootfs directory, /dev/kvm, and one rw
            // bind per share's host dir (the virtiofs server opens
            // through this view; ro/rw is enforced by the SERVER per
            // share, the bwrap bind only needs to make the path
            // VISIBLE — exactly the spike runbook's chain, argv order
            // included: --dev would SHADOW --dev-bind /dev/kvm if it
            // followed it, and the launcher would abort in libkrun's
            // KvmContext with a /dev/kvm it cannot see (finding 7).
            // For the krun launcher: no --dev, no --tmpfs /tmp (the
            // spike chain proved it needs neither — libkrun's
            // virtiofs is IN-PROCESS, no daemon spawn). The qemu
            // launcher is the first backend that DOES (bd
            // myconfig-ya1o): without any --dev flag bwrap exposes NO
            // /dev at all, so the launcher's Stdio::null() spawn of
            // virtiofsd opens /dev/null and dies ENOENT before the
            // first daemon comes up. The qemu arm therefore adds the
            // minimal device pair — /dev/null (the spawn stdio) and
            // /dev/urandom (virtiofsd's and qemu's own entropy
            // source) — plus a writable tmpfs at /tmp: the
            // launcher's runtime dir (the virtiofsd + exit-channel
            // SOCKET dir) needs a writable surface, and the ro-bound
            // rootfs's /tmp is read-only. Order: the tmpfs/dev binds
            // sit BEFORE the kvm bind and shadow nothing (different
            // paths), the /dev/kvm bind of finding 7 keeps its
            // guaranteed visibility.
            let mut inner_argv: Vec<String> = Vec::with_capacity(krun_argv.len() + 1);
            inner_argv.push(krun_launcher.clone());
            inner_argv.extend(krun_argv);
            let mut argv: Vec<String> = vec!["--clearenv".into()];
            // The supervisor tie of a detached-inner run (detach.md
            // B4, the same flag the bubblewrap backend's argv
            // carries): the launcher — and with it the in-process
            // microVM — dies with the bwrap supervisor, so an
            // abruptly dead inner orphans no live VM. The foreground
            // argv stays byte-identical.
            if detachable {
                argv.push("--die-with-parent".into());
            }
            argv.extend([
                "--ro-bind".into(),
                "/nix/store".into(),
                "/nix/store".into(),
                "--ro-bind".into(),
                krun_rootfs.clone(),
                krun_rootfs.clone(),
            ]);
            // The qemu and CH arms' device + tmp surface (bd
            // myconfig-ya1o, the comment above): the krun argv stays
            // byte-identical without them. The CH launcher spawns
            // virtiofsd AND passt children the same way (the spike's
            // bwrap view also needed /proc and /sys ro — CH and
            // passt read both; the --proc bind below is shared, the
            // sysfs bind is CH-arm-only).
            if backend == "microvm-qemu" || backend == "microvm-ch" {
                argv.extend([
                    "--dev-bind".into(),
                    "/dev/null".into(),
                    "/dev/null".into(),
                    "--dev-bind".into(),
                    "/dev/urandom".into(),
                    "/dev/urandom".into(),
                    "--tmpfs".into(),
                    "/tmp".into(),
                ]);
                // The host resolver for libslirp (bd myconfig-m0to)
                // and the user DB passt needs to drop to nobody (bd
                // myconfig-9wkp.1's spike: "Can't get password file
                // entry for nobody" — a daemon that would die on
                // every run): the bwrap view has no /etc at all
                // without the binds. -try: a host without either
                // file must still boot (the guest resolver is the
                // init's business, not the VMM's, and passt keeps
                // its (root) uid when nobody is unnamed).
                argv.extend([
                    "--ro-bind-try".into(),
                    "/etc/resolv.conf".into(),
                    "/etc/resolv.conf".into(),
                    "--ro-bind-try".into(),
                    "/etc/passwd".into(),
                    "/etc/passwd".into(),
                    "--ro-bind-try".into(),
                    "/etc/group".into(),
                    "/etc/group".into(),
                ]);
            }
            argv.extend([
                "--dev-bind".into(),
                "/dev/kvm".into(),
                "/dev/kvm".into(),
                "--proc".into(),
                "/proc".into(),
            ]);
            // The CH arm's extra view (the spike's Q7 answer, bd
            // myconfig-9wkp.7): CH reads /sys (CPU topology, KVM
            // probe) and passt reads the host resolver itself —
            // the qemu arm's resolv.conf bind above covers passt
            // through the same condition; the sysfs bind is
            // CH-only.
            if backend == "microvm-ch" {
                argv.extend(["--ro-bind".into(), "/sys".into(), "/sys".into()]);
            }
            // The broker directory of a restricted VM run (bd
            // myconfig-krab C4 / bd myconfig-ild7 C3 / bd
            // myconfig-fo1r C2): qemu's libslirp spawns the egress
            // relay INSIDE this view (the guestfwd `-cmd:`), krun's
            // VMM muxer connects the broker's socket from ITS
            // process — this same launcher-view process — per
            // guest connection, and the CH launcher's relay child
            // connects it from ITS process inside the same view.
            // Read-only either way, the waypipe-socket-dir idiom:
            // connect(2) needs no write on the socket path, and
            // the broker (running OUTSIDE this view) owns the
            // directory's lifecycle.
            if let Some(pinned) = egress.as_ref() {
                let dir = pinned.broker_dir.to_string_lossy().into_owned();
                argv.extend(["--ro-bind".into(), dir.clone().into(), dir.into()]);
            }
            // network = false (bd myconfig-dak.6): the guest layer is
            // the launcher's --network none (the vsock disabled — no
            // socket path at all), and this HOST layer takes the
            // launcher's own netns away too — the TSI proxy would
            // otherwise still dial from a netns that has a route.
            // Both layers, defense in depth.
            if !merged.network.is_shared() {
                argv.push("--unshare-net".into());
            }
            // The staging trees (the slot budget's grouping, bd
            // myconfig-xpq): one tree per access mode under the
            // sidecar, every non-store share's host dir bound into
            // its slot, the whole tree bound at the launcher-view
            // STAGE_ROOT. A --dry-run audits the argv and creates
            // NOTHING; a real run creates the pid-named tree like
            // the git trust dir (an exec run cannot clean up — the
            // next run's sweep removes it).
            let krun_stage_root = repo.sidecar.join("krun-stage").join(pid.to_string());
            if !preflight_only {
                if let Err(e) = std::fs::create_dir_all(krun_stage_root.join("ro"))
                    .and_then(|()| std::fs::create_dir_all(krun_stage_root.join("rw")))
                {
                    eprintln!(
                        "mysbx: cannot create the krun stage dir {}: {e}",
                        krun_stage_root.display()
                    );
                    if let Some(f) = &git_trust_file {
                        let _ = std::fs::remove_dir_all(
                            f.parent().expect("trust file lives in its dir"),
                        );
                    }
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    return EXIT_INFRASTRUCTURE;
                }
                krun_stage_dir = Some(krun_stage_root.clone());
                // The git trust of the microvm-qemu backend (bd
                // myconfig-govd): libkrun serves the two texts from
                // its in-memory trustfs device; qemu has no such
                // device and the launcher REFUSES --krun-overlay
                // flags — so the trust rides the RO staging tree as
                // plain files at the trust shares' slots, written
                // HERE (the krun backend stays overlay-flags, its
                // argv byte-identical). The launcher's virtiofsd
                // then serves the ro tree read-only like every
                // other slot; the guest init's mount logic is
                // unchanged. The MODE is the overlay's own 0644.
                // The microvm-ch backend shares the whole rule (bd
                // myconfig-9wkp.7): its launcher refuses
                // --krun-overlay too, its trust rides stage-ro.
                if backend == "microvm-qemu" || backend == "microvm-ch" {
                    if let Some((global_text, system_text)) = krun_git_trust_paths.as_ref() {
                        let trust_stage_writes = [
                            ("gittrust-global", global_text),
                            ("gittrust-system", system_text),
                        ];
                        for (slot, text) in trust_stage_writes {
                            let path = krun_stage_root.join("ro").join(slot);
                            if let Err(e) = std::fs::write(&path, text) {
                                eprintln!(
                                    "mysbx: cannot write the staged git trust {}: {e}",
                                    path.display()
                                );
                                let _ = std::fs::remove_dir_all(&krun_stage_root);
                                if let Some(f) = &git_trust_file {
                                    let _ = std::fs::remove_dir_all(
                                        f.parent().expect("trust file lives in its dir"),
                                    );
                                }
                                crate::hints::print(crate::hints::INFRASTRUCTURE);
                                return EXIT_INFRASTRUCTURE;
                            }
                        }
                    }
                }
            }
            // The tree itself rides into the launcher view rw (the
            // ro half's slots are --ro-bound into it below; the
            // tree's directories are the launcher's, the share
            // modes are enforced by the DEVICE flags).
            argv.push("--bind".into());
            argv.push(krun_stage_root.to_string_lossy().into_owned());
            argv.push(krun::STAGE_ROOT.to_owned());
            // The scratch file rides in rw-bound at the fixed
            // launcher-view SCRATCH_IMG (the launcher opens it
            // host-side for krun_add_disk2 — the attach is rw by
            // design, the bwrap bind must let libkrun open it
            // O_RDWR). The bind names the file the run would have
            // created — the SAME pid-named path — so a --dry-run
            // audits the full chain (the audit contract: the argv
            // of a dry run is the argv of the real one).
            if krun_scratch_params_direct.is_some() {
                let file = repo.sidecar.join("scratch").join(format!("{pid}.img"));
                argv.push("--bind".into());
                argv.push(file.to_string_lossy().into_owned());
                argv.push(krun::SCRATCH_IMG.to_owned());
            }
            // The stage binds carry the approved git metadata
            // directories too (bd myconfig-2ww): a refusal here — an
            // unapproved or protected gitdir — aborts the run like
            // the share-list check inside the launcher argv does,
            // with the SAME bwrap-shaped text (krun_git_dir_error).
            let stage_binds = match krun::stage_binds(&merged, &repo, &krun_params) {
                Ok(b) => b,
                Err(e) => {
                    eprintln!("mysbx: {e}");
                    // The stage tree is already created at this
                    // point — remove it like the adjacent failure
                    // arms of this block do (the next run's sweep
                    // would, but a refused run leaves no debris).
                    if let Some(dir) = &krun_stage_dir {
                        let _ = std::fs::remove_dir_all(dir);
                    }
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    return EXIT_INFRASTRUCTURE;
                }
            };
            for (host_dir, read_only, slot) in stage_binds {
                let mode = if read_only { "ro" } else { "rw" };
                let dest = format!("{}/{mode}/{slot}", krun::STAGE_ROOT);
                argv.push((if read_only { "--ro-bind" } else { "--bind" }).into());
                argv.push(host_dir);
                argv.push(dest);
            }
            argv.push("--".into());
            argv.extend(inner_argv);
            let bwrap_bin = env_or("MYSBX_BWRAP", "bwrap");
            // bwrap's --clearenv owns the host-side environment; the
            // launcher's --env flags own the payload's.
            (bwrap_bin, argv, None::<String>)
        }
        "nono" => {
            // The layered backend of docs/design/backends.md D1:
            // bubblewrap builds the filesystem view exactly as the
            // bubblewrap backend does, and `nono run` wraps the
            // payload INSIDE that view. The nono binary and profile
            // are the tier wrapper's pins (MYSBX_NONO,
            // MYSBX_NONO_PROFILE — pinned with `--set-default`, so an
            // invocation can still point it at any nono profile NAME
            // or store path). The DEFAULT is bd myconfig-6di.4.3:
            // a wrapped build pins the mysbx profile STORE PATH the
            // nix wrapper generated (nix/mysbx.nix, a reviewable
            // policy with no `$HOME` denies); an unwrapped build
            // falls back to "default", nono's built-in conservative
            // profile. The pinned coreutils `env` (MYSBX_ENV)
            // applies the payload environment as nono's child, so
            // bwrap's `--clearenv`/`--setenv` carry only nono's
            // infrastructure variables and nono's own environment
            // filter never sees the payload environment.
            let nono_bin = env_or("MYSBX_NONO", "nono");
            let nono_profile = env_or("MYSBX_NONO_PROFILE", "default");
            let env_bin = env_or("MYSBX_ENV", "env");
            let nono_params = nono::Params {
                workspace: workspace.clone(),
                profile: &nono_profile,
                // The display channel's socket dir (bd myconfig-6di.4.6):
                // the grant emitter needs the SAME path the layout
                // binds — one computed value, threaded like the
                // bwrap::Params.waypipe above.
                waypipe_socket_dir: waypipe_params.as_ref().map(|w| w.socket_dir),
                // `network = "proxy-only"` (docs/design/config.md D20,
                // bd myconfig-vpi9.1): the layered nono run binds the
                // same bwrap channel as the bubblewrap backend and
                // grants nono exactly the relay's loopback port. Only
                // the port crosses: the relay and the socket stay
                // outside nono's layer.
                egress_port: egress_params.as_ref().map(|e| e.port),
            };
            // The grant argv of the `nono run` INSIDE the sandbox —
            // `run --profile <path> <grants> <network flags>`, derived
            // from the resolved layout the bwrap argv builds below
            // (never from the raw config: a grant the layout does not
            // carry would be a lie, and a layout bug produces a
            // matching grant, nono.rs).
            let grants = match nono::nono_run_argv(&merged, &repo, &payload, &nono_params) {
                Ok(a) => a,
                Err(e) => {
                    eprintln!("mysbx: {e}");
                    // The builder's own row (PR-119 finding 11), never
                    // the blanket mount-invalid the site printed.
                    crate::hints::print(e.hint());
                    return EXIT_INFRASTRUCTURE;
                }
            };
            let mut inner_argv: Vec<String> = Vec::with_capacity(grants.len() + 1);
            inner_argv.push(nono_bin.clone());
            inner_argv.extend(grants);
            let params = bwrap::Params {
                shell: &shell,
                tools_path: &tools_path,
                bin_sh: bin_sh.as_deref(),
                nix_conf: nix_conf.as_deref(),
                ca_bundle: ca_bundle.as_deref(),
                policy_paths: &policy_paths,
                mux_entry: mux_entry.as_deref(),
                agent: agent.as_ref(),
                waypipe: waypipe_params.clone(),
                workspace: workspace.clone(),
                // C7b: credential-free .npmrc on the layered nono path
                // too (C7b, bd myconfig-f23e): the wrapper pins a
                // sanitized copy that the nono backend inherits.
                npmrc: npmrc.as_deref(),
                node_major,
                detachable,
                inner: Some(bwrap::Inner {
                    argv: &inner_argv,
                    env_bin: &env_bin,
                }),
                // The layered nono path binds the same proxy-only
                // channel as the bubblewrap backend (bd
                // myconfig-vpi9.1): the socket directory, the name
                // lookup files and the relay wrap are bwrap's, and
                // nono's own argv grants the one loopback port.
                egress: egress_params.clone(),
            };
            let argv = match bwrap::bwrap_argv(&merged, &repo, &payload, &host_env, &params) {
                Ok(a) => a,
                Err(e) => {
                    eprintln!("mysbx: {e}");
                    crate::hints::print(hint_for_bwrap_error(&e));
                    return EXIT_INFRASTRUCTURE;
                }
            };
            // bwrap builds the view; the whole chain — bwrap argv,
            // nono grants, env-segment, payload — is the argv above,
            // and bwrap's --clearenv/--setenv own the environment.
            let bwrap_bin = env_or("MYSBX_BWRAP", "bwrap");
            (bwrap_bin, argv, None::<String>)
        }
        _ => unreachable!(),
    };

    // 6. the `--verbose` report (cli.md D10), BEFORE the argv and before
    // the exec: it describes the run that is about to happen, and every
    // line is `## `-prefixed so the unprefixed argv block below stays
    // byte-identical to a plain `--dry-run`.
    if flags.verbose {
        for line in report::lines(&report::Report {
            repo: &repo,
            sidecar_exists: sidecar_existed,
            user_config: report::LayerView {
                path: &user_config_path,
                exists: user_config_exists,
            },
            repo_config: report::RepoConfigView {
                path: &repo_config_path,
                state: if matches!(mode, RunMode::Once) {
                    // cli.md D22/D38: once mode reads no in-repo layer,
                    // so the report must not claim a file it never opened.
                    report::RepoConfigLine::NotRead
                } else if repoconfig::config_exists(&repo.root) {
                    report::RepoConfigLine::Loaded
                } else {
                    report::RepoConfigLine::Absent
                },
            },
            sidecar_config: report::LayerView {
                path: &sidecar_config_path,
                exists: sidecar_config_exists,
            },
            parent_configs: &parent_configs,
            merged: &merged,
            backend_from_cli: cli_set_backend,
            user_mount_count,
            cli_mount_count,
            host_env: &host_env,
            dropped_env: &dropped_env,
            placeholder_env: &placeholder_env,
            reserved_env: &reserved_env,
            params: &report_params,
            bwrap_bin: &backend_bin,
            backend,
            image: image.as_deref(),
            payload: &payload,
            dry_run,
            result: mode == RunMode::Result,
            deny_scan: if flags.verbose {
                deny_scan_walk(&merged, &repo.root)
            } else {
                // The walk is host-side I/O: skipped when the report
                // will not be printed (a plain run, a plain --dry-run).
                Vec::new()
            },
        }) {
            println!("{line}");
        }
    }

    // Resolved BEFORE the environment is cleared and before the audit
    // lines print it, so `--dry-run`/`--verbose` name the exact program
    // the run execs. An unpinned build's backend is a BARE name
    // (`bwrap`, `nono` — the wrapper pins absolute store paths, a source
    // build does not), and the `env_clear` below leaves `PATH` nothing to
    // search.
    let backend_program = resolve_program(&backend_bin);

    // 7. print the argv, or exec it.
    if dry_run {
        // `mysbx --detach --dry-run` (detach.md B9): the dtach
        // LAUNCHER argv first — dtach, one argument per line — a
        // blank line, then the backend argv the inner run would
        // spawn (it already carries `MYSBX_DETACHABLE=1`, B7).
        // Nothing is created: no registry directory, no lock, no
        // state file — the audit contract of cli.md D9 applied to
        // the launch, so the refusal is checked too (a missing
        // dtach pin, an unusable runtime root).
        if matches!(mode, RunMode::Detached | RunMode::Detachable) {
            let dtach = match detach::resolve_dtach_or_refuse() {
                Ok(p) => p,
                Err(code) => return code,
            };
            let root = match detach::runtime_root_from_env() {
                Ok(r) => r,
                Err(e) => {
                    return crate::hints::refuse(e, crate::hints::XDG_RUNTIME_DIR_UNSET);
                }
            };
            let workspace = match &session {
                Some(s) => detach::Workspace::Session(s.name.clone()),
                None => detach::Workspace::Live,
            };
            let paths = match detach::paths(&root, &repo.root, &workspace) {
                Ok(p) => p,
                Err(e) => {
                    return crate::hints::refuse(e, crate::hints::XDG_RUNTIME_DIR_UNSET);
                }
            };
            let self_exe = match std::env::current_exe() {
                Ok(p) => p.to_string_lossy().into_owned(),
                Err(e) => {
                    return crate::hints::refuse(
                        format_args!("cannot locate my own executable: {e}"),
                        crate::hints::INFRASTRUCTURE,
                    );
                }
            };
            for arg in detach::launcher_argv(
                &dtach.to_string_lossy(),
                &paths.sock,
                &self_exe,
                &detach::detach_inner_args(),
            ) {
                println!("{arg}");
            }
            println!();
            println!("{backend_program}");
            for arg in &argv {
                println!("{arg}");
            }
            return 0;
        }
        // argv[0] first, then one argument per line, no prefix, no
        // quoting: this is the *result*, not a diagnostic (cli.md D9),
        // and the executable is part of what `--dry-run` audits — the
        // packaging definition of done requires the wrapped store path
        // as argv[0], which was invisible before (review-1 finding 7:
        // `MYSBX_BWRAP` was read only after the early return). Golden
        // tests compare bytes and `mysbx run --dry-run -- ls | wc -l`
        // stays meaningful — one line more.
        println!("{backend_program}");
        for arg in &argv {
            println!("{arg}");
        }
        // The broker argv block (docs/design/egress-connect.md E8, bd
        // myconfig-ew9s): a `--dry-run` never spawns the broker (the
        // spawn is below the dry-run return), but the E7 pairing made
        // the broker's TABLE part of what an operator audits — so a
        // broker-backed channel prints the argv the run would spawn,
        // program first, one argument per line, the same shape the
        // detached-dtach block uses. The would-be log path carries this
        // dry run's own pid (nothing is created; `mysbx diagnose
        // egress` reads the logs of REAL runs).
        if let Some(pinned) = egress.as_ref() {
            let bin = &pinned.broker_bin;
            let log = repo
                .sidecar
                .join("egress")
                .join(std::process::id().to_string())
                .join("decisions.jsonl");
            let socket = pinned
                .broker_dir
                .join(&pinned.socket)
                .to_string_lossy()
                .into_owned();
            println!();
            for arg in broker_argv(
                bin,
                &socket,
                &format!("127.0.0.1:{}", pinned.port),
                &log.to_string_lossy(),
                pinned,
            ) {
                println!("{arg}");
            }
        }
        return 0;
    }

    // The recursive socket audit of the podman-gvisor proxy-only lift
    // (bd myconfig-eov2 — n8kv.2 C5), the SAFETY GATE the design notes
    // name: runsc's `host-uds=open` lets the gofer CONNECT the host
    // path of any Unix-socket pathnode the application can reach
    // through a bind — the reach is exactly the bound trees, so every
    // OTHER bind beside the broker's directory is a potential second
    // channel (a state-dir backing or configured mount that already
    // contains a host socket would become connectable, while under
    // runsc's `host-uds=none` default no socket is). The audit walks
    // every effective bind source EXCEPT the two intended channels —
    // the broker's run directory and a waypipe display run's socket
    // directory — and REFUSES the run when it finds a socket, naming
    // the path. A REAL-RUN check after the dry-run return (the E5
    // rule: the filesystem is not audited by a dry run), before the
    // broker spawn so a refused run starts nothing.
    if podman_egress_params.is_some() && backend == "podman-gvisor" {
        let waypipe_dir = waypipe_socket_dir.clone();
        let mut sources: Vec<std::path::PathBuf> = merged
            .mounts
            .iter()
            .map(|m| std::path::PathBuf::from(&m.path))
            .collect();
        match &session {
            Some(s) => {
                sources.push(canon_bind_source(&s.clone));
                sources.push(canon_bind_source(&s.worktrees));
            }
            None => {
                sources.push(repo.root.clone());
                sources.extend(repo.git_dirs.iter().cloned());
                if let Some(worktrees) = &repo.worktrees {
                    sources.push(canon_bind_source(worktrees));
                }
                for entry in merged.effective_state_dirs() {
                    sources.push(canon_bind_source(&repo.sidecar.join("state").join(entry)));
                }
            }
        }
        sources.retain(|s| s != &waypipe_dir && Some(s) != egress.as_ref().map(|p| &p.broker_dir));
        if let Some(socket) = find_unix_socket(&sources) {
            return crate::hints::refuse(
                format_args!(
                    "network = \"proxy-only\" on the podman-gvisor backend opens the \
                 gofer's host Unix-socket channel (runsc host-uds=open), and the bind \
                 source {} contains a Unix socket — a second channel the profile \
                 does not grant. Remove the socket or drop it from the binds \
                 (docs/design/config.md D20, bd myconfig-eov2)",
                    socket.display()
                ),
                crate::hints::INFRASTRUCTURE,
            );
        }
    }

    // 6-bis. the host-sysctl readiness WARNING (bd myconfig-nj1s, the
    // idea file's piece 4): the host-kernel backends (bubblewrap,
    // nono — the registry's `always_on` pair) silently rely on the
    // host's sysctl posture. A WARNING, never a refusal (NixOS
    // hosts set most of these; the Landlock floor stays the
    // fail-closed refusal it already is) — one `mysbx: ` line per
    // out-of-range sysctl, before everything the payload prints. It
    // sits AFTER the `--dry-run` return on purpose: a dry run's
    // contract is the argv alone, byte-identical (D9) — and the
    // doctor check says the same facts on demand. Skipped silently
    // when `/proc/sys` cannot be read (a container host).
    if backends::find(backend).is_some_and(|b| b.always_on) {
        for line in doctor::sysctl_warnings() {
            eprintln!("mysbx: {line}");
        }
    }

    // 7a. under `--verbose` the exact executed command is part of the
    // report (bd myconfig-jho): the argv block above is dry-run-only,
    // so a real verbose run printed every *configuration* line but
    // never the argv it actually execs — and an operator reproducing
    // a failed run by hand had to guess it. One `## `-prefixed line
    // per argument, argv[0] first, the same shape the report uses, so
    // `grep -v '^## '` keeps stripping it too.
    // The outer of a detached run spawns NOTHING itself (B4): no
    // `## exec` block for it — the inner under dtach reports its own
    // argv when it runs verbose.
    if flags.verbose && !matches!(mode, RunMode::Detached | RunMode::Detachable) {
        println!("## exec: {backend_program}");
        for arg in &argv {
            println!("## arg:  {arg}");
        }
    }

    // The outer of a detached run spawns NOTHING itself (detach.md
    // B4): no waypipe client, no backend — the inner under dtach
    // owns the real run. The inner restores its captured stderr
    // HERE, before the first child spawn of the run (the waypipe
    // client below, the backend later): the capture is for the
    // startup refusals only, and the payload's output must not be
    // kept (the non-goal: no output log of a detached run).
    if matches!(mode, RunMode::DetachedInner) {
        detach::tee_restore();
    }
    let mut waypipe_child: Option<std::process::Child> = None;
    if merged.display.is_waypipe() && !matches!(mode, RunMode::Detached | RunMode::Detachable) {
        match waypipe_params.as_ref() {
            // The client runs on the HOST — connecting the token-dir
            // socket to the host compositor — and the socket file
            // crosses into the sandbox through the token-dir bind,
            // which works the same under podman's `--userns=keep-id`
            // as under bwrap: it is a bind of a host directory, not
            // a namespace crossing the client makes itself.
            Some(_) => {
                if let Err(msg) =
                    start_waypipe_channel(&repo, &waypipe_socket_dir, &mut waypipe_child)
                {
                    eprintln!("mysbx: {msg}");
                    if matches!(mode, RunMode::DetachedInner) {
                        // The channel start runs after the stderr tee
                        // was restored, so drive_inner's capture is
                        // empty — the record must carry the diagnosis
                        // itself (detach.md B4/B5).
                        detach::record_inner_refusal(
                            &repo,
                            flags.session.as_deref(),
                            backend,
                            merged.multiplexer.name(),
                            &format!("mysbx: {msg}"),
                        );
                    }
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    return EXIT_INFRASTRUCTURE;
                }
            }
            // Unreachable in every mode the argv builders guard
            // (Error::DisplayUnavailable refuses before the spawn,
            // including the inner of a detached run): a waypipe
            // display without its pin never gets here. Kept as the
            // second line of defense for a backend without the check.
            None => {
                eprintln!(
                    "mysbx: display = \"waypipe\" but this build pinned no waypipe {}",
                    if backends::find(backend).is_some_and(|row| row.podman()) {
                        "for the image (MYSBX_PODMAN_WAYPIPE)"
                    } else {
                        "client (MYSBX_WAYPIPE)"
                    }
                );
                eprintln!(
                    "  {}",
                    if backends::find(backend).is_some_and(|row| row.podman()) {
                        "bake waypipe into the podman image (myconfig.ai.dev.mysbx.display.package threads it into podman.imagePackages)"
                    } else {
                        "install mysbx on a host that carries waypipe (myconfig.ai.dev.mysbx.display.package)"
                    }
                );
                eprintln!("  or set display = \"off\" (docs/design/config.md D18)");
                crate::hints::print(crate::hints::DISPLAY_UNAVAILABLE);
                return EXIT_INFRASTRUCTURE;
            }
        }
    }

    // The per-run egress broker (docs/design/egress.md E1/E2, bd
    // myconfig-n8kv.1.3): spawned HERE — after every argv/refusal check
    // above, before the backend — so a broken channel refuses the run and
    // a dry run never reaches this point. The detach OUTER is excluded on
    // purpose: its contract is that a pre-flight creates nothing.
    let mut egress_child: Option<std::process::Child> = None;
    let egress_run_dir_path: Option<std::path::PathBuf> =
        egress.as_ref().map(|pinned| pinned.broker_dir.clone());
    if let Some(pinned) = egress.as_ref() {
        // The outer of a detached run spawns nothing (detach.md B4): its
        // pre-flight must stay free of side effects.
        let dir = &pinned.broker_dir;
        if !matches!(mode, RunMode::Detached | RunMode::Detachable) {
            match start_egress_broker(pinned, dir, &repo, &mut egress_child) {
                Ok(()) => {}
                Err(msg) => {
                    eprintln!("mysbx: {msg}");
                    if matches!(mode, RunMode::DetachedInner) {
                        detach::record_inner_refusal(
                            &repo,
                            flags.session.as_deref(),
                            backend,
                            merged.multiplexer.name(),
                            &format!("mysbx: {msg}"),
                        );
                    }
                    crate::hints::print(crate::hints::INFRASTRUCTURE);
                    return EXIT_INFRASTRUCTURE;
                }
            }
        }
    }

    // `env_clear` below drops PATH, and an unpinned backend is a BARE
    // program name (`bwrap`, `nono` — the wrapper pins absolute store
    // paths, a source build does not). `Command::new` resolves the name
    // against the environment the way it is at spawn time, so the lookup
    // has to happen BEFORE the clear or the run dies with ENOENT on a
    // host whose backend is only on PATH.
    let mut cmd = std::process::Command::new(&backend_program);
    cmd.args(&argv);
    // The backend takes everything it needs from argv, and the CHILD
    // otherwise inherits mysbx's environment until exec — which the
    // sandbox it becomes can read back through `/proc/1/environ` (bd
    // myconfig-q8zg, config.md D28). The wrappers this spawn reaches
    // re-establish their pins with `--set` regardless, so a cleared
    // environment does not starve them.
    //
    // The inner of a detached run is cleared like any other: it builds
    // its argv from the pins before this point, and the backend it
    // spawns gets its environment as arguments. The outer modes
    // (Detached/Detachable) never reach this spawn at all — they hand
    // off to `launch_outer`, which builds the dtach child's environment.
    //
    // podman is the one exclusion: its client half reads its own
    // environment (the runtime dir, the registries through `$HOME`), so
    // it keeps it. That is the residual risk config.md D28 records
    // instead of closing.
    if !backends::find(backend).is_some_and(|row| row.podman()) {
        cmd.env_clear();
    }
    // config.md D37: an absent `masked`/`protected` entry is not
    // bound, so the payload can create it in the rw workspace. Warn
    // about entries that appeared since the previous run's launch and
    // record this launch's absent set; a waited run re-checks after
    // the payload.
    let hygiene_absent = if session.is_none() && !preflight_only {
        hygiene_absent_launch_check(&merged, &repo)
    } else {
        Vec::new()
    };
    match mode {
        // The outer's handoff (detach.md B4 step 2): registry, lock,
        // state file and the dtach spawn — everything above was the
        // pre-flight this mode runs the pipeline for. No waypipe
        // client and no backend were spawned (the gating above), and
        // nothing this run created needs cleanup: the pre-flight
        // creates nothing.
        RunMode::Detached | RunMode::Detachable => detach::launch_outer(
            &detach::Launch {
                repo_root: &repo.root,
                sidecar: &repo.sidecar,
                session: flags.session.as_deref(),
                backend,
                multiplexer: merged.multiplexer.name(),
                host_env: &host_env,
            },
            matches!(mode, RunMode::Detachable),
        ),
        // The inner's wait mode (detach.md B4): spawn the backend,
        // record the outcome in the registry state file (B5), and
        // clean up the per-run host state after it — which an exec
        // cannot do, the whole reason the inner waits.
        RunMode::DetachedInner => {
            let exit = detach::inner_spawn_wait(
                cmd,
                &repo,
                flags.session.as_deref(),
                backend,
                merged.multiplexer.name(),
            );
            cleanup_per_run_state(
                waypipe_child,
                merged
                    .display
                    .is_waypipe()
                    .then_some(waypipe_socket_dir.as_path()),
                git_trust_file.as_deref(),
                krun_stage_dir.as_deref(),
                krun_gcroot_dir.as_deref(),
                krun_scratch_file.as_deref(),
                egress_child,
                egress_run_dir_path.as_deref(),
            );
            exit
        }
        RunMode::Exec => {
            // `exec` replaces this process on success, so the payload's
            // exit code propagates unchanged (cli.md D8); the call only
            // returns on failure, with the error as its return value.
            // podman's own stderr/stdout/stdin are INHERITED by the
            // exec, so a failing podman prints its own message and
            // exit code surfaces unchanged — nothing is swallowed
            // here (the f13 silent exit was the *payload* exiting on
            // EOF, not a lost podman error, bd myconfig-jho). The
            // waypipe client (D18) was already spawned: kill it —
            // nothing else will (the exec that would have orphaned it
            // onto PDEATHSIG never happened).
            use std::os::unix::process::CommandExt;
            let e = cmd.exec();
            if let Some(mut child) = waypipe_child {
                let _ = child.kill();
                let _ = child.wait();
            }
            if let Some(mut child) = egress_child {
                let _ = child.kill();
                let _ = child.wait();
            }
            if let Some(dir) = egress_run_dir_path.as_deref() {
                let _ = std::fs::remove_dir_all(dir);
            }
            eprintln!("mysbx: cannot exec {backend_bin}: {e}");
            if let Some(f) = &git_trust_file {
                let _ = std::fs::remove_dir_all(f.parent().expect("trust file lives in its dir"));
            }
            if let Some(d) = &krun_stage_dir {
                let _ = std::fs::remove_dir_all(d);
            }
            // The GC roots die with the failed run (bd
            // myconfig-mxu): the VM never started, the pins never
            // became live dependencies.
            if let Some(d) = &krun_gcroot_dir {
                let _ = std::fs::remove_dir_all(d);
            }
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            EXIT_INFRASTRUCTURE
        }
        RunMode::Once => {
            // cli.md D22: mysbx-once stays the PARENT — no exec — so
            // the temp root can be torn down after the payload. The
            // wait reuses the `--result` signal dance (SIGINT/SIGTERM
            // caught, forwarded to the RUN's own process group, no
            // timeout, no result file — the temp sidecar dies with
            // the run), then the per-run state cleanup and the ONCE
            // teardown run: the dirty-worktree guard, the kept
            // worktrees' repair, the surgical removal of THIS run's
            // registrations and the temp-root removal. The exit code
            // is the payload's own (D8 unchanged).
            let exit = once_run_wait(cmd);
            cleanup_per_run_state(
                waypipe_child,
                merged
                    .display
                    .is_waypipe()
                    .then_some(waypipe_socket_dir.as_path()),
                git_trust_file.as_deref(),
                krun_stage_dir.as_deref(),
                krun_gcroot_dir.as_deref(),
                krun_scratch_file.as_deref(),
                egress_child,
                egress_run_dir_path.as_deref(),
            );
            warn_hygiene_appeared(&repo.root, &hygiene_absent, "this run");
            if let Some(temp) = &once {
                *once_kept = once::teardown(temp, &repo);
            }
            exit
        }
        RunMode::Result => {
            let exit = run_with_result(
                cmd,
                &repo,
                &payload,
                flags.timeout,
                // workspace.md D5: a `--result` clone run writes its
                // outcome to the per-session `clones/NAME.json`, so
                // parallel sessions cannot overwrite each other's
                // results; a live run keeps `<sidecar>/result.json`.
                session.as_ref().map(|s| s.result.clone()),
            );
            warn_hygiene_appeared(&repo.root, &hygiene_absent, "this run");
            cleanup_per_run_state(
                waypipe_child,
                merged
                    .display
                    .is_waypipe()
                    .then_some(waypipe_socket_dir.as_path()),
                git_trust_file.as_deref(),
                krun_stage_dir.as_deref(),
                krun_gcroot_dir.as_deref(),
                krun_scratch_file.as_deref(),
                egress_child,
                egress_run_dir_path.as_deref(),
            );
            exit
        }
    }
}

/// The sidecar file holding the `masked`/`protected` entries that
/// were absent at the last live launch (config.md D37), one per line.
const HYGIENE_ABSENT_FILE: &str = "hygiene-absent";

/// The declared `masked`/`protected` entries absent below `root` —
/// the ones the grant layout skips, which the rw workspace lets the
/// payload create (config.md D37).
fn hygiene_absent_entries(merged: &merge::Merged, root: &std::path::Path) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for entry in merged.masked.iter().chain(merged.protected.iter()) {
        let rel = entry.trim_end_matches('/').to_owned();
        if !out.contains(&rel) && std::fs::symlink_metadata(root.join(&rel)).is_err() {
            out.push(rel);
        }
    }
    out
}

/// Warn about each of `absent` that exists below `root` now: the
/// entry was not protected against creation (config.md D37).
fn warn_hygiene_appeared(root: &std::path::Path, absent: &[String], when: &str) {
    for rel in absent {
        if std::fs::symlink_metadata(root.join(rel)).is_ok() {
            eprintln!(
                "mysbx: warning: {} did not exist when {when} started and exists now — \
                 masked/protected entries absent at launch are not protected against \
                 creation (config.md D37); review it before a host tool trusts it",
                root.join(rel).display()
            );
        }
    }
}

/// The launch half of the D37 creation check: warn about entries the
/// previous launch recorded as absent that exist now, then record this
/// launch's absent set in the sidecar (when it exists). Returns this
/// launch's absent set for the post-run re-check of a waited run.
fn hygiene_absent_launch_check(merged: &merge::Merged, repo: &repo::Repo) -> Vec<String> {
    let record = repo.sidecar.join(HYGIENE_ABSENT_FILE);
    if let Ok(text) = std::fs::read_to_string(&record) {
        let previous: Vec<String> = text
            .lines()
            .filter(|l| !l.is_empty())
            .map(str::to_owned)
            .collect();
        warn_hygiene_appeared(&repo.root, &previous, "the previous run");
    }
    let absent = hygiene_absent_entries(merged, &repo.root);
    if repo.sidecar.is_dir() {
        let body: String = absent.iter().map(|e| format!("{e}\n")).collect();
        if let Err(e) = write_atomically(&record, &body) {
            eprintln!("mysbx: {e}");
        }
    }
    absent
}

/// The per-run host state a WAITED run cleans up after the backend
/// ended — the waypipe client and token directory (D18), the krun git
/// trust directory (bd myconfig-zj2), the staging tree (bd
/// myconfig-xpq), the GC roots (bd myconfig-mxu) and the scratch file
/// (bd myconfig-0pi). The `--result` arm of `sandbox` and the inner
/// mysbx of a detached run (docs/design/detach.md B4: the inner
/// waits, so it can also clean up — an exec cannot) share it; the
/// exec-mode runs rely on PDEATHSIG and the next run's sweep instead.
/// All removals are best-effort like their originals: a name that is
/// already gone makes each a no-op.
fn cleanup_per_run_state(
    waypipe_child: Option<std::process::Child>,
    waypipe_socket_dir: Option<&std::path::Path>,
    git_trust_file: Option<&std::path::Path>,
    krun_stage_dir: Option<&std::path::Path>,
    krun_gcroot_dir: Option<&std::path::Path>,
    krun_scratch_file: Option<&std::path::Path>,
    egress_child: Option<std::process::Child>,
    egress_run_dir: Option<&std::path::Path>,
) {
    // The egress broker of a waited run (docs/design/egress.md E2): the
    // process that spawned it is still here, so it is killed, reaped and
    // its bind directory removed — an exec-mode run relies on
    // PR_SET_PDEATHSIG and the next run's sweep instead.
    if let Some(mut child) = egress_child {
        let _ = child.kill();
        let _ = child.wait();
    }
    if let Some(dir) = egress_run_dir {
        let _ = std::fs::remove_dir_all(dir);
    }
    // The waypipe client of a waited run is cleaned up here
    // (D18): a multi client never exits on its own when the
    // guest server goes away — kill it, reap it, and remove
    // the per-run token directory so nothing outlives the run.
    if let Some(mut child) = waypipe_child {
        let _ = child.kill();
        let _ = child.wait();
    }
    if let Some(dir) = waypipe_socket_dir {
        let _ = std::fs::remove_dir_all(dir);
    }
    // The per-run git trust dir the krun run wrote (bd
    // myconfig-zj2): required only while the container ran, so
    // a waited run removes it with the waypipe token dir. An
    // exec run replaces this process and cannot clean up — the
    // pid-scoped dir is the waypipe debris model.
    if let Some(f) = git_trust_file {
        let _ = std::fs::remove_dir_all(f.parent().expect("trust file lives in its dir"));
    }
    // The per-run krun staging tree (bd myconfig-xpq): the
    // binds pointed INTO it, so nothing in it outlives the
    // run as data — same pid-named lifecycle as the trust
    // dir, swept by the next run otherwise.
    if let Some(d) = krun_stage_dir {
        let _ = std::fs::remove_dir_all(d);
    }
    // The GC roots of a finished run (bd myconfig-mxu): the
    // VM is gone, the pins are no longer live dependencies
    // — release them so GC reclaims store paths only a dead
    // session kept alive (the sweep owns crashed exec runs).
    if let Some(d) = krun_gcroot_dir {
        let _ = std::fs::remove_dir_all(d);
    }
    // The per-run scratch file (bd myconfig-0pi, and the
    // direct arm's twin, bd myconfig-dak.7): the podman
    // guest's rm after the loop attach is best-effort, and a
    // payload that never called nix never attached it. A
    // name that is already gone makes this a no-op.
    if let Some(f) = krun_scratch_file {
        let _ = std::fs::remove_file(f);
    }
}

/// The waited half of a `--result` run (cli.md D8/D17, bd
/// myconfig-0ql): start the backend as a child, wait for its outcome
/// — bounded by `timeout_secs` when given — record that outcome in
/// the sidecar's `result.json` and exit by the interpreted
/// contract. The backend inherits mysbx's stdin/stdout/stderr, so a
/// payload's own output and its terminal stay exactly what a plain
/// run gives it; only WHO outlives the payload differs.
///
/// Cancellation (SIGINT/SIGTERM) is mysbx's own answer to Ctrl-C
/// while a run is being waited for: the signal goes to the process
/// GROUP — the backend is in it, a shell payload's children too — so
/// everything dies, the outcome is recorded as `cancelled` with the
/// signal named, and the exit code is the shell's `128 + signum`
/// (130 for SIGINT, 143 for SIGTERM). The record distinguishes the
/// signals a terminal sends (a cancellation) from everything else:
/// killed mid-exec.
///
/// The waited half of an once-run (cli.md D22): the same signal
/// dance — SIGINT/SIGTERM caught with the flag handler, delivered
/// to the whole process GROUP so a shell payload's children die too
/// — but no timeout, no result record (the temp sidecar is removed
/// with the run, a result file in it would be deleted before anyone
/// could read it, the very reason `--result` is refused in
/// once-mode) and no state derivation: the exit code is the child's
/// own, `128 + signum` for a cancellation (the shell's convention,
/// D8's `130`/`143`), `70` for a backend that never started.
fn once_run_wait(mut cmd: std::process::Command) -> i32 {
    CANCELLED.store(0, std::sync::atomic::Ordering::SeqCst);
    unsafe {
        libc_signal_catch(SIGINT);
        libc_signal_catch(SIGTERM);
        // A closed terminal SIGHUPs the parent (cli.md D22's
        // lifecycle): the run must not die with the default action —
        // that would leak the temp root — so HUP is caught and
        // forwarded to the group like the other cancellations, and
        // the exit code is the shell's `128 + 1`.
        libc_signal_catch(SIGHUP);
    }
    // The run gets its OWN process group (the detach tests' rule,
    // cli.md D22's lifecycle): the cancellation must reach the run's
    // processes — the backend, a shell payload's children — and
    // NOTHING else. mysbx-once inherits its caller's group; killing
    // that group (the pre-fix behaviour) would signal the caller
    // too — a script running mysbx-once, or the sibling processes
    // of the pipeline that started it. The child is made a group
    // leader BEFORE the spawn, so the whole run sits in one private
    // group and the forward below targets exactly it.
    {
        use std::os::unix::process::CommandExt;
        cmd.process_group(0);
    }
    let mut child = match cmd.spawn() {
        Ok(c) => c,
        Err(e) => {
            unsafe { libc_signal_restore() };
            eprintln!("mysbx-once: cannot exec the backend: {e}");
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            return EXIT_INFRASTRUCTURE;
        }
    };
    // The terminal half of the group isolation (review blocker 2
    // of bd myconfig-jhfo): the run's group has the terminal's
    // FOREGROUND too, or a backend that reads the tty is stopped by
    // SIGTTIN and never reaped — the wait loop would spin forever.
    // Only when mysbx itself is the foreground group (an
    // interactive run); a piped/scripted invocation has no terminal
    // to hand. `Foreground` takes the foreground back on every
    // return path (drop).
    let fg = Foreground {
        tty: Foreground::ours(),
        ours: unsafe { libc_getpgrp() } as u32,
    };
    fg.give(child.id());
    let mut signum: i32;
    loop {
        signum = CANCELLED.load(std::sync::atomic::Ordering::SeqCst);
        if signum != 0 {
            break;
        }
        match child.try_wait() {
            Ok(Some(status)) => {
                unsafe { libc_signal_restore() };
                return status.code().unwrap_or_else(|| {
                    use std::os::unix::process::ExitStatusExt;
                    // Died by a signal that was NOT our handled
                    // cancellation — the backend's own crash. The
                    // shell's convention again, matching the exec
                    // passthrough a plain run gives.
                    128 + status.signal().unwrap_or(0)
                });
            }
            Ok(None) => std::thread::sleep(std::time::Duration::from_millis(50)),
            Err(e) => {
                unsafe { libc_signal_restore() };
                eprintln!("mysbx-once: cannot wait for the backend: {e}");
                crate::hints::print(crate::hints::INFRASTRUCTURE);
                return EXIT_INFRASTRUCTURE;
            }
        }
    }
    // A cancellation: forward it to the RUN's group — the backend
    // is its leader, a shell payload's children are in it — never
    // the group mysbx-once itself inherited from its caller. Reap,
    // and report the shell's `128 + signum`. The teardown in the
    // caller still runs (that is once-mode's point: the temp root
    // must not outlive a killed run).
    unsafe {
        libc_kill(-(child.id() as i32), signum);
    }
    let _ = child.wait();
    128 + signum
}

/// The waited, recorded half of a `--result` run (cli.md D8/D17):
/// spawn, forward signals, enforce the timeout, write the outcome
/// record and interpret it into the exit code.
fn run_with_result(
    mut cmd: std::process::Command,
    repo: &repo::Repo,
    payload: &bwrap::Payload,
    timeout_secs: Option<u64>,
    // The per-session result file of a clone run (workspace.md D5),
    // or `None` for the live `<sidecar>/result.json` (cli.md D17).
    result_path: Option<std::path::PathBuf>,
) -> i32 {
    let payload_vec = match payload {
        bwrap::Payload::Command(args) => args.clone(),
        // Unreachable: the dispatcher refuses `--result` for the bare
        // form (D8/D17), so a waited run always has a command payload.
        bwrap::Payload::Shell => Vec::new(),
    };
    let started = std::time::Instant::now();
    let started_at = result::epoch_secs(std::time::SystemTime::now());

    // The signal dance: SIGINT/SIGTERM/SIGALRM are caught with one
    // flag-setting handler — everything else about the outcome is the
    // wait loop's business. `alarm(2)` delivers the timeout budget as
    // SIGALRM, zero dependencies, so raw libc symbols it is (the same
    // idiom main.rs and the `gui` detach use).
    CANCELLED.store(0, std::sync::atomic::Ordering::SeqCst);
    unsafe {
        libc_signal_catch(SIGINT);
        libc_signal_catch(SIGTERM);
        libc_signal_catch(SIGALRM);
        if let Some(secs) = timeout_secs {
            libc_alarm(secs);
        }
    }
    let spawn_failed = |e: std::io::Error| {
        // A backend that never started is an infrastructure error —
        // but it is still recorded: the run DID happen, it failed at
        // the boundary, and a batch driver polling `result.json` for
        // THIS run needs the outcome to exist. The hint ID
        // (hint.backend-cannot-start, bd myconfig-nj1s) is recorded
        // in the SAME record's `hints` array — printed on stderr too,
        // so the interactive and the batch surface agree. The record
        // is built AFTER the record-call below registers the ID, so
        // the `hints` array carries it.
        crate::hints::record(crate::hints::BACKEND_CANNOT_START);
        let record = result::Record {
            state: result::State::InfrastructureError,
            repo: repo.root.to_string_lossy().into_owned(),
            sidecar: repo.sidecar.to_string_lossy().into_owned(),
            payload: payload_vec.clone(),
            started_at,
            finished_at: result::epoch_secs(std::time::SystemTime::now()),
            duration_ms: started.elapsed().as_millis() as u64,
            timeout: timeout_secs,
            payload_exit: None,
            payload_signal: None,
            error: Some(format!("cannot exec the backend: {e}")),
            hints: crate::hints::take()
                .ids()
                .iter()
                .map(|s| s.to_string())
                .collect(),
        };
        record_result(&record, repo, result_path.as_deref());
        crate::hints::refuse(
            format_args!("cannot exec the backend: {e}"),
            crate::hints::BACKEND_CANNOT_START,
        )
    };
    // The run gets its OWN process group — the same rule as
    // once_run_wait (cli.md D22): the cancellation must reach the
    // run's processes and NOTHING else. mysbx inherits its caller's
    // group; killing THAT group (the pre-fix behaviour) would
    // signal the caller too — a script running mysbx, or the sibling
    // processes of the pipeline that started it. The child is made
    // a group leader BEFORE the spawn, so the whole run sits in one
    // private group and the kill below targets exactly it.
    {
        use std::os::unix::process::CommandExt;
        cmd.process_group(0);
    }
    let mut child = match cmd.spawn() {
        Ok(c) => c,
        Err(e) => {
            // The flags must not fire on the NEXT command — a leftover
            // alarm or handler is not its budget.
            unsafe {
                libc_alarm(0);
                libc_signal_restore();
            }
            return spawn_failed(e);
        }
    };
    // The same terminal handoff as `once_run_wait` (review blocker
    // 2 of bd myconfig-jhfo): the run's group must own the
    // terminal's foreground, or a terminal-reading backend is
    // SIGTTIN-stopped and the wait never reaps it.
    let fg = Foreground {
        tty: Foreground::ours(),
        ours: unsafe { libc_getpgrp() } as u32,
    };
    fg.give(child.id());

    // The wait loop: poll the child, watch the cancellation flag.
    // SIGALRM (the exhausted budget) sets the flag like a
    // cancellation; the loop cannot tell them apart by flag alone, so
    // the handler records WHICH signal arrived and the state comes
    // from that: SIGALRM → timed-out, SIGINT/SIGTERM → cancelled.
    let mut waited: Option<std::process::ExitStatus> = None;
    let mut signum: i32;
    loop {
        signum = CANCELLED.load(std::sync::atomic::Ordering::SeqCst);
        if signum != 0 {
            break;
        }
        match child.try_wait() {
            Ok(Some(status)) => {
                waited = Some(status);
                break;
            }
            Ok(None) => std::thread::sleep(std::time::Duration::from_millis(50)),
            Err(e) => {
                unsafe {
                    libc_alarm(0);
                    libc_signal_restore();
                }
                return spawn_failed(e);
            }
        }
    }
    // The payload's own fate — threaded as data, not statics: the
    // backend IS the payload process (it execs it inside the
    // sandbox), so its exit status is the record's `payloadExitCode`
    // (or `payloadSignal` when it died by one). Only a run that
    // reached an end on its own has one; a killed run does not — its
    // outcome is mysbx's kill, not the payload's.
    let ended = if signum != 0 {
        // Cancelled or timed out: kill the whole RUN's process group —
        // the backend is its leader, a shell payload's children are
        // in it — never the group mysbx itself inherited from its
        // caller — then reap it, so no sandbox process outlives the
        // budget. KILL,
        // not TERM: a graceful escalation would need a second wait
        // loop with its own budget, and the operator asked for THIS
        // run to end now. The child is reaped BEFORE the state is
        // derived, so the record is final when it is written.
        unsafe {
            libc_kill(-(child.id() as i32), SIGKILL);
        }
        let _ = child.wait();
        if signum == SIGALRM {
            result::State::TimedOut
        } else {
            result::State::Cancelled { signum }
        }
    } else {
        outcome_of(waited.expect("the loop only exits with a status")).0
    };
    let (payload_exit, payload_signal) = if signum != 0 {
        (None, None)
    } else {
        let (_, exit, signal) = outcome_of(waited.expect("the loop only exits with a status"));
        (exit, signal)
    };
    unsafe {
        libc_alarm(0);
        libc_signal_restore();
    }
    let record = result::Record {
        state: ended.clone(),
        repo: repo.root.to_string_lossy().into_owned(),
        sidecar: repo.sidecar.to_string_lossy().into_owned(),
        payload: payload_vec,
        started_at,
        finished_at: result::epoch_secs(std::time::SystemTime::now()),
        duration_ms: started.elapsed().as_millis() as u64,
        timeout: timeout_secs,
        payload_exit,
        payload_signal,
        error: None,
        hints: crate::hints::take()
            .ids()
            .iter()
            .map(|s| s.to_string())
            .collect(),
    };
    record_result(&record, repo, result_path.as_deref());
    ended.exit_code()
}

/// Interpret the backend's final [`ExitStatus`](std::process::ExitStatus)
/// as the record's state plus the payload's own fate: exited `0` →
/// completed, exited non-zero → failed, died by a signal → failed with
/// the signal recorded (a payload killed by its own crash is a FAILED
/// run, not a cancellation — nothing cancelled it).
fn outcome_of(status: std::process::ExitStatus) -> (result::State, Option<i32>, Option<String>) {
    use std::os::unix::process::ExitStatusExt;
    if let Some(code) = status.code() {
        if code == 0 {
            (result::State::Completed, Some(0), None)
        } else {
            (result::State::Failed, Some(code), None)
        }
    } else if let Some(signum) = status.signal() {
        (
            result::State::Failed,
            None,
            Some(result::signal_name(signum)),
        )
    } else {
        // Neither a code nor a signal — the stop of a traced process,
        // which a plain run would not stop for either. A failed run
        // with no payload fate: the file stays honest by omission.
        (result::State::Failed, None, None)
    }
}

/// Record the refusal of a `--result` run that never spawned its
/// backend (PR-119 finding 11, round-2 E): the pipeline's exit-70
/// early returns — the refusals a batch driver most needs to see,
/// because no payload ran and no other artifact appears — land
/// here through the `sandbox` wrapper, which detects them by the
/// exit code. The record is a best-effort `infrastructure-error`:
/// the hints the refusals printed (collected process-wide), the
/// payload argv, no payload fate.
///
/// The TARGET is the one the pipeline itself would write to
/// (round-2 E): the derived sidecar — with the `--sidecar ALT`
/// override applied, the same resolution steps 1/1b take — and,
/// for a `--session NAME` run, the per-session `clones/NAME.json`
/// (workspace.md D5) so a refused clone run cannot overwrite
/// another session's live `result.json`. Everything here is quiet
/// and best-effort: the refusal itself already printed on stderr,
/// and a target that cannot be resolved (no repo, a bad override)
/// simply leaves no record — the same honest gap as a run from a
/// directory no sidecar belongs to.
fn record_refusal_result(flags: &Flags, payload: &bwrap::Payload) {
    // The quiet twin of the pipeline's step 1/1b: resolve the repo,
    // apply the `--sidecar` override without the diagnostics (the
    // pipeline already printed them for THIS refusal).
    let mut repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(_) => return, // nowhere to record
    };
    if let Some(raw) = &flags.sidecar {
        let (Ok(cwd), Some(home)) = (std::env::current_dir(), std::env::var_os("HOME")) else {
            return;
        };
        let Ok(sidecar) = merge::resolve_cli_path(raw, "--sidecar", Path::new(&home), &cwd) else {
            return;
        };
        if repo::check_git_dirs_against_sidecar(&repo.git_dirs, &sidecar).is_err() {
            return;
        }
        repo.sidecar = sidecar;
    }
    // workspace.md D5: a clone run's outcome lands in the session's
    // own file, never the live one — a refusal is an outcome too.
    let target = flags
        .session
        .as_deref()
        .map(|name| session::Session::new(&repo, name).result);
    let now = std::time::SystemTime::now();
    let record = result::Record {
        state: result::State::InfrastructureError,
        repo: repo.root.to_string_lossy().into_owned(),
        sidecar: repo.sidecar.to_string_lossy().into_owned(),
        payload: match payload {
            bwrap::Payload::Command(args) => args.clone(),
            bwrap::Payload::Shell => Vec::new(),
        },
        started_at: result::epoch_secs(now),
        finished_at: result::epoch_secs(now),
        duration_ms: 0,
        timeout: None,
        payload_exit: None,
        payload_signal: None,
        error: Some(
            "the run was refused before the backend started \
                     (exit 70 — read the mysbx: diagnostics of this invocation)"
                .to_owned(),
        ),
        hints: crate::hints::take()
            .ids()
            .iter()
            .map(|s| s.to_string())
            .collect(),
    };
    record_result(&record, &repo, target.as_deref());
}

/// Write `r` to `<sidecar>/result.json` — or, for a clone run, to the
/// per-session `<sidecar>/clones/NAME.json` (workspace.md D5) handed in
/// as `session_result` — atomically, via the same [`write_atomically`]
/// the config writer uses, so a batch driver never reads a half-written
/// file — and point the operator at it on stderr (stdout is the
/// payload's, cli.md D9). The pointer line goes to stderr in both
/// cases (D5).
///
/// SIDE EFFECTS beyond the write: [`result::mark_recorded`] flips
/// the recorded flag (the teardown of a `--result` run relies on
/// it), and a `session_result` whose `clones/` directory does not
/// exist yet (a session refused before its first clone) is CREATED
/// inside the sidecar — the refusal is still recorded.
///
/// A failure to WRITE the result does not change the run's outcome:
/// the payload ran, its state is what it is, and the exit code comes
/// from the record — the operator just also learns that the outcome
/// was not recorded, from the `mysbx: ` diagnosis. Silent data loss
/// it must not be; a wrong exit code it must not cause either.
fn record_result(r: &result::Record, repo: &repo::Repo, session_result: Option<&std::path::Path>) {
    result::mark_recorded();
    let path = session_result
        .map(std::path::Path::to_path_buf)
        .unwrap_or_else(|| repo.sidecar.join(result::FILE_NAME));
    // A session refused before its first clone has no `clones/` yet;
    // create it (symlink-refusing, like `session::execute`) inside an
    // existing sidecar so the refusal is still recorded.
    if let Some(dir) = session_result.and_then(std::path::Path::parent) {
        if repo.sidecar.is_dir() {
            if let Err(e) = ensure_plain_dir(dir) {
                eprintln!("mysbx: cannot write {}: {e}", path.display());
                return;
            }
        }
    }
    if let Err(e) = write_atomically(&path, &result::render(r)) {
        eprintln!("mysbx: cannot write {}: {e}", path.display());
    } else {
        eprintln!("mysbx: result: {}", path.display());
    }
}

/// The flag the SIGINT/SIGTERM/SIGALRM handlers set: `0` no signal,
/// otherwise the number of the signal that arrived. A plain atomic
/// store is all a handler may do (no allocation, no locks — async
/// signal safety); the wait loop loads it with `SeqCst` and derives
/// everything else.
static CANCELLED: std::sync::atomic::AtomicI32 = std::sync::atomic::AtomicI32::new(0);

// The signal numbers (the usual Linux ones — the crate targets
// NixOS/Linux only, the same list main.rs and the `gui` detach use).
const SIGINT: i32 = 2;
const SIGALRM: i32 = 14;
const SIGTERM: i32 = 15;
const SIGKILL: i32 = 9;

/// The one handler for all three caught signals: record the number,
/// return. Everything else is the wait loop's business.
unsafe extern "C" fn on_signal(signum: i32) {
    CANCELLED.store(signum, std::sync::atomic::Ordering::SeqCst);
}

/// Install [`on_signal`] for the given signal — `signal(2)` via the
/// raw libc symbol, the zero-dependency idiom of main.rs.
unsafe fn libc_signal_catch(signum: i32) {
    #[allow(non_snake_case)]
    extern "C" {
        fn signal(signum: i32, handler: usize) -> usize;
    }
    signal(signum, on_signal as unsafe extern "C" fn(i32) as usize);
}

/// Restore the default action for the three caught signals — a
/// leftover handler would eat the NEXT command's Ctrl-C (the same
/// reason [`run_with_result`] clears the alarm).
unsafe fn libc_signal_restore() {
    #[allow(non_snake_case)]
    extern "C" {
        fn signal(signum: i32, handler: usize) -> usize;
    }
    const SIG_DFL: usize = 0;
    signal(SIGINT, SIG_DFL);
    signal(SIGALRM, SIG_DFL);
    signal(SIGTERM, SIG_DFL);
}

/// `alarm(2)`: deliver SIGALRM after `secs` seconds — the timeout
/// budget, zero dependencies. `alarm(0)` cancels a pending one.
unsafe fn libc_alarm(secs: u64) {
    extern "C" {
        fn alarm(secs: std::os::raw::c_uint) -> std::os::raw::c_uint;
    }
    alarm(secs as std::os::raw::c_uint);
}

/// `kill(2)` on a process group (negative pid). Raw libc, as above.
unsafe fn libc_kill(pgrp: i32, signum: i32) {
    extern "C" {
        fn kill(pid: i32, signum: i32) -> i32;
    }
    kill(pgrp, signum);
}

// The terminal-handoff signals: SIGTTOU/SIGTTIN are what the kernel
// sends a BACKGROUND process that writes to / reads from the terminal,
// and — the trap — what `tcsetpgrp(3)` itself raises when the CALLER
// is not the foreground group. Ignoring them for the handoff window
// is the canonical `tcsetpgrp` idiom.
const SIGTTOU: i32 = 21;
const SIGTTIN: i32 = 22;

/// Give the run's process group the terminal's FOREGROUND, and take
/// it back on drop (review blocker 2 of bd myconfig-jhfo): the
/// process-group isolation (`Command::process_group(0)`) puts the
/// backend in its own group, but the terminal's foreground group
/// stays mysbx's — a backend that reads the terminal is then stopped
/// by SIGTTIN and the wait loop spins forever over a child that will
/// never be reaped.
///
/// The handoff only happens when mysbx itself is the foreground
/// group of a real terminal: a piped/scripted invocation (no tty, or
/// another pipeline stage in the foreground) must not steal a
/// terminal it does not own — its child inherits the same
/// non-interactive situation, exactly what a plain run gives it.
/// Both `tcsetpgrp` calls run with SIGTTOU/SIGTTIN ignored (the
/// kernel raises SIGTTOU at a background `tcsetpgrp` — ignoring it
/// lets the call succeed), and the restore ignores failures: the
/// terminal may die with the run (SIGHUP path), and a foreground
/// nobody holds is the terminal's own business then.
struct Foreground {
    tty: Option<std::path::PathBuf>,
    ours: u32,
}

impl Foreground {
    /// Whether mysbx's own group owns the foreground of its
    /// controlling terminal. `/dev/tty` — the ctty of the session,
    /// whatever stdio is redirected to — is the device that
    /// matters: a `run -- CMD` with piped stdio still hands a
    /// shell payload the interactive terminal through its ctty, so
    /// the gate is the ctty's OWNERSHIP, never stdio's shape. The
    /// comparison is against mysbx's own PROCESS GROUP (not its
    /// pid): a foregrounded group whose leader is not mysbx (a
    /// shell pipeline stage) is still mysbx's group, and the
    /// handoff is ours to make; the foreground of some OTHER group
    /// is not ours to take. No ctty at all (a scripted/CI
    /// invocation, the test harness) opens no `/dev/tty` and
    /// yields `None` — nothing to hand, nothing to restore.
    fn ours() -> Option<std::path::PathBuf> {
        let tty = std::path::PathBuf::from("/dev/tty");
        let fg = unsafe { libc_tcgetpgrp(&tty) }?;
        (fg == unsafe { libc_getpgrp() }).then_some(tty)
    }

    /// Hand the foreground of the terminal to `pgid`. Best-effort:
    /// a tty that dies mid-run takes its foreground with it.
    fn give(&self, pgid: u32) {
        let Some(tty) = &self.tty else { return };
        unsafe { libc_tcsetpgrp(tty, pgid as i32) };
    }

    /// Take the foreground back before exiting — the operator's
    /// next command expects to type at a shell that owns the
    /// terminal again.
    fn take_back(&self) {
        self.give(self.ours);
    }
}

impl Drop for Foreground {
    fn drop(&mut self) {
        self.take_back();
    }
}

/// `getpgrp(3)`: mysbx's own process group — the group the terminal
/// handoff must be able to take the foreground back for.
unsafe fn libc_getpgrp() -> i32 {
    extern "C" {
        fn getpgrp() -> i32;
    }
    getpgrp()
}

/// `tcgetpgrp(3)` on `/dev/tty`: the terminal's foreground process
/// group, or `None` when the path is no terminal (or cannot be
/// opened).
unsafe fn libc_tcgetpgrp(tty: &Path) -> Option<i32> {
    extern "C" {
        fn open(path: *const std::os::raw::c_char, flags: i32, ...) -> i32;
        fn tcgetpgrp(fd: i32) -> i32;
        fn close(fd: i32) -> i32;
    }
    const O_RDONLY: i32 = 0;
    let path = tty.as_os_str().as_encoded_bytes();
    let mut with_nul = [0u8; 16];
    if path.len() >= with_nul.len() {
        return None;
    }
    with_nul[..path.len()].copy_from_slice(path);
    let fd = open(with_nul.as_ptr().cast(), O_RDONLY);
    if fd < 0 {
        return None;
    }
    let pgrp = tcgetpgrp(fd);
    close(fd);
    (pgrp >= 0).then_some(pgrp)
}

/// `tcsetpgrp(3)` on `/dev/tty` with SIGTTOU/SIGTTIN ignored — the
/// caller of a foreground handoff is backgrounded by its own call,
/// and the kernel's SIGTTOU would stop it otherwise.
unsafe fn libc_tcsetpgrp(tty: &Path, pgrp: i32) {
    extern "C" {
        fn open(path: *const std::os::raw::c_char, flags: i32, ...) -> i32;
        fn tcsetpgrp(fd: i32, pgrp: i32) -> i32;
        fn close(fd: i32) -> i32;
        fn signal(signum: i32, handler: usize) -> usize;
    }
    const O_RDONLY: i32 = 0;
    const SIG_IGN: usize = 1;
    const SIG_DFL: usize = 0;
    let path = tty.as_os_str().as_encoded_bytes();
    let mut with_nul = [0u8; 16];
    if path.len() >= with_nul.len() {
        return;
    }
    with_nul[..path.len()].copy_from_slice(path);
    let fd = open(with_nul.as_ptr().cast(), O_RDONLY);
    if fd < 0 {
        return;
    }
    signal(SIGTTOU, SIG_IGN);
    signal(SIGTTIN, SIG_IGN);
    tcsetpgrp(fd, pgrp);
    signal(SIGTTOU, SIG_DFL);
    signal(SIGTTIN, SIG_DFL);
    close(fd);
}

/// Everything that must stay unwritable for `path` to still be THIS
/// policy file on the next run (review-4 item 1): the pathname is
/// walked component by component on the host filesystem, and every
/// directory entry it traverses is recorded — with the parents of that
/// entry already resolved, so an intermediate symlink is recorded as
/// the entry it is *and* followed — followed by the fully resolved
/// target.
///
/// Why the entries and not only the target: mysbx finds its policy by
/// PATHNAME. Home Manager writes `~/.config/mysbx/config.toml` as a
/// symlink into the immutable `/nix/store`; a payload that can write
/// `~/.config/mysbx` cannot touch the target, but it can unlink the
/// symlink and put its own `config.toml` there — and the next run
/// reads that one. The same holds for every directory above it (a
/// writable parent can rename the directory out of the way) and for
/// symlinks in intermediate components.
///
/// Fail-closed by construction: a component that cannot be read as a
/// symlink is treated as a plain entry, and a symlink chain longer
/// than [`SYMLINK_BUDGET`] stops being followed — in both cases the
/// entries collected so far stay protected, so an error can only
/// remove the FOLLOWING of a link, never the protection of the
/// pathname the run actually used.
fn trusted_policy(path: &std::path::Path) -> bwrap::PolicyPath {
    use std::collections::VecDeque;
    use std::ffi::OsString;

    // A relative path can only come from a caller that built it from
    // the CWD; resolve it the same way the rest of the pipeline would,
    // so the guarded set is absolute like every `rw` source it is
    // compared against.
    let absolute = if path.is_absolute() {
        path.to_path_buf()
    } else {
        match std::env::current_dir() {
            Ok(cwd) => cwd.join(path),
            Err(_) => return bwrap::PolicyPath::lexical(path),
        }
    };
    let mut pending: VecDeque<OsString> = absolute
        .components()
        .map(|c| c.as_os_str().to_owned())
        .collect();
    let mut guarded: Vec<std::path::PathBuf> = Vec::new();
    let mut cur = std::path::PathBuf::from("/");
    let mut budget = SYMLINK_BUDGET;
    while let Some(component) = pending.pop_front() {
        if component == *std::ffi::OsStr::new("/") {
            cur = std::path::PathBuf::from("/");
            continue;
        }
        if component == *std::ffi::OsStr::new(".") {
            continue;
        }
        if component == *std::ffi::OsStr::new("..") {
            cur.pop();
            continue;
        }
        let entry = cur.join(&component);
        if !guarded.contains(&entry) {
            guarded.push(entry.clone());
        }
        match std::fs::read_link(&entry) {
            // A symlink: the ENTRY stays protected (it is what the next
            // run traverses) and the walk continues through its target,
            // relative ones against the directory the link lives in —
            // exactly how the kernel resolves it.
            Ok(target) if budget > 0 => {
                budget -= 1;
                for c in target
                    .components()
                    .map(|c| c.as_os_str().to_owned())
                    .collect::<Vec<_>>()
                    .into_iter()
                    .rev()
                {
                    pending.push_front(c);
                }
            }
            _ => cur = entry,
        }
    }
    if !guarded.contains(&cur) {
        guarded.push(cur);
    }
    bwrap::PolicyPath {
        path: absolute,
        guarded,
    }
}

/// How many symlinks [`trusted_policy`] follows before it stops — the
/// usual kernel limit (`ELOOP` at 40). A loop or a deeper chain leaves
/// the entries collected so far protected; nothing is silently
/// unprotected.
const SYMLINK_BUDGET: usize = 40;

/// The crate's shared libc signal binding (`sigaction(2)`, `kill(2)`,
/// `pthread_sigmask(3)`): the dependency-free
/// approach the std library uses internally, so the crate keeps zero
/// dependencies. Shared by `main.rs` (SIGPIPE back to its default) and
/// `mysbx-egress-relay` (mask a window, forward termination signals to
/// the payload).
///
/// The crate targets unix; the module compiles away elsewhere.
#[cfg(unix)]
pub mod sig {
    #[allow(non_snake_case)]
    extern "C" {
        fn kill(pid: i32, sig: i32) -> i32;
        fn pthread_sigmask(how: i32, set: *const SigSet, old: *mut SigSet) -> i32;
        fn sigemptyset(set: *mut SigSet) -> i32;
        fn sigaddset(set: *mut SigSet, signum: i32) -> i32;
        fn sigaction(signum: i32, act: *const SigAction, old: *mut SigAction) -> i32;
    }

    /// The platform's `sigset_t`: a 128-byte block, which glibc and musl
    /// both accept as an over-large (never under-large) buffer for the
    /// mask they see. Only `sigemptyset`/`sigaddset`/`pthread_sigmask`
    /// and `sigaction` (as `sa_mask`) touch it, always starting from
    /// zeroed bytes.
    #[repr(C, align(8))]
    #[derive(Clone, Copy)]
    pub struct SigSet([u8; 128]);

    impl SigSet {
        /// A zeroed set — the starting point for `sigemptyset`.
        pub fn empty() -> Self {
            SigSet([0u8; 128])
        }
    }

    /// `SIG_BLOCK`.
    pub const BLOCK: i32 = 0;
    /// `SIG_UNBLOCK`.
    pub const UNBLOCK: i32 = 1;

    /// Build a set from `signals` via `sigemptyset` + `sigaddset`.
    ///
    /// # Safety
    /// Pure libc calls on a local buffer; `signals` must be valid
    /// signal numbers.
    pub unsafe fn set_of(signals: &[i32]) -> SigSet {
        let mut set = SigSet::empty();
        unsafe {
            sigemptyset(&mut set);
            for &sig in signals {
                sigaddset(&mut set, sig);
            }
        }
        set
    }

    /// Block or unblock `set` on the calling thread, returning the
    /// previous mask.
    ///
    /// # Safety
    /// Like [`on_info`]: the caller owns this thread's signal policy.
    pub unsafe fn mask(how: i32, set: &SigSet) -> SigSet {
        let mut old = SigSet::empty();
        unsafe {
            pthread_sigmask(how, set, &mut old);
        }
        old
    }

    /// Restore a previously saved mask.
    ///
    /// # Safety
    /// As [`mask`]; `old` must come from [`mask`].
    pub unsafe fn restore_mask(old: &SigSet) {
        unsafe {
            pthread_sigmask(2, old, std::ptr::null_mut()); // SIG_SETMASK
        }
    }

    /// The libc `struct sigaction` (glibc and musl, x86_64 and aarch64:
    /// handler, 128-byte mask, `int` flags, restorer — 152 bytes).
    #[repr(C)]
    struct SigAction {
        sa_sigaction: usize,
        sa_mask: SigSet,
        sa_flags: i32,
        sa_restorer: usize,
    }

    /// `SA_SIGINFO`: the handler receives a `siginfo_t`.
    const SA_SIGINFO: i32 = 0x4;
    /// `SA_RESTART`: restart interrupted system calls, as `signal()` does.
    const SA_RESTART: i32 = 0x1000_0000;

    /// `SI_KERNEL`: the signal was raised by the kernel itself — for
    /// `SIGINT`, the terminal driver's `^C` to the foreground process
    /// group. A `kill(2)` from a process carries `SI_USER` instead.
    pub const SI_KERNEL: i32 = 0x80;

    /// An `SA_SIGINFO` handler: `(signum, siginfo_t *, ucontext *)`.
    pub type InfoHandler = unsafe extern "C" fn(i32, *const u8, *mut u8);

    /// The `si_code` of a `siginfo_t` (the third `int`: `si_signo`,
    /// `si_errno`, `si_code` on Linux).
    ///
    /// # Safety
    /// `info` must be the `siginfo_t` pointer an [`InfoHandler`] got.
    pub unsafe fn si_code(info: *const u8) -> i32 {
        unsafe { std::ptr::read_unaligned(info.add(8) as *const i32) }
    }

    /// `SIGHUP`.
    pub const HUP: i32 = 1;
    /// `SIGINT`.
    pub const INT: i32 = 2;
    /// `SIGPIPE`.
    pub const PIPE: i32 = 13;
    /// `SIGTERM`.
    pub const TERM: i32 = 15;

    /// Restore a signal to its default action (`SIG_DFL`). Uses
    /// `sigaction`, which is async-signal-safe, so it may also run in a
    /// child between `fork` and `exec`.
    ///
    /// # Safety
    /// Signals are process-global: the caller must own the process'
    /// handler policy for `signum` (the two binaries do, at startup).
    pub unsafe fn to_default(signum: i32) {
        let act = SigAction {
            sa_sigaction: 0, // SIG_DFL
            sa_mask: SigSet::empty(),
            sa_flags: 0,
            sa_restorer: 0,
        };
        unsafe { sigaction(signum, &act, std::ptr::null_mut()) };
    }

    /// `kill(pid, signum)`.
    ///
    /// # Safety
    /// The caller is responsible for the target pid.
    pub unsafe fn kill_pid(pid: i32, signum: i32) {
        unsafe { kill(pid, signum) };
    }

    /// Install `handler` for `signum` with `SA_SIGINFO | SA_RESTART`, so
    /// the handler can tell who raised the signal ([`si_code`]).
    ///
    /// # Safety
    /// Process-global handler policy, as [`to_default`].
    pub unsafe fn on_info(signum: i32, handler: InfoHandler) -> std::io::Result<()> {
        let act = SigAction {
            sa_sigaction: handler as *const () as usize,
            sa_mask: unsafe { set_of(&[]) },
            sa_flags: SA_SIGINFO | SA_RESTART,
            sa_restorer: 0,
        };
        if unsafe { sigaction(signum, &act, std::ptr::null_mut()) } == 0 {
            Ok(())
        } else {
            Err(std::io::Error::last_os_error())
        }
    }
}

/// Whether a `[env]` / forwarded name looks like a model credential
/// (docs/design/config.md D28, bd myconfig-t24): split at `_`; a part
/// equal to `KEY`, `TOKEN`, `SECRET`, `PASSWORD`, `PASSWD`,
/// `CREDENTIAL`, `CREDENTIALS` or `AUTH`, or a name ending in `APIKEY`,
/// matches. `GIT_AUTHOR_NAME` and `KEYMAP` pass — the split is on `_`
/// parts and the `APIKEY` suffix, not substrings. A documented
/// residual risk remains: a secret under an innocent name.
pub fn credential_shape(name: &str) -> bool {
    // Case-insensitive: `openai_api_key` is refused like
    // `OPENAI_API_KEY`; the `APIKEY` suffix likewise.
    let upper = name.to_ascii_uppercase();
    if upper.ends_with("APIKEY") {
        return true;
    }
    upper.split('_').any(|part| {
        matches!(
            part,
            "KEY"
                | "TOKEN"
                | "SECRET"
                | "PASSWORD"
                | "PASSWD"
                | "CREDENTIAL"
                | "CREDENTIALS"
                | "AUTH"
        )
    })
}

/// The fixed IN-SANDBOX destination directory the per-run egress socket
/// directory is bound read-only at ([`bwrap::EGRESS_DIR`],
/// docs/design/egress.md E4): the channel's bind target, never a host
/// path. The host-side source is the per-run directory under
/// `$XDG_RUNTIME_DIR`.
pub const EGRESS_SOCKET_DIR: &str = "/run/mysbx-egress";
/// Validate the `MYSBX_EGRESS_SOCKET_NAME` pin (bd myconfig-ps3i): one
/// plain file-name component (`[A-Za-z0-9._-]+`, not `.`/`..`, no `/`),
/// because the name becomes the socket file inside the per-run egress
/// directory the broker owns (docs/design/egress.md E4). A path shape
/// here would mean nothing — the directory is per run, never pinned.
///
/// Returns a full operator-facing message naming the setting and the
/// offending value on failure.
pub fn validate_egress_socket(setting: &str, name: &str) -> Result<(), String> {
    let complain = |why: &str| {
        format!(
            "{setting} = `{name}` {why}: the name becomes the socket inside \
             the per-run egress directory, so it must be one plain \
             file-name component (docs/design/egress.md E4)"
        )
    };
    let plain = !name.is_empty()
        && name != "."
        && name != ".."
        && !name.contains('/')
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'_' | b'-'));
    if !plain {
        return Err(complain(
            "is not a plain file name (letters, digits, `.`, `_`, `-`; not `.`/`..`, \
             no `/`)",
        ));
    }
    Ok(())
}

/// The `network = "proxy-only"` channel resolved from the wrapper's
/// pins (bd myconfig-mo3.2.6), owned so it can be validated in step 4b
/// (before the session clone) and used later to build the argv.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EgressPins {
    /// The socket file name inside the per-run egress directory
    /// (bound read-only at [`bwrap::EGRESS_DIR`]).
    pub socket: String,
    /// The LiteLLM port the relay listens on inside the sandbox.
    pub port: u16,
    /// The relay binary.
    pub relay_bin: String,
    /// The store directory with the sandbox's `hosts` and
    /// `nsswitch.conf`.
    pub etc_dir: String,
    /// The per-run broker binary (`MYSBX_EGRESS_BROKER`), REQUIRED since
    /// the static forwarder unit went away (bd myconfig-ps3i): the run
    /// creates its own channel or refuses, never binds a host directory
    /// (docs/design/egress.md E3/E6).
    pub broker_bin: String,
    /// The directory a broker-backed run binds: `$XDG_RUNTIME_DIR/mysbx-egress/<pid>`,
    /// resolved and length-checked in step 4b so a missing
    /// `$XDG_RUNTIME_DIR` refuses the run BEFORE anything is created
    /// (docs/design/egress.md E4/E5).
    pub broker_dir: std::path::PathBuf,
    /// The CONNECT-lane table (docs/design/egress-connect.md E7, bd
    /// myconfig-ew9s): one row per merged `allow-domains` entry plus
    /// the port filter from `connect-ports`. EMPTY for a plain
    /// `proxy-only` run — the phase-B degenerate case, the table is
    /// then the one LiteLLM row inside the broker, and no
    /// `--allow-*` flag is emitted at all. Non-empty ONLY for the
    /// bubblewrap pairing, so the layered nono backend's phase-B
    /// behavior is untouched.
    pub allow_domains: Vec<String>,
    pub connect_ports: Vec<u16>,
    /// The fvi public lane (bd myconfig-fvi): `network = "public"` —
    /// the broker runs `--public` (every target admitted, the
    /// hard-deny set the rule) instead of a table. Exactly one of
    /// `public` and a non-empty table holds: the gates upstream
    /// refuse an allowlist under the public profile, and the broker's
    /// parse refuses the mixed argv.
    pub public: bool,
    /// The `[[host-services]]` rows (bd myconfig-db56, docs/design/
    /// egress-host-services.md E15): argv-pinned forwards to named
    /// host loopback endpoints, one `--host-service name=127.0.0.1:<port>`
    /// flag per row. EMPTY for a run without the key. The rows ride
    /// the proxy-only transport like the channel itself and are
    /// independent of the CONNECT table (a row is a forward, not a
    /// grant — no proxy variables, no `connect-ports` requirement).
    pub host_services: Vec<config::HostServiceRow>,
}

/// Resolve and validate the `proxy-only` egress channel from
/// `MYSBX_EGRESS_SOCKET_NAME` / `MYSBX_EGRESS_PORT` /
/// `MYSBX_EGRESS_RELAY` / `MYSBX_EGRESS_ETC` / `MYSBX_EGRESS_BROKER`
/// (docs/design/config.md D20, bd myconfig-mo3.2.6; the name pin and the
/// required broker since bd myconfig-ps3i, docs/design/egress.md E4/E6).
///
/// Runs in step 4b, BEFORE anything is created (`ensure_state_dirs`, the
/// SSH key, the session clone) and before the `--dry-run` return.
/// Refuses with a printed, operator-facing message:
///
/// - a missing setting (naming the option to enable),
/// - a broker pin (the channel is the per-run broker's, so a build
///   without it cannot serve the profile at all),
/// - a socket name that is not one plain file-name component
///   ([`validate_egress_socket`]),
/// - a port that is not 1-65535 (a set value is invalid, not missing),
/// - an unset or relative `$XDG_RUNTIME_DIR`, or a resolved socket
///   path over `SUN_PATH_LIMIT`.
///
/// `Ok(None)` when the profile is not selected (or the backend does not
/// enforce it, [`crate::backends::Backend::network_proxy_only`]).
pub fn resolve_egress(
    network: config::Network,
    backend: &str,
    _dry_run: bool,
    allow_domains: Vec<String>,
    connect_ports: Vec<u16>,
    host_services: Vec<config::HostServiceRow>,
) -> Result<Option<EgressPins>, ()> {
    // Asked of the registry, never matched by name here
    // (backends.rs: every name-matching call site funnels through
    // `find`): both bwrap-built tiers bind the same socket directory
    // and wrap the same relay (bd myconfig-vpi9.1).
    let enforces = backends::find(backend).is_some_and(|row| row.network_proxy_only);
    // The public profile rides the same channel (bd myconfig-fvi):
    // the same registry row (bubblewrap only carries
    // `network_public`), the same pins, the same per-run broker —
    // the lane flag below is the only difference.
    if network.is_public() {
        if !backends::find(backend).is_some_and(|row| row.network_public) {
            return Ok(None);
        }
    } else if network != config::Network::ProxyOnly || !enforces {
        return Ok(None);
    }
    let socket_name = env_opt("MYSBX_EGRESS_SOCKET_NAME");
    let port_raw = env_opt("MYSBX_EGRESS_PORT");
    let relay = env_opt("MYSBX_EGRESS_RELAY");
    let etc_dir = env_opt("MYSBX_EGRESS_ETC");
    let broker_bin = env_opt("MYSBX_EGRESS_BROKER");
    let complain = |message: &str| {
        eprintln!("mysbx: {message}");
        eprintln!(
            "  rebuild mysbx from a host config that runs LiteLLM so the wrapper \
             pins the per-run egress broker and its socket name, or set \
             network = \"shared\"/\"none\" (docs/design/config.md D20)"
        );
        // PR-119 finding 11: a missing BROKER pin is the registry's
        // own class (`allowlist-needs-broker`, "the broker lane needs
        // a pinned broker") when the table keys ride the run, and the
        // generic channel class otherwise — the row was registered but
        // never emitted before.
        let allowlist_rides = !allow_domains.is_empty() || !host_services.is_empty();
        crate::hints::print(if allowlist_rides && broker_bin.is_none() {
            crate::hints::ALLOWLIST_NEEDS_BROKER
        } else {
            crate::hints::EGRESS_CHANNEL_MISSING
        });
        Err(())
    };

    // The broker is REQUIRED (docs/design/egress.md E6 step 3): the
    // static `agent-litellm-forward-unix` unit is gone, so a build
    // without the pin has no channel to serve the profile with — a
    // refusal, never a silent fallback (E5: no broker, no egress).
    if broker_bin.is_none() {
        return complain(
            "network = \"proxy-only\" needs the per-run egress broker \
             (MYSBX_EGRESS_BROKER), but this build pinned none",
        );
    }

    let mut missing = Vec::new();
    if socket_name.is_none() {
        missing.push("MYSBX_EGRESS_SOCKET_NAME");
    }
    if port_raw.is_none() {
        missing.push("MYSBX_EGRESS_PORT");
    }
    if relay.is_none() {
        missing.push("MYSBX_EGRESS_RELAY");
    }
    if etc_dir.is_none() {
        missing.push("MYSBX_EGRESS_ETC");
    }
    if !missing.is_empty() {
        return complain(&format!(
            "network = \"proxy-only\" needs the LiteLLM forwarder's socket channel, \
             but this host pinned no {}",
            missing.join(", ")
        ));
    }
    // Present, so all four are `Some`. Destructure without `unwrap`.
    let (Some(socket), Some(port_raw), Some(relay), Some(etc_dir)) =
        (socket_name, port_raw, relay, etc_dir)
    else {
        return complain("network = \"proxy-only\" is missing an egress pin");
    };

    if let Err(message) = validate_egress_socket("MYSBX_EGRESS_SOCKET_NAME", &socket) {
        return complain(&message);
    }

    // A set-but-invalid port (non-numeric, 0 or out of range) is
    // INVALID, not missing.
    let port: u16 = match port_raw.parse::<u16>() {
        Ok(0) | Err(_) => {
            return complain(&format!(
                "MYSBX_EGRESS_PORT = `{port_raw}` is not a valid port (expected 1-65535); \
                 the wrapper pins the host LiteLLM port here (docs/design/config.md D20)"
            ))
        }
        Ok(port) => port,
    };

    // The run owns its channel in a per-run directory whose root is
    // $XDG_RUNTIME_DIR (docs/design/egress.md E4). Resolving it HERE keeps
    // every refusal in step 4b, ahead of the state dirs, the SSH key and
    // the clone: an unset or relative root, or a path over SUN_LEN, is
    // refused with a dry run still auditing it.
    let broker_dir = match egress_run_dir(std::process::id()) {
        Some(dir) => dir,
        None => {
            return complain(
                "network = \"proxy-only\" needs $XDG_RUNTIME_DIR for the egress \
                 broker's socket directory, and it is unset or relative; the profile \
                 refuses rather than falling back to a world-writable directory \
                 (docs/design/egress.md E4/E5)",
            )
        }
    };
    let socket_path = broker_dir.join(&socket);
    // `sun_path` is BYTES: measure the raw path, not a lossy string.
    let socket_len = {
        use std::os::unix::ffi::OsStrExt;
        socket_path.as_os_str().as_bytes().len()
    };
    if socket_len > detach::SUN_PATH_LIMIT {
        return complain(&format!(
            "the egress socket path `{}` is {socket_len} bytes, but a Unix socket \
             path is limited to {} bytes; shorten $XDG_RUNTIME_DIR \
             (docs/design/egress.md E4)",
            socket_path.display(),
            detach::SUN_PATH_LIMIT
        ));
    }

    Ok(Some(EgressPins {
        socket,
        port,
        relay_bin: relay,
        etc_dir,
        broker_bin: broker_bin.expect("checked above: a run without the broker pin is refused"),
        broker_dir,
        // The CONNECT-lane table, populated only under the E7
        // pairing (the gate above already refused every other
        // keys-under-proxy-only combination): a plain profile run
        // keeps the phase-B degenerate table, so these stay empty
        // and no `--allow-*` flag is emitted.
        allow_domains,
        connect_ports,
        // The fvi lane marker (bd myconfig-fvi): true exactly when
        // the profile is the public one — the upstream gates keep
        // the table empty there, so the two are never both set.
        public: network.is_public(),
        // The host-service rows (bd myconfig-db56): threaded only
        // when the upstream gates admitted the key (proxy-only on a
        // Broker-row backend); the broker argv builder turns each
        // row into a `--host-service` flag and re-validates
        // fail-closed before its socket exists.
        host_services,
    }))
}

/// The first credential-shaped `[env]` name, if any (D28 rule 6b).
fn credential_env_key(env: &std::collections::BTreeMap<String, String>) -> Option<&str> {
    env.keys().map(String::as_str).find(|k| credential_shape(k))
}

/// The hint ID of one merge refusal (PR-119 finding 11): the
/// registry rows that name a MERGE-specific problem — a home-
/// exposing mount path, a sidecar's `[env]` override, a sidecar
/// widening a user-narrowed network, two layers' host-service
/// conflict — were registered but never emitted, because every
/// merge error collapsed to `hint.config-broken`. The exact merge
/// refusals that have their own row get it here; every other merge
/// error (a canonicalize failure, a deny-path outside its mount,
/// an unparseable file) stays the generic `config-broken` class it
/// always was.
pub(crate) fn hint_for_merge_error(e: &merge::Error) -> &'static str {
    match e {
        merge::Error::HomeExposed { .. } => crate::hints::HOME_EXPOSED,
        merge::Error::EnvOverride { .. } => crate::hints::ENV_OVERRIDE,
        merge::Error::NetworkUpgrade { .. } => crate::hints::NETWORK_UPGRADE,
        merge::Error::HostServiceConflict { .. } => crate::hints::HOST_SERVICE_CONFLICT,
        _ => crate::hints::CONFIG_BROKEN,
    }
}

/// The hint ID of one argv-builder refusal (PR-119 finding 11): the
/// builder's `MultiplexerUnavailable` has its own registry row and
/// was never emitted — the call sites collapsed EVERY builder
/// error to `hint.mount-invalid`. The errors that have their own row
/// get it; everything else (a protected dest, a hidden mount, a
/// symlinked dest — the mount-layout family) stays the
/// `mount-invalid` class it always was.
fn hint_for_bwrap_error(e: &bwrap::Error) -> &'static str {
    match e {
        bwrap::Error::MultiplexerUnavailable { .. } => crate::hints::MULTIPLEXER_UNAVAILABLE,
        bwrap::Error::PolicyFileWritable { .. } => crate::hints::POLICY_FILE_WRITABLE,
        bwrap::Error::GitDirNotApproved { .. } | bwrap::Error::GitDirProtected { .. } => {
            crate::hints::GIT_TRUST_INVALID
        }
        _ => crate::hints::MOUNT_INVALID,
    }
}

/// The forwarded env names a `proxy-only` run DROPS (D28 rules 6a/6d):
/// every name beyond [`FORWARDED_ENV_VARS`]. Returned so the report can
/// list them and the placeholder can be set for the credential-shaped
/// ones. Empty under every other network policy.
fn dropped_forward_env(merged: &merge::Merged) -> Vec<String> {
    if merged.network != config::Network::ProxyOnly {
        return Vec::new();
    }
    forwarded_env_vars(merged)
        .into_iter()
        .filter(|n| !FORWARDED_ENV_VARS.contains(&n.as_str()))
        .collect()
}

/// The effective forwarded list for one run, in precedence order:
///
/// 1. the merged `forward-env` of the configuration layers
///    (docs/design/config.md — the host-wide `~/.config/mysbx/config.toml`
///    and the sidecar both declare; their lists concatenate), APPENDED
///    to the built-in default — the layers ADD names (e.g. a model
///    credential, which the default never carries), they never need to
///    restate the default block to keep it;
/// 2. the `MYSBX_FORWARD_ENV` wrapper pin (a space-separated list of
///    names, the same wrapper idiom as `MYSBX_BWRAP`), appended to
///    whichever list step 1 picked — the Nix wrapper's extension
///    point without a rebuild of the host config;
/// 3. the built-in [`FORWARDED_ENV_VARS`] default, always the base of
///    the list — an unwrapped `cargo run` forwards the same
///    terminal/locale + model-credential set a wrapped, unconfigured
///    build does.
///
/// Duplicates drop (first occurrence wins), so a layer that names a
/// variable the default already carries costs nothing. A name
/// forwards only when actually set at launch, so an absent variable
/// costs nothing either.
fn forwarded_env_vars(merged: &merge::Merged) -> Vec<String> {
    let mut names: Vec<String> = FORWARDED_ENV_VARS.iter().map(|&s| s.to_string()).collect();
    let pin = env_opt("MYSBX_FORWARD_ENV").unwrap_or_default();
    for name in merged
        .forward_env
        .iter()
        .map(String::as_str)
        .chain(pin.split_whitespace())
    {
        if !names.iter().any(|n| n == name) {
            names.push(name.to_string());
        }
    }
    names
}

/// The dotenv/credential-shaped file-name shapes the deny-scan walk
/// reports (config.md D37): curated from omac's deny-scan list. A name
/// matches when its basename equals one of the exact names, starts
/// with `.env` (the `.env`, `.envrc`, `.env.local` family — the
/// prefix subsumes `.envrc`, which is why it is not listed), or a
/// `.pem`/`.key`/`.p12`/`.pfx` extension.
pub const DENY_SCAN_NAMES: &[&str] = &[
    ".netrc",
    ".npmrc",
    ".pgpass",
    ".pypirc",
    "credentials.toml",
    "id_rsa",
    "id_ed25519",
];

/// Whether one file name is deny-scan-shaped (config.md D37): a
/// basename matching [`DENY_SCAN_NAMES`] exactly, any `.env*`, or a
/// `.pem`/`.key`/`.p12`/`.pfx` extension. Path-based only — the walk
/// never reads content (the record's non-goal).
fn deny_scan_shaped(file_name: &str) -> bool {
    if DENY_SCAN_NAMES.contains(&file_name) {
        return true;
    }
    if file_name.starts_with(".env") {
        return true;
    }
    let lower = file_name.to_ascii_lowercase();
    [".pem", ".key", ".p12", ".pfx"]
        .iter()
        .any(|ext| lower.ends_with(ext))
}

/// The deny-scan walk (config.md D37): ONE host-side walk of the run's
/// ro mount sources and the workspace root at launch, collecting the
/// dotenv/credential-shaped files the configuration did not already
/// mask. Report-only — the findings reach the `--verbose` report as
/// `warning:` lines, never a refusal and never a mask. Runs on EVERY
/// backend (the walk is host-side, before the backend starts). A
/// symlink in the walked trees is not followed for the walk itself —
/// the sources are canonicalized already, and following one could
/// leave the granted tree entirely; the mask binds stay the
/// enforcement, the walk is only the report.
pub fn deny_scan_walk(merged: &merge::Merged, repo_root: &std::path::Path) -> Vec<String> {
    let mut findings: Vec<String> = Vec::new();
    let mut sources: Vec<std::path::PathBuf> = merged
        .mounts
        .iter()
        .filter(|m| m.mode == crate::config::Mode::Ro)
        .map(|m| std::path::PathBuf::from(&m.path))
        .collect();
    sources.push(repo_root.to_path_buf());
    let push_finding =
        |src: &std::path::Path, entry_rel: &std::path::Path, findings: &mut Vec<String>| {
            let rel = entry_rel.to_string_lossy().into_owned();
            // Already-masked paths in the WORKSPACE are the policy doing
            // its job — the walk reports the gaps, not the coverage. The
            // comparison is PATH-BASED, like mask-wins-over-protect (D37):
            // a masked DIRECTORY covers every credential-shaped file
            // inside it, not just its own entry (`Merged::masked_covers`,
            // the one shared idiom). (A mount source has no masked paths
            // by construction: `masked` names workspace paths only.)
            if src == repo_root && merged.masked_covers(&rel) {
                return;
            }
            findings.push(format!(
                "{} holds a dotenv/credential-shaped file the configuration does not mask: {}",
                src.display(),
                rel
            ));
        };
    for src in &sources {
        let walker = walkdir_shallow(src, 2);
        for entry_rel in walker {
            let name = entry_rel
                .file_name()
                .map(|n| n.to_string_lossy().into_owned())
                .unwrap_or_default();
            if deny_scan_shaped(&name) {
                push_finding(src, &entry_rel, &mut findings);
            }
        }
    }
    findings
}

/// A dependency-free SHALLOW directory walk: the direct entries of
/// `root` and of every subdirectory up to `depth` levels, relative
/// paths, no symlink following, unreadable directories silently
/// skipped (the deny-scan is a report, not an audit). The crate has
/// no dependencies by design (D11), so no `walkdir`.
fn walkdir_shallow(root: &std::path::Path, depth: usize) -> Vec<std::path::PathBuf> {
    let mut out = Vec::new();
    let mut queue: Vec<(std::path::PathBuf, usize)> = vec![(root.to_path_buf(), 0)];
    while let Some((dir, level)) = queue.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            let rel = path
                .strip_prefix(root)
                .map(|p| p.to_path_buf())
                .unwrap_or_else(|_| path.clone());
            let Ok(md) = std::fs::symlink_metadata(&path) else {
                continue;
            };
            if md.is_dir() {
                out.push(rel.clone());
                if level + 1 < depth {
                    queue.push((path, level + 1));
                }
            } else if md.is_file() {
                out.push(rel);
            }
        }
    }
    out
}

/// The forwarded host environment (docs/plan.md, "Environment"): exactly
/// [`forwarded_env_vars`], each only when actually set. This is the one
/// place that reads the real process environment; the argv builder stays
/// pure and receives the values as a parameter.
fn collect_host_env(merged: &merge::Merged) -> bwrap::HostEnv {
    // Under `network = "proxy-only"` the forwarded environment is
    // narrowed to [`FORWARDED_ENV_VARS`] (D28 rule 6a): every other
    // forward-env name is DROPPED, whether a layer declared it or
    // `MYSBX_FORWARD_ENV` did. A dropped name whose parts match the
    // credential shape (rule 6d) gets the fixed placeholder
    // [`PROXY_ONLY_PLACEHOLDER`]; a base-URL name is dropped bare (the
    // agents keep their baked 127.0.0.1 URLs). The list of dropped
    // names lives in the report.
    let dropped: Vec<String> = dropped_forward_env(merged);
    let mut env = bwrap::HostEnv::new();
    for name in forwarded_env_vars(merged) {
        // The detached-run marker (docs/design/detach.md B8) is never
        // forwarded into the sandbox — a `forward-env` entry naming
        // it must not smuggle the inner's own marker past the
        // `--clearenv`/`--setenv` discipline. The value alone is
        // inert without a mount, but the marker is host-side
        // plumbing, not payload configuration.
        if name == "MYSBX_DETACHED" {
            continue;
        }
        if dropped.iter().any(|d| d == &name) {
            // Rule 6d: the credential-shaped droppees get the fixed
            // placeholder so an agent that insists on a key still runs
            // (the local LiteLLM is keyless). Base-URL names stay out.
            if credential_shape(&name) {
                env.insert(name, PROXY_ONLY_PLACEHOLDER.to_owned());
            }
            continue;
        }
        if let Ok(value) = std::env::var(&name) {
            env.insert(name, value);
        }
    }
    env
}

/// The fixed placeholder a `proxy-only` run sets for a dropped,
/// credential-shaped forwarded name (docs/design/config.md D28 rule
/// 6d). The local LiteLLM proxy is keyless, so the value is inert.
pub const PROXY_ONLY_PLACEHOLDER: &str = "mysbx-proxy-only";

/// `std::env::var` with the empty-means-unset rule, for pins that have
/// no fallback at all: `MYSBX_NIX_CONF` unset means "bind no nix
/// configuration", never "bind the host's" (review-2 item 3).
/// The pins both podman backends read, named `MYSBX_PODMAN_<suffix>`.
/// They were `MYSBX_GVISOR_<suffix>`; a set old name is refused, so a
/// limit or image pin is never silently dropped.
pub const RENAMED_PODMAN_PINS: &[&str] = &[
    "TARBALL",
    "IMAGE",
    "IMAGE_ID",
    "MEMORY",
    "CPUS",
    "PIDS_LIMIT",
    "ENV",
    "PASTA_SPEC",
    "SHELL",
    "TOOLS_PATH",
    "WAYPIPE",
];

/// Prints one line per set old `MYSBX_GVISOR_*` pin name (with the
/// `prefix` of the caller) and returns whether any was set.
pub(crate) fn refuse_renamed_podman_pins(prefix: &str) -> bool {
    let mut found = false;
    for suffix in RENAMED_PODMAN_PINS {
        let old = format!("MYSBX_GVISOR_{suffix}");
        if std::env::var_os(&old).is_some() {
            eprintln!("{prefix}: {old} was renamed to MYSBX_PODMAN_{suffix}");
            found = true;
        }
    }
    found
}

fn env_opt(name: &str) -> Option<String> {
    std::env::var(name).ok().filter(|v| !v.is_empty())
}

/// The agent names THIS build pins (`MYSBX_AGENT_NAMES`, bd
/// myconfig-fv4h): the kinds the Nix registry
/// (`myconfig.ai.dev.mysbx.agents.<kind>`) carried into the wrapper —
/// a whitespace-separated list, sorted by the wrapper so a rebuild
/// does not churn the derivation. Empty when the build pinned none:
/// every `--<kind>` shorthand is then just an unknown flag, and a
/// resolved `default-agent` is a refused run (no agent installed).
fn pinned_agent_names() -> Vec<String> {
    std::env::var("MYSBX_AGENT_NAMES")
        .unwrap_or_default()
        .split_whitespace()
        .map(str::to_owned)
        .collect()
}

/// Resolve an agent KIND against the wrapper's pins (bd
/// myconfig-fv4h): the kind must be a name of `MYSBX_AGENT_NAMES`
/// AND carry an entry in the `MYSBX_AGENTS_FILE` registry
/// (`[<kind>] command = "…"`, `args = […]`, generated from
/// `myconfig.ai.dev.mysbx.agents.<kind>` via `pkgs.formats.toml`).
/// `Err` is the refusal message of a `70` exit — the kind was
/// spelled by a flag or a layer, and the agent it names is not part
/// of this build: never a fallback to a shell, for the same reason a
/// missing multiplexer pin is a refused run.
fn resolve_agent(kind: &str) -> Result<bwrap::Agent, String> {
    let names = pinned_agent_names();
    if names.is_empty() {
        return Err(format!(
            "the agent `{kind}` is not installed: this build pinned no agent \
             (MYSBX_AGENT_NAMES is unset)"
        ));
    }
    if !names.iter().any(|n| n == kind) {
        return Err(format!(
            "the agent `{kind}` is not installed: this build carries {}",
            names
                .iter()
                .map(|n| format!("`{n}`"))
                .collect::<Vec<_>>()
                .join(", ")
        ));
    }
    let file = env_opt("MYSBX_AGENTS_FILE")
        .ok_or_else(|| format!("the agent `{kind}` cannot start: this build pinned no agent registry (MYSBX_AGENTS_FILE is unset)"))?;
    let text = std::fs::read_to_string(&file).map_err(|e| {
        format!("the agent `{kind}` cannot start: cannot read the registry {file}: {e}")
    })?;
    let root = crate::toml::parse(&text).map_err(|e| {
        format!("the agent `{kind}` cannot start: the registry {file} is not valid TOML: {e}")
    })?;
    let entry = root.get(kind).and_then(|v| v.as_table()).ok_or_else(|| {
        format!("the agent `{kind}` cannot start: the registry {file} has no `[{kind}]` table")
    })?;
    let command = entry
        .get("command")
        .and_then(|v| v.as_str())
        .ok_or_else(|| {
            format!("the agent `{kind}` cannot start: `[{kind}]` has no `command` string")
        })?
        .to_owned();
    let args = match entry.get("args") {
        Some(value) => value
            .as_array()
            .ok_or_else(|| {
                format!("the agent `{kind}` cannot start: `[{kind}]` args must be an array")
            })?
            .iter()
            .map(|v| {
                v.as_str().map(str::to_owned).ok_or_else(|| {
                    format!("the agent `{kind}` cannot start: `[{kind}]` args must be strings")
                })
            })
            .collect::<Result<Vec<_>, _>>()?,
        None => Vec::new(),
    };
    Ok(bwrap::Agent {
        kind: kind.to_owned(),
        command,
        args,
    })
}

/// Validate an agent kind spelled on the command line against the
/// pinned names (bd myconfig-fv4h): a `--<kind>` shorthand arm only
/// matches a PINNED name, and `--agent <kind>` accepts any
/// grammar-valid kind at PARSE time but refuses an unpinned one at
/// RESOLUTION time (`70`, like an unknown backend) — the command
/// line is fine, the agent it names is not installed. A kind that
/// fails the TOML grammar is a usage error (`2`) right here: no
/// spelling of the flag can smuggle in a command (config.md D4).
fn parse_agent_kind(value: &str, flag: &str, usage: &str) -> Result<String, i32> {
    if !config::valid_agent_kind(value) {
        eprintln!(
            "mysbx: {flag} must be a lowercase agent kind matching \
             [a-z][a-z0-9_-]{{0,31}}, got `{value}`"
        );
        eprintln!("  an agent kind names one of the pinned agents, never a command");
        eprintln!("{usage}");
        return Err(2);
    }
    Ok(value.to_owned())
}

/// Resolve the backend program to what `Command::new` would exec: a name
/// with a `/` is already a path, a bare name is looked up in `PATH` and
/// the first executable regular file wins. An unresolved name comes back
/// VERBATIM, so the spawn's own error names what the operator typed.
///
/// Resolved before the spawn because a run clears the child's environment
/// (bd myconfig-q8zg): afterwards there is no `PATH` for a bare name like
/// the `bwrap`/`nono` fallbacks to be found in.
fn resolve_program(name: &str) -> String {
    resolve_program_in(name, std::env::var_os("PATH").as_deref())
}

/// The pure half of [`resolve_program`], against an explicit `path`, so
/// the rules are testable without touching the process environment.
fn resolve_program_in(name: &str, path: Option<&std::ffi::OsStr>) -> String {
    if name.contains('/') || name.is_empty() {
        return name.to_owned();
    }
    let Some(path) = path else {
        return name.to_owned();
    };
    for dir in std::env::split_paths(path) {
        // `execvp` would treat an empty element as the cwd; this
        // deliberately does not, so a relative hit can never pick up a
        // file from whatever directory mysbx happens to run in.
        if dir.as_os_str().is_empty() {
            continue;
        }
        let candidate = dir.join(name);
        if is_executable_file(&candidate) {
            return candidate.to_string_lossy().into_owned();
        }
    }
    name.to_owned()
}

/// Whether `path` is an executable regular file — the predicate
/// [`resolve_program_in`] searches with.
fn is_executable_file(path: &std::path::Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    std::fs::metadata(path)
        .map(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
        .unwrap_or(false)
}

/// `std::env::var` with the empty-means-unset rule: an empty value falls
/// back like an absent one (see `sandbox` for why that matters).
fn env_or(name: &str, fallback: &str) -> String {
    match std::env::var(name) {
        Ok(v) if !v.is_empty() => v,
        _ => fallback.to_owned(),
    }
}

/// `mysbx init` — resolve the repository (repo.rs, docs/design/workspace.md)
/// and create its sidecar directory `<repo>.mysbx/` with a default
/// `config.toml`.
fn init(args: &[String]) -> i32 {
    // Review-3 item 5: `--approve-git-dirs` is the recovery for a
    // sidecar config that already exists WITHOUT approvals — one
    // created by `mysbx edit`, written by hand, or `init`ed before the
    // checkout became a linked worktree. Wanting the discovered git
    // metadata approved afterwards used to leave the operator stuck —
    // plain `init` reports `exists` and never touches an existing config,
    // so the only way forward was hand-editing. The flag makes that
    // a deliberate, idempotent one-command action: the same trust
    // decision a fresh explicit `init` would have recorded, taken
    // explicitly after the fact. Only ADDED entries are written —
    // anything already approved (or deliberately removed, but still
    // discovered) keeps its state; removal stays the operator's word.
    let mut approve_git_dirs = false;
    for arg in args {
        if arg == "--approve-git-dirs" {
            approve_git_dirs = true;
        } else {
            eprintln!("mysbx init: unexpected argument: {arg}");
            eprintln!("try `mysbx --help`");
            return 2;
        }
    }
    let repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };
    if let Err(msg) = ensure_sidecar(&repo) {
        return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
    }
    match ensure_sidecar_config(&repo, true) {
        Ok(Outcome::Created) => {}
        Ok(Outcome::Existed) => {
            // The config exists (an earlier `init`, an `edit`, or a
            // hand-written one): plain `init` leaves it alone (D12). The recovery flag
            // adds the discovered-but-unapproved git dirs to it.
            if approve_git_dirs {
                if let Err(msg) = approve_git_dirs_in_existing_config(&repo) {
                    return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
                }
            } else {
                println!("## exists: {}", repo.sidecar.join("config.toml").display());
            }
        }
        Err(msg) => {
            return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
        }
    }
    0
}

/// `mysbx edit` — open the repo's **sidecar** `config.toml` in the
/// editor named by the environment (docs/design/cli.md D12).
///
/// The sidecar config is the one file a person is expected to edit by
/// hand: it is the per-repo policy, it lives outside the repo (D2) and
/// the sandbox cannot write it. The host-wide user config is
/// deliberately NOT what this opens — on myconfig hosts it is a
/// generated symlink into the immutable `/nix/store`, so an editor
/// pointed at it either fails or (worse) replaces the symlink and
/// silently detaches the layer from Home Manager. Editing that layer
/// means editing `myconfig.ai.mysbx.config` and rebuilding.
///
/// The file is created first when missing — the same commented template
/// `mysbx init` writes, without the git-dir approvals (D12/D13): an
/// editor opening a nonexistent path would leave the operator writing a
/// config from memory instead of editing the commented template. `edit`
/// is therefore, next to `init`, the second way to initialize a repo —
/// deliberately: it is an explicit command whose whole purpose is to
/// write that file.
fn edit(args: &[String]) -> i32 {
    if let Some(arg) = args.first() {
        eprintln!("mysbx edit: unexpected argument: {arg}");
        eprintln!("usage: mysbx edit");
        return 2;
    }
    let repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };
    // Resolve the editor BEFORE creating anything: a run that cannot
    // edit must not leave a sidecar behind as its only effect.
    let editor = match editor_command() {
        Ok(e) => e,
        Err(msg) => {
            return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
        }
    };
    if let Err(msg) = ensure_sidecar(&repo) {
        return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
    }
    // `false`: editing approves nothing — the git-dir approval stays
    // the explicit `mysbx init` (config.md D13).
    // The operator can of course write approvals in the editor that is
    // about to open, which is the point.
    if let Err(msg) = ensure_sidecar_config(&repo, false) {
        return crate::hints::refuse(msg, crate::hints::CONFIG_BROKEN);
    }
    let config = repo.sidecar.join("config.toml");
    let (bin, editor_args) = editor.split_first().expect("non-empty, see editor_command");
    let mut cmd = std::process::Command::new(bin);
    cmd.args(editor_args).arg(&config);
    // `exec` like the sandbox path: the editor replaces this process, so
    // it owns the terminal and its exit code propagates unchanged (D8).
    use std::os::unix::process::CommandExt;
    let e = cmd.exec();
    crate::hints::refuse(
        format_args!("cannot exec {bin}: {e}"),
        crate::hints::INFRASTRUCTURE,
    )
}

/// The editor to run, as a command vector: `$EDITOR` when set,
/// otherwise `$VISUAL` (docs/design/cli.md D12).
///
/// Two deliberate limits:
///
/// - **No built-in default.** Guessing `vi` would open an editor the
///   operator did not choose, on a policy file, with no hint that the
///   variable is unset. Unset is a runtime failure naming both
///   variables instead.
/// - **Whitespace splitting, not shell evaluation.** `EDITOR="code
///   --wait"` and `EDITOR="nvim -u NONE"` are the common shapes and
///   they work; quoting and shell metacharacters do not, because
///   running the value through a shell would make `$EDITOR` a code
///   execution surface of every `mysbx edit` (config.md D4 refuses that
///   for configuration; the same argument holds here). A value whose
///   argument list cannot be written this way can always be a wrapper
///   script.
fn editor_command() -> Result<Vec<String>, String> {
    let value = env_opt("EDITOR")
        .or_else(|| env_opt("VISUAL"))
        .ok_or_else(|| {
            "no editor configured \u{2014} set $EDITOR (or $VISUAL) to the editor \
             `mysbx edit` should run"
                .to_string()
        })?;
    let argv: Vec<String> = value.split_whitespace().map(str::to_owned).collect();
    if argv.is_empty() {
        // Whitespace only: set, but naming no program.
        return Err(format!(
            "the configured editor is blank ({value:?}) \u{2014} set $EDITOR (or \
             $VISUAL) to the editor `mysbx edit` should run"
        ));
    }
    Ok(argv)
}

/// The sidecar config of `repo`, or the error that tells the operator to
/// create it (docs/design/cli.md D13).
///
/// This is the single load-or-fail gate of the bare form and of `run`:
/// initialization is explicit, so a run never writes to the host
/// filesystem on its own. Naming the missing path is the point of the
/// message — the sidecar lives *outside* the repo (config.md D2), so a
/// user who has not seen it before cannot guess where it would be.
///
/// The *config file* is what is required, not merely the directory: it
/// is what `mysbx init` writes, what the merge reads and what the
/// operator edits. A bare `<repo>.mysbx/` directory (a leftover
/// `state/` tree, say) would otherwise silently run with an empty
/// policy layer.
fn require_initialized_sidecar(repo: &repo::Repo) -> Result<(), String> {
    let config = repo.sidecar.join("config.toml");
    if config.exists() {
        return Ok(());
    }
    Err(format!(
        "this repository has no sandbox yet: {} does not exist \
         \u{2014} run `mysbx init` in {} to create it",
        config.display(),
        repo.root.display()
    ))
}

/// Create the sidecar directory if it is missing and report it (idempotent:
/// docs/design/config.md D12). Shared by `init` and `edit` — the only two
/// commands that create anything (cli.md D13).
fn ensure_sidecar(repo: &repo::Repo) -> Result<(), String> {
    if repo.sidecar.is_dir() {
        return Ok(());
    }
    std::fs::create_dir_all(&repo.sidecar)
        .map_err(|e| format!("cannot create {}: {e}", repo.sidecar.display()))?;
    println!("## created: {}/", repo.sidecar.display());
    Ok(())
}

/// `mysbx ssh-pubkey` (docs/design/config.md D22): print the public
/// half of the sandbox's own keypair — the value the operator pastes
/// into a GitHub deploy-key form or a gitolite keydir entry. Host-side,
/// no sandbox is started; the repo is the one the cwd resolves to
/// (cli.md D1).
///
/// The verb enforces the same lifecycle a run does: an existing pair
/// is left untouched, a missing or incomplete one is generated/
/// re-derived — so the verb alone can bootstrap a repo's key without
/// a first sandbox run. `--dry-run` prints what would be created/left
/// untouched, generating nothing.
///
/// The merged layers here consume the in-repo `.mysbx/config.toml`
/// layer READ-ONLY — no acceptance gate, no record write (the
/// `load_layers_read_only` precedent): an unaccepted or changed
/// in-repo config still decides the ssh answer here, while a run would
/// re-ask or refuse it first — so the key this verb reports can
/// diverge from the one a run would use until the config is accepted.
///
/// Exit codes (cli.md D8): `2` for a wrong command line, `70` for a
/// repo that cannot be resolved, a missing sidecar config (D13) or a
/// broken configuration file.
fn ssh_pubkey(args: &[String], dry_run: bool) -> i32 {
    const USAGE: &str = "usage: mysbx ssh-pubkey";
    if let Some(arg) = args.first() {
        eprintln!("mysbx ssh-pubkey: unexpected argument: {arg}");
        eprintln!("{USAGE}");
        return 2;
    }
    let repo = match repo::resolve_cwd() {
        Ok(r) => r,
        Err(e) => {
            return crate::hints::refuse(e, crate::hints::REPO_UNUSABLE);
        }
    };
    if let Err(msg) = require_initialized_sidecar(&repo) {
        return crate::hints::refuse(msg, crate::hints::INIT_REQUIRED);
    }
    // The merged layers decide whether the key is on (D22); the load
    // also validates every layer, like every run path.
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let merged =
        match merge::load_layers_read_only(std::path::Path::new(&home), xdg.as_deref(), &repo)
            .and_then(|l| merge::merge_layers(l.layers(), std::path::Path::new(&home)))
        {
            Ok(m) => m,
            Err(e) => {
                return crate::hints::refuse(e, crate::hints::CONFIG_BROKEN);
            }
        };
    let dir = merged.ssh_store_dir(&repo.sidecar);
    let public = dir.join("id_ed25519.pub");
    let private = dir.join("id_ed25519");
    let pair_exists = private.is_file() && public.is_file();
    if dry_run {
        if pair_exists {
            println!("## present: {} (left untouched)", public.display());
        } else {
            println!(
                "## would create: {}/ (ed25519, no passphrase)",
                dir.display()
            );
        }
        return 0;
    }
    if !pair_exists {
        let keygen = env_or("MYSBX_SSH_KEYGEN", "ssh-keygen");
        if let Err(msg) = ensure_ssh_key(&repo, &repo.sidecar.join("state"), &keygen) {
            return crate::hints::refuse(msg, crate::hints::INFRASTRUCTURE);
        }
    }
    match std::fs::read_to_string(&public) {
        Ok(key) => {
            // The result itself: unprefixed, one line, exactly the
            // value to paste — the `## ` report lines around it are
            // context, not content (cli.md D9).
            println!("{}", key.trim_end());
            println!(
                "## private key stays in {} — it never leaves the sidecar/sandbox",
                dir.display()
            );
            0
        }
        Err(e) => {
            eprintln!("mysbx: cannot read {}: {e}", public.display());
            crate::hints::print(crate::hints::INFRASTRUCTURE);
            EXIT_INFRASTRUCTURE
        }
    }
}

/// Create the `<sidecar>/state/<entry>` backing directory of every
/// merged `state-dirs` entry (docs/design/config.md D15), idempotently,
/// and report each creation like `ensure_sidecar` does. The argv builder
/// binds them rw at `/mysbx-home/<entry>`; bubblewrap needs an existing
/// source, and the writes the payload makes there are exactly the state
/// that survives the sandbox.
///
/// The entry SPELLING is already unambiguous (the parser rejects
/// absolute, `~/`, `.`/`..` and empty components), but the spelling is
/// only half of the path: the state tree is the one part of the sidecar
/// the payload can write, so a symlink planted there would make a plain
/// `create_dir_all` follow it OUT of the sidecar and bind whatever it
/// points at rw into the sandbox home — a host-home path could re-enter
/// the sandbox that way, which is exactly what D14 forbids. Every level
/// is therefore created and verified one component at a time with
/// [`ensure_plain_dir`]: no component of a backing path may be a
/// symlink, so the source of a state bind is always a real directory
/// below `<sidecar>/state/` (D15, "Trust").
fn ensure_state_dirs(repo: &repo::Repo, state_dirs: &[String]) -> Result<(), String> {
    if state_dirs.is_empty() {
        return Ok(());
    }
    let root = repo.sidecar.join("state");
    ensure_plain_dir(&root)?;
    for entry in state_dirs {
        let mut dir = root.clone();
        let mut created = false;
        // Component by component: each level's parent has been checked
        // before the child is touched, so nothing is ever created
        // through a symlink.
        for component in entry.split('/') {
            dir.push(component);
            created |= ensure_plain_dir(&dir)?;
        }
        if created {
            println!("## created: {}/", dir.display());
        }
    }
    Ok(())
}

/// The sandbox's own SSH keypair (docs/design/config.md D22): what
/// [`ensure_ssh_key`] left behind after a run — `Created` when this
/// run generated (or re-derived) the pair, `Present` when a complete
/// pair was already there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SshKeyOutcome {
    Created,
    Present,
}

/// Ensure the per-repo sandbox SSH keypair exists under
/// `<sidecar>/state/.ssh/{id_ed25519,id_ed25519.pub}`
/// (docs/design/config.md D22) and is usable, then report it:
///
/// - **create-if-missing**: a first run generates a fresh ed25519 pair
///   with `ssh-keygen` (no passphrase, private key `0600`).
/// - **recreate-if-deleted-or-invalid**: a run must END with a usable
///   pair, so a missing private key (or a pub file whose private half
///   is gone) is regenerated. An EXISTING VALID pair is never
///   overwritten — an operator-provided key keeps its place, and
///   `ssh-keygen` itself refuses to clobber a private key (its stdin
///   is null here, so the overwrite prompt fails the spawn, defense
///   in depth against a race between the check and the generation).
/// - a private key whose `.pub` is missing gets the pub half
///   RE-DERIVED (`ssh-keygen -y`), leaving the private key untouched;
///   an unreadable/corrupt private key is regenerated as a pair.
///
/// Generation happens HOST-SIDE, before the backend starts: the key
/// then rides the ordinary state-dirs bind (`<sidecar>/state/.ssh` at
/// `/mysbx-home/.ssh`, D15/D22), and no in-sandbox first-run step is
/// needed. `ssh-keygen` comes from the run's own environment — the
/// Nix wrapper pins `MYSBX_SSH_KEYGEN` from its closure, the crate's
/// fallback is a plain PATH lookup — and never from the host home.
/// The backing directory is created symlink-free like every state
/// entry ([`ensure_plain_dir`]): a symlink planted in the state tree
/// must not redirect the keypair out of the sidecar.
///
/// On creation the PUBLIC key is printed (one `## `-prefixed line):
/// the operator registers it as a GitHub deploy key / a gitolite
/// keydir entry. The private key never leaves the sidecar/sandbox.
fn ensure_ssh_key(
    repo: &repo::Repo,
    sidecar_state_root: &std::path::Path,
    keygen: &str,
) -> Result<SshKeyOutcome, String> {
    use std::os::unix::fs::PermissionsExt;

    // The state root first (D15): the keypair's `.ssh` needs its
    // `<sidecar>/state` parent, and
    // `ensure_plain_dir` creates one level at a time on purpose —
    // nothing may ever be created through an unverified parent.
    ensure_plain_dir(sidecar_state_root)?;
    let dir = sidecar_state_root.join(".ssh");
    ensure_plain_dir(&dir)?;
    // `~/.ssh` semantics: the payload owns the directory, but 0700 is
    // what ssh itself insists on for the private key's parent chain —
    // it refuses a key in a group/other-readable dir on strict hosts.
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o700))
        .map_err(|e| format!("cannot chmod {}: {e}", dir.display()))?;
    let private = dir.join("id_ed25519");
    let public = dir.join("id_ed25519.pub");

    let plain_file = |path: &std::path::Path| match std::fs::symlink_metadata(path) {
        Ok(md) if md.file_type().is_symlink() => Err(format!(
            "ssh key file {} is a symlink — the state tree is writable by the sandbox, \
                 so a symlink there would redirect the keypair out of the sidecar \
                 (docs/design/config.md D15/D22); remove it and run again",
            path.display()
        )),
        Ok(md) if md.is_file() => Ok(true),
        Ok(_) => Err(format!(
            "ssh key path {} exists and is not a regular file (docs/design/config.md D22)",
            path.display()
        )),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(false),
        Err(e) => Err(format!("cannot inspect {}: {e}", path.display())),
    };

    let private_present = plain_file(&private)?;
    let public_present = plain_file(&public)?;

    if private_present && public_present {
        // A complete pair: left untouched, whatever created it
        // (D22: never overwrite a valid operator-provided key).
        return Ok(SshKeyOutcome::Present);
    }
    if private_present {
        // The pub half is missing or was deleted: derive it from the
        // private key, which stays byte-identical. `-y` fails on a
        // corrupt key — then the pair is regenerated below.
        let out = std::process::Command::new(keygen)
            .arg("-y")
            .arg("-f")
            .arg(&private)
            .stderr(std::process::Stdio::null())
            .output()
            .map_err(|e| format!("cannot start ssh-keygen {keygen}: {e}"))?;
        if out.status.success() {
            let key = String::from_utf8_lossy(&out.stdout).trim_end().to_string();
            if key.starts_with("ssh-ed25519 ") {
                std::fs::write(&public, format!("{key}\n"))
                    .map_err(|e| format!("cannot write {}: {e}", public.display()))?;
                std::fs::set_permissions(&public, std::fs::Permissions::from_mode(0o644))
                    .map_err(|e| format!("cannot chmod {}: {e}", public.display()))?;
                println!("## created: {} (re-derived)", public.display());
                return Ok(SshKeyOutcome::Created);
            }
        }
        // A private key `ssh-keygen -y` cannot read is not usable —
        // remove the dead file and fall through to a fresh pair
        // ("a run must end with a usable keypair", D22).
        std::fs::remove_file(&private)
            .map_err(|e| format!("cannot remove the unusable {}: {e}", private.display()))?;
    }

    // A fresh pair. `ssh-keygen` writes `id_ed25519` 0600 by itself;
    // the chmod is defense in depth for a `keygen` that does not.
    // The comment names the repo so the operator can tell deploy
    // keys apart in the registries they paste them into.
    let comment = format!(
        "mysbx {}",
        repo.root
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or("sandbox")
    );
    let out = std::process::Command::new(keygen)
        .arg("-t")
        .arg("ed25519")
        .arg("-N")
        .arg("")
        .arg("-C")
        .arg(&comment)
        .arg("-f")
        .arg(&private)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .output()
        .map_err(|e| format!("cannot start ssh-keygen {keygen}: {e}"))?;
    if !out.status.success() {
        return Err(format!(
            "ssh-keygen failed to create the sandbox keypair in {}: {}",
            dir.display(),
            String::from_utf8_lossy(&out.stderr).trim()
        ));
    }
    std::fs::set_permissions(&private, std::fs::Permissions::from_mode(0o600))
        .map_err(|e| format!("cannot chmod {}: {e}", private.display()))?;
    let _ = std::fs::set_permissions(&public, std::fs::Permissions::from_mode(0o644));
    println!(
        "## created: {}/ (the sandbox's own ssh keypair, ed25519)",
        dir.display()
    );
    if let Ok(key) = std::fs::read_to_string(&public) {
        // The one value the operator needs to paste into a GitHub
        // deploy-key form / a gitolite keydir entry: printed once, on
        // creation, never the private half.
        println!("## ssh public key: {}", key.trim_end());
    }
    Ok(SshKeyOutcome::Created)
}

/// The per-run egress broker directory: `$XDG_RUNTIME_DIR/mysbx-egress/<pid>`
/// (docs/design/egress.md E3/E4). A SIBLING of `$XDG_RUNTIME_DIR/mysbx`,
/// never below it: detach.md B8 refuses a bind source that IS, lies below
/// or contains the detached-run registry, and this directory is a bind
/// source.
fn egress_run_dir(pid: u32) -> Option<std::path::PathBuf> {
    let runtime = std::env::var_os("XDG_RUNTIME_DIR")?;
    egress_run_dir_under(std::path::Path::new(&runtime), pid)
}

/// The pure half of [`egress_run_dir`]: an absolute `runtime` root gives
/// `<runtime>/mysbx-egress/<pid>`, anything else gives `None`. Free so the
/// rule is testable without touching the process environment.
fn egress_run_dir_under(runtime: &std::path::Path, pid: u32) -> Option<std::path::PathBuf> {
    if !runtime.is_absolute() {
        return None;
    }
    Some(runtime.join("mysbx-egress").join(pid.to_string()))
}

/// Create the run's egress directory (mode 0700, symlink-free) and sweep
/// the leftovers of runs that are gone.
///
/// The exec-mode lifecycle leaves the directory behind on purpose — the
/// process that would remove it is replaced by the backend — so the NEXT
/// run sweeps the siblings whose pid is gone. A shell-level `rm` is not
/// attempted on a name we do not own: a pid-named entry of the run user
/// IS ours (the same rule `ensure_waypipe_token_dir` applies).
fn ensure_egress_run_dir(dir: &std::path::Path) -> Result<(), String> {
    let root = dir
        .parent()
        .ok_or_else(|| format!("{} has no parent directory", dir.display()))?;
    // One refusal for both levels, in this channel's own words: a
    // symlink or a plain file where the run directory (or its root) must
    // be is a broken channel, not a state directory (D15's message would
    // name the wrong subsystem).
    for path in [root, dir] {
        match std::fs::symlink_metadata(path) {
            Ok(meta) if meta.file_type().is_symlink() || !meta.is_dir() => {
                return Err(format!(
                    "{} exists and is not a real directory; the egress run directory \
                     is a bind source and must not be redirected \
                     (docs/design/egress.md E3)",
                    path.display()
                ))
            }
            Ok(_) => {}
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                std::fs::create_dir(path)
                    .map_err(|e| format!("cannot create {}: {e}", path.display()))?;
            }
            Err(e) => return Err(format!("cannot inspect {}: {e}", path.display())),
        }
    }
    std::fs::set_permissions(
        dir,
        <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o700),
    )
    .map_err(|e| format!("cannot chmod {} to 0700: {e}", dir.display()))?;
    // The directory is a bind source, so its metadata is part of the
    // fence: a real directory, ours, no group/other bits (E3).
    use std::os::unix::fs::MetadataExt;
    let meta = std::fs::symlink_metadata(dir)
        .map_err(|e| format!("cannot inspect {}: {e}", dir.display()))?;
    if !meta.is_dir() {
        return Err(format!(
            "{} is not a real directory (a symlink or a plain file); the sandbox \
             binds it read-only, so it must not be redirected (docs/design/egress.md E3)",
            dir.display()
        ));
    }
    let euid = unsafe { libc_geteuid() };
    if meta.uid() != euid {
        return Err(format!(
            "{} is owned by uid {}, not by this run (uid {euid}) \
             (docs/design/egress.md E3)",
            dir.display(),
            meta.uid()
        ));
    }
    if meta.mode() & 0o077 != 0 {
        return Err(format!(
            "{} is mode {:04o}, so group or other can reach it; it must be 0700 \
             (docs/design/egress.md E3)",
            dir.display(),
            meta.mode() & 0o7777
        ));
    }
    sweep_pid_dirs(root);
    Ok(())
}

/// Remove the pid-named entries of `root` whose owner is gone — the
/// debris an exec-mode run leaves behind (nothing of the host outlives the
/// exec to clean it). A name that does not parse as a pid is not ours and
/// stays untouched, and this run's own entry is never swept.
///
/// A directory holding a `decisions.jsonl` is removed only after its
/// lines are merged into `root`'s durable `log.jsonl`
/// (docs/design/egress.md E7): the per-run files are that log's
/// write-ahead buffers, so the sweep never destroys an unread decision
/// record. A merge that fails keeps the directory — debris beats a
/// lost log, and a later run retries. Both call sites share this: the
/// XDG run-directory root carries no `decisions.jsonl`, so it sweeps
/// exactly as before.
fn sweep_pid_dirs(root: &std::path::Path) {
    let Ok(entries) = std::fs::read_dir(root) else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name().to_string_lossy().into_owned();
        let Ok(stale_pid) = name.parse::<u32>() else {
            continue;
        };
        if stale_pid != std::process::id() && pid_gone(stale_pid) {
            let dir = entry.path();
            let run_log = dir.join("decisions.jsonl");
            if !run_log.exists() {
                let _ = std::fs::remove_dir_all(&dir);
                continue;
            }
            match consolidate_egress_log(root, &run_log) {
                Ok(()) => {
                    let _ = std::fs::remove_dir_all(&dir);
                }
                Err(e) => eprintln!("mysbx: {e}"),
            }
        }
    }
}

/// Merge one per-run `decisions.jsonl` into `root`'s durable `log.jsonl`
/// (docs/design/egress.md E7). Byte-exact full-line append with dedupe:
/// a line already in `log.jsonl` is never re-appended (every line carries
/// its run's pid, E4, so cross-run collisions cannot hide a dupe), no
/// line is sorted, filtered or rewritten — the merge copies bytes, in
/// file order, appended at the end. `log.jsonl` is created 0600, the
/// [`DecisionLog`] precedent (it names peers and runs). Best-effort in
/// the sweep's own shape: an unreadable per-run file is an error the
/// caller prints and keeps the directory for, never a failed run.
fn consolidate_egress_log(root: &std::path::Path, run_log: &std::path::Path) -> Result<(), String> {
    let durable = root.join("log.jsonl");
    // `log.jsonl` is never-pruned (E7), so the dedupe set grows with
    // it — the membership check must stay O(1) per line, not a scan
    // over the whole history per fresh line. It lives in the same
    // `egress/` root but is a plain file, so the sweep's pid-name
    // parse never touches it; the merge reads per-run files only —
    // it is never its own input.
    let existing_text = match std::fs::read_to_string(&durable) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => String::new(),
        Err(e) => return Err(format!("cannot read {}: {e}", durable.display())),
    };
    let existing: std::collections::HashSet<&str> = existing_text.lines().collect();
    let fresh = std::fs::read_to_string(run_log)
        .map_err(|e| format!("cannot read {}: {e}", run_log.display()))?;
    let mut new_lines: Vec<&str> = Vec::new();
    for line in fresh.lines() {
        // Dedupe against `log.jsonl` only (a partial merge retried):
        // this file's own bytes are copied verbatim, duplicates
        // included — the merge never interprets content (E7).
        if !existing.contains(line) {
            new_lines.push(line);
        }
    }
    if new_lines.is_empty() {
        return Ok(());
    }
    {
        use std::io::Write;
        use std::os::unix::fs::OpenOptionsExt;
        let mut out = std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .mode(0o600)
            .open(&durable)
            .map_err(|e| format!("cannot open {}: {e}", durable.display()))?;
        // One write per merge, with a guard byte first when a crash
        // left `log.jsonl` without its trailing newline: appending
        // straight onto an unterminated line would glue two records
        // into one the reader can never split again. The partial
        // line's bytes stay untouched — the merge does not repair,
        // it only stops corrupting (E7).
        let mut batch = Vec::new();
        if !existing_text.ends_with('\n') && !existing_text.is_empty() {
            batch.push(b'\n');
        }
        for line in new_lines {
            batch.extend_from_slice(line.as_bytes());
            batch.push(b'\n');
        }
        out.write_all(&batch)
            .and_then(|()| out.flush())
            .map_err(|e| format!("cannot append to {}: {e}", durable.display()))?;
    }
    Ok(())
}

/// The recursive socket audit of the podman-gvisor proxy-only lift
/// (bd myconfig-eov2 — n8kv.2 C5): walk each source tree and return
/// the FIRST Unix socket found, `None` when none is.
/// No-symlink-follow, one depth-first pass over `read_dir`:
/// a socket behind an ABSOLUTE symlink is not reachable through the
/// bind (gvisor's sandbox VFS resolves absolute targets against the
/// CONTAINER root, never the host — only the bound pathnodes are
/// gofer-backed), and a RELATIVE symlink's socket target lies inside
/// the same tree and is found by the walk itself. Directory symlink
/// cycles therefore cannot loop the walk either.
/// Walks the WHOLE tree (a checkout can be large — the price of the
/// gate; a socket can hide at any depth because the gofer reaches
/// by pathname, not by top level).
fn find_unix_socket(sources: &[std::path::PathBuf]) -> Option<std::path::PathBuf> {
    for source in sources {
        if let Some(hit) = find_unix_socket_under(source) {
            return Some(hit);
        }
    }
    None
}
/// The recursive half of [`find_unix_socket`]: `None`-terminated DFS,
/// checking each entry's file type once (a socket never hides behind a
/// further directory).
fn find_unix_socket_under(dir: &std::path::Path) -> Option<std::path::PathBuf> {
    use std::os::unix::fs::FileTypeExt;
    let Ok(entries) = std::fs::read_dir(dir) else {
        return None;
    };
    for entry in entries.flatten() {
        let Ok(file_type) = entry.file_type() else {
            continue;
        };
        if file_type.is_symlink() {
            // A symlinked DIRECTORY is not descended: its target is
            // either outside the tree (absolute — unreachable through
            // the bind, see the walk's doc) or inside it (found by the
            // walk from the real path). A symlinked SOCKET target
            // resolves within the tree the same way.
            continue;
        }
        if file_type.is_socket() {
            return Some(entry.path());
        }
        if file_type.is_dir() {
            if let Some(hit) = find_unix_socket_under(&entry.path()) {
                return Some(hit);
            }
        }
    }
    None
}

/// Start the per-run egress broker (docs/design/egress.md E1/E2): create
/// the run directory, spawn `mysbx-egress-broker` on the run's socket with
/// the decision log in the sidecar, and wait for the socket to appear —
/// the backend must not start before the channel is up (E5: no broker, no
/// egress).
///
/// The broker is pinned to its parent with `prctl(PR_SET_PDEATHSIG,
/// SIGKILL)` through [`die_with_parent`], so an exec-mode run needs no
/// cleanup at all: when the backend exits, the kernel kills the broker and
/// the next run's sweep removes the directory. A waited run kills it
/// explicitly in [`cleanup_per_run_state`], like the waypipe client.
/// The broker's argv, as a pure function of the pins (docs/design/
/// egress-connect.md E8, bd myconfig-ew9s): the same list the real
/// spawn builds in [`start_egress_broker`] and a `--dry-run` prints
/// — the table is part of what an operator audits, so the audit
/// cannot diverge from the spawn. `upstream` is pre-formatted so the
/// dry run passes the same `127.0.0.1:<port>` string without
/// duplicating the format here twice.
fn broker_argv(
    broker_bin: &str,
    socket: &str,
    upstream: &str,
    log: &str,
    pinned: &EgressPins,
) -> Vec<String> {
    let mut argv = vec![
        broker_bin.to_owned(),
        "--listen".into(),
        socket.into(),
        "--upstream".into(),
        upstream.into(),
        "--decision-log".into(),
        log.into(),
    ];
    // The CONNECT-lane table (docs/design/egress-connect.md E7, bd
    // myconfig-ew9s): one `--allow-domain` row per merged entry,
    // `--allow-connect-port` per port. A plain profile run carries no
    // table and no flags — its CONNECT lane refuses everything, the
    // model lane is the phase-B transport. The broker re-validates
    // the table fail-closed (exit 70) before its socket exists, so a
    // bad entry here can never reach a payload.
    for domain in &pinned.allow_domains {
        argv.push("--allow-domain".into());
        argv.push(domain.clone());
    }
    for port in &pinned.connect_ports {
        argv.push("--allow-connect-port".into());
        argv.push(port.to_string());
    }
    // The fvi public lane (bd myconfig-fvi): `--public` instead of a
    // table — every target admitted, the hard-deny set the rule. The
    // upstream gates keep the table empty under the public profile,
    // so the two never mix (and the broker's parse refuses a mixed
    // argv as defense in depth).
    if pinned.public {
        argv.push("--public".into());
    }
    // The host-service rows (bd myconfig-db56, docs/design/
    // egress-host-services.md E15): one `--host-service
    // <name>=127.0.0.1:<port>` flag per row. The rows ride every
    // broker-backed lane — they are forwards, not grants — and the
    // dry-run argv block below prints them the same way, so an
    // operator audits the exact forwards a run would start.
    for row in &pinned.host_services {
        argv.push("--host-service".into());
        argv.push(format!("{}=127.0.0.1:{}", row.name, row.port));
    }
    argv
}

fn start_egress_broker(
    pinned: &EgressPins,
    dir: &std::path::Path,
    repo: &repo::Repo,
    child_out: &mut Option<std::process::Child>,
) -> Result<(), String> {
    let pid = std::process::id();
    ensure_egress_run_dir(dir)?;
    let socket = dir.join(&pinned.socket);
    let socket_str = socket
        .to_str()
        .ok_or_else(|| format!("the socket path {} is not valid UTF-8", socket.display()))?;
    // The decision log lives in the sidecar, NOT the run directory: the
    // sandbox binds the run directory read-only, so the payload would read
    // it (docs/design/egress.md E4).
    let log_root = repo.sidecar.join("egress");
    let log_dir = log_root.join(pid.to_string());
    ensure_plain_dir(&log_root)?;
    ensure_plain_dir(&log_dir)?;
    std::fs::set_permissions(
        &log_dir,
        <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o700),
    )
    .map_err(|e| format!("cannot chmod {} to 0700: {e}", log_dir.display()))?;
    // The log outlives its run for `mysbx diagnose egress` to read: the
    // sweep first merges every gone pid's lines into the durable
    // `egress/log.jsonl` (E7) and only then removes the directories
    // (the waypipe token-directory rule, config.md D18).
    sweep_pid_dirs(&log_root);
    let log_path = log_dir.join("decisions.jsonl");
    let log_str = log_path
        .to_str()
        .ok_or_else(|| format!("the log path {} is not valid UTF-8", log_path.display()))?;

    let broker_bin = pinned.broker_bin.clone();
    let argv = broker_argv(
        &broker_bin,
        socket_str,
        &format!("127.0.0.1:{}", pinned.port),
        log_str,
        pinned,
    );
    // `broker_argv` returns the PROGRAM as element 0 (the dry-run audit
    // prints it, argv[0]-first like the backend argv block); the spawn
    // must skip it — `Command::new` already names the program, and
    // passing it again made the broker die on its own path as an
    // unknown argument (review finding 2 on 53a6c680b3: EVERY
    // broker-backed real run failed, plain proxy-only included).
    debug_assert_eq!(argv.first().map(String::as_str), Some(broker_bin.as_str()));
    let mut cmd = std::process::Command::new(&broker_bin);
    cmd.args(&argv[1..]);
    cmd.stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null());
    // Die with mysbx's process: in exec mode mysbx IS the backend after the
    // exec, so the kernel kills the broker when the run ends. Captured
    // BEFORE the fork, where it would be the child's own pid.
    use std::os::unix::process::CommandExt;
    let parent_at_fork = std::process::id();
    unsafe {
        cmd.pre_exec(move || die_with_parent(parent_at_fork));
    }
    // Unlink a socket left by an EARLIER run before spawning, the
    // waypipe rule: the directory is named after this pid and this run
    // owns it, so whatever sits there belongs to a run that is gone. The
    // wait below polls for the socket's EXISTENCE, which a leftover would
    // satisfy before the new broker had bound anything — the payload would
    // then start on a channel that had already failed (exec-mode runs
    // leave their directory behind, and a reused pid lands here).
    let _ = std::fs::remove_file(&socket);
    let mut spawned = cmd
        .spawn()
        .map_err(|e| format!("cannot start the egress broker {broker_bin}: {e}"))?;
    let outcome = wait_for_egress_socket(&socket, &mut spawned, std::time::Duration::from_secs(5));
    if outcome.is_err() {
        let _ = spawned.kill();
        let _ = spawned.wait();
        let _ = std::fs::remove_dir_all(&dir);
    }
    outcome.map(|()| {
        *child_out = Some(spawned);
    })
}

/// Wait (polling at 50ms) for the broker's socket, bounded by `budget`,
/// while watching the child: a broker that exits before binding ends the
/// wait immediately. The socket-poll half of [`start_egress_broker`], free
/// so the unit tests can drive it with a fake child.
fn wait_for_egress_socket(
    socket: &std::path::Path,
    child: &mut std::process::Child,
    budget: std::time::Duration,
) -> Result<(), String> {
    let deadline = std::time::Instant::now() + budget;
    loop {
        if socket.exists() {
            return Ok(());
        }
        match child.try_wait() {
            Ok(Some(status)) => {
                return Err(format!(
                    "the egress broker exited ({status}) before creating {} — a \
                     network = \"proxy-only\" run gets no channel and is refused \
                     (docs/design/egress.md E5)",
                    socket.display()
                ));
            }
            Ok(None) => {}
            Err(e) => return Err(format!("cannot watch the egress broker: {e}")),
        }
        if std::time::Instant::now() >= deadline {
            return Err(format!(
                "the egress broker did not create {} within {:?} — a \
                 network = \"proxy-only\" run gets no channel and is refused \
                 (docs/design/egress.md E5)",
                socket.display(),
                budget
            ));
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// The per-run waypipe token directory (config.md D18):
/// `<sidecar>/waypipe/<pid>` — the BIND source the runtime-root
/// exposure check (3ab, detach.md B8) and the waypipe channel both
/// name, so the check and the bind cannot drift apart.
fn waypipe_socket_dir(repo: &repo::Repo, pid: u32) -> std::path::PathBuf {
    repo.sidecar.join("waypipe").join(pid.to_string())
}

/// Create the per-run waypipe token directory `<sidecar>/waypipe/<pid>`
/// (docs/design/config.md D18), symlink-free via [`ensure_plain_dir`],
/// and sweep stale sibling token directories whose owning process is
/// gone — an interactive (`exec`) run leaves its directory behind on
/// purpose (the process that would clean up is gone with it), so the
/// NEXT waypipe run removes them; a name that does not parse as a pid
/// is not ours and stays untouched (nor is `0`, which would probe
/// process-group semantics instead of a process).
fn ensure_waypipe_token_dir(repo: &repo::Repo, dir: &std::path::Path) -> Result<(), String> {
    let root = repo.sidecar.join("waypipe");
    ensure_plain_dir(&root)?;
    ensure_plain_dir(dir)?;
    let _ = std::fs::set_permissions(
        dir,
        <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o700),
    );
    if let Ok(entries) = std::fs::read_dir(&root) {
        for entry in entries.flatten() {
            let name = entry.file_name().to_string_lossy().into_owned();
            let Ok(stale_pid) = name.parse::<u32>() else {
                continue;
            };
            if pid_gone(stale_pid) {
                let _ = std::fs::remove_dir_all(entry.path());
            }
        }
    }
    Ok(())
}

/// Whether `pid` names no live process — the owner probe of the
/// pid-named per-run debris sweeps (waypipe token dirs, krun scratch
/// files). `kill(pid, 0)` probes existence without signalling, but
/// the status alone cannot tell gone (ESRCH) from alive-but-not-
/// signalable (EPERM, another user's process): only errno does, and
/// errno is meaningful ONLY on a `-1` status. Gone on ESRCH ONLY — an
/// alive owner keeps its debris, even when the pid was reused. `0`
/// (process-group semantics) and this process are never gone.
fn pid_gone(pid: u32) -> bool {
    if pid == 0 || pid == std::process::id() || pid > i32::MAX as u32 {
        return false;
    }
    unsafe { libc_kill_status(pid as i32, 0) == -1 && *libc_errno_location() == ESRCH }
}

/// The krun session-lifetime GC roots (bd myconfig-mxu): the guest
/// sees the LIVE host store through the ro share, but nothing keeps
/// the store paths a run DEPENDS on alive for the VM's lifetime — a
/// host rebuild or `nix store gc` evicts them and the live guest
/// serves ESTALE/ENOENT (the live failure: `/bin/bash`, a baked
/// store symlink, died mid-session). The fix pins every store path
/// the run references as an indirect GC root inside the sidecar:
/// `gcroots/<pid>/<hash>` symlinks, registered with the host's
/// `nix-store --add-root … --indirect -r` so they land in the
/// daemon's auto-gcroots. Removing the sidecar symlink (the waited
/// run's cleanup, or the `gcroots` pass of [`sweep_krun_run_dirs`] of a
/// crashed exec) releases the root — nothing outlives the session.
/// Best-effort by design: a host without a `nix-store` on PATH (or a
/// failed registration) is a WARNING, never a dead run — the roots
/// are protection against a race, not a precondition of the backend.
fn ensure_krun_gc_roots(
    repo: &repo::Repo,
    pid: u32,
    pins: &[String],
) -> Result<std::path::PathBuf, String> {
    let dir = repo.sidecar.join("gcroots").join(pid.to_string());
    std::fs::create_dir_all(&dir).map_err(|e| format!("cannot create {}: {e}", dir.display()))?;
    let nix_store = env_or("MYSBX_NIX_STORE", "nix-store");
    for pin in pins {
        // Only real host store paths are rootable — a bare fallback
        // like `/bin/sh` (the unwrapped build) is skipped, not an
        // error: there is nothing to keep alive.
        if !pin.starts_with("/nix/store/") {
            continue;
        }
        // The root NAME is the pin's fnv1a digest (the same stable
        // digest krun.rs names share tags with) — no quoting
        // problems, and re-runs overwrite the same root.
        let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
        for byte in pin.as_bytes() {
            hash ^= u64::from(*byte);
            hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
        }
        let root = dir.join(format!("{hash:016x}"));
        let out = std::process::Command::new(&nix_store)
            .arg("--add-root")
            .arg(&root)
            .arg("--indirect")
            .arg("-r")
            .arg(pin)
            .stderr(std::process::Stdio::null())
            .output();
        match out {
            Ok(o) if o.status.success() => {}
            // A missing nix-store or a failed registration: warn and
            // keep going — see the doc comment's best-effort rule.
            _ => eprintln!(
                "mysbx: WARNING: cannot GC-root {pin} for this run — a host rebuild \
                 may evict it mid-session (bd myconfig-mxu)"
            ),
        }
    }
    Ok(dir)
}

/// Start the host side of the waypipe channel (docs/design/config.md
/// D18): create the token directory, spawn `waypipe --socket
/// <dir>/waypipe.sock client` (plus `--secctx <appid>` when
/// `MYSBX_WAYPIPE_SECCTX` is set) with stdin/stdout null and stderr
/// inherited, and wait for the socket file to appear — the guest
/// server-conn children connect to it, so it must exist before the
/// backend starts. All options are ROOT options in waypipe's CLI, so
/// they precede the `client` subcommand, and the client runs in MULTI
/// mode (no `--oneshot`): the multi-mode guest server spawns one
/// server-conn per window the payload opens, and the client must
/// accept them all. A multi client never exits on its own once the
/// guest side is gone, so it is pinned to its parent via
/// `prctl(PR_SET_PDEATHSIG, SIGKILL)` — in exec mode mysbx execs the
/// backend, and when that process tree dies the client is killed by
/// the kernel. Result-mode runs and every failure path below kill it
/// explicitly (this function owns the child until the socket appears;
/// [`sandbox`] owns it after).
fn start_waypipe_channel(
    repo: &repo::Repo,
    socket_dir: &std::path::Path,
    child_out: &mut Option<std::process::Child>,
) -> Result<(), String> {
    ensure_waypipe_token_dir(repo, socket_dir)?;
    let socket = socket_dir.join("waypipe.sock");
    // Unlink a stale socket file before the client binds: an
    // exec-mode run leaves its token directory behind (D18 — nothing
    // of the host outlives the exec to clean it), and a later run
    // that happens to land on the same pid finds the old
    // `waypipe.sock` still in it, which the client's `bind(2)`
    // refuses with EADDRINUSE. Unlinking is always safe here: the
    // directory is this run's own token (`<pid>`), and two live
    // processes never share a pid — whatever socket sits at the
    // path belongs to a run that is gone. A missing file is not an
    // error.
    let _ = std::fs::remove_file(&socket);
    // The host-side client binary: `MYSBX_WAYPIPE` — the wrapper's
    // host pin — with the PATH fallback of the unwrapped crate. The
    // guest server end is the backend's own pin (MYSBX_WAYPIPE under
    // bwrap, MYSBX_PODMAN_WAYPIPE inside the podman-gvisor image);
    // the wrapper sets the host pin wherever it sets a guest one, so
    // a refused-for-lack-of-client run is one without waypipe at all.
    let client_bin = env_or("MYSBX_WAYPIPE", "waypipe");
    let mut cmd = std::process::Command::new(&client_bin);
    cmd.arg("--socket")
        .arg(&socket)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null());
    // `MYSBX_WAYPIPE_SECCTX` is a deliberate operator pin, not a
    // wrapper pin: when set, the client passes the value to the
    // compositor as the security-context application ID (on compositors
    // that support the security-context protocol); unset means no
    // `--secctx`. A root option, so it comes before the subcommand.
    if let Some(secctx) = env_opt("MYSBX_WAYPIPE_SECCTX") {
        cmd.arg("--secctx").arg(secctx);
    }
    cmd.arg("client");
    // Die with mysbx's process: a multi-mode client never exits on its
    // own, so in exec mode — mysbx replaced by the backend — the kernel
    // kills it when the tree dies. `std::process::id()` is captured
    // BEFORE the fork: in the child it would be the child's own pid.
    use std::os::unix::process::CommandExt;
    let parent_at_fork = std::process::id();
    unsafe {
        cmd.pre_exec(move || die_with_parent(parent_at_fork));
    }
    let mut spawned = cmd
        .spawn()
        .map_err(|e| format!("cannot start the waypipe client {}: {e}", client_bin))?;
    // The client creates the socket when it is ready to accept the
    // guest servers' connections; a dead client must not be polled
    // for the full budget (its stderr, inherited, already said why).
    // `wait_for_waypipe_socket` reports, the caller kills: this
    // function owns the child until the socket appears.
    let outcome = wait_for_waypipe_socket(&socket, &mut spawned, std::time::Duration::from_secs(5));
    if outcome.is_err() {
        let _ = spawned.kill();
        let _ = spawned.wait();
    }
    outcome.map(|()| {
        *child_out = Some(spawned);
    })
}

/// Wait (polling at 50ms) for `socket` to exist, bounded by `budget`,
/// while watching `child`: a child that exits before creating the
/// socket ends the wait immediately — the caller decides what to do
/// with it. The socket-poll half of [`start_waypipe_channel`], free
/// so the unit tests can drive it with a fake child and a socket
/// they create themselves.
fn wait_for_waypipe_socket(
    socket: &std::path::Path,
    child: &mut std::process::Child,
    budget: std::time::Duration,
) -> Result<(), String> {
    let deadline = std::time::Instant::now() + budget;
    loop {
        if socket.exists() {
            return Ok(());
        }
        match child.try_wait() {
            Ok(Some(_)) => {
                return Err(format!(
                    "the waypipe client exited before creating {} — no display reaches the sandbox",
                    socket.display()
                ));
            }
            Ok(None) => {}
            Err(e) => return Err(format!("cannot watch the waypipe client: {e}")),
        }
        if std::time::Instant::now() >= deadline {
            return Err(format!(
                "the waypipe client did not create {} within {:?} — no display reaches the sandbox",
                socket.display(),
                budget
            ));
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// `prctl(PR_SET_PDEATHSIG, SIGKILL)` as a `pre_exec` closure: the
/// child dies with the process that spawned it. Applied to the waypipe
/// client (D18), whose multi mode never exits on its own.
///
/// `expected_parent` is the pid of the spawning process, captured
/// BEFORE the fork (the closure body runs in the child, where it
/// cannot be re-derived). It exists for the canonical fork-race
/// guard: `PR_SET_PDEATHSIG` is armed after `fork(2)`, so a parent
/// that died in that window never triggers the signal. If the
/// parent already changed when the arming finishes, the child exits
/// instead of running on — and an error from `pre_exec` fails the
/// spawn, which the caller reports as a refused run.
unsafe fn die_with_parent(expected_parent: u32) -> std::io::Result<()> {
    if libc_prctl(PR_SET_PDEATHSIG, SIGKILL as i64) != 0 {
        return Err(std::io::Error::last_os_error());
    }
    if libc_getppid() != expected_parent as i32 {
        return Err(std::io::Error::other(format!(
            "the spawning process {expected_parent} died before the waypipe \
             client could pin itself to it"
        )));
    }
    Ok(())
}

/// `PR_SET_PDEATHSIG` (setting the signal delivered when the parent
/// dies) — the first `prctl(2)` option argument.
const PR_SET_PDEATHSIG: i32 = 1;

/// `getppid(2)` — the parent-pid re-check of [`die_with_parent`]. The
/// same zero-dependency raw extern idiom as `libc_geteuid`.
unsafe fn libc_getppid() -> i32 {
    extern "C" {
        fn getppid() -> i32;
    }
    getppid()
}

/// `kill(2)` WITH its status — the pid-existence probe of the waypipe
/// token-dir sweep (docs/design/config.md D18), with signal `0` (probe
/// only, nothing is signalled). The same zero-dependency raw extern
/// idiom as `libc_geteuid`.
unsafe fn libc_kill_status(pid: i32, sig: i32) -> i32 {
    extern "C" {
        fn kill(pid: i32, sig: i32) -> i32;
    }
    kill(pid, sig)
}

/// `errno` of the calling thread, as a pointer — read after a libc
/// call to distinguish its failure modes (the waypipe sweep: ESRCH
/// means gone, EPERM means alive but not signalable). The same
/// zero-dependency raw extern idiom as `libc_geteuid`.
unsafe fn libc_errno_location() -> *mut i32 {
    extern "C" {
        fn __errno_location() -> *mut i32;
    }
    __errno_location()
}

/// `ESRCH` — "no such process", the errno the waypipe token-dir sweep
/// reads after its `kill(pid, 0)` probe (Linux).
const ESRCH: i32 = 3;

/// `prctl(2)` — the `PR_SET_PDEATHSIG` option of the waypipe client's
/// `pre_exec` (D18). Variadic in the prototype; the two-arg spelling
/// covers the options mysbx uses. The same zero-dependency raw extern
/// idiom as `libc_geteuid`.
unsafe fn libc_prctl(option: i32, arg2: i64) -> i32 {
    extern "C" {
        fn prctl(option: i32, ...) -> i32;
    }
    prctl(option, arg2)
}

/// Make `path` an existing, real directory, creating it when missing.
/// Returns whether it was created.
///
/// "Real" excludes a symlink to a directory: inside the sidecar's state
/// tree a symlink is payload-plantable, and following it would silently
/// move a state bind's source somewhere no configuration named (see
/// [`ensure_state_dirs`]). Refusing is the safe direction — the run
/// fails with the offending path named instead of binding it.
fn ensure_plain_dir(path: &std::path::Path) -> Result<bool, String> {
    match std::fs::symlink_metadata(path) {
        Ok(md) if md.file_type().is_symlink() => Err(format!(
            "state directory {} is a symlink — the state tree is writable by the sandbox, \
             so a symlink there would redirect a state bind out of the sidecar \
             (docs/design/config.md D15); remove it, or delete the sidecar's state/ tree",
            path.display()
        )),
        Ok(md) if md.is_dir() => Ok(false),
        Ok(_) => Err(format!(
            "state directory {} exists and is not a directory (docs/design/config.md D15)",
            path.display()
        )),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            std::fs::create_dir(path)
                .map_err(|e| format!("cannot create {}: {e}", path.display()))?;
            Ok(true)
        }
        Err(e) => Err(format!("cannot inspect {}: {e}", path.display())),
    }
}

/// The `multiplexer` block of a fresh sidecar config
/// (docs/design/config.md D17): the enum in a comment, and the value
/// the USER layer currently names as the recorded key.
///
/// Recording the user layer's own value is what makes writing the key
/// safe: the sidecar WINS over the user config (D17), so any other
/// value — a hardcoded `"none"`, say — would silently downgrade the
/// host default for every newly initialized repository. `init` copies
/// the default; it does not invent one.
///
/// `None` (the user layer could not be read or parsed) leaves the key
/// commented out: writing a guessed value would be exactly the silent
/// downgrade above, and an unparsable user layer fails every run
/// anyway — with its own message, naming the file.
fn multiplexer_template(user_value: Option<config::Multiplexer>) -> String {
    let head = format!(
        "\n# The interactive payload: which terminal multiplexer `mysbx`\n\
         # starts instead of a plain shell (docs/design/config.md D17).\n\
         # One of: {}.\n\
         # `mysbx run -- CMD` is never wrapped in a session (cli.md D11).\n",
        config::Multiplexer::NAMES
            .iter()
            .map(|n| format!("\"{n}\""))
            .collect::<Vec<_>>()
            .join(", ")
    );
    match user_value {
        Some(m) => format!(
            "{head}# Recorded from the host-wide user configuration layer, so this\n\
             # file changes nothing until you edit it \u{2014} the sidecar wins.\n\
             multiplexer = \"{m}\"\n"
        ),
        None => format!(
            "{head}# Left commented out: the user configuration layer could not be\n\
             # read, and a guessed value here would OVERRIDE it (the sidecar\n\
             # wins). Uncomment to decide it for this repository.\n\
             # multiplexer = \"none\"\n"
        ),
    }
}

/// The `multiplexer` value of the user configuration layer, for
/// [`multiplexer_template`]: `Some(Multiplexer::None)` when the layer
/// exists and decides nothing (which is what the merge resolves to
/// anyway), `None` when it cannot be read or parsed.
///
/// Reads the same path `merge::load_layers_ext` reads — via
/// [`merge::user_config_path`], never a second fallback of its own —
/// and through the same CHAIN loader (config.md D29): a parent may
/// decide the multiplexer the user file itself never mentions.
fn user_layer_multiplexer() -> Option<config::Multiplexer> {
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let path = merge::user_config_path(std::path::Path::new(&home), xdg.as_deref());
    if !path.exists() {
        // An absent user layer is an EMPTY layer, not an unknown one
        // (merge.rs `load_optional`): it decides nothing, so the
        // effective default is the plain shell.
        return Some(config::Multiplexer::None);
    }
    match merge::load_layer_chain(&path, "user", std::path::Path::new(&home), None) {
        Ok(c) => Some(c.config.multiplexer.unwrap_or(config::Multiplexer::None)),
        Err(_) => None,
    }
}

/// The `default-agent` section of a fresh sidecar `config.toml`
/// (config.md D32), the twin of [`multiplexer_template`]: recorded
/// from the user layer when it decides one, so the fresh file changes
/// nothing (the sidecar wins over the user config, D32) — and left
/// commented out when the user layer could not be read, because a
/// guessed kind here would override the host default for every newly
/// initialized repository.
fn default_agent_template(user_value: Option<String>) -> String {
    let head = "\n# The agent the interactive session starts\n\
             # (docs/design/config.md D32): a string KIND of the pinned\n\
             # registry, never a command. `mysbx run -- CMD` starts no\n\
             # session, so it starts no agent either (cli.md D11).\n";
    match user_value {
        Some(kind) => format!(
            "{head}# Recorded from the host-wide user configuration layer, so this\n\
             # file changes nothing until you edit it — the sidecar wins.\n\
             default-agent = \"{kind}\"\n"
        ),
        None => format!(
            "{head}# Left commented out: the user configuration layer could not be\n\
             # read, and a guessed kind here would OVERRIDE it (the sidecar\n\
             # wins). Uncomment to decide it for this repository.\n\
             # default-agent = \"pi\"\n"
        ),
    }
}

/// The `multiplexer`/`default-agent` sections [`ensure_sidecar_config`]
/// appends, spliced at the ROOT-TABLE insertion point the built-in
/// template keeps in mind and a repo template (config.md D36) may not:
/// a root key appended after a table header (`[env]`, `[[mounts]]`)
/// would silently belong to that table (TOML never returns to the root
/// table), so the splice goes where [`crate::toml::layout`] says a
/// top-level key belongs — before the first table header, above its
/// documenting comments.
///
/// `Ok(None)` when neither section carries anything worth writing
/// (both the `None` arms — the commented-out forms — are documentation
/// the built-in template already has, so a repo template does not
/// need them repeated).
///
/// A repo template (config.md D36) may set `multiplexer` or
/// `default-agent` as an ACTIVE key itself — recording the user
/// layer's value next to it would emit the key TWICE, a TOML
/// duplicate-key error, an unparsable config from the very command
/// whose purpose is to write a parsable one. The caller therefore
/// passes whether the TEMPLATE already decides each key; a decided
/// one is not recorded (the template's own decision stays verbatim,
/// D36: the template IS the body).
fn recorded_keys_template(
    template_decides: (bool, bool),
    multiplexer: Option<config::Multiplexer>,
    default_agent: Option<String>,
) -> Option<String> {
    let (decides_mux, decides_agent) = template_decides;
    let mut out = String::new();
    if let Some(mux) = multiplexer {
        if !decides_mux {
            out.push_str(&format!(
                "\n# The interactive payload, recorded from the host-wide user\n\
                 # configuration layer (docs/design/config.md D17): this file\n\
                 # changes nothing until you edit it — the sidecar wins.\n\
                 # One of: {}.\n\
                 multiplexer = \"{mux}\"\n",
                config::Multiplexer::NAMES
                    .iter()
                    .map(|n| format!("\"{n}\""))
                    .collect::<Vec<_>>()
                    .join(", ")
            ));
        }
    }
    if let Some(kind) = default_agent {
        if !decides_agent {
            out.push_str(&format!(
                "\n# The agent the interactive session starts, recorded from the\n\
                 # host-wide user configuration layer (docs/design/config.md D32):\n\
                 # this file changes nothing until you edit it — the sidecar wins.\n\
                 default-agent = \"{kind}\"\n"
            ));
        }
    }
    if out.is_empty() {
        None
    } else {
        Some(out)
    }
}

/// The `default-agent` value of the user configuration layer, for
/// [`default_agent_template`] — the twin of
/// [`user_layer_multiplexer`]: `Some(kind)` when the chain decides
/// one, `None` when it cannot be read or parsed. Unlike the
/// multiplexer there is no "decides nothing" default to record: an
/// empty layer starts no agent, and recording THAT would be a
/// decision the user layer never made.
fn user_layer_default_agent() -> Option<String> {
    let home = std::env::var_os("HOME").unwrap_or_default();
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    let path = merge::user_config_path(std::path::Path::new(&home), xdg.as_deref());
    if !path.exists() {
        // An absent user layer is an EMPTY layer (merge.rs
        // `load_optional`): it decides nothing, so nothing is
        // recorded — no agent is the default.
        return None;
    }
    match merge::load_layer_chain(&path, "user", std::path::Path::new(&home), None) {
        Ok(c) => c.config.default_agent,
        Err(_) => None,
    }
}

/// The root-table part of a fresh sidecar `config.toml`
/// ([`ensure_sidecar_config`]): every top-level schema key, commented, with
/// the design-doc decision that owns it next to it. `init` and `edit` both
/// write it.
///
/// The table sections (`[env]`, `[nix]`) live in
/// [`SIDECAR_TEMPLATE_TABLES`] and are appended LAST: a root key written
/// after a table header would belong to that table, so the template must
/// not interleave them.
const SIDECAR_TEMPLATE_ROOT: &str = r#"# mysbx sidecar config
# The repo this sidecar belongs to is implicit: it is always mounted
# read-write at its real host path and cannot be changed here
# (docs/design/config.md D13).
#
# Every schema key is listed below in commented form: a commented key
# decides nothing, so a fresh file leaves the host-wide layer
# ($XDG_CONFIG_HOME/mysbx/config.toml) in charge. Uncomment only what
# this repository needs.
#
# Everything is opt-in. Give a host-home path a `dest` under
# /mysbx-home: HOME is /mysbx-home inside the sandbox, so a config
# bound at its host path is invisible there (config.md D14).
#
# The parent chain (config.md D29): inherit from another TOML loaded
# directly before this file. Paths in the D8 spellings — absolute,
# `~/…`, or relative to this file's own directory. A missing parent
# is a hard error; a parent inside the repo is refused (D3).
#
# parent = "../shared-mysbx.toml"
#
# backend = "bubblewrap"         # bubblewrap | nono | podman-gvisor | podman-krun | krun | microvm-qemu | microvm-ch
#
# The launcher profile (D30): when set, the run is REFUSED unless it
# starts through that profile's launcher (mysbx-<profile>, bd
# myconfig-xl93) — a repo pinned to the assistant closure does not
# silently run with the base one. A consistency contract, not a
# security boundary: the actual tool closure is the launcher's own.
#
# profile = "assistant"
#
# The agent the interactive session starts (D32): a string KIND, one
# of the names the build pins (MYSBX_AGENT_NAMES — `pi`, `opencode`,
# whatever the host registered). Never a command: a layer may say
# WHICH of the agents this build carries runs, never an argv (D4).
# The sidecar wins when several layers decide; `--agent <kind>`/`--no-agent`
# override the choice for one run.
#
# default-agent = "pi"
#
# network = "shared"             # none | proxy-only | shared (D20; the bool
#                                # false/true stay aliases of none/shared); a
#                                # sidecar may tighten, never widen
# display = "off"                # off | waypipe, a Wayland channel (D18)
#
# Nested virtualization (D27): hand the guest hardware virtualization
# (`/dev/kvm`) so VMs can be developed inside the sandbox. Only the
# `microvm-qemu` and `microvm-ch` backends honor it; every other
# backend warns and drops the key (a missing feature never blocks a
# run). Off by default: nested VMX widens the host KVM attack surface.
#
# nested-virt = true
#
# Which nix store the sandbox sees (docs/design/guest-store.md):
# `baked` runs the VM backends on their own store disk — an image the
# Nix wrapper bakes, no host store path enters the sandbox; needs
# `krun` or `microvm-qemu` and the wrapper's MYSBX_VM_STORE_DISK
# pin, and is refused on every other backend. When no layer sets it, the
# DEFAULT is `baked` on a pinned host's VM run and
# `host` everywhere else — write the key only to override that.
#
# store = "host"                 # host | baked
#
# Clone-mode demand (D35): refuse every run that would mount the repo
# itself — a session clone (workspace.md D3) is the only writable bind
# of a clone run, so untracked secrets (`.env`, git-crypt files) stay
# out of the sandbox. Any layer may set it; the later one wins.
#
# must-use-session = true
#
# Writable-grant hygiene (D37): workspace-relative paths, narrowed
# inside the sandbox by launch-time binds — masked = PRESENT paths
# bound to /dev/null (files) or an empty ro dir (directories), an
# ABSENT entry skipped, never materialized on the host; protected
# = present paths ro-bound, absent ones skipped. An absent entry
# is NOT protected against creation: the payload may create it, and
# mysbx warns once it exists. Every layer declares; the lists concatenate user → repo → sidecar, so a later layer may only ADD
# (narrow), never remove. The bind-mount backends enforce both —
# krun and the microvm backends refuse the run, except the seeded
# defaults of the host's generated user layer, which travel with
# hygiene-default = true and are skipped on a VM run instead.
#
# masked = [".env", ".cargo/credentials.toml"]
# protected = [".git/config", ".git/hooks", ".mcp.json"]
# hygiene-default = false
#
# The network allowlist (D21): backend-agnostic, enforced by `nono` and
# refused by a backend that cannot enforce it.
#
# allow-domains = ["api.openai.com", "github.com"]
# connect-ports = [443, 22]
# listen-ports = [8080]
#
# Additional host paths (D8): `path` absolute, `~/…` or relative to
# this file; `dest` absolute and in-sandbox (default: the same path);
# `mode` ro (default) or rw. `deny-paths` (D37) vetoes HOST subpaths
# inside this row's mount — bound to /dev/null after the mount, so a
# granted tree with one credential file inside it can keep the file
# out. Entries must sit inside the row's `path`.
#
# [[mounts]]
# path = "/home/user/.config/git"
# dest = "/mysbx-home/.config/git"
# mode = "ro"
# deny-paths = ["/home/user/.config/git/credentials"]
#
# State directories (D15) persist across runs: each entry is backed by
# <repo>.mysbx/state/<entry> and bound rw at /mysbx-home/<entry>.
#
# state-dirs = [".local/share/opencode", ".local/state/opencode"]
#
# Git metadata from outside the work tree (D13) that a `.git` FILE may
# point at — an approval list, because the pointer inside the repo is
# untrusted content (D3).
#
# git-dirs = ["/home/user/src"]
#
# Host variables to forward (D6): NAMES only — the values are read from
# the host environment at launch, so no credential enters this file.
#
# forward-env = ["OPENAI_API_KEY"]
#
# Resource limits (D23): enforced by the podman backends, warned about
# by the others. A krun VM takes whole vCPUs and more than 128 MiB.
# `scratch-size` caps the per-run nix scratch disk (a krun/qemu VM
# with guest nix; 64 MiB floor).
#
# memory = "8g"
# cpus = 4
# scratch-size = "32g"
# pids-limit = 1024
#
# The sandbox's own ssh keypair (D22) is always generated:
# an ed25519 key at <repo>.mysbx/state/.ssh/id_ed25519, bound rw at
# /mysbx-home/.ssh. Register the public key (printed on creation, and
# by `mysbx ssh-pubkey`) as a GitHub deploy key or a gitolite keydir
# entry, and git over ssh works without any host credential.
"#;

/// The table sections of a fresh sidecar `config.toml`: appended after the
/// root keys and the recorded `multiplexer`/`git-dirs` values, because
/// nothing may follow a table header that belongs to the root table.
const SIDECAR_TEMPLATE_TABLES: &str = r#"#
# Variables for the sandbox (D6). A sidecar may ADD variables the user
# config does not set; overriding one the user set is refused (D7).
#
# [env]
# EDITOR = "nvim"
#
# Nix settings, rendered as NIX_CONFIG (D24). NIX_CONFIG itself cannot
# be set through [env]: write the settings here.
#
# [nix]
# experimental-features = "nix-command flakes"
"#;

/// What [`ensure_sidecar_config`] found: writing the default config or
/// finding an existing one. `init` reports the difference; `edit` does
/// not care (it opens the file either way).
enum Outcome {
    Created,
    Existed,
}

/// The checked-in per-repo config template `<repo>/.mysbx/config.toml.template`
/// (docs/design/config.md D36): the repository author's initial
/// `config.toml`, taken verbatim as the body of the fresh sidecar
/// config. `Ok(None)` when the repo carries no template — the built-in
/// one applies. `Err` names a file that exists but cannot be used.
/// The `Some((text, _))` carries the PARSED config as well: the caller
/// needs to know which keys the template already decides, so the
/// recorded user-layer values are not written next to them (a duplicate
/// key would make the fresh config unparsable).
///
/// Read on the HOST, from the resolved repo root, before any sidecar
/// is built — both by `init` and by `edit` (both write the same fresh
/// config, D12). The path is the spelled-out `.mysbx` DIRECTORY inside
/// the repo: the sidecar `<repo>.mysbx` is a SIBLING (D2) and never
/// enters the sandbox, but this template lives WITH the repo's own
/// files, so a clone carries it and the sandbox can read it too.
fn read_repo_config_template(
    repo: &repo::Repo,
) -> Result<Option<(String, crate::config::Config)>, String> {
    let path = repo.root.join(".mysbx").join("config.toml.template");
    let Ok(text) = std::fs::read_to_string(&path) else {
        // Not there — or unreadable for reasons the operator must hear
        // about, never silently falls back: a template that exists but
        // cannot be read means the fresh config would silently NOT be
        // the one the repo ships.
        if path.exists() {
            return Err(format!("cannot read {}", path.display()));
        }
        return Ok(None);
    };
    // The template is repo content, and repo content is untrusted
    // (config.md D3): whatever it says, the file mysbx writes must be
    // a config mysbx itself can parse, or the template ships a syntax
    // error to every fresh clone. The REAL parser decides, with the
    // file named — an unparsable template fails `init`/`edit` instead
    // of initializing the repo with a config no run can read.
    let parsed = crate::config::Config::parse(&text).map_err(|e| {
        format!(
            "{}: refusing to use it as the initial config: {e}",
            path.display()
        )
    })?;
    Ok(Some((text, parsed)))
}

/// Write the default sidecar `config.toml` if it is missing and report
/// it. Shared by `init` and `edit`: a sidecar without a config file is
/// not an initialized repository at all
/// ([`require_initialized_sidecar`]), and the operator could not *see*
/// the file they are expected to review and edit.
///
/// `snapshot_git_dirs` records the discovered git metadata directories
/// into the fresh config as a `git-dirs` approval list (review-2
/// item 1). Only the EXPLICIT `mysbx init` does that: the pointer it
/// reads lives inside the repo and is untrusted content (config.md
/// D3), so turning it into an approval must be a deliberate operator
/// action, taken in a file outside the repo (D2) and printed on
/// stdout — never something a first bare run does for a freshly
/// cloned repository on its own. The bare form therefore creates the
/// sidecar WITHOUT approvals and refuses the bind with the message
/// naming what to approve.
fn ensure_sidecar_config(repo: &repo::Repo, snapshot_git_dirs: bool) -> Result<Outcome, String> {
    let config = repo.sidecar.join("config.toml");
    if config.exists() {
        return Ok(Outcome::Existed);
    }
    // The repo itself is implicit (docs/design/config.md D13): it is the
    // repo this sidecar belongs to, always mounted rw at its real path. It
    // is deliberately not written into the config — the schema has no
    // `[repo]` table (docs/design/config.md D11).
    //
    // A checked-in `<repo>/.mysbx/config.toml.template` (config.md D36)
    // takes the place of the built-in template: the repository author
    // documents THEIR defaults in it, commented or active. Everything
    // the code adds below (the recorded `multiplexer`, the git-dir
    // approvals, the table sections) is appended the same way, so the
    // composite still parses — the file the operator reviews is the
    // repo's own template, not a generic one.
    //
    // Every schema key appears in the built-in template as a COMMENTED
    // example: a key a fresh operator has to look up in the design docs
    // first is a key the file should have shown them. `tests/cli.rs`
    // pins that this list stays complete as the schema grows, and that
    // the template decides nothing (a commented key is not a policy).
    let mux = user_layer_multiplexer();
    let agent = user_layer_default_agent();
    // What the repo template (when present) already decides: a key it
    // sets actively must not be recorded AGAIN from the user layer —
    // the same key twice is a TOML duplicate-key error, an unparsable
    // config written by the very command that exists to write a
    // parsable one.
    let mut template_decides = (false, false);
    let mut contents = match read_repo_config_template(repo) {
        // D36: a checked-in template is the body, verbatim — the
        // built-in root/table documentation is the repo author's job now.
        Ok(Some((text, parsed))) => {
            template_decides = (parsed.multiplexer.is_some(), parsed.default_agent.is_some());
            text
        }
        Ok(None) => {
            let mut builtin = SIDECAR_TEMPLATE_ROOT.to_owned();
            builtin.push_str(&multiplexer_template(mux));
            builtin.push_str(&default_agent_template(agent.clone()));
            builtin.push_str(SIDECAR_TEMPLATE_TABLES);
            builtin
        }
        Err(msg) => return Err(msg),
    };
    // With a repo template the recorded keys (D17/D32) cannot simply be
    // appended: a template ending in a table header would swallow them
    // into that table. Splice them at the root-table insertion point
    // instead — the same `toml::layout` the git-dir recovery uses, the
    // same layout discipline the built-in template follows by hand.
    // (Only on the D36 path: the built-in template already carries them.)
    if repo
        .root
        .join(".mysbx")
        .join("config.toml.template")
        .is_file()
    {
        if let Some(recorded) = recorded_keys_template(template_decides, mux, agent) {
            let at = crate::toml::layout(&contents)
                .map_err(|e| format!("{}: {e}", repo.root.display()))?
                .insert_at;
            let mut out = String::with_capacity(contents.len() + recorded.len());
            out.push_str(&contents[..at]);
            if !out.is_empty() && !out.ends_with('\n') {
                out.push('\n');
            }
            out.push_str(&recorded);
            let rest = &contents[at..];
            if !rest.is_empty() {
                if !out.ends_with('\n') {
                    out.push('\n');
                }
                out.push_str(rest);
            }
            contents = out;
        }
    }
    if snapshot_git_dirs && !repo.git_dirs.is_empty() {
        contents.push_str(
            "\n# Git metadata this repository needs from outside the work tree\n\
             # (linked worktree or submodule). Recorded when the sidecar was\n\
             # created: the `.git` file inside the repo is untrusted content,\n\
             # so only directories approved HERE (or in the user config) are\n\
             # bound (docs/design/config.md D3, review-2 item 1). Remove an\n\
             # entry to refuse the bind; git then fails inside the sandbox.\n\
             git-dirs = [\n",
        );
        for dir in &repo.git_dirs {
            // A path is bytes, not text: one that is not UTF-8, or
            // that carries a control character, cannot be written as
            // a TOML basic string without either mangling it (a
            // lossy conversion produces a DIFFERENT path, i.e. a
            // dangling approval) or emitting a file mysbx itself
            // could not parse on the next run. Such a path is left
            // out and named on stdout instead — approving it stays
            // possible, by hand, with a literal string.
            let Some(text) = dir.to_str() else {
                println!(
                    "## not recorded (path is not valid UTF-8, approve it by hand): {}",
                    dir.display()
                );
                continue;
            };
            if text.chars().any(|c| c.is_control()) {
                println!(
                    "## not recorded (path contains a control character, approve it by hand): {}",
                    dir.display()
                );
                continue;
            }
            // Basic-string escaping: a path may legally contain `"` or
            // `\`, and an unescaped one would make the file we just
            // wrote unparsable on the next run.
            let escaped = text.replace('\\', "\\\\").replace('"', "\\\"");
            contents.push_str(&format!("  \"{escaped}\",\n"));
            println!("## approved git metadata: {}", dir.display());
        }
        contents.push_str("]\n");
    }
    if let Err(e) = std::fs::write(&config, contents) {
        return Err(format!("cannot write {}: {e}", config.display()));
    }
    println!("## created: {}", config.display());
    Ok(Outcome::Created)
}

/// The review-3 item 5 recovery: add the git metadata directories the
/// repo still needs to an EXISTING sidecar `config.toml` (written by
/// `mysbx edit`, by hand, or by an earlier `init`).
/// Idempotent — a second call finds nothing missing and writes
/// nothing — and additive only: entries already approved stay
/// (whoever put them there, including by hand), and the approval of a
/// removed-but-still-discovered entry is the operator's explicit word
/// again (the flag says exactly that). Comment lines and formatting
/// of the rest of the file are preserved byte-for-byte.
fn approve_git_dirs_in_existing_config(repo: &repo::Repo) -> Result<(), String> {
    let config = repo.sidecar.join("config.toml");
    let text = std::fs::read_to_string(&config)
        .map_err(|e| format!("cannot read {}: {e}", config.display()))?;
    let parsed =
        crate::config::Config::parse(&text).map_err(|e| format!("{}: {e}", config.display()))?;
    // Compare on absolute paths: `git-dirs` entries may be written in
    // any D8 spelling (`~/…`, relative); the runtime resolves them
    // against HOME and canonicalizes both sides anyway (review-2
    // item 1). Raw-text matching would both miss a `~` spelling of
    // an approved dir and duplicate it; resolved matching keeps the
    // flag idempotent across spellings.
    let home = std::env::var_os("HOME")
        .map(std::path::PathBuf::from)
        .unwrap_or_default();
    let resolve = |raw: &str| -> std::path::PathBuf {
        let p = std::path::Path::new(raw);
        if let Some(rest) = raw.strip_prefix("~/") {
            home.join(rest)
        } else if p.is_absolute() {
            p.to_path_buf()
        } else {
            config.parent().unwrap_or(std::path::Path::new(".")).join(p)
        }
    };
    let approved: std::collections::BTreeSet<std::path::PathBuf> = parsed
        .git_dirs
        .iter()
        .map(|raw| std::fs::canonicalize(resolve(raw)).unwrap_or_else(|_| resolve(raw)))
        .collect();
    // NOTE: an entry that does not EXIST cannot canonicalize and is
    // compared in its raw spelling — a duplicate spelling of it may
    // then be added. That is harmless: the next `run` hard-fails on
    // the dangling entry either way (merge.rs names the file), so the
    // broken entry is surfaced, not silently normalized.
    let missing: Vec<std::path::PathBuf> = repo
        .git_dirs
        .iter()
        .filter(|d| !approved.contains(d.as_path()))
        .cloned()
        .collect();
    if missing.is_empty() {
        println!("## git-dirs already lists everything this repo needs");
        return Ok(());
    }
    // A path is bytes, not text — the create-side refusal applies
    // here too: a non-UTF-8 or control-character path mangled through
    // `to_string_lossy` would record a DIFFERENT path (a dangling
    // approval) or an unparsable file. It is left out and named on
    // stdout instead (reviewer finding: the recovery must not be
    // weaker than the initial snapshot).
    let missing: Vec<&std::path::PathBuf> = missing
        .iter()
        .filter(|d| {
            let Some(text) = d.to_str() else {
                println!(
                    "## not recorded (path is not valid UTF-8, approve it by hand): {}",
                    d.display()
                );
                return false;
            };
            if text.chars().any(|c| c.is_control()) {
                println!(
                    "## not recorded (path contains a control character, approve it by hand): {}",
                    d.display()
                );
                return false;
            }
            true
        })
        .collect();
    if missing.is_empty() {
        return Ok(());
    }
    // Extend (or create) the top-level `git-dirs` array in place: a
    // table- and string-aware splice that keeps every other byte of
    // the file (review-4 item 3). Appending at EOF is NOT an option:
    // TOML never returns to the root table, so a file ending in
    // `[env]` would gain an `env.git-dirs` key and one ending in
    // `[[mounts]]` a mount field — both unparsable as a config, both
    // silently "successful" before.
    let entries: Vec<&str> = missing
        .iter()
        .map(|d| d.to_str().expect("filtered above"))
        .collect();
    let new_text = crate::toml::add_git_dirs(&text, &entries, APPROVAL_COMMENT)
        .map_err(|e| format!("{}: {e}", config.display()))?;
    // Validate with the REAL parser before anything is replaced: a
    // rewrite that mysbx itself could not read on the next run must
    // fail here, with the original file untouched, rather than be
    // reported as a successful approval.
    let reparsed = crate::config::Config::parse(&new_text).map_err(|e| {
        format!(
            "{}: refusing to write an unparsable config: {e}",
            config.display()
        )
    })?;
    if reparsed.git_dirs.len() < parsed.git_dirs.len() + entries.len() {
        return Err(format!(
            "{}: the rewritten config does not carry the new approvals — refusing to write it",
            config.display()
        ));
    }
    write_atomically(&config, &new_text)?;
    for d in &missing {
        println!("## approved git metadata: {}", d.display());
    }
    Ok(())
}

/// The comment written above a `git-dirs` key the approval CREATES (an
/// existing array keeps whatever documentation it already carries).
const APPROVAL_COMMENT: &str = "# Added by `mysbx init --approve-git-dirs`: git metadata this\n\
     # repository needs from outside the work tree (review-3 item 5).\n\
     # The `.git` pointer inside the repo is untrusted content\n\
     # (docs/design/config.md D3); remove an entry to refuse the\n\
     # bind.\n";

/// Replace a file's contents by writing a temporary file next to it
/// and renaming it over the original (review-4 item 3): an
/// interruption mid-write must never leave a TRUNCATED policy — that
/// would be a config granting less than the operator wrote, or none at
/// all, discovered only on the next run. `rename(2)` within the same
/// directory is atomic, so the file is either the old one or the new
/// one.
///
/// The temporary name carries the pid, so two concurrent approvals
/// cannot clobber each other's staging file; the leftover is removed
/// on failure.
pub(crate) fn write_atomically(path: &std::path::Path, contents: &str) -> Result<(), String> {
    let dir = path.parent().unwrap_or(std::path::Path::new("."));
    let name = path
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_else(|| "config.toml".to_string());
    let tmp = dir.join(format!(".{name}.mysbx-{}.tmp", std::process::id()));
    if let Err(e) = std::fs::write(&tmp, contents) {
        let _ = std::fs::remove_file(&tmp);
        return Err(format!("cannot write {}: {e}", tmp.display()));
    }
    if let Err(e) = std::fs::rename(&tmp, path) {
        let _ = std::fs::remove_file(&tmp);
        return Err(format!("cannot replace {}: {e}", path.display()));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    // ---- the D28 credential-name rule (bd myconfig-t24) --------------

    #[test]
    fn the_registered_hint_ids_are_emitted_not_stale_rows() {
        // PR-119 finding 11 (bd myconfig-4g4s): the registry rows
        // HOME_EXPOSED, ENV_OVERRIDE, NETWORK_UPGRADE,
        // HOST_SERVICE_CONFLICT and MULTIPLEXER_UNAVAILABLE were
        // registered but no code path ever printed them — dead rows
        // the usage documents. The two error→hint maps own them now:
        // every mapped error resolves to its OWN registry row, never
        // the generic class.
        let home = merge::Error::HomeExposed {
            source: std::path::PathBuf::from("/home"),
            relation: merge::HomeRelation::Contains,
        };
        assert_eq!(hint_for_merge_error(&home), hints::HOME_EXPOSED);
        assert_eq!(
            hint_for_merge_error(&merge::Error::EnvOverride {
                key: "K".into(),
                message: "m".into()
            }),
            hints::ENV_OVERRIDE
        );
        assert_eq!(
            hint_for_merge_error(&merge::Error::NetworkUpgrade {
                message: String::new()
            }),
            hints::NETWORK_UPGRADE
        );
        assert_eq!(
            hint_for_merge_error(&merge::Error::HostServiceConflict {
                name: "svc".into(),
                earlier_port: 1,
                later_port: 2,
                earlier_file: std::path::PathBuf::from("/a/config.toml"),
                later_file: std::path::PathBuf::from("/b/config.toml"),
            }),
            hints::HOST_SERVICE_CONFLICT
        );
        // The bwrap builder's refusal with its own row:
        // MULTIPLEXER_UNAVAILABLE, plus the trust-family rows the
        // builder errors carry.
        let mux = bwrap::Error::MultiplexerUnavailable {
            multiplexer: config::Multiplexer::Tmux,
        };
        assert_eq!(hint_for_bwrap_error(&mux), hints::MULTIPLEXER_UNAVAILABLE);
        let trust = bwrap::Error::GitDirNotApproved {
            gitdir: std::path::PathBuf::from("/elsewhere/.git"),
        };
        assert_eq!(hint_for_bwrap_error(&trust), hints::GIT_TRUST_INVALID);
        // Everything else stays the mount-layout class it always was.
        let mount = bwrap::Error::ProtectedDest {
            dest: "/synth/etc".into(),
            protected: "/synth/etc",
        };
        assert_eq!(hint_for_bwrap_error(&mount), hints::MOUNT_INVALID);
    }

    #[test]
    fn credential_shape_matches_underscore_parts_and_the_apikey_suffix() {
        // Every rule-6b word, as a whole `_` part or a bare name.
        for name in [
            "OPENAI_API_KEY",
            "ANTHROPIC_AUTH_TOKEN",
            "AWS_SECRET_ACCESS_KEY",
            "DB_PASSWORD",
            "DB_PASSWD",
            "GITHUB_CREDENTIAL",
            "GITHUB_CREDENTIALS",
            "AUTH",
            "TOKEN",
            "APIKEY",
            "MYAPIKEY",
            // Lowercase spellings match too.
            "openai_api_key",
            "anthropic_auth_token",
            "db_password",
            "myapikey",
        ] {
            assert!(credential_shape(name), "{name} must be credential-shaped");
        }
        // The innocent names the bead calls out must PASS: the split is
        // on `_` parts, not substrings.
        for name in [
            "GIT_AUTHOR_NAME",
            "KEYMAP",
            "MONKEY",
            "KEYBOARD",
            "TERM",
            "OPENAI_BASE_URL",
            "MY_KEYRING",
        ] {
            assert!(
                !credential_shape(name),
                "{name} must NOT be credential-shaped"
            );
        }
    }

    // ---- the D20 egress socket name (bd myconfig-ps3i) ---------------

    #[test]
    fn egress_socket_name_must_be_one_plain_component() {
        // The name becomes the socket inside the per-run egress
        // directory (docs/design/egress.md E4), so it must be ONE plain
        // file-name component: no `/`, no `.`/`..`, no empty value, no
        // path shape at all — the directory is per run, never pinned.
        assert!(validate_egress_socket("MYSBX_EGRESS_SOCKET_NAME", "litellm.sock").is_ok());
        assert!(validate_egress_socket("MYSBX_EGRESS_SOCKET_NAME", "a-b_c.d").is_ok());
        for bad in [
            // Path shapes and escapes: the old `MYSBX_EGRESS_SOCKET`
            // spellings are names no more.
            "/run/mysbx-egress/litellm.sock",
            "/run/x/../litellm.sock",
            "/run/mysbx-egress/../x.sock",
            "/run/mysbx-egress/./x.sock",
            "/run/mysbx-egress/a/b.sock",
            "/run/mysbx-egress/",
            "/run/mysbx-egress",
            "/run/x.sock",
            "/tmp/litellm.sock",
            "litellm.sock/../x",
            "sub/dir.sock",
            "dir.sock/",
            ".",
            "..",
            "./x.sock",
            "bad name.sock",
            "",
        ] {
            let e = validate_egress_socket("MYSBX_EGRESS_SOCKET_NAME", bad)
                .expect_err(&format!("{bad} must be refused"));
            assert!(e.contains("MYSBX_EGRESS_SOCKET_NAME"), "{bad}: {e}");
        }
    }

    #[test]
    fn the_egress_run_dir_is_a_sibling_of_the_detach_registry() {
        // detach.md B8 refuses a bind source that IS, lies below or
        // contains $XDG_RUNTIME_DIR/mysbx; the egress run directory is a
        // bind source, so it must stay a SIBLING (docs/design/egress.md E4).
        let runtime = std::path::Path::new("/run/user/1000");
        let dir = egress_run_dir_under(runtime, 4242).expect("an absolute root resolves");
        assert_eq!(
            dir,
            std::path::Path::new("/run/user/1000/mysbx-egress/4242")
        );
        let registry = runtime.join("mysbx");
        assert!(
            !dir.starts_with(&registry) && !registry.starts_with(&dir),
            "the egress dir must not nest with the detach registry: {dir:?}"
        );
    }

    #[test]
    fn a_relative_runtime_dir_is_not_a_root() {
        // A relative root would put the channel below the CWD, which the
        // run's own directory resolution must never do.
        assert!(egress_run_dir_under(std::path::Path::new("relative/root"), 4242).is_none());
        assert!(egress_run_dir_under(std::path::Path::new(""), 4242).is_none());
    }

    // ---- the krun git trust file (bd myconfig-zj2) -------------------

    fn synth_git_trust_repo() -> repo::Repo {
        repo::Repo {
            root: std::path::PathBuf::from("/synth/repo"),
            sidecar: std::path::PathBuf::from("/synth/repo.mysbx"),
            git_dirs: vec![
                std::path::PathBuf::from("/synth/main/.git/worktrees/repo"),
                std::path::PathBuf::from("/synth/main/.git"),
            ],
            worktrees: Some(std::path::PathBuf::from("/synth/repo__worktrees")),
        }
    }

    #[test]
    fn git_trust_paths_of_a_live_run_are_exactly_the_bound_workspace() {
        let paths = podman_trusted_git_paths(&synth_git_trust_repo(), bwrap::Workspace::Live)
            .expect("the live trust set");
        assert_eq!(
            paths,
            [
                "/synth/repo",
                "/synth/repo/*",
                "/synth/main/.git/worktrees/repo",
                "/synth/main/.git",
                "/synth/repo__worktrees",
                "/synth/repo__worktrees/*",
            ]
        );
    }

    #[test]
    fn git_trust_paths_of_a_clone_run_name_the_clone_and_the_session_worktrees() {
        // The clone is bound AT the repo's own path and the session's
        // worktrees directory at the host's `<repo>__worktrees` path
        // (workspace.md D3) — both are workspace trees, so both get the
        // `/*` walk form, and the sidecar source is named too. The
        // git-dirs and the HOST's sibling stay out: neither is bound.
        let clone = std::path::Path::new("/synth/repo.mysbx/clones/s");
        let paths = podman_trusted_git_paths(
            &synth_git_trust_repo(),
            bwrap::Workspace::Clone {
                clone,
                worktrees: std::path::Path::new("/synth/repo.mysbx/clones/s__worktrees"),
            },
        )
        .expect("the clone trust set");
        assert_eq!(
            paths,
            [
                "/synth/repo",
                "/synth/repo/*",
                "/synth/repo__worktrees",
                "/synth/repo__worktrees/*",
                "/synth/repo.mysbx/clones/s__worktrees",
                "/synth/repo.mysbx/clones/s__worktrees/*",
            ]
        );
    }

    #[test]
    fn krun_trusted_paths_gain_their_backing_spellings() {
        // bd myconfig-n4b: nix's libgit2 fetcher REALPATHS the
        // symlinked workspace before the safe.directory comparison,
        // so a trusted path that IS a share must appear under its
        // backing spelling too. Unshared paths are untouched, the
        // original spelling stays first, no duplicates.
        let paths = vec![
            "/synth/repo".to_owned(),
            "/synth/repo/*".to_owned(),
            "/synth/unshared-gitdir".to_owned(),
        ];
        let backing = vec![
            (
                "/nix/store".to_owned(),
                "/tmp/mysbx-shares/stage-ro/store".to_owned(),
            ),
            (
                "/synth/repo".to_owned(),
                "/tmp/mysbx-shares/stage-rw/workspace".to_owned(),
            ),
        ];
        assert_eq!(
            krun_trusted_with_backing(&paths, &backing),
            [
                "/synth/repo",
                "/synth/repo/*",
                "/synth/unshared-gitdir",
                "/tmp/mysbx-shares/stage-rw/workspace",
            ]
        );
    }

    #[test]
    fn git_trust_text_includes_the_user_configs_and_quotes_every_path() {
        let trusted = vec![
            "/synth/repo".to_owned(),
            "/synth/repo/*".to_owned(),
            r#"/synth/we"ird\path;#x"#.to_owned(),
        ];
        let text = git_trust_text(&trusted);
        let body = text
            .lines()
            .skip_while(|l| l.starts_with('#'))
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(
            body,
            "[include]\n\
             \tpath = /mysbx-home/.gitconfig\n\
             \tpath = /mysbx-home/.config/git/config\n\
             [safe]\n\
             \tdirectory = \"/synth/repo\"\n\
             \tdirectory = \"/synth/repo/*\"\n\
             \tdirectory = \"/synth/we\\\"ird\\\\path;#x\""
        );
        assert!(text.ends_with('\n'));
        assert!(!text.contains("directory = \"*\""), "{text}");
    }

    #[test]
    fn libgit2_trust_paths_name_exact_checkouts_only() {
        // bd myconfig-jn0: libgit2 matches safe.directory exactly, so
        // the set is the repo root plus every existing checkout in the
        // worktrees sibling, never a `/*` form or a bare `*`.
        let base = std::env::temp_dir().join(format!("mysbx-lib-libgit2-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        let worktrees = base.join("repo__worktrees");
        std::fs::create_dir_all(worktrees.join("b")).unwrap();
        std::fs::write(worktrees.join("b/.git"), "gitdir: x\n").unwrap();
        std::fs::create_dir_all(worktrees.join("a/.git")).unwrap();
        std::fs::create_dir_all(worktrees.join("not-a-checkout")).unwrap();
        std::fs::write(worktrees.join("stray-file"), "").unwrap();
        let mut repo = synth_git_trust_repo();
        repo.worktrees = Some(worktrees.clone());
        let live = libgit2_trusted_paths(&repo, bwrap::Workspace::Live);
        assert_eq!(
            live,
            [
                "/synth/repo".to_owned(),
                worktrees.join("a").to_string_lossy().into_owned(),
                worktrees.join("b").to_string_lossy().into_owned(),
            ]
        );
        let clone = std::path::Path::new("/synth/repo.mysbx/clones/s");
        // A clone run trusts the clone (at the repo path) plus the
        // checkouts in the SESSION's own worktrees directory — named
        // under the host path they are bound at (workspace.md D3), so a
        // `git` inside the session does not reject them as dubious.
        let session_worktrees = base.join("session-worktrees");
        std::fs::create_dir_all(session_worktrees.join("c")).unwrap();
        std::fs::write(session_worktrees.join("c/.git"), "gitdir: x\n").unwrap();
        assert_eq!(
            libgit2_trusted_paths(
                &repo,
                bwrap::Workspace::Clone {
                    clone,
                    worktrees: &session_worktrees,
                }
            ),
            [
                // The synth repo's root has no parent spelling of its
                // own, so the session's checkouts appear under the
                // host dest the fixture declares.
                "/synth/repo".to_owned(),
                "/synth/repo__worktrees/c".to_owned(),
            ]
        );
        // An absent sibling contributes nothing.
        let _ = std::fs::remove_dir_all(&base);
        assert_eq!(
            libgit2_trusted_paths(&repo, bwrap::Workspace::Live),
            ["/synth/repo"]
        );
    }

    #[test]
    fn libgit2_trust_text_has_exact_entries_and_no_includes() {
        let text = libgit2_trust_text(
            &["/synth/repo".to_owned(), r#"/synth/we"ird"#.to_owned()],
            &[],
        );
        let body = text
            .lines()
            .skip_while(|l| l.starts_with('#'))
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(
            body,
            "[safe]\n\
             \tdirectory = \"/synth/repo\"\n\
             \tdirectory = \"/synth/we\\\"ird\""
        );
        assert!(!text.contains("[include]"), "{text}");
    }

    #[test]
    fn libgit2_trust_text_carries_the_git_cli_walk_forms_after_the_exact_entries() {
        // bd myconfig-gvk: an env-stripped git (workmux's git
        // subprocesses drop GIT_CONFIG_GLOBAL) reads ONLY this system
        // file, so it must carry the git-CLI trust list's `/*` walk
        // forms — a worktree created during the run (in the worktrees
        // sibling, which the exact set names only at launch) is
        // trusted the moment it lands. The exact entries stay first
        // and a walk form the exact set already carries is not
        // duplicated; libgit2 ignores every non-exact value either
        // way.
        let text = libgit2_trust_text(
            &[
                "/synth/repo".to_owned(),
                "/synth/repo__worktrees/a".to_owned(),
                "/synth/repo__worktrees/*".to_owned(),
                "/tmp/mysbx-shares/stage-rw/workspace".to_owned(),
            ],
            &[
                "/synth/repo".to_owned(),
                "/synth/repo/*".to_owned(),
                "/synth/repo__worktrees".to_owned(),
                "/synth/repo__worktrees/*".to_owned(),
                "/tmp/mysbx-shares/stage-rw/workspace".to_owned(),
            ],
        );
        let body = text
            .lines()
            .skip_while(|l| l.starts_with('#'))
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(
            body,
            "[safe]\n\
             \tdirectory = \"/synth/repo\"\n\
             \tdirectory = \"/synth/repo__worktrees/a\"\n\
             \tdirectory = \"/synth/repo__worktrees/*\"\n\
             \tdirectory = \"/tmp/mysbx-shares/stage-rw/workspace\"\n\
             \tdirectory = \"/synth/repo/*\""
        );
        assert!(!text.contains("directory = \"*\""), "{text}");
    }

    // ---- the krun scratch disk (bd myconfig-0pi) ---------------------

    #[test]
    fn scratch_size_parses_the_podman_memory_grammar() {
        // The same grammar as parse_krun_ram_mib: bytes, K/M/G
        // suffixes, decimal or binary b. Anything else is refused,
        // never defaulted.
        let cases = [
            ("32g", Some(32 * 1024 * 1024 * 1024)),
            ("16G", Some(16 * 1024 * 1024 * 1024)),
            ("8gib", Some(8 * 1024 * 1024 * 1024)),
            ("512m", Some(512 * 1024 * 1024)),
            ("1073741824", Some(1024 * 1024 * 1024)),
            ("garbage", None),
            ("", None),
            ("32m", None),
            ("0", None),
        ];
        for (raw, expect) in cases {
            let got = parse_scratch_bytes(raw).ok();
            assert_eq!(got, expect, "`{raw}`");
        }
    }

    #[test]
    fn scratch_create_is_sparse_and_per_run() {
        // The create: a NEW file truncated to the cap — and the
        // sparse shape: creation allocates no data blocks, the
        // apparent size is the cap while the disk usage stays 0.
        let base =
            std::env::temp_dir().join(format!("mysbx-lib-test-scratch-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        std::fs::create_dir_all(&base).unwrap();
        let file = base.join("scratch").join("4711.img");
        create_krun_scratch(&file, "64m").expect("the fresh scratch file");
        let md = std::fs::symlink_metadata(&file).unwrap();
        assert_eq!(md.len(), 64 * 1024 * 1024, "truncated to the cap");
        {
            use std::os::unix::fs::MetadataExt;
            assert_eq!(md.blocks() * 512, 0, "a sparse file: no data blocks");
        }
        // Per-run: create_new refuses an existing name — a parallel
        // run's file is never silently reused.
        create_krun_scratch(&file, "64m")
            .expect_err("the second create must refuse the existing name");
        // The sweep: only files of gone pids are removed. A pid above
        // the kernel's PID_MAX_LIMIT (4194304) never exists; the
        // parent (the test harness) is alive, like a parallel run
        // whose guest has not unlinked its file yet. Names that are
        // not `<pid>.img` are not ours.
        let scratch = base.join("scratch");
        let dead = scratch.join("4194305.img");
        let live = scratch.join(format!("{}.img", unsafe { libc_getppid() }));
        let foreign = scratch.join("dead.1.img");
        for f in [&dead, &live, &foreign] {
            std::fs::write(f, "debris").unwrap();
        }
        std::fs::create_dir(scratch.join("a-subdir")).unwrap();
        sweep_krun_scratch(&scratch).expect("the sweep");
        assert!(!dead.exists(), "a gone pid's file is swept");
        assert!(live.exists(), "a live run's file is never swept");
        assert!(foreign.exists(), "a foreign name stays");
        assert!(scratch.join("a-subdir").exists());
        sweep_krun_scratch(&base.join("scratch").join("missing"))
            .expect("a missing dir is nothing to sweep");
        let _ = std::fs::remove_dir_all(&base);
    }

    // ---- the sandbox ssh keypair (docs/design/config.md D22) --------

    /// A synthetic repo + a tempdir sidecar state root, plus the
    /// ssh-keygen binary the generation step should call. The test
    /// env (a dev shell or the build sandbox) may carry no real
    /// `ssh-keygen` — then these tests exercise nothing and skip, the
    /// same precedent the real-execution tests of tests/cli.rs set
    /// (`is_bwrap_available`).
    fn ssh_key_fixture(name: &str) -> Option<(repo::Repo, std::path::PathBuf, String)> {
        let keygen = which_ssh_keygen()?;
        let base =
            std::env::temp_dir().join(format!("mysbx-lib-test-ssh-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        std::fs::create_dir_all(base.join("repo")).ok()?;
        let root = base.join("repo");
        let sidecar = base.join("repo.mysbx");
        let state = sidecar.join("state");
        std::fs::create_dir_all(&state).ok()?;
        let repo = repo::Repo {
            root: root.clone(),
            sidecar: sidecar.clone(),
            git_dirs: Vec::new(),
            worktrees: None,
        };
        Some((repo, state, keygen))
    }

    /// The `ssh-keygen` of this test run — the PATH lookup of the
    /// unwrapped crate, SMOKE-TESTED: ssh-keygen refuses to run for a
    /// uid without a passwd entry ("No user exists for uid …"), which
    /// is the norm inside a mysbx sandbox of this very repo but never
    /// on a real host or in CI — those environments get the full
    /// coverage, the degraded one skips rather than fails. `None` when
    /// absent or unusable.
    fn which_ssh_keygen() -> Option<String> {
        if let Ok(pin) = std::env::var("MYSBX_SSH_KEYGEN") {
            if !pin.is_empty() {
                return Some(pin);
            }
        }
        let path = std::env::var_os("PATH")?;
        let candidate = std::env::split_paths(&path)
            .map(|dir| dir.join("ssh-keygen"))
            .find(|c| c.is_file())?;
        let probe = std::process::Command::new(&candidate)
            .args(["-t", "ed25519", "-N", "", "-C", "probe", "-f"])
            .arg(
                std::env::temp_dir().join(format!("mysbx-ssh-keygen-probe-{}", std::process::id())),
            )
            .stdin(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .output()
            .ok()?;
        if !probe.status.success() {
            return None;
        }
        let _ = std::fs::remove_file(
            std::env::temp_dir().join(format!("mysbx-ssh-keygen-probe-{}", std::process::id())),
        );
        let _ = std::fs::remove_file(
            std::env::temp_dir().join(format!("mysbx-ssh-keygen-probe-{}.pub", std::process::id())),
        );
        Some(candidate.to_string_lossy().into_owned())
    }

    #[test]
    fn ssh_key_is_created_on_first_run_and_skipped_afterwards() {
        let Some((repo, state, keygen)) = ssh_key_fixture("create") else {
            return;
        };
        let dir = state.join(".ssh");
        // First run: created, 0600 private, 0644 public, ed25519.
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        assert!(dir.join("id_ed25519").is_file());
        assert!(dir.join("id_ed25519.pub").is_file());
        use std::os::unix::fs::PermissionsExt;
        let mode = dir
            .join("id_ed25519")
            .metadata()
            .unwrap()
            .permissions()
            .mode()
            & 0o777;
        assert_eq!(mode, 0o600, "the private key must be 0600");
        let pub_line = std::fs::read_to_string(dir.join("id_ed25519.pub")).unwrap();
        assert!(
            pub_line.starts_with("ssh-ed25519 "),
            "not an ed25519 key: {pub_line}"
        );
        // The private half never carries a passphrase (it must be
        // usable inside the sandbox without an agent).
        let probe = std::process::Command::new(&keygen)
            .args(["-y", "-f"])
            .arg(dir.join("id_ed25519"))
            .output()
            .unwrap();
        assert!(probe.status.success(), "the key is not passphrase-less");

        // Second run: left untouched — the same key, Present.
        let before = std::fs::read(dir.join("id_ed25519")).unwrap();
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Present
        );
        assert_eq!(std::fs::read(dir.join("id_ed25519")).unwrap(), before);

        let _ = std::fs::remove_dir_all(repo.root.parent().unwrap());
    }

    #[test]
    fn ssh_key_an_operator_provided_pair_is_never_overwritten() {
        let Some((repo, state, keygen)) = ssh_key_fixture("manual") else {
            return;
        };
        let dir = state.join(".ssh");
        std::fs::create_dir_all(&dir).unwrap();
        // A manually placed pair: exactly the acceptance case — a
        // key the operator dropped in keeps its bytes, run after run.
        std::fs::write(dir.join("id_ed25519"), "not a real key but present\n").unwrap();
        std::fs::write(
            dir.join("id_ed25519.pub"),
            "ssh-ed25519 AAAA operator@host\n",
        )
        .unwrap();
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Present
        );
        assert_eq!(
            std::fs::read_to_string(dir.join("id_ed25519")).unwrap(),
            "not a real key but present\n"
        );
        assert_eq!(
            std::fs::read_to_string(dir.join("id_ed25519.pub")).unwrap(),
            "ssh-ed25519 AAAA operator@host\n"
        );

        let _ = std::fs::remove_dir_all(repo.root.parent().unwrap());
    }

    #[test]
    fn ssh_key_is_recreated_after_deletion_and_after_corruption() {
        let Some((repo, state, keygen)) = ssh_key_fixture("recreate") else {
            return;
        };
        let dir = state.join(".ssh");
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        let first = std::fs::read(dir.join("id_ed25519")).unwrap();

        // Delete the WHOLE pair: recreated, and it is a DIFFERENT key.
        std::fs::remove_file(dir.join("id_ed25519")).unwrap();
        std::fs::remove_file(dir.join("id_ed25519.pub")).unwrap();
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        let second = std::fs::read(dir.join("id_ed25519")).unwrap();
        assert_ne!(first, second, "the recreated key must be a fresh one");
        assert!(dir.join("id_ed25519.pub").is_file());

        // A corrupt private key with a valid-looking pub half: the
        // pair is unusable, the run regenerates it.
        std::fs::write(dir.join("id_ed25519"), "garbage\n").unwrap();
        std::fs::remove_file(dir.join("id_ed25519.pub")).unwrap();
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        let third = std::fs::read(dir.join("id_ed25519")).unwrap();
        assert_ne!(second, third);
        let pub_line = std::fs::read_to_string(dir.join("id_ed25519.pub")).unwrap();
        assert!(pub_line.starts_with("ssh-ed25519 "));

        let _ = std::fs::remove_dir_all(repo.root.parent().unwrap());
    }

    #[test]
    fn ssh_key_a_missing_pub_half_is_rederived_from_the_private_key() {
        let Some((repo, state, keygen)) = ssh_key_fixture("rederive") else {
            return;
        };
        let dir = state.join(".ssh");
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        let private = std::fs::read(dir.join("id_ed25519")).unwrap();
        // Only the pub half deleted: the private key must stay
        // byte-identical (it may be the key an operator registered
        // elsewhere) — the pub half is re-derived from it.
        std::fs::remove_file(dir.join("id_ed25519.pub")).unwrap();
        assert_eq!(
            ensure_ssh_key(&repo, &state, &keygen).unwrap(),
            SshKeyOutcome::Created
        );
        assert_eq!(std::fs::read(dir.join("id_ed25519")).unwrap(), private);
        let pub_line = std::fs::read_to_string(dir.join("id_ed25519.pub")).unwrap();
        assert!(pub_line.starts_with("ssh-ed25519 "));

        let _ = std::fs::remove_dir_all(repo.root.parent().unwrap());
    }

    #[test]
    fn ssh_key_refuses_a_symlink_planted_in_the_state_tree() {
        let Some((repo, state, keygen)) = ssh_key_fixture("symlink") else {
            return;
        };
        std::fs::create_dir_all(&state).unwrap();
        let _ = std::os::unix::fs::symlink("/etc", state.join(".ssh"));
        let err = ensure_ssh_key(&repo, &state, &keygen).unwrap_err();
        assert!(err.contains("symlink"), "{err}");

        let _ = std::fs::remove_dir_all(repo.root.parent().unwrap());
    }

    #[test]
    fn help_and_version_succeed() {
        assert_eq!(run(vec!["--help".into()]), 0);
        assert_eq!(run(vec!["--version".into()]), 0);
        assert_eq!(run(vec!["-h".into()]), 0);
        assert_eq!(run(vec!["-V".into()]), 0);
    }

    #[test]
    fn unknown_command_fails() {
        assert_eq!(run(vec!["nope".into()]), 2);
        // The global flags do not make an unknown verb acceptable.
        assert_eq!(run(vec!["--dry-run".into(), "nope".into()]), 2);
        assert_eq!(run(vec!["--verbose".into(), "nope".into()]), 2);
    }

    #[test]
    fn global_flags_parse_in_any_order_but_never_twice() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };
        let args = s(&["--verbose", "--dry-run", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(
            flags,
            Flags {
                dry_run: true,
                verbose: true,
                multiplexer: None,
                agent: None,
                backend: None,
                cpus: None,
                memory: None,
                pids_limit: None,
                nested_virt: None,
                store: None,
                ro: Vec::new(),
                rw: Vec::new(),
                timeout: None,
                result: false,
                session: None,
                sidecar: None,
                config: None,
                accept_repo_config: false,
                detach: false,
                detachable: false,
            }
        );
        assert_eq!(rest, &s(&["run"])[..]);

        // cli.md D30: the `--sidecar` override parses like the other
        // run-scoped flags — value consumed with the flag, the verb
        // left in `rest`; a `~` that is not the `~/` prefix is
        // refused here, repeats are refused here.
        let args = s(&["--sidecar", "/elsewhere", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.sidecar.as_deref(), Some("/elsewhere"));
        assert_eq!(rest, &s(&["run"])[..]);
        assert_eq!(split_global_flags(&s(&["--sidecar"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--sidecar", ""])), Err(2));
        assert_eq!(split_global_flags(&s(&["--sidecar", "~"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--sidecar", "~user/x"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--sidecar", "/a", "--sidecar", "/b"])),
            Err(2)
        );

        // cli.md D31: the `--config` override parses like `--sidecar`
        // (D30) — the same three path spellings, the same `~`
        // refusal, the same repeat refusal, the verb left in `rest`.
        let args = s(&["--config", "/elsewhere/config.toml", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.config.as_deref(), Some("/elsewhere/config.toml"));
        assert_eq!(rest, &s(&["run"])[..]);
        assert_eq!(split_global_flags(&s(&["--config"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--config", ""])), Err(2));
        assert_eq!(split_global_flags(&s(&["--config", "~"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--config", "~user/x"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--config", "/a", "--config", "/b"])),
            Err(2)
        );
        // One invocation, one sidecar layer: the two overrides compose,
        // never conflict — `--sidecar` moves the directory, `--config`
        // moves only the layer file.
        let args = s(&["--sidecar", "/s", "--config", "/c.toml", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.sidecar.as_deref(), Some("/s"));
        assert_eq!(flags.config.as_deref(), Some("/c.toml"));
        assert_eq!(rest, &s(&["run"])[..]);

        // The acceptance gate's flag (repoconfig): a bare boolean in
        // the same position as `--config`, the same repeat refusal.
        let args = s(&["--accept-repo-config", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert!(flags.accept_repo_config);
        assert_eq!(rest, &s(&["run"])[..]);
        assert_eq!(
            split_global_flags(&s(&["--accept-repo-config", "--accept-repo-config"])),
            Err(2)
        );

        let args = s(&["--dry-run", "--verbose"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert!(flags.dry_run && flags.verbose);
        assert!(rest.is_empty());

        // A flag-less argument list stops the loop immediately.
        let args = s(&["init"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags, Flags::default());
        assert_eq!(rest, &s(&["init"])[..]);

        // Repeats are usage errors, per flag.
        assert_eq!(split_global_flags(&s(&["--verbose", "--verbose"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--dry-run", "--dry-run"])), Err(2));
    }

    // The `--multiplexer` flag (cli.md D14): it parses with the same
    // position rule as the other global flags, its value is validated
    // against the closed set of the config key, and a repeat or a
    // missing value is the same usage error a repeated `--verbose` is.
    #[test]
    fn multiplexer_flag_parses_overrides_and_rejects_bad_values() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Every accepted spelling parses, including `none`.
        for (text, want) in [
            ("tmux", config::Multiplexer::Tmux),
            ("workmux", config::Multiplexer::Workmux),
            ("herdr", config::Multiplexer::Herdr),
            ("aoe", config::Multiplexer::Aoe),
            ("orca", config::Multiplexer::Orca),
            ("none", config::Multiplexer::None),
        ] {
            let args = s(&["--multiplexer", text, "--dry-run"]);
            let (flags, rest) = split_global_flags(&args).unwrap();
            assert_eq!(flags.multiplexer, Some(want), "`{text}`");
            assert!(flags.dry_run);
            assert!(rest.is_empty(), "`{text}`");
        }

        // An unknown spelling is a usage error, with the set named.
        let code = split_global_flags(&s(&["--multiplexer", "screen"])).unwrap_err();
        assert_eq!(code, 2);

        // A missing value is a usage error, not a `Multiplexer::None`.
        assert_eq!(split_global_flags(&s(&["--multiplexer"])), Err(2));

        // Repeats are usage errors, like the other flags.
        assert_eq!(
            split_global_flags(&s(&["--multiplexer", "tmux", "--multiplexer", "tmux"])),
            Err(2)
        );

        // The flag does not make an unknown verb acceptable, and never
        // applies to one (D14: bare form and nothing else).
        assert_eq!(
            run(vec!["--multiplexer".into(), "tmux".into(), "nope".into()]),
            2
        );
        assert_eq!(
            run(vec!["--multiplexer".into(), "tmux".into(), "init".into()]),
            2
        );
        assert_eq!(
            run(vec!["--multiplexer".into(), "tmux".into(), "edit".into()]),
            2
        );
        assert_eq!(
            run(vec!["--multiplexer".into(), "tmux".into(), "help".into()]),
            2
        );
        // And `run` never starts a session (D11), so it rejects the
        // combination instead of silently ignoring the flag.
        assert_eq!(
            run(vec!["run".into(), "--multiplexer".into(), "tmux".into()]),
            2
        );
    }

    // The `--backend` flag (cli.md D18, bd myconfig-veg): parsed in
    // both positions like every run-scoped flag, its repeat and
    // missing-value refusals are usage errors like the other flags',
    // and the flag is refused with every verb except `run`.
    #[test]
    fn backend_flag_parses_positions_and_rejects_misuse() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Both backends parse from the pre-verb position; the VALUE is
        // deliberately NOT validated here (the pipeline's step 4 owns
        // the accepted set, cli.md D18).
        for text in [
            "bubblewrap",
            "podman-gvisor",
            "podman-krun",
            "something-else",
        ] {
            let args = s(&["--backend", text, "--dry-run"]);
            let (flags, rest) = split_global_flags(&args).unwrap();
            assert_eq!(flags.backend.as_deref(), Some(text), "`{text}`");
            assert!(flags.dry_run);
            assert!(rest.is_empty(), "`{text}`");
        }

        // A missing value is a usage error, never a "keep configured".
        assert_eq!(split_global_flags(&s(&["--backend"])), Err(2));

        // Repeats are usage errors, like the other flags.
        assert_eq!(
            split_global_flags(&s(&["--backend", "bubblewrap", "--backend", "bubblewrap"])),
            Err(2)
        );

        // The flag has no verb it may accompany except `run`: the
        // dispatcher's guarded arm refuses it before the verb arm runs.
        for verb in [
            "init",
            "edit",
            "version",
            "help",
            "doctor",
            "podman-load-image",
            "gvisor-load-image",
        ] {
            let args = vec!["--backend".into(), "bubblewrap".into(), verb.into()];
            assert_eq!(run(args), 2, "{verb}");
        }
    }

    // bd myconfig-6tt: the `--<mux>` and `--<backend>` shorthands —
    // pure aliases into the SAME `Flags` fields, with a one-run
    // conflict rule naming both spellings.
    #[test]
    fn mux_shorthands_parse_into_the_same_field() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Every accepted shorthand parses, including `--none`, and
        // equals its long form — the SAME `Flags::multiplexer`.
        for (text, want) in [
            ("--tmux", config::Multiplexer::Tmux),
            ("--workmux", config::Multiplexer::Workmux),
            ("--herdr", config::Multiplexer::Herdr),
            ("--aoe", config::Multiplexer::Aoe),
            ("--orca", config::Multiplexer::Orca),
            ("--none", config::Multiplexer::None),
        ] {
            let args = s(&[text, "--dry-run"]);
            let (flags, rest) = split_global_flags(&args).unwrap();
            assert_eq!(flags.multiplexer, Some(want), "`{text}`");
            assert!(flags.dry_run);
            assert!(rest.is_empty(), "`{text}`");

            // The shorthand and its long form produce the SAME
            // flags — pure alias, nothing else changes.
            let long = s(&["--multiplexer", &text[2..], "--dry-run"]);
            let (long_flags, _) = split_global_flags(&long).unwrap();
            assert_eq!(flags, long_flags, "`{text}`");
        }

        // The one-run rule: two shorthands, or a shorthand and its
        // long form, are usage errors in either order.
        assert_eq!(split_global_flags(&s(&["--tmux", "--none"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--none", "--tmux"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--multiplexer", "tmux", "--none"])),
            Err(2)
        );
        assert_eq!(
            split_global_flags(&s(&["--none", "--multiplexer", "tmux"])),
            Err(2)
        );

        // The shorthand does not make an unknown verb acceptable
        // (D14: bare form and nothing else).
        assert_eq!(run(vec!["--herdr".into(), "nope".into()]), 2);
        assert_eq!(run(vec!["--herdr".into(), "init".into()]), 2);
        // And `run` never starts a session (D11), so it rejects the
        // shorthand like it rejects the long form.
        assert_eq!(run(vec!["run".into(), "--herdr".into()]), 2);
    }

    // bd myconfig-6tt: the backend shorthands — the same alias and
    // conflict rules against `Flags::backend`, iterating the same
    // closed set the pipeline enforces.
    #[test]
    fn backend_shorthands_parse_into_the_same_field() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        for text in doctor::BACKENDS {
            let shorthand = format!("--{text}");
            let args = s(&[&shorthand, "--dry-run"]);
            let (flags, rest) = split_global_flags(&args).unwrap();
            assert_eq!(flags.backend.as_deref(), Some(*text), "`{shorthand}`");
            assert!(flags.dry_run);
            assert!(rest.is_empty(), "`{shorthand}`");

            // The shorthand and its long form produce the SAME
            // flags — pure alias, nothing else changes.
            let long = s(&["--backend", text, "--dry-run"]);
            let (long_flags, _) = split_global_flags(&long).unwrap();
            assert_eq!(flags, long_flags, "`{shorthand}`");
        }

        // The one-run rule across spellings, in either order.
        assert_eq!(split_global_flags(&s(&["--bubblewrap", "--nono"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--nono", "--bubblewrap"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--backend", "bubblewrap", "--nono"])),
            Err(2)
        );
        assert_eq!(
            split_global_flags(&s(&["--nono", "--backend", "bubblewrap"])),
            Err(2)
        );

        // The same position rules as the long form (D18): refused
        // with every verb except `run`, accepted after the verb.
        for verb in ["init", "edit", "version", "help", "status"] {
            let args = vec!["--nono".into(), verb.into()];
            assert_eq!(run(args), 2, "{verb}");
        }
        // `run --nono -- CMD` is the same run as `run --backend nono`:
        // it reaches the pipeline (which fails later in this
        // synthetic environment, never at the parser).
        let code = run(s(&["run", "--nono", "--", "true"]));
        assert_ne!(code, 2, "the after-verb shorthand must reach the run");
        // And the cross-position conflict is still one usage error.
        assert_eq!(run(s(&["--nono", "run", "--backend", "bubblewrap"])), 2);
    }

    // The `--session` flag (workspace.md D1/D2): parsed in both
    // positions (before the verb and after `run`), the NAME grammar
    // validated at parse time, refused for every other verb — and
    // `--rw` in a clone run is a refused RUN (exit `70`, D4), not a
    // usage error: the command line is fine, the run it names
    // cannot happen.
    #[test]
    fn session_flag_parses_positions_grammar_and_verb_scoping() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Before the verb, bare form and `run` alike...
        let args = s(&["--session", "fix-1", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.session.as_deref(), Some("fix-1"));
        assert_eq!(rest, &s(&["run"])[..]);
        let args = s(&["--session", "fix-1"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.session.as_deref(), Some("fix-1"));
        assert!(rest.is_empty());
        // ...and in any order with the other global flags.
        let (flags, _rest) =
            split_global_flags(&s(&["--dry-run", "--session", "fix-1", "--verbose"])).unwrap();
        assert_eq!(flags.session.as_deref(), Some("fix-1"));
        assert!(flags.dry_run && flags.verbose);

        // The grammar of D2, refused at parse time (exit `2`): the
        // NAME becomes a path component under the sidecar, so no
        // spelling that could ever escape `clones/` is accepted.
        for bad in [
            "",
            ".",
            "..",
            "-x",
            "_x",
            "a/b",
            "../evil",
            "a b",
            "ä",
            "a\n",
            "012345678901234567890123456789012345678901234567890123456789012345",
        ] {
            assert_eq!(
                split_global_flags(&s(&["--session", bad])),
                Err(2),
                "`{bad}` should be a usage error"
            );
        }
        // The longest valid name parses.
        let args = s(&["--session", &"a".repeat(64)]);
        let (flags, _) = split_global_flags(&args).unwrap();
        assert!(flags.session.is_some());

        // A missing value and a repeat are usage errors (D5/D8).
        assert_eq!(split_global_flags(&s(&["--session"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--session", "a", "--session", "a"])),
            Err(2)
        );

        // After the verb, `run` accepts it too (one position rule,
        // D10/D16) — the whole run form goes through `run()` here:
        // with a bad grammar the usage error fires before anything
        // else, and with a good one the run proceeds into the
        // pipeline (which fails later in this synthetic environment,
        // never at the parser).
        assert_eq!(run(s(&["run", "--session", "a/b", "--", "true"])), 2);
        assert_eq!(run(s(&["run", "--session"])), 2);
        assert_eq!(run(s(&["run", "--session", "a", "--session", "a"])), 2);

        // Every other verb refuses it, like every run-scoped flag.
        for args in [
            vec!["--session", "fix-1", "init"],
            vec!["--session", "fix-1", "edit"],
            vec!["--session", "fix-1", "gui"],
            vec!["--session", "fix-1", "version"],
            vec!["--session", "fix-1", "help"],
        ] {
            assert_eq!(run(s(&args)), 2, "{args:?}");
        }

        // The FULL first-verb spelling of D1 — `mysbx --session NAME
        // run ...` — is accepted: the dispatcher must not refuse a
        // session before `run` (a regression the e2e walk caught:
        // the run-scoped refusal arm matched `run` itself). With a
        // valid name the run proceeds into the pipeline, which fails
        // later in this synthetic environment — never with the
        // `is not valid with \`run\`` usage error.
        let code = run(s(&["--session", "fix-1", "run", "--", "true"]));
        assert_ne!(code, 2, "the before-verb spelling must reach the run");
    }

    // workspace.md D4: `--rw` in a clone run is a refused RUN — exit
    // `70`, naming the flag and the mode — never a silent downgrade.
    // The refusal fires at the top of the pipeline, before the repo
    // is even resolved, so the test needs no fixture.
    #[test]
    fn rw_is_refused_in_a_clone_run() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };
        // Both positions of both flags — the refusal is about the
        // combination, not the spelling.
        assert_eq!(run(s(&["--session", "fix-1", "--rw", "/tmp"])), 70);
        assert_eq!(
            run(s(&[
                "run",
                "--session",
                "fix-1",
                "--rw",
                "/tmp",
                "--",
                "true"
            ])),
            70
        );
        assert_eq!(run(s(&["--rw", "/tmp", "--session", "fix-1"])), 70);
        // `--ro` behaves as usual (D4): the run proceeds into the
        // pipeline (and fails there — this synthetic invocation has
        // no repo — with the infrastructure error, not a refusal of
        // the flags).
        let code = run(s(&["--session", "fix-1", "--ro", "/tmp"]));
        assert_ne!(code, 2, "--ro must not be a usage error in a clone run");
    }

    // The `--result`/`--timeout` flags (bd myconfig-0ql, the D8/D17
    // extension): parsed before the verb and after it for `run`, kept
    // in `Flags` like every other run-scoped flag, refused for every
    // other verb and for the bare form.
    #[test]
    fn result_and_timeout_flags_parse_and_are_run_scoped() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Before the verb...
        let args = s(&["--result", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert!(flags.result);
        assert_eq!(rest, &s(&["run"])[..]);
        // ...and after it, both spellings one run.
        let args = s(&["--timeout", "30", "run"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.timeout, Some(30));
        assert_eq!(rest, &s(&["run"])[..]);

        // Repeats are usage errors, a typo like every other flag (D5).
        assert_eq!(split_global_flags(&s(&["--result", "--result"])), Err(2));
        assert_eq!(
            split_global_flags(&s(&["--timeout", "30", "--timeout", "30"])),
            Err(2)
        );

        // A missing value and a non-positive or non-numeric one are
        // usage errors (D8: the command line is wrong).
        assert_eq!(split_global_flags(&s(&["--timeout"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--timeout", "0"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--timeout", "-5"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--timeout", "soon"])), Err(2));

        // Every verb but `run` refuses both, and the bare form (an
        // interactive shell) has no consumable outcome either.
        for args in [
            vec!["--result", "init"],
            vec!["--result", "edit"],
            vec!["--result", "gui"],
            vec!["--result", "version"],
            vec!["--result", "help"],
            vec!["--timeout", "30", "init"],
            vec!["--timeout", "30", "help"],
        ] {
            assert_eq!(run(s(&args)), 2, "{args:?}");
        }
        // The bare form too — with its own message naming the flags
        // as payload-run flags, not the generic verb refusal (there is
        // no verb to name).
        assert_eq!(run(s(&["--result"])), 2);
        assert_eq!(run(s(&["--timeout", "30"])), 2);

        // `--timeout` without `--result` is a usage error even WITH
        // `run`: a plain run ends in an exec, no budget can apply.
        assert_eq!(run(vec!["run".into(), "--timeout".into(), "30".into()]), 2);
        // ...and with a payload too — the refusal fires after the
        // command parses, so it is not shadowed by the missing-`--`
        // error.
        assert_eq!(
            run(vec![
                "run".into(),
                "--timeout".into(),
                "30".into(),
                "--".into(),
                "true".into()
            ]),
            2
        );
    }

    // The `--ro`/`--rw` additions (cli.md D16): value-taking, repeatable,
    // stored raw (the pipeline resolves them against `$HOME` and the
    // cwd), and refused with every verb but `run`.
    #[test]
    fn ro_rw_flags_parse_repeat_and_are_verb_scoped() {
        let s = |v: &[&str]| -> Vec<String> { v.iter().map(|x| (*x).to_string()).collect() };

        // Repeatable, in order, both flags interleaved with the others.
        let args = s(&["--ro", "/a", "--verbose", "--rw", "/b", "--ro", "/c"]);
        let (flags, rest) = split_global_flags(&args).unwrap();
        assert_eq!(flags.ro, s(&["/a", "/c"]));
        assert_eq!(flags.rw, s(&["/b"]));
        assert!(flags.verbose);
        assert!(rest.is_empty());

        // A missing value is a usage error.
        assert_eq!(split_global_flags(&s(&["--ro"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--rw"])), Err(2));

        // An empty or bare-`~` value is the parser's own refusal (the
        // same spellings the config parser rejects).
        assert_eq!(split_global_flags(&s(&["--ro", ""])), Err(2));
        assert_eq!(split_global_flags(&s(&["--rw", "~"])), Err(2));
        assert_eq!(split_global_flags(&s(&["--ro", "~user/x"])), Err(2));

        // Relative and `~/…` spellings parse — the pipeline resolves
        // them, so the parser must not reject what D8 defines.
        let (flags, _) = split_global_flags(&s(&["--ro", "rel/sub", "--rw", "~/cache"])).unwrap();
        assert_eq!(flags.ro, s(&["rel/sub"]));
        assert_eq!(flags.rw, s(&["~/cache"]));

        // Every verb but `run` refuses them.
        assert_eq!(run(vec!["--ro".into(), "/a".into(), "init".into()]), 2);
        assert_eq!(run(vec!["--rw".into(), "/a".into(), "edit".into()]), 2);
        assert_eq!(run(vec!["--ro".into(), "/a".into(), "gui".into()]), 2);
        assert_eq!(run(vec!["--ro".into(), "/a".into(), "help".into()]), 2);
        assert_eq!(run(vec!["--ro".into(), "/a".into(), "version".into()]), 2);
        // `run` accepts them after the verb; whether the run succeeds
        // depends on the repo (pinned end-to-end by the CLI tests).
    }

    // The guard-ordering property of the bare form (repo.rs): resolve-and-guard BEFORE anything
    // touches the filesystem, so a `$HOME`-resolved run never creates a
    // sidecar (`init`/`edit`) nor even reports a missing one (D13).
    // `run()` uses the real CWD and `$HOME`, so run it *from* a temp dir by
    // spawning a subprocess of the test binary — no: cheaper and still
    // faithful, call the pieces directly.
    #[test]
    fn bare_form_in_home_creates_no_sidecar() {
        let home = std::env::temp_dir().join(format!("mysbx-lib-test-home-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&home);
        std::fs::create_dir_all(&home).unwrap();

        // resolve() is the pure core of the bare form; it must reject the
        // home without any filesystem side effect.
        let e = repo::resolve(&home, Some(&home)).unwrap_err();
        assert!(matches!(e, repo::Error::HomeDir(_)), "{e}");

        // And the sidecar `mysbx init` would create does not exist,
        // i.e. nothing ran past the guard.
        let sidecar = {
            let mut name = home.as_os_str().to_owned();
            name.push(".mysbx");
            std::path::PathBuf::from(name)
        };
        assert!(!sidecar.exists());

        let _ = std::fs::remove_dir_all(&home);
    }

    // The explicit-init gate (cli.md D13): the message must name the
    // missing sidecar config (it lives outside the repo, so it cannot
    // be guessed) and the command that creates it. The CLI tests pin
    // the behaviour end to end; this pins the wording next to the
    // decision.
    #[test]
    fn the_uninitialized_error_names_the_path_and_the_command() {
        let base = std::env::temp_dir().join(format!("mysbx-lib-test-init-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        let root = base.join("repo");
        std::fs::create_dir_all(&root).unwrap();
        let sidecar = base.join("repo.mysbx");
        let repo = repo::Repo {
            root: root.clone(),
            sidecar: sidecar.clone(),
            git_dirs: Vec::new(),
            worktrees: None,
        };

        let msg = require_initialized_sidecar(&repo).unwrap_err();
        assert!(
            msg.contains(&sidecar.join("config.toml").display().to_string()),
            "{msg}"
        );
        assert!(msg.contains("mysbx init"), "{msg}");
        // Nothing was created by asking.
        assert!(!sidecar.exists());

        // A sidecar DIRECTORY alone is not an initialized repo; the
        // config file is.
        std::fs::create_dir_all(&sidecar).unwrap();
        assert!(require_initialized_sidecar(&repo).is_err());
        std::fs::write(sidecar.join("config.toml"), "").unwrap();
        assert!(require_initialized_sidecar(&repo).is_ok());

        let _ = std::fs::remove_dir_all(&base);
    }

    // ---- the in-repo config acceptance gate (repoconfig) ------------

    /// A scratch base dir with a repo config and a sidecar dir, for
    /// the gate tests: `<base>/repo/.mysbx/config.toml`,
    /// `<base>/repo.mysbx`.
    fn gate_scratch(
        name: &str,
        config_contents: &[u8],
    ) -> (std::path::PathBuf, std::path::PathBuf, std::path::PathBuf) {
        let base =
            std::env::temp_dir().join(format!("mysbx-lib-test-gate-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        let config = base.join("repo/.mysbx/config.toml");
        std::fs::create_dir_all(config.parent().unwrap()).unwrap();
        std::fs::write(&config, config_contents).unwrap();
        let sidecar = base.join("repo.mysbx");
        (base, config, sidecar)
    }

    #[test]
    fn gate_a_known_hash_passes_silently_and_writes_nothing() {
        let (base, config, sidecar) = gate_scratch("known", b"[env]\n");
        let hash = repoconfig::hash_repo_config(&config).unwrap();
        repoconfig::write_accepted(&sidecar, &hash).unwrap();

        let accepted = gate_repo_config(&base.join("repo"), &sidecar, false, false, false).unwrap();
        assert_eq!(accepted.as_deref(), Some(hash.as_str()));
        // The record is untouched — a known hash writes nothing.
        assert_eq!(
            repoconfig::read_accepted(&sidecar).as_deref(),
            Some(hash.as_str())
        );

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn gate_a_changed_hash_with_the_flag_records_the_new_hash() {
        let (base, config, sidecar) = gate_scratch("changed", b"[env]\n");
        let old = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
        repoconfig::write_accepted(&sidecar, old).unwrap();

        let accepted = gate_repo_config(&base.join("repo"), &sidecar, true, false, false).unwrap();
        let new_hash = repoconfig::hash_repo_config(&config).unwrap();
        assert_ne!(new_hash, old);
        assert_eq!(accepted.as_deref(), Some(new_hash.as_str()));
        assert_eq!(
            repoconfig::read_accepted(&sidecar).as_deref(),
            Some(new_hash.as_str())
        );

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn gate_dry_run_with_the_flag_writes_nothing() {
        let (base, _config, sidecar) = gate_scratch("dry-run", b"[env]\n");

        assert!(
            gate_repo_config(&base.join("repo"), &sidecar, true, true, false)
                .unwrap()
                .is_some()
        );
        // A dry run creates nothing: no record, the next real run
        // asks again.
        assert!(!sidecar.join(repoconfig::RECORD_FILE).exists());
        assert_eq!(repoconfig::read_accepted(&sidecar), None);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn gate_without_flag_and_without_tty_refuses() {
        let (base, config, sidecar) = gate_scratch("no-tty", b"[env]\n");

        let msg = gate_repo_config(&base.join("repo"), &sidecar, false, false, false).unwrap_err();
        assert!(msg.contains(&config.display().to_string()), "{msg}");
        assert!(msg.contains("--accept-repo-config"), "{msg}");
        assert_eq!(repoconfig::read_accepted(&sidecar), None);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn the_toctou_recheck_refuses_an_edit_between_the_two_reads() {
        // The gate's hash and the loader's re-hash bracket the read
        // window; an edit landing in it makes the two digests differ.
        // The race itself is passed in — the FIRST digest, the file
        // changed underneath, the SECOND digest — straight into the
        // re-check, so the branch needs no timing.
        let (base, config, _sidecar) = gate_scratch("toctou", b"backend = \"bubblewrap\"\n");
        let accepted = repoconfig::hash_repo_config(&config).unwrap();
        std::fs::write(
            &config,
            "backend = \"bubblewrap\"\n# edited in the window\n",
        )
        .unwrap();
        let now = repoconfig::hash_repo_config(&config).unwrap();
        assert_ne!(accepted, now, "the edit must change the digest");

        let msg = recheck_repo_config_hash(&config, &accepted, Ok(now.clone())).unwrap_err();
        assert!(msg.contains("changed during the run"), "{msg}");
        assert!(
            msg.contains(&accepted),
            "the refusal names both digests: {msg}"
        );
        assert!(msg.contains(&now), "the refusal names both digests: {msg}");
        assert!(msg.contains("re-run to accept it"), "{msg}");

        // The unchanged file passes the re-check; an unreadable one
        // refuses too — a file that vanished in the window is the same
        // story as one that changed.
        assert!(recheck_repo_config_hash(&config, &now, Ok(now.clone())).is_ok());
        let msg =
            recheck_repo_config_hash(&config, &now, Err("no such file".to_owned())).unwrap_err();
        assert!(msg.contains("can no longer be read"), "{msg}");

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn gate_an_absent_repo_config_passes_and_writes_nothing() {
        let base =
            std::env::temp_dir().join(format!("mysbx-lib-test-gate-absent-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        let config = base.join("repo/.mysbx/config.toml");
        std::fs::create_dir_all(config.parent().unwrap()).unwrap();
        let sidecar = base.join("repo.mysbx");

        // An absent file has nothing to accept: `None`, no re-check.
        assert_eq!(
            gate_repo_config(&base.join("repo"), &sidecar, false, false, false).unwrap(),
            None
        );
        assert!(!sidecar.exists());

        let _ = std::fs::remove_dir_all(&base);
    }

    // Usage pairing (cli.md D5): there is no derive macro keeping the
    // parser and usage.txt in sync, so this test is the guard — every
    // accepted verb and flag must appear in the help text, and editing one
    // without the other turns the suite red.
    #[test]
    fn usage_documents_every_accepted_flag_and_verb() {
        for token in [
            "run",
            "gui",
            "init",
            "edit",
            "version",
            "help",
            "status",
            "doctor",
            "tui",
            "--dry-run",
            "--verbose",
            "--multiplexer",
            "--agent",
            "--no-agent",
            "--backend",
            "--ro",
            "--rw",
            "--result",
            "--timeout",
            "--sidecar",
            "--config",
            "--accept-repo-config",
            "--help",
            "--version",
            "-h",
            "-V",
        ] {
            assert!(
                USAGE.contains(token),
                "usage.txt does not mention `{token}`"
            );
        }
    }

    // ---- trusted policy pathnames (review-4 item 1) --------------------

    /// A canonical temporary directory for the walker tests (the
    /// crate has no dependencies, and `/tmp` itself may be a symlink
    /// on some systems — canonicalize so the expected entries are
    /// spelled the way the walk records them).
    fn walk_tmpdir(name: &str) -> std::path::PathBuf {
        let dir =
            std::env::temp_dir().join(format!("mysbx-policy-walk-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::canonicalize(&dir).unwrap()
    }

    #[test]
    fn trusted_policy_guards_the_symlink_entry_and_its_target() {
        // The Home-Manager shape: `<dir>/config.toml` is a symlink to
        // an immutable store-like file. BOTH must be guarded — the
        // target because it is the policy, the entry because whoever
        // can replace it decides what the NEXT run reads.
        let base = walk_tmpdir("hm-symlink");
        let store = base.join("store");
        std::fs::create_dir_all(&store).unwrap();
        std::fs::write(store.join("config.toml"), "").unwrap();
        let dir = base.join("cfg");
        std::fs::create_dir_all(&dir).unwrap();
        let link = dir.join("config.toml");
        std::os::unix::fs::symlink(store.join("config.toml"), &link).unwrap();

        let p = trusted_policy(&link);
        assert_eq!(p.path, link);
        assert!(p.guarded.contains(&link), "{:?}", p.guarded);
        assert!(
            p.guarded.contains(&store.join("config.toml")),
            "{:?}",
            p.guarded
        );
        // The containing directory entry too: a writable parent can
        // rename it out of the way and put a new one in its place.
        assert!(p.guarded.contains(&dir), "{:?}", p.guarded);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn trusted_policy_guards_intermediate_symlinks() {
        // `<base>/link/config.toml` where `link -> real`: the
        // intermediate entry is recorded as the entry it is, and the
        // walk continues through its target.
        let base = walk_tmpdir("intermediate");
        let real = base.join("real");
        std::fs::create_dir_all(&real).unwrap();
        std::fs::write(real.join("config.toml"), "").unwrap();
        let link = base.join("link");
        std::os::unix::fs::symlink(&real, &link).unwrap();

        let p = trusted_policy(&link.join("config.toml"));
        assert!(p.guarded.contains(&link), "{:?}", p.guarded);
        assert!(
            p.guarded.contains(&real.join("config.toml")),
            "{:?}",
            p.guarded
        );
        // The final entry is spelled with its parents resolved — the
        // directory entry that actually exists on disk.
        assert!(p.guarded.contains(&real), "{:?}", p.guarded);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn trusted_policy_survives_a_symlink_loop() {
        // Fail-closed: a loop stops the FOLLOWING, never the
        // protection of the entries already walked.
        let base = walk_tmpdir("loop");
        let a = base.join("a");
        let b = base.join("b");
        std::os::unix::fs::symlink(&b, &a).unwrap();
        std::os::unix::fs::symlink(&a, &b).unwrap();

        let p = trusted_policy(&a);
        assert!(p.guarded.contains(&a), "{:?}", p.guarded);
        assert!(p.guarded.contains(&b), "{:?}", p.guarded);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn trusted_policy_of_a_plain_file_is_its_own_chain() {
        let base = walk_tmpdir("plain");
        let file = base.join("config.toml");
        std::fs::write(&file, "").unwrap();

        let p = trusted_policy(&file);
        assert!(p.guarded.contains(&file), "{:?}", p.guarded);
        assert!(p.guarded.contains(&base), "{:?}", p.guarded);
        // An unrelated sibling is NOT guarded: the protection stays
        // the pathname chain, not the whole filesystem.
        assert!(!p.guarded.contains(&base.join("other")), "{:?}", p.guarded);

        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn edit_rejects_arguments_and_the_global_flags() {
        // D12: `edit` takes nothing. The checks that need no repo run
        // first, so this is safe from the test's real CWD.
        assert_eq!(run(vec!["edit".into(), "--user".into()]), 2);
        assert_eq!(run(vec!["edit".into(), "/some/path".into()]), 2);
        // The global flags are not valid with `edit` either (there is
        // no run to report on, and nothing to dry-run).
        assert_eq!(run(vec!["--dry-run".into(), "edit".into()]), 2);
        assert_eq!(run(vec!["--verbose".into(), "edit".into()]), 2);
    }

    #[test]
    fn gui_rejects_the_global_flags_but_keeps_the_tail_verbatim() {
        // cli.md D15: `gui` builds the TERMINAL's argv, not the
        // sandbox's, so a `--dry-run` before the verb has nothing to
        // print and is a usage error — the inner mysbx is where flags
        // belong (`mysbx gui --dry-run` passes the tail verbatim and
        // the INNER invocation refuses it as the bare form's flag,
        // which is the honest error in the window).
        assert_eq!(run(vec!["--dry-run".into(), "gui".into()]), 2);
        assert_eq!(run(vec!["--verbose".into(), "gui".into()]), 2);
        // `--multiplexer` before the verb is the same refusal as every
        // other verb (D14): a flag the dispatcher parsed half of.
        // AFTER the verb it is the inner run's flag and passes through.
        assert_eq!(
            run(vec!["--multiplexer".into(), "tmux".into(), "gui".into()]),
            2
        );
        // The tail is NOT parsed (D4): flags, a `--`, a `run` — anything
        // can sit after `gui`. That acceptance lives in the cli.rs
        // subprocess suite with a pinned MYSBX_TERMINAL, because only a
        // spawned terminal (a stub, here) can show the tail reached it.
    }

    #[test]
    fn a_stale_socket_does_not_read_as_broker_readiness() {
        // The regression (bd myconfig-1012): the wait polls for the
        // socket's EXISTENCE, and an exec-mode run leaves its directory
        // (and socket) behind, so a later run on the SAME pid would see
        // the leftover and call the channel ready before the new broker
        // had bound anything. `start_egress_broker` therefore unlinks the
        // stale socket first; this drives the two halves directly: the
        // stale socket satisfies a bare existence check, and removing it
        // the way the spawn does makes the wait fail honestly.
        let dir = std::env::temp_dir().join(format!("mysbx-stale-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("create the dir");
        let socket = dir.join("litellm.sock");
        // A socket file left by "the previous run".
        let stale = std::os::unix::net::UnixListener::bind(&socket).expect("bind the stale socket");
        drop(stale);
        assert!(socket.exists(), "the fixture must leave a socket behind");

        // A broker child that never binds anything.
        let mut child = std::process::Command::new("/bin/sh")
            .args(["-c", "sleep 5"])
            .spawn()
            .expect("spawn a sleeping child");
        // WITH the leftover in place, the wait returns Ok immediately,
        // without the child ever having bound — the bug's exact mechanism.
        let bogus = wait_for_egress_socket(&socket, &mut child, std::time::Duration::from_secs(1));
        assert!(
            bogus.is_ok(),
            "documents the hazard: a leftover socket reads as ready"
        );

        // With the stale socket removed as the spawn now does, the same
        // wait cannot be fooled, and a dead broker is refused.
        let _ = std::fs::remove_file(&socket);
        let outcome =
            wait_for_egress_socket(&socket, &mut child, std::time::Duration::from_millis(200));
        assert!(
            outcome.is_err(),
            "without the stale socket the wait must not claim readiness"
        );
        let _ = child.kill();
        let _ = child.wait();
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn wait_for_egress_socket_reports_a_dead_broker() {
        // The wait watches the child while it polls, so a broker that
        // exits before binding ends the wait AT ONCE with its status
        // rather than burning the whole budget (docs/design/egress.md E5).
        let dir = std::env::temp_dir().join(format!("mysbx-wait-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("create the dir");
        let socket = dir.join("litellm.sock");
        let mut child = std::process::Command::new("/bin/sh")
            .args(["-c", "exit 3"])
            .spawn()
            .expect("spawn a child that exits");
        // Let it exit, so `try_wait` reports the status on the first poll.
        let _ = child.wait();
        let started = std::time::Instant::now();
        let outcome =
            wait_for_egress_socket(&socket, &mut child, std::time::Duration::from_secs(30));
        let elapsed = started.elapsed();
        let _ = std::fs::remove_dir_all(&dir);
        let err = outcome.expect_err("a dead broker must not read as ready");
        assert!(err.contains("exited"), "the refusal names the exit: {err}");
        assert!(
            elapsed < std::time::Duration::from_secs(5),
            "the wait must end on the child's exit, not the budget ({elapsed:?})"
        );
    }

    fn resolve_program_matches_execvp_rules() {
        // Owned so the OsStr borrows below stay alive for the calls.
        let bin = std::path::Path::new("/bin").as_os_str().to_owned();
        let no_then_bin = std::ffi::OsString::from("/nope:/bin");
        let crate_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .as_os_str()
            .to_owned();
        // A `/` makes it a path: no lookup, no rewrite — even when it does
        // not exist, so the spawn's error keeps the operator's spelling.
        assert_eq!(resolve_program_in("/bin/sh", None), "/bin/sh");
        assert_eq!(resolve_program_in("./relative", None), "./relative");
        assert_eq!(resolve_program_in("/nope/q1012", None), "/nope/q1012");
        // Without a PATH there is nothing to search.
        assert_eq!(resolve_program_in("bwrap", None), "bwrap");
        assert_eq!(resolve_program_in("", Some(&bin)), "");

        // A bare name resolves to the absolute executable.
        assert_eq!(
            resolve_program_in("sh", Some(&bin)),
            std::path::Path::new("/bin").join("sh").to_string_lossy()
        );
        // Search order: the FIRST hit wins.
        assert_eq!(
            resolve_program_in("sh", Some(&no_then_bin)),
            std::path::Path::new("/bin").join("sh").to_string_lossy()
        );
        // A non-executable file is skipped: the crate's Cargo.toml is not a
        // program, and a PATH entry pointing at a directory is no hit
        // either, so both fall through to the verbatim name.
        assert_eq!(
            resolve_program_in("Cargo.toml", Some(&crate_root)),
            "Cargo.toml"
        );
        assert_eq!(resolve_program_in("src", Some(&crate_root)), "src");
        // An unresolved name comes back VERBATIM.
        let missing = "mysbx-no-such-program-q1012";
        assert_eq!(resolve_program_in(missing, Some(&bin)), missing);
        // An empty element means the cwd; this deliberately does not search
        // it, so a file in the cwd is not found through it.
        let with_empty = std::env::join_paths([std::path::PathBuf::new()]).expect("valid PATH");
        assert_eq!(
            resolve_program_in("Cargo.toml", Some(with_empty.as_os_str())),
            "Cargo.toml"
        );
    }

    #[test]
    fn a_resolved_program_survives_the_cleared_environment() {
        // The regression this fix exists for (bd myconfig-q1012): a run
        // spawns its backend with `env_clear`, so a backend reachable only
        // through a PATH entry fails with ENOENT while the pre-resolved
        // path runs. glibc's `execvp` falls back to `/bin:/usr/bin` when
        // PATH is unset, which is why the fixture lives in a throwaway
        // directory: exactly the NixOS shape where a wrapper-only binary
        // sits in a profile directory outside that fallback.
        let dir = std::env::temp_dir().join(format!("mysbx-resolve-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("create the fixture dir");
        let program = dir.join("mysbx-q1012-fixture");
        std::fs::write(&program, "#!/bin/sh\nexit 0\n").expect("write the fixture");
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&program, std::fs::Permissions::from_mode(0o755))
                .expect("chmod the fixture");
        }

        // (a) Baseline: the name is NOT reachable from the default
        // fallback, so a bare name under `env_clear` fails. Asserting
        // this keeps the rest of the test from passing vacuously.
        let bare = std::process::Command::new("mysbx-q1012-fixture")
            .env_clear()
            .status();
        assert!(
            bare.is_err(),
            "the fixture must be unreachable by bare name without PATH: {bare:?}"
        );

        // (b) Resolved against a PATH that holds it, the same spawn works
        // under the same cleared environment.
        let resolved = resolve_program_in("mysbx-q1012-fixture", Some(dir.as_os_str()));
        assert_eq!(resolved, program.to_string_lossy());
        let ran = std::process::Command::new(&resolved).env_clear().status();
        assert!(
            ran.as_ref().is_ok_and(std::process::ExitStatus::success),
            "the resolved program must run under env_clear: {ran:?}"
        );

        let _ = std::fs::remove_dir_all(&dir);
    }

    fn editor_command_splits_arguments_and_refuses_a_blank_value() {
        // The env is process-global: this test owns both variables for
        // its duration and restores nothing else.
        let restore = |k: &str, v: Option<String>| match v {
            Some(v) => unsafe { std::env::set_var(k, v) },
            None => unsafe { std::env::remove_var(k) },
        };
        let old_editor = std::env::var("EDITOR").ok();
        let old_visual = std::env::var("VISUAL").ok();

        unsafe { std::env::set_var("EDITOR", "code --wait") };
        unsafe { std::env::remove_var("VISUAL") };
        assert_eq!(editor_command().unwrap(), vec!["code", "--wait"]);

        // `$EDITOR` wins over `$VISUAL`; an empty value counts as
        // unset, like every other variable mysbx reads.
        unsafe { std::env::set_var("VISUAL", "gvim") };
        assert_eq!(editor_command().unwrap(), vec!["code", "--wait"]);
        unsafe { std::env::set_var("EDITOR", "") };
        assert_eq!(editor_command().unwrap(), vec!["gvim"]);

        // Neither set: a runtime failure naming both, never a guessed
        // `vi` on a policy file.
        unsafe { std::env::remove_var("EDITOR") };
        unsafe { std::env::remove_var("VISUAL") };
        let e = editor_command().unwrap_err();
        assert!(e.contains("$EDITOR"), "{e}");
        assert!(e.contains("$VISUAL"), "{e}");

        // Whitespace only: set, but naming no program.
        unsafe { std::env::set_var("EDITOR", "   ") };
        let e = editor_command().unwrap_err();
        assert!(e.contains("blank"), "{e}");

        restore("EDITOR", old_editor);
        restore("VISUAL", old_visual);
    }

    // `run` without `--` and without a command is a usage error (`2`),
    // decided before any repo resolution — safe to call from the test's
    // real CWD.
    #[test]
    fn run_without_dashdash_is_a_usage_error() {
        assert_eq!(run(vec!["run".into()]), 2);
        assert_eq!(run(vec!["run".into(), "ls".into()]), 2);
        assert_eq!(run(vec!["run".into(), "--".into()]), 2);
        assert_eq!(run(vec!["run".into(), "--dry-run".into()]), 2);
        assert_eq!(run(vec!["run".into(), "--verbose".into()]), 2);
    }

    // ---- the sweep-before-read consolidation (docs/design/egress.md E7) --

    /// One consolidation fixture: an `egress/` root in the temp tree with
    /// a gone pid's `decisions.jsonl` (or absent/chmod 000, per the test),
    /// cleaned up by the caller.
    fn consolidation_root(name: &str) -> std::path::PathBuf {
        let dir = std::env::temp_dir().join(format!(
            "mysbx-consolidate-{name}-{}-{}",
            std::process::id(),
            format!("{:?}", std::thread::current().id())
        ));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("create the egress root");
        dir
    }

    #[test]
    fn the_sweep_merges_a_gone_pids_log_into_log_jsonl_before_removing_it() {
        // E7: a gone pid's directory is deleted only AFTER its lines are
        // in the durable `log.jsonl` — the per-run files are the write-
        // ahead buffers of that log, and a sweep without the merge
        // destroys the record `mysbx diagnose egress` reads (D29).
        let root = consolidation_root("merge");
        let gone = root.join("999999");
        std::fs::create_dir_all(&gone).expect("create the gone pid's dir");
        let line_a = r#"{"ts":1794583068,"pid":9671,"event":"listen","why":"upstream"}"#;
        let line_b = r#"{"ts":1794583069,"pid":9671,"event":"allow","why":"peer"}"#;
        std::fs::write(
            gone.join("decisions.jsonl"),
            format!("{line_a}\n{line_b}\n"),
        )
        .expect("write the gone pid's log");
        // A live pid's entry (this test's own pid) and a non-pid entry:
        // neither is swept (the pid-probe and name-parse rules).
        let live = root.join(std::process::id().to_string());
        std::fs::create_dir_all(&live).expect("create the live pid's dir");
        std::fs::write(
            live.join("decisions.jsonl"),
            r#"{"ts":1,"pid":1,"event":"listen","why":"live"}"#.to_owned() + "\n",
        )
        .expect("write the live pid's log");
        let stranger = root.join("not-a-pid");
        std::fs::create_dir_all(&stranger).expect("create the non-pid entry");
        // The existing `log.jsonl` carries `line_a` ALREADY (a previous
        // sweep's work, or a merged crash-retried directory): the merge
        // must not append it twice.
        std::fs::write(root.join("log.jsonl"), format!("{line_a}\n"))
            .expect("write the existing log.jsonl");

        sweep_pid_dirs(&root);

        assert!(!gone.exists(), "the gone pid's directory must be removed");
        assert!(live.is_dir(), "the live pid's directory must survive");
        assert!(stranger.is_dir(), "the non-pid entry must survive");
        let merged =
            std::fs::read_to_string(root.join("log.jsonl")).expect("read the merged log.jsonl");
        assert_eq!(
            merged,
            format!("{line_a}\n{line_b}\n"),
            "every line exactly once, appended in file order"
        );

        // The second sweep is a no-op on the RETRY path: the gone
        // directory is re-created with the same lines (a crash after
        // a partial merge, or a sweep whose removal half failed), and
        // the dedupe must recognize every line as already-merged —
        // log.jsonl stays byte-identical.
        std::fs::create_dir_all(&gone).expect("re-create the gone pid's dir");
        std::fs::write(
            gone.join("decisions.jsonl"),
            format!("{line_a}\n{line_b}\n"),
        )
        .expect("rewrite the gone pid's log");
        sweep_pid_dirs(&root);
        let again = std::fs::read_to_string(root.join("log.jsonl"))
            .expect("read the merged log.jsonl again");
        assert_eq!(
            merged, again,
            "re-sweeping a re-created twin must leave log.jsonl byte-identical"
        );
        assert!(
            !gone.exists(),
            "the re-created twin is swept again after the no-op merge"
        );
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn the_merge_never_glues_onto_an_unterminated_log_jsonl() {
        // E7: a crash mid-append can leave `log.jsonl` without its
        // trailing newline. The merge must not append straight onto
        // that partial line (two records would glue into one the
        // reader can never split) — it prepends a guard newline, and
        // the partial line's bytes stay untouched (no repair, E7).
        let root = consolidation_root("unterminated");
        let gone = root.join("999999");
        std::fs::create_dir_all(&gone).expect("create the gone pid's dir");
        let line = r#"{"ts":1794583070,"pid":9672,"event":"deny","why":"peer"}"#;
        std::fs::write(gone.join("decisions.jsonl"), line.to_owned() + "\n")
            .expect("write the gone pid's log");
        std::fs::write(
            root.join("log.jsonl"),
            r#"{"ts":1794583000,"pid":1,"event":"listen"#,
        )
        .expect("write an unterminated partial line");

        sweep_pid_dirs(&root);

        let merged =
            std::fs::read_to_string(root.join("log.jsonl")).expect("read the merged log.jsonl");
        let mut lines = merged.lines();
        assert_eq!(
            lines.next(),
            Some(r#"{"ts":1794583000,"pid":1,"event":"listen"#),
            "the partial line's bytes stay untouched"
        );
        assert_eq!(
            lines.next(),
            Some(line),
            "the fresh line is a line of its own, not glued onto the partial one"
        );
        assert_eq!(lines.next(), None, "nothing else was appended");
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn the_sweep_retries_a_directory_whose_log_it_could_not_merge() {
        // E7: a gone pid's directory whose `decisions.jsonl` cannot be
        // read survives the sweep — deleting it would lose the log for
        // good — and the sweep itself does not fail the run.
        //
        // The premise (a 0000 file cannot be read) is false for root:
        // DAC does not bind root, so the sweep MERGES the file and
        // removes the directory. Skip when the suite runs as root —
        // the mysbx-tests check runs as a build user, but a local
        // `cargo test` as root must not report a phantom failure.
        if unsafe { libc_geteuid() } == 0 {
            return;
        }
        let root = consolidation_root("unreadable");
        let gone = root.join("999999");
        std::fs::create_dir_all(&gone).expect("create the gone pid's dir");
        let log = gone.join("decisions.jsonl");
        std::fs::write(&log, "irrelevant, never read\n").expect("write the log");
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&log, std::fs::Permissions::from_mode(0o000))
                .expect("chmod the log unreadable");
        }
        std::fs::write(root.join("log.jsonl"), "").expect("create the durable log");

        sweep_pid_dirs(&root);

        assert!(gone.is_dir(), "the unreadable directory must survive");
        assert_eq!(
            std::fs::read_to_string(root.join("log.jsonl")).expect("read the durable log"),
            "",
            "nothing was merged from a file the sweep could not read"
        );
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn log_jsonl_is_created_owner_only() {
        // E7: `log.jsonl` names peers and runs like the per-run
        // `DecisionLog` file, so it is 0600 at creation.
        let root = consolidation_root("mode");
        let gone = root.join("999999");
        std::fs::create_dir_all(&gone).expect("create the gone pid's dir");
        std::fs::write(
            gone.join("decisions.jsonl"),
            r#"{"ts":1,"pid":9671,"event":"listen","why":""}"#.to_owned() + "\n",
        )
        .expect("write the gone pid's log");

        sweep_pid_dirs(&root);

        {
            use std::os::unix::fs::MetadataExt;
            let mode = std::fs::metadata(root.join("log.jsonl"))
                .expect("log.jsonl exists after the sweep")
                .mode()
                & 0o777;
            assert_eq!(mode, 0o600, "log.jsonl must be created 0600");
        }
        let _ = std::fs::remove_dir_all(&root);
    }

    // ---- the waypipe channel's host half (docs/design/config.md D18) ----

    /// A fake "client": a `sleep` child stands in for the spawned
    /// waypipe client — [`wait_for_waypipe_socket`] only watches it
    /// and polls the path.
    fn fake_child() -> std::process::Child {
        std::process::Command::new("sleep")
            .arg("30")
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .stdin(std::process::Stdio::null())
            .spawn()
            .expect("cannot spawn the sleep stand-in")
    }

    #[test]
    fn the_socket_wait_ends_when_the_socket_appears() {
        // A listening unix socket created by the TEST (std has
        // UnixListener) is exactly the file the real client creates —
        // the wait ends the moment the path exists, well within the
        // budget.
        let dir = std::env::temp_dir().join(format!(
            "mysbx-wait-socket-{}-{:?}",
            std::process::id(),
            std::thread::current().id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let socket = dir.join("waypipe.sock");
        let listener = std::os::unix::net::UnixListener::bind(&socket).unwrap();
        let mut child = fake_child();
        wait_for_waypipe_socket(&socket, &mut child, std::time::Duration::from_secs(5))
            .expect("the socket exists — the wait must end");
        let _ = child.kill();
        let _ = child.wait();
        drop(listener);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn the_socket_wait_fails_fast_when_the_client_dies() {
        // A client that exits before creating the socket must not be
        // polled for the full budget — the wait ends at its death.
        let dir = std::env::temp_dir().join(format!(
            "mysbx-wait-dead-{}-{:?}",
            std::process::id(),
            std::thread::current().id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let socket = dir.join("waypipe.sock");
        let mut child = std::process::Command::new("true")
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .stdin(std::process::Stdio::null())
            .spawn()
            .expect("cannot spawn the dying stand-in");
        let started = std::time::Instant::now();
        let err = wait_for_waypipe_socket(&socket, &mut child, std::time::Duration::from_secs(60))
            .expect_err("the dead child must end the wait");
        assert!(
            started.elapsed() < std::time::Duration::from_secs(10),
            "the wait must fail fast, not burn the budget: {err}"
        );
        assert!(err.contains("exited before creating"), "{err}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn the_socket_wait_times_out_when_nothing_appears() {
        // Nothing creates the socket and the child lives on: the
        // budget ends the wait with the path named.
        let dir = std::env::temp_dir().join(format!(
            "mysbx-wait-timeout-{}-{:?}",
            std::process::id(),
            std::thread::current().id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let socket = dir.join("waypipe.sock");
        let mut child = fake_child();
        let err =
            wait_for_waypipe_socket(&socket, &mut child, std::time::Duration::from_millis(150))
                .expect_err("a living client and no socket must time out");
        assert!(err.contains("did not create"), "{err}");
        assert!(err.contains("waypipe.sock"), "{err}");
        let _ = child.kill();
        let _ = child.wait();
        let _ = std::fs::remove_dir_all(&dir);
    }
}

#[cfg(test)]
mod final_message_tests {
    use super::*;

    #[test]
    fn the_gui_command_wraps_mysbx_in_a_shell_that_prints_the_closing_message() {
        // cli.md D15: the terminal's command is `SHELL -c SCRIPT MYSBX
        // ARG...` — the shell is the wrapper's `MYSBX_GUI_SHELL` pin, `$0`
        // of the script is the inner mysbx (absolute, current_exe), and
        // the tail is passed verbatim behind it.
        let argv = gui_final_message_argv(
            "/synth/bin/sh",
            "/synth/store/mysbx/bin/mysbx",
            &["--multiplexer".to_owned(), "herdr".to_owned()],
        );
        assert_eq!(argv[0], "/synth/bin/sh");
        assert_eq!(argv[1], "-c");
        assert_eq!(argv[2], GUI_FINAL_MESSAGE_SCRIPT);
        assert_eq!(argv[3], "/synth/store/mysbx/bin/mysbx");
        assert_eq!(argv[4], "--multiplexer");
        assert_eq!(argv[5], "herdr");
        assert_eq!(argv.len(), 6);
    }

    #[test]
    fn the_closing_message_names_the_exit_status_and_keeps_it() {
        // The script is the whole contract of the closing message: a
        // successful run says so, a failed one names its status, and the
        // inner status is re-exited either way — the terminal's code
        // stays the run's.
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("\"$0\" \"$@\""));
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("status=$?"));
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("finished successfully"));
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("finished with status %s"));
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("exit \"$status\""));
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("can be closed"));
    }

    #[test]
    fn the_closing_message_script_is_posix_not_fish() {
        // The script runs in the `MYSBX_GUI_SHELL` pin, a POSIX `sh`.
        // `status=$?` is exactly what fish rejects (`Unsupported use of
        // '='`), so a payload shell must never be substituted here — the
        // assertion guards the two pins against being merged again.
        assert!(GUI_FINAL_MESSAGE_SCRIPT.contains("status=$?"));
        assert!(!GUI_FINAL_MESSAGE_SCRIPT.contains("set status"));
    }

    // ---- the deny-scan walk (config.md D37, bd myconfig-f852) --------

    #[test]
    fn deny_scan_shape_covers_the_curated_names_and_extensions() {
        for name in [
            ".envrc",
            ".env",
            ".env.local",
            ".env.production",
            ".netrc",
            ".npmrc",
            ".pgpass",
            ".pypirc",
            "credentials.toml",
            "id_rsa",
            "id_ed25519",
            "server.pem",
            "server.KEY",
            "bundle.p12",
            "bundle.pfx",
        ] {
            assert!(deny_scan_shaped(name), "{name} must be deny-scan-shaped");
        }
        for name in [
            "README.md",
            "environment.ts",
            "id_rsa.txt",
            "pempty",
            "Cargo.toml",
        ] {
            assert!(
                !deny_scan_shaped(name),
                "{name} must NOT be deny-scan-shaped"
            );
        }
    }

    #[test]
    fn deny_scan_walk_reports_unmasked_credential_shaped_files() {
        // The walk is REPORT-ONLY (config.md D37): one host-side
        // shallow walk of the ro mount sources and the workspace
        // root, collecting dotenv/credential-shaped files. A MASKED
        // workspace path is the policy doing its job — not a finding,
        // and a masked DIRECTORY covers every shaped file INSIDE it
        // (the comparison is path-based, like mask-wins-over-protect:
        // a masked `.aws/` swallows `.aws/credentials`, not just its
        // own entry — the walk reports the gaps, not the coverage).
        // An rw mount is NOT walked (its grant is already writable,
        // the report says so) — only ro sources are.
        let base =
            std::env::temp_dir().join(format!("mysbx-denyscan-test-{}-walk", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        std::fs::create_dir_all(base.join("repo/.git")).unwrap();
        std::fs::write(base.join("repo/.env"), "X=1\n").unwrap();
        std::fs::write(base.join("repo/.envrc"), "use nix\n").unwrap();
        std::fs::write(base.join("repo/README.md"), "hi\n").unwrap();
        std::fs::create_dir_all(base.join("repo/data")).unwrap();
        std::fs::write(
            base.join("repo/data/server.pem")
                .with_file_name("server.pem"),
            "x",
        )
        .unwrap();
        std::fs::create_dir_all(base.join("repo/.aws")).unwrap();
        std::fs::write(base.join("repo/.aws/id_rsa"), "ssh-ed25519 x").unwrap();
        // A lookalike PREFIX sibling must still warn: the coverage
        // check is component-based ("{m}/"), not string-prefix — a
        // masked `.aws/` must not swallow `.awsx/id_rsa`.
        std::fs::create_dir_all(base.join("repo/.awsx")).unwrap();
        std::fs::write(base.join("repo/.awsx/id_rsa"), "ssh-ed25519 x").unwrap();
        let ro_source = base.join("granted-ro");
        std::fs::create_dir_all(ro_source.join("sub")).unwrap();
        std::fs::write(ro_source.join("sub/id_rsa"), "ssh-ed25519 x").unwrap();
        let rw_source = base.join("granted-rw");
        std::fs::create_dir_all(&rw_source).unwrap();
        std::fs::write(rw_source.join(".npmrc"), "// registry\n").unwrap();

        let merged = merge::Merged {
            backend: Some("bubblewrap".into()),
            network: crate::config::Network::Shared,
            nested_virt: false,
            mounts: vec![
                crate::config::Mount {
                    file: false,
                    path: ro_source.to_string_lossy().into_owned(),
                    dest: None,
                    mode: crate::config::Mode::Ro,
                    deny_paths: Vec::new(),
                },
                crate::config::Mount {
                    file: false,
                    path: rw_source.to_string_lossy().into_owned(),
                    dest: None,
                    mode: crate::config::Mode::Rw,
                    deny_paths: Vec::new(),
                },
            ],
            env: Default::default(),
            nix: Default::default(),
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
            masked: vec![".envrc".to_string(), ".aws/".to_string()],
            protected: Vec::new(),
            hygiene_default: false,
            multiplexer: crate::config::Multiplexer::None,
            display: crate::config::Display::Off,
        };
        let findings = deny_scan_walk(&merged, &base.join("repo"));
        let joined = findings.join("\n");
        // The unmasked .env in the workspace IS a finding; the masked
        // .envrc is NOT (the mask covers it), and neither is the
        // shaped file INSIDE the masked `.aws/` directory — a masked
        // tree produces no coverage noise.
        assert!(joined.contains(".env"), "{joined}");
        assert!(joined.contains("server.pem"), "{joined}");
        assert!(
            joined.contains("id_rsa"),
            "the ro source is walked: {joined}"
        );
        assert!(
            !joined.contains(".envrc"),
            "a masked path is no finding: {joined}"
        );
        assert!(
            !joined.contains(".aws/"),
            "a masked directory covers its shaped files: {joined}"
        );
        assert!(
            joined.contains(".awsx/id_rsa"),
            "a lookalike prefix sibling is NOT covered by the mask: {joined}"
        );
        assert!(
            !joined.contains(".npmrc"),
            "an rw source is not walked: {joined}"
        );
        assert!(!joined.contains("README.md"), "{joined}");
        std::fs::remove_dir_all(&base).unwrap();
    }
}
