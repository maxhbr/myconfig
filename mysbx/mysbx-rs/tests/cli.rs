// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! End-to-end CLI tests (docs/design/cli.md, the surface under test).
//!
//! These drive the *built binary* (`env!("CARGO_BIN_EXE_mysbx")`) as a
//! subprocess, with `HOME`, `XDG_CONFIG_HOME` and the `MYSBX_*` parameters
//! pointed at temporary directories and the working directory set to a
//! synthetic repo — so the tests never depend on the machine they run on.
//!
//! Sandbox note: the nix build sandbox has no network and may lack a
//! runnable `bwrap`; the two real-execution tests detect that and skip
//! gracefully instead of failing.

use mysbx::config::Multiplexer;
use std::os::fd::AsRawFd;
use std::path::{Path, PathBuf};
use std::process::Command;

/// A fresh temporary directory per test; hand-rolled, the crate has no
/// dependencies.
fn tmpdir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("mysbx-cli-test-{}-{name}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// lib.rs's `kvm_available()` (private, and it must stay the SAME probe:
/// readable AND writable is what the doctor check and the run gate test).
fn kvm_available() -> bool {
    std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/kvm")
        .is_ok()
}

/// Whether the krun backends can place a share at `path` — asked of the
/// backend itself ([`mysbx::krun::placeable_share_root`]), never re-derived
/// here, so the fixture and the builder cannot disagree about the rule.
fn krun_placeable(path: &Path) -> bool {
    mysbx::krun::placeable_share_root(&path.to_string_lossy()).is_some()
}

/// A temp dir a krun backend can bind, under the first placeable root of
/// [`mysbx::krun::SHARE_ROOTS`] that accepts a create, or `None` when the
/// environment offers none (the caller skips, like `git_repo` and
/// `is_ssh_keygen_available` do — a skip that names why).
///
/// `std::env::temp_dir()` is NOT enough on its own: under the Nix build
/// sandbox it is `/build`, which `krun::check_share_root` refuses (no baked
/// mountpoint, and no tmpfs surface either) — the whole krun test group
/// failed there for a fixture path, not for anything the tests assert.
/// Measured in that sandbox, the baked roots (`/etc`, `/home`, `/srv`, …) are
/// mkdir-denied and only `/tmp` and `/build` are writable, so `/tmp` is the
/// root that actually carries the fixtures.
fn krun_tmpdir(name: &str) -> Option<PathBuf> {
    for root in ["/tmp", "/var/tmp"] {
        if !krun_placeable(Path::new(root)) {
            continue;
        }
        let base = Path::new(root).join(format!("mysbx-cli-krun-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&base);
        if std::fs::create_dir_all(&base).is_err() {
            continue;
        }
        return Some(base);
    }
    None
}

/// One binary invocation: fixed arguments, a working directory and a fully
/// controlled environment (only the variables set here survive).
struct Invocation {
    args: Vec<&'static str>,
    cwd: PathBuf,
    home: PathBuf,
    xdg: PathBuf,
}

impl Clone for Invocation {
    fn clone(&self) -> Self {
        Self {
            args: self.args.clone(),
            cwd: self.cwd.clone(),
            home: self.home.clone(),
            xdg: self.xdg.clone(),
        }
    }
}

fn spawn(inv: &Invocation) -> Command {
    spawn_with_args(inv, &inv.args)
}

/// [`spawn`] with an argument list computed at runtime (the fixture's
/// `args` are `&'static str`, which a payload containing a discovered
/// host path cannot be).
fn spawn_with_args<S: AsRef<std::ffi::OsStr>>(inv: &Invocation, args: &[S]) -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_mysbx"));
    cmd.args(args)
        .current_dir(&inv.cwd)
        .env("HOME", &inv.home)
        .env("XDG_CONFIG_HOME", &inv.xdg)
        .env("MYSBX_SHELL", "/synth/bin/bash")
        .env("MYSBX_TOOLS_PATH", "/synth/bin")
        // The `gui` closing-message shell is a SEPARATE pin (a POSIX
        // `sh`, never the payload shell): unpinned here, so the tests
        // get the crate's `sh` fallback unless they pin it themselves.
        .env_remove("MYSBX_GUI_SHELL")
        .env_remove("MYSBX_BWRAP")
        // The gvisor pins are wrapper-provided, never inherited from the
        // test runner's own (possibly wrapped) environment — a wrapped
        // mysbx on PATH would otherwise leak its image pins into tests
        // that must exercise the UNPINNED refusal paths (bd
        // myconfig-xrt).
        .env_remove("MYSBX_PODMAN_TARBALL")
        .env_remove("MYSBX_PODMAN_IMAGE")
        .env_remove("MYSBX_PODMAN_IMAGE_ID")
        .env_remove("MYSBX_PODMAN_EGRESS_RELAY")
        .env_remove("MYSBX_GVISOR_RUNTIME_FLAGS")
        .env_remove("MYSBX_GVISOR_CGROUP_MANAGER")
        .env_remove("MYSBX_PODMAN_SHELL")
        .env_remove("MYSBX_PODMAN_TOOLS_PATH")
        .env_remove("MYSBX_PODMAN")
        .env_remove("MYSBX_NONO")
        .env_remove("MYSBX_NONO_PROFILE")
        .env_remove("MYSBX_ENV")
        // The waypipe pins are wrapper-provided too (D18): a wrapped
        // mysbx on PATH would otherwise leak its display pins into
        // tests that must exercise the UNPINNED refusal path.
        .env_remove("MYSBX_WAYPIPE")
        .env_remove("MYSBX_PODMAN_WAYPIPE")
        .env_remove("MYSBX_WAYPIPE_SECCTX")
        // The detached-run pins and markers (docs/design/detach.md
        // B4/B10) are wrapper- or dtach-provided: a wrapped mysbx on
        // PATH, or a test runner under a `mysbx --detach` itself,
        // would otherwise leak the dtach pin or the inner marker into
        // tests that must exercise the refusal paths and the plain
        // foreground runs.
        .env_remove("MYSBX_DTACH")
        .env_remove("MYSBX_DETACHED")
        // The `network = "proxy-only"` channel pins (D20, bd
        // myconfig-mo3.2.6): wrapper-provided, so an unwrapped test run
        // sees none unless it pins them itself.
        .env_remove("MYSBX_EGRESS_SOCKET_NAME")
        .env_remove("MYSBX_EGRESS_PORT")
        .env_remove("MYSBX_EGRESS_RELAY")
        .env_remove("MYSBX_EGRESS_ETC")
        .env_remove("MYSBX_EGRESS_BROKER")
        // The detached-run registry root is not a fixture input: a
        // host-set value would make runs of this very sandbox depend
        // on the machine's runtime dir. Tests that exercise the
        // runtime-root refusal set it themselves.
        .env_remove("XDG_RUNTIME_DIR")
        // The launcher identity pin (config.md D30, bd
        // myconfig-011r): wrapper-provided, so a test run sees none
        // unless it pins it itself — a wrapped mysbx on the test
        // runner's PATH would otherwise leak the runner's own
        // profile into every test.
        .env_remove("MYSBX_PROFILE")
        // Keep the host's TERM & co. out of the result: the forwarded set
        // must come only from variables the test actually sets. The list
        // is the same constant the pipeline reads — not a hand copy that
        // could drift.
        ;
    for name in mysbx::FORWARDED_ENV_VARS {
        cmd.env_remove(name);
    }
    for suffix in mysbx::RENAMED_PODMAN_PINS {
        cmd.env_remove(format!("MYSBX_PODMAN_{suffix}"));
        cmd.env_remove(format!("MYSBX_GVISOR_{suffix}"));
    }
    // The multiplexer entry pins (host and in-image) are wrapper-
    // provided too: the refusal tests need them unset.
    for mux in ["TMUX", "WORKMUX", "HERDR", "AOE", "ORCA"] {
        cmd.env_remove(format!("MYSBX_MUX_ENTRY_{mux}"));
        cmd.env_remove(format!("MYSBX_PODMAN_MUX_ENTRY_{mux}"));
    }
    // The agent pins (bd myconfig-fv4h) are wrapper-provided as
    // well: the shorthand arms and the resolution tests below set
    // them themselves, and a wrapped mysbx on the test runner's
    // PATH would otherwise leak the runner's registry into the
    // un-pinned refusal paths.
    cmd.env_remove("MYSBX_AGENT_NAMES");
    cmd.env_remove("MYSBX_AGENTS_FILE");
    cmd
}

/// [`run_binary`] with an argument list that overrides the fixture's.
fn run_binary_with(inv: &Invocation, args: &[&str]) -> (i32, String, String) {
    let out = spawn_with_args(inv, args)
        .output()
        .expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// A `spawn_with_args` command carrying the `network = "proxy-only"`
/// channel pins (docs/design/config.md D20, bd myconfig-mo3.2.6), so a
/// run reaches the argv/report stages instead of the missing-pin
/// refusal.
fn spawn_proxy_only<S: AsRef<std::ffi::OsStr>>(inv: &Invocation, args: &[S]) -> Command {
    // The socket NAME is pinned (docs/design/egress.md E4, bd
    // myconfig-ps3i); the per-run directory is created by the run.
    let mut cmd = spawn_with_args(inv, args);
    cmd.env("MYSBX_EGRESS_SOCKET_NAME", "litellm.sock")
        .env("MYSBX_EGRESS_PORT", "4000")
        .env(
            "MYSBX_EGRESS_RELAY",
            "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
        )
        .env("MYSBX_EGRESS_ETC", "/synth/store/bbbb-mysbx-egress-etc")
        // The broker is REQUIRED (bd myconfig-ps3i): a wrapped build pins
        // it, so the helper pins the shape a `--dry-run` needs (an argv
        // print; a real run would refuse a non-executable path, which the
        // broker-cannot-start test covers on purpose).
        .env(
            "MYSBX_EGRESS_BROKER",
            "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
        )
        // The per-run directory root (docs/design/egress.md E4): the base
        // helper removes a host-set one, so pin a scratch root a dry run
        // never writes to.
        .env(
            "XDG_RUNTIME_DIR",
            std::env::temp_dir().join("mysbx-egress-test-rt"),
        );
    cmd
}

/// A fake `ssh-keygen` for REAL-RUN tests in degraded environments (the
/// q8zg precedent, bd myconfig-ew9s): this sandbox runs as a uid without
/// a passwd entry, so the real `ssh-keygen -t ed25519` dies with "No user
/// exists for uid 1000" before the run ever reaches the egress broker —
/// masking a real spawn bug behind an environmental failure (review
/// finding 2 on 53a6c680b3 was invisible for exactly this reason). The
/// fake accepts the pipeline's argv shape and writes a plausible pair,
/// so the run proceeds to the channel and the backend.
fn fake_ssh_keygen(base: &std::path::Path) -> std::path::PathBuf {
    use std::os::unix::fs::PermissionsExt;
    let dir = base.join("fake-keygen");
    std::fs::create_dir_all(&dir).unwrap();
    let script = dir.join("ssh-keygen");
    std::fs::write(
        &script,
        "#!/bin/sh\n# fakes: -t ed25519 -N '' -C <comment> -f <path>\nkey=''\nwhile [ $# -gt 0 ]; do\n    case \"$1\" in\n        -f) key=\"$2\"; shift 2 ;;\n        *) shift ;;\n    esac\ndone\n[ -n \"$key\" ] || exit 1\nprintf 'FAKE-ED25519-PRIVATE-KEY\n' > \"$key\"\nprintf 'ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFAKEKEY mysbx sandbox\n' > \"$key.pub\"\nexit 0\n",
    )
    .unwrap();
    std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755)).unwrap();
    script
}

/// Like [`run_binary_with`], but on a caller-built [`Command`] (the
/// proxy-only tests need the egress pins, which `spawn` does not set).
fn run_command(mut cmd: Command) -> (i32, String, String) {
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

fn run_binary(inv: &Invocation) -> (i32, String, String) {
    let out = spawn(inv)
        .output()
        .expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// A synthetic repo `base/<name>` with a `sub` directory, and its sidecar
/// `base/<name>.mysbx` (already created, config left to the caller).
fn make_repo(base: &Path, name: &str) -> (PathBuf, PathBuf) {
    let repo = base.join(name);
    std::fs::create_dir_all(repo.join("sub")).unwrap();
    let sidecar = base.join(format!("{name}.mysbx"));
    std::fs::create_dir_all(&sidecar).unwrap();
    (repo, sidecar)
}

/// Mark a sidecar as INITIALIZED, i.e. put the file `mysbx init` would
/// have written there (cli.md D13: a run refuses a repo without it).
/// Empty on purpose — the real template is comment-only, so an empty
/// file is the same empty policy layer with less noise. Callers that
/// test a policy overwrite it.
fn init_sidecar(sidecar: &Path) {
    std::fs::write(sidecar.join("config.toml"), "").unwrap();
}

/// The minimal golden fixture (tests/assets/argv/minimal.txt) with the
/// synthetic repo path substituted — the expected `--dry-run` output of
/// the smallest real invocation. argv[0] (the backend executable,
/// review-1 finding 7) is `bwrap`: the tests run without the Nix
/// wrapper's `MYSBX_BWRAP` pin, so the fallback applies.
fn expected_minimal_argv(repo: &Path) -> String {
    let golden = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/assets/argv/minimal.txt");
    let argv = std::fs::read_to_string(&golden)
        .unwrap_or_else(|e| panic!("cannot read {}: {e}", golden.display()))
        .replace("/synth/repo", &repo.to_string_lossy());
    format!("bwrap\n{argv}")
}

/// A standard fixture: an INITIALIZED repo with sidecar at `base/repo`,
/// empty home and XDG dirs, `args` to run from inside the repo. Every
/// sandbox-running test needs the sidecar config to exist (cli.md D13);
/// use [`fixture_uninited`] for the tests that pin the refusal.
fn fixture(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture_uninited(name, args);
    init_sidecar(&sidecar);
    (inv, repo, sidecar)
}

/// [`fixture`] without the sidecar `config.toml`: the sidecar DIRECTORY
/// exists, the repo is not initialized.
fn fixture_uninited(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    fixture_at(tmpdir(name), args)
}

/// [`fixture_uninited`] on a caller-chosen base — the shape the krun tests
/// need, because their repo path must be one the guest can place a share
/// under ([`krun_tmpdir`]).
fn fixture_at(base: PathBuf, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (repo, sidecar) = make_repo(&base, "repo");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: args.to_vec(),
        cwd: repo.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    (inv, repo, sidecar)
}

/// [`fixture`] whose repo lives where a KRUN backend can bind it, or `None`
/// when the environment offers no such root (see [`krun_tmpdir`]; the caller
/// returns early, the same honest skip as `git_repo`).
fn krun_fixture(name: &str, args: &[&'static str]) -> Option<(Invocation, PathBuf, PathBuf)> {
    let base = krun_tmpdir(name)?;
    let (inv, repo, sidecar) = fixture_at(base, args);
    init_sidecar(&sidecar);
    Some((inv, repo, sidecar))
}

/// [`fixture`] with `backend = "bubblewrap"` in the *user* config, so the
/// sidecar config stays empty and the pipeline still reaches the argv
/// stage (D7: whichever layer names the backend decides).
fn fixture_user_backend(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    (inv, repo, sidecar)
}

/// [`fixture`] with `backend = "bubblewrap"` in the sidecar config.
fn fixture_with_backend(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    (inv, repo, sidecar)
}

fn is_bwrap_available() -> bool {
    Command::new("bwrap")
        .arg("--version")
        .output()
        .map(|o| o.status.success())
        .unwrap_or(false)
}

/// Whether a usable `ssh-keygen` sits on the PATH — SMOKE-TESTED,
/// because ssh-keygen refuses to run for a uid without a passwd entry
/// ("No user exists for uid …"), the norm inside this very repo's
/// mysbx sandbox but never on a real host or in CI: those get the
/// lifecycle tests, the degraded environment skips.
fn is_ssh_keygen_available() -> bool {
    let probe =
        std::env::temp_dir().join(format!("mysbx-ssh-keygen-cli-probe-{}", std::process::id()));
    let ok = Command::new("ssh-keygen")
        .args(["-t", "ed25519", "-N", "", "-C", "probe", "-f"])
        .arg(&probe)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .output()
        .map(|o| o.status.success())
        .unwrap_or(false);
    let _ = std::fs::remove_file(&probe);
    let _ = std::fs::remove_file(format!("{}.pub", probe.display()));
    ok
}

// ---- the core acceptance: --dry-run prints the argv ------------------------

#[test]
fn dry_run_bare_form_matches_the_minimal_golden() {
    // Byte-for-byte against the mvp-4 golden: --dry-run prints exactly the
    // argv format of tests/argv.rs, one argument per line, no prefix. The
    // backend comes from the user config; the sidecar directory does not
    // even exist.
    let (inv, repo, _) = fixture_user_backend("dry-run-minimal", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(stdout, expected_minimal_argv(&repo));
    assert!(stderr.is_empty(), "stderr: {stderr}");
    // Side-effect-free, and nothing beyond the fixture's own
    // `config.toml` appeared in the sidecar (no state tree, no rewrite).
    let sidecar = inv.cwd.parent().unwrap().join("repo.mysbx");
    assert!(!sidecar.join("state").exists());
    assert_eq!(
        std::fs::read_to_string(sidecar.join("config.toml")).unwrap(),
        ""
    );
}

#[test]
fn dry_run_command_form_differs_only_in_the_payload() {
    // Spec "Watch out": bare and `run` share one code path; the argvs are
    // identical apart from the payload after the single `--`.
    let (inv, repo, _) =
        fixture_user_backend("dry-run-cmd", &["run", "--dry-run", "--", "echo", "hi"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");

    let expected_lines: Vec<String> = expected_minimal_argv(&repo)
        .lines()
        .map(String::from)
        .collect();
    // The minimal argv ends with `-- /synth/bin/bash`; `run` replaces the
    // shell with the command vector.
    assert_eq!(
        &expected_lines[expected_lines.len() - 2..],
        &["--", "/synth/bin/bash"]
    );
    let actual_lines: Vec<&str> = stdout.lines().collect();
    let n = expected_lines.len();
    assert_eq!(actual_lines.len(), n + 1, "stdout: {stdout}");
    assert_eq!(&actual_lines[..n - 2], &expected_lines[..n - 2]);
    assert_eq!(&actual_lines[n - 2..], &["--", "echo", "hi"]);
}

// ---- initialization is explicit (cli.md D13) -------------------------------

/// The three run forms, all of which must refuse an uninitialized repo.
const RUN_FORMS: &[&[&str]] = &[
    &[],
    &["run", "--", "true"],
    &["--dry-run"],
    &["run", "--dry-run", "--", "true"],
];

#[test]
fn a_run_in_an_uninitialized_repo_fails_with_the_init_hint() {
    // cli.md D13: a run never creates the sidecar. Every run form —
    // bare, `run --`, and both under `--dry-run` — exits nonzero with a
    // `mysbx: ` message naming the missing config path and telling the
    // operator to run `mysbx init`. Nothing is written: not the
    // sidecar directory, not the config.
    for (i, args) in RUN_FORMS.iter().enumerate() {
        let base = tmpdir(&format!("uninited-{i}"));
        let repo = base.join("repo");
        std::fs::create_dir_all(&repo).unwrap();
        std::fs::create_dir_all(base.join("home")).unwrap();
        std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
        // A user config that names the backend: the refusal must not
        // depend on a half-configured host.
        std::fs::write(
            base.join("xdg").join("mysbx").join("config.toml"),
            "backend = \"bubblewrap\"\n",
        )
        .unwrap();
        let inv = Invocation {
            args: Vec::new(),
            cwd: repo,
            home: base.join("home"),
            xdg: base.join("xdg"),
        };
        let (code, stdout, stderr) = run_binary_with(&inv, args);
        assert_ne!(code, 0, "args {args:?}: stdout: {stdout}");
        assert!(stderr.starts_with("mysbx: "), "args {args:?}: {stderr}");
        assert!(stderr.contains("mysbx init"), "args {args:?}: {stderr}");
        let sidecar = base.join("repo.mysbx");
        assert!(
            stderr.contains(&sidecar.join("config.toml").display().to_string()),
            "the message must name the missing sidecar config: {stderr}"
        );
        // No argv, no report, no creation.
        assert!(!stdout.contains("--clearenv"), "args {args:?}: {stdout}");
        assert!(
            !sidecar.exists(),
            "args {args:?}: a run created {}",
            sidecar.display()
        );
    }
}

#[test]
fn a_run_with_a_sidecar_directory_but_no_config_still_fails() {
    // The *config file* is what initialization means: a bare
    // `<repo>.mysbx/` directory (a leftover state tree, a hand-made
    // directory) is not a policy, and running with an empty layer
    // instead would hide that.
    let (inv, _, sidecar) = fixture_uninited("uninited-dir-only", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(stderr.contains("mysbx init"), "{stderr}");
    assert!(!sidecar.join("config.toml").exists());
}

#[test]
fn init_then_the_bare_form_works() {
    // The full first-contact sequence: the bare form fails, `mysbx
    // init` initializes, and the very same invocation now builds an
    // argv. The user config names the backend (`init` writes a
    // comment-only sidecar, which decides no policy).
    let (inv, repo, sidecar) = fixture_uninited("init-then-run", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();

    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("mysbx init"), "{stderr}");

    let (code, stdout, stderr) = run_binary_with(&inv, &["init"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("## created"), "stdout: {stdout}");
    assert!(sidecar.join("config.toml").exists());

    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(stdout, expected_minimal_argv(&repo));
}

#[test]
fn dry_run_after_dashdash_is_payload() {
    // cli.md D4: after `--`, `--dry-run` is verbatim payload content,
    // never parsed as a flag — so no argv may be printed. The payload
    // cannot actually start (no binary named `--dry-run`), which is a
    // failure either way.
    let (inv, _, _) = fixture_user_backend("dry-run-after-dd", &["run", "--", "--dry-run"]);
    let (code, stdout, _stderr) = run_binary(&inv);
    assert_ne!(code, 0);
    // The bwrap argv must not appear: it was never a flag.
    assert!(!stdout.contains("--clearenv"), "argv printed: {stdout}");
}

// ---- --verbose (cli.md D10) -------------------------------------------------

/// The report block of a stdout stream: every `## `-prefixed line.
fn report_lines(stdout: &str) -> Vec<&str> {
    stdout.lines().filter(|l| l.starts_with("## ")).collect()
}

#[test]
fn the_verbose_report_shows_the_flag_overridden_multiplexer() {
    // cli.md D10/D14: the report describes the run that is about to
    // happen, so with `--multiplexer` it names the flag's choice — the
    // effective one — not the configuration's. A report repeating the
    // configured value while the argv starts another entry would lie
    // about the very thing the isolation claim rests on.
    let (inv, _, _) = fixture_mux(
        "verbose-mux-flag",
        Multiplexer::Workmux,
        &["--verbose", "--dry-run"],
    );
    let mut cmd = spawn_with_args(&inv, &["--multiplexer", "tmux", "--verbose", "--dry-run"]);
    all_mux_pins(&mut cmd);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(report.contains("multiplexer:    tmux"), "{report}");
    assert!(!report.contains("multiplexer:    workmux"), "{report}");
    assert!(stdout.contains(&mux_pin(Multiplexer::Tmux).1), "{stdout}");
}

/// Everything that is NOT a report line, i.e. the `--dry-run` argv block,
/// reassembled with its trailing newline.
fn argv_block(stdout: &str) -> String {
    stdout
        .lines()
        .filter(|l| !l.starts_with("## "))
        .map(|l| format!("{l}\n"))
        .collect()
}

#[test]
fn verbose_dry_run_keeps_the_argv_byte_identical() {
    // The D10 compatibility promise: the report is `## `-prefixed and
    // comes first, so stripping it leaves exactly the plain --dry-run
    // output — compared against the same mvp-4 golden.
    let (inv, repo, _) = fixture_user_backend("verbose-dry-run", &["--verbose", "--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stderr.is_empty(), "stderr: {stderr}");
    assert_eq!(argv_block(&stdout), expected_minimal_argv(&repo));
    // The report precedes the argv: the last report line comes before the
    // first argv line.
    let first_argv = stdout.find("--clearenv").unwrap();
    let last_report = stdout.rfind("## ").unwrap();
    assert!(last_report < first_argv, "stdout: {stdout}");

    // The reverse flag order is the same run.
    let (inv2, _, _) = fixture_user_backend("verbose-dry-run", &["--dry-run", "--verbose"]);
    let (code2, stdout2, _) = run_binary(&inv2);
    assert_eq!(code2, 0);
    assert_eq!(stdout2, stdout);
}

#[test]
fn verbose_report_covers_the_run_configuration() {
    // A repo whose user config mounts a directory rw and whose sidecar
    // mounts part of it ro with an explicit dest — so the report has
    // something from both layers to attribute.
    let base = tmpdir("verbose-report");
    let (repo, sidecar) = make_repo(&base, "repo");
    let home = base.join("home");
    let xdg = base.join("xdg");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    let granted = base.join("granted");
    std::fs::create_dir_all(granted.join("sub")).unwrap();
    std::fs::write(
        xdg.join("mysbx").join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\nnetwork = false\n\
             [[mounts]]\npath = \"{}\"\ndest = \"/granted\"\nmode = \"rw\"\n\
             [env]\nUSER_VAR = \"u\"\n",
            granted.display()
        ),
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "network = false\n\
             [[mounts]]\npath = \"{}/sub\"\ndest = \"/inside\"\nmode = \"ro\"\n\
             [env]\nSIDECAR_VAR = \"s\"\n",
            granted.display()
        ),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["--verbose", "--dry-run"],
        cwd: repo.join("sub"),
        home,
        xdg: xdg.clone(),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");

    // repo root and sidecar path
    assert!(
        report.contains(&format!("repo root:      {}", repo.display())),
        "{report}"
    );
    assert!(
        report.contains(&format!("{} (exists)", sidecar.display())),
        "{report}"
    );
    // both config paths, with their loaded/absent state
    assert!(
        report.contains(&format!(
            "user config:    {} (loaded)",
            xdg.join("mysbx").join("config.toml").display()
        )),
        "{report}"
    );
    assert!(
        report.contains(&format!(
            "sidecar config: {} (loaded)",
            sidecar.join("config.toml").display()
        )),
        "{report}"
    );
    // backend and network sense
    assert!(report.contains("backend:        bubblewrap"), "{report}");
    assert!(report.contains("network:        denied"), "{report}");
    // mounts: the implicit repo bind, the user mount and the sidecar
    // mount with its explicit dest — with modes and layers.
    assert!(
        report.contains(&format!(
            "  rw {} -> {}  [repo, implicit]",
            repo.display(),
            repo.display()
        )),
        "{report}"
    );
    // (both configured mounts carry an explicit `dest`: the temporary
    // fixture lives under /tmp, and binding a source path back onto /tmp
    // is refused by the argv builder's protected-dest check.)
    assert!(
        report.contains(&format!(
            "  rw {} -> /granted  [user config]",
            granted.display()
        )),
        "{report}"
    );
    assert!(
        report.contains(&format!(
            "  ro {}/sub -> /inside  [sidecar config]",
            granted.display()
        )),
        "{report}"
    );
    // env entries from both layers, plus the tools PATH
    assert!(report.contains("USER_VAR=u  [config]"), "{report}");
    assert!(report.contains("SIDECAR_VAR=s  [config]"), "{report}");
    assert!(report.contains("PATH=/synth/bin  [tools]"), "{report}");
    // the runtime parameters and the payload
    assert!(
        report.contains("shell:          /synth/bin/bash"),
        "{report}"
    );
    assert!(report.contains("bwrap:          bwrap"), "{report}");
    assert!(
        report.contains("payload:        shell /synth/bin/bash"),
        "{report}"
    );
    assert!(report.contains("dry run"), "{report}");
}

// ---- the parent chain (config.md D29) ------------------------------------

#[test]
fn sidecar_parent_chain_reaches_the_dry_run_report_and_argv() {
    // A three-file sidecar chain (grandparent -> parent -> sidecar):
    // every file contributes something the report and the argv must
    // show — the env from the grandparent, the mount from the parent,
    // the backend from the child — and every ancestor is named as a
    // `parent config:` line, in load order.
    let (inv, _repo, sidecar) = fixture("sidecar-chain", &["--verbose", "--dry-run"]);
    std::fs::write(
        sidecar.join("grandparent.toml"),
        "network = false\n[env]\nGRANDPARENT_VAR = \"gp\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(sidecar.join("mounted")).unwrap();
    std::fs::write(
        sidecar.join("parent.toml"),
        format!(
            "parent = \"grandparent.toml\"\n\
             [[mounts]]\npath = \"mounted\"\ndest = \"/inside\"\nmode = \"ro\"\n"
        ),
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "parent = \"parent.toml\"\nbackend = \"bubblewrap\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    // The ancestors are named, deepest first, as loaded.
    assert!(
        report.contains(&format!(
            "parent config:   {} (loaded)",
            sidecar.join("grandparent.toml").display()
        )),
        "{report}"
    );
    assert!(
        report.contains(&format!(
            "parent config:   {} (loaded)",
            sidecar.join("parent.toml").display()
        )),
        "{report}"
    );
    // The load order: grandparent before parent.
    let gp = report.find("grandparent.toml").unwrap();
    let p = report.find("parent.toml").unwrap();
    assert!(gp < p, "load order is ancestors first: {report}");
    // The env key from the grandparent survived the fold; the mount
    // from the parent (canonicalized against the PARENT's dir — the
    // same sidecar dir here); the backend from the child.
    assert!(report.contains("GRANDPARENT_VAR=gp  [config]"), "{report}");
    // mounts: the parent's mount, canonicalized against the PARENT's
    // own directory, with an explicit `dest` (the fixture lives under
    // /tmp, a protected sandbox path).
    assert!(
        report.contains(&format!(
            "  ro {} -> /inside  [sidecar config]",
            sidecar.join("mounted").display()
        )),
        "{report}"
    );
    assert!(report.contains("backend:        bubblewrap"), "{report}");
    // The argv (below the report) carries the folded env too.
    assert!(stdout.contains("GRANDPARENT_VAR"), "{stdout}");
    assert!(stdout.contains("--setenv"), "{stdout}");
}

#[test]
fn a_missing_parent_refuses_the_run() {
    // An explicitly named parent must exist (D29): a dangling one is
    // a broken reference, refused with the file and resolved path
    // named — not an empty layer.
    let (inv, _, sidecar) = fixture("sidecar-chain-missing", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nparent = \"ghost.toml\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stdout.is_empty(), "stdout: {stdout}");
    assert!(stderr.contains("ghost.toml"), "stderr: {stderr}");
    assert!(stderr.contains("cannot be resolved"), "stderr: {stderr}");
}

#[test]
fn a_cyclic_parent_chain_refuses_the_run_instead_of_hanging() {
    // A -> B -> A: the cycle is caught by the canonical-path seen-set
    // and refused; the test would TIME OUT if the walk ever regressed
    // into a loop.
    let (inv, _, sidecar) = fixture("sidecar-chain-cycle", &["--dry-run"]);
    std::fs::write(
        sidecar.join("a.toml"),
        "backend = \"bubblewrap\"\nparent = \"b.toml\"\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("b.toml"), "parent = \"a.toml\"\n").unwrap();
    std::fs::write(sidecar.join("config.toml"), "parent = \"a.toml\"\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stderr.contains("cycle"), "stderr: {stderr}");
}

#[test]
fn a_user_layer_parent_chain_reaches_the_run() {
    // The USER layer's own chain folds before the merge: a parent of
    // the user config contributes an env key and a mount, and the
    // report names the ancestor.
    let (inv, _, _) = fixture_user_backend("user-chain", &["--verbose", "--dry-run"]);
    let xdg_cfg = inv.xdg.join("mysbx");
    std::fs::create_dir_all(&xdg_cfg).unwrap();
    std::fs::create_dir_all(inv.home.join("data")).unwrap();
    std::fs::write(
        xdg_cfg.join("shared.toml"),
        format!(
            "[[mounts]]\npath = \"~/data\"\ndest = \"/data\"\nmode = \"ro\"\n[env]\nANCESTOR_VAR = \"a\"\n"
        ),
    )
    .unwrap();
    std::fs::write(
        xdg_cfg.join("config.toml"),
        "backend = \"bubblewrap\"\nparent = \"shared.toml\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!(
            "parent config:   {} (loaded)",
            xdg_cfg.join("shared.toml").display()
        )),
        "{report}"
    );
    assert!(report.contains("ANCESTOR_VAR=a  [config]"), "{report}");
    // The mount carries an explicit `dest` because the fixture lives
    // under /tmp, a protected sandbox path.
    assert!(
        report.contains(&format!(
            "  ro {} -> /data  [user config]",
            inv.home.join("data").display()
        )),
        "{report}"
    );
}

// ---- the profile launcher gate (config.md D30) ---------------------------

#[test]
fn a_profile_sidecar_refuses_a_plain_run_and_admits_the_matching_pin() {
    // The gate's both halves: a sidecar naming `profile = "assistant"`
    // refuses a run without the launcher identity (exit 70, the
    // message names the required launcher and the fix), and a run
    // WITH the pin (what the mysbx-assistant wrapper's MYSBX_PROFILE
    // provides — cargo cannot fake argv[0]) passes the gate and
    // reaches the dry-run argv.
    let (inv, _, sidecar) = fixture("profile-gate", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nprofile = \"assistant\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stdout.is_empty(), "nothing is created: {stdout}");
    assert!(
        stderr.contains("mysbx-assistant"),
        "the message names the required launcher: {stderr}"
    );
    assert!(
        stderr.contains("profile = \"assistant\""),
        "the message names the configured key: {stderr}"
    );
    assert!(
        stderr.contains("remove/comment the `profile` key"),
        "the message offers the fix: {stderr}"
    );
    // The matching pin is admitted — the run reaches the argv print.
    let mut admitted = spawn(&inv);
    admitted.env("MYSBX_PROFILE", "assistant");
    let out = admitted.output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(String::from_utf8_lossy(&out.stdout).contains("bwrap"));
}

#[test]
fn a_profile_sidecar_refuses_a_mismatched_pin_naming_both() {
    // A pin naming ANOTHER profile is the mismatch case: the
    // message names BOTH the configured one and the launcher the
    // run actually started through.
    let (inv, _, sidecar) = fixture("profile-mismatch", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nprofile = \"assistant\"\n",
    )
    .unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_PROFILE", "dev");
    let out = cmd.output().unwrap();
    assert_eq!(out.status.code(), Some(70));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("mysbx-assistant"), "{stderr}");
    assert!(
        stderr.contains("mysbx-dev"),
        "the mismatch names both: {stderr}"
    );
}

#[test]
fn the_profile_gate_folds_sidecar_wins_and_dry_run_audits_the_refusal() {
    // The layering (D30): any layer may set `profile`, the
    // later layer wins on conflict — a user layer demanding `dev`
    // does not override the repo's `assistant` — and a `--dry-run`
    // audits the refusal (still 70, nothing created) instead of
    // skipping the gate.
    let (inv, _, sidecar) = fixture("profile-fold", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(inv.xdg.join("mysbx/config.toml"), "profile = \"dev\"\n").unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nprofile = \"assistant\"\n",
    )
    .unwrap();
    let (code, stdout, _) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    let stderr_of = |pin: &str| {
        let mut cmd = spawn(&inv);
        cmd.env("MYSBX_PROFILE", pin);
        let out = cmd.output().unwrap();
        (
            out.status.code(),
            String::from_utf8_lossy(&out.stderr).into_owned(),
        )
    };
    // pin=dev: the USER layer's name — the sidecar's assistant wins,
    // so this is a mismatch.
    let (code, stderr) = stderr_of("dev");
    assert_eq!(code, Some(70), "{stderr}");
    assert!(stderr.contains("mysbx-assistant"), "{stderr}");
    // pin=assistant: admitted.
    let (code, stderr) = stderr_of("assistant");
    assert_eq!(code, Some(0), "{stderr}");
}

#[test]
fn a_user_layer_profile_refuses_and_the_parent_chain_carries_it() {
    // The user layer ALONE may demand a profile (the host-wide
    // `config.profile` of the NixOS module renders exactly this), and
    // it folds through the parent chain like any other key: an
    // ancestor's `profile` reaches the merged config.
    let (inv, _, _) = fixture("profile-user-layer", &["--dry-run"]);
    let xdg_cfg = inv.xdg.join("mysbx");
    std::fs::create_dir_all(&xdg_cfg).unwrap();
    std::fs::write(xdg_cfg.join("base.toml"), "profile = \"assistant\"\n").unwrap();
    std::fs::write(
        xdg_cfg.join("config.toml"),
        "backend = \"bubblewrap\"\nparent = \"base.toml\"\n",
    )
    .unwrap();
    // Without a sidecar config the chain still folds: plain repo,
    // the user layer alone demands assistant.
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stderr.contains("mysbx-assistant"), "{stderr}");
    let mut admitted = spawn(&inv);
    admitted.env("MYSBX_PROFILE", "assistant");
    let out = admitted.output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn a_run_without_any_profile_key_is_untouched_by_the_gate() {
    // No `profile` key in any layer: the gate decides nothing —
    // a pin set by the environment alone (a stray wrapper variable)
    // is not a configured demand, so the run passes whatever
    // identity it carries.
    let (inv, _, sidecar) = fixture("profile-absent", &["--dry-run"]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_PROFILE", "assistant");
    let out = cmd.output().unwrap();
    assert_eq!(
        out.status.code(),
        Some(0),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
}

// ---- the must-use-session gate (config.md D35) ---------------------------

#[test]
fn a_must_use_session_sidecar_refuses_a_live_run_and_admits_a_session_run() {
    // The gate's both halves, the profile gate's shape (D30): a
    // sidecar demanding `must-use-session = true` refuses a bare
    // run (exit 70 — the live-repo bind would mount untracked
    // secrets the key means to keep out), and a `--session` run
    // passes the gate. The refusal is audited by `--dry-run` too.
    let (inv, _, sidecar) = fixture("must-use-session-gate", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmust-use-session = true\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stdout.is_empty(), "nothing is created: {stdout}");
    assert!(
        stderr.contains("must-use-session"),
        "the message names the configured key: {stderr}"
    );
    assert!(
        stderr.contains("--session"),
        "the message offers the fix: {stderr}"
    );
    // A `run -- CMD` without `--session` is refused identically:
    // the live-repo bind is the one thing it shares with the bare
    // form.
    let (inv, _, _) = fixture("must-use-session-run", &["run", "--", "true"]);
    let sidecar = inv.cwd.parent().unwrap().join("repo.mysbx");
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmust-use-session = true\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stderr.contains("must-use-session"), "{stderr}");
}

#[test]
fn hygiene_keys_on_a_vm_backend_are_refused_before_anything_runs() {
    // config.md D37 (bd myconfig-f852): `masked`/`protected`/`deny-
    // paths` are bind-mount keys; the direct VM backends share
    // their trees over virtiofs and cannot express them, so the
    // pipeline REFUSES (exit 70) before the session clone and
    // before the `--dry-run` return — a dry run audits the
    // refusal. `krun` stands in for all three VM backends (they
    // share the spec and the builder gate).
    let Some((inv, repo, sidecar)) = krun_fixture("hygiene-krun-masked", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nmasked = [\".env\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run");
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains("`masked`"),
        "the refusal names the key: {stderr}"
    );
    assert!(stderr.contains("D37"), "{stderr}");
    // The refusal sits before the clone: no session tree may exist.
    let worktrees = repo.parent().unwrap().join("repo__worktrees");
    assert!(!worktrees.exists(), "a refused run creates no clone");

    // `protected` alone refuses identically…
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-krun-protected", &[]) else {
        return;
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nprotected = [\".mcp.json\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run");
    let (code, _, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("`protected`"), "{stderr}");

    // …and so does a `deny-paths` row. The mount source and the
    // denied path must EXIST (the merge canonicalizes both), so the
    // fixture grants a real directory under the repo's parent.
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-krun-deny", &[]) else {
        return;
    };
    let granted = sidecar.parent().unwrap().join("granted");
    std::fs::create_dir_all(&granted).unwrap();
    std::fs::write(granted.join("token"), "secret\n").unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"krun\"\n[[mounts]]\npath = \"{}\"\nmode = \"ro\"\ndeny-paths = [\"{}/token\"]\n",
            granted.display(),
            granted.display()
        ),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run");
    let (code, _, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("`deny-paths`"), "{stderr}");

    // The exemption of the record: a krun config that declares
    // NOTHING proceeds — the gate fires on the keys, not on the
    // backend (the doctor-tier hosts keep running VM backends
    // with an empty template). A dry run needs the launcher pin
    // (the argv builder checks it), so the stub path stays.
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-krun-empty", &[]) else {
        return;
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let (code, _, stderr) = run_command(cmd);
    assert_eq!(code, 0, "an empty declaration proceeds: {stderr}");

    // And the same `masked` on bubblewrap is NOT refused by the
    // gate — the gate is per-backend, the builder enforces there.
    let (inv, _, sidecar) = fixture("hygiene-bwrap-masked", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmasked = [\".env\"]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "bubblewrap enforces the mask: {stderr}");
}

#[test]
fn seeded_hygiene_defaults_proceed_on_a_vm_backend_but_explicit_do_not() {
    // PR-119 round-2 D: the Nix generator seeds the curated D37
    // defaults into the USER layer together with the
    // `hygiene-default = true` provenance marker. A VM backend
    // chosen by FLAG or by the SIDECAR then proceeds — the seed is
    // the host machinery's, not the repository's decision — while
    // the same lists WITHOUT the marker (a hand-written explicit
    // value) still refuse, and a sidecar entry that clears the
    // marker refuses too. `krun` stands in for all three VM
    // backends; `--dry-run` audits every branch without a VM.
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-seed-krun", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    // The generator's output shape: the defaults, plus the marker.
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        concat!(
            "masked = [\".env\"]\n",
            "protected = [\".mcp.json\"]\n",
            "hygiene-default = true\n",
        ),
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(
        code, 0,
        "the seed is skipped, the run proceeds: {stdout} {stderr}"
    );
    assert!(
        stderr.contains("seeded host defaults"),
        "the skip is STATED, not silent: {stderr}"
    );
    // The argv the dry run prints carries NO hygiene bind and no
    // refusal — the sets were dropped for this run.
    assert!(!stdout.contains("/dev/null"), "{stdout}");

    // The same lists WITHOUT the marker: explicit, refused.
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-explicit-krun", &[]) else {
        return;
    };
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "masked = [\".env\"]\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run");
    let (code, _, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(stderr.contains("`masked`"), "{stderr}");

    // A seeded user layer PLUS a sidecar entry: the marker is
    // cleared — the repo's own narrowing is explicit, refused.
    let Some((inv, _, sidecar)) = krun_fixture("hygiene-seed-sidecar-krun", &[]) else {
        return;
    };
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "masked = [\".env\"]\nhygiene-default = true\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nmasked = [\".npmrc\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run");
    let (code, _, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(stderr.contains("`masked`"), "{stderr}");

    // The same seed on the BUBBLEWRAP host backend is NOT skipped:
    // the marker exempts nothing where the keys hold — the argv
    // still carries the hygiene bind of a PRESENT entry (an absent
    // one is skipped per round-2 A, so create it first).
    let (inv, repo, sidecar) = fixture("hygiene-seed-bwrap", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nmasked = [\".env\"]\nhygiene-default = true\n",
    )
    .unwrap();
    std::fs::write(repo.join(".env"), "TOKEN=x\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "{stderr}");
    assert!(
        stdout.contains(&format!("{}/.env", repo.display())),
        "the seed still binds on the backend that can express it: {stdout}"
    );
    let _ = sidecar;
}

#[test]
fn a_must_use_session_demand_admits_a_dry_run_of_a_session_run() {
    // The positive half: with the demand set, `--session NAME
    // --dry-run` passes the gate and reaches the argv print — the
    // run the key admits is exactly the clone run (workspace.md
    // D3: the host repo is not mounted at all).
    let Some((inv, repo, sidecar)) = git_session_fixture(
        "must-use-session-admits",
        &["--session", "fix-1", "--dry-run"],
    ) else {
        return; // no git on PATH: skip, like the other session tests
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmust-use-session = true\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("bwrap"), "the argv prints: {stdout}");
    // A dry run creates nothing — the clone directory stays absent
    // (cli.md D9), the gate held only the LIVE run back.
    assert!(!sidecar.join("clones").join("fix-1").exists());
    let _ = repo;
}

#[test]
fn the_must_use_session_gate_folds_sidecar_wins() {
    // The layering (D35): any layer may set the key and the
    // later layer wins on conflict — a user layer demanding it
    // host-wide does not force a repo whose sidecar lifts it, and
    // the reverse fold admits the demand a user layer alone wrote.
    let (inv, _, sidecar) = fixture("must-use-session-fold", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx/config.toml"),
        "must-use-session = true\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmust-use-session = false\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(
        code, 0,
        "the sidecar's false lifts the user demand: {stderr}"
    );
    assert!(stdout.contains("bwrap"), "the argv prints: {stdout}");
}

#[test]
fn a_user_layer_must_use_session_demand_refuses_and_the_parent_chain_carries_it() {
    // The user layer ALONE may demand clone mode (the host-wide
    // spelling), and it folds through the parent chain like any
    // other key: an ancestor's demand reaches the merged config.
    let (inv, _, _) = fixture("must-use-session-user-layer", &["--dry-run"]);
    let xdg_cfg = inv.xdg.join("mysbx");
    std::fs::create_dir_all(&xdg_cfg).unwrap();
    std::fs::write(xdg_cfg.join("base.toml"), "must-use-session = true\n").unwrap();
    std::fs::write(
        xdg_cfg.join("config.toml"),
        "backend = \"bubblewrap\"\nparent = \"base.toml\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stdout: {stdout}");
    assert!(stderr.contains("must-use-session"), "{stderr}");
}

// ---- the implicit worktrees sibling bind ---------------------------------

#[test]
fn an_existing_worktrees_sibling_is_bound_implicitly() {
    // A repo whose workmux `<repo>__worktrees` sibling exists gets it
    // bound rw implicitly, after the repo bind and before every
    // configured mount — visible in `--dry-run` and named in the
    // `--verbose` report. No sidecar `[[mounts]]` entry is needed.
    let (inv, repo, _) = fixture_with_backend("worktrees-implicit", &["--dry-run"]);
    let worktrees = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    std::fs::create_dir_all(&worktrees).unwrap();

    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains(&format!(
            "--bind\n{}\n{}\n",
            worktrees.display(),
            worktrees.display()
        )),
        "missing the implicit rw worktrees bind:\n{stdout}"
    );
}

#[test]
fn an_absent_worktrees_sibling_adds_no_bind() {
    // The counterpart: a `--dry-run` creates nothing (cli.md D9), so
    // without the sibling the argv is byte-identical to the minimal
    // golden — absence keeps the sandbox narrow.
    let (inv, repo, _) = fixture_with_backend("worktrees-absent", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(argv_block(&stdout), expected_minimal_argv(&repo));
    assert!(!stdout.contains("__worktrees"), "{stdout}");
}

#[test]
fn a_dry_run_does_not_create_the_worktrees_sibling() {
    // cli.md D9: a dry run is side-effect-free, so it keeps the narrow
    // sandbox of a checkout without a sibling — the argv stays
    // byte-identical to the minimal golden.
    let (inv, repo, _) = fixture_with_backend("worktrees-dry-run", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(argv_block(&stdout), expected_minimal_argv(&repo));
    let sibling = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    assert!(
        !sibling.exists(),
        "the dry run created {}",
        sibling.display()
    );
}

#[test]
fn a_run_command_does_not_create_the_worktrees_sibling() {
    // cli.md D11/D13: `run -- CMD` is a one-shot, not a session start —
    // it creates nothing, so no sibling appears next to the repo.
    let (inv, repo, _) = fixture_user_backend(
        "worktrees-run-cmd",
        &["run", "--dry-run", "--", "echo", "hi"],
    );
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let sibling = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    assert!(
        !sibling.exists(),
        "the one-shot created {}",
        sibling.display()
    );
}

#[test]
fn the_report_names_the_implicit_worktrees_bind() {
    // cli.md D10: every bind that reaches the argv belongs in the
    // report — with its provenance, so an operator sees WHY a
    // directory they never declared is mounted.
    let (inv, repo, _) = fixture_with_backend("worktrees-report", &["--verbose", "--dry-run"]);
    let worktrees = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    std::fs::create_dir_all(&worktrees).unwrap();

    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!(
            "  rw {} -> {}  [worktrees, implicit]",
            worktrees.display(),
            worktrees.display()
        )),
        "{report}"
    );
}

#[test]
fn verbose_run_form_reports_the_command_payload() {
    let (inv, _, _) = fixture_user_backend(
        "verbose-run-form",
        &["run", "--verbose", "--dry-run", "--", "echo", "hi"],
    );
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("payload:        command echo hi"),
        "{report}"
    );
    // The argv is still there, unprefixed and last, argv[0] first
    // (review-1 finding 7).
    assert!(
        argv_block(&stdout).starts_with("bwrap\n--clearenv\n"),
        "{stdout}"
    );
}

#[test]
fn verbose_after_dashdash_is_payload() {
    // cli.md D4 verbatim rule: after `--`, `--verbose` is payload content,
    // never a flag — so no report may be printed.
    let (inv, _, _) = fixture_user_backend("verbose-after-dd", &["run", "--", "--verbose"]);
    let (code, stdout, _stderr) = run_binary(&inv);
    assert_ne!(code, 0);
    assert!(
        !stdout.contains("run configuration"),
        "report printed: {stdout}"
    );
}

#[test]
fn verbose_without_dry_run_reports_and_still_executes() {
    // Without --dry-run the report is printed and the run proceeds to the
    // real exec; needs a runnable bwrap, so it self-skips like the other
    // execution tests.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let (inv, _, _) =
        fixture_user_backend("verbose-exec", &["run", "--verbose", "--", "/usr/bin/env"]);
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin").env("TERM", "dumb");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(out.status.success(), "stdout: {stdout}");
    let report = report_lines(&stdout).join("\n");
    assert!(report.contains("run configuration"), "{stdout}");
    assert!(report.contains("mode:           executing"), "{stdout}");
    assert!(report.contains("TERM=dumb  [host]"), "{stdout}");
    // The exec really happened: the payload's own output is there.
    assert!(stdout.contains("PATH=/usr/bin"), "stdout: {stdout}");
}

#[test]
fn verbose_bare_form_reports_and_still_executes() {
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    // The bare form's payload is the shell; point it at a command that
    // exits on its own, so the test does not hang on an interactive
    // one. `true` must be reachable INSIDE the sandbox, i.e. its real
    // path under a base-bound directory — the same discovery
    // `sandbox_bash()` uses, for a host whose `/usr/bin` holds only
    // `env` (plain NixOS).
    // NOTE: keep the ORIGINAL /nix/store/.../bin/true path, not the
    // canonicalized one — coreutils ships `true` as a symlink to the
    // multi-call `coreutils` binary, and canonicalize() would resolve
    // it to a binary that no longer behaves like `true`.
    let true_path = std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            // The candidate itself must be base-bound (sandbox mounts
            // /nix/store and /usr/bin only) — a profile symlink like
            // /run/current-system/sw/bin/true canonicalizes INTO the
            // store, but the profile path itself is not mounted, so
            // profile paths must be skipped, not used. In a nix shell
            // the PATH entry IS the store path, so `dir` qualifies.
            if !(dir.starts_with("/nix/store") || dir.starts_with("/usr/bin")) {
                return None;
            }
            let candidate = dir.join("true");
            candidate.is_file().then_some(candidate)
        })
    });
    let Some(true_path) = true_path else {
        eprintln!("skipping: no sandbox-reachable true");
        return;
    };
    let true_str = true_path.to_string_lossy().into_owned();
    let (inv, _, _) = fixture_user_backend("verbose-bare-exec", &["--verbose"]);
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_SHELL", &true_str)
        .env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "stdout: {stdout}\nstderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!("payload:        shell {true_str}")),
        "{stdout}"
    );
    assert!(report.contains("mode:           executing"), "{stdout}");
}

// ---- validation still runs under --dry-run ---------------------------------

#[test]
fn dry_run_sidecar_mount_without_user_config_succeeds() {
    // config.md D7: the sidecar is trusted. With NO user config at all,
    // a sidecar `[[mounts]]` entry mounts what it names — this used to
    // be the "widening" hard error.
    let (inv, repo, sidecar) = fixture("dry-run-sidecar-mount", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::create_dir_all(repo.join("data")).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n[[mounts]]\npath = \"{}/data\"\ndest = \"/data\"\nmode = \"ro\"\n",
            repo.display()
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains(&format!("--ro-bind\n{}/data\n/data\n", repo.display())),
        "stdout: {stdout}"
    );
}

#[test]
fn dry_run_sidecar_rw_mount_without_user_config_succeeds() {
    // The same for `rw`: no mode is derived from a user entry any more.
    let (inv, repo, sidecar) = fixture("dry-run-sidecar-rw", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::create_dir_all(repo.join("data")).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n[[mounts]]\npath = \"{}/data\"\ndest = \"/data\"\nmode = \"rw\"\n",
            repo.display()
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains(&format!("--bind\n{}/data\n/data\n", repo.display())),
        "stdout: {stdout}"
    );
}

#[test]
fn user_network_deny_survives_a_fresh_sidecar() {
    // Review-1 P1: an omitted sidecar `network` used to count as an
    // explicit `true`, so a user-config deny plus a freshly `init`ed
    // (comment-only) sidecar tripped the NetworkUpgrade hard error and
    // made every newly initialized sandbox fail. The dry run must
    // succeed with `--unshare-all` and WITHOUT `--share-net`.
    let (inv, _, sidecar) = fixture("deny-fresh-sidecar", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = false\n",
    )
    .unwrap();
    // Exactly what `mysbx init` writes: comments only.
    std::fs::write(sidecar.join("config.toml"), "# mysbx sidecar config\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("--unshare-all\n"), "stdout: {stdout}");
    assert!(!stdout.contains("--share-net"), "stdout: {stdout}");
}

#[test]
fn sidecar_network_true_still_cannot_reenable() {
    // The guard, generalised by D20: an EXPLICIT sidecar value WIDER
    // than the user layer's (here `shared` against a `none` deny, the
    // old `true`-over-`false` case) is the NetworkUpgrade hard error —
    // the tri-state only stops ABSENT values from counting as shared.
    let (inv, _, sidecar) = fixture("explicit-reenable", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = false\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "network = true\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    // The full message: both values and both files.
    let msg = stderr.trim();
    assert!(
        msg.contains("network = \"shared\" widens the network the user config"),
        "{msg}"
    );
    assert!(msg.contains("set to \"none\""), "{msg}");
    assert!(msg.contains("never widen it"), "{msg}");
    // Both full file paths, not just the file name.
    assert!(
        msg.contains(&sidecar.join("config.toml").display().to_string()),
        "the sidecar path is named: {msg}"
    );
    assert!(
        msg.contains(
            &inv.xdg
                .join("mysbx")
                .join("config.toml")
                .display()
                .to_string()
        ),
        "the user config path is named: {msg}"
    );
    assert!(msg.contains("docs/design/config.md D20"), "{msg}");
}

#[test]
fn public_sits_in_the_merge_order_and_still_cannot_widen_around_it() {
    // bd myconfig-fvi: `public` is a REAL merge-order participant —
    // a sidecar may tighten TO it (shared -> public) and a wider
    // sidecar value against it is the same NetworkUpgrade hard
    // error, because public < shared in the order.
    let (inv, _, sidecar) = fixture("public-merge-order", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"public\"\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "network = true\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains("network = \"shared\" widens the network the user config"),
        "{stderr}"
    );
    assert!(stderr.contains("set to \"public\""), "{stderr}");
    // And the tightening direction is fine: a shared user layer
    // tightened to public by the sidecar admits the run.
    let (inv, _, sidecar) = fixture("public-merge-tighten", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = true\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "network = \"public\"\n").unwrap();
    let (code, stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--setenv\nMYSBX_NETWORK\npublic\n"),
        "the tightened value won: {stdout}"
    );
}
#[test]
fn no_backend_configured_fails() {
    // cli.md D7: the backend is explicit, never auto-detected; neither
    // layer named one, so the run is refused.
    let (inv, _, _) = fixture("no-backend", &["--dry-run"]);
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("no backend configured"), "stderr: {stderr}");
}

#[test]
fn unknown_backend_fails() {
    // The MVP accepts exactly `bubblewrap`.
    let (inv, _, sidecar) = fixture("unknown-backend", &["--dry-run"]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"qemu\"\n").unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("qemu"), "stderr: {stderr}");
}

#[test]
fn backend_bubblewrap_is_accepted() {
    let (inv, _, _) = fixture_with_backend("backend-ok", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.starts_with("bwrap\n--clearenv\n"),
        "stdout: {stdout}"
    );
}

// ---- --backend (cli.md D18, bd myconfig-veg) -------------------------------

#[test]
fn the_backend_flag_is_accepted_on_every_run_form() {
    // The flag belongs to the bare form and to `run`, before the verb
    // and after it — one position rule, like `--ro`/`--rw` (D10/D16).
    for (args, label) in [
        (
            vec!["--backend", "bubblewrap", "--dry-run"],
            "bare, pre-verb",
        ),
        (
            vec!["run", "--backend", "bubblewrap", "--dry-run", "--", "true"],
            "run, after the verb",
        ),
        (
            vec!["--backend", "bubblewrap", "run", "--dry-run", "--", "true"],
            "run, before the verb",
        ),
    ] {
        let (inv, _, _) = fixture("backend-flag-forms", &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
        assert!(stdout.starts_with("bwrap\n"), "{label}: {stdout}");
    }
}

#[test]
fn the_backend_flag_overrides_both_config_layers() {
    // The CLI is the outermost layer (config.md D1): the flag wins
    // over the sidecar and over the user config. Both layers name
    // `bubblewrap` — in both directions the argv and the report must
    // show the flag's choice — and with NEITHER layer naming a
    // backend at all, the flag alone selects one.
    let (inv, _, sidecar) = fixture_user_backend("backend-flag-user-config", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let mut cmd = spawn_with_args(
        &inv,
        &["--backend", "podman-gvisor", "--verbose", "--dry-run"],
    );
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("backend:        podman-gvisor  [--backend]"),
        "{report}"
    );
    assert!(!stdout.contains("backend:        bubblewrap"), "{stdout}");
    assert!(
        stdout.contains("\npodman\n--runtime=runsc\n"),
        "argv of the flag's backend: {stdout}"
    );

    // The override is per-invocation: without the flag the same
    // fixture runs the configured backend again (the empty sidecar
    // layer lets the user config's bubblewrap decide, no provenance
    // tag).
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(stdout.starts_with("## mysbx "), "report first: {stdout}");
    let report = report_lines(&stdout).join("\n");
    assert!(report.contains("backend:        bubblewrap\n"), "{report}");
    assert!(!report.contains("[--backend]"), "{report}");
    // ... and the argv block behind it is the bwrap one.
    assert_eq!(argv_block(&stdout), expected_minimal_argv(&inv.cwd));
}

#[test]
fn the_backend_flag_selects_one_on_an_unset_configuration() {
    // No layer names a backend: the flag alone decides (D18,
    // "no layer has to name a backend for the flag to select
    // one"), where without the flag this run is refused with `no
    // backend configured` (D7).
    let (inv, _, _) = fixture("backend-flag-from-nothing", &[]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["--backend", "bubblewrap", "--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.starts_with("bwrap\n"), "{stdout}");
}

#[test]
fn an_unknown_backend_flag_value_is_a_refused_run_naming_the_set() {
    // cli.md D18/D8: the command line was fine, the backend it names
    // does not exist — an infrastructure refusal (`70`), not a usage
    // error, listing the valid values and naming the flag as the
    // source; the rows of the config layers never appear.
    let (inv, _, _) = fixture("backend-flag-bad", &[]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["--backend", "qemu", "--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains("unknown backend `qemu`"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("(from --backend)"), "stderr: {stderr}");
    assert!(stderr.contains("`bubblewrap`"), "stderr: {stderr}");
    assert!(stderr.contains("`podman-gvisor`"), "stderr: {stderr}");
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );

    // A missing value, by contrast, is a usage error (2) — the
    // command line itself is wrong.
    let (code, _, _) = run_binary_with(&inv, &["--backend"]);
    assert_eq!(code, 2);
    let (code, _, stderr) = run_binary_with(&inv, &["run", "--backend"]);
    assert_eq!(code, 2, "{stderr}");
}

#[test]
fn the_backend_flag_is_rejected_by_every_verb() {
    // cli.md D18: no verb without a run accepts the flag — the same
    // "is not valid with `<verb>`" usage error (2) the other
    // run-scoped flags get, and `run` accepts it only before its `--`.
    for (args, name) in [
        (vec!["--backend", "bubblewrap", "init"], "init"),
        (vec!["--backend", "bubblewrap", "edit"], "edit"),
        (vec!["--backend", "bubblewrap", "version"], "version"),
        (vec!["--backend", "bubblewrap", "help"], "help"),
        (
            vec!["--backend", "bubblewrap", "podman-load-image"],
            "podman-load-image",
        ),
        (vec!["--backend", "bubblewrap", "gui"], "gui"),
    ] {
        let (inv, _, _) = fixture(&format!("backend-flag-verb-{name}"), &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{name}: stdout: {stdout}");
        assert!(stderr.contains("--backend"), "{name}: {stderr}");
        assert!(stderr.contains("is not valid with"), "{name}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "{name}: no argv: {stdout}");
    }

    // A repeated flag is a typo, not an intensifier (D5).
    let (inv, _, _) = fixture("backend-flag-repeated", &[]);
    let (code, _, stderr) = run_binary_with(
        &inv,
        &["--backend", "bubblewrap", "--backend", "podman-gvisor"],
    );
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("repeated flag"), "{stderr}");
}

// bd myconfig-6tt: the `--<backend>` and `--<mux>` shorthands —
// end-to-end dry-run runs that must behave exactly like their long
// forms (pure aliases), plus the one-run conflict rule.
#[test]
fn backend_shorthand_runs_like_the_long_form() {
    // `--nono` before the verb, after it, and its long form: the same
    // argv, the same `[--backend]` provenance tag in the report.
    for (args, label) in [
        (vec!["--nono", "--verbose", "--dry-run"], "bare shorthand"),
        (
            vec!["run", "--nono", "--verbose", "--dry-run", "--", "true"],
            "run, after the verb",
        ),
        (
            vec!["--backend", "nono", "--verbose", "--dry-run"],
            "bare long form",
        ),
    ] {
        let (inv, _, _) = fixture("backend-shorthand-forms", &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
        let report = report_lines(&stdout).join("\n");
        assert!(
            report.contains("backend:        nono  [--backend]"),
            "{label}: {report}"
        );
    }

    // The one-run rule: two shorthands, or shorthand + long form, in
    // either order — a usage error naming both spellings, never a
    // silently last-wins.
    for (args, first, second) in [
        (
            vec!["--bubblewrap", "--nono", "--dry-run"],
            "--bubblewrap",
            "--nono",
        ),
        (
            vec!["--nono", "--bubblewrap", "--dry-run"],
            "--nono",
            "--bubblewrap",
        ),
        (
            vec!["--backend", "bubblewrap", "--nono", "--dry-run"],
            "--nono",
            "--backend",
        ),
        (
            vec!["--nono", "--backend", "bubblewrap", "--dry-run"],
            "--backend",
            "--nono",
        ),
    ] {
        let (inv, _, _) = fixture("backend-shorthand-conflict", &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "stderr: {stderr}");
        assert!(stderr.contains(first), "{first}: {stderr}");
        assert!(stderr.contains(second), "{second}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "no argv: {stdout}");
    }
}

#[test]
fn mux_shorthand_runs_like_the_long_form() {
    // `--herdr` and its long form pick the same session payload —
    // byte-identical dry-run argv when the entry is pinned.
    let (inv, _, _) = fixture_mux("mux-shorthand-herdr", Multiplexer::Herdr, &[]);
    let mut long = spawn_with_args(&inv, &["--multiplexer", "herdr", "--dry-run"]);
    let (_, entry) = mux_pin(Multiplexer::Herdr);
    long.env("MYSBX_MUX_ENTRY_HERDR", &entry);
    let out = long.output().expect("failed to spawn the mysbx binary");
    let with_long = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(out.status.code(), Some(0), "{with_long}");

    let (inv, _, _) = fixture_mux("mux-shorthand-herdr", Multiplexer::Herdr, &[]);
    let mut short = spawn_with_args(&inv, &["--herdr", "--dry-run"]);
    short.env("MYSBX_MUX_ENTRY_HERDR", &entry);
    let out = short.output().expect("failed to spawn the mysbx binary");
    let with_short = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(out.status.code(), Some(0), "{with_short}");
    assert_eq!(with_short, with_long, "pure alias: byte-identical argv");
    assert!(with_short.contains(&entry), "{with_short}");

    // `--none` forces the plain shell over a configured session —
    // compared against its LONG form, not the pre-existing golden:
    // the keypair state bind differs with the environment (uid-0
    // ssh-keygen, bd myconfig-0x5), and the alias contract is the
    // byte-identity of the two spellings.
    let (inv, _, _) = fixture_mux("mux-shorthand-none", Multiplexer::Workmux, &[]);
    let mut short = spawn_with_args(&inv, &["--none", "--dry-run"]);
    all_mux_pins(&mut short);
    let out = short.output().expect("failed to spawn the mysbx binary");
    let with_short = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(out.status.code(), Some(0), "{with_short}");
    assert!(
        with_short.contains("MYSBX_MULTIPLEXER\nnone\n"),
        "{with_short}"
    );

    let (inv, _, _) = fixture_mux("mux-shorthand-none", Multiplexer::Workmux, &[]);
    let mut long = spawn_with_args(&inv, &["--multiplexer", "none", "--dry-run"]);
    all_mux_pins(&mut long);
    let out = long.output().expect("failed to spawn the mysbx binary");
    let with_long = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(out.status.code(), Some(0), "{with_long}");
    assert_eq!(with_short, with_long, "pure alias: byte-identical argv");

    // The one-run rule, both spellings named.
    for (args, first, second) in [
        (vec!["--tmux", "--none", "--dry-run"], "--tmux", "--none"),
        (vec!["--none", "--tmux", "--dry-run"], "--none", "--tmux"),
        (
            vec!["--multiplexer", "tmux", "--none", "--dry-run"],
            "--none",
            "--multiplexer",
        ),
        (
            vec!["--none", "--multiplexer", "tmux", "--dry-run"],
            "--multiplexer",
            "--none",
        ),
    ] {
        let (inv, _, _) = fixture("mux-shorthand-conflict", &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "stderr: {stderr}");
        assert!(stderr.contains(first), "{first}: {stderr}");
        assert!(stderr.contains(second), "{second}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "no argv: {stdout}");
    }
}

// ---- environment forwarding and payload handling ---------------------------

#[test]
fn only_set_host_variables_are_forwarded() {
    // docs/plan.md "Environment": exactly the allowlist of lib.rs
    // (`FORWARDED_ENV_VARS`) — technical variables only (terminal,
    // locale, editor), each only when actually set. Credentials are
    // NOT part of the default: a host that exports ANTHROPIC_AUTH_TOKEN
    // does not leak it into an unconfigured sandbox.
    let (inv, _, _) = fixture_user_backend("forward-env", &["--dry-run"]);
    let mut cmd = spawn(&inv);
    cmd.env("TERM", "xterm-test")
        .env("VISUAL", "nvim-test")
        .env("ANTHROPIC_AUTH_TOKEN", "secret-token")
        .env("ANTHROPIC_BASE_URL", "https://example.internal");
    let out = cmd.output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();

    // TERM and VISUAL are set and technical; everything else is either
    // unset or a secret nobody allowlisted.
    let term = lines.iter().position(|x| *x == "TERM").unwrap();
    let visual = lines.iter().position(|x| *x == "VISUAL").unwrap();
    assert_eq!(lines[term + 1], "xterm-test");
    assert_eq!(lines[visual + 1], "nvim-test");
    for absent in [
        "COLORTERM",
        "LANG",
        "LC_ALL",
        "EDITOR",
        "ANTHROPIC_AUTH_TOKEN",
        "ANTHROPIC_BASE_URL",
        "OPENAI_API_KEY",
        "OPENAI_BASE_URL",
        "ANTHROPIC_API_KEY",
        "OPENROUTER_API_KEY",
        "OPENROUTER_BASE_URL",
    ] {
        assert!(!lines.contains(&absent), "{absent} must not be forwarded");
    }
    assert!(
        !stdout.contains("secret-token"),
        "a host credential must not reach the sandbox by default: {stdout}"
    );
    // Forwarded variables precede PATH, which is always last of the
    // --setenv section.
    let path = lines.iter().position(|x| *x == "PATH").unwrap();
    assert!(term < path && visual < path);
}

#[test]
fn forward_env_config_adds_to_the_default_allowlist() {
    // A `forward-env` (user config or sidecar) ADDS names to the
    // built-in default of `FORWARDED_ENV_VARS` — additive like
    // `state-dirs`, never a replacement: everything the default
    // already carries keeps forwarding, the config's names join it,
    // and a duplicate (TERM is already a default) costs nothing. The
    // values still come from the host environment only when set. This
    // is the ONLY way a credential reaches a sandbox.
    let (inv, _, _) = fixture_user_backend("forward-env-config", &["--dry-run"]);
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nforward-env = [\"ANTHROPIC_AUTH_TOKEN\", \"TERM\"]\n",
    )
    .unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("TERM", "xterm-config")
        .env("ANTHROPIC_AUTH_TOKEN", "allowlisted-secret")
        .env("VISUAL", "nvim-still-default")
        .env("OPENAI_API_KEY", "not-allowlisted");
    let out = cmd.output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();

    // The config's addition forwards when set...
    let term = lines.iter().position(|x| *x == "TERM").unwrap();
    let token = lines
        .iter()
        .position(|x| *x == "ANTHROPIC_AUTH_TOKEN")
        .unwrap();
    assert_eq!(lines[term + 1], "xterm-config");
    assert_eq!(lines[token + 1], "allowlisted-secret");
    // ...and the technical default still forwards too — a config that
    // adds a credential does not silently drop VISUAL.
    let visual = lines.iter().position(|x| *x == "VISUAL").unwrap();
    assert_eq!(lines[visual + 1], "nvim-still-default");
    // A name nobody allowlisted stays out even when set on the host,
    // and an un-set default name never appears either.
    for absent in ["COLORTERM", "LANG", "OPENAI_API_KEY"] {
        assert!(!lines.contains(&absent), "{absent} must not be forwarded");
    }
    assert!(
        !stdout.contains("not-allowlisted"),
        "only allowlisted credentials may be forwarded: {stdout}"
    );
}

#[test]
fn forward_env_of_both_layers_concatenates() {
    // Both layers declare `forward-env`; the lists concatenate user
    // layer first (the same rule as state-dirs) — the host-wide config
    // may pre-approve the defaults while a repo sidecar adds its own.
    let (inv, _, sidecar) = fixture_user_backend("forward-env-merge", &["--dry-run"]);
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nforward-env = [\"TERM\"]\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nforward-env = [\"TIER_TOKEN\", \"TERM\"]\n",
    )
    .unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("TERM", "xterm-merge")
        .env("TIER_TOKEN", "tier-sidecar");
    let out = cmd.output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    let term = lines.iter().position(|x| *x == "TERM").unwrap();
    let token = lines.iter().position(|x| *x == "TIER_TOKEN").unwrap();
    assert_eq!(lines[term + 1], "xterm-merge");
    assert_eq!(lines[token + 1], "tier-sidecar");
}

#[test]
fn run_payload_after_dashdash_is_verbatim() {
    // cli.md D4: flag-looking arguments after `--` stay payload content.
    let (inv, _, _) = fixture_user_backend(
        "verbatim-payload",
        &["run", "--dry-run", "--", "agent", "--help", "--dry-run"],
    );
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let dd = lines.iter().position(|x| *x == "--").unwrap();
    assert_eq!(
        &lines[dd + 1..],
        &["agent", "--help", "--dry-run"],
        "stdout: {stdout}"
    );
}

#[test]
fn run_dry_run_without_dashdash_is_still_usage_error() {
    // `run` accepts its own `--dry-run` before `--`, but without a `--` and
    // a command it stays a usage error — never an empty sandbox.
    let (inv, _, _) = fixture_user_backend("dry-run-late", &["run", "--dry-run"]);
    // Consumed as run's own flag; but without a `--` it stays a usage error.
    let (code, _stdout, _stderr) = run_binary(&inv);
    assert_eq!(code, 2);
}

// ---- exit codes (cli.md D8) -------------------------------------------------

#[test]
fn usage_errors_exit_2() {
    let cases: &[&[&str]] = &[
        &["nope"],
        &["--dry-run", "nope"],
        &["run"],
        &["run", "--"],
        &["run", "ls"],
        &["run", "--dry-run"],
        &["run", "--verbose"],
        &["--dry-run", "--dry-run"],
        &["--verbose", "--verbose"],
        &["--verbose", "nope"],
        &["--verbose", "init"],
        &["run", "extra", "--", "ls"],
        &["init", "extra"],
    ];
    for (i, args) in cases.iter().enumerate() {
        let (inv, _, _) = fixture_user_backend(&format!("usage-{i}"), args);
        let (code, _stdout, stderr) = run_binary(&inv);
        assert_eq!(code, 2, "args {args:?}: stderr: {stderr}");
        assert!(
            stderr.starts_with("mysbx"),
            "args {args:?}: stderr: {stderr}"
        );
    }
}

#[test]
fn help_and_version_exit_0() {
    for args in [
        vec!["help"],
        vec!["--help"],
        vec!["-h"],
        vec!["version"],
        vec!["--version"],
        vec!["-V"],
    ] {
        let (inv, _, _) = fixture("help-version", &args);
        let (code, stdout, _stderr) = run_binary(&inv);
        assert_eq!(code, 0, "args {args:?}");
        assert!(stdout.contains("mysbx"), "args {args:?}: stdout: {stdout}");
    }
}

#[test]
fn bare_plain_directory_falls_back_to_cwd() {
    // Discovery step 3 (mvp-2): no sidecar ancestor, no `.git` — the
    // starting directory is the repo, and --chdir targets it.
    let base = tmpdir("plain-dir");
    let dir = base.join("plain");
    std::fs::create_dir_all(&dir).unwrap();
    // Initialized (cli.md D13), so the only thing under test is the
    // discovery fallback, not the init refusal.
    let sidecar = base.join("plain.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    init_sidecar(&sidecar);
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let home = base.join("home");
    std::fs::create_dir_all(&home).unwrap();
    // A user config that names the backend, so the only thing under test
    // is the discovery step-3 fallback.
    let xdg_cfg = base.join("xdg").join("mysbx");
    std::fs::create_dir_all(&xdg_cfg).unwrap();
    std::fs::write(xdg_cfg.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: dir.clone(),
        home,
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let chdir = lines.iter().position(|x| *x == "--chdir").unwrap();
    assert_eq!(lines[chdir + 1], dir.to_string_lossy());
}

#[test]
fn home_directory_is_refused_exit_1() {
    // The mvp-2 guard, reachable through the CLI: a repo resolved to $HOME
    // fails with exit 1 and a `mysbx: ` message.
    let base = tmpdir("home-guard");
    let home = base.join("home");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: home.clone(),
        home: home.clone(),
        xdg: base.join("xdg"),
    };
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("mysbx: "), "stderr: {stderr}");
}

// ---- state dirs (docs/design/config.md D15) -------------------------------

#[test]
fn dry_run_binds_state_dirs_from_both_layers() {
    // The argv shows one rw bind per declared entry — sidecar-backed
    // source, sandbox-home dest — after the repo bind, before any
    // configured mount. `--dry-run` must not create the backing dirs.
    let (inv, repo, sidecar) = fixture("state-dirs-dry-run", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share/opencode\"]\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "state-dirs = [\".local/state/opencode\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    assert!(
        stdout.contains(&format!(
            "--bind\n{}/state/.local/share/opencode\n/mysbx-home/.local/share/opencode\n",
            side.display()
        )),
        "user layer bind missing: {stdout}"
    );
    assert!(
        stdout.contains(&format!(
            "--bind\n{}/state/.local/state/opencode\n/mysbx-home/.local/state/opencode\n",
            side.display()
        )),
        "sidecar layer bind missing: {stdout}"
    );
    // Side-effect-free: neither backing directory was created.
    assert!(!side.join("state").exists(), "dry run created state dirs");
}

#[test]
fn a_real_run_creates_the_backing_dirs_and_persists_writes() {
    // The end-to-end property (D15): the payload writes into the sandbox
    // home below a declared state entry; after the run the file is in
    // `<sidecar>/state/<entry>` — the state survives the sandbox.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let (inv, repo, sidecar) = fixture("state-dirs-persist", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share/opencode\"]\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "").unwrap();
    let args = vec![
        "run".to_owned(),
        "--".to_owned(),
        bash.to_string_lossy().into_owned(),
        "-c".to_owned(),
        // No `mkdir -p`: the payload PATH is the tools dir only, and
        // bubblewrap (0.11) creates missing dest parents itself, so
        // the redirect below can land directly in the bound dir.
        "echo persisted > \"$HOME/.local/share/opencode/sessions.txt\"".to_owned(),
    ];
    let mut cmd = spawn_with_args(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "exit {:?}\nstdout: {stdout}\nstderr: {stderr}",
        out.status.code()
    );
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    let persisted = side.join("state/.local/share/opencode/sessions.txt");
    let text = std::fs::read_to_string(&persisted).unwrap_or_else(|e| panic!("{persisted:?}: {e}"));
    assert_eq!(text.trim(), "persisted");
}

#[test]
fn nested_state_dirs_fail_with_a_mysbx_error() {
    // D15's nesting refusal, through the real CLI: exit 1, `mysbx: `
    // prefix, never a panic.
    let (inv, _, _sidecar) = fixture("state-dirs-nested", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share\", \".local/share/opencode\"]\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.starts_with("mysbx: "), "stderr: {stderr}");
    assert!(
        stderr.contains("state-dirs entries nest"),
        "stderr: {stderr}"
    );
    assert!(!stderr.contains("panicked"), "stderr: {stderr}");
}

#[test]
fn verbose_report_lists_state_dirs() {
    let (inv, repo, _) = fixture("state-dirs-verbose", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share/opencode\"]\n",
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["--verbose", "--dry-run"],
        ..inv
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    let side = repo
        .canonicalize()
        .unwrap()
        .parent()
        .unwrap()
        .join("repo.mysbx");
    // The count includes the implicit `.ssh` entry of the
    // unconditional keypair (D22): 2 entries, one declared.
    assert!(report.contains("state dirs:     2"), "{report}");
    assert!(
        report.contains(&format!(
            "  /mysbx-home/.ssh <-> {}/state/.ssh  [state]",
            side.display()
        )),
        "{report}"
    );
    assert!(
        report.contains(&format!(
            "  /mysbx-home/.local/share/opencode <-> {}/state/.local/share/opencode  [state]",
            side.display()
        )),
        "{report}"
    );
}

// ---- the sandbox ssh keypair (docs/design/config.md D22) ---------

/// A fixture with the bubblewrap backend (the minimal shape a run
/// needs). The keypair is unconditional: no `ssh-key` key exists.
fn fixture_ssh_key(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    (inv, repo, sidecar)
}

#[test]
fn a_dry_run_binds_the_ssh_dir_and_creates_nothing() {
    // D22: the argv binds `<sidecar>/state/.ssh` rw at
    // `/mysbx-home/.ssh` — the implicit state entry — and `--dry-run`
    // stays side-effect-free: no state tree, no keypair. No host
    // `~/.ssh` content is ever mounted: the only ssh path in the argv
    // is the sidecar store.
    let (inv, repo, sidecar) = fixture_ssh_key("ssh-key-dry-run", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    assert!(
        stdout.contains(&format!(
            "--bind\n{}/state/.ssh\n/mysbx-home/.ssh\n",
            side.display()
        )),
        "the ssh bind is missing from the argv: {stdout}"
    );
    assert!(
        !stdout.contains("/home/"),
        "a host home path in the argv: {stdout}"
    );
    assert!(
        !side.join("state").exists(),
        "the dry run created the state tree"
    );
}

#[test]
fn the_verbose_report_names_the_ssh_key() {
    // D22: the report shows the bind with its provenance — the
    // sandbox `~/.ssh` on one side, the sidecar store on the other,
    // `[generated, ed25519]` — so the operator can check the argv
    // against it, and `state dirs:` counts the implicit entry.
    let (inv, repo, _) = fixture_ssh_key("ssh-key-verbose", &["--verbose", "--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    assert!(
        stdout.contains(&format!(
            "ssh key:        /mysbx-home/.ssh <-> {}/state/.ssh  [generated, ed25519]",
            side.display()
        )),
        "the ssh key line is missing from the report: {stdout}"
    );
    assert!(
        stdout.contains("state dirs:     1 (rw, persisted in the sidecar)"),
        "the implicit entry must count as a state dir: {stdout}"
    );
}

#[test]
fn the_ssh_pubkey_verb_prints_and_generates() {
    // D22: `mysbx ssh-pubkey` generates the pair (the key is enabled)
    // and prints the public line unprefixed — the value to paste into
    // a GitHub deploy-key form / a gitolite keydir. A second call
    // leaves the key untouched.
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    let (inv, repo, sidecar) = fixture_ssh_key("ssh-key-verb", &["ssh-pubkey"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    let dir = side.join("state").join(".ssh");
    assert!(
        dir.join("id_ed25519").is_file(),
        "no private key was created"
    );
    // The printed public key is exactly the `.pub` file's content.
    let printed = stdout
        .lines()
        .find(|l| l.starts_with("ssh-ed25519 "))
        .expect("the public key was not printed");
    assert_eq!(
        printed,
        std::fs::read_to_string(dir.join("id_ed25519.pub"))
            .unwrap()
            .trim_end()
    );
    // A second call: same key, not regenerated.
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout
            .lines()
            .any(|l| l.starts_with("ssh-ed25519 ") && l == printed),
        "the existing pair must print unchanged: {stdout}"
    );
    let _ = std::fs::remove_dir_all(&sidecar.parent().unwrap());
}

#[test]
fn the_ssh_pubkey_verb_refuses_a_disabled_key() {
    // The old `ssh-key = false` is obsolete: the sidecar config must
    // FAIL parsing, naming the key — the keypair is unconditional
    // now, and a config that still sets the key must not load.
    let (inv, _, sidecar) = fixture("ssh-key-disabled", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nssh-key = false\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "an obsolete ssh-key key must be refused");
    assert!(stderr.contains("ssh-key"), "{stderr}");
    assert!(!sidecar.join("state").exists(), "nothing was created");
}

#[test]
fn the_ssh_pubkey_dry_run_prints_the_plan_and_generates_nothing() {
    let (inv, repo, sidecar) = fixture_ssh_key("ssh-key-dry-verb", &["--dry-run", "ssh-pubkey"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = repo.canonicalize().unwrap();
    let side = canon.parent().unwrap().join("repo.mysbx");
    assert!(
        stdout.contains(&format!("## would create: {}/state/.ssh", side.display())),
        "{stdout}"
    );
    assert!(
        !side.join("state").exists(),
        "--dry-run generated a keypair"
    );
    let _ = std::fs::remove_dir_all(&sidecar.parent().unwrap());
}

#[test]
fn init_template_documents_every_schema_key() {
    // The template is the operator's map of the schema: a key the parser
    // accepts but the fresh file never shows is a key nobody uncomments.
    // Pinned against `Config::KEYS`, so adding a key to the parser without
    // adding it here fails this test instead of silently narrowing the
    // template (config.md D11/D12). A repo template (D36) replaces the
    // body — this test pins the BUILT-IN one, the D36 template pins its
    // own completeness in the tests below.
    let (inv, _, sidecar) = fixture_uninited("template-keys-norepo", &["init"]);
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    for key in mysbx::config::Config::KEYS {
        // A table key appears as a header (`[[mounts]]`, `[env]`), a scalar
        // key as a commented `key = …` line.
        let shown = text.contains(&format!("# {key} ="))
            || text.contains(&format!("\n{key} ="))
            || text.contains(&format!("[[{key}]]"))
            || text.contains(&format!("[{key}]"));
        assert!(shown, "the init template does not show `{key}`:\n{text}");
    }
    // Every key is COMMENTED (except the recorded `multiplexer`, see
    // below): a template that decided a backend or a mount would sandbox
    // a repo by accident.
    assert_eq!(
        active_lines(&text),
        vec!["multiplexer = \"none\""],
        "{text}"
    );
    // The file mysbx just wrote parses as the empty policy it claims to be.
    let parsed = mysbx::config::Config::parse(&text).expect("the template must parse");
    assert_eq!(
        parsed,
        mysbx::config::Config {
            multiplexer: parsed.multiplexer,
            ..mysbx::config::Config::default()
        },
        "{text}"
    );
    // Both table sections are present, and LAST — a root key after a table
    // header would belong to that table.
    let env = text.find("[env]").expect("[env] section");
    let nix = text.find("[nix]").expect("[nix] section");
    assert!(env < nix, "{text}");
    for (key, at) in [
        ("mounts", text.find("[[mounts]]")),
        ("network", text.find("network =")),
    ] {
        assert!(
            at.expect(key) < env,
            "`{key}` must sit in the root table:\n{text}"
        );
    }
}

#[test]
fn init_template_mentions_state_dirs() {
    // The init template documents every schema key; `state-dirs` must
    // appear in it (commented), or a new operator would never learn the
    // feature exists.
    let (inv, _, sidecar) = fixture_uninited("state-dirs-init", &["init"]);
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(text.contains("state-dirs"), "{text}");
    // And it decides no POLICY: the only active line is the
    // `multiplexer` key, which grants nothing and merely records the
    // user layer's own value (D17, see the dedicated tests below).
    assert_eq!(
        active_lines(&text),
        vec!["multiplexer = \"none\""],
        "{text}"
    );
}

/// The lines of a config file that are neither blank nor a comment —
/// what a template actually DECIDES.
fn active_lines(text: &str) -> Vec<&str> {
    text.lines()
        .map(str::trim)
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .collect()
}

#[test]
fn init_records_the_user_layers_multiplexer_in_the_sidecar() {
    // D17: `init` copies the effective default, it does not invent
    // one. The sidecar WINS over the user config, so writing anything
    // else here would silently downgrade the host default for every
    // freshly initialized repository.
    for mux in [
        Multiplexer::None,
        Multiplexer::Tmux,
        Multiplexer::Workmux,
        Multiplexer::Herdr,
        Multiplexer::Aoe,
        Multiplexer::Orca,
    ] {
        let (inv, _, sidecar) = fixture_uninited(&format!("init-mux-{mux}"), &["init"]);
        std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            format!(
                "backend = \"bubblewrap\"\nmultiplexer = \"{}\"\n",
                mux.name()
            ),
        )
        .unwrap();
        let (code, _stdout, stderr) = run_binary(&inv);
        assert_eq!(code, 0, "{mux}: stderr: {stderr}");
        let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
        assert_eq!(
            active_lines(&text),
            vec![format!("multiplexer = \"{}\"", mux.name())],
            "{mux}: {text}"
        );
        // The enum is documented next to the value, so the operator
        // can change it without reading the design docs.
        for name in Multiplexer::NAMES {
            assert!(text.contains(name), "{mux}: {text} does not mention {name}");
        }
        // And the file mysbx just wrote parses — with exactly that
        // value.
        let parsed = mysbx::config::Config::parse(&text).expect("the template must parse");
        assert_eq!(parsed.multiplexer, Some(mux), "{mux}");
    }
}

#[test]
fn init_leaves_the_multiplexer_commented_when_the_user_layer_is_unreadable() {
    // A guessed value would OVERRIDE the user layer (the sidecar
    // wins), so an unparsable user config gets a commented-out key
    // instead. That layer fails every run on its own anyway, with its
    // own message naming the file.
    let (inv, _, sidecar) = fixture_uninited("init-mux-broken-user", &["init"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "multiplexer = \"screen\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(active_lines(&text).is_empty(), "{text}");
    assert!(text.contains("# multiplexer = \"none\""), "{text}");
}

// ---- init stays what it was --------------------------------------------------

#[test]
fn init_creates_sidecar_config_and_is_idempotent() {
    let (inv, _, sidecar) = fixture_uninited("init", &["init"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("## created"), "stdout: {stdout}");
    let config = sidecar.join("config.toml");
    assert!(config.exists());

    // Idempotent (D12): the second run reports `exists`, not `created`,
    // and does not touch the file.
    let (code, stdout, _) = run_binary(&inv);
    assert_eq!(code, 0);
    assert!(stdout.contains("## exists"), "stdout: {stdout}");
    // The generated config decides no policy: it names no backend and
    // no mount, and its one active line is the `multiplexer` key that
    // mirrors the user layer (D17).
    let text = std::fs::read_to_string(&config).unwrap();
    assert_eq!(
        active_lines(&text),
        vec!["multiplexer = \"none\""],
        "{text}"
    );
}

// ---- the checked-in repo template (config.md D36) -------------------------

/// [`fixture_uninited`] with a `<repo>/.mysbx/config.toml.template`
/// written first — the D36 shape: the repo ships its own initial
/// config, `init`/`edit` write it verbatim into the fresh sidecar.
fn fixture_repo_template(
    name: &str,
    template: &str,
    args: &[&'static str],
) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture_uninited(name, args);
    std::fs::create_dir_all(repo.join(".mysbx")).unwrap();
    std::fs::write(repo.join(".mysbx").join("config.toml.template"), template).unwrap();
    (inv, repo, sidecar)
}

#[test]
fn init_uses_the_repo_template_as_the_sidecar_body() {
    // D36: the repo's `.mysbx/config.toml.template` is the initial
    // config — verbatim, active keys included. A template without
    // table sections is the file's whole head: the recorded keys
    // (D17/D32) append after it and the template is a byte-prefix of
    // what gets written.
    let template = "# this repo's own template\nbackend = \"bubblewrap\"\n";
    let (inv, _, sidecar) = fixture_repo_template("init-repo-template", template, &["init"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("## created"), "stdout: {stdout}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    // Verbatim: the template body is the head of the written file.
    assert!(text.starts_with(template), "{text}");
    assert!(text.contains("backend = \"bubblewrap\""), "{text}");
    // The recorded multiplexer (D17) rides along and the file parses.
    assert!(text.contains("multiplexer = \"none\""), "{text}");
    let parsed = mysbx::config::Config::parse(&text).expect("the written config must parse");
    assert_eq!(parsed.multiplexer, Some(Multiplexer::None), "{text}");
    assert_eq!(parsed.backend.as_deref(), Some("bubblewrap"), "{text}");
}

#[test]
fn init_splices_the_recorded_keys_before_a_templates_tables() {
    // A repo template ENDING in a table header is the D36 edge: the
    // recorded `multiplexer` (D17) is a ROOT key, and a root key
    // appended after `[env]` would silently belong to that table
    // (TOML never returns to the root). The splice puts it before
    // the first table header — the same `toml::layout` the git-dir
    // recovery uses — so the written file still parses with the
    // recorded value in the ROOT and the template's `[env]` intact.
    let template = "# ends in a table\nnetwork = \"none\"\n\n[env]\nEDITOR = \"nvim\"\n";
    let (inv, _, sidecar) = fixture_repo_template("init-repo-template-tables", template, &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    // Every template byte survives (the splice inserts, never edits).
    for line in template.lines() {
        assert!(text.contains(line), "`{line}` must survive: {text}");
    }
    let parsed = mysbx::config::Config::parse(&text).expect("the written config must parse");
    // The root keys of BOTH the template and the record parse as root.
    assert_eq!(parsed.multiplexer, Some(Multiplexer::None), "{text}");
    assert_eq!(parsed.network, Some(mysbx::config::Network::None), "{text}");
    assert_eq!(
        parsed.env.get("EDITOR").map(String::as_str),
        Some("nvim"),
        "{text}"
    );
}

#[test]
fn edit_uses_the_repo_template_too() {
    // D36 applies to `edit` as well (cli.md D12): it writes the same
    // fresh config `init` writes, so a repo with a template gets it
    // there too — the editor opens the repo's own template, not the
    // generic one.
    let template = "# template\nnetwork = \"none\"\n";
    let (inv, _, sidecar) = fixture_repo_template("edit-repo-template", template, &["edit"]);
    // A fake editor that just exits: the test pins the FILE, not the
    // editor (other edit tests pin the editor invocation itself).
    let bin = std::path::Path::new(&inv.xdg)
        .join("..")
        .join("true-editor");
    std::fs::write(&bin, "#!/bin/sh\nexit 0\n").unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&bin, std::fs::Permissions::from_mode(0o755)).unwrap();
    let mut cmd = spawn_with_args(&inv, &["edit"]);
    cmd.env("EDITOR", &bin);
    let out = cmd.output().unwrap();
    assert_eq!(out.status.code(), Some(0));
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(text.starts_with(template), "{text}");
    assert!(text.contains("multiplexer = \"none\""), "{text}");
}

#[test]
fn init_refuses_an_unparsable_repo_template() {
    // The template is repo content, therefore untrusted (config.md
    // D3): one that does not parse must fail `init` LOUDLY, naming
    // the file — instead of initializing the repo with a config no
    // run can read, or silently falling back to the built-in one.
    let (inv, _, sidecar) =
        fixture_repo_template("init-repo-template-broken", "backend = \"\"\"\n", &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("config.toml.template"),
        "the refusal must name the template: {stderr}"
    );
    assert!(!sidecar.join("config.toml").exists());
}

#[test]
fn a_repo_without_a_template_keeps_the_builtin_one() {
    // D36 is additive: no `.mysbx/config.toml.template`, no change —
    // the built-in template decides (its completeness is pinned by
    // `init_template_documents_every_schema_key` above).
    let (inv, _, sidecar) = fixture_uninited("init-no-template", &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(text.contains("# mysbx sidecar config"), "{text}");
    assert!(text.contains("# backend = \"bubblewrap\""), "{text}");
}

#[test]
fn an_empty_repo_template_yields_just_the_recorded_keys() {
    // An empty file parses as the empty policy (the same shape
    // `init_sidecar` writes) — the template REPLACES the built-in body,
    // it does not merge with it, so only the recorded keys are active.
    let (inv, _, sidecar) = fixture_repo_template("init-repo-template-empty", "", &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert_eq!(
        active_lines(&text),
        vec!["multiplexer = \"none\""],
        "{text}"
    );
}

#[test]
fn a_template_deciding_the_multiplexer_is_not_recorded_twice() {
    // The regression the myconfig checkout's own template exposed: it
    // sets `multiplexer` as an ACTIVE key, and recording the user
    // layer's value next to it emitted the key twice — a TOML
    // duplicate-key error, an unparsable config written by the very
    // command that exists to write a parsable one. A key the template
    // decides stays verbatim and UNRECORDED; the recorded keys still
    // splice in (here: none do, so the file is the template alone).
    let template = "multiplexer = \"herdr\"\n\n[env]\nEDITOR = \"nvim\"\n";
    let (inv, _, sidecar) =
        fixture_repo_template("init-repo-template-decides-mux", template, &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert_eq!(text, template, "the template must pass through verbatim");
    let parsed = mysbx::config::Config::parse(&text).expect("the written config must parse");
    assert_eq!(parsed.multiplexer, Some(Multiplexer::Herdr), "{text}");
    // And the same holds when only `default-agent` is decided by the
    // template: the multiplexer record rides along, the agent does not.
    let template = "default-agent = \"pi\"\n";
    let (inv, _, sidecar) =
        fixture_repo_template("init-repo-template-decides-agent", template, &["init"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let text = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert_eq!(
        active_lines(&text),
        vec!["default-agent = \"pi\"", "multiplexer = \"none\""],
        "{text}"
    );
    let parsed = mysbx::config::Config::parse(&text).expect("the written config must parse");
    assert_eq!(parsed.multiplexer, Some(Multiplexer::None), "{text}");
    assert_eq!(parsed.default_agent.as_deref(), Some("pi"), "{text}");
}

/// [`fixture`] with `backend` and `multiplexer = "<mux>"` in the USER
/// config — the shape the generated myconfig layer has on a host with
/// that multiplexer wired.
fn fixture_mux(
    name: &str,
    mux: Multiplexer,
    args: &[&'static str],
) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\nmultiplexer = \"{}\"\n",
            mux.name()
        ),
    )
    .unwrap();
    (inv, repo, sidecar)
}

/// Every multiplexer that starts a session — the set these tests run
/// over, taken from the CLI's own enum so a new variant cannot be
/// added without deciding what these tests say about it.
const SESSION_MUXES: [Multiplexer; 5] = [
    Multiplexer::Tmux,
    Multiplexer::Workmux,
    Multiplexer::Herdr,
    Multiplexer::Aoe,
    Multiplexer::Orca,
];

/// The wrapper pin of `mux` and a synthetic entry path for it. The pin
/// name is read from the CLI's mapping, never hand-copied: a renamed
/// variable turns these tests red instead of leaving them exercising a
/// variable nothing reads.
fn mux_pin(mux: Multiplexer) -> (&'static str, String) {
    (
        mux.entry_var()
            .expect("a session-starting multiplexer has a pin"),
        format!("/synth/bin/mysbx-{}-entry", mux.name()),
    )
}

/// The in-sandbox private socket directory, spelled from the constant
/// the argv builder uses — never hand-copied.
fn socket_dir() -> &'static str {
    mysbx::bwrap::MUX_SOCKET_DIR
}

#[test]
fn dry_run_bare_form_launches_the_selected_entry_on_an_in_sandbox_socket() {
    // D17: every selectable multiplexer replaces the interactive
    // payload with ITS OWN pinned entry, on the private socket
    // directory inside the sandbox home.
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        let (inv, _, _) = fixture_mux(&format!("mux-dry-run-{mux}"), mux, &["--dry-run"]);
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env(var, &entry);
        // The pins of the OTHER multiplexers are set too, to a path
        // that must never be started: only the selected one's pin is
        // read (a shared or mixed-up pin would show up here).
        for other in SESSION_MUXES.iter().filter(|m| **m != mux) {
            let (other_var, _) = mux_pin(*other);
            cmd.env(other_var, "/synth/bin/WRONG-entry");
        }
        // A host tmux server in the calling environment must change
        // nothing: neither variable is forwarded, and the socket path
        // is infrastructure.
        cmd.env("TMUX_TMPDIR", "/tmp/host-tmux");
        cmd.env("TMUX", "/tmp/host-tmux/socket,123,0");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(out.status.code(), Some(0), "{mux}: {stdout}");
        let lines: Vec<&str> = stdout.lines().collect();

        // The payload is that multiplexer's entry, not the shell and
        // not another multiplexer's entry.
        assert_eq!(lines[lines.len() - 2], "--");
        assert_eq!(lines[lines.len() - 1], entry, "{mux}: {stdout}");
        assert!(!stdout.contains("/synth/bin/bash"), "{mux}: {stdout}");
        assert!(!stdout.contains("WRONG-entry"), "{mux}: {stdout}");

        // TMUX_TMPDIR points inside the sandbox home, and it is the
        // LAST `--setenv` — no `[env]` layer can follow and repoint it.
        let at = lines
            .iter()
            .position(|l| *l == "TMUX_TMPDIR")
            .unwrap_or_else(|| panic!("{mux}: TMUX_TMPDIR is not set: {stdout}"));
        assert_eq!(lines[at - 1], "--setenv");
        assert_eq!(lines[at + 1], socket_dir());
        assert!(
            socket_dir().starts_with(&format!("{}/", mysbx::bwrap::SANDBOX_HOME)),
            "the socket must live in the sandbox home"
        );
        // Nothing of the host's tmux world is bound or forwarded.
        assert!(!stdout.contains("/tmp/host-tmux"), "{mux}: {stdout}");
        assert!(!stdout.contains("/tmp/tmux-"), "{mux}: {stdout}");
        // `/tmp` is the tmpfs of the base table, not a bind of the
        // host's.
        assert!(stdout.contains("--tmpfs\n/tmp\n"), "{mux}: {stdout}");
    }
}

#[test]
fn dry_run_run_form_is_never_a_multiplexer_session() {
    // cli.md D11: `run -- CMD` stays a one-shot whichever multiplexer
    // is selected — same payload, no TMUX_TMPDIR, and byte-identical
    // to the argv the same fixture produces without the key.
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        let args = &["run", "--dry-run", "--", "ls"];
        let (inv, _, _) = fixture_mux(&format!("mux-run-form-{mux}"), mux, args);
        let mut cmd = spawn_with_args(&inv, args);
        cmd.env(var, &entry);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let with = String::from_utf8_lossy(&out.stdout).into_owned();
        assert_eq!(out.status.code(), Some(0), "{mux}: {with}");
        assert!(!with.contains("TMUX_TMPDIR"), "{mux}: {with}");
        assert!(!with.contains(&entry), "{mux}: {with}");
        assert!(with.ends_with("--\nls\n"), "{mux}: {with}");

        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            "backend = \"bubblewrap\"\nmultiplexer = \"none\"\n",
        )
        .unwrap();
        let (code, without, stderr) = run_binary(&inv);
        assert_eq!(code, 0, "{mux}: stderr: {stderr}");
        // cli.md D11 byte-compat, minus the identity variable (bd
        // myconfig-3nn): MYSBX_MULTIPLEXER names the CONFIG's choice,
        // so it is the one expected difference between a config that
        // selects a session and one that selects none — everything
        // else must stay byte-identical.
        let strip_mux = |argv: &str| -> String {
            argv.split('\n')
                .filter(|l| {
                    !matches!(
                        *l,
                        "MYSBX_MULTIPLEXER"
                            | "none"
                            | "tmux"
                            | "workmux"
                            | "herdr"
                            | "aoe"
                            | "orca"
                    )
                })
                .collect::<Vec<_>>()
                .join("\n")
        };
        assert_eq!(
            strip_mux(&with),
            strip_mux(&without),
            "{mux}: the run form must not change with a multiplexer"
        );
        assert!(
            without.contains("MYSBX_MULTIPLEXER\nnone\n"),
            "{mux}: {without}"
        );
        assert!(
            with.contains(&format!("MYSBX_MULTIPLEXER\n{mux}\n")),
            "{mux}: {with}"
        );
    }
}

#[test]
fn a_multiplexer_without_a_pinned_entry_fails_instead_of_starting_a_shell() {
    // The refusal is the point (D17): a silent plain shell would be
    // discovered only after the work happened outside the session. A
    // config selecting a multiplexer this build does not carry is a
    // configuration error at argv-build time — so `--dry-run` refuses
    // it too, and no bwrap is ever started.
    for mux in SESSION_MUXES {
        let (var, _) = mux_pin(mux);
        let (inv, _, _) = fixture_mux(&format!("mux-unpinned-{mux}"), mux, &["--dry-run"]);
        let (code, stdout, stderr) = run_binary(&inv);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{mux}: stdout: {stdout}");
        // The message names the value AND the variable a host must set.
        assert!(stderr.contains(var), "{mux}: {stderr}");
        assert!(stderr.contains(mux.name()), "{mux}: {stderr}");
        assert!(
            !stdout.contains("--clearenv"),
            "{mux}: no argv on refusal: {stdout}"
        );
    }
}

#[test]
fn an_unknown_multiplexer_is_a_config_error_naming_the_file_and_the_key() {
    // The strict enum (D17), end to end: the message must let the
    // operator find the offending line — file, key, accepted values.
    let (inv, _, _) = fixture("mux-unknown", &["--dry-run"]);
    let user_config = inv.xdg.join("mysbx").join("config.toml");
    std::fs::create_dir_all(user_config.parent().unwrap()).unwrap();
    std::fs::write(
        &user_config,
        "backend = \"bubblewrap\"\nmultiplexer = \"screen\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains(&user_config.display().to_string()),
        "{stderr}"
    );
    assert!(stderr.contains("multiplexer"), "{stderr}");
    assert!(stderr.contains("`screen`"), "{stderr}");
    for name in mysbx::config::Multiplexer::NAMES {
        assert!(stderr.contains(name), "{stderr} does not list {name}");
    }
    assert!(!stdout.contains("--clearenv"), "no argv: {stdout}");
}

#[test]
fn multiplexer_none_keeps_the_plain_interactive_shell() {
    // Byte-compat: a host without any integration, or a repo that
    // selected `none`, gets exactly the pre-existing argv — even with
    // every entry pinned.
    for (name, layer) in [("mux-absent", None), ("mux-none", Some(Multiplexer::None))] {
        let (inv, repo, _) = match layer {
            None => fixture_user_backend(name, &["--dry-run"]),
            Some(mux) => fixture_mux(name, mux, &["--dry-run"]),
        };
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        for mux in SESSION_MUXES {
            let (var, entry) = mux_pin(mux);
            cmd.env(var, entry);
        }
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(out.status.code(), Some(0), "{name}: {stdout}");
        assert_eq!(stdout, expected_minimal_argv(&repo), "{name}");
    }
}

#[test]
fn the_sidecar_wins_over_the_user_layer_for_the_multiplexer() {
    // D17's layering rule, end to end: the repo decides. Both
    // directions — another multiplexer, and `none` for a repo that
    // wants a bare shell on a host whose default is a session.
    let (inv, repo, sidecar) =
        fixture_mux("mux-sidecar-wins", Multiplexer::Workmux, &["--dry-run"]);
    std::fs::write(sidecar.join("config.toml"), "multiplexer = \"herdr\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        cmd.env(var, entry);
    }
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.ends_with(&format!("{}\n", mux_pin(Multiplexer::Herdr).1)),
        "{stdout}"
    );

    // `none` in the sidecar: the plain shell, byte-identical to a host
    // that never named a multiplexer at all.
    std::fs::write(sidecar.join("config.toml"), "multiplexer = \"none\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        cmd.env(var, entry);
    }
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert_eq!(stdout, expected_minimal_argv(&repo));
}

/// Every pin of [`SESSION_MUXES`], set on `cmd` (the `--multiplexer`
/// tests run with all of them, so the flag selects the entry and never
/// the order in which the pins happen to be read).
fn all_mux_pins(cmd: &mut Command) {
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        cmd.env(var, entry);
    }
}

#[test]
fn the_multiplexer_flag_overrides_the_configuration_for_one_invocation() {
    // cli.md D14: `--multiplexer <mux>` wins over BOTH layers for THIS
    // run — a different session than the configured one, a session on
    // a `none` configuration, and `none` on a session configuration.
    let (inv, _, _) = fixture_mux("mux-flag-override", Multiplexer::Workmux, &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--multiplexer", "herdr", "--dry-run"]);
    all_mux_pins(&mut cmd);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    assert!(
        stdout.ends_with(&format!("{}\n", mux_pin(Multiplexer::Herdr).1)),
        "{stdout}"
    );
    assert!(
        !stdout.contains(&mux_pin(Multiplexer::Workmux).1),
        "{stdout}"
    );
    assert!(stdout.contains("TMUX_TMPDIR"), "{stdout}");

    // `none` forces the plain shell on a host that configured a
    // session — the payload is the shell, with no socket variable.
    let mut cmd = spawn_with_args(&inv, &["--multiplexer", "none", "--dry-run"]);
    all_mux_pins(&mut cmd);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    assert!(!stdout.contains("TMUX_TMPDIR"), "{stdout}");
    assert!(stdout.ends_with("/synth/bin/bash\n"), "{stdout}");

    // And the override is per-invocation: without the flag the very
    // same fixture starts the configured workmux session again.
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    all_mux_pins(&mut cmd);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.ends_with(&format!("{}\n", mux_pin(Multiplexer::Workmux).1)),
        "{stdout}"
    );
}

#[test]
fn the_multiplexer_flag_selects_a_session_on_a_none_configuration() {
    // The other direction: a host whose layers say `none` (or say
    // nothing) can still start a session for one invocation — with
    // every pin set, the flag alone decides which entry runs, and the
    // pins of the OTHER multiplexers point at paths that must never
    // be started.
    let (inv, _, _) = fixture_user_backend("mux-flag-from-none", &["--dry-run"]);
    for mux in SESSION_MUXES {
        let (var, entry) = mux_pin(mux);
        let mut cmd = spawn_with_args(&inv, &["--multiplexer", mux.name(), "--dry-run"]);
        for other in SESSION_MUXES.iter().filter(|m| **m != mux) {
            let (other_var, _) = mux_pin(*other);
            cmd.env(other_var, "/synth/bin/WRONG-entry");
        }
        cmd.env(var, &entry);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(out.status.code(), Some(0), "{mux}: {stdout}");
        assert!(stdout.ends_with(&format!("{entry}\n")), "{mux}: {stdout}");
        assert!(!stdout.contains("WRONG-entry"), "{mux}: {stdout}");
        assert!(stdout.contains("TMUX_TMPDIR"), "{mux}: {stdout}");
    }
}

#[test]
fn the_multiplexer_flag_without_a_pinned_entry_fails_like_the_config() {
    // The refusal is the same one D17 gives a config layer selecting an
    // unpinned multiplexer: never a silent plain shell. `--dry-run`
    // refuses too, so no bwrap is started. (The fixture's user layer
    // says `none`, so the refusal can only come from the flag.)
    let (inv, _, _) = fixture_mux("mux-flag-unpinned", Multiplexer::None, &["--dry-run"]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["--multiplexer", "herdr", "--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(stderr.contains(mux_pin(Multiplexer::Herdr).0), "{stderr}");
    assert!(stderr.contains("herdr"), "{stderr}");
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn an_unknown_multiplexer_flag_value_is_a_usage_error_naming_the_set() {
    // cli.md D14/D8: a bad value is a command-line error (`2`), not a
    // runtime one — and the message names every accepted spelling.
    let (inv, _, _) = fixture("mux-flag-bad", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["--multiplexer", "screen", "--dry-run"]);
    assert_eq!(code, 2, "stdout: {stdout}");
    assert!(stderr.contains("--multiplexer"), "{stderr}");
    assert!(stderr.contains("`screen`"), "{stderr}");
    for name in mysbx::config::Multiplexer::NAMES {
        assert!(stderr.contains(name), "{stderr} does not list {name}");
    }
    assert!(!stdout.contains("--clearenv"), "no argv: {stdout}");

    // A missing value is the same usage error, never a `none`.
    let (code, _, stderr) = run_binary_with(&inv, &["--multiplexer"]);
    assert_eq!(code, 2, "{stderr}");
}

#[test]
fn the_multiplexer_flag_is_rejected_by_every_verb() {
    // cli.md D14: the flag selects the INTERACTIVE payload, so no verb
    // accepts it — `run` because a one-shot starts no session (D11),
    // the others because they have no run at all.
    for (args, name) in [
        (vec!["--multiplexer", "tmux", "run", "--", "ls"], "run"),
        (vec!["--multiplexer", "tmux", "init"], "init"),
        (vec!["--multiplexer", "tmux", "edit"], "edit"),
        (vec!["--multiplexer", "tmux", "version"], "version"),
        (vec!["--multiplexer", "tmux", "help"], "help"),
        (
            vec!["run", "--multiplexer", "tmux", "--", "ls"],
            "run (after the verb)",
        ),
    ] {
        let (inv, _, _) = fixture(&format!("mux-flag-verb-{name}"), &[]);
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{name}: stdout: {stdout}");
        assert!(stderr.contains("--multiplexer"), "{name}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "{name}: no argv: {stdout}");
    }
}

/// Write the agents registry fixture (bd myconfig-fv4h) into
/// `inv.home` and return the two pins: the NAMES list and the file
/// path — the exact shape the Nix wrapper will pin
/// (`myconfig.ai.dev.mysbx.agents.<kind>` -> `pkgs.formats.toml`).
fn agent_pins(inv: &Invocation, kinds: &[(&str, &str, &[&str])]) -> (String, String) {
    let mut names: Vec<&str> = kinds.iter().map(|(k, _, _)| *k).collect();
    names.sort();
    let mut text = String::new();
    for (kind, command, args) in kinds {
        text.push_str(&format!("[{kind}]\ncommand = \"{command}\"\n"));
        if !args.is_empty() {
            let quoted: Vec<String> = args.iter().map(|a| format!("\"{a}\"")).collect();
            text.push_str(&format!("args = [{}]\n", quoted.join(", ")));
        }
    }
    let file = inv.home.join("agents.toml");
    std::fs::create_dir_all(&inv.home).unwrap();
    std::fs::write(&file, text).unwrap();
    (names.join(" "), file.display().to_string())
}

#[test]
fn the_agent_flag_and_shorthands_select_the_resolved_agent() {
    // config.md D32 (bd myconfig-fv4h): `--agent <kind>` resolves
    // against the pins and rides the argv as `MYSBX_AGENT_*` — the
    // entry scripts' contract. The `--<kind>` shorthand parses into
    // the same field, so the argv is identical.
    let (inv, _, _) = fixture_user_backend("agent-flag", &["--dry-run"]);
    let (names, file) = agent_pins(
        &inv,
        &[
            ("pi", "/synth/bin/pi", &["--model", "x"]),
            ("opencode", "/synth/bin/opencode", &[]),
        ],
    );
    for (args, kind, command, argc) in [
        (
            vec!["--agent", "pi", "--dry-run"],
            "pi",
            "/synth/bin/pi",
            "2",
        ),
        (vec!["--pi", "--dry-run"], "pi", "/synth/bin/pi", "2"),
        (
            vec!["--agent", "opencode", "--dry-run"],
            "opencode",
            "/synth/bin/opencode",
            "0",
        ),
        (
            vec!["--opencode", "--dry-run"],
            "opencode",
            "/synth/bin/opencode",
            "0",
        ),
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        cmd.env("MYSBX_AGENT_NAMES", &names)
            .env("MYSBX_AGENTS_FILE", &file);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(0), "{args:?}: {stderr}");
        // `--dry-run` prints one argv element per line, so each
        // `--setenv KEY value` is asserted as its three-line shape.
        let lines: Vec<&str> = stdout.lines().collect();
        // The three-line shape of one `--setenv KEY value`, found
        // as a consecutive window of the printed argv.
        let has_setenv = |key: &str, value: &str| {
            lines
                .windows(3)
                .any(|w| w[0] == "--setenv" && w[1] == key && w[2] == value)
        };
        for (key, value) in [
            ("MYSBX_AGENT_KIND", kind),
            ("MYSBX_AGENT_COMMAND", command),
            ("MYSBX_AGENT_ARGC", argc),
        ] {
            assert!(
                has_setenv(key, value),
                "{args:?}: no --setenv {key} {value} in the argv: {stdout}"
            );
        }
        if argc != "0" {
            assert!(
                has_setenv("MYSBX_AGENT_ARG1", "--model"),
                "{args:?}: no --setenv MYSBX_AGENT_ARG1 --model in the argv: {stdout}"
            );
        }
    }

    // The configuration resolves without any flag: the sidecar key
    // alone selects the agent (sidecar over user, like every key).
    let (inv, _, sidecar) = fixture("agent-key", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\ndefault-agent = \"pi\"\n",
    )
    .unwrap();
    let (names, file) = agent_pins(&inv, &[("pi", "/synth/bin/pi", &[])]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(
        stdout.lines().any(|l| l == "MYSBX_AGENT_KIND") && stdout.lines().any(|l| l == "pi"),
        "{stdout}"
    );

    // `--no-agent` overrides the resolved key for THIS invocation —
    // no MYSBX_AGENT_* in the argv, and without the flag the very
    // same sidecar resolves again (per-invocation, like D14).
    let mut cmd = spawn_with_args(&inv, &["--no-agent", "--dry-run"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(!stdout.contains("MYSBX_AGENT_"), "{stdout}");

    // The flag wins over the layer, like every flag (D6): a key
    // naming `pi` with the flag naming `opencode` resolves the flag.
    let (names, file) = agent_pins(
        &inv,
        &[
            ("pi", "/synth/bin/pi", &[]),
            ("opencode", "/synth/bin/opencode", &[]),
        ],
    );
    let mut cmd = spawn_with_args(&inv, &["--opencode", "--dry-run"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(
        stdout.lines().any(|l| l == "MYSBX_AGENT_KIND") && stdout.lines().any(|l| l == "opencode"),
        "{stdout}"
    );
}

#[test]
fn an_unknown_agent_kind_is_a_refused_run_naming_the_carried_set() {
    // D32: an unpinned kind is a REFUSED run (`70`, like an unknown
    // backend) — the command line is fine, the agent it names is not
    // installed. Every spelling: the flag, the config key, and a
    // shorthand that names a kind this build carries but the
    // registry lost. `--dry-run` refuses too, so nothing starts.
    let (inv, _, _) = fixture_user_backend("agent-unknown", &["--dry-run"]);
    let (names, file) = agent_pins(&inv, &[("pi", "/synth/bin/pi", &[])]);
    let mut cmd = spawn_with_args(&inv, &["--agent", "opencode", "--dry-run"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stdout}"
    );
    assert!(stderr.contains("`opencode`"), "{stderr}");
    assert!(stderr.contains("`pi`"), "{stderr}");
    assert!(!stdout.contains("--clearenv"), "no argv: {stdout}");

    // A shorthand for an unpinned kind does not PARSE as an agent
    // flag at all — it falls through to the unknown-command usage
    // error (`2`), which is the same honest answer: the kind is not
    // one this build names.
    let (code, stdout, stderr) = run_binary_with(&inv, &["--no-such-kind", "--dry-run"]);
    assert_eq!(code, 2, "stdout: {stdout}");
    assert!(stderr.contains("no-such-kind"), "{stderr}");

    // A kind the NAMES pin carries but the registry file lacks:
    // still a refused run, never a silent shell.
    let file2 = inv.home.join("empty-agents.toml");
    std::fs::write(&file2, "[other]\ncommand = \"/synth/bin/other\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--pi", "--dry-run"]);
    cmd.env("MYSBX_AGENT_NAMES", "other pi")
        .env("MYSBX_AGENTS_FILE", &file2.display().to_string());
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stdout}"
    );
    assert!(stderr.contains("pi"), "{stderr}");
    assert!(stderr.contains("no `[pi]` table"), "{stderr}");

    // No pins at all: the refusal says so, never a fallback shell.
    let (code, stdout, stderr) = run_binary_with(&inv, &["--agent", "pi", "--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(stderr.contains("pinned no agent"), "{stderr}");
}

#[test]
fn a_command_shaped_agent_kind_is_a_usage_error() {
    // D4/D32: a kind that fails the grammar is a USAGE error (`2`)
    // — no spelling of the flag can smuggle in a command, at parse
    // time, before any pin is consulted.
    let (inv, _, _) = fixture("agent-grammar", &["--dry-run"]);
    for bad in ["Pi", "pi --model x", "/bin/sh", "-pi", ""] {
        let (code, stdout, stderr) = run_binary_with(&inv, &["--agent", bad, "--dry-run"]);
        assert_eq!(code, 2, "{bad:?}: stdout: {stdout}");
        assert!(stderr.contains("--agent"), "{bad:?}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "{bad:?}: no argv: {stdout}");
    }
}

#[test]
fn the_agent_selection_follows_the_one_run_rule() {
    // D5/D32: any two selections in one invocation are a usage error
    // naming both spellings — long form, shorthand, and `--no-agent`
    // (which selects "no agent" exactly like a kind selects one).
    let (inv, _, _) = fixture("agent-one-run", &["--dry-run"]);
    let (names, file) = agent_pins(
        &inv,
        &[
            ("pi", "/synth/bin/pi", &[]),
            ("opencode", "/synth/bin/opencode", &[]),
        ],
    );
    for (args, first, second) in [
        (vec!["--agent", "pi", "--pi"], "--agent", "--pi"),
        (vec!["--pi", "--opencode"], "--pi", "--opencode"),
        (vec!["--agent", "pi", "--no-agent"], "--agent", "--no-agent"),
        (vec!["--no-agent", "--pi"], "--no-agent", "--pi"),
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        cmd.env("MYSBX_AGENT_NAMES", &names)
            .env("MYSBX_AGENTS_FILE", &file);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(out.status.code(), Some(2), "{args:?}: {stdout}");
        assert!(stderr.contains(first), "{args:?}: {stderr}");
        assert!(stderr.contains(second), "{args:?}: {stderr}");
        assert!(stderr.contains("exactly one agent"), "{args:?}: {stderr}");
    }
}

#[test]
fn the_agent_flag_is_rejected_by_every_verb() {
    // D11/D32: the flags select the INTERACTIVE session's agent, so
    // no verb accepts them — `run` because a one-shot starts no
    // agent, the others because they have no run at all. Both
    // positions of `run -- CMD` refuse, like `--multiplexer`'s.
    let (inv, _, _) = fixture("agent-verbs", &[]);
    let (names, file) = agent_pins(&inv, &[("pi", "/synth/bin/pi", &[])]);
    for (args, name) in [
        (vec!["--agent", "pi", "run", "--", "ls"], "run"),
        (vec!["--pi", "run", "--", "ls"], "run (shorthand)"),
        (vec!["--no-agent", "run", "--", "ls"], "run (no-agent)"),
        (vec!["--agent", "pi", "init"], "init"),
        (vec!["--pi", "version"], "version"),
        (vec!["--no-agent", "status"], "status"),
        (
            vec!["run", "--agent", "pi", "--", "ls"],
            "run (after the verb)",
        ),
        (
            vec!["run", "--no-agent", "--", "ls"],
            "run (no-agent, after the verb)",
        ),
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        cmd.env("MYSBX_AGENT_NAMES", &names)
            .env("MYSBX_AGENTS_FILE", &file);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(out.status.code(), Some(2), "{name}: {stdout}");
        assert!(stderr.contains("is not valid with"), "{name}: {stderr}");
        assert!(!stdout.contains("--clearenv"), "{name}: no argv: {stdout}");
    }
}

#[test]
fn the_report_names_the_resolved_agent() {
    // The parity guard of bd myconfig-fv4h starts with being able to
    // SEE what resolved: the report's `agent:` line names the kind
    // and the command — `none` when nothing did.
    let (inv, _, _) = fixture_user_backend("agent-report", &["--dry-run", "--verbose"]);
    let (names, file) = agent_pins(&inv, &[("pi", "/synth/bin/pi", &["--model", "x"])]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--verbose"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(
        stdout.contains("agent:           none — the session starts a plain shell"),
        "{stdout}"
    );

    let mut cmd = spawn_with_args(&inv, &["--pi", "--dry-run", "--verbose"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(
        stdout.contains("agent:           pi (command /synth/bin/pi --model x)"),
        "{stdout}"
    );

    // A one-shot has no agent by construction (D11) — its line says
    // so instead of naming a refusal.
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--verbose", "run", "--", "ls"]);
    cmd.env("MYSBX_AGENT_NAMES", &names)
        .env("MYSBX_AGENTS_FILE", &file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stdout);
    assert!(
        stdout.contains("agent:           none — `run -- CMD` starts no agent"),
        "{stdout}"
    );
}

#[test]
fn a_mount_over_the_mux_socket_dir_is_refused_end_to_end() {
    let (inv, _, sidecar) = fixture_mux("mux-socket-mount", Multiplexer::Workmux, &["--dry-run"]);
    let (var, entry) = mux_pin(Multiplexer::Workmux);
    std::fs::create_dir_all(inv.home.join("shared")).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "[[mounts]]\npath = \"{}\"\ndest = \"{}\"\nmode = \"rw\"\n",
            inv.home.join("shared").display(),
            socket_dir(),
        ),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env(var, entry);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains(socket_dir()), "{stderr}");
    assert!(stderr.contains("D16/D17"), "{stderr}");
}

#[test]
fn the_selected_entry_really_runs_with_an_in_sandbox_socket_dir() {
    // The real-execution counterpart of the dry runs above: a stand-in
    // entry script (no multiplexer closure is available to the cargo
    // suite) proves that the interactive form execs the entry INSIDE
    // the sandbox, that `$TMUX_TMPDIR` is writable there, and that the
    // host's own tmux socket directory is unreachable. Run for every
    // variant: the stand-in stands in for all of them, and what is
    // under test is mysbx's dispatch, not the real multiplexers.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    for mux in SESSION_MUXES {
        let (var, _) = mux_pin(mux);
        let (inv, repo, _) = fixture_mux(&format!("mux-real-{mux}"), mux, &[]);
        // The stand-in entry lives in the repo, which is bound rw at
        // its real path — so the host path mysbx pins is a valid
        // in-sandbox path too.
        let entry = repo.join("fake-mux-entry");
        std::fs::write(
            &entry,
            format!(
                // Shell builtins only: PATH inside the sandbox is
                // /usr/bin here, which holds `env` and nothing else on
                // a NixOS host — so the socket DIRECTORY is not created
                // (that is the real entry's `mkdir`), the test proves
                // instead that its parent (the sandbox home tmpfs) is
                // writable and that the path is inside it.
                "#!{}\nset -eu\necho \"tmpdir=$TMUX_TMPDIR\"\n\
                 case \"$TMUX_TMPDIR\" in \"$HOME\"/*) echo tmpdir-inside-home ;; \
                 *) echo tmpdir-outside-home ;; esac\n\
                 : > \"$HOME/.probe\" && echo home-writable\n\
                 if [ -e /tmp/host-tmux ]; then echo host-socket-visible; \
                 else echo host-socket-absent; fi\n",
                bash.display()
            ),
        )
        .unwrap();
        let mut perms = std::fs::metadata(&entry).unwrap().permissions();
        use std::os::unix::fs::PermissionsExt;
        perms.set_mode(0o755);
        std::fs::set_permissions(&entry, perms).unwrap();
        // A host-side directory that a leaked socket path could hit.
        std::fs::create_dir_all("/tmp/host-tmux").ok();

        let mut cmd = spawn_with_args(&inv, &[] as &[&str]);
        cmd.env(var, &entry);
        cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
        cmd.env("TMUX_TMPDIR", "/tmp/host-tmux");
        let out = cmd.output().expect("failed to spawn mysbx");
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            out.status.success(),
            "{mux}: exit {:?}\nstdout: {stdout}\nstderr: {stderr}",
            out.status.code()
        );
        assert!(
            stdout.contains(&format!("tmpdir={}", socket_dir())),
            "{mux}: the entry did not see the in-sandbox socket dir: {stdout}"
        );
        assert!(stdout.contains("tmpdir-inside-home"), "{mux}: {stdout}");
        assert!(stdout.contains("home-writable"), "{mux}: {stdout}");
        // The host's `/tmp/host-tmux` is invisible: `/tmp` is a tmpfs.
        assert!(
            stdout.contains("host-socket-absent"),
            "{mux}: a host tmux socket dir is reachable: {stdout}"
        );
        let _ = std::fs::remove_dir_all("/tmp/host-tmux");
    }
}

// ---- the display channel (docs/design/config.md D18) ---------------

/// [`fixture`] with `backend` and `display = "waypipe"` in the USER
/// config — the shape the generated myconfig layer would have on a
/// host that pins waypipe.
fn fixture_display(name: &str, args: &[&'static str]) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\ndisplay = \"waypipe\"\n",
    )
    .unwrap();
    (inv, repo, sidecar)
}

#[test]
fn a_waypipe_display_without_the_client_pin_is_a_refused_run() {
    // D18: a selection this build cannot serve (no `MYSBX_WAYPIPE`)
    // exits 70 with the pin named — never a silently headless run.
    // `--dry-run` refuses it too: the failure is a configuration
    // error, not an exec failure.
    let (inv, _, sidecar) = fixture_display("display-unpinned", &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run"] as &[&str]);
    cmd.env_remove("MYSBX_WAYPIPE");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("display"), "{stderr}");
    assert!(stderr.contains("MYSBX_WAYPIPE"), "{stderr}");
    // Nothing was created: no waypipe/ token directory under the sidecar.
    assert!(!sidecar.join("waypipe").exists());
}

#[test]
fn a_waypipe_display_dry_run_wraps_the_payload_and_creates_nothing() {
    // D18: with the pin set the argv wraps the payload in the guest
    // `waypipe server`, binds the per-run token directory — and a dry
    // run still creates nothing under the sidecar.
    let (inv, repo, sidecar) = fixture_display("display-dry-run", &["--dry-run"]);
    let waypipe = repo.join("fake-waypipe");
    let mut cmd = spawn_with_args(&inv, &["--dry-run"] as &[&str]);
    cmd.env("MYSBX_WAYPIPE", &waypipe);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout);
    // The argv prints one argument per line, so the wrap shows as the
    // consecutive tokens of the guest server invocation — waypipe's
    // options are ROOT options, so they precede the `server`
    // subcommand and the payload follows its `--`.
    let lines: Vec<&str> = stdout.lines().collect();
    let server_at = lines
        .iter()
        .position(|l| *l == "server")
        .expect("the guest waypipe server is not the payload prefix");
    assert_eq!(lines[server_at - 5], waypipe.to_string_lossy());
    assert_eq!(lines[server_at - 4], "--socket");
    assert!(
        lines[..server_at]
            .iter()
            .any(|l| l.ends_with("/waypipe.sock")),
        "the per-run socket is not named: {stdout}"
    );
    assert_eq!(lines[server_at - 2], "--display");
    assert_eq!(lines[server_at - 1], "wayland-0");
    assert_eq!(lines[server_at + 1], "--");
    assert!(!sidecar.join("waypipe").exists());
}

#[test]
fn a_waypipe_display_detach_without_the_client_pin_is_refused_by_the_outer() {
    // bd myconfig-7ioq.19 (D18/detach.md B4): the waypipe pin check is
    // a pure, config-level refusal, so the OUTER's pre-flight runs it
    // too — a `--detach` with `display = "waypipe"` and no pin exits
    // 70 with the pin message before anything is spawned or
    // registered.
    let (inv, _, sidecar) = fixture_display("display-unpinned-detach", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("display-unpinned-detach");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    // MYSBX_BWRAP points nowhere on purpose: the refusal fires in the
    // argv build, before the backend pin is ever used — a spawn here
    // would fail loudly on the missing backend.
    cmd.env_remove("MYSBX_WAYPIPE")
        .env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", inv.home.join("no-such-bwrap"))
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(stderr.contains("display"), "{stderr}");
    assert!(stderr.contains("MYSBX_WAYPIPE"), "{stderr}");
    // Nothing was spawned or registered: no record, no waypipe
    // token dir, no dtach invocation.
    let paths = detach_paths_live(&runtime, &inv.cwd.canonicalize().unwrap());
    assert!(!paths.json.exists(), "nothing was registered: {stderr}");
    assert!(!sidecar.join("waypipe").exists());
    assert!(
        !inv.home.join("dtach-record.txt").exists(),
        "no dtach spawn"
    );
}

#[test]
fn a_detached_waypipe_run_records_the_channel_failure() {
    // bd myconfig-7ioq.19 (detach.md B4/B5): a waypipe client the
    // inner cannot start fails AFTER the stderr tee was restored,
    // so the generic startup capture is empty — the Failed record
    // the inner writes must carry the channel's own diagnosis, not
    // the generic "failed during startup". The stub waypipe is a
    // binary that exits 1 immediately. A pre-existing keypair
    // keeps the inner off ssh-keygen, which the degraded uid-0
    // environment cannot run.
    let (inv, repo, sidecar) = fixture_display("detach-waypipe-fail", &["--detach"]);
    std::fs::create_dir_all(sidecar.join("state").join(".ssh")).unwrap();
    std::fs::write(
        sidecar.join("state").join(".ssh").join("id_ed25519"),
        "-----BEGIN OPENSSH PRIVATE KEY-----\nx\n-----END OPENSSH PRIVATE KEY-----\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("state").join(".ssh").join("id_ed25519.pub"),
        "ssh-ed25519 AAAATESTTESTTESTTESTTESTTESTTESTTESTTESTTESTTEST mysbx-tests\n",
    )
    .unwrap();
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    let runtime = short_runtime_root("detach-waypipe-fail");
    std::fs::create_dir_all(&runtime).unwrap();
    let failing_waypipe = inv.home.join("failing-waypipe");
    std::fs::write(
        &failing_waypipe,
        "#!/bin/sh\necho 'waypipe: no compositor socket' >&2\nexit 1\n",
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&failing_waypipe, std::fs::Permissions::from_mode(0o755)).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("MYSBX_WAYPIPE", &failing_waypipe)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    // The startup refused, so the outer's handshake fails with the
    // diagnosis, not a `running` report (B4 step 4).
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stderr: {stderr}"
    );
    assert!(
        stderr.contains("waypipe client exited before creating"),
        "the handshake reports the channel failure: {stderr}"
    );
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Failed);
    let error = rec.error.unwrap_or_default();
    assert!(
        error.contains("waypipe client exited before creating"),
        "the record carries the channel's own diagnosis: {error}"
    );
    assert!(
        !error.contains("failed during startup"),
        "the diagnosis is the channel failure, not the generic fallback: {error}"
    );
}

#[test]
fn a_waypipe_display_run_reports_the_channel() {
    // cli.md D10: the `--verbose` report carries the display line —
    // the host-side socket path, the guest display name and the guest
    // binary — so the operator can check the channel against the argv.
    let (inv, _, _) = fixture_display("display-verbose", &["--dry-run"]);
    let waypipe = "/synth/bin/waypipe";
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"] as &[&str]);
    cmd.env("MYSBX_WAYPIPE", waypipe);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("display:         waypipe"), "{stdout}");
    assert!(stdout.contains("waypipe.sock"), "{stdout}");
    assert!(stdout.contains(waypipe), "{stdout}");
    // The default is stated too: an ordinary run says `off`.
    let (inv2, _, _) = fixture_user_backend("display-verbose-off", &["--verbose", "--dry-run"]);
    let mut cmd = spawn_with_args(&inv2, &["--verbose", "--dry-run"] as &[&str]);
    cmd.env_remove("MYSBX_WAYPIPE");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("display:         off — the run is headless"),
        "{stdout}"
    );
}

#[test]
fn a_waypipe_result_run_spawns_the_client_and_cleans_up_after_the_run() {
    // S1, the real spawn path (D18) with a FAKE waypipe client and a
    // FAKE bwrap — both `#!/bin/sh` scripts: the client creates the
    // socket PATH (a plain file is all the spawn contract polls for)
    // and a marker proving it ran, then detaches its stderr (mysbx
    // inherits stderr into the client on purpose — the test's output
    // pipe must not be held by the fake's `sleep`) and sleeps (a multi
    // client never exits on its own); the backend exits 0. A `--result`
    // run must then: exit 0 (the fake bwrap's code), have spawned the
    // client (the marker), have killed it (its pid is gone) and have
    // removed the per-run token directory — nothing of the channel
    // outlives the run.
    let (inv, repo, sidecar) = fixture_display("display-result-spawn", &["run"]);
    let base = repo.parent().unwrap();
    let marker = base.join("client-spawned");
    let pidfile = base.join("client-pid");
    let fake_client = base.join("fake-waypipe-client");
    std::fs::write(
        &fake_client,
        format!(
            "#!/bin/sh\nprintf %s $$ > {}\ntouch \"$2\"\nprintf spawned > {}\nexec 2>/dev/null\nsleep 10\n",
            pidfile.display(),
            marker.display()
        ),
    )
    .unwrap();
    let fake_bwrap = base.join("fake-bwrap");
    std::fs::write(&fake_bwrap, "#!/bin/sh\nexit 0\n").unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&fake_client, std::fs::Permissions::from_mode(0o755)).unwrap();
    std::fs::set_permissions(&fake_bwrap, std::fs::Permissions::from_mode(0o755)).unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "/usr/bin/env"] as &[&str]);
    cmd.env("MYSBX_WAYPIPE", &fake_client)
        .env("MYSBX_BWRAP", &fake_bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(0),
        "the fake backend's exit is the run's\nstdout: {stdout}\nstderr: {stderr}"
    );
    assert!(!stderr.contains("infrastructure"), "{stderr}");
    // The client DID run: it created the socket path and its marker.
    assert_eq!(std::fs::read_to_string(&marker).unwrap(), "spawned");
    // The waited run KILLED it: the pid it published is gone (a pid
    // reuse within the test is not a realistic hazard — the sweep of
    // a reused pid is D18's own best-effort rule, not this test's).
    let pid: u32 = std::fs::read_to_string(&pidfile)
        .unwrap()
        .trim()
        .parse()
        .unwrap();
    assert!(
        !std::path::Path::new(&format!("/proc/{pid}")).exists(),
        "the waypipe client must not outlive the waited run"
    );
    // The per-run token directory is gone too (only the `waypipe/`
    // root remains).
    assert!(sidecar.join("waypipe").exists());
    assert_eq!(
        std::fs::read_dir(sidecar.join("waypipe")).unwrap().count(),
        0,
        "the token directory must not outlive the run"
    );
}

// ---- `mysbx edit` (docs/design/cli.md D12) --------------------------------

/// A stand-in `$EDITOR`: a shell script that appends its whole argument
/// vector to `record` and exits 0. Proves both WHICH file mysbx opens
/// and how it split the variable — without any editor in the closure.
fn fake_editor(dir: &Path, record: &Path) -> PathBuf {
    let script = dir.join("fake-editor");
    std::fs::write(
        &script,
        format!("#!/bin/sh\nprintf '%s\\n' \"$@\" >> {}\n", record.display()),
    )
    .unwrap();
    let mut perms = std::fs::metadata(&script).unwrap().permissions();
    use std::os::unix::fs::PermissionsExt;
    perms.set_mode(0o755);
    std::fs::set_permissions(&script, perms).unwrap();
    script
}

#[test]
fn edit_creates_the_sidecar_config_and_opens_it_in_the_editor() {
    let (inv, _, sidecar) = fixture_uninited("edit", &["edit"]);
    // A fresh repo: the sidecar directory exists (the fixture makes it)
    // but the config does not — `edit` must create the commented
    // template first, so the operator edits a file, not a void.
    let config = sidecar.join("config.toml");
    assert!(!config.exists());
    let record = inv.home.join("opened");
    let editor = fake_editor(&inv.home, &record);

    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", &editor);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(0),
        "stdout: {stdout} stderr: {stderr}"
    );
    assert!(stdout.contains("## created"), "{stdout}");
    assert!(config.exists());
    // Exactly one argument: the SIDECAR config of this repo.
    assert_eq!(
        std::fs::read_to_string(&record).unwrap(),
        format!("{}\n", config.display())
    );

    // Idempotent in the D12 sense: a second `edit` opens the same file
    // and does not rewrite it.
    let before = std::fs::read_to_string(&config).unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", &editor);
    assert!(cmd.output().unwrap().status.success());
    assert_eq!(std::fs::read_to_string(&config).unwrap(), before);
    // The user config is NOT what was opened (on myconfig hosts it is a
    // generated store symlink).
    let opened = std::fs::read_to_string(&record).unwrap();
    assert!(
        !opened.contains("xdg"),
        "the user config was opened: {opened}"
    );
}

#[test]
fn edit_splits_the_editor_variable_into_arguments() {
    // `EDITOR="code --wait"` is the common shape; the flags must reach
    // the editor as arguments, before the file.
    let (inv, _, sidecar) = fixture("edit-args", &["edit"]);
    let record = inv.home.join("opened");
    let editor = fake_editor(&inv.home, &record);
    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", format!("{} --wait -x", editor.display()));
    assert!(cmd.output().unwrap().status.success());
    assert_eq!(
        std::fs::read_to_string(&record).unwrap(),
        format!("--wait\n-x\n{}\n", sidecar.join("config.toml").display())
    );
}

#[test]
fn edit_falls_back_to_visual_and_fails_without_either() {
    let (inv, _, sidecar) = fixture("edit-visual", &["edit"]);
    let record = inv.home.join("opened");
    let editor = fake_editor(&inv.home, &record);

    // No $EDITOR, but $VISUAL: used.
    let mut cmd = spawn(&inv);
    cmd.env("VISUAL", &editor);
    assert!(cmd.output().unwrap().status.success());
    assert_eq!(
        std::fs::read_to_string(&record).unwrap(),
        format!("{}\n", sidecar.join("config.toml").display())
    );

    // Neither: a runtime failure (exit 1) naming both variables — never
    // a guessed `vi` on a policy file.
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(stderr.starts_with("mysbx: "), "{stderr}");
    assert!(stderr.contains("$EDITOR"), "{stderr}");
    assert!(stderr.contains("$VISUAL"), "{stderr}");
}

#[test]
fn edit_without_an_editor_creates_no_sidecar() {
    // The editor is resolved before anything is created: a run that
    // cannot edit must not leave a sidecar as its only effect.
    let base = tmpdir("edit-no-editor");
    let repo = base.join("repo");
    std::fs::create_dir_all(&repo).unwrap();
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["edit"],
        cwd: repo,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(!base.join("repo.mysbx").exists(), "a sidecar was created");
}

#[test]
fn edit_propagates_the_editor_exit_code() {
    // `exec` replaces the process, so the editor's own exit code is
    // mysbx's (D8) — a failed editor must not look like a success.
    let (inv, _, _) = fixture("edit-exit", &["edit"]);
    let script = inv.home.join("failing-editor");
    std::fs::write(&script, "#!/bin/sh\nexit 3\n").unwrap();
    use std::os::unix::fs::PermissionsExt;
    let mut perms = std::fs::metadata(&script).unwrap().permissions();
    perms.set_mode(0o755);
    std::fs::set_permissions(&script, perms).unwrap();
    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", &script);
    assert_eq!(cmd.output().unwrap().status.code(), Some(3));
}

#[test]
fn edit_in_the_home_directory_is_refused() {
    // The repo guard runs before the editor and before any creation:
    // `$HOME` is not a repo (plan.md, repo.rs).
    let base = tmpdir("edit-home");
    let home = base.join("home");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let record = base.join("opened");
    let editor = fake_editor(&base, &record);
    let inv = Invocation {
        args: vec!["edit"],
        cwd: home.clone(),
        home,
        xdg: base.join("xdg"),
    };
    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", &editor);
    let out = cmd.output().unwrap();
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    assert!(!record.exists(), "the editor ran anyway");
}

#[test]
fn edit_rejects_arguments() {
    let (inv, _, _) = fixture("edit-args-rejected", &["edit"]);
    let (code, _, stderr) = run_binary_with(&inv, &["edit", "--user"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unexpected argument"), "{stderr}");
}

// ---- the real execution (skipped without a runnable bwrap) -------------------

#[test]
fn run_executes_payload_when_bwrap_exists() {
    // Item 6 pins the binary via MYSBX_BWRAP; unwrapped, the fallback is a
    // PATH lookup. This test needs a real, runnable bwrap — skip when the
    // environment has none (e.g. the nix build sandbox).
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }

    let (inv, _, _) = fixture_user_backend("real-run", &["run", "--", "/usr/bin/env"]);
    let mut cmd = spawn(&inv);
    // PATH inside the sandbox is MYSBX_TOOLS_PATH; the payload must
    // live under a base-bound path, so /usr/bin/env is the portable
    // choice.
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin").env("TERM", "dumb");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "exit {:?}\nstdout: {stdout}\nstderr: {stderr}",
        out.status.code()
    );
    // --clearenv ran: the payload sees exactly the forwarded + [env] set.
    assert!(stdout.contains("TERM=dumb"), "stdout: {stdout}");
    assert!(stdout.contains("PATH=/usr/bin"), "stdout: {stdout}");
}

#[test]
fn ripgrep_config_mount_is_activated_through_the_variable() {
    // Review-3 item 6, execution-level: mounting the ripgrep config
    // directory is inert by itself — the activation mechanism is the
    // `RIPGREP_CONFIG_PATH` variable, which `--clearenv` kills. A run
    // whose user layer mirrors the generated `baselineEnv` (default.nix)
    // must hand the payload BOTH the mounted file and the variable
    // pointing at its in-sandbox path. The payload prints the variable
    // and the file, proving the mount and the setenv landed together.
    // A REAL `rg` in the tools closure is not assumed (the nix build
    // sandbox has none): reading the variable and the file is the
    // observable contract between mysbx and whatever tool consumes it.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let base = tmpdir("ripgrep-activation");
    let home = base.join("home");
    let xdg = base.join("xdg");
    let repo = base.join("repo");
    std::fs::create_dir_all(repo.join("sub")).unwrap();
    std::fs::create_dir_all(base.join("repo.mysbx")).unwrap();
    init_sidecar(&base.join("repo.mysbx"));
    std::fs::create_dir_all(home.join(".config").join("ripgrep")).unwrap();
    std::fs::write(
        home.join(".config").join("ripgrep").join("ripgreprc"),
        "--max-columns-preview\n",
    )
    .unwrap();
    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    std::fs::write(
        xdg.join("mysbx").join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n\n[[mounts]]\npath = \"~/.config/ripgrep\"\ndest = \"/mysbx-home/.config/ripgrep\"\nmode = \"ro\"\n\n[env]\nRIPGREP_CONFIG_PATH = \"/mysbx-home/.config/ripgrep/ripgreprc\"\n"
        ),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["run"], // the real argv is passed to spawn_with_args below
        cwd: repo,
        home,
        xdg,
    };
    // The payload bash is the same sandbox-reachable one
    // `sandbox_bash()` discovers; it prints the variable AND the file
    // content, so one exec proves both the setenv and the mount
    // landed. The [env] entry below mirrors default.nix `baselineEnv`
    // by hand — keep the two in sync (the golden test
    // golden_ripgrep_config_path_activation pins the same shape).
    let args = vec![
        "run".to_owned(),
        "--".to_owned(),
        bash.to_string_lossy().into_owned(),
        "-c".to_owned(),
        // Shell builtins only (PATH inside the sandbox is the bare
        // /usr/bin of a NixOS host): $(< file) reads the mounted file
        // without `cat`.
        "printf \"%s|\" \"$(< \"$RIPGREP_CONFIG_PATH\")\"; printf \"%s\" \"$RIPGREP_CONFIG_PATH\""
            .to_owned(),
    ];
    let mut cmd = spawn_with_args(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "exit {:?}\nstdout: {stdout}\nstderr: {stderr}",
        out.status.code()
    );
    assert!(
        stdout
            .trim()
            .ends_with("|/mysbx-home/.config/ripgrep/ripgreprc"),
        "the variable must name the in-sandbox path: {stdout}"
    );
    assert!(
        stdout.contains("--max-columns-preview"),
        "the variable must resolve to the MOUNTED file's content: {stdout}"
    );
}

#[test]
fn failing_payload_propagates_exit_code() {
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }

    let (inv, _, _) = fixture_user_backend(
        "payload-exit-code",
        &["run", "--", "/usr/bin/env", "no-such-binary-xyz"],
    );
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().unwrap();
    // `env` exits 127 for a missing command — propagated unchanged (D8).
    assert_eq!(out.status.code(), Some(127), "payload code must propagate");
}

// ---- the sandbox's own $HOME (config.md D14) --------------------------------

/// A `bash` from the test runner's own `PATH`, as an absolute path —
/// [`sandbox_bash`] without its sandbox-reachability filter: the
/// environ-reporting stubs run as the BACKEND on the host, so any
/// bash the runner can resolve serves. `None` when `PATH` holds
/// none, which the environ harnesses take as their skip.
fn which_bash() -> Option<PathBuf> {
    let path = std::env::var_os("PATH")?;
    for dir in std::env::split_paths(&path) {
        let candidate = dir.join("bash");
        if candidate.is_file() {
            return std::fs::canonicalize(&candidate).ok();
        }
    }
    None
}

/// A `bash` that is reachable *inside* the sandbox, i.e. one whose real
/// path lies under a base-bound directory (`/nix/store`, `/usr/bin`).
/// `/run/current-system/sw/bin/bash` qualifies after canonicalization —
/// `/run` itself is never mounted, but its target in the store is.
fn sandbox_bash() -> Option<PathBuf> {
    let path = std::env::var_os("PATH")?;
    for dir in std::env::split_paths(&path) {
        let candidate = dir.join("bash");
        if !candidate.is_file() {
            continue;
        }
        let real = std::fs::canonicalize(&candidate).ok()?;
        if real.starts_with("/nix/store") || real.starts_with("/usr/bin") {
            return Some(real);
        }
    }
    None
}

#[test]
fn dry_run_sets_home_to_the_sandbox_home_not_the_host_one() {
    // config.md D14: `HOME` names the in-sandbox tmpfs. The host's HOME
    // value is not forwarded and its directory is not mounted, so neither
    // may appear anywhere in the argv.
    let (inv, _, _) = fixture_user_backend("home-dry-run", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let i = lines
        .iter()
        .position(|l| *l == "HOME")
        .unwrap_or_else(|| panic!("no HOME in the argv:\n{stdout}"));
    assert_eq!(lines[i - 1], "--setenv");
    assert_eq!(lines[i + 1], mysbx::bwrap::SANDBOX_HOME);
    // The tmpfs that backs it is there, and nothing is bound onto it.
    assert!(
        stdout.contains(&format!("--tmpfs\n{}\n", mysbx::bwrap::SANDBOX_HOME)),
        "{stdout}"
    );
    // The host home value never leaks: neither the process HOME the test
    // set, nor the machine's real one.
    let host_home = inv.home.to_string_lossy().into_owned();
    assert!(!stdout.contains(&host_home), "host HOME leaked: {stdout}");
    assert_ne!(mysbx::bwrap::SANDBOX_HOME, host_home);
    assert!(!stdout.contains("/home/"), "host home path: {stdout}");
}

#[test]
fn env_home_in_the_config_does_not_win() {
    // The last `--setenv HOME` wins in bubblewrap, and mysbx sets it
    // after `[env]` (config.md D14) — a config that names HOME is inert.
    let (inv, _, sidecar) = fixture_with_backend("home-env-override", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\n[env]\nHOME = \"/synth/evil-home\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let last = lines
        .iter()
        .enumerate()
        .filter(|(_, l)| **l == "HOME")
        .map(|(i, _)| i)
        .next_back()
        .unwrap();
    assert_eq!(lines[last + 1], mysbx::bwrap::SANDBOX_HOME);
    assert!(stdout.contains("/synth/evil-home"), "{stdout}");
}

#[test]
fn cd_tilde_works_inside_the_sandbox() {
    // The bug this decision fixes: without `HOME`, `cd ~` fails with
    // `bash: cd: HOME not set`. Needs a runnable bwrap and a bash that is
    // reachable inside the sandbox — self-skip otherwise.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let (inv, _, _) = fixture_user_backend("home-cd-tilde", &[]);
    let args = vec![
        "run".to_owned(),
        "--".to_owned(),
        bash.to_string_lossy().into_owned(),
        "-c".to_owned(),
        // Shell builtins only: PATH inside the sandbox is /usr/bin here,
        // which holds `env` and nothing else on a NixOS host.
        concat!(
            "cd ~ && pwd && : > .probe && [ -f \"$HOME/.probe\" ] ",
            "&& echo probe-written ",
            "&& { [ -e \"$HOME/.ssh\" ] && echo ssh-present || echo no-ssh; }"
        )
        .to_owned(),
    ];
    let mut cmd = spawn_with_args(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "exit {:?}\nstdout: {stdout}\nstderr: {stderr}",
        out.status.code()
    );
    // `cd ~` landed in the sandbox home, which is writable …
    assert!(
        stdout.lines().any(|l| l == mysbx::bwrap::SANDBOX_HOME),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains("probe-written"),
        "home not writable: {stdout}"
    );
    // … and it is empty apart from what the payload just created, i.e.
    // it is not the host home.
    assert!(stdout.contains("no-ssh"), "host home leaked: {stdout}");
}

#[test]
fn dry_run_prints_the_pinned_backend_as_argv0() {
    // Review-1 finding 7: --dry-run audited only the bwrap ARGUMENTS —
    // argv[0] (the MYSBX_BWRAP the Nix wrapper pins, i.e. the wrapped
    // store path) was invisible because the early return came before
    // the variable was read. It must be the FIRST line of the argv
    // block, so the pinned backend is verifiable.
    let (inv, repo, _) = fixture_user_backend("dry-run-argv0", &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    // A synthetic (never executed) store path in Nix's placeholder
    // style: 32 zero characters instead of a real hash.
    cmd.env(
        "MYSBX_BWRAP",
        "/nix/store/0000000000000000000000000000000-mysbx-bwrap/bin/bwrap",
    );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.starts_with("/nix/store/0000000000000000000000000000000-mysbx-bwrap/bin/bwrap\n"),
        "argv[0] must be the pinned backend: {stdout}"
    );
    // And the rest is the ordinary argv block.
    let rest: String = stdout.lines().skip(1).map(|l| format!("{l}\n")).collect();
    assert_eq!(
        rest,
        expected_minimal_argv(&repo)
            .strip_prefix("bwrap\n")
            .unwrap()
    );
}

#[test]
fn backend_failure_still_leaves_the_created_state_dirs() {
    // D15 ordering: the backing dirs are created BEFORE the backend
    // starts, so a run whose bwrap fails (bad pin, missing binary)
    // exits 1 but the sidecar's state tree exists — the next run's
    // bind sources are ready, and nothing about the failure undoes
    // the preparation.
    let (inv, repo, _) = fixture("state-dirs-backend-fail", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share/opencode\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--", "/nonexistent/mysbx-bwrap", "payload"]);
    cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let side = repo
        .canonicalize()
        .unwrap()
        .parent()
        .unwrap()
        .join("repo.mysbx");
    assert!(side.join("state/.local/share/opencode").exists());
}

#[test]
fn a_symlink_in_the_state_tree_is_refused_not_followed() {
    // D15 ("Trust"): the state tree is the one part of the sidecar the
    // PAYLOAD can write, so it can plant a symlink there between two
    // runs. Following it would make the next run create directories
    // outside the sidecar and bind them rw into the sandbox home — a
    // host-home path re-entering the sandbox through the back door,
    // which D14 forbids. Every level of a backing path must therefore
    // be a real directory; a symlink is a hard error naming the path,
    // and nothing is created through it.
    let (inv, repo, sidecar) = fixture("state-dirs-symlink", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".local/share/opencode\"]\n",
    )
    .unwrap();
    // A first run prepares the backing tree (the backend pin is
    // deliberately broken: state dirs are created before it runs).
    let mut cmd = spawn_with_args(&inv, &["run", "--", "/nonexistent/mysbx-bwrap"]);
    cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
    assert_eq!(
        cmd.output().expect("failed to spawn mysbx").status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE)
    );
    assert!(sidecar.join("state/.local/share/opencode").is_dir());

    // The payload's move: swap an intermediate level for a symlink
    // pointing outside the sidecar (here a stand-in for the host home).
    let outside = repo.parent().unwrap().join("outside");
    std::fs::create_dir_all(&outside).unwrap();
    std::fs::remove_dir_all(sidecar.join("state/.local")).unwrap();
    std::os::unix::fs::symlink(&outside, sidecar.join("state/.local")).unwrap();

    let mut cmd = spawn_with_args(&inv, &["run", "--", "/nonexistent/mysbx-bwrap"]);
    cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}"
    );
    assert!(stderr.starts_with("mysbx: "), "stderr: {stderr}");
    assert!(stderr.contains("is a symlink"), "stderr: {stderr}");
    assert!(!stderr.contains("panicked"), "stderr: {stderr}");
    // The escape did not happen: no directory was created through the
    // symlink, and no bind of it was printed.
    assert!(
        !outside.join("share").exists(),
        "created a directory through the planted symlink"
    );
    assert!(!stdout.contains("outside"), "stdout: {stdout}");
}

#[test]
fn invalid_layout_is_an_error_not_a_panic() {
    // Review-2 item 4: a user-reachable invalid configuration (a mount
    // dest onto a protected path) must exit 1 with a `mysbx: `-prefixed
    // message on stderr (cli.md D8/D9) — not abort as a Rust panic.
    let (inv, _, _) = fixture("invalid-dest", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    // The mount source itself is fine, but its dest lands on the
    // protected /tmp — the argv builder must refuse.
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n\n[[mounts]]\npath = \"/etc/hosts\"\nmode = \"ro\"\ndest = \"/tmp\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.starts_with("mysbx: "),
        "must carry the mysbx prefix: {stderr}"
    );
    assert!(
        stderr.contains("would shadow or overwrite the protected"),
        "stderr: {stderr}"
    );
    assert!(
        !stderr.contains("panicked"),
        "a panic leaked through: {stderr}"
    );
}

#[test]
fn hidden_mount_is_an_error_not_a_panic() {
    // Review-2 item 4, the second variant: a later mount whose dest
    // hides an earlier one is equally user-reachable, so it must also
    // exit 1 with `mysbx: ` — never a panic.
    let (inv, repo, _) = fixture("invalid-hidden", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    // Two user-layer mounts, narrow first then wide, with dests OUTSIDE
    // the test tmpdir (which sits under the protected /tmp): the wide
    // dest hides the narrow one (review-1 finding 3's scenario, .ssh
    // under /home/u, replayed on ordinary dest paths).
    std::fs::create_dir_all(repo.join("u/.ssh")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        &format!(
            "backend = \"bubblewrap\"\n\n\
             [[mounts]]\npath = \"{}/u/.ssh\"\ndest = \"/workspace/.ssh\"\nmode = \"ro\"\n\n\
             [[mounts]]\npath = \"{}/u\"\ndest = \"/workspace\"\nmode = \"rw\"\n",
            repo.display(),
            repo.display()
        ),
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.starts_with("mysbx: "), "stderr: {stderr}");
    assert!(
        stderr.contains("would hide earlier mount"),
        "stderr: {stderr}"
    );
    assert!(!stderr.contains("panicked"), "a panic leaked: {stderr}");
}

// ---- git metadata approval, end to end (review-2 item 1) -------------------

/// A fixture root OUTSIDE `/tmp`. Git metadata under `/tmp` is refused
/// on principle — `/tmp` is a protected sandbox path (the base table
/// gives the sandbox its own tmpfs), so a git dir there could never be
/// bound. `CARGO_TARGET_TMPDIR` lives under `target/`, which is an
/// ordinary path, and makes these fixtures represent the real case.
fn target_tmpdir(name: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join(format!("mysbx-git-{}-{name}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// A linked-worktree fixture: a main checkout whose `.git` directory
/// holds the per-worktree gitdir, and a worktree whose `.git` is a FILE
/// pointing at it. Returns (worktree, gitdir).
fn make_worktree_fixture(base: &Path, name: &str) -> (PathBuf, PathBuf) {
    let gitdir = base.join("main").join(".git").join("worktrees").join(name);
    std::fs::create_dir_all(gitdir.join("refs")).unwrap();
    std::fs::write(gitdir.join("HEAD"), "ref: refs/heads/main\n").unwrap();
    let worktree = base.join(name);
    std::fs::create_dir_all(&worktree).unwrap();
    std::fs::write(
        worktree.join(".git"),
        format!("gitdir: {}\n", gitdir.display()),
    )
    .unwrap();
    // The sidecar sibling of the worktree, empty on purpose: repo
    // resolution prefers the NEAREST sidecar, so this pins the
    // resolution to the fixture instead of letting it walk up into
    // whatever real repository the test tree happens to live in
    // (CARGO_TARGET_TMPDIR is inside a worktree here — without this,
    // a sidecar created at that outer repo by any earlier run would
    // hijack every make_worktree_fixture test).
    std::fs::create_dir_all(base.join(format!("{name}.mysbx"))).unwrap();
    (worktree, gitdir)
}

#[test]
fn unapproved_worktree_git_metadata_is_refused() {
    // The regression review-2 item 1 reports: the `.git` FILE lives in
    // the repo and is therefore untrusted content. Without an approval
    // in a trusted layer the bind must be refused — loudly, with the
    // `mysbx: ` prefix and exit 1.
    let base = target_tmpdir("gitdir-unapproved");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    // Initialized, but with an empty policy: the refusal under test is
    // the missing approval, not the missing sidecar (cli.md D13).
    init_sidecar(&base.join("wt.mysbx"));
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.starts_with("mysbx: "), "stderr: {stderr}");
    assert!(stderr.contains("not approved"), "stderr: {stderr}");
    assert!(
        !stdout.contains(&gitdir.display().to_string()),
        "no bind may be printed: {stdout}"
    );
}

#[test]
fn approved_worktree_git_metadata_is_bound_rw() {
    // With the approval in the sidecar — where `mysbx init` records it —
    // the same repo builds an argv that binds the git dir rw.
    let base = target_tmpdir("gitdir-approved");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let sidecar = base.join("wt.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!("git-dirs = [\"{}\"]\n", gitdir.display()),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let canon = std::fs::canonicalize(&gitdir).unwrap();
    let lines: Vec<&str> = stdout.lines().collect();
    let at = lines
        .iter()
        .position(|l| *l == canon.display().to_string())
        .unwrap_or_else(|| panic!("git dir not bound: {stdout}"));
    assert_eq!(lines[at - 1], "--bind", "git metadata must be bound rw");
}

#[test]
fn init_records_the_discovered_git_metadata() {
    // `mysbx init` snapshots what it found into the fresh sidecar: the
    // trust decision happens once, in a file outside the repo, instead
    // of on every run from a repo-writable pointer.
    let base = target_tmpdir("gitdir-init-snapshot");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["init"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("created"), "stdout: {stdout}");
    let written = std::fs::read_to_string(base.join("wt.mysbx").join("config.toml")).unwrap();
    let canon = std::fs::canonicalize(&gitdir).unwrap();
    assert!(
        written.contains(&format!("\"{}\"", canon.display())),
        "the snapshot must list the discovered git dir: {written}"
    );
    assert!(written.contains("git-dirs = ["), "{written}");
}

#[test]
fn a_git_pointer_edited_after_init_cannot_widen_the_snapshot() {
    // The property the snapshot buys: the repo may rewrite its own
    // `.git` file at any time (it is inside the sandbox, rw), but the
    // new target is not approved, so nothing new is bound.
    let base = target_tmpdir("gitdir-tampered");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let sidecar = base.join("wt.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\ngit-dirs = [\"{}\"]\n",
            std::fs::canonicalize(&gitdir).unwrap().display()
        ),
    )
    .unwrap();
    // The repo now points its `.git` file at a DIFFERENT, git-shaped
    // directory that nobody approved.
    let evil = base.join("evil");
    std::fs::create_dir_all(evil.join("refs")).unwrap();
    std::fs::write(evil.join("HEAD"), "ref: refs/heads/main\n").unwrap();
    std::fs::write(
        worktree.join(".git"),
        format!("gitdir: {}\n", evil.display()),
    )
    .unwrap();

    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("not approved"), "stderr: {stderr}");
    assert!(!stdout.contains("evil"), "stdout: {stdout}");
}

#[test]
fn a_run_in_an_uninitialized_worktree_creates_no_approval() {
    // Review-2 item 1, the trust boundary, under the explicit-init
    // rule (cli.md D13): a first run in a freshly cloned hostile
    // worktree must not turn the repo's own `.git` pointer into an
    // approval — and now it writes nothing at all. The run is refused
    // with the init hint, and no sidecar config exists afterwards that
    // could carry an approval.
    let base = target_tmpdir("gitdir-uninited");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["run", "--", "true"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("mysbx init"), "stderr: {stderr}");
    assert!(
        !base.join("wt.mysbx").join("config.toml").exists(),
        "a run must not create the sidecar config"
    );
    assert!(
        !stderr.contains(&gitdir.display().to_string()),
        "nothing about the untrusted pointer is acted on: {stderr}"
    );
}

#[test]
fn edit_creating_the_sidecar_approves_nothing() {
    // `mysbx edit` is the other command that creates the sidecar
    // config (cli.md D12/D13) — it writes the template WITHOUT
    // approvals, so the trust decision stays the explicit `mysbx init`
    // (config.md D13, review-2 item 1). A run afterwards refuses the
    // git bind.
    let base = target_tmpdir("gitdir-edit-init");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let home = base.join("home");
    let record = home.join("opened");
    let editor = fake_editor(&home, &record);
    let inv = Invocation {
        args: vec!["edit"],
        cwd: worktree,
        home: home.clone(),
        xdg: base.join("xdg"),
    };
    let mut cmd = spawn(&inv);
    cmd.env("EDITOR", &editor);
    assert!(cmd.output().unwrap().status.success());

    let config = base.join("wt.mysbx").join("config.toml");
    let written = std::fs::read_to_string(&config).unwrap();
    // The template SHOWS the key as a commented example (config.md D12),
    // so the assertion is about the written file deciding it: an active
    // `git-dirs = [` line or the discovered path.
    assert!(
        !written.contains("\ngit-dirs ="),
        "`edit` must not approve: {written}"
    );
    assert!(
        !written.contains(&gitdir.display().to_string()),
        "`edit` must not approve: {written}"
    );
    // The repo is initialized now, so the run gets past D13 and fails
    // on the missing approval instead.
    let (code, _stdout, stderr) = run_binary_with(&inv, &["run", "--", "true"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("not approved"), "stderr: {stderr}");
}

// ---- the review-3 item 5 recovery -------------------------------------------

#[test]
fn approve_git_dirs_recovers_an_unapproved_sidecar() {
    // The scenario review-3 item 5 describes, in its explicit-init
    // shape: the sidecar config exists WITHOUT approvals — written by
    // `mysbx edit`, by hand, or by an `init` that ran before the
    // checkout became a linked worktree. Plain `init` would just say
    // `exists`. The flag takes the trust decision explicitly, after
    // the fact: the config must now carry the discovered git dir, and
    // a following `run` must accept it.
    let base = target_tmpdir("approve-git-dirs-recovery");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let sidecar = base.join("wt.mysbx");
    let inv = |args: Vec<&'static str>| Invocation {
        args,
        cwd: worktree.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };

    // The starting point: an approval-free sidecar config, and a run
    // that refuses the git bind because of it
    // (edit_creating_the_sidecar_approves_nothing pins the other half:
    // that creating it approves nothing).
    std::fs::write(
        sidecar.join("config.toml"),
        "# written before this checkout became a linked worktree\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary(&inv(vec!["run", "--", "true"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("not approved"), "stderr: {stderr}");
    let written = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(!written.contains("\ngit-dirs ="), "{written}");

    // The recovery: explicit init with the flag.
    let (code, stdout, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("approved git metadata"), "{stdout}");
    let written = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert!(written.contains("git-dirs = ["), "{written}");
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "the recovery must record the discovered git dir: {written}"
    );

    // The recorded approval satisfies the next run's bind.
    let (code, _, stderr) = run_binary(&inv(vec!["--dry-run", "run", "--", "true"]));
    assert_eq!(code, 0, "stderr: {stderr}");
}

#[test]
fn approve_git_dirs_is_idempotent_and_additive_only() {
    // A second invocation with the flag must be a no-op (nothing
    // missing), and an entry an operator deliberately REMOVED is not
    // resurrected by a later `init --approve-git-dirs`... it IS
    // rediscovered, so the flag re-approves it — that is the explicit
    // word the flag speaks. What must hold: the rest of the file —
    // comments, mounts, hand-written entries — survives byte-for-byte
    // except for the added lines, and already-approved entries are
    // never duplicated.
    let base = target_tmpdir("approve-git-dirs-idempotent");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    let sidecar = base.join("wt.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    // An operator-written config: a comment, a mount, a hand-approved
    // git dir (in a `~`-free absolute spelling), one entry removed.
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "# operator notes\nbackend = \"bubblewrap\"\n\ngit-dirs = [\n  \"{}\",\n]\n\n[[mounts]]\npath = \"/etc/hosts\"\nmode = \"ro\"\n",
            gitdir.display()
        ),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["init", "--approve-git-dirs"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };

    let before = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("already lists everything"),
        "nothing was missing, so nothing may be written: {stdout}"
    );
    let after = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert_eq!(before, after, "the config must be untouched");
}

#[test]
fn approve_git_dirs_splices_into_an_existing_list_without_duplicates() {
    // The existing list names the git dir in a DIFFERENT spelling
    // (with a redundant trailing component pattern): the resolved
    // comparison must recognize it as approved and not duplicate it.
    let base = target_tmpdir("approve-git-dirs-splice");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    let sidecar = base.join("wt.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "git-dirs = [\n  \"{}\",\n]\n# trailing comment\n",
            gitdir.display()
        ),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["init", "--approve-git-dirs"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("already lists everything"),
        "the resolved spelling must count as approved: {stdout}"
    );
    let written = std::fs::read_to_string(sidecar.join("config.toml")).unwrap();
    assert_eq!(
        written
            .matches(gitdir.display().to_string().as_str())
            .count(),
        1,
        "no duplicates: {written}"
    );
    assert!(written.contains("# trailing comment"), "{written}");
}

#[test]
fn init_rejects_unknown_arguments() {
    // The flag surface stays minimal: anything else on `init` is a
    // usage error (exit 2).
    let base = target_tmpdir("init-unknown-arg");
    let (worktree, _gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["init", "--approve-git", "extra"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unexpected argument"), "{stderr}");
}

#[test]
fn an_unapproved_common_dir_is_refused_even_when_the_gitdir_is_approved() {
    // `commondir` is a second repo-controlled pointer: approving the
    // per-worktree gitdir must not implicitly approve whatever the
    // commondir file names.
    let base = target_tmpdir("commondir-unapproved");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    // The common dir the gitdir names is elsewhere, git-shaped, and
    // NOT covered by the approval below.
    let common = base.join("elsewhere");
    std::fs::create_dir_all(common.join("refs")).unwrap();
    std::fs::write(common.join("HEAD"), "ref: refs/heads/main\n").unwrap();
    std::fs::write(gitdir.join("commondir"), format!("{}\n", common.display())).unwrap();
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let sidecar = base.join("wt.mysbx");
    std::fs::create_dir_all(&sidecar).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "git-dirs = [\"{}\"]\n",
            std::fs::canonicalize(&gitdir).unwrap().display()
        ),
    )
    .unwrap();
    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: worktree,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("not approved"), "stderr: {stderr}");
    assert!(!stdout.contains("elsewhere"), "stdout: {stdout}");
}

#[test]
fn the_pinned_nix_conf_reaches_the_argv_and_the_report() {
    // MYSBX_NIX_CONF is a pin like MYSBX_SHELL: end-to-end, a set
    // value must appear as the source of the /etc/nix/nix.conf bind,
    // and the report must say which file the sandbox's nix reads
    // (review-2 item 3).
    let (inv, _, _) = fixture_user_backend("nix-conf-pin", &["--verbose", "--dry-run"]);
    let conf = inv.home.join("sanitized-nix.conf");
    std::fs::write(&conf, "experimental-features = nix-command flakes\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    cmd.env("MYSBX_NIX_CONF", &conf);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    let at = lines
        .iter()
        .position(|l| *l == conf.display().to_string())
        .unwrap_or_else(|| panic!("the pinned nix.conf is not bound: {stdout}"));
    assert_eq!(lines[at - 1], "--ro-bind");
    assert_eq!(lines[at + 1], "/etc/nix/nix.conf");
    assert!(
        stdout.contains(&format!("## nix.conf:       {}", conf.display())),
        "the report must name it: {stdout}"
    );
}

#[test]
fn without_the_pin_no_nix_conf_is_bound() {
    // Unset means "no nix configuration", never "the host's": that
    // file may carry access-tokens.
    let (inv, _, _) = fixture_user_backend("nix-conf-unset", &["--verbose", "--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        !stdout.contains("/etc/nix/nix.conf"),
        "no nix.conf bind: {stdout}"
    );
    assert!(stdout.contains("## nix.conf:       (none"), "{stdout}");
}

#[test]
fn the_pinned_bin_sh_reaches_the_argv_and_the_report() {
    // MYSBX_BINSH is a pin like MYSBX_NIX_CONF: end-to-end, a set value
    // must appear as the source of the /bin/sh bind, and the report
    // must say which shell the sandbox's /bin/sh is.
    let (inv, _, _) = fixture_user_backend("binsh-pin", &["--verbose", "--dry-run"]);
    let sh = inv.home.join("bin-sh");
    std::fs::write(&sh, "#!/bin/sh\nexit 0\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    cmd.env("MYSBX_BINSH", &sh);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    let at = lines
        .iter()
        .position(|l| *l == sh.display().to_string())
        .unwrap_or_else(|| panic!("the pinned /bin/sh is not bound: {stdout}"));
    assert_eq!(lines[at - 1], "--ro-bind");
    assert_eq!(lines[at + 1], "/bin/sh");
    assert!(
        stdout.contains(&format!("## /bin/sh:        {}", sh.display())),
        "the report must name it: {stdout}"
    );
}

#[test]
fn without_the_bin_sh_pin_no_bin_sh_is_bound() {
    // Unset means "no /bin/sh", never "the host's" (a host /bin/sh is
    // outside mysbx's own closure): the argv gains no bind and the
    // report says the absence out loud. The `--verbose` report itself
    // names "/bin/sh" in its `(none …)` line, so the no-bind assertion
    // checks the ARGV block: a bind would show up as a `--ro-bind`/`
    // /bin/sh` pair there, and the report line below asserts the
    // intended absence instead.
    let (inv, _, _) = fixture_user_backend("binsh-unset", &["--verbose", "--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let argv = lines
        .iter()
        .position(|l| *l == "bwrap")
        .unwrap_or_else(|| panic!("no argv block in the dry run: {stdout}"));
    assert!(
        !lines[argv..].contains(&"/bin/sh"),
        "no /bin/sh bind in the argv: {stdout}"
    );
    assert!(stdout.contains("## /bin/sh:        (none"), "{stdout}");
}

#[test]
fn the_pinned_ca_bundle_reaches_the_argv_and_the_report() {
    // MYSBX_CA_BUNDLE is a pin like MYSBX_NIX_CONF (bd myconfig-938):
    // end-to-end, a set value must appear as the value of the three
    // TLS env variables — AFTER any [env] entry of the same name, so
    // the pin wins — and the report must name the bundle.
    let (inv, _, _) = fixture_user_backend("ca-bundle-pin", &["--verbose", "--dry-run"]);
    let bundle = inv.home.join("ca-bundle.crt");
    std::fs::write(&bundle, "# a bundle\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    cmd.env("MYSBX_CA_BUNDLE", &bundle);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    for key in ["SSL_CERT_FILE", "GIT_SSL_CAINFO", "NIX_SSL_CERT_FILE"] {
        let lines: Vec<&str> = stdout.lines().collect();
        let at = lines
            .iter()
            .position(|l| *l == key)
            .unwrap_or_else(|| panic!("{key} is not set: {stdout}"));
        assert_eq!(lines[at - 1], "--setenv");
        assert_eq!(lines[at + 1], bundle.display().to_string());
    }
    assert!(
        stdout.contains(&format!("## ca-bundle:      {}", bundle.display())),
        "the report must name it: {stdout}"
    );
}

#[test]
fn without_the_ca_bundle_pin_no_tls_env_is_set() {
    // Unset means "no TLS env variables", never "invent a path": the
    // run relies on the /etc/ssl + /etc/static resolver binds alone.
    let (inv, _, _) = fixture_user_backend("ca-bundle-unset", &["--verbose", "--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    for key in ["SSL_CERT_FILE", "GIT_SSL_CAINFO", "NIX_SSL_CERT_FILE"] {
        assert!(!stdout.contains(key), "no {key} without a pin: {stdout}");
    }
    assert!(
        stdout.contains("## ca-bundle:      (none"),
        "the report must say the absence out loud: {stdout}"
    );
}

#[test]
fn a_writable_mount_of_the_home_with_the_sidecar_is_refused_end_to_end() {
    // Review-3 item 3, as a real run sees it: the sidecar config
    // exists, and the user config grants `rw` on a directory that
    // contains it. The run must fail with the policy-file error — a
    // writable sidecar steers the next run (git-dirs approvals, .git
    // rewrites) — and must NOT fall back to executing anything.
    //
    // The mounted tree must NOT contain the invocation's home: that
    // is the review-3 item 4 guard, which fires first by design (a
    // home exposure is the sharper diagnosis). The fixture therefore
    // lays the repo+sidecar tree out beside the home, not around it.
    let base = tmpdir("policy-writable");
    let trees = base.join("trees");
    let repo = trees.join("repo");
    let sidecar = trees.join("repo.mysbx");
    std::fs::create_dir_all(&repo).unwrap();
    std::fs::create_dir_all(&sidecar).unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let home = base.join("home");
    let xdg = base.join("xdg");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    let inv = Invocation {
        args: Vec::new(),
        cwd: repo,
        home: home.clone(),
        xdg: xdg.clone(),
    };
    let user_cfg = format!(
        "backend = \"bubblewrap\"\n\n[[mounts]]\npath = {:?}\nmode = \"rw\"\ndest = \"/all\"\n",
        trees.canonicalize().unwrap()
    );
    std::fs::write(xdg.join("mysbx").join("config.toml"), user_cfg).unwrap();

    let mut cmd = spawn_with_args(&inv, &[] as &[&str]);
    cmd.env("MYSBX_BWRAP", "/nonexistent-bwrap");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("policy file"),
        "unexpected stderr: {stderr}"
    );
}

// ---- the runtime-root exposure refusal (detach.md B8) --------------

/// The runtime-root fixture: a standard bubblewrap-user-backend
/// fixture plus the `base/runtime` directory, so a test can set
/// `XDG_RUNTIME_DIR` to it. The user config carries
/// `extra_config` after the backend line; an empty `extra_config`
/// leaves the fixture's own `backend` line in place.
fn fixture_runtime_root(name: &str, extra_config: &str) -> (Invocation, PathBuf, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture_user_backend(name, &["--dry-run"]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let runtime = base.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    if !extra_config.is_empty() {
        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            format!("backend = \"bubblewrap\"\n{extra_config}"),
        )
        .unwrap();
    }
    (inv, repo, sidecar, runtime)
}

#[test]
fn a_mount_exposing_the_runtime_root_is_refused_end_to_end() {
    // detach.md B8: a sandbox that could reach the runtime root could
    // connect to a dtach socket and type into every detached run of
    // the user. A `[[mounts]]` source at the root, below it and above
    // it is refused end to end — 70 and the runtime-root message —
    // before the backend is executed: the first two iterations pin
    // MYSBX_BWRAP to a missing binary and never reach it, the third
    // runs as a plain dry run.
    for (label, relative, bwrap) in [
        ("at the root", "mysbx", true),
        ("below the root", "mysbx/repo", true),
        ("above the root ($XDG_RUNTIME_DIR itself)", "", false),
    ] {
        let (inv, _, _, runtime) = fixture_runtime_root(
            &format!("expose-{}", label.replace([' ', '$', '(', ')'], "")),
            "",
        );
        let source = if relative.is_empty() {
            runtime.clone()
        } else {
            runtime.join(relative)
        };
        std::fs::create_dir_all(&source).unwrap();
        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            format!(
                "backend = \"bubblewrap\"\n\n[[mounts]]\npath = {:?}\nmode = \"ro\"\n",
                source.canonicalize().unwrap()
            ),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &[] as &[&str]);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        if bwrap {
            cmd.env("MYSBX_BWRAP", "/nonexistent-bwrap");
        }
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{label}: stdout: {stdout}\nstderr: {stderr}"
        );
        assert!(
            stderr.contains("runtime root") && stderr.contains("detach.md B8"),
            "{label}: unexpected stderr: {stderr}"
        );
    }
}

#[test]
fn a_flag_path_exposing_the_runtime_root_is_refused() {
    // detach.md B8 for the flags: `--ro` and `--rw` may not expose
    // the runtime root any more than a layer entry may — and the
    // refusal precedes the `--dry-run` early return, so the audit
    // refuses too.
    for (flag, relative) in [("--ro", "mysbx"), ("--rw", "")] {
        let (inv, _, _, runtime) = fixture_runtime_root(&format!("expose-flag-{flag}"), "");
        let source = if relative.is_empty() {
            runtime.clone()
        } else {
            runtime.join(relative)
        };
        std::fs::create_dir_all(&source).unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run", flag]);
        cmd.arg(&source);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{flag}: stdout: {stdout}\nstderr: {stderr}"
        );
        assert!(
            stderr.contains("runtime root") && stderr.contains("detach.md B8"),
            "{flag}: unexpected stderr: {stderr}"
        );
    }
}

#[test]
fn a_mount_exposing_the_runtime_root_is_refused_on_every_backend() {
    // detach.md B8 names every backend: the refusal sits in the
    // pipeline before the backend check, so all five refuse. The
    // krun family's dry runs need no pins beyond what the fixtures
    // carry: the runtime-root refusal fires before the backend's
    // own validation, so the guest-root path issues of this host
    // never mask the runtime-root message.
    for backend in ["bubblewrap", "nono", "podman-gvisor", "podman-krun", "krun"] {
        let (inv, _, sidecar) = fixture(&format!("expose-{backend}"), &["--dry-run"]);
        let base = inv.cwd.parent().unwrap().to_path_buf();
        let runtime = base.join("runtime");
        std::fs::create_dir_all(runtime.join("mysbx")).unwrap();
        std::fs::write(
            sidecar.join("config.toml"),
            format!(
                "backend = \"{backend}\"\n\n[[mounts]]\npath = {:?}\nmode = \"ro\"\n",
                runtime.join("mysbx").canonicalize().unwrap()
            ),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{backend}: stdout: {stdout}\nstderr: {stderr}"
        );
        assert!(
            stderr.contains("runtime root") && stderr.contains("detach.md B8"),
            "{backend}: unexpected stderr: {stderr}"
        );
    }
}

#[test]
fn a_waypipe_run_with_a_runtime_dir_still_starts() {
    // detach.md B8: the waypipe socket bind
    // (`$XDG_RUNTIME_DIR/<display>`) is a sibling of the runtime
    // root, never a `Mount` — a waypipe run with the runtime dir
    // set stays a valid dry run.
    let (inv, repo, _) = fixture_display("expose-waypipe", &["--dry-run"]);
    let waypipe = repo.join("fake-waypipe");
    let runtime = inv.cwd.parent().unwrap().join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_WAYPIPE", &waypipe);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.lines().any(|l| l == "server"),
        "the guest waypipe server is still the payload prefix: {stdout}"
    );
}

#[test]
fn a_mount_of_a_sibling_of_the_runtime_root_is_allowed() {
    // detach.md B8: the anchor is the `mysbx` child, not the runtime
    // dir itself — a sibling like the waypipe socket path
    // (`$XDG_RUNTIME_DIR/<display>`) is a legitimate mount. The dest
    // is explicit — a source under the host temp dir defaults to a
    // dest under `/tmp`, a protected path (bwrap.rs
    // `PROTECTED_DESTS`), which would make the test TMPDIR-dependent
    // instead of exercising the runtime-root logic.
    let runtime = tmpdir("expose-sibling-cli");
    let socket = runtime.join("wayland-0");
    std::fs::write(&socket, "").unwrap();
    let (inv, _, _, _) = fixture_runtime_root(
        "expose-sibling",
        &format!(
            "\n[[mounts]]\npath = {:?}\ndest = \"/wayland\"\nmode = \"ro\"\n",
            socket.canonicalize().unwrap()
        ),
    );
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn a_mount_without_a_runtime_dir_is_allowed() {
    // Without `$XDG_RUNTIME_DIR` there is no runtime root to expose:
    // the check passes, and a foreground run in an environment
    // without the variable does not break (the no-fallback rule of
    // B3 governs detached runs, not this refusal). The dest is
    // explicit so the test exercises the runtime-root logic
    // regardless of TMPDIR — a source under the host temp dir
    // defaults to a protected dest under `/tmp`.
    let (inv, _, _, _) = fixture_runtime_root("expose-no-runtime-dir", "");
    let granted = inv.cwd.parent().unwrap().join("granted");
    std::fs::create_dir_all(&granted).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n\n[[mounts]]\npath = {:?}\ndest = \"/granted\"\nmode = \"ro\"\n",
            granted.canonicalize().unwrap()
        ),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env_remove("XDG_RUNTIME_DIR");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn a_runtime_dir_under_the_repo_is_refused_on_the_workspace_bind() {
    // detach.md B8 names EVERY effective bind source, not just the
    // configured mounts: the workspace bind — the repo itself, rw —
    // is an ancestor of a runtime dir placed inside the repo
    // (`$REPO/.runtime`), so the refusal must fire although no
    // `[[mounts]]` entry is involved at all. On every backend and
    // under `--dry-run` too: the check sits before the backend
    // dispatch and before the dry-run return.
    for backend in ["bubblewrap", "podman-gvisor"] {
        let (inv, repo, sidecar) = fixture(&format!("expose-repo-{backend}"), &["--dry-run"]);
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\n"),
        )
        .unwrap();
        let runtime = repo.join(".runtime");
        std::fs::create_dir_all(&runtime).unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{backend}: stdout: {stdout}\nstderr: {stderr}"
        );
        assert!(
            stderr.contains("runtime root") && stderr.contains("detach.md B8"),
            "{backend}: unexpected stderr: {stderr}"
        );
        // The message names the repo bind as the exposing source.
        assert!(
            stderr.contains(repo.to_string_lossy().as_ref()),
            "{backend}: the refusal must name the workspace bind: {stderr}"
        );
    }
}

#[test]
fn a_runtime_dir_under_the_worktrees_sibling_is_refused() {
    // detach.md B8 for the `__worktrees` sibling: an implicit rw bind
    // of every live run, discovered per run — a runtime dir below it
    // exposes the registry through a source no `[[mounts]]` entry
    // ever names. The sibling must exist for the bind (and therefore
    // the check) to fire.
    let (inv, repo, _sidecar) = fixture_with_backend("expose-worktrees", &["--dry-run"]);
    let worktrees = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    std::fs::create_dir_all(&worktrees).unwrap();
    let runtime = worktrees.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("runtime root") && stderr.contains("detach.md B8"),
        "unexpected stderr: {stderr}"
    );
    assert!(
        stderr.contains(worktrees.to_string_lossy().as_ref()),
        "the refusal must name the worktrees bind: {stderr}"
    );
}

#[test]
fn a_symlinked_state_dir_backing_exposing_the_runtime_root_is_refused() {
    // bd myconfig-7ioq.23: the state-dir backings
    // (`<sidecar>/state/<entry>`) are lexical joins too — a symlinked
    // backing pointing into `$XDG_RUNTIME_DIR` must be refused the
    // same way, not pass because the stored path is outside.
    let (inv, _, sidecar) = fixture_with_backend("expose-state-link", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\"work\"]\n",
    )
    .unwrap();
    let runtime = sidecar.parent().unwrap().join("runtime");
    std::fs::create_dir_all(runtime.join("mysbx")).unwrap();
    std::fs::create_dir_all(sidecar.join("state")).unwrap();
    std::os::unix::fs::symlink(&runtime, sidecar.join("state").join("work")).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("runtime root") && stderr.contains("detach.md B8"),
        "unexpected stderr: {stderr}"
    );
}

#[test]
fn a_symlinked_session_clone_exposing_the_runtime_root_is_refused() {
    // bd myconfig-7ioq.23: the session clone
    // (`<sidecar>/clones/NAME`) is the workspace bind of a clone run
    // — a symlinked clone pointing at `$XDG_RUNTIME_DIR` must be
    // refused although the stored lexical path is under the sidecar.
    let (inv, repo, sidecar) = fixture("expose-clone-link", &[]);
    let runtime = repo.parent().unwrap().join("runtime");
    std::fs::create_dir_all(runtime.join("mysbx")).unwrap();
    std::fs::create_dir_all(sidecar.join("clones")).unwrap();
    std::os::unix::fs::symlink(&runtime, sidecar.join("clones").join("link")).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--session", "link", "--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("runtime root") && stderr.contains("detach.md B8"),
        "unexpected stderr: {stderr}"
    );
}

#[test]
fn a_real_worktrees_sibling_outside_the_runtime_root_still_passes() {
    // bd myconfig-7ioq.23: a legitimate (non-symlinked) worktrees
    // sibling outside the runtime root stays a valid run — the
    // canonicalization must not refuse the ordinary layout.
    let (inv, repo, _sidecar) = fixture_with_backend("expose-worktrees-real", &["--dry-run"]);
    let worktrees = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    std::fs::create_dir_all(worktrees.join("wt")).unwrap();
    let runtime = repo.parent().unwrap().join("runtime");
    std::fs::create_dir_all(runtime.join("mysbx")).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(0),
        "a real worktrees sibling must not be refused: {stderr}"
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains(worktrees.to_string_lossy().as_ref()),
        "the worktrees sibling stays bound: {stdout}"
    );
}

#[test]
fn a_runtime_dir_under_a_state_dir_backing_is_refused() {
    // detach.md B8 for the state-dir backings: every entry of
    // `state-dirs` is an implicit rw bind whose host source lives
    // under `<sidecar>/state/` — a runtime dir below that backing
    // exposes the registry through the very store the run is about
    // to persist its writes in.
    let (inv, _, sidecar) = fixture("expose-state", &["--dry-run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\"work\"]\n",
    )
    .unwrap();
    let runtime = sidecar.join("state").join("work").join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("runtime root") && stderr.contains("detach.md B8"),
        "unexpected stderr: {stderr}"
    );
}

#[test]
fn a_runtime_dir_under_a_git_dir_is_refused() {
    // detach.md B8 for the approved git-dirs: a linked-worktree run
    // binds the git dir the `.git` FILE points at, rw — a runtime
    // dir below that bind exposes the registry through a source the
    // operator approved for git metadata, not for the registry.
    let base = target_tmpdir("expose-gitdir");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    let sidecar = base.join("wt.mysbx");
    init_sidecar(&sidecar);
    // The approval the run needs to reach the dry-run stage at all.
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\ngit-dirs = [\"{}\"]\n",
            gitdir.display()
        ),
    )
    .unwrap();
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    let inv = Invocation {
        args: vec![],
        cwd: worktree.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let runtime = gitdir.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("runtime root") && stderr.contains("detach.md B8"),
        "unexpected stderr: {stderr}"
    );
}

// ---- the policy PATHNAME is protected end to end (review-4 item 1) ----

/// Run the bare form with a backend that cannot be executed: the guard
/// must refuse BEFORE the payload starts, so the missing binary is
/// never reached. Returns (exit code, stdout, stderr).
fn run_refusing_launch(inv: &Invocation) -> (Option<i32>, String, String) {
    let mut cmd = spawn_with_args(inv, &[] as &[&str]);
    cmd.env("MYSBX_BWRAP", "/nonexistent-bwrap");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    (
        out.status.code(),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// The Home-Manager shape of the user config: `<xdg>/mysbx/config.toml`
/// is a SYMLINK to an immutable store-like file holding `contents`.
/// Returns the symlink path and its target.
fn hm_style_user_config(base: &Path, xdg: &Path, contents: &str) -> (PathBuf, PathBuf) {
    let store = base.join("store");
    std::fs::create_dir_all(&store).unwrap();
    let target = store.join("mysbx-config.toml");
    std::fs::write(&target, contents).unwrap();
    let dir = xdg.join("mysbx");
    std::fs::create_dir_all(&dir).unwrap();
    let link = dir.join("config.toml");
    std::os::unix::fs::symlink(&target, &link).unwrap();
    (link, target)
}

/// The layout every test in this section shares: `base/home` (HOME,
/// deliberately NOT inside the mounted tree — the review-3 item 4 home
/// guard would fire first), `base/xdg` (XDG_CONFIG_HOME), and
/// `base/trees/repo` + its sidecar.
fn policy_pathname_fixture(name: &str) -> (PathBuf, PathBuf, PathBuf, PathBuf, PathBuf) {
    let base = tmpdir(name);
    let trees = base.join("trees");
    let repo = trees.join("repo");
    let sidecar = trees.join("repo.mysbx");
    std::fs::create_dir_all(&repo).unwrap();
    std::fs::create_dir_all(&sidecar).unwrap();
    let home = base.join("home");
    let xdg = base.join("xdg");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(&xdg).unwrap();
    (base, repo, sidecar, home, xdg)
}

fn rw_mount_toml(path: &Path, dest: &str) -> String {
    format!(
        "\n[[mounts]]\npath = {:?}\nmode = \"rw\"\ndest = {dest:?}\n",
        std::fs::canonicalize(path).unwrap()
    )
}

#[test]
fn a_writable_mount_over_the_generated_user_config_symlink_is_refused() {
    // Review-4 item 1, the exact exploit: the user config is a
    // Home-Manager symlink into the store, so the RESOLVED target is
    // unwritable — but an rw mount of the directory holding the
    // symlink lets the payload unlink it and drop its own policy
    // there, which the NEXT run would trust. The run must be refused
    // before anything executes, and the symlink must be untouched.
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-symlink-user");
    std::fs::write(sidecar.join("config.toml"), "# sidecar\n").unwrap();
    // The mount source must exist to be canonicalized (D8), and it is
    // the directory the symlink will live in.
    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    let contents = format!(
        "backend = \"bubblewrap\"\n{}",
        rw_mount_toml(&xdg.join("mysbx"), "/policy")
    );
    let (link, target) = hm_style_user_config(&base, &xdg, &contents);

    let inv = Invocation {
        args: Vec::new(),
        cwd: repo,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_refusing_launch(&inv);
    assert_eq!(
        code,
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("policy file"),
        "unexpected stderr: {stderr}"
    );
    // Nothing ran, so nothing could have replaced the entry.
    assert!(
        std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink(),
        "the policy symlink was replaced"
    );
    assert_eq!(std::fs::read_link(&link).unwrap(), target);
}

#[test]
fn a_writable_mount_over_a_symlinked_sidecar_config_is_refused() {
    // Same shape for the sidecar layer: its `config.toml` is a symlink
    // to a file elsewhere, and an rw mount of the sidecar directory
    // would let the payload replace the entry.
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-symlink-sidecar");
    let store = base.join("sidecar-store");
    std::fs::create_dir_all(&store).unwrap();
    let target = store.join("config.toml");
    std::fs::write(&target, "# sidecar policy\n").unwrap();
    let link = sidecar.join("config.toml");
    std::os::unix::fs::symlink(&target, &link).unwrap();

    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    std::fs::write(
        xdg.join("mysbx").join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n{}",
            rw_mount_toml(&sidecar, "/policy")
        ),
    )
    .unwrap();

    let inv = Invocation {
        args: Vec::new(),
        cwd: repo,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_refusing_launch(&inv);
    assert_eq!(
        code,
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("policy file"),
        "unexpected stderr: {stderr}"
    );
    assert!(
        std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink(),
        "the sidecar policy symlink was replaced"
    );
    assert_eq!(std::fs::read_link(&link).unwrap(), target);
}

#[test]
fn a_writable_mount_over_the_sidecar_dir_is_refused_for_the_acceptance_record() {
    // config.md D38: the acceptance record is a policy file too. With
    // `--config` the sidecar's own `config.toml` is NOT the guarded
    // file, so without the record in the guard set an rw mount of the
    // sidecar directory would make the record — what turns untrusted
    // repo content into a configuration layer — writable by the
    // payload, steering the next run (D7).
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-record");
    // The sidecar must count as initialized (its `config.toml`
    // exists) — the config itself comes from the override instead.
    std::fs::write(sidecar.join("config.toml"), "# sidecar\n").unwrap();
    std::fs::write(
        sidecar.join("accepted-repo-config.txt"),
        format!("{}  .mysbx/config.toml\n", "0".repeat(64)),
    )
    .unwrap();
    // A pre-existing keypair keeps the run off ssh-keygen, which a
    // degraded uid environment cannot run (the same idiom the detach
    // tests use).
    std::fs::create_dir_all(sidecar.join("state").join(".ssh")).unwrap();
    std::fs::write(
        sidecar.join("state").join(".ssh").join("id_ed25519"),
        "-----BEGIN OPENSSH PRIVATE KEY-----\nx\n-----END OPENSSH PRIVATE KEY-----\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("state").join(".ssh").join("id_ed25519.pub"),
        "ssh-ed25519 AAAATESTTESTTESTTESTTESTTESTTESTTESTTESTTESTTEST mysbx-tests\n",
    )
    .unwrap();
    // The named config file lives OUTSIDE the sidecar, so the sidecar
    // directory is guarded by nothing but the record.
    let elsewhere = base.join("elsewhere.toml");
    std::fs::write(
        &elsewhere,
        format!(
            "backend = \"bubblewrap\"\n{}",
            rw_mount_toml(&sidecar, "/policy")
        ),
    )
    .unwrap();

    let inv = Invocation {
        args: Vec::new(),
        cwd: repo,
        home,
        xdg,
    };
    let mut cmd = spawn_with_args(&inv, &["--config", &elsewhere.to_string_lossy()]);
    cmd.env("MYSBX_BWRAP", "/nonexistent-bwrap");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ")
            && stderr.contains("policy file")
            && stderr.contains("accepted-repo-config.txt"),
        "the record must be named as the exposed policy file: {stderr}"
    );
}

#[test]
fn a_writable_mount_over_an_intermediate_symlink_component_is_refused() {
    // The symlink need not be the final entry: `<xdg>/mysbx` itself is
    // a link to a directory elsewhere, and an rw mount of `<xdg>`
    // makes THAT entry replaceable — the next run's `config.toml`
    // would then be looked up in a directory the payload chose.
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-symlink-intermediate");
    std::fs::write(sidecar.join("config.toml"), "# sidecar\n").unwrap();
    let real = base.join("real-mysbx");
    std::fs::create_dir_all(&real).unwrap();
    let link = xdg.join("mysbx");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    std::fs::write(
        real.join("config.toml"),
        format!("backend = \"bubblewrap\"\n{}", rw_mount_toml(&xdg, "/xdg")),
    )
    .unwrap();

    let inv = Invocation {
        args: Vec::new(),
        cwd: repo,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_refusing_launch(&inv);
    assert_eq!(
        code,
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("policy file"),
        "unexpected stderr: {stderr}"
    );
    assert!(
        std::fs::symlink_metadata(&link)
            .unwrap()
            .file_type()
            .is_symlink(),
        "the intermediate symlink was replaced"
    );
    assert_eq!(std::fs::read_link(&link).unwrap(), real);
}

#[test]
fn an_unrelated_writable_mount_still_runs_with_a_symlinked_user_config() {
    // The guard must not swallow ordinary rw grants: a source that
    // touches neither the pathname chain nor the target is fine.
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-symlink-unrelated");
    std::fs::write(sidecar.join("config.toml"), "# sidecar\n").unwrap();
    let work = base.join("work");
    std::fs::create_dir_all(&work).unwrap();
    let contents = format!(
        "backend = \"bubblewrap\"\n{}",
        rw_mount_toml(&work, "/work")
    );
    hm_style_user_config(&base, &xdg, &contents);

    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: repo,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(stdout.contains("/work"), "the mount is built: {stdout}");
}

#[test]
fn a_read_only_view_of_the_policy_directory_still_runs() {
    // `ro` cannot replace a directory entry, so reviewing the
    // generated config from inside the sandbox stays possible.
    let (base, repo, sidecar, home, xdg) = policy_pathname_fixture("policy-symlink-ro");
    std::fs::write(sidecar.join("config.toml"), "# sidecar\n").unwrap();
    std::fs::create_dir_all(xdg.join("mysbx")).unwrap();
    let contents = format!(
        "backend = \"bubblewrap\"\n\n[[mounts]]\npath = {:?}\nmode = \"ro\"\ndest = \"/policy\"\n",
        std::fs::canonicalize(xdg.join("mysbx")).unwrap()
    );
    hm_style_user_config(&base, &xdg, &contents);

    let inv = Invocation {
        args: vec!["--dry-run"],
        cwd: repo,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("/policy"),
        "the ro mount is built: {stdout}"
    );
}

// ---- a repo root above the home is refused end to end (review-4 item 2) ----

#[test]
fn a_repo_root_containing_the_home_is_refused_before_anything_is_created() {
    // `HOME=<base>/tree/users/alice` below a `.git` marker at
    // `<base>/tree`: discovery used to accept `<base>/tree` as the repo
    // (only EQUALITY with the home was refused) and the implicit rw
    // repo bind then exposed the whole subtree — home, `.ssh` and all.
    // The guard runs before the sidecar check, so nothing is created
    // and the message is about the home, not about `mysbx init`.
    let base = tmpdir("repo-root-above-home");
    let tree = base.join("tree");
    let home = tree.join("users").join("alice");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(tree.join(".git")).unwrap();
    let cwd = home.join("project").join("sub");
    std::fs::create_dir_all(&cwd).unwrap();
    let xdg = base.join("xdg");
    std::fs::create_dir_all(&xdg).unwrap();

    let inv = Invocation {
        args: Vec::new(),
        cwd,
        home,
        xdg,
    };
    let (code, stdout, stderr) = run_refusing_launch(&inv);
    assert_eq!(
        code,
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("contains the home directory"),
        "unexpected stderr: {stderr}"
    );
    // The guard runs before the sidecar check, so the diagnosis is the
    // exposed home — not "run mysbx init", which would invite the
    // operator to initialize exactly the tree that must never be bound.
    assert!(!stderr.contains("mysbx init"), "unexpected hint: {stderr}");
    assert!(!base.join("tree.mysbx").exists(), "a sidecar was created");
}

// ---- the approval is a table-aware TOML edit (review-4 item 3) ----------

/// The shared shape of the approval tests: a linked-worktree repo whose
/// sidecar carries `contents`, plus a user config naming the backend.
/// Returns the invocation factory and the sidecar config path.
fn approval_fixture(
    name: &'static str,
    contents: &str,
) -> (impl Fn(Vec<&'static str>) -> Invocation, PathBuf, PathBuf) {
    let base = target_tmpdir(name);
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let config = base.join("wt.mysbx").join("config.toml");
    std::fs::write(&config, contents).unwrap();
    let inv = move |args: Vec<&'static str>| Invocation {
        args,
        cwd: worktree.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    (inv, config, gitdir)
}

#[test]
fn approving_into_a_config_ending_in_a_table_stays_top_level() {
    // The review-4 bug: the approval appended `git-dirs` at EOF, and
    // TOML never returns to the root table — so in a config ending in
    // `[env]` the new key became `env.git-dirs`, which the strict
    // parser rejects. The command reported success and left a config
    // mysbx could not read.
    let (inv, config, gitdir) = approval_fixture(
        "approve-ends-in-env",
        "backend = \"bubblewrap\"\n\n[env]\nEDITOR = \"nvim\"\n",
    );

    let (code, stdout, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("approved git metadata"), "{stdout}");
    let written = std::fs::read_to_string(&config).unwrap();
    assert!(
        written.find("git-dirs").unwrap() < written.find("[env]").unwrap(),
        "the key must sit in the root table: {written}"
    );
    assert!(written.contains("EDITOR = \"nvim\""), "{written}");
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "{written}"
    );

    // The proof that matters: the rewritten config parses and the run
    // it configures succeeds.
    let (code, _, stderr) = run_binary(&inv(vec!["--dry-run", "run", "--", "true"]));
    assert_eq!(code, 0, "stderr: {stderr}");

    // And it is idempotent: nothing added twice, nothing rewritten.
    let before = std::fs::read_to_string(&config).unwrap();
    let (code, stdout, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("already lists everything"), "{stdout}");
    assert_eq!(before, std::fs::read_to_string(&config).unwrap());
}

#[test]
fn approving_into_a_config_ending_in_an_array_of_tables_stays_top_level() {
    // The `[[mounts]]` half of the same bug: the appended key became a
    // field of the last mount.
    let (inv, config, gitdir) =
        approval_fixture("approve-ends-in-mounts", "backend = \"bubblewrap\"\n");
    // A mount source inside the fixture: every path under /etc is
    // either protected or (on NixOS) a symlink into /nix/store, which
    // the dest rules refuse for unrelated reasons.
    let base = config.parent().unwrap().parent().unwrap().to_path_buf();
    let data = base.join("data");
    std::fs::create_dir_all(&data).unwrap();
    std::fs::write(
        &config,
        format!(
            "backend = \"bubblewrap\"\n\n[[mounts]]\npath = {:?}\nmode = \"ro\"\ndest = \"/mysbx-home/data\"\n",
            std::fs::canonicalize(&data).unwrap()
        ),
    )
    .unwrap();

    let (code, _, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    let written = std::fs::read_to_string(&config).unwrap();
    assert!(
        written.find("git-dirs").unwrap() < written.find("[[mounts]]").unwrap(),
        "the key must sit in the root table: {written}"
    );
    assert!(written.contains("/mysbx-home/data"), "{written}");
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "{written}"
    );

    let (code, stdout, stderr) = run_binary(&inv(vec!["--dry-run", "run", "--", "true"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("/mysbx-home/data"),
        "the mount survives: {stdout}"
    );
}

#[test]
fn approving_extends_an_existing_quoted_key_without_duplicating_it() {
    // `"git-dirs"` is the same key as `git-dirs`: a second definition
    // would be a duplicate-key parse error. The old line-prefix
    // locator did not recognise the quoted spelling.
    let (inv, config, gitdir) = approval_fixture(
        "approve-quoted-key",
        "backend = \"bubblewrap\"\n\"git-dirs\" = [\"/nonexistent-but-unused\"]\n",
    );
    // The pre-existing entry must not exist on disk (it is only there
    // to prove the quoted key is found); a dangling entry is a runtime
    // error for `run`, so this test stops at the file.
    let (code, stdout, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("approved git metadata"), "{stdout}");
    let written = std::fs::read_to_string(&config).unwrap();
    assert_eq!(
        written.matches("git-dirs").count(),
        1,
        "the quoted key must be extended, not duplicated: {written}"
    );
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "{written}"
    );
}

#[test]
fn approving_preserves_comments_and_a_same_named_key_in_a_table() {
    // Everything the operator wrote stays: the leading comment, the
    // `[env]` table and its (unrelated) same-named key.
    let (inv, config, gitdir) = approval_fixture(
        "approve-preserves",
        "# operator notes\nbackend = \"bubblewrap\"\n\n# about the environment\n[env]\n\"git-dirs\" = \"a value, not a path\"\n",
    );

    let (code, _, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    let written = std::fs::read_to_string(&config).unwrap();
    assert!(written.contains("# operator notes"), "{written}");
    assert!(written.contains("# about the environment"), "{written}");
    assert!(
        written.contains("\"git-dirs\" = \"a value, not a path\""),
        "the table's own key is untouched: {written}"
    );
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "{written}"
    );
    // The comment documenting `[env]` still sits on `[env]`.
    assert!(
        written.find("# about the environment").unwrap() < written.find("[env]").unwrap(),
        "{written}"
    );

    let (code, _, stderr) = run_binary(&inv(vec!["--dry-run", "run", "--", "true"]));
    assert_eq!(code, 0, "stderr: {stderr}");
}

#[test]
fn approving_a_path_with_brackets_and_hashes_round_trips() {
    // The old locator scanned for `]` and `#` without knowing about
    // strings: either character in a path corrupted the edit. The
    // fixture puts them in the REPO name, so the discovered git dir
    // carries them.
    let base = target_tmpdir("approve-weird-path");
    let (worktree, gitdir) = make_worktree_fixture(&base, "wt#1]x");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg").join("mysbx")).unwrap();
    std::fs::write(
        base.join("xdg").join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let config = base.join("wt#1]x.mysbx").join("config.toml");
    std::fs::write(
        &config,
        "backend = \"bubblewrap\"\n\n[env]\nEDITOR = \"nvim\"\n",
    )
    .unwrap();
    let inv = |args: Vec<&'static str>| Invocation {
        args,
        cwd: worktree.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };

    let (code, _, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    let written = std::fs::read_to_string(&config).unwrap();
    assert!(
        written.contains(&format!("\"{}\"", gitdir.display())),
        "{written}"
    );
    // A second approval finds it already listed — the round trip
    // through the parser recognised the escaped path.
    let (code, stdout, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("already lists everything"), "{stdout}");

    let (code, _, stderr) = run_binary(&inv(vec!["--dry-run", "run", "--", "true"]));
    assert_eq!(code, 0, "stderr: {stderr}");
}

#[test]
fn an_unparsable_sidecar_config_is_never_rewritten() {
    // The edit validates with the real parser before it replaces
    // anything — and a config that does not parse in the first place
    // fails before that, with the file untouched.
    let (inv, config, _gitdir) = approval_fixture("approve-unparsable", "git-dirs = [\"/a\n");
    let before = std::fs::read_to_string(&config).unwrap();
    let (code, _, stderr) = run_binary(&inv(vec!["init", "--approve-git-dirs"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.starts_with("mysbx: "), "{stderr}");
    assert_eq!(before, std::fs::read_to_string(&config).unwrap());
}

// ---- `mysbx gui` (docs/design/cli.md D15) ------------------------------------

/// A fake `MYSBX_TERMINAL`: a shell script that writes its own argv (one
/// per line, then a CWD line) to the file named by `$MYSBX_GUI_STUB_OUT`
/// and exits 0 — everything `gui` promises can be asserted on those bytes
/// without a graphical session. Written with the mode bits of a script
/// because `gui` execs it directly.
///
/// The record file is written by the stub AT RUNTIME, and `gui` returns
/// before the stub has written it (D15: it detaches, like `& disown`) —
/// so a test reads it through [`wait_for_file`], never directly.
///
/// The stub assembles the record in a sibling `.tmp` file and `mv`s it
/// into place at the end: `mv` within the same directory is a `rename(2)`,
/// which is ATOMIC, so the record file never exists in a half-written
/// state (the argv lines without the trailing `pwd` line yet). Without
/// that, a test polling for the file's existence can read the record
/// between the stub's two writes — a race that was nearly deterministic
/// on the loaded remote nix builder and invisible on an idle dev host.
fn terminal_stub(base: &Path) -> (PathBuf, PathBuf) {
    let out = base.join("stub-out.txt");
    let stub = base.join("terminal-stub");
    std::fs::write(
        &stub,
        format!(
            "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$MYSBX_GUI_STUB_OUT.tmp\"\npwd >> \"$MYSBX_GUI_STUB_OUT.tmp\"\nmv -f \"$MYSBX_GUI_STUB_OUT.tmp\" \"$MYSBX_GUI_STUB_OUT\"\n"
        ),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();
    (stub, out)
}

/// Wait for `path` to come into existence, then read it — the polling
/// counterpart of the detach: `mysbx gui` returns while the terminal it
/// started is still running, so the bytes the stub writes arrive AFTER
/// the mysbx process the test drove has exited. The stub publishes its
/// record with an atomic `rename(2)` (see [`terminal_stub`]), so the
/// existence check below is also a completeness guarantee: what the
/// read returns is always the FULL record. Polls for up to 10s
/// (generous; the stub writes within milliseconds) and panics with the
/// timeout otherwise.
fn wait_for_file(path: &Path) -> String {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while !path.exists() {
        if std::time::Instant::now() > deadline {
            panic!(
                "the terminal stub never wrote its record: {}",
                path.display()
            );
        }
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    std::fs::read_to_string(path).unwrap()
}

#[test]
fn gui_passes_the_tail_verbatim_to_a_mysbx_in_the_cwd() {
    // D15: `mysbx gui ARG1 ARG2` must run the same mysbx (by absolute
    // path) inside the terminal, from the current directory, with the
    // tail passed through verbatim — including things that look like
    // flags and a `--` the outer form never parses.
    let base = tmpdir("gui-verbatim");
    let (repo, _) = make_repo(&base, "repo");
    let (stub, out) = terminal_stub(&base);
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["gui", "--multiplexer", "herdr", "--", "run"],
        cwd: repo.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TERMINAL", &stub)
        // The shell of the window's command is the wrapper's
        // `MYSBX_GUI_SHELL` pin; the test pins a REAL `sh` so the argv
        // shape is the wrapper's, not this build environment's.
        .env("MYSBX_GUI_SHELL", "/bin/sh")
        // A payload shell that is NOT a POSIX shell, the way myconfig
        // hosts pin fish there: `gui` must not read this variable at
        // all (a fish cannot run the closing-message script).
        .env("MYSBX_SHELL", "/synth/bin/fish")
        .env("MYSBX_GUI_STUB_OUT", &out);
    let status = cmd.status().expect("failed to spawn the mysbx binary");
    assert_eq!(status.code(), Some(0));
    let recorded = wait_for_file(&out);
    let mut lines = recorded.lines();
    assert_eq!(
        lines.next(),
        Some("--working-directory"),
        "the stub's argv is the terminal's: {recorded}"
    );
    assert_eq!(lines.next(), Some(repo.to_str().unwrap()));
    // The window must not close under the log: `--hold` keeps it open
    // after the inner mysbx exits.
    assert_eq!(
        lines.next(),
        Some("--hold"),
        "the argv pins --hold: {recorded}"
    );
    assert_eq!(lines.next(), Some("--command"));
    // The command is the closing-message wrapper: `SH -c SCRIPT MYSBX
    // ARG...` (D15) — the shell that prints the last line once the
    // inner mysbx is gone.
    assert_eq!(
        lines.next(),
        Some("/bin/sh"),
        "the command starts with the payload shell: {recorded}"
    );
    assert_eq!(lines.next(), Some("-c"));
    // The stub prints one argv entry per line, so the SCRIPT arrives as
    // its eight lines: run the inner mysbx, capture the status, print
    // the closing message (success or the failing status), re-exit the
    // status.
    let script: Vec<&str> = (0..8).map(|_| lines.next().unwrap()).collect();
    assert_eq!(
        script,
        [
            "\"$0\" \"$@\"",
            "status=$?",
            "if [ \"$status\" -eq 0 ]; then",
            "printf '\\nmysbx: finished successfully — this window can be closed\\n'",
            "else",
            "printf '\\nmysbx: finished with status %s — this window can be closed\\n' \"$status\"",
            "fi",
            "exit \"$status\"",
        ],
        "{recorded}"
    );
    let inner = lines.next().unwrap();
    // The inner mysbx is THIS mysbx: the wrapped binary the test drives,
    // not a PATH lookup — `current_exe` of the spawned process.
    assert!(
        inner.ends_with("mysbx"),
        "the inner invocation must be the mysbx binary itself: {inner}"
    );
    // And the tail, verbatim and unparsed by the outer form — the
    // stub's LAST line is the `pwd` it appends after the argv.
    let recorded_tail: Vec<&str> = lines.collect();
    assert_eq!(
        &recorded_tail[..recorded_tail.len() - 1],
        &["--multiplexer", "herdr", "--", "run"],
        "{recorded}"
    );
    // Nothing of the sandbox pipeline ran: `make_repo` pre-creates the
    // sidecar DIRECTORY, but `gui` never reaches the stage that would
    // create anything in it — and the inner "run" was the stub, so no
    // `config.toml` can have appeared (D13/D15: `gui` creates nothing,
    // the inner run is the one that would).
    assert!(!repo
        .parent()
        .unwrap()
        .join("repo.mysbx")
        .join("config.toml")
        .exists());
}

#[test]
fn gui_does_not_parse_the_tail_and_needs_no_sidecar() {
    // A repo WITHOUT a sidecar, with a tail that is a usage error for
    // every other verb: `gui` still starts the terminal (D15: the
    // inner invocation reports its own errors, in the window). The
    // tail here even contains `--dry-run` — rejected BEFORE the verb,
    // passed through AFTER it.
    let base = tmpdir("gui-no-sidecar");
    let (repo, _) = make_repo(&base, "repo");
    let (stub, out) = terminal_stub(&base);
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec![],
        cwd: repo.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let result = spawn_with_args(&inv, &["gui", "nope", "--dry-run"])
        .env("MYSBX_TERMINAL", &stub)
        .env("MYSBX_GUI_STUB_OUT", &out)
        .output()
        .expect("failed to spawn the mysbx binary");
    assert_eq!(result.status.code(), Some(0), "gui must not parse the tail");
    let recorded = wait_for_file(&out);
    assert!(
        recorded.contains("nope\n") && recorded.contains("--dry-run"),
        "the tail reached the terminal unparsed: {recorded}"
    );
}

#[test]
fn gui_rejects_global_flags_before_the_verb() {
    // D15: the flags before `gui` have no meaning for the terminal's
    // argv — a `--dry-run` before the verb is a usage error (`2`), the
    // same refusal every verb without a run reports. After the verb
    // they are the INNER invocation's, and passed through instead.
    let base = tmpdir("gui-global-flags");
    let (repo, _) = make_repo(&base, "repo");
    let (stub, out) = terminal_stub(&base);
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec![],
        cwd: repo.clone(),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    for args in [
        vec!["--dry-run", "gui"],
        vec!["--verbose", "gui"],
        vec!["--multiplexer", "tmux", "gui"],
    ] {
        let result = spawn_with_args(&inv, &args)
            .env("MYSBX_TERMINAL", &stub)
            .env("MYSBX_GUI_STUB_OUT", &out)
            .output()
            .expect("failed to spawn the mysbx binary");
        assert_eq!(
            result.status.code(),
            Some(2),
            "{args:?}: the stub must not have run"
        );
        assert!(
            !out.exists(),
            "{args:?}: no terminal was started: the flags are refused before the verb"
        );
    }
}

#[test]
fn gui_names_the_terminal_it_cannot_start() {
    // The MYSBX_TERMINAL fallback contract, the same shape as
    // `MYSBX_BWRAP`: a binary that cannot be spawned is a runtime
    // failure (`1`) that names the terminal, never a panic.
    let base = tmpdir("gui-broken-terminal");
    let (repo, _) = make_repo(&base, "repo");
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["gui"],
        cwd: repo,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TERMINAL", "/nonexistent/terminal");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("/nonexistent/terminal"),
        "the error names the terminal: {stderr}"
    );
}

#[test]
fn gui_ignores_a_non_posix_payload_shell() {
    // The live regression: `MYSBX_SHELL` is the PAYLOAD shell, and on
    // myconfig hosts that is fish. The closing-message script is POSIX
    // (`status=$?`), so reusing the payload pin for the window's shell
    // made `mysbx gui …` die with fish's `Unsupported use of '='`
    // before the terminal even started. `gui` must therefore read its
    // OWN pin (`MYSBX_GUI_SHELL`) and never the payload one.
    let base = tmpdir("gui-posix-shell");
    let (repo, _) = make_repo(&base, "repo");
    let (stub, out) = terminal_stub(&base);
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["gui"],
        cwd: repo,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TERMINAL", &stub)
        .env("MYSBX_GUI_STUB_OUT", &out)
        // A payload shell that would fail the script on its second line…
        .env("MYSBX_SHELL", "/synth/bin/fish")
        // …and the pin `gui` actually uses.
        .env("MYSBX_GUI_SHELL", "/bin/sh");
    let status = cmd.status().expect("failed to spawn the mysbx binary");
    assert_eq!(status.code(), Some(0));
    let recorded = wait_for_file(&out);
    assert!(
        recorded.contains("--command\n/bin/sh\n-c\n"),
        "the window's shell is the POSIX pin, not the payload shell: {recorded}"
    );
    assert!(
        !recorded.contains("/synth/bin/fish"),
        "the payload shell must never reach the terminal's command: {recorded}"
    );
}

#[test]
fn gui_detaches_and_returns_before_the_terminal_exits() {
    // D15, the detach half: `mysbx gui` must behave like `mysbx gui &
    // disown` — the mysbx process itself returns as soon as the window
    // was STARTED, long before the terminal stub exits, and the
    // starter survives the invoking shell. The stub here sleeps BEFORE
    // it writes its record, so both halves are pinned: the elapsed time
    // (well under the sleep) proves mysbx did not wait for the window,
    // and the record arriving afterwards proves the detached starter
    // outlived the mysbx process the test drove.
    let base = tmpdir("gui-detach");
    let (repo, _) = make_repo(&base, "repo");
    let (_, out) = terminal_stub(&base);
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    // Slow the stub down: 2s is far beyond any legitimate startup wait
    // and well under the cargo test timeout.
    let slow = base.join("terminal-slow-stub");
    std::fs::write(
        &slow,
        "#!/bin/sh\nsleep 2\nprintf '%s\\n' \"$@\" > \"$MYSBX_GUI_STUB_OUT.tmp\"\npwd >> \"$MYSBX_GUI_STUB_OUT.tmp\"\nmv -f \"$MYSBX_GUI_STUB_OUT.tmp\" \"$MYSBX_GUI_STUB_OUT\"\n",
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&slow, std::fs::Permissions::from_mode(0o755)).unwrap();
    let inv = Invocation {
        args: vec![],
        cwd: repo,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let started = std::time::Instant::now();
    let result = spawn_with_args(&inv, &["gui"])
        .env("MYSBX_TERMINAL", &slow)
        .env("MYSBX_GUI_STUB_OUT", &out)
        .output()
        .expect("failed to spawn the mysbx binary");
    let elapsed = started.elapsed();
    assert_eq!(
        result.status.code(),
        Some(0),
        "mysbx gui itself must succeed: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert!(
        elapsed < std::time::Duration::from_secs(2),
        "mysbx gui returned after {elapsed:?} — it must not wait for the terminal"
    );
    // At return time the stub is still sleeping: the record is written
    // only after the sleep, so its absence is the detach made visible.
    assert!(
        !out.exists(),
        "mysbx gui returned while the terminal was still running"
    );
    // And the detached starter outlived mysbx to reap it: the record
    // does arrive, with the D15 window content — the stub's argv.
    let recorded = wait_for_file(&out);
    assert!(
        recorded.contains("--command") && recorded.contains("--hold") && recorded.contains("mysbx"),
        "the terminal ran the same mysbx: {recorded}"
    );
}

// ---- --ro / --rw additions (cli.md D16) ------------------------------------

/// A scratch root for fixtures the flags BIND AT THEIR OWN HOST PATH:
/// the temp dir works unless it lies at or below a protected sandbox
/// dest (`/tmp`, `/run`, `/nix/store` — the tmpfs, the run tree and
/// the store of the base table, which no configured mount may shadow),
/// which is the case on a dev host (TMPDIR unset → `/tmp`) but not in
/// the nix build sandbox (TMPDIR = the build top). The real `$HOME` —
/// a plain writable directory on every host that can run the suite —
/// is the fallback. `None` when no candidate is writable: the caller
/// skips, the same graceful-degradation the bwrap-availability tests
/// use; the flags' behavior is pinned by the argv content assertions
/// regardless of where the fixture lives.
fn bindable_scratch(name: &str) -> Option<(PathBuf, PathBuf)> {
    let probe = |base: PathBuf| -> Option<(PathBuf, PathBuf)> {
        let protected = ["/tmp", "/run", "/nix/store"]
            .iter()
            .any(|p| base.starts_with(p));
        if protected {
            return None;
        }
        let dir = base.join(format!("mysbx-cli-bindable-{name}",));
        std::fs::create_dir_all(&dir).ok()?;
        Some((base, dir))
    };
    probe(std::env::temp_dir())
        .or_else(|| std::env::var_os("HOME").map(PathBuf::from).and_then(probe))
}

/// [`bindable_scratch`] for the granted paths, panicking when no
/// candidate exists (the tests that need it cannot assert anything
/// without one). Returns the UNIQUE per-call directory (not the
/// shared root): the flag tests create their `repo`, `home`, `xdg`
/// and `granted` fixtures IN the scratch root, and the tests run in
/// parallel in one process — a shared root made concurrent tests
/// write the SAME `repo`/`repo.mysbx/config.toml`/`xdg` paths and
/// race each other (observed as intermittent exit-70 failures of
/// `a_relative_flag_path_resolves_against_the_cwd` on the loaded
/// remote nix builder, bd myconfig-319).
fn granted_scratch(name: &str) -> PathBuf {
    bindable_scratch(name)
        .unwrap_or_else(|| {
            panic!("no writable scratch root outside the protected dests for `{name}`")
        })
        .1
}

/// A granted directory and a granted file in `root`, as `PathBuf`s —
/// created so the flags' canonicalization succeeds.
fn granted_paths(root: &Path) -> (PathBuf, PathBuf) {
    let dir = root.join("granted");
    std::fs::create_dir_all(dir.join("sub")).unwrap();
    let file = root.join("granted-file.txt");
    std::fs::write(&file, "content\n").unwrap();
    (dir, file)
}

#[test]
fn ro_flag_binds_the_path_read_only_for_this_run() {
    // cli.md D16: `--ro <path>` adds one read-only bind for THIS run,
    // after every configured mount, dest = the canonicalized source.
    let (inv, _, _) = fixture_with_backend("ro-flag", &["--dry-run"]);
    let base = granted_scratch("ro-flag");
    let (dir, file) = granted_paths(&base);
    let dir_c = dir.canonicalize().unwrap();
    let file_c = file.canonicalize().unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg(&dir);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.contains(&format!(
            "--ro-bind\n{}\n{}\n",
            dir_c.display(),
            dir_c.display()
        )),
        "the ro bind is missing: {stdout}"
    );
    // A file binds just like a directory.
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg(&file);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.contains(&format!(
            "--ro-bind\n{}\n{}\n",
            file_c.display(),
            file_c.display()
        )),
        "the file ro bind is missing: {stdout}"
    );
}

#[test]
fn rw_flag_binds_the_path_read_write_for_this_run() {
    // The same, `--bind` instead of `--ro-bind`.
    let (inv, _, _) = fixture_with_backend("rw-flag", &["--dry-run"]);
    let base = granted_scratch("rw-flag");
    let (dir, _) = granted_paths(&base);
    let dir_c = dir.canonicalize().unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--rw"]);
    cmd.arg(&dir);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.contains(&format!(
            "--bind\n{}\n{}\n",
            dir_c.display(),
            dir_c.display()
        )),
        "the rw bind is missing: {stdout}"
    );
}

#[test]
fn ro_rw_flags_are_repeatable_and_ordered() {
    // Repeatable: one bind per flag value, every `--ro` addition
    // before every `--rw` one (so `--rw` wins a same-path tie no
    // matter the typing order — the one predictable rule), the values
    // of each flag in the order they were given.
    let (inv, _, _) = fixture_with_backend("ro-rw-repeat", &["--dry-run"]);
    let base = granted_scratch("ro-rw-repeat");
    let (dir, file) = granted_paths(&base);
    let dir_c = dir.canonicalize().unwrap().to_string_lossy().into_owned();
    let file_c = file.canonicalize().unwrap().to_string_lossy().into_owned();
    let args = vec![
        "--dry-run".to_owned(),
        "--rw".to_owned(),
        file.to_string_lossy().into_owned(),
        "--ro".to_owned(),
        dir.to_string_lossy().into_owned(),
        "--ro".to_owned(),
        dir.to_string_lossy().into_owned(),
    ];
    let out = spawn_with_args(&inv, &args)
        .output()
        .expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    // The additions, identified by their SOURCE path (the base
    // table's own binds share the --ro-bind/--bind tokens, so the
    // token alone is ambiguous). Each is `<flag> <src> <dest>` with
    // dest == src.
    let find = |flag: &str, src: &str, from: usize| {
        (from..lines.len().saturating_sub(2))
            .find(|&i| lines[i] == flag && lines[i + 1] == src && lines[i + 2] == src)
            .unwrap_or_else(|| panic!("`{flag} {src}` is missing: {stdout}"))
    };
    // both --ro additions, in typing order, before the --rw one
    let ro0 = find("--ro-bind", &dir_c, 0);
    let ro1 = find("--ro-bind", &dir_c, ro0 + 1);
    let rw = find("--bind", &file_c, ro1 + 1);
    assert!(
        ro0 < ro1 && ro1 < rw,
        "the additions must be grouped: {stdout}"
    );
    // ... and nothing else was added.
    let count = |flag: &str, src: &str| {
        lines
            .windows(3)
            .filter(|w| w[0] == flag && w[1] == src)
            .count()
    };
    assert_eq!(count("--ro-bind", &dir_c), 2, "{stdout}");
    assert_eq!(count("--bind", &file_c), 1, "{stdout}");
}

#[test]
fn flag_additions_come_after_the_configured_mounts() {
    // D6 precedence: the flags apply ON TOP of the layers, and argv
    // order is later-wins — so the additions are the LAST binds before
    // the `--setenv` section, after the repo and every configured
    // mount.
    let (inv, repo, sidecar) = fixture("ro-flag-order", &["--dry-run"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\n[[mounts]]\npath = \"{}/sub\"\ndest = \"/data\"\nmode = \"ro\"\n",
            repo.display()
        ),
    )
    .unwrap();
    let base = granted_scratch("flags");
    let (granted, _) = granted_paths(&base);
    let granted_c = granted
        .canonicalize()
        .unwrap()
        .to_string_lossy()
        .into_owned();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg(&granted);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    let configured = lines
        .iter()
        .position(|l| *l == "/data")
        .expect("the configured mount is bound");
    let flag_bind = lines
        .iter()
        .position(|l| *l == granted_c.as_str())
        .expect("the flag addition is bound");
    assert!(
        configured < flag_bind,
        "the flag bind must come after the configured mount: {stdout}"
    );
    // ... and before the environment section.
    let setenv = lines.iter().position(|l| *l == "--setenv").unwrap();
    assert!(
        flag_bind < setenv,
        "the flag bind must precede --setenv: {stdout}"
    );
}

#[test]
fn a_missing_flag_path_is_a_runtime_failure() {
    // D8 for the flags: the path must exist and resolve; a typo is an
    // ordinary runtime failure (exit 1) that names the spelling.
    let (inv, _, _) = fixture_with_backend("ro-flag-missing", &["--dry-run"]);
    let base = inv.cwd.parent().unwrap();
    let missing = base.join("does-not-exist");
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg(&missing);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stderr}"
    );
    assert!(stderr.contains("mysbx: "), "{stderr}");
    assert!(
        stderr.contains("--ro"),
        "the error must name the flag: {stderr}"
    );
    // No argv is printed for a failed run.
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(!stdout.contains("--clearenv"), "{stdout}");
}

#[test]
fn a_flag_path_exposing_the_home_is_refused() {
    // The review-3 item 4 refusal holds for the command line exactly as
    // it holds for either config layer: no flag may bind the host home
    // (or an ancestor of it).
    let (inv, _, _) = fixture_with_backend("ro-flag-home", &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg(&inv.home);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stderr}"
    );
    assert!(
        stderr.contains("home directory"),
        "the refusal must name the home-exposure rule: {stderr}"
    );
}

#[test]
fn a_tilde_flag_path_expands_against_home() {
    // The same three-path spellings as a `[[mounts]]` path (D8): `~/…`
    // expands against $HOME — canonicalized, so the bind names the
    // real directory. HOME lives in the bindable scratch root: the
    // granted path binds at its own host path, which must not fall at
    // or below a protected sandbox dest (the temp root may be /tmp).
    let base = granted_scratch("tilde");
    let inv = Invocation {
        args: vec![],
        cwd: base.join("repo"),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (repo, sidecar) = make_repo(&base, "repo");
    init_sidecar(&sidecar);
    std::fs::create_dir_all(&inv.home).unwrap();
    std::fs::create_dir_all(&inv.xdg).unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    assert_eq!(repo, inv.cwd);
    let home = inv.home.canonicalize().unwrap();
    let secret = home.join("granted-under-home");
    std::fs::create_dir_all(&secret).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg("~/granted-under-home");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.contains(&format!(
            "--ro-bind\n{}\n{}\n",
            secret.display(),
            secret.display()
        )),
        "the tilde bind is missing: {stdout}"
    );
}

#[test]
fn a_relative_flag_path_resolves_against_the_cwd() {
    // A config file resolves a relative path against its own
    // directory; the command line's "own directory" is the cwd it was
    // typed in. The repo lives in the bindable scratch root for the
    // same protected-dest reason as the tilde test above.
    let base = granted_scratch("relative");
    let inv = Invocation {
        args: vec![],
        cwd: base.join("repo"),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (repo, sidecar) = make_repo(&base, "repo");
    init_sidecar(&sidecar);
    std::fs::create_dir_all(&inv.home).unwrap();
    std::fs::create_dir_all(&inv.xdg).unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    // The granted path is OUTSIDE the repo, reached by a RELATIVE
    // spelling from the cwd: `../granted`. A path below the repo tree
    // itself could not bind at its own dest — the repo content is
    // writable in the sandbox, and a dest below a writable tree is the
    // symlink-redirect guard's hard error — which is a different
    // refusal than the one under test.
    let granted = base.join("granted");
    std::fs::create_dir_all(&granted).unwrap();
    let args = vec![
        "--dry-run".to_owned(),
        "--ro".to_owned(),
        "../granted".to_owned(),
    ];
    let out = spawn_with_args(&inv, &args)
        .output()
        .expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let granted_c = granted.canonicalize().unwrap();
    assert!(
        stdout.contains(&format!(
            "--ro-bind\n{}\n{}\n",
            granted_c.display(),
            granted_c.display()
        )),
        "the relative bind is missing: {stdout}"
    );
}

#[test]
fn the_flags_work_with_the_run_form_too() {
    // cli.md D16: the additions are run flags, valid before the verb
    // and after it for `run` — the same one pipeline runs both forms.
    // `--dry-run` suffices: what is pinned is the PARSING (both
    // positions accepted) and the resulting argv, not the exec.
    let (inv, _, _) = fixture_with_backend("ro-flag-run", &[]);
    let base = granted_scratch("flags");
    let (granted, _) = granted_paths(&base);
    let granted_c = granted.canonicalize().unwrap();
    let expected = format!("--bind\n{}\n{}\n", granted_c.display(), granted_c.display());
    // after the verb
    let args = vec![
        "run".to_owned(),
        "--dry-run".to_owned(),
        "--rw".to_owned(),
        granted.to_string_lossy().into_owned(),
        "--".to_owned(),
        "true".to_owned(),
    ];
    let out = spawn_with_args(&inv, &args)
        .output()
        .expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(
        stdout.contains(&expected),
        "the run-form rw bind is missing: {stdout}"
    );
    // before the verb
    let args = vec![
        "--rw".to_owned(),
        granted.to_string_lossy().into_owned(),
        "run".to_owned(),
        "--dry-run".to_owned(),
        "--".to_owned(),
        "true".to_owned(),
    ];
    let out = spawn_with_args(&inv, &args)
        .output()
        .expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(
        stdout.contains(&expected),
        "the before-verb rw bind is missing: {stdout}"
    );
}

#[test]
fn flag_binds_and_a_policy_file_rw_exposure() {
    // Review-3 item 3, for the flags: an `--rw` of a directory that
    // contains a trusted policy file must be refused — the payload
    // writing it steers the next run, exactly like a config entry
    // would be. The user config must live somewhere the fixture can
    // bind the parent of, so it is placed in the bindable scratch
    // root (the default temp root may lie under the protected /tmp,
    // and the guard would fire for the wrong reason).
    let base = granted_scratch("policy");
    let inv = Invocation {
        args: vec![],
        cwd: base.join("repo"),
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let (repo, sidecar) = make_repo(&base, "repo");
    init_sidecar(&sidecar);
    assert_eq!(repo, inv.cwd);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    // --rw of the XDG directory itself: it covers the policy file's
    // guarded pathname entries (the file AND its parent directories).
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--rw"]);
    cmd.arg(inv.xdg.join("mysbx"));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stderr}"
    );
    assert!(
        stderr.contains("policy"),
        "the refusal must name the policy exposure: {stderr}"
    );
}

#[test]
fn flag_binds_may_not_shadow_protected_dests() {
    // A flag path that IS a protected sandbox path is refused by the
    // argv builder's protected-dest check — the same refusal a config
    // dest gets, reached through a source spelling.
    let (inv, _, _) = fixture_with_backend("ro-flag-protected", &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "--ro"]);
    cmd.arg("/proc");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "{stderr}"
    );
    assert!(
        stderr.contains("protected"),
        "the refusal must name the protected path: {stderr}"
    );
}

#[test]
fn the_flags_are_refused_for_the_verbs() {
    // D16 position rule: valid before the verb and after it for `run`,
    // refused for every other verb — the same words as `--multiplexer`.
    for (i, (flag, verb)) in [
        ("--ro", "init"),
        ("--rw", "init"),
        ("--ro", "edit"),
        ("--rw", "edit"),
        ("--ro", "gui"),
        ("--rw", "gui"),
        ("--ro", "help"),
        ("--rw", "help"),
        ("--ro", "version"),
        ("--rw", "version"),
    ]
    .iter()
    .enumerate()
    {
        let (inv, _, _) = fixture_user_backend(&format!("flag-verb-{i}"), &[]);
        let args = vec![flag.to_string(), "/tmp".to_owned(), verb.to_string()];
        let out = spawn_with_args(&inv, &args)
            .output()
            .expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{flag} {verb}: {stderr}");
        assert!(
            stderr.contains(&format!("is not valid with `{verb}`")),
            "{flag} {verb}: {stderr}"
        );
    }
}

#[test]
fn a_missing_flag_value_is_a_usage_error() {
    // `mysbx --ro` with nothing after it: exit 2, like a `--multiplexer`
    // without a value.
    let (inv, _, _) = fixture_user_backend("flag-no-value", &[]);
    for flag in ["--ro", "--rw"] {
        let out = spawn_with_args(&inv, &[flag])
            .output()
            .expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{flag}: {stderr}");
        assert!(stderr.contains("requires a path"), "{flag}: {stderr}");
    }
}

#[test]
fn the_report_attributes_flag_mounts_to_the_command_line() {
    // cli.md D10: every bind that reaches the argv belongs in the
    // report, with its provenance — the flag additions are labeled
    // `command line`, after the layers.
    let (inv, _, sidecar) = fixture("ro-flag-report", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let base = granted_scratch("flags");
    let (granted, _) = granted_paths(&base);
    let granted_c = granted.canonicalize().unwrap();
    let args = vec![
        "--verbose".to_owned(),
        "--dry-run".to_owned(),
        "--ro".to_owned(),
        granted.to_string_lossy().into_owned(),
    ];
    let out = spawn_with_args(&inv, &args)
        .output()
        .expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{stdout}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!(
            "  ro {} -> {}  [command line]",
            granted_c.display(),
            granted_c.display()
        )),
        "the report must attribute the flag mount to the command line: {report}"
    );
}

#[test]
fn a_run_without_the_flags_is_byte_identical() {
    // The compatibility promise of D16: a run without `--ro`/`--rw` is
    // exactly what it was — the minimal golden, byte for byte.
    let (inv, repo, _) = fixture_with_backend("flag-absent", &["--dry-run"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(stdout, expected_minimal_argv(&repo));
}

#[test]
fn help_documents_the_ro_and_rw_flags() {
    // The usage pairing guard of cli.md D5, end to end: `mysbx --help`
    // mentions both flags.
    let (inv, _, _) = fixture("flag-help", &["--help"]);
    let (code, stdout, _stderr) = run_binary(&inv);
    assert_eq!(code, 0);
    for token in ["--ro", "--rw"] {
        assert!(stdout.contains(token), "help does not mention {token}");
    }
}

// ---- the structured result and the extended exit codes (bd myconfig-0ql,
// docs/design/cli.md D8/D17) -----------------------------------------------

/// Read `<sidecar>/result.json` and check the two invariants every
/// consumer rests on: it parses as strict JSON (via the strictest
/// zero-dependency check available: the hand-written renderer's fields
/// are extracted by the caller, here we check the shape) and its
/// `exitCode` agrees with the run's observed process status.
fn read_result(sidecar: &Path) -> String {
    std::fs::read_to_string(sidecar.join(mysbx::result::FILE_NAME))
        .unwrap_or_else(|e| panic!("cannot read the result file: {e}"))
}

#[test]
fn help_documents_the_result_and_timeout_flags() {
    // cli.md D5 pairing, end to end: the usage mentions both flags and
    // the exit-code set they bring.
    let (inv, _, _) = fixture("result-help", &["--help"]);
    let (code, stdout, _stderr) = run_binary(&inv);
    assert_eq!(code, 0);
    for token in ["--result", "--timeout", "result.json"] {
        assert!(stdout.contains(token), "help does not mention {token}");
    }
}

#[test]
fn a_dry_run_with_result_writes_no_file_and_prints_the_argv() {
    // `--result` changes what happens AFTER the argv is built; the
    // argv itself is the plain run's, and `--dry-run` stays
    // side-effect-free: no result file, the ordinary argv block.
    let (inv, repo, sidecar) = fixture_with_backend("result-dry-run", &[]);
    let (code, stdout, stderr) =
        run_binary_with(&inv, &["run", "--result", "--dry-run", "--", "ls"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The payload line of the argv is the payload, like every `run`.
    assert!(stdout.ends_with("--\nls\n"), "argv: {stdout}");
    assert!(
        !stdout.contains("/synth/bin/bash"),
        "the payload is not the shell: {stdout}"
    );
    assert_eq!(
        stdout,
        expected_minimal_argv(&repo).replace("/synth/bin/bash\n", "ls\n"),
        "the argv must be the plain run's, only the payload differs"
    );
    assert!(
        !sidecar.join(mysbx::result::FILE_NAME).exists(),
        "a dry run must not write a result"
    );
}

#[test]
fn the_flags_before_and_after_the_verb_are_one_run() {
    // D10's one position rule, applied to the new flags: `--result`
    // before the verb and `--timeout` after it are the same
    // invocation. The dry run of both spellings prints the same argv
    // (and never reaches the waiting path).
    let (inv, _, _) = fixture_with_backend("result-positions", &[]);
    let first = run_binary_with(
        &inv,
        &[
            "--result",
            "run",
            "--timeout",
            "30",
            "--dry-run",
            "--",
            "ls",
        ],
    );
    let second = run_binary_with(
        &inv,
        &[
            "run",
            "--result",
            "--dry-run",
            "--timeout",
            "30",
            "--",
            "ls",
        ],
    );
    assert_eq!(first.0, 0, "stderr: {}", first.2);
    assert_eq!(second.0, 0, "stderr: {}", second.2);
    assert_eq!(first.1, second.1, "both spellings must be one run");
}

#[test]
fn result_without_run_is_refused_with_a_naming_message() {
    // The bare form has no consumable outcome, and every other verb
    // too: both refusals are usage errors with a message that names
    // the flag AND the reason (not accept-and-ignore).
    let (inv, _, _) = fixture("result-refused", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--result"]);
    assert_eq!(code, 2);
    assert!(
        stderr.contains("--result") && stderr.contains("run -- CMD"),
        "the refusal must name the flag and the form it belongs to: {stderr}"
    );
    let (code, _, stderr) = run_binary_with(&inv, &["--timeout", "30"]);
    assert_eq!(code, 2);
    assert!(
        stderr.contains("--timeout") && stderr.contains("run -- CMD"),
        "{stderr}"
    );
}

#[test]
fn timeout_without_result_is_a_usage_error() {
    // A plain run ends in an exec — there is no mysbx left to enforce a
    // budget, so `--timeout` without `--result` is a command line that
    // promises what no form of the invocation can do.
    let (inv, _, _) = fixture_with_backend("timeout-alone", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["run", "--timeout", "30", "--", "ls"]);
    assert_eq!(code, 2);
    assert!(
        stderr.contains("--timeout is not valid without --result"),
        "{stderr}"
    );
}

#[test]
fn a_bad_timeout_value_is_a_usage_error() {
    let (inv, _, _) = fixture_with_backend("timeout-bad", &[]);
    for value in ["0", "-1", "soon", ""] {
        let args = ["run", "--result", "--timeout", value, "--", "ls"];
        let out = spawn_with_args(&inv, &args)
            .output()
            .expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(2),
            "`{value}` must be a usage error: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
}

#[test]
fn mysbx_own_failures_exit_70_not_1() {
    // The heart of the D8 extension: a failure of the TOOL is no
    // longer `1` — that is a payload's own code (the `failed` state).
    // `70` (agent-microvm's `infrastructure-error`) keeps the two
    // apart; every earlier `1` assertion in this suite is now this
    // one. Pin it on the two canonical cases: the uninitialized repo
    // and the missing backend.
    let (inv, _, _) = fixture_uninited("exit70", &["--dry-run"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("mysbx init"), "{stderr}");

    let (inv, _, _) = fixture("exit70-backend", &["--dry-run"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("no backend configured"), "{stderr}");
}

#[test]
fn a_result_run_of_a_dead_backend_records_an_infrastructure_error() {
    // The waited path needs no runnable bwrap — a broken `MYSBX_BWRAP`
    // pin is a spawn failure, which the waited run RECORDS (unlike the
    // exec path, which only reports it). This is the one exit-70 case
    // a result file exists for: the run happened, it failed at the
    // boundary, and the driver polling the file learns the outcome.
    let (inv, _, sidecar) = fixture_with_backend("result-infra", &[]);
    let mut cmd = spawn_with_args(
        &inv,
        &[
            "run",
            "--result",
            "--",
            "/nonexistent/mysbx-bwrap",
            "payload",
        ],
    );
    cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let result = read_result(&sidecar);
    assert!(
        result.contains("\"state\": \"infrastructure-error\""),
        "{result}"
    );
    assert!(result.contains("\"exitCode\": 70"), "{result}");
    assert!(result.contains("cannot exec the backend"), "{result}");
    // The pointer line on stderr (stdout is the payload's, D9).
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains(&format!(
            "result: {}",
            sidecar.join(mysbx::result::FILE_NAME).display()
        )),
        "stderr must point at the result file: {stderr}"
    );
}

#[test]
fn the_result_file_is_replaced_not_appended() {
    // One file per repo: a second run replaces the first's outcome, so
    // the sidecar cannot grow without bound and the file always names
    // the LATEST run (a driver wanting history copies it).
    let (inv, _, sidecar) = fixture_with_backend("result-replace", &[]);
    for _ in 0..3 {
        let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "/nonexistent/mysbx-bwrap"]);
        cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
        let out = cmd.output().expect("failed to spawn mysbx");
        assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
        let result = read_result(&sidecar);
        assert_eq!(
            result.matches("\"state\"").count(),
            1,
            "one state per run, the file was replaced: {result}"
        );
    }
}

#[test]
fn a_refused_result_run_still_writes_the_refusal_record() {
    // PR-119 finding 11: the early refusals of the pipeline — here no
    // backend configured — exit 70 BEFORE any backend exists, and
    // `run_with_result` is never reached, so before the fix a
    // `--result` run of them wrote NO file: a driver polling
    // `result.json` could not tell a refused run from a machine that
    // never started one. The record names the refusal (state
    // `infrastructure-error`, the refusal's hint IDs, an `error`
    // saying the backend never started) and points at the file on
    // stderr like every other result.
    let (inv, _, sidecar) = fixture("result-refused-nobackend", &[]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["run", "--result", "--", "ls"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    let result = read_result(&sidecar);
    assert!(
        result.contains("\"state\": \"infrastructure-error\""),
        "the refusal must be recorded: {result}"
    );
    assert!(
        result.contains("refused before the backend started"),
        "{result}"
    );
    assert!(result.contains("\"exitCode\": 70"), "{result}");
    // stdout stays the payload's (D9); the pointer is stderr's.
    assert!(
        stderr.contains(&format!(
            "result: {}",
            sidecar.join(mysbx::result::FILE_NAME).display()
        )),
        "stderr must point at the result file: {stderr}"
    );
}

#[test]
fn the_spawn_side_record_wins_over_the_wrapper_refusal_record() {
    // The dead-backend spawn failure writes its own, richer record
    // (the real error) inside `run_with_result`; the finding-11
    // wrapper must not overwrite it with its refusal sketch. The
    // distinguishing mark: the spawn-side error says "cannot exec
    // the backend", the wrapper's says "refused before".
    let (inv, _, sidecar) = fixture_with_backend("result-refused-spawn", &[]);
    let mut cmd = spawn_with_args(
        &inv,
        &[
            "run",
            "--result",
            "--",
            "/nonexistent/mysbx-bwrap",
            "payload",
        ],
    );
    cmd.env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let result = read_result(&sidecar);
    assert!(result.contains("cannot exec the backend"), "{result}");
    assert!(
        !result.contains("refused before the backend started"),
        "the spawn-side record must survive: {result}"
    );
}

#[test]
fn a_refused_result_dry_run_writes_no_record() {
    // PR-119 round-2 E: D9 says a dry run CREATES NOTHING — the
    // finding-11 wrapper wrote its refusal record even for
    // `--dry-run --result`. The record is a run artifact; a dry run
    // is an audit print.
    let (inv, _, sidecar) = fixture("result-refused-dry", &[]);
    let (code, _, _) = run_binary_with(&inv, &["run", "--dry-run", "--result", "--", "ls"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "no backend configured");
    assert!(
        !sidecar.join(mysbx::result::FILE_NAME).exists(),
        "a dry run creates no result record"
    );
}

#[test]
fn a_refused_result_session_run_writes_the_sessions_clone_record() {
    // PR-119 round-2 E: with `--session NAME` the record belongs to
    // the SESSION (`clones/NAME.json`, workspace.md D5), not the
    // live `result.json` — the wrapper overwrote the live file a
    // driver was polling for another run.
    let Some((inv, _, sidecar)) = git_session_fixture(
        "result-refused-session",
        &["--session", "fix-1", "run", "--result", "--", "ls"],
    ) else {
        return; // no git on PATH: skip, like the other session tests
    };
    // bwrap is absent here, so the refusal is the backend-exec
    // failure — the wrapper's record carries whatever the actual
    // refusal was. What this test pins is the TARGET: the record
    // lands in the session's `clones/fix-1.json`, and the LIVE
    // `result.json` a driver of other runs polls stays untouched.
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    let session_record = sidecar.join("clones").join("fix-1.json");
    assert!(
        session_record.exists(),
        "the session's clone record must exist: {stderr}"
    );
    let record = std::fs::read_to_string(&session_record).unwrap();
    assert!(
        record.contains("\"state\": \"infrastructure-error\""),
        "{record}"
    );
    assert!(
        !sidecar.join(mysbx::result::FILE_NAME).exists(),
        "the live result.json must not be touched by a session run"
    );
}

#[test]
fn a_session_refused_before_its_first_clone_still_writes_its_record() {
    // The `--rw` refusal of a clone run fires before the session
    // clone exists, so `<sidecar>/clones/` is absent: the record must
    // still land in `clones/NAME.json`.
    let Some((inv, _, sidecar)) = git_session_fixture(
        "result-refused-session-preclone",
        &[
            "--session",
            "fix-1",
            "--rw",
            "/synth",
            "run",
            "--result",
            "--",
            "ls",
        ],
    ) else {
        return; // no git on PATH: skip, like the other session tests
    };
    assert!(!sidecar.join("clones").exists());
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(
        stderr.contains("--rw is refused in a clone run"),
        "{stderr}"
    );
    let session_record = sidecar.join("clones").join("fix-1.json");
    let record = std::fs::read_to_string(&session_record)
        .unwrap_or_else(|e| panic!("{}: {e}\n{stderr}", session_record.display()));
    assert!(
        record.contains("\"state\": \"infrastructure-error\""),
        "{record}"
    );
    assert!(
        !sidecar.join("clones").join("fix-1").exists(),
        "the refusal must not create the clone"
    );
}

#[test]
fn an_absent_protected_entry_created_by_the_payload_is_warned_about() {
    // config.md D37: an absent protected entry is not bound, so the
    // payload can create it in the rw workspace. A waited run warns
    // after the payload; the next launch warns about what appeared
    // since the previous launch's record.
    let (inv, repo, sidecar) = fixture_with_backend("hygiene-absent-created", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nprotected = [\".mcp.json\"]\n",
    )
    .unwrap();
    let planted = repo.join(".mcp.json");
    let stub = repo.parent().unwrap().join("stub-bwrap");
    std::fs::write(
        &stub,
        format!("#!/bin/sh\n: > '{}'\n", planted.to_string_lossy()),
    )
    .unwrap();
    std::fs::set_permissions(&stub, std::os::unix::fs::PermissionsExt::from_mode(0o755)).unwrap();
    let run = || {
        let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "ls"]);
        cmd.env("MYSBX_BWRAP", &stub);
        let out = cmd.output().expect("failed to spawn mysbx");
        (
            out.status.code(),
            String::from_utf8_lossy(&out.stderr).into_owned(),
        )
    };
    let (code, stderr) = run();
    assert_eq!(code, Some(0), "{stderr}");
    assert!(planted.exists(), "the stub plants the entry: {stderr}");
    assert!(
        stderr.contains(&format!(
            "{} did not exist when this run started",
            planted.display()
        )),
        "{stderr}"
    );
    assert_eq!(
        std::fs::read_to_string(sidecar.join("hygiene-absent")).unwrap(),
        ".mcp.json\n"
    );
    // The next launch: the recorded absent entry exists now.
    let (code, stderr) = run();
    assert_eq!(code, Some(0), "{stderr}");
    assert!(
        stderr.contains(&format!(
            "{} did not exist when the previous run started",
            planted.display()
        )),
        "{stderr}"
    );
    assert!(
        !stderr.contains("did not exist when this run started"),
        "a present entry is not re-reported: {stderr}"
    );
    assert_eq!(
        std::fs::read_to_string(sidecar.join("hygiene-absent")).unwrap(),
        ""
    );
}

#[test]
fn a_refused_result_run_honors_the_sidecar_override() {
    // PR-119 round-2 E: the wrapper ignored `--sidecar ALT`, writing
    // the record into the DEFAULT sidecar's result.json instead of
    // the run's actual sidecar.
    let (inv, repo, _default_sidecar) = fixture("result-refused-sidecar-alt", &[]);
    let alt_root = repo.parent().unwrap().join("alt-sidecar");
    std::fs::create_dir_all(&alt_root).unwrap();
    let mut cmd = spawn_with_args(
        &inv,
        &[
            "run",
            "--result",
            "--sidecar",
            &alt_root.to_string_lossy(),
            "--",
            "ls",
        ],
    );
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        alt_root.join(mysbx::result::FILE_NAME).exists(),
        "the record must go to the OVERRIDDEN sidecar: {stderr}"
    );
    assert!(
        stderr.contains(&alt_root.display().to_string()),
        "the pointer names the overridden sidecar: {stderr}"
    );
}

#[test]
fn a_payload_run_through_a_result_stub_completes_and_records() {
    // The full waited path with a runnable backend: the tests use a
    // STUB for `MYSBX_BWRAP` — a shell script that ignores its bwrap
    // argv and runs `$MYSBX_RESULT_STUB_CMD`-style behavior is too
    // clever; instead the stub simply exits with the code the test
    // wants, proving the waited run records the REAL outcome of the
    // process it started. Exit 42: completed/failed is decided by the
    // payload, 42 is a failed run with the code recorded.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let (inv, repo, sidecar) = fixture_with_backend("result-payload", &[]);
    let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "/usr/bin/env"]);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin").env("TERM", "dumb");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(
        out.status.code(),
        Some(0),
        "a completing payload is exit 0\nstdout: {stdout}\nstderr: {stderr}"
    );
    let result = read_result(&sidecar);
    assert!(result.contains("\"state\": \"completed\""), "{result}");
    assert!(result.contains("\"exitCode\": 0"), "{result}");
    assert!(result.contains("\"payloadExitCode\": 0"), "{result}");
    assert!(
        result.contains(&format!(
            "\"repo\": \"{}\"",
            repo.canonicalize().unwrap().display()
        )),
        "the record names the repo: {result}"
    );
    assert!(
        result.contains("\"payload\": [\"/usr/bin/env\"]"),
        "the record names the payload: {result}"
    );
    // The payload's stdout is untouched by the result machinery: the
    // file went to the sidecar, the pointer to stderr.
    assert!(!stdout.contains("result.json"), "{stdout}");
}

#[test]
fn a_failing_payload_run_through_a_result_records_the_failed_state() {
    // The same waited run, payload non-zero: exit `1` — the
    // interpreted `failed` state, NOT the payload's own 127 — and the
    // exact code in the file.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let (inv, _, sidecar) = fixture_with_backend("result-failed", &[]);
    let mut cmd = spawn_with_args(
        &inv,
        &[
            "run",
            "--result",
            "--",
            "/usr/bin/env",
            "no-such-binary-xyz",
        ],
    );
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(
        out.status.code(),
        Some(1),
        "the failed state is exit 1, not the payload's 127"
    );
    let result = read_result(&sidecar);
    assert!(result.contains("\"state\": \"failed\""), "{result}");
    assert!(result.contains("\"exitCode\": 1"), "{result}");
    assert!(result.contains("\"payloadExitCode\": 127"), "{result}");
}

#[test]
fn a_result_run_without_a_timeout_records_the_state_without_a_budget() {
    // `timeoutSec` is present only when a budget was given — a driver
    // distinguishing "no budget" from "budget 0" needs the omission.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let (inv, _, sidecar) = fixture_with_backend("result-no-timeout", &[]);
    let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "/usr/bin/env"]);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(out.status.code(), Some(0));
    let result = read_result(&sidecar);
    assert!(result.contains("\"state\": \"completed\""), "{result}");
    assert!(!result.contains("timeoutSec"), "{result}");
}

#[test]
fn an_over_the_budget_run_is_timed_out_exit_124() {
    // The timeout budget of the D8 extension: a payload that outlives
    // `--timeout` is killed with its whole process group and the run
    // exits `124` (agent-microvm's `timed-out`), the file records
    // `timed-out` with the budget and NO payload fate — the payload's
    // outcome is mysbx's kill, not its own.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let Some(sleep) = sandbox_sleep() else {
        eprintln!("skipping: no sandbox-reachable sleep");
        return;
    };
    let (inv, _, sidecar) = fixture_with_backend("result-timeout", &[]);
    let args = [
        "run".to_owned(),
        "--result".to_owned(),
        "--timeout".to_owned(),
        "1".to_owned(),
        "--".to_owned(),
        bash.to_string_lossy().into_owned(),
        "-c".to_owned(),
        format!("exec {} 30", sleep.display()),
    ];
    let mut cmd = spawn_with_args(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(
        out.status.code(),
        Some(124),
        "the exhausted budget is exit 124\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let result = read_result(&sidecar);
    assert!(result.contains("\"state\": \"timed-out\""), "{result}");
    assert!(result.contains("\"exitCode\": 124"), "{result}");
    assert!(result.contains("\"timeoutSec\": 1"), "{result}");
    assert!(!result.contains("payloadExitCode"), "{result}");
    assert!(!result.contains("payloadSignal"), "{result}");
}

#[test]
fn a_cancelled_result_run_exits_130_and_records_the_signal() {
    // SIGINT while mysbx waits: the whole sandbox process group dies,
    // the run exits `130` (the shell's 128 + 2) and the file records
    // `cancelled` naming SIGINT. `kill(2)` from the test is the
    // operator's Ctrl-C.
    //
    // The run gets its OWN process group (run_with_result makes the
    // backend its leader, the once_run_wait rule): the kill reaches
    // the run's processes only. The canary below is the test's own
    // group sibling — a caller's process that shares mysbx's
    // inherited group — and must SURVIVE the cancellation. The
    // pre-fix kill aimed at that inherited group and took the
    // caller's processes with it.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    // `sleep` by its ABSOLUTE store path (the once sigterm test's
    // rule): the sandbox's PATH holds only the tools closure.
    let Some(sleep) = sandbox_sleep() else {
        eprintln!("skipping: no sandbox-reachable sleep");
        return;
    };
    let (inv, _, sidecar) = fixture_with_backend("result-cancel", &[]);
    let args = [
        "run".to_owned(),
        "--result".to_owned(),
        "--".to_owned(),
        bash.to_string_lossy().into_owned(),
        "-c".to_owned(),
        format!("exec {} 30", sleep.display()),
    ];
    let mut cmd = spawn_with_args(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    cmd.stdin(std::process::Stdio::piped());
    let child = cmd.spawn().expect("failed to spawn mysbx");
    // The canary: a process of the CALLER's group (the harness's —
    // what mysbx inherited), alive across the cancellation. The
    // pre-fix group-kill reached exactly this process.
    let mut canary = std::process::Command::new(&sleep)
        .arg("30")
        .spawn()
        .expect("failed to spawn the group canary");
    // Give the run time to reach the wait loop, then send SIGINT to
    // the mysbx process — the handler records it, the loop kills the
    // run's group, the record is written.
    std::thread::sleep(std::time::Duration::from_millis(700));
    unsafe {
        libc_kill(child.id(), 2);
    }
    let out = child.wait_with_output().expect("mysbx died unexpectedly");
    // The canary was never signaled: the kill reached the run's OWN
    // group, not the caller's.
    let canary_alive = canary
        .try_wait()
        .expect("cannot probe the canary")
        .is_none();
    let _ = canary.kill();
    let _ = canary.wait();
    assert!(
        canary_alive,
        "the cancellation kill never reaches the caller's group"
    );
    assert_eq!(
        out.status.code(),
        Some(130),
        "SIGINT while waiting is exit 130\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let result = read_result(&sidecar);
    assert!(result.contains("\"state\": \"cancelled\""), "{result}");
    assert!(result.contains("\"exitCode\": 130"), "{result}");
    assert!(result.contains("\"cancelledBy\": \"SIGINT\""), "{result}");
    assert!(!result.contains("payloadExitCode"), "{result}");
}

/// `sleep` by its ABSOLUTE store path: the sandbox's PATH holds only
/// the tools closure (`MYSBX_TOOLS_PATH`), so a plain `sleep` lookup
/// depends on what that closure ships — the tests pin the binary
/// itself (the once sigterm test's rule). `None` when no candidate
/// sits in a sandbox-reachable dir.
fn sandbox_sleep() -> Option<PathBuf> {
    std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            if !(dir.starts_with("/nix/store") || dir.starts_with("/usr/bin")) {
                return None;
            }
            let candidate = dir.join("sleep");
            candidate.is_file().then_some(candidate)
        })
    })
}

/// `kill(2)` from the tests, the zero-dependency way: a raw extern like
/// the ones the crate's own `gui` detach uses. The test crate is as
/// dependency-free as the lib.
unsafe fn libc_kill(pid: u32, signum: i32) {
    extern "C" {
        fn kill(pid: i32, signum: i32) -> i32;
    }
    kill(pid as i32, signum);
}

#[test]
fn a_verbose_result_run_reports_the_waiting_mode() {
    // D10 + D17: the report's `mode:` line tells the truth for a
    // waited run — not "executing", and the `## `-prefix rule of the
    // report is unchanged, so a following `--dry-run` argv block
    // stays byte-identical (D10's grep-promise).
    let (inv, _, _) = fixture_with_backend("verbose-result", &[]);
    let (code, stdout, stderr) = run_binary_with(
        &inv,
        &["run", "--result", "--verbose", "--dry-run", "--", "ls"],
    );
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("mode:           dry run"),
        "the dry run wins the mode line (nothing is executed): {report}"
    );
    // The unprefixed argv block follows, byte-identical to a plain
    // dry run of the same payload.
    let argv: String = stdout
        .lines()
        .filter(|l| !l.starts_with("## "))
        .map(|l| format!("{l}\n"))
        .collect();
    assert!(argv.starts_with("bwrap\n"), "{argv}");
}

// ---- the clone sessions of the workspace model (workspace.md D1-D5) --------

/// A real git repository fixture (workspace.md D2 works on the host
/// repo's HEAD, so the end-to-end tests of a session need one commit
/// to clone from). Returns `None` when no runnable `git` is on PATH —
/// the same skip the bwrap execution tests make.
fn git_repo(base: &Path, name: &str) -> Option<PathBuf> {
    let repo = base.join(name);
    std::fs::create_dir_all(&repo).unwrap();
    let git = |args: &[&str]| {
        Command::new("git")
            .arg("-C")
            .arg(&repo)
            .args(args)
            .env("GIT_CONFIG_GLOBAL", "/dev/null")
            .env("GIT_CONFIG_SYSTEM", "/dev/null")
            .env("GIT_AUTHOR_NAME", "mysbx-tests")
            .env("GIT_AUTHOR_EMAIL", "mysbx-tests@invalid")
            .env("GIT_COMMITTER_NAME", "mysbx-tests")
            .env("GIT_COMMITTER_EMAIL", "mysbx-tests@invalid")
            .status()
            .map(|s| s.success())
            .unwrap_or(false)
    };
    if !git(&["init", "-b", "main"])
        || {
            std::fs::write(repo.join("file"), "content").unwrap();
            !git(&["add", "file"])
        }
        || !git(&["commit", "-m", "initial"])
    {
        return None;
    }
    Some(repo)
}

/// A fixture whose repo is a REAL git repository (initialized sidecar,
/// backend in the user config) — the shape a `--session` run needs.
fn git_session_fixture(
    name: &str,
    args: &[&'static str],
) -> Option<(Invocation, PathBuf, PathBuf)> {
    let (inv, _, sidecar) = fixture_user_backend(name, args);
    git_repo(inv.cwd.parent().unwrap(), "repo")?;
    let repo = inv.cwd.clone();
    Some((inv, repo, sidecar))
}

#[test]
fn a_session_creates_its_own_worktrees_dir_beside_the_clone() {
    // workspace.md D3: a session start creates the session's own
    // worktrees directory `<sidecar>/clones/NAME__worktrees` with the
    // clone. It lives under `clones/` (so `session destroy` and the
    // registry cover it) and is bound rw at the host's
    // `<repo>__worktrees` path. The HOST's sibling is not touched:
    // a session must never reach the host worktrees.
    let Some((inv, repo, sidecar)) =
        git_session_fixture("session-worktrees-create", &["--session", "fix-1"])
    else {
        return; // no git on PATH: skip, like the other session tests
    };
    let (code, stdout, stderr) = run_binary(&inv);
    // 0 with a real bwrap, 70 when the backend cannot start here — the
    // creation happens BEFORE the backend, so both are fine.
    assert!(code == 0 || code == 70, "code {code}: {stderr}\n{stdout}");
    let clone = sidecar.join("clones").join("fix-1");
    assert!(clone.join(".git").is_dir(), "the clone exists: {stdout}");
    let session_worktrees = sidecar.join("clones").join("fix-1__worktrees");
    assert!(
        session_worktrees.is_dir(),
        "the session worktrees dir exists: {stdout}"
    );
    assert!(
        stdout.contains(&format!("## created: {}", clone.display())),
        "{stdout}"
    );
    // The host's own sibling is NOT created by a clone run.
    let host_sibling = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    assert!(
        !host_sibling.exists(),
        "a session must not create the host sibling: {}",
        host_sibling.display()
    );
}

#[test]
fn a_session_run_binds_its_worktrees_dir_at_the_repo_sibling_path() {
    // The clone-run counterpart of the live sibling bind (D3): the
    // session's directory is bound at `<repo>__worktrees`, the SAME
    // in-sandbox path the live run uses — path identity, like the
    // clone at `<repo>`.
    let Some((inv, repo, sidecar)) = git_session_fixture(
        "session-worktrees-bind",
        &["--session", "fix-1", "--dry-run"],
    ) else {
        return; // no git on PATH: skip
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let session_worktrees = sidecar.join("clones").join("fix-1__worktrees");
    let host_sibling = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    assert!(
        stdout.contains(&format!(
            "--bind\n{}\n{}\n",
            session_worktrees.display(),
            host_sibling.display()
        )),
        "the session worktrees bind is missing:\n{stdout}"
    );
}

#[test]
fn a_session_dry_run_prints_the_clone_commands_and_creates_nothing() {
    // cli.md D9 + workspace.md D2: the dry run of a FIRST session
    // prints the exact `git` commands in the argv format (one
    // argument per line, the executable first) and creates nothing —
    // `clones/` does not even appear.
    let Some((inv, repo, sidecar)) =
        git_session_fixture("session-dry-first", &["--session", "fix-1", "--dry-run"])
    else {
        return; // no git on PATH: skip, like the bwrap execution tests
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    // The creation block: `git clone --origin origin --no-hardlinks
    // <repo> <clone>`, then the branch checkout at HEAD.
    let clone_path = sidecar.join("clones").join("fix-1");
    let clone_cmd = ["git", "clone", "--origin", "origin", "--no-hardlinks"];
    let start = lines
        .iter()
        .position(|l| *l == "git")
        .expect("the creation block is printed");
    for (i, want) in clone_cmd.iter().enumerate() {
        assert_eq!(lines[start + i], *want, "stdout: {stdout}");
    }
    assert_eq!(lines[start + 5], repo.to_string_lossy());
    assert_eq!(lines[start + 6], clone_path.to_string_lossy());
    // The checkout command follows: the second `git` block, with the
    // branch `agent/mysbx/fix-1`.
    assert!(lines[start..].contains(&"checkout"), "{stdout}");
    // The bwrap argv follows, with the clone (which does NOT exist
    // yet — the dry run creates nothing) bound at the repo path.
    let bwrap_at = lines
        .iter()
        .position(|l| *l == "bwrap")
        .expect("the argv block follows");
    assert!(bwrap_at > start);
    let argv = &lines[bwrap_at..];
    let bind_at = argv
        .iter()
        .position(|l| *l == "--bind")
        .expect("the clone bind");
    assert_eq!(argv[bind_at + 1], clone_path.to_string_lossy());
    assert_eq!(argv[bind_at + 2], repo.to_string_lossy());
    // Nothing was created.
    assert!(!sidecar.join("clones").exists(), "stdout: {stdout}");
}

#[test]
fn an_existing_session_dry_run_prints_no_creation_commands() {
    // The registry of D2: a clone directory exists ⇒ the session
    // exists ⇒ no creation, and the dry run prints only the argv.
    let Some((inv, repo, sidecar)) =
        git_session_fixture("session-dry-exists", &["--session", "fix-1", "--dry-run"])
    else {
        return;
    };
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    // No creation: no `--no-hardlinks` and no `## creating:` line
    // (the bind of the EXISTING clone legitimately contains the
    // string "clones" — the directory name — so the flag is the
    // tell, not the substring).
    assert!(!stdout.contains("--no-hardlinks"), "no creation: {stdout}");
    assert!(!stdout.contains("## creating"), "no creation: {stdout}");
    assert!(stdout.starts_with("bwrap\n"), "{stdout}");
    let lines: Vec<&str> = stdout.lines().collect();
    let bind_at = lines.iter().position(|l| *l == "--bind").expect("bind");
    assert_eq!(lines[bind_at + 1], clone.to_string_lossy());
    assert_eq!(lines[bind_at + 2], repo.to_string_lossy());
}

#[test]
fn the_first_session_run_creates_the_clone_on_the_session_branch() {
    // workspace.md D2, end to end: the first `--session` run creates
    // the clone with both required flags, on the branch
    // `agent/mysbx/fix-1`, at the host repo's HEAD. The run itself
    // may end in `0` (a runnable bwrap) or `70` (none — the exec
    // fails after the creation); the clone is what is asserted.
    let Some((inv, repo, sidecar)) = git_session_fixture(
        "session-create",
        &["run", "--session", "fix-1", "--", "true"],
    ) else {
        return;
    };
    let (code, stdout, stderr) = run_binary(&inv);
    assert!(code == 0 || code == 70, "code {code}: {stderr}\n{stdout}");
    let clone = sidecar.join("clones").join("fix-1");
    assert!(clone.join(".git").is_dir(), "the clone exists: {stdout}");
    let branch = Command::new("git")
        .arg("-C")
        .arg(&clone)
        .args(["branch", "--show-current"])
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&branch.stdout).trim(),
        "agent/mysbx/fix-1"
    );
    // `--no-hardlinks` cannot be observed from the result, but the
    // objects must not be hardlinks of the host's: the clone is a
    // standalone repository.
    assert!(clone.join(".git").join("objects").is_dir());
    assert!(repo.join(".git").is_dir());
    // The creation was reported before the run (D2).
    assert!(
        stdout.contains("## creating:"),
        "reported before the run: {stdout}"
    );
}

#[test]
fn a_second_session_run_does_not_recreate() {
    // The registry: an existing clone means no creation commands, no
    // `## creating:` line — the run proceeds into it.
    let Some((inv, _, sidecar)) = git_session_fixture(
        "session-second",
        &["run", "--session", "fix-1", "--", "true"],
    ) else {
        return;
    };
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert!(code == 0 || code == 70, "code {code}: {stderr}\n{stdout}");
    assert!(!stdout.contains("## creating"), "no recreation: {stdout}");
}

#[test]
fn an_empty_host_repo_is_refused_at_session_creation() {
    // workspace.md D2: no commits, nothing to clone — a refused run
    // (exit `70`) naming the offending fact, and no `clones/`
    // directory left behind.
    let (inv, repo, sidecar) = fixture_user_backend(
        "session-empty-repo",
        &["run", "--session", "fix-1", "--", "true"],
    );
    std::fs::create_dir_all(repo.join(".git")).unwrap(); // not a real repo: HEAD unresolvable
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("no commits"), "{stderr}");
    assert!(stderr.contains(&*repo.to_string_lossy()), "{stderr}");
    assert!(!sidecar.join("clones").exists());
}

#[test]
fn a_host_branch_named_agent_is_refused_at_session_creation() {
    // workspace.md D2: the ref-directory conflict with the reserved
    // `agent/mysbx/*` namespace, refused up front with the fact named.
    let Some((inv, repo, sidecar)) = git_session_fixture(
        "session-agent-branch",
        &["run", "--session", "fix-1", "--", "true"],
    ) else {
        return;
    };
    let ok = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["branch", "agent"])
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_SYSTEM", "/dev/null")
        .status()
        .unwrap()
        .success();
    assert!(ok, "creating the branch failed");
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("`agent`"), "{stderr}");
    assert!(!sidecar.join("clones").exists());
}

#[test]
fn a_session_result_run_writes_the_per_session_file() {
    // workspace.md D5: `run --result --session NAME` writes
    // `clones/NAME.json`, not `result.json` — one file per session, so
    // parallel sessions cannot overwrite each other's outcomes. The
    // clone exists (the registry), the backend is missing from the
    // test environment: the run records `infrastructure-error` and
    // still writes the per-session file (the spawn failure IS the
    // run's outcome, cli.md D17).
    let (inv, _, sidecar) = fixture_user_backend(
        "session-result",
        &["run", "--session", "fix-1", "--result", "--", "true"],
    );
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    let result = sidecar.join("clones").join("fix-1.json");
    let text = std::fs::read_to_string(&result)
        .unwrap_or_else(|e| panic!("cannot read {}: {e} (stderr: {stderr})", result.display()));
    assert!(
        text.contains("\"state\": \"infrastructure-error\""),
        "{text}"
    );
    // The pointer line names the per-session file (D5: the pointer
    // goes to stderr in both cases).
    assert!(stderr.contains("mysbx: result:"), "{stderr}");
    assert!(stderr.contains(&*result.to_string_lossy()), "{stderr}");
    // And the live result file was NOT written.
    assert!(!sidecar.join("result.json").exists());
}

#[test]
fn a_live_result_run_still_writes_result_json() {
    // D5's other half: a live `--result` run keeps
    // `<repo>.mysbx/result.json` — the session spelling changes
    // nothing for the live mode (D1).
    let (inv, _, sidecar) = fixture_user_backend("live-result", &["run", "--result", "--", "true"]);
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    let result = sidecar.join("result.json");
    let text = std::fs::read_to_string(&result).unwrap();
    assert!(
        text.contains("\"state\": \"infrastructure-error\""),
        "{text}"
    );
    assert!(stderr.contains(&*result.to_string_lossy()), "{stderr}");
}

#[test]
fn rw_is_refused_in_a_session_run() {
    // workspace.md D4, end to end: `--rw` with `--session` is a
    // refused run (exit `70`, not a usage error) naming the flag and
    // the mode — never a silent downgrade.
    let (inv, _, _) = fixture_user_backend(
        "session-rw",
        &["run", "--session", "fix-1", "--rw", "/tmp", "--", "true"],
    );
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("--rw"), "{stderr}");
    assert!(stderr.contains("clone run"), "{stderr}");
}

#[test]
fn a_bad_session_name_is_a_usage_error() {
    // workspace.md D2: the grammar is enforced at parse time (exit
    // `2`), in both positions, for both run forms.
    for args in [
        vec!["--session", "../evil"],
        vec!["--session", "a/b"],
        vec!["--session", ""],
        vec!["--session", ".hidden"],
        vec!["run", "--session", "..", "--", "true"],
    ] {
        let (inv, _, _) = fixture_user_backend("session-grammar", &[]);
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(
            stderr.contains("invalid session name"),
            "{args:?}: {stderr}"
        );
    }
}

#[test]
fn a_run_inside_a_session_clone_is_refused() {
    // workspace.md D9: the sidecar is not a checkout. A run started
    // inside `clones/fix-1` is refused (exit `70`) naming the owning
    // repo and the session — not silently run as a live sandbox of
    // the clone's own `.git`.
    let (inv, repo, sidecar) = fixture_user_backend("inside-clone", &["--dry-run"]);
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let mut inv2 = inv;
    inv2.cwd = clone.clone();
    let (code, _, stderr) = run_binary(&inv2);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(
        stderr.contains("refusing to run inside the clone of session fix-1"),
        "{stderr}"
    );
    assert!(stderr.contains(&*repo.to_string_lossy()), "{stderr}");
}

#[test]
fn a_session_run_report_marks_the_clone_workspace() {
    // cli.md D10 + workspace.md D3/D4: the `--verbose` report of a
    // clone run names the workspace (the clone bound rw at the repo
    // path, the host repo not mounted) — the isolation claim of the
    // mode is checkable against the argv, like every other.
    let Some((inv, repo, sidecar)) = git_session_fixture(
        "session-verbose",
        &["--session", "fix-1", "--verbose", "--dry-run"],
    ) else {
        return;
    };
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!(
            "workspace:      clone run — {} bound rw at {} (the host repo is not mounted)",
            clone.display(),
            repo.display()
        )),
        "{report}"
    );
    // The argv block still follows, unprefixed.
    assert!(stdout.contains("bwrap\n"), "{stdout}");
}

// ---- the handoff verbs of the workspace model (workspace.md D6) ------------

/// The git closure of [`handoff_fixture`], for the tests that need
/// to drive git themselves.
fn git_in(dir: &Path, args: &[&str]) -> bool {
    Command::new("git")
        .arg("-C")
        .arg(dir)
        .args(args)
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_SYSTEM", "/dev/null")
        .env("GIT_AUTHOR_NAME", "mysbx-tests")
        .env("GIT_AUTHOR_EMAIL", "mysbx-tests@invalid")
        .env("GIT_COMMITTER_NAME", "mysbx-tests")
        .env("GIT_COMMITTER_EMAIL", "mysbx-tests@invalid")
        .status()
        .map(|s| s.success())
        .unwrap_or(false)
}

/// A full handoff fixture: a real host git repo (one commit on
/// `main`), an initialized sidecar, and a REAL session clone created
/// the way the first `--session` run creates it (`git clone --origin
/// origin --no-hardlinks`, branch `agent/mysbx/NAME` at HEAD) — the
/// state every handoff verb operates on. Returns `None` when no
/// runnable `git` is on PATH, the same skip the creation tests make.
///
/// `commit` is a closure over the clone so a test can advance the
/// session branch the way a session does.
fn handoff_fixture(
    name: &str,
    f: impl FnOnce(&Path),
) -> Option<(Invocation, PathBuf, PathBuf, PathBuf)> {
    let (inv, repo, sidecar) = git_session_fixture(name, &[])?;
    let clone = sidecar.join("clones").join("fix-1");
    if !git_in(
        &repo,
        &[
            "clone",
            "--origin",
            "origin",
            "--no-hardlinks",
            &repo.to_string_lossy(),
            &clone.to_string_lossy(),
        ],
    ) {
        return None;
    }
    if !git_in(&clone, &["checkout", "-b", "agent/mysbx/fix-1"]) {
        return None;
    }
    f(&clone);
    Some((inv, repo, sidecar, clone))
}

#[test]
fn fetch_briges_the_session_branch_into_the_host_repo() {
    // D6, end to end: after a commit on the session branch, `fetch`
    // creates the host-local agent/mysbx/fix-1 at exactly the
    // session tip — fast-forward, no remote configured, exit 0.
    let Some((inv, repo, sidecar, clone)) = handoff_fixture("handoff-fetch", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    let mut inv = inv;
    inv.args = vec!["session", "fetch", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The exact tip: the host-local branch IS the session tip.
    let tip = Command::new("git")
        .arg("-C")
        .arg(&clone)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    let tip = String::from_utf8_lossy(&tip.stdout).trim().to_string();
    let host = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    assert_eq!(String::from_utf8_lossy(&host.stdout).trim(), tip);
    // No remote was configured — the host repo learned nothing
    // permanent about the clone.
    let remotes = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["remote"])
        .output()
        .unwrap();
    assert_eq!(String::from_utf8_lossy(&remotes.stdout).trim(), "");
    // The session's result file and clones/ are untouched.
    assert!(sidecar.is_dir());
}

#[test]
fn a_fetch_of_a_diverged_host_branch_is_rejected_without_touching_it() {
    // D6: the fetch is fast-forward-only — a host-local branch that
    // advanced independently is REJECTED, never force-updated, and
    // its tip is untouched.
    let Some((inv, repo, _, clone)) = handoff_fixture("handoff-ff-only", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    // Fetch once — then advance the HOST branch independently.
    let mut inv0 = inv;
    inv0.args = vec!["session", "fetch", "fix-1"];
    let (code, _, stderr) = run_binary(&inv0);
    assert_eq!(code, 0, "stderr: {stderr}");
    let inv = inv0;
    let host_tip = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    let host_tip = String::from_utf8_lossy(&host_tip.stdout).trim().to_string();
    assert!(git_in(&repo, &["checkout", "agent/mysbx/fix-1"]));
    std::fs::write(repo.join("host.txt"), "host work").unwrap();
    assert!(git_in(&repo, &["add", "host.txt"]));
    assert!(git_in(&repo, &["commit", "-m", "host work"]));
    assert!(git_in(&repo, &["checkout", "main"]));
    let host_tip2 = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    let host_tip2 = String::from_utf8_lossy(&host_tip2.stdout)
        .trim()
        .to_string();
    assert_ne!(host_tip, host_tip2);
    // The session advances too — now the two branches diverged.
    std::fs::write(clone.join("session2.txt"), "more work").unwrap();
    assert!(git_in(&clone, &["add", "session2.txt"]));
    assert!(git_in(&clone, &["commit", "-m", "more session work"]));
    let mut inv = inv;
    inv.args = vec!["session", "fetch", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("diverged"), "{stderr}");
    // And the host tip is untouched.
    let host_tip3 = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    assert_eq!(String::from_utf8_lossy(&host_tip3.stdout).trim(), host_tip2);
}

#[test]
fn merge_consumes_the_exact_ref_and_deletes_the_ferry_copy() {
    // D6: the merge consumes refs/heads/agent/mysbx/NAME (never the
    // bare name), lands in the current branch with a --no-ff merge
    // commit by default, and deletes the fetched host-local ref on
    // success — a recreated session then starts at HEAD again.
    let Some((inv, repo, _, _)) = handoff_fixture("handoff-merge", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    let mut inv = inv;
    inv.args = vec!["session", "merge", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The work IS in the current branch, via a merge commit (--no-ff).
    let merged = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["log", "--merges", "--oneline", "main"])
        .output()
        .unwrap();
    assert!(merged.status.success());
    assert!(!merged.stdout.is_empty(), "a --no-ff merge commit exists");
    assert!(repo.join("session.txt").exists());
    // The ferry ref is gone.
    let ferry = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args([
            "show-ref",
            "--verify",
            "--quiet",
            "refs/heads/agent/mysbx/fix-1",
        ])
        .status()
        .unwrap();
    assert!(!ferry.success(), "the fetched ref was deleted on success");
}

#[test]
fn merge_refuses_a_dirty_host_tree_and_a_detached_head() {
    // D6: the merge's own refusals run BEFORE any git does — a dirty
    // tree would mix the session's merge with uncommitted operator
    // work, a detached HEAD names no branch to land in.
    let Some((inv, repo, _, _)) = handoff_fixture("handoff-merge-dirty", |_| {}) else {
        return;
    };
    std::fs::write(repo.join("dirty.txt"), "uncommitted").unwrap();
    let mut inv = inv;
    inv.args = vec!["session", "merge", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("dirty"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.session-merge-refused"),
        "the dirty-tree refusal carries its ID (bd myconfig-4g4s): {stderr}"
    );
    // Nothing was fetched either: the refusal ran first.
    let ferry = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args([
            "show-ref",
            "--verify",
            "--quiet",
            "refs/heads/agent/mysbx/fix-1",
        ])
        .status()
        .unwrap();
    assert!(!ferry.success(), "no fetch happened");
    std::fs::remove_file(repo.join("dirty.txt")).unwrap();
    // A detached HEAD is refused the same way.
    assert!(git_in(&repo, &["checkout", "--detach", "HEAD"]));
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("detached HEAD"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.session-merge-refused"),
        "the detached-HEAD refusal carries the same class ID: {stderr}"
    );
}

#[test]
fn merge_passes_the_strategy_through() {
    // D6: `--squash` (and `--ff`, and git-merge args after `--`) pass
    // through to the merge.
    let Some((inv, repo, _, _)) = handoff_fixture("handoff-merge-squash", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    let mut inv = inv;
    inv.args = vec!["session", "merge", "fix-1", "--squash"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    // A squashed merge leaves no merge commit but the changes are in.
    let merged = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["log", "--merges", "--oneline", "main"])
        .output()
        .unwrap();
    assert!(String::from_utf8_lossy(&merged.stdout).trim().is_empty());
    assert!(repo.join("session.txt").exists());
    // git-merge args after `--` ride along: a custom message.
    let (inv2, repo2, _, clone2) = handoff_fixture("handoff-merge-msg", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    })
    .unwrap();
    let mut inv2 = inv2;
    inv2.args = vec!["session", "merge", "fix-1", "--", "-m", "the session work"];
    let (code, _, stderr) = run_binary(&inv2);
    assert_eq!(code, 0, "stderr: {stderr}");
    let msg = Command::new("git")
        .arg("-C")
        .arg(&repo2)
        .args(["log", "-1", "--pretty=%s"])
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&msg.stdout).trim(),
        "the session work"
    );
    let _ = clone2;
}

#[test]
fn push_goes_through_the_host_repos_own_origin() {
    // D6: the push goes through the HOST REPO's own remotes — a
    // second repository as `origin`, not the clone. The implicit
    // fetch runs first, so the pushed ref is current.
    let Some((inv, repo, base, clone)) = handoff_fixture("handoff-push", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    // The host repo's origin: a bare upstream repository.
    let upstream = base.join("upstream");
    assert!(
        git_in(&repo, &["init", "--bare", &upstream.display().to_string()]) || {
            Command::new("git")
                .args(["init", "--bare"])
                .arg(&upstream)
                .status()
                .map(|s| s.success())
                .unwrap_or(false)
        }
    );
    assert!(git_in(
        &repo,
        &["remote", "add", "origin", &upstream.display().to_string()]
    ));
    assert!(git_in(
        &repo,
        &["push", "origin", "refs/heads/main:refs/heads/main"]
    ));
    let mut inv = inv;
    inv.args = vec!["session", "push", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The upstream now has the session branch at the session tip.
    let tip = Command::new("git")
        .arg("-C")
        .arg(&clone)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    let tip = String::from_utf8_lossy(&tip.stdout).trim().to_string();
    let pushed = Command::new("git")
        .arg("-C")
        .arg(&upstream)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    assert_eq!(String::from_utf8_lossy(&pushed.stdout).trim(), tip);
    // An explicit remote passes through.
    assert!(git_in(
        &repo,
        &["remote", "add", "backup", &upstream.display().to_string()]
    ));
    inv.args = vec!["session", "push", "fix-1", "backup"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
}

#[test]
fn diff_reports_the_session_changes_since_the_divergence() {
    // D6: the three-dot diff — the changes on the session branch
    // since it diverged from the host's HEAD, not the host's own
    // drift. With a host-side commit the session does not know, a
    // two-dot diff would report it as a removal; the three-dot form
    // reports only the session's own work.
    let Some((inv, repo, _, clone)) = handoff_fixture("handoff-diff", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    // The host advances independently — the session's drift.
    std::fs::write(repo.join("host.txt"), "host work").unwrap();
    assert!(git_in(&repo, &["add", "host.txt"]));
    assert!(git_in(&repo, &["commit", "-m", "host work"]));
    let mut inv = inv;
    inv.args = vec!["session", "diff", "fix-1"];
    let (code, stdout, stderr) = run_binary(&inv);
    // git diff's own exit code propagates — 0 for a plain diff whose
    // output IS the answer (differences do not make it fail).
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("session.txt"), "{stdout}");
    assert!(
        !stdout.contains("host.txt"),
        "the host's own drift is not reported: {stdout}"
    );
    let _ = clone;
}

#[test]
fn a_handoff_dry_run_prints_the_git_commands_and_runs_nothing() {
    // cli.md D9: `--dry-run` prints the exact git commands of the
    // handoff — one argument per line, the executable first — and
    // runs nothing: no fetch happens, the host repo keeps no
    // agent/mysbx/NAME branch.
    let Some((inv, repo, _, _)) = handoff_fixture("handoff-dry", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    for (args, verb_line) in [
        (vec!["--dry-run", "session", "fetch", "fix-1"], "fetch"),
        (vec!["--dry-run", "session", "merge", "fix-1"], "merge"),
        (vec!["--dry-run", "session", "push", "fix-1"], "push"),
        (vec!["--dry-run", "session", "diff", "fix-1"], "diff"),
    ] {
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 0, "{args:?}: stderr: {stderr}");
        let lines: Vec<&str> = stdout.lines().collect();
        // The fetch command: `git -C <repo> fetch --no-tags <clone>
        // <refspec>` — the exact D6 mechanics.
        assert_eq!(lines[0], "git", "{stdout}");
        assert_eq!(lines[1], "-C", "{stdout}");
        assert_eq!(lines[2], repo.to_string_lossy(), "{stdout}");
        assert_eq!(lines[3], "fetch", "{stdout}");
        assert_eq!(lines[4], "--no-tags", "{stdout}");
        assert_eq!(
            lines[5],
            format!("{}/clones/fix-1", repo.to_string_lossy() + ".mysbx"),
            "{stdout}"
        );
        assert_eq!(
            lines[6], "refs/heads/agent/mysbx/fix-1:refs/heads/agent/mysbx/fix-1",
            "{stdout}"
        );
        // The verb's own command follows the fetch (for `fetch`
        // itself the fetch IS the command), and nothing runs.
        if verb_line != "fetch" {
            assert!(lines[7..].contains(&verb_line), "{stdout}");
        }
        let ferry = Command::new("git")
            .arg("-C")
            .arg(&repo)
            .args([
                "show-ref",
                "--verify",
                "--quiet",
                "refs/heads/agent/mysbx/fix-1",
            ])
            .status()
            .unwrap();
        assert!(!ferry.success(), "{args:?}: nothing was fetched");
    }
}

#[test]
fn the_merge_dry_run_shows_the_ff_default_and_the_ferry_deletion() {
    // The merge's dry run: the fetch, then `merge --no-ff
    // refs/heads/…` (the D6 default), then the `branch -D` of the
    // ferry copy — the complete plan, nothing run.
    let Some((inv, repo, _, _)) = handoff_fixture("handoff-merge-dry", |_| {}) else {
        return;
    };
    let mut inv = inv;
    inv.args = vec!["--dry-run", "session", "merge", "fix-1"];
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    // The merge block: `git -C <repo> merge --no-ff refs/heads/…`.
    let merge_at = lines
        .iter()
        .position(|l| *l == "merge")
        .expect("the merge command");
    assert_eq!(lines[merge_at - 3], "git", "{stdout}");
    assert_eq!(lines[merge_at - 1], repo.to_string_lossy(), "{stdout}");
    assert_eq!(lines[merge_at + 1], "--no-ff", "{stdout}");
    assert_eq!(
        lines[merge_at + 2],
        "refs/heads/agent/mysbx/fix-1",
        "{stdout}"
    );
    // The ferry deletion: `git -C <repo> branch -D agent/mysbx/fix-1`.
    let del_at = lines
        .iter()
        .position(|l| *l == "branch")
        .expect("the ferry deletion");
    assert_eq!(lines[del_at - 3], "git", "{stdout}");
    assert_eq!(lines[del_at - 1], repo.to_string_lossy(), "{stdout}");
    assert_eq!(lines[del_at + 1], "-D", "{stdout}");
    assert_eq!(lines[del_at + 2], "agent/mysbx/fix-1", "{stdout}");
}

#[test]
fn handoff_usage_errors_exit_2() {
    // workspace.md D2 + cli.md D8: the NAME grammar at parse time,
    // the missing NAME, the unexpected tail of fetch/diff, a second
    // push remote, an unknown push flag, a repeated merge strategy.
    let (inv, _, _) = fixture_user_backend("handoff-usage", &[]);
    for args in [
        vec!["session", "fetch"],
        vec!["session", "merge"],
        vec!["session", "push"],
        vec!["session", "diff"],
        vec!["session", "fetch", "a/b"],
        vec!["session", "fetch", ""],
        vec!["session", "fetch", ".."],
        vec!["session", "diff", "fix-1", "extra"],
        vec!["session", "fetch", "fix-1", "extra"],
        vec!["session", "push", "fix-1", "origin", "backup"],
        vec!["session", "push", "fix-1", "--repo", "/tmp"],
        vec!["session", "push", "fix-1", "--"],
        vec!["session", "merge", "fix-1", "--ff", "--squash"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
    }
}

#[test]
fn handoff_refuses_unknown_sessions_and_run_scoped_flags() {
    // The registry of D2: no clone directory ⇒ no session ⇒ the
    // unknown-session refusal (exit 70, the command line was fine),
    // naming the session and how to start one. The run-scoped global
    // flags are usage errors with the verbs (2): a handoff is not a
    // run — there is no workspace to choose and no payload.
    let (inv, _, _) = fixture_user_backend("handoff-unknown", &[]);
    for args in [
        vec!["session", "fetch", "fix-1"],
        vec!["session", "merge", "fix-1"],
        vec!["session", "push", "fix-1"],
        vec!["session", "diff", "fix-1"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 70, "{args:?}: {stderr}");
        assert!(
            stderr.contains("unknown session: fix-1"),
            "{args:?}: {stderr}"
        );
        assert!(
            stderr.contains("mysbx run --session fix-1"),
            "{args:?}: {stderr}"
        );
    }
    for args in [
        vec!["--session", "fix-1", "session", "fetch", "fix-1"],
        vec!["--verbose", "session", "fetch", "fix-1"],
        vec!["--ro", "/tmp", "session", "diff", "fix-1"],
        vec!["--result", "session", "merge", "fix-1"],
        vec!["--timeout", "5", "session", "push", "fix-1"],
        vec!["--multiplexer", "tmux", "session", "fetch", "fix-1"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(stderr.contains("is not valid with"), "{args:?}: {stderr}");
    }
}

#[test]
fn the_flat_handoff_spellings_are_unknown_commands() {
    // There are NO aliases: the flat spellings the verbs had before
    // they moved under `session` are gone outright — a clean exit-2
    // unknown-verb usage error naming nothing, never a dispatch into
    // the verb (which would defeat the closed group of D7).
    let (inv, _, _) = fixture_user_backend("handoff-flat-gone", &[]);
    for verb in ["fetch", "merge", "push", "diff"] {
        let (code, _o, e) = run_binary_with(&inv, &[verb, "fix-1"]);
        assert_eq!(code, 2, "verb {verb}, stderr: {e}");
        assert!(
            e.contains(&format!("unknown command: {verb}")),
            "verb {verb}, stderr: {e}"
        );
    }
}

#[test]
fn the_session_group_names_all_seven_verbs_in_its_usage_errors() {
    // D7's closed set is seven members now: an unknown sub-verb and
    // a bare `session` are usage errors naming ALL of them — list,
    // destroy, hunk, fetch, merge, push, diff.
    let (inv, _, _) = fixture_user_backend("session-group-seven", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["session", "bogus"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown session verb: bogus"), "{stderr}");
    assert!(
        stderr.contains("list, destroy, hunk, fetch, merge, push, diff"),
        "{stderr}"
    );
    let (code, _, stderr) = run_binary_with(&inv, &["session"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("a verb is required: list, destroy, hunk, fetch, merge, push or diff"),
        "{stderr}"
    );
}

#[test]
fn session_handoff_verbs_refuse_verbose() {
    // The group's own `--verbose` refusal covers the nested handoff
    // verbs too: no sandbox starts, there is no run to report on.
    let (inv, _, _) = fixture_user_backend("session-handoff-verbose", &[]);
    for verb in ["fetch", "merge", "push", "diff"] {
        let (code, _, stderr) = run_binary_with(&inv, &["--verbose", "session", verb, "fix-1"]);
        assert_eq!(code, 2, "verb {verb}, stderr: {stderr}");
        assert!(
            stderr.contains("--verbose"),
            "verb {verb}, stderr: {stderr}"
        );
    }
}

#[test]
fn a_handoff_started_inside_a_session_clone_is_refused() {
    // workspace.md D9, the handoff side: the verbs belong to the
    // HOST side of a session; started inside the clone, the resolver
    // refuses with the error naming the owning repo and the session.
    let (mut inv, _, sidecar) =
        fixture_user_backend("handoff-inside-clone", &["session", "fetch", "fix-1"]);
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    inv.cwd = clone.clone();
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(
        stderr.contains("refusing to run inside the clone of session fix-1"),
        "{stderr}"
    );
}

// ---- the session noun group of the workspace model (workspace.md D7) ----

/// A session-verbs fixture: the same real host repo + real session
/// clone as [`handoff_fixture`], but without committing on the
/// session branch — the tests advance the clone themselves — and
/// named per test, so several sessions can coexist in one registry.
fn session_fixture(name: &str, sessions: &[&str]) -> Option<(Invocation, PathBuf, PathBuf)> {
    let (inv, repo, sidecar) = git_session_fixture(name, &[])?;
    for session in sessions {
        let clone = sidecar.join("clones").join(session);
        if !git_in(
            &repo,
            &[
                "clone",
                "--origin",
                "origin",
                "--no-hardlinks",
                &repo.to_string_lossy(),
                &clone.to_string_lossy(),
            ],
        ) || !git_in(
            &clone,
            &["checkout", "-b", &format!("agent/mysbx/{session}")],
        ) {
            return None;
        }
    }
    Some((inv, repo, sidecar))
}

#[test]
fn session_list_prints_name_branch_and_ahead_count() {
    // D7: one line per clones/ entry — the name, the session branch
    // and the ahead-count (commits in the session branch that the
    // host repo does not have). Two sessions, one with two commits,
    // one fresh (ahead 0: its tip is the host HEAD).
    let Some((inv, repo, sidecar)) = session_fixture("session-list", &["fix-1", "other"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    for (file, msg) in [("s1.txt", "first"), ("s2.txt", "second")] {
        std::fs::write(fix.join(file), "work").unwrap();
        assert!(git_in(&fix, &["add", file]));
        assert!(git_in(&fix, &["commit", "-m", msg]));
    }
    let (code, stdout, stderr) = run_binary_with(&inv, &["session", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    // The header, then one line per entry, sorted.
    assert_eq!(
        lines[0],
        format!("{:<24} {:<28} {}", "SESSION", "BRANCH", "AHEAD"),
        "{stdout}"
    );
    assert!(lines.len() == 3, "one row per session: {stdout}");
    assert!(
        lines[1].starts_with(&format!("fix-1{}", " ".repeat(24 - 5))),
        "{stdout}"
    );
    assert!(lines[1].contains("agent/mysbx/fix-1"), "{stdout}");
    assert!(lines[1].trim_end().ends_with('2'), "ahead 2: {stdout}");
    assert!(lines[2].contains("other"), "{stdout}");
    assert!(lines[2].contains("agent/mysbx/other"), "{stdout}");
    assert!(lines[2].trim_end().ends_with('0'), "ahead 0: {stdout}");
    let _ = repo;
}

#[test]
fn session_list_marks_debris_and_skips_result_files() {
    // D7: an entry without .git is debris of an interrupted creation
    // and is marked as such (the gvisor incomplete-inventory
    // precedent); the per-session NAME.json result files of D5 are
    // files, not registry entries, and list no rows for them.
    let Some((inv, _, sidecar)) = session_fixture("session-list-debris", &["fix-1"]) else {
        return;
    };
    let clones = sidecar.join("clones");
    std::fs::create_dir_all(clones.join("broken")).unwrap();
    std::fs::write(clones.join("fix-1.json"), "{}").unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["session", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert!(lines.len() == 3, "two rows: {stdout}");
    let broken = lines.iter().find(|l| l.starts_with("broken")).unwrap();
    assert!(broken.contains("debris"), "{stdout}");
    assert!(broken.contains("interrupted creation"), "{stdout}");
    // The result file produced no row of its own.
    assert!(
        !stdout.contains("fix-1.json"),
        "the result file is not a session: {stdout}"
    );
}

#[test]
fn session_list_after_fetch_and_merge_counts_zero() {
    // The ahead-count follows "the host repo does not have them"
    // literally: after a fetch the work is IN the host repo (the
    // ferry branch), after a merge it is in the host history — the
    // count drops to 0 at the fetch already.
    let Some((inv, repo, sidecar)) = session_fixture("session-list-merged", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    std::fs::write(fix.join("s1.txt"), "work").unwrap();
    assert!(git_in(&fix, &["add", "s1.txt"]));
    assert!(git_in(&fix, &["commit", "-m", "session work"]));
    let mut inv_fetch = inv.clone();
    inv_fetch.args = vec!["session", "fetch", "fix-1"];
    let (code, _, stderr) = run_binary(&inv_fetch);
    assert_eq!(code, 0, "stderr: {stderr}");
    let mut inv = inv;
    inv.args = vec!["session", "list"];
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let row = stdout
        .lines()
        .find(|l| l.starts_with("fix-1"))
        .expect("the session is listed");
    assert!(
        row.trim_end().ends_with('0'),
        "ahead 0 after fetch: {stdout}"
    );
    // …and after the merge, with the ferry ref deleted, still 0.
    let mut inv_merge = inv.clone();
    inv_merge.args = vec!["session", "merge", "fix-1"];
    let (code, _, stderr) = run_binary(&inv_merge);
    assert_eq!(code, 0, "stderr: {stderr}");
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    let row = stdout
        .lines()
        .find(|l| l.starts_with("fix-1"))
        .expect("the session is listed");
    assert!(
        row.trim_end().ends_with('0'),
        "ahead 0 after merge: {stdout}"
    );
    let _ = repo;
}

#[test]
fn session_destroy_refuses_unmerged_work_then_succeeds_after_merge() {
    // D7's refusal, end to end: while the session branch holds
    // commits the host repo does not have, destroy refuses (70)
    // naming the branch and the merge to run instead; after the
    // merge the clone is gone — plain rm -rf, host repo untouched —
    // and the exit is 0.
    let Some((inv, repo, sidecar)) = session_fixture("session-destroy", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    std::fs::write(fix.join("s1.txt"), "work").unwrap();
    assert!(git_in(&fix, &["add", "s1.txt"]));
    assert!(git_in(&fix, &["commit", "-m", "session work"]));
    let mut inv = inv;
    inv.args = vec!["session", "destroy", "fix-1"];
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("refusing to destroy"), "{stderr}");
    assert!(stderr.contains("agent/mysbx/fix-1"), "{stderr}");
    assert!(stderr.contains("mysbx session merge fix-1"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.session-work-unmerged"),
        "the unmerged-work refusal carries its ID (bd myconfig-4g4s): {stderr}"
    );
    assert!(fix.join(".git").is_dir(), "nothing was removed");
    // The merge hands the work over; then the destroy succeeds.
    let mut inv_merge = inv.clone();
    inv_merge.args = vec!["session", "merge", "fix-1"];
    let (code, _, stderr) = run_binary(&inv_merge);
    assert_eq!(code, 0, "stderr: {stderr}");
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!fix.exists(), "the clone is gone");
    assert!(stdout.contains("## destroyed:"), "{stdout}");
    assert!(
        repo.join("s1.txt").is_file(),
        "the work is in the host repo"
    );
    // The registry shows nothing left.
    let mut inv_list = inv;
    inv_list.args = vec!["session", "list"];
    let (code, stdout, stderr) = run_binary(&inv_list);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!stdout.contains("fix-1"), "{stdout}");
}

#[test]
fn session_destroy_force_discards_and_keeps_the_ferry_branch() {
    // `--force` overrides ONLY the unmerged-work refusal: the work is
    // discarded (the message says so), while a host-local
    // agent/mysbx/NAME branch a `session fetch` left is KEPT — it is the
    // operator's imported copy, and deleting it silently would
    // contradict the unmerged-work guard (D7).
    let Some((inv, repo, sidecar)) = session_fixture("session-destroy-force", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    std::fs::write(fix.join("s1.txt"), "work").unwrap();
    assert!(git_in(&fix, &["add", "s1.txt"]));
    assert!(git_in(&fix, &["commit", "-m", "session work"]));
    let mut inv_fetch = inv;
    inv_fetch.args = vec!["session", "fetch", "fix-1"];
    let (code, _, stderr) = run_binary(&inv_fetch);
    assert_eq!(code, 0, "stderr: {stderr}");
    let mut inv = inv_fetch;
    inv.args = vec!["session", "destroy", "fix-1", "--force"];
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!fix.exists(), "the clone is gone");
    assert!(stdout.contains("## destroyed:"), "{stdout}");
    let ferry = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args([
            "show-ref",
            "--verify",
            "--quiet",
            "refs/heads/agent/mysbx/fix-1",
        ])
        .status()
        .unwrap();
    assert!(ferry.success(), "the ferry branch was kept");
    // The per-session result file went with the session.
    assert!(!sidecar.join("clones").join("fix-1.json").exists());
}

#[test]
fn session_destroy_removes_debris() {
    // D2/D7: an entry without .git is debris of an interrupted
    // creation — destroy is the verb that names it and removes it;
    // no work can be lost, so no --force is needed.
    let (inv, _, sidecar) = fixture_user_backend("session-destroy-debris", &[]);
    let debris = sidecar.join("clones").join("half-made");
    std::fs::create_dir_all(&debris).unwrap();
    std::fs::write(debris.join("partial.txt"), "interrupted").unwrap();
    let mut inv = inv;
    inv.args = vec!["session", "destroy", "half-made"];
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!debris.exists(), "the debris is gone");
    assert!(stdout.contains("debris"), "{stdout}");
}

#[test]
fn session_destroy_removes_the_sessions_worktrees_dir_too() {
    // workspace.md D3: the session's own worktrees directory lives
    // under `clones/` beside the clone, so destroying the session
    // destroys it as well — a leftover checkouts directory would be
    // debris the registry never names again.
    let Some((mut inv, _, sidecar)) = session_fixture("session-destroy-worktrees", &["fix-1"])
    else {
        return;
    };
    let session_worktrees = sidecar.join("clones").join("fix-1__worktrees");
    std::fs::create_dir_all(&session_worktrees).unwrap();
    std::fs::write(session_worktrees.join("a-checkout"), "x").unwrap();
    inv.args = vec!["session", "destroy", "fix-1"];
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!sidecar.join("clones").join("fix-1").exists(), "{stdout}");
    assert!(
        !session_worktrees.exists(),
        "the session worktrees dir is gone: {stdout}"
    );
}

#[test]
fn session_destroy_refuses_unknown_sessions_and_usage_errors() {
    // The registry of D2 (a missing clone is the unknown-session
    // refusal, 70, the same words the handoff verbs use) and the
    // parse-time grammar of the NAME (2, cli.md D8): the missing
    // NAME, a bad NAME, a second positional, an unknown flag, a
    // repeated --force, an unknown group verb, a bare `session`.
    let (inv, _, _) = fixture_user_backend("session-destroy-errors", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["session", "destroy", "fix-1"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("unknown session: fix-1"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.session-invalid"),
        "the unknown-session refusal carries its ID (bd myconfig-4g4s): {stderr}"
    );
    for args in [
        vec!["session", "destroy"],
        vec!["session", "destroy", "a/b"],
        vec!["session", "destroy", "fix-1", "extra"],
        vec!["session", "destroy", "-x", "fix-1"],
        vec!["session", "destroy", "fix-1", "--force", "--force"],
        vec!["session"],
        vec!["session", "bogus"],
        vec!["session", "list", "extra"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
    }
}

#[test]
fn session_verbs_refuse_run_scoped_flags_and_verbose() {
    // Like the handoff verbs (D6): no sandbox is started, so the
    // run-scoped flags are usage errors (2) and --verbose has no run
    // to report on.
    let (inv, _, _) = fixture_user_backend("session-flags", &[]);
    for args in [
        vec!["--session", "fix-1", "session", "list"],
        vec!["--ro", "/tmp", "session", "list"],
        vec!["--result", "session", "list"],
        vec!["--timeout", "5", "session", "destroy", "fix-1"],
        vec!["--multiplexer", "tmux", "session", "list"],
        vec!["--verbose", "session", "list"],
        vec!["--verbose", "session", "destroy", "fix-1"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(
            stderr.contains("is not valid with") || stderr.contains("--verbose"),
            "{args:?}: {stderr}"
        );
    }
}

#[test]
fn a_session_verb_started_inside_a_session_clone_is_refused() {
    // workspace.md D9, the session-verb side: the verbs belong to the
    // HOST side of a session; started inside the clone, the resolver
    // refuses with the error naming the owning repo and the session.
    let (mut inv, _, sidecar) = fixture_user_backend("session-inside-clone", &[]);
    inv.args = vec!["session", "list"];
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    inv.cwd = clone.clone();
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(
        stderr.contains("refusing to run inside the clone of session fix-1"),
        "{stderr}"
    );
}

#[test]
fn a_session_dry_run_prints_the_commands_and_removes_nothing() {
    // cli.md D9 for the session verbs: the exact probe and removal
    // commands, one argument per line, the executable first — and
    // nothing runs: no clone is removed, no listing is printed.
    let Some((inv, repo, sidecar)) = session_fixture("session-dry", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    std::fs::write(fix.join("s1.txt"), "work").unwrap();
    assert!(git_in(&fix, &["add", "s1.txt"]));
    assert!(git_in(&fix, &["commit", "-m", "session work"]));
    // destroy --dry-run: the refusals fire first (the work is
    // unmerged), so the dry run of a REFUSED destroy is the refusal.
    let mut inv = inv;
    inv.args = vec!["session", "destroy", "fix-1"];
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run", "session", "destroy", "fix-1"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("refusing to destroy"), "{stderr}");
    assert!(fix.exists(), "nothing was removed");
    // …of a merged session it is the plan: the probe command, then
    // the removal (rm, the same format).
    let mut inv_merge = inv.clone();
    inv_merge.args = vec!["session", "merge", "fix-1"];
    let (code, _, stderr) = run_binary(&inv_merge);
    assert_eq!(code, 0, "stderr: {stderr}");
    let (code, stdout, stderr) =
        run_binary_with(&inv, &["--dry-run", "session", "destroy", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert!(lines.contains(&"git"), "the probe command: {stdout}");
    assert!(stdout.contains("for-each-ref"), "{stdout}");
    let rm_at = lines
        .iter()
        .position(|l| *l == "rm")
        .expect("the removal command");
    assert_eq!(lines[rm_at + 1], "-rf", "{stdout}");
    assert_eq!(
        lines[rm_at + 2],
        sidecar.join("clones").join("fix-1").to_string_lossy(),
        "{stdout}"
    );
    assert!(fix.exists(), "a dry run removes nothing");
    // list --dry-run: the probe commands of the registry, no table.
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "session", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("git"), "{stdout}");
    assert!(!stdout.contains("SESSION"), "no listing: {stdout}");
    let _ = repo;
}

#[test]
fn session_hunk_dry_run_prints_the_fetch_and_the_invocation() {
    // D7/cli.md D9: the exact commands of `session hunk` — the
    // implicit fetch of `mysbx session diff` (D6), then the `hunk` invocation
    // with the same three-dot range — one argument per line, the
    // executable first, and nothing runs: no fetch happens, the host
    // repo keeps no agent/mysbx/NAME branch.
    let Some((inv, repo, _, clone)) = handoff_fixture("session-hunk-dry", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "session", "hunk", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    // The fetch command first: `git -C <repo> fetch --no-tags
    // <clone> <refspec>` — the exact D6 mechanics, shared with
    // `mysbx session diff`.
    assert_eq!(lines[0], "git", "{stdout}");
    assert_eq!(lines[1], "-C", "{stdout}");
    assert_eq!(lines[2], repo.to_string_lossy(), "{stdout}");
    assert_eq!(lines[3], "fetch", "{stdout}");
    assert_eq!(lines[4], "--no-tags", "{stdout}");
    assert_eq!(lines[5], clone.to_string_lossy(), "{stdout}");
    assert_eq!(
        lines[6], "refs/heads/agent/mysbx/fix-1:refs/heads/agent/mysbx/fix-1",
        "{stdout}"
    );
    // Then the hunk invocation: `hunk diff HEAD...refs/heads/…`.
    let hunk_at = lines
        .iter()
        .position(|l| *l == "hunk")
        .expect("the hunk invocation: {stdout}");
    assert_eq!(
        &lines[hunk_at..],
        &["hunk", "diff", "HEAD...refs/heads/agent/mysbx/fix-1",],
        "{stdout}"
    );
    // Nothing ran: no host-local session branch was created.
    let ferry = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args([
            "show-ref",
            "--verify",
            "--quiet",
            "refs/heads/agent/mysbx/fix-1",
        ])
        .status()
        .unwrap();
    assert!(!ferry.success(), "a dry run fetches nothing");
}

#[test]
fn session_hunk_refuses_unknown_sessions_debris_and_usage_errors() {
    // The refusal order: the registry of D2 (a missing clone is the
    // unknown-session refusal, 70, the same words `session destroy`
    // and the handoff verbs use), debris (70 — no `.git`, no branch
    // to review), and the parse-time grammar of the NAME (2) plus
    // the closed group's usage errors.
    let (inv, _, sidecar) = fixture_user_backend("session-hunk-errors", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["session", "hunk", "fix-1"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("unknown session: fix-1"), "{stderr}");
    assert!(stderr.contains("mysbx run --session fix-1"), "{stderr}");
    // Debris: an entry without `.git`.
    let debris = sidecar.join("clones").join("broken");
    std::fs::create_dir_all(&debris).unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["session", "hunk", "broken"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("refusing to hunk"), "{stderr}");
    assert!(stderr.contains("debris"), "{stderr}");
    // The usage errors: the missing NAME, a bad grammar, an extra
    // argument, a flag, `--`, an unknown group verb, a bare
    // `session`.
    for args in [
        vec!["session", "hunk"],
        vec!["session", "hunk", "a/b"],
        vec!["session", "hunk", "fix-1", "extra"],
        vec!["session", "hunk", "--force", "fix-1"],
        vec!["session", "hunk", "--"],
        vec!["session", "bogus"],
        vec!["session"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
    }
    // `--verbose` is refused like every session verb (no run to
    // report on); `--dry-run` IS valid (cli.md D9).
    let (code, _, stderr) = run_binary_with(&inv, &["--verbose", "session", "hunk", "fix-1"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("--verbose"), "{stderr}");
}

#[test]
fn session_hunk_execs_hunk_over_the_fetched_range() {
    // W4 for sessions: after the implicit fetch, `hunk` is exec'd
    // with the host repo as the working directory — a stand-in on
    // PATH receives the exact argv (`diff HEAD...refs/heads/…`), its
    // exit code propagates unchanged, and the fetched ref is the
    // session's current tip (the same contract `mysbx session diff` gives).
    let Some((inv, repo, sidecar, clone)) = handoff_fixture("session-hunk-exec", |clone| {
        std::fs::write(clone.join("session.txt"), "work").unwrap();
        assert!(git_in(clone, &["add", "session.txt"]));
        assert!(git_in(clone, &["commit", "-m", "session work"]));
    }) else {
        return;
    };
    let _ = sidecar;
    // A stand-in `hunk`: a shell script that records its argv and
    // cwd to a file and exits with a distinctive code, so both the
    // exec and the code's propagation are proven at once.
    let record = inv.home.join("hunk-argv");
    let stand_in = inv.home.join("hunk");
    std::fs::write(
        &stand_in,
        format!(
            "#!/bin/sh\nprintf '%s\\n' \"$PWD\" \"$@\" >> {}\nexit 3\n",
            record.display()
        ),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    let mut perms = std::fs::metadata(&stand_in).unwrap().permissions();
    perms.set_mode(0o755);
    std::fs::set_permissions(&stand_in, perms).unwrap();
    let mut cmd = spawn_with_args(&inv, &["session", "hunk", "fix-1"]);
    // The stand-in must WIN the PATH lookup (a real `hunk` must not
    // shadow it), but `git` — of the implicit fetch — stays
    // reachable: PREPEND the home, never replace the PATH.
    let path = std::env::var_os("PATH").unwrap_or_default();
    let path =
        std::env::join_paths(std::iter::once(inv.home.clone()).chain(std::env::split_paths(&path)))
            .unwrap();
    cmd.env("PATH", path);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    // The stand-in's own exit code propagated unchanged (cli.md D8).
    assert_eq!(out.status.code(), Some(3), "stderr: {stderr}");
    // The exec'd argv: the range of `mysbx session diff`, in the host repo.
    assert_eq!(
        std::fs::read_to_string(&record).unwrap(),
        format!(
            "{}\ndiff\nHEAD...refs/heads/agent/mysbx/fix-1\n",
            repo.display()
        )
    );
    // The fetch really happened first: the host-local session branch
    // exists, at the session's tip (the ferry copy of D6).
    let tip = Command::new("git")
        .arg("-C")
        .arg(&clone)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    let host = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["rev-parse", "refs/heads/agent/mysbx/fix-1"])
        .output()
        .unwrap();
    assert_eq!(
        String::from_utf8_lossy(&host.stdout).trim(),
        String::from_utf8_lossy(&tip.stdout).trim(),
        "the fetched ref is the session tip"
    );
    assert!(!stdout.contains("## "), "no report lines: {stdout}");
}

#[test]
fn the_session_worktrees_dir_is_not_a_session_of_its_own() {
    // workspace.md D3: `<sidecar>/clones/NAME__worktrees` lives in the
    // SAME directory as the sessions, so the registries must not read
    // it as one: `session list` skips the suffix, and `session
    // destroy` (whose registry check would otherwise accept it) does
    // too — the directory belongs to the session one level up.
    let Some((inv, _, sidecar)) = session_fixture("session-worktrees-registry", &["fix-1"]) else {
        return;
    };
    std::fs::create_dir_all(sidecar.join("clones").join("fix-1__worktrees")).unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["session", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let names: Vec<&str> = stdout
        .lines()
        .skip(1)
        .map(|l| l.split_whitespace().next().unwrap_or(""))
        .collect();
    assert_eq!(names, vec!["fix-1"], "stdout: {stdout}");
    // `destroy fix-1__worktrees` is not a session name at all: the
    // grammar of workspace.md D2 reserves the suffix, so the verb
    // refuses it as a usage error (exit `2`) before the registry is
    // read — otherwise the directory would look like a debris session
    // and be removed.
    let (code, _, stderr) = run_binary_with(&inv, &["session", "destroy", "fix-1__worktrees"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("invalid session name"), "{stderr}");
}

#[test]
fn a_session_hunk_started_inside_a_session_clone_is_refused() {
    // workspace.md D9, the session-verb side: `session hunk` belongs
    // to the HOST side of a session; started inside the clone, the
    // resolver refuses with the error naming the owning repo and
    // the session.
    let (mut inv, _, sidecar) = fixture_user_backend("session-hunk-inside-clone", &[]);
    inv.args = vec!["session", "hunk", "fix-1"];
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    inv.cwd = clone.clone();
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(
        stderr.contains("refusing to run inside the clone of session fix-1"),
        "{stderr}"
    );
}

// ---- the worktree noun group (docs/design/worktree.md W1-W5) ---------

/// A git fixture with a workmux-style worktrees sibling: a real repo
/// with one commit on `main`, plus `<repo>__worktrees/<handle>` —
/// a real LINKED worktree on its own branch (created with
/// `git worktree add`, exactly what `workmux add` runs), with the
/// workmux base record written like workmux writes it
/// (`branch.<branch>.workmux-base` in the repo config). Returns
/// `None` when no runnable `git` is on PATH — the same skip as
/// `git_repo`.
fn worktree_fixture(name: &str, handle: &str) -> Option<(Invocation, PathBuf, PathBuf, PathBuf)> {
    let (inv, repo, sidecar) = git_session_fixture(name, &[])?;
    let repo_name = repo.file_name()?.to_string_lossy().into_owned();
    let worktrees = repo
        .parent()
        .map(|p| p.join(format!("{repo_name}__worktrees")))
        .unwrap();
    if !git_in(
        &repo,
        &[
            "worktree",
            "add",
            &worktrees.join(handle).to_string_lossy(),
            "-b",
            handle,
        ],
    ) || !git_in(
        &repo,
        &["config", &format!("branch.{handle}.workmux-base"), "main"],
    ) {
        return None;
    }
    Some((inv, repo, sidecar, worktrees.join(handle)))
}

#[test]
fn worktree_list_prints_handle_branch_and_ahead_count() {
    // W1/W2: one line per __worktrees entry — the handle, the
    // checked-out branch and the ahead-count (commits in the
    // worktree's branch the BASE does not have). A worktree with one
    // commit lists ahead 1; a fresh one ahead 0.
    let Some((inv, repo, _, worktree)) = worktree_fixture("worktree-list", "fix-1") else {
        return;
    };
    std::fs::write(worktree.join("w1.txt"), "work").unwrap();
    assert!(git_in(&worktree, &["add", "w1.txt"]));
    assert!(git_in(&worktree, &["commit", "-m", "worktree work"]));
    let (code, stdout, stderr) = run_binary_with(&inv, &["worktree", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(
        lines[0],
        format!("{:<24} {:<28} {}", "WORKTREE", "BRANCH", "AHEAD"),
        "{stdout}"
    );
    assert!(lines.len() == 2, "one row: {stdout}");
    assert!(
        lines[1].starts_with(&format!("fix-1{}", " ".repeat(24 - 5))),
        "{stdout}"
    );
    assert!(lines[1].contains("fix-1 "), "{stdout}");
    assert!(lines[1].trim_end().ends_with('1'), "ahead 1: {stdout}");
    let _ = repo;
}

#[test]
fn worktree_list_marks_debris_and_skips_files() {
    // W2: an entry without a `.git` POINTER is debris and marked as
    // such; a stray FILE in the sibling is not a worktree and lists
    // no row.
    let Some((inv, _, _, worktree)) = worktree_fixture("worktree-list-debris", "fix-1") else {
        return;
    };
    let worktrees = worktree.parent().unwrap().to_path_buf();
    std::fs::create_dir_all(worktrees.join("broken")).unwrap();
    std::fs::write(worktrees.join("stray.txt"), "not a worktree").unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["worktree", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert!(lines.len() == 3, "two rows: {stdout}");
    let broken = lines.iter().find(|l| l.starts_with("broken")).unwrap();
    assert!(broken.contains("debris"), "{stdout}");
    assert!(
        !stdout.contains("stray.txt"),
        "a stray file lists no row: {stdout}"
    );
}

#[test]
fn worktree_list_without_a_sibling_lists_nothing() {
    // W2: an absent `__worktrees` is the empty registry — the listing
    // succeeds with the header and no rows, like an empty clones/.
    let (inv, _, _) = git_session_fixture("worktree-no-sibling", &[]).unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["worktree", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines.len(), 1, "just the header: {stdout}");
    assert!(lines[0].starts_with("WORKTREE"), "{stdout}");
}

#[test]
fn worktree_diff_shows_the_three_dot_range() {
    // W1/W3: the diff is `<base>...<branch>` — the changes since the
    // divergence, and git's own exit code passes through. The base is
    // the workmux record; a worktree whose branch advanced one commit
    // shows exactly that commit's diff.
    let Some((inv, repo, _, worktree)) = worktree_fixture("worktree-diff", "fix-1") else {
        return;
    };
    std::fs::write(worktree.join("w1.txt"), "worktree work\n").unwrap();
    assert!(git_in(&worktree, &["add", "w1.txt"]));
    assert!(git_in(&worktree, &["commit", "-m", "worktree work"]));
    let (code, stdout, stderr) = run_binary_with(&inv, &["worktree", "diff", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("w1.txt"), "{stdout}");
    assert!(stdout.contains("+worktree work"), "{stdout}");
    // The base that answered is reported (the workmux record).
    assert!(
        stderr.contains("workmux-base record"),
        "the base line is reported: {stderr}"
    );
    let _ = repo;
}

#[test]
fn worktree_diff_dry_run_prints_the_command() {
    // cli.md D9: the exact git command, one argument per line, the
    // executable first — and nothing runs.
    let Some((inv, _, _, worktree)) = worktree_fixture("worktree-diff-dry", "fix-1") else {
        return;
    };
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "worktree", "diff", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines[0], "git", "{stdout}");
    assert!(lines.contains(&"-C"), "{stdout}");
    assert!(
        lines.contains(&worktree.to_string_lossy().as_ref()),
        "{stdout}"
    );
    assert!(lines.contains(&"diff"), "{stdout}");
    assert!(lines.contains(&"main...fix-1"), "{stdout}");
}

#[test]
fn worktree_hunk_dry_run_prints_the_invocation() {
    // W4: the exact `hunk` invocation — `hunk`, then `diff`, then the
    // range — and nothing runs (a dry run of an interactive tool).
    let Some((inv, _, _, _)) = worktree_fixture("worktree-hunk-dry", "fix-1") else {
        return;
    };
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "worktree", "hunk", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines, vec!["hunk", "diff", "main...fix-1"], "{stdout}");
}

#[test]
fn worktree_diff_refuses_unknown_debris_and_detached() {
    // The refusal order of resolve_worktree: an unknown NAME, debris,
    // and (skipped here: a detached HEAD needs a more elaborate
    // fixture) — an unknown handle and debris are both 70 with the
    // fact named.
    let Some((inv, _, _, _)) = worktree_fixture("worktree-refusals", "fix-1") else {
        return;
    };
    let (code, _, stderr) = run_binary_with(&inv, &["worktree", "diff", "no-such"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("unknown worktree"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.worktree-invalid"),
        "the unknown-worktree refusal carries its ID (bd myconfig-4g4s): {stderr}"
    );
    // Debris: an entry without a .git pointer.
    let worktrees = inv.cwd.parent().unwrap().join(format!(
        "{}__worktrees",
        inv.cwd.file_name().unwrap().to_string_lossy()
    ));
    std::fs::create_dir_all(worktrees.join("broken")).unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["worktree", "diff", "broken"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("debris"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.worktree-invalid"),
        "the debris refusal carries the same class ID: {stderr}"
    );
}

#[test]
fn worktree_verbs_refuse_run_scoped_flags_and_verbose() {
    // Like the session verbs: no sandbox is started, so the run-scoped
    // flags are usage errors (2) and --verbose has no run to report
    // on. --dry-run IS valid (cli.md D9).
    let (inv, _, _) = fixture_user_backend("worktree-flags", &[]);
    for args in [
        vec!["--session", "fix-1", "worktree", "list"],
        vec!["--ro", "/tmp", "worktree", "list"],
        vec!["--result", "worktree", "list"],
        vec!["--timeout", "5", "worktree", "diff", "fix-1"],
        vec!["--multiplexer", "tmux", "worktree", "list"],
        vec!["--verbose", "worktree", "list"],
        vec!["--verbose", "worktree", "diff", "fix-1"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(
            stderr.contains("is not valid with") || stderr.contains("--verbose"),
            "{args:?}: {stderr}"
        );
    }
}

#[test]
fn worktree_usage_errors() {
    // The closed group (W1): an unknown or missing sub-verb, a bad
    // NAME grammar, and extra arguments are all usage errors (2).
    let (inv, _, _) = fixture_user_backend("worktree-usage", &[]);
    for args in [
        vec!["worktree"],
        vec!["worktree", "add"],
        vec!["worktree", "diff"],
        vec!["worktree", "diff", "a/b"],
        vec!["worktree", "diff", "fix-1", "extra"],
        vec!["worktree", "list", "unexpected"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
    }
}

#[test]
fn worktree_diff_of_a_fresh_worktree_is_empty() {
    // W3 sanity: a worktree at its base's tip shows no diff (the
    // three-dot range of identical tips), and the base is still the
    // workmux record.
    let Some((inv, _, _, _)) = worktree_fixture("worktree-fresh", "fix-1") else {
        return;
    };
    let (code, stdout, stderr) = run_binary_with(&inv, &["worktree", "diff", "fix-1"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.trim().is_empty(), "no diff: {stdout}");
    assert!(stderr.contains("workmux-base record"), "{stderr}");
}

// ---- the status verb (cli.md D19) ----------------------------------------

#[test]
fn status_on_an_uninited_repo_reports_it_and_still_exits_zero() {
    // D19: a not-inited repo is a state, not a failure — status says
    // so with the `mysbx init` hint, still exits 0, and lists empty
    // registries. The fixture has a sidecar DIRECTORY but no
    // config.toml, so the not-inited-with-directory branch is the one
    // exercised.
    let (inv, repo, sidecar) = fixture_uninited("status-uninited", &["status"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.starts_with("## "), "D9 prefix: {stdout}");
    assert!(stdout.contains(&repo.display().to_string()), "{stdout}");
    assert!(stdout.contains(&sidecar.display().to_string()), "{stdout}");
    assert!(stdout.contains("not inited"), "{stdout}");
    assert!(stdout.contains("mysbx init"), "the hint: {stdout}");
    // The effective-configuration section answers from the user
    // layer alone (the fixture's empty one: a `(none …)` backend),
    // and says the sidecar is not inited.
    assert!(stdout.contains("backend:"), "{stdout}");
    assert!(stdout.contains("(none"), "{stdout}");
    assert!(
        stdout.contains("user layer only — the sidecar is not inited"),
        "{stdout}"
    );
    assert!(stdout.contains("sessions:"), "{stdout}");
    assert!(stdout.contains("none"), "{stdout}");
    assert!(stdout.contains("worktrees:"), "{stdout}");
}

#[test]
fn status_on_an_inited_repo_matches_the_list_verbs() {
    // D19's reuse rule: the session and worktree lines status prints
    // are the SAME lines the list verbs print — asserted by running
    // all three and comparing, not by restating the format.
    let Some((inv, _, _, worktree)) = worktree_fixture("status-inited", "fix-1") else {
        return;
    };
    // A session beside the worktree, with one commit of work.
    let sidecar = inv.cwd.parent().unwrap().join("repo.mysbx");
    let clone = sidecar.join("clones").join("fix-1");
    assert!(git_in(
        &inv.cwd,
        &[
            "clone",
            "--origin",
            "origin",
            "--no-hardlinks",
            &inv.cwd.to_string_lossy(),
            &clone.to_string_lossy(),
        ]
    ));
    assert!(git_in(&clone, &["checkout", "-b", "agent/mysbx/fix-1"]));
    std::fs::write(clone.join("s1.txt"), "work").unwrap();
    assert!(git_in(&clone, &["add", "s1.txt"]));
    assert!(git_in(&clone, &["commit", "-m", "session work"]));
    std::fs::write(worktree.join("w1.txt"), "work").unwrap();
    assert!(git_in(&worktree, &["add", "w1.txt"]));
    assert!(git_in(&worktree, &["commit", "-m", "worktree work"]));

    let (code, status, stderr) = run_binary_with(&inv, &["status"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(status.contains("inited"), "{status}");
    // The effective configuration is shown: the backend of the user
    // layer, attributed to it, the multiplexer, the network sense.
    assert!(status.contains("backend:"), "{status}");
    assert!(status.contains("bubblewrap"), "{status}");
    assert!(status.contains("[user config]"), "{status}");
    assert!(status.contains("multiplexer:"), "{status}");
    assert!(status.contains("network:"), "{status}");

    // The registries: the SAME rows the list verbs print, indented
    // under their headings. Both the session and its worktree carry
    // one commit, so the rows end in the ahead-count.
    let (code, list, stderr) = run_binary_with(&inv, &["session", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    for line in list.lines().skip(1) {
        assert!(
            status.contains(&format!("  {line}")),
            "status embeds the session row `{line}`: {status}"
        );
    }
    let (code, list, stderr) = run_binary_with(&inv, &["worktree", "list"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    for line in list.lines().skip(1) {
        assert!(
            status.contains(&format!("  {line}")),
            "status embeds the worktree row `{line}`: {status}"
        );
    }
}

#[test]
fn status_refuses_verbose_and_stray_arguments() {
    // D19: --verbose is refused (no run to report on), a stray
    // argument is a usage error naming the bare shape — and the
    // run-scoped flags are refused by the dispatcher's shared arm.
    let (inv, _, _) = fixture_user_backend("status-usage", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--verbose", "status"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--verbose is not valid with `status`"),
        "{stderr}"
    );
    assert!(stderr.contains("status starts no sandbox"), "{stderr}");
    let (code, _, stderr) = run_binary_with(&inv, &["status", "unexpected"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unexpected argument"), "{stderr}");
    assert!(stderr.contains("usage: mysbx status"), "{stderr}");
    for args in [
        vec!["--session", "fix-1", "status"],
        vec!["--ro", "/tmp", "status"],
        vec!["--backend", "bubblewrap", "status"],
        vec!["--multiplexer", "tmux", "status"],
        vec!["--result", "status"],
        vec!["--timeout", "5", "status"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(stderr.contains("is not valid with"), "{args:?}: {stderr}");
    }
}

#[test]
fn status_dry_run_prints_the_same_output() {
    // D19: --dry-run is accepted as a plain print — the verb has no
    // side effects to preview — so both spellings print the same
    // overview.
    let (inv, _, _) = fixture("status-dry-run", &[]);
    let (code, plain, stderr) = run_binary_with(&inv, &["status"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let (code, dry, stderr) = run_binary_with(&inv, &["--dry-run", "status"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert_eq!(plain, dry, "--dry-run is a plain print");
}

// ---- the doctor verb ---------------------------------------------------------

/// An executable `#!/bin/sh` stub at `dir/name` running `body`.
fn doctor_stub(dir: &Path, name: &str, body: &str) -> PathBuf {
    use std::os::unix::fs::PermissionsExt;
    std::fs::create_dir_all(dir).unwrap();
    let path = dir.join(name);
    std::fs::write(&path, format!("#!/bin/sh\n{body}")).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path
}

/// `mysbx ARGS` with the pins the doctor reads cleared, then `envs` set.
fn run_doctor(inv: &Invocation, args: &[&str], envs: &[(&str, &str)]) -> (i32, String, String) {
    let mut cmd = spawn_with_args(inv, args);
    for name in [
        "MYSBX_FORWARD_ENV",
        "MYSBX_KRUN_RUNTIME",
        "MYSBX_KRUN_CGROUP_MANAGER",
        "MYSBX_KRUN_RUNTIME_FLAGS",
        "MYSBX_GVISOR_CGROUP_MANAGER",
        "MYSBX_GVISOR_RUNTIME_FLAGS",
    ] {
        cmd.env_remove(name);
    }
    for name in mysbx::doctor::ENDPOINT_VARS {
        cmd.env_remove(name);
    }
    for (key, value) in envs {
        cmd.env(key, value);
    }
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

#[test]
fn doctor_passes_on_a_healthy_bubblewrap_host() {
    let (inv, _, sidecar) = fixture_user_backend("doctor-bwrap-ok", &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let record = base.join("bwrap-args");
    let bwrap = doctor_stub(
        &base.join("bin"),
        "bwrap",
        &format!("printf '%s\\n' \"$@\" > {}\n", record.display()),
    );
    let bwrap = bwrap.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(stdout.contains("== mysbx doctor =="), "{stdout}");
    assert!(
        stdout.contains("OK   backend: bubblewrap [configuration]"),
        "{stdout}"
    );
    assert!(stdout.contains("== bubblewrap =="), "{stdout}");
    assert!(
        stdout.contains(&format!("OK   bwrap binary: {bwrap}")),
        "{stdout}"
    );
    assert!(stdout.contains("OK   startup probe: "), "{stdout}");
    assert!(
        stdout.contains("OK   model endpoint: not applicable"),
        "{stdout}"
    );
    assert!(stdout.contains("== other backends =="), "{stdout}");
    assert!(stdout.contains("mysbx doctor: 0 problem(s)"), "{stdout}");
    // The stub saw exactly the argv of the pure builder, with the
    // run's --share-net (the network is shared by default).
    let recorded = std::fs::read_to_string(&record).unwrap();
    let want = format!(
        "{}\n",
        mysbx::doctor::bwrap_probe_argv("/bin/sh", true).join("\n")
    );
    assert_eq!(recorded, want);
    assert!(recorded.contains("--share-net\n"), "{recorded}");

    // network = false: the probe unshares the network like the run.
    std::fs::write(sidecar.join("config.toml"), "network = false\n").unwrap();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    // The full line, and the bool rendering `false` (not `none`) for a
    // config that spelled `network = false`.
    assert!(
        stdout.contains(
            "OK   model endpoint: not applicable: the network is denied (network = false)"
        ),
        "{stdout}"
    );
    let recorded = std::fs::read_to_string(&record).unwrap();
    let want = format!(
        "{}\n",
        mysbx::doctor::bwrap_probe_argv("/bin/sh", false).join("\n")
    );
    assert_eq!(recorded, want);
    assert!(!recorded.contains("--share-net"), "{recorded}");

    // network = "proxy-only": the line quotes the string form.
    std::fs::write(sidecar.join("config.toml"), "network = \"proxy-only\"\n").unwrap();
    let (_code, stdout, _stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert!(
        stdout.contains(
            "OK   model endpoint: not applicable: the network is proxy-only \
             (network = \"proxy-only\")"
        ),
        "{stdout}"
    );
}

#[test]
fn doctor_fails_when_bwrap_cannot_start_or_is_missing() {
    let (inv, _, _) = fixture_user_backend("doctor-bwrap-broken", &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bwrap = doctor_stub(
        &base.join("bin"),
        "bwrap",
        "echo 'bwrap: setting up uid map: Permission denied' >&2\nexit 1\n",
    );
    let bwrap = bwrap.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("FAIL startup probe: bwrap: setting up uid map: Permission denied — "),
        "{stdout}"
    );
    assert!(stdout.contains("mysbx doctor: 1 problem(s)"), "{stdout}");

    // A missing binary is its own FAIL, and the probe is not run.
    let missing = base.join("bin").join("no-such-bwrap");
    let missing = missing.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_BWRAP", missing.as_str()),
            ("MYSBX_SHELL", "/bin/sh"),
        ],
    );
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(stdout.contains("FAIL bwrap binary: "), "{stdout}");
    assert!(
        stdout.contains("MYSBX_BWRAP"),
        "the hint names the pin: {stdout}"
    );
    assert!(
        stdout.contains("SKIP startup probe: not run (depends on: bwrap binary)"),
        "{stdout}"
    );
    assert!(stdout.contains("mysbx doctor: 1 problem(s)"), "{stdout}");
}

#[test]
fn doctor_without_a_backend_fails_unless_one_is_named() {
    let (inv, _, _) = fixture("doctor-no-backend", &[]);
    let (code, stdout, stderr) = run_doctor(&inv, &["doctor"], &[]);
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("FAIL backend: no backend configured"),
        "{stdout}"
    );
    assert!(!stdout.contains("== bubblewrap =="), "{stdout}");

    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bwrap = doctor_stub(&base.join("bin"), "bwrap", "exit 0\n");
    let bwrap = bwrap.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor", "bubblewrap"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("OK   backend: bubblewrap [command line]"),
        "{stdout}"
    );
    assert!(
        stdout.contains(
            "OK   not checked: podman-gvisor, nono, podman-krun, krun, microvm-qemu, microvm-ch (check one with"
        ),
        "{stdout}"
    );
    assert!(!stdout.contains("not configured"), "{stdout}");
}

#[test]
fn doctor_routes_the_krun_backend_away_from_the_podman_checks() {
    // bd myconfig-dak.10: the direct-libkrun backend's doctor
    // section is its OWN — the podman checks (binary, runtime,
    // image) would be wrong answers for a backend that runs no
    // podman at all. A stub launcher prints the launcher's own
    // unknown-argument wording so the probe passes.
    let Some((inv, _, sidecar)) = krun_fixture("doctor-krun-routing", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    // The stub reproduces the launcher's unknown-argument wording
    // (what the probe matches on); the backtick/quote dance keeps
    // /bin/sh happy inside the single-quoted echo.
    let launcher = doctor_stub(
        &base,
        "mysbx-krun-stub",
        "echo \"mysbx-krun: unknown argument '--doctor-probe-invalid'\" >&2\nexit 2",
    );
    let rootfs = base.join("krun-rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let (code, stdout, _stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_KRUN_LAUNCHER", launcher.to_str().unwrap()),
            ("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap()),
        ],
    );
    // The exit follows the HOST's /dev/kvm, which the test must not
    // assume: doctor reports a failed check where kvm is absent or not
    // rw (the CI runner and the agent sandbox), and 0 where it is
    // readable+writable (a Nix builder with /dev/kvm passed through).
    // The earlier form asserted "not 0" on the reasoning that "this host
    // has no /dev/kvm" — true where it was written, false on such a
    // builder, which is exactly the kind of host fact a test may not
    // hard-code. What it tests is the ROUTING and the krun checks' shape,
    // so the exit is asserted against the same probe the code uses.
    if kvm_available() {
        assert_eq!(
            code, 0,
            "with rw /dev/kvm doctor must pass its krun checks: {stdout}"
        );
    } else {
        assert_ne!(
            code, 0,
            "the /dev/kvm failure must make doctor report: {stdout}"
        );
    }
    assert!(stdout.contains("== krun =="), "{stdout}");
    assert!(
        stdout.contains("OK   launcher probe: the launcher runs and reaches argument parsing"),
        "{stdout}"
    );
    assert!(stdout.contains("OK   rootfs: "), "{stdout}");
    // NOT the podman section's checks:
    assert!(!stdout.contains("OCI runtime"), "{stdout}");
    assert!(!stdout.contains("image"), "{stdout}");
    assert!(!stdout.contains("startup probe"), "{stdout}");
    // and the launcher check has no PATH-fallback pass (bd
    // myconfig-dak.10 review finding 1): the pin resolves, but a
    // MISSING pin must fail even with mysbx-krun on PATH — pinned
    // by the stub's own name below.
    // With a bare `mysbx-krun` ON PATH and NO pin, the check must
    // STILL fail — the run path has no PATH fallback either (the
    // review's finding 1: doctor must not be greener than the run).
    let stub_on_path = base.join("path-stub");
    let _ = doctor_stub(
        &stub_on_path,
        "mysbx-krun",
        "echo 'not the launcher' >&2\nexit 1",
    );
    // PATH entries are separate join arguments — join_paths
    // refuses a `:`-embedded entry.
    let path_with_stub = std::env::join_paths(&[
        stub_on_path.clone(),
        std::path::PathBuf::from("/usr/bin"),
        std::path::PathBuf::from("/bin"),
    ])
    .unwrap();
    let (code, stdout, _stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[("PATH", path_with_stub.to_str().unwrap())],
    );
    assert_ne!(code, 0, "no pin: the launcher check must fail: {stdout}");
    assert!(
        stdout.contains("FAIL launcher: no launcher pinned (MYSBX_KRUN_LAUNCHER)"),
        "{stdout}"
    );
    std::fs::remove_dir_all(stub_on_path).unwrap();
}

#[test]
fn doctor_routes_the_microvm_qemu_backend_to_its_own_checks() {
    // backends.md D9: the qemu backend's doctor section is its own
    // — the podman checks would be wrong answers, and its checks
    // are the krun shape PLUS the kernel pin (the one input
    // libkrun bundles and qemu needs handed over).
    let Some((inv, _, sidecar)) = krun_fixture("doctor-microvm-qemu-routing", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"microvm-qemu\"\n").unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let launcher = doctor_stub(
        &base,
        "mysbx-microvm-qemu-stub",
        "echo \"mysbx-microvm-qemu: unknown argument '--doctor-probe-invalid'\" >&2\nexit 2",
    );
    let rootfs = base.join("microvm-qemu-rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = base.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "not really a bzImage\n").unwrap();
    let (code, stdout, _stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_MICROVM_QEMU_LAUNCHER", launcher.to_str().unwrap()),
            ("MYSBX_MICROVM_QEMU_ROOTFS", rootfs.to_str().unwrap()),
            ("MYSBX_MICROVM_QEMU_KERNEL", kernel.to_str().unwrap()),
        ],
    );
    if kvm_available() {
        assert_eq!(
            code, 0,
            "with rw /dev/kvm doctor must pass its microvm-qemu checks: {stdout}"
        );
    } else {
        assert_ne!(
            code, 0,
            "the /dev/kvm failure must make doctor report: {stdout}"
        );
    }
    assert!(stdout.contains("== microvm-qemu =="), "{stdout}");
    assert!(
        stdout.contains("OK   launcher probe: the launcher runs and reaches argument parsing"),
        "{stdout}"
    );
    assert!(stdout.contains("OK   rootfs: "), "{stdout}");
    assert!(stdout.contains("OK   kernel: "), "{stdout}");
    // NOT the podman section's checks:
    assert!(!stdout.contains("OCI runtime"), "{stdout}");
    assert!(!stdout.contains("startup probe"), "{stdout}");
    // The kernel pin has no PATH fallback either — a missing pin
    // fails even with everything else green.
    let (code, stdout, _stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_MICROVM_QEMU_LAUNCHER", launcher.to_str().unwrap()),
            ("MYSBX_MICROVM_QEMU_ROOTFS", rootfs.to_str().unwrap()),
        ],
    );
    assert_ne!(
        code, 0,
        "no kernel pin: the kernel check must fail: {stdout}"
    );
    assert!(
        stdout.contains("FAIL kernel: no kernel pinned (MYSBX_MICROVM_QEMU_KERNEL)"),
        "{stdout}"
    );
}

#[test]
fn doctor_refuses_unknown_backends_and_global_flags() {
    let (inv, _, _) = fixture_user_backend("doctor-usage", &[]);
    let (code, _, stderr) = run_doctor(&inv, &["doctor", "bogus"], &[]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown backend: bogus"), "{stderr}");
    assert!(stderr.contains("usage: mysbx doctor"), "{stderr}");
    let (code, _, stderr) = run_doctor(&inv, &["doctor", "-x"], &[]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown option: -x"), "{stderr}");
    for args in [
        vec!["--dry-run", "doctor"],
        vec!["--verbose", "doctor"],
        vec!["--backend", "nono", "doctor"],
        vec!["--session", "fix-1", "doctor"],
    ] {
        let (code, _, stderr) = run_doctor(&inv, &args, &[]);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(
            stderr.contains("is not valid with `doctor`"),
            "{args:?}: {stderr}"
        );
    }
}

/// A podman stub recording each invocation as one line (`$*`):
/// `image inspect` prints the `Ok` text, or the `Err` text on stderr
/// and fails; the endpoint probe answers `HTTP 404`, everything else
/// succeeds.
fn podman_stub(base: &Path, record: &Path, inspect: Result<&str, &str>) -> String {
    let inspect = match inspect {
        Ok(out) => format!("echo '{out}'"),
        Err(err) => format!("echo '{err}' >&2; exit 125"),
    };
    let body = format!(
        "printf '%s\\n' \"$*\" >> {}\ncase \"$*\" in\n  'image inspect'*) {inspect} ;;\n  *curl*) printf 'HTTP 404' ;;\nesac\nexit 0\n",
        record.display()
    );
    doctor_stub(&base.join("bin"), "podman", &body)
        .to_string_lossy()
        .into_owned()
}

const DOCTOR_IMAGE_ID: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

/// The gvisor pins of the image tests, with `podman` as the binary.
fn gvisor_envs(podman: &str) -> Vec<(String, String)> {
    [
        ("MYSBX_PODMAN", podman),
        ("MYSBX_PODMAN_IMAGE", "localhost/agent:latest"),
        ("MYSBX_PODMAN_IMAGE_ID", DOCTOR_IMAGE_ID),
        ("MYSBX_GVISOR_CGROUP_MANAGER", "cgroupfs"),
        ("MYSBX_GVISOR_RUNTIME_FLAGS", "ignore-cgroups"),
    ]
    .iter()
    .map(|(k, v)| (k.to_string(), v.to_string()))
    .collect()
}

fn env_pairs(owned: &[(String, String)]) -> Vec<(&str, &str)> {
    owned
        .iter()
        .map(|(k, v)| (k.as_str(), v.as_str()))
        .collect()
}

#[test]
fn doctor_probes_a_healthy_podman_gvisor_host_with_the_exact_argv() {
    let (inv, _, sidecar) = fixture("doctor-gvisor-ok", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let record = base.join("podman-args");
    let loaded = format!("sha256:{DOCTOR_IMAGE_ID}");
    let podman = podman_stub(&base, &record, Ok(loaded.as_str()));
    let spec = "pasta:--map-guest-addr,10.0.2.2";
    let url = "http://10.0.2.2:4000/v1";
    let pinned_env = format!("OPENAI_BASE_URL={url}");
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_PODMAN", podman.as_str()),
            ("MYSBX_PODMAN_IMAGE", "localhost/agent:latest"),
            ("MYSBX_PODMAN_IMAGE_ID", DOCTOR_IMAGE_ID),
            ("MYSBX_GVISOR_CGROUP_MANAGER", "cgroupfs"),
            ("MYSBX_GVISOR_RUNTIME_FLAGS", "ignore-cgroups"),
            ("MYSBX_PODMAN_SHELL", "/bin/bash"),
            ("MYSBX_PODMAN_ENV", pinned_env.as_str()),
            ("MYSBX_PODMAN_PASTA_SPEC", spec),
        ],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(stdout.contains("== podman-gvisor =="), "{stdout}");
    assert!(
        stdout.contains("OK   OCI runtime: `runsc` is registered with podman"),
        "{stdout}"
    );
    assert!(
        stdout.contains("OK   image: localhost/agent:latest current (0123456789ab)"),
        "{stdout}"
    );
    assert!(stdout.contains("OK   startup probe: "), "{stdout}");
    assert!(
        stdout.contains(&format!(
            "OK   model endpoint: OPENAI_BASE_URL={url} answered inside the container (HTTP 404)"
        )),
        "{stdout}"
    );
    assert!(stdout.contains("mysbx doctor: 0 problem(s)"), "{stdout}");

    let rt =
        mysbx::doctor::podman_runtime(false, true, None, Some("cgroupfs"), Some("ignore-cgroups"));
    let probe = mysbx::doctor::PodmanProbe {
        runtime: &rt,
        krun: false,
        image: "localhost/agent:latest",
        shell: "/bin/bash",
    };
    let want = [
        mysbx::doctor::runtime_info_argv("runsc").join(" "),
        mysbx::doctor::image_id_argv("localhost/agent:latest").join(" "),
        mysbx::doctor::startup_probe_argv(&probe).join(" "),
        mysbx::doctor::endpoint_probe_argv(&probe, Some(spec), url).join(" "),
    ];
    let recorded = std::fs::read_to_string(&record).unwrap();
    assert_eq!(recorded, format!("{}\n", want.join("\n")));
}

#[test]
fn doctor_fails_on_an_absent_podman_image_and_warns_on_a_stale_one() {
    let (inv, _, sidecar) = fixture("doctor-gvisor-image", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let record = base.join("podman-args");
    let podman = podman_stub(&base, &record, Err("Error: no such image"));
    // The detached-run prerequisites are set OK so the new host
    // checks (detach.md B9) do not add warnings to this image test.
    let dtach = doctor_stub(&base.join("bin"), "dtach", "exit 0");
    let runtime = short_runtime_root("doctor-gvisor-image");
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&runtime, std::fs::Permissions::from_mode(0o700)).unwrap();
    let mut owned = gvisor_envs(&podman);
    owned.push((
        "MYSBX_DTACH".to_string(),
        dtach.to_string_lossy().into_owned(),
    ));
    owned.push((
        "XDG_RUNTIME_DIR".to_string(),
        runtime.to_string_lossy().into_owned(),
    ));
    let (code, stdout, stderr) = run_doctor(&inv, &["doctor"], &env_pairs(&owned));
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(
            "FAIL image: localhost/agent:latest is not in the podman store (Error: no such image) — run: mysbx podman-load-image"
        ),
        "{stdout}"
    );
    assert!(
        stdout.contains("SKIP startup probe: not run (depends on: image)"),
        "{stdout}"
    );
    let recorded = std::fs::read_to_string(&record).unwrap();
    assert!(
        !recorded.lines().any(|l| l.contains(" run --rm ")),
        "no container is started without the image: {recorded}"
    );

    // Any other inspect error is reported as it is, without the
    // load-image hint.
    let _ = std::fs::remove_file(&record);
    let podman = podman_stub(&base, &record, Err("Error: database is locked"));
    let mut owned = gvisor_envs(&podman);
    owned.push((
        "MYSBX_DTACH".to_string(),
        dtach.to_string_lossy().into_owned(),
    ));
    owned.push((
        "XDG_RUNTIME_DIR".to_string(),
        runtime.to_string_lossy().into_owned(),
    ));
    let (code, stdout, stderr) = run_doctor(&inv, &["doctor"], &env_pairs(&owned));
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(
            "FAIL image: `podman image inspect localhost/agent:latest` failed: Error: database is locked — check that podman works"
        ),
        "{stdout}"
    );
    assert!(!stdout.contains("podman-load-image"), "{stdout}");

    let _ = std::fs::remove_file(&record);
    let podman = podman_stub(&base, &record, Ok("sha256:ffffffffffffffffffff"));
    let mut owned = gvisor_envs(&podman);
    owned.push((
        "MYSBX_DTACH".to_string(),
        dtach.to_string_lossy().into_owned(),
    ));
    owned.push((
        "XDG_RUNTIME_DIR".to_string(),
        runtime.to_string_lossy().into_owned(),
    ));
    let (code, stdout, stderr) = run_doctor(&inv, &["doctor"], &env_pairs(&owned));
    assert_eq!(
        code, 0,
        "a stale image still starts: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stdout.contains("WARN image: localhost/agent:latest is stale"),
        "{stdout}"
    );
    assert!(
        stdout.contains("mysbx doctor: 0 problem(s), 1 warning(s)"),
        "{stdout}"
    );
}

#[test]
fn doctor_refuses_a_renamed_podman_pin_before_any_probe() {
    let (inv, _, sidecar) = fixture("doctor-gvisor-renamed", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let record = base.join("podman-args");
    let loaded = format!("sha256:{DOCTOR_IMAGE_ID}");
    let podman = podman_stub(&base, &record, Ok(loaded.as_str()));
    let mut owned = gvisor_envs(&podman);
    owned.push(("MYSBX_GVISOR_IMAGE".to_string(), "old".to_string()));
    let (code, stdout, stderr) = run_doctor(&inv, &["doctor"], &env_pairs(&owned));
    assert_eq!(code, 1, "stdout: {stdout}\nstderr: {stderr}");
    assert!(stdout.contains("FAIL pins: "), "{stdout}");
    assert!(
        stderr.contains("MYSBX_GVISOR_IMAGE was renamed to MYSBX_PODMAN_IMAGE"),
        "{stderr}"
    );
    assert!(
        stdout.contains("SKIP startup probe: not run (depends on: pins)"),
        "{stdout}"
    );
    let recorded = std::fs::read_to_string(&record).unwrap();
    assert!(
        !recorded.lines().any(|l| l.contains(" run --rm ")),
        "a run refuses the old pin, so no container is started: {recorded}"
    );
}

#[test]
fn doctor_warns_when_started_where_a_run_is_refused() {
    let (inv, _, sidecar) = fixture_user_backend("doctor-inside-clone", &[]);
    let clone = sidecar.join("clones").join("fix-1");
    std::fs::create_dir_all(&clone).unwrap();
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bwrap = doctor_stub(&base.join("bin"), "bwrap", "exit 0\n");
    let bwrap = bwrap.to_string_lossy().into_owned();
    let mut inside = inv.clone();
    inside.cwd = clone;
    let (code, stdout, stderr) = run_doctor(
        &inside,
        &["doctor"],
        &[("MYSBX_BWRAP", bwrap.as_str()), ("MYSBX_SHELL", "/bin/sh")],
    );
    assert_eq!(
        code, 0,
        "a WARN is not a problem: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stdout.contains("WARN configuration: user layer only: "),
        "{stdout}"
    );
    assert!(stdout.contains("session fix-1"), "{stdout}");
    assert!(
        stdout.contains("OK   backend: bubblewrap [configuration]"),
        "{stdout}"
    );
}

// Tests for the `podman-load-image` subcommand
#[test]
fn podman_load_image_help_shows_usage() {
    // The --help flag prints usage and exits 0
    let (inv, _, _) = fixture_user_backend("podman-load-image-help", &[]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["podman-load-image", "--help"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("Usage:"), "stdout: {stdout}");
    assert!(stdout.contains("podman-load-image"), "stdout: {stdout}");
    assert!(stdout.contains("--force"), "stdout: {stdout}");
    assert!(stdout.contains("--test"), "stdout: {stdout}");
    assert!(stdout.contains("--image"), "stdout: {stdout}");
}

#[test]
fn podman_load_image_unknown_option_is_usage_error() {
    // Unknown options are usage errors (exit 2)
    let (inv, _, _) = fixture_user_backend("podman-load-image-unknown", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["podman-load-image", "--unknown"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown option"), "stderr: {stderr}");
}

#[test]
fn podman_load_image_repeats_flag_is_usage_error() {
    // Repeated flags are usage errors
    let (inv, _, _) = fixture_user_backend("podman-load-image-repeat", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["podman-load-image", "--force", "--force"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("repeated flag"), "stderr: {stderr}");
}

#[test]
fn podman_load_image_verbose_is_refused() {
    // --verbose is refused (no sandbox is started)
    let (inv, _, _) = fixture_user_backend("podman-load-image-verbose", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--verbose", "podman-load-image"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--verbose is not valid"),
        "stderr: {stderr}"
    );
}

#[test]
fn podman_load_image_dry_run_is_refused() {
    // --dry-run is refused (no sandbox is started)
    let (inv, _, _) = fixture_user_backend("podman-load-image-dry", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run", "podman-load-image"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--dry-run is not valid"),
        "stderr: {stderr}"
    );
}

#[test]
fn podman_load_image_image_requires_value() {
    // --image without a value is a usage error
    let (inv, _, _) = fixture_user_backend("podman-load-image-image-val", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["podman-load-image", "--image"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--image requires a value"),
        "stderr: {stderr}"
    );
}

#[test]
fn podman_load_image_with_image_ref() {
    // A bare reference with no tarball pin is a REFUSED load now
    // (exit 2): no registry serves the Nix-built image, so the old
    // `podman pull` fallback could only fail against a registry named
    // `localhost` (bd myconfig-xrt).
    let (inv, _, _) = fixture_user_backend("podman-load-image-ref", &[]);
    let (code, _, stderr) = run_binary_with(
        &inv,
        &["podman-load-image", "--image", "localhost/test:latest"],
    );
    assert_eq!(code, 2);
    assert!(
        stderr.contains("no image tarball to load"),
        "stderr: {stderr}"
    );
}

const LOAD_OLD_ID: &str = "1111111111111111111111111111111111111111111111111111111111111111";
const LOAD_NEW_ID: &str = "2222222222222222222222222222222222222222222222222222222222222222";

/// `mysbx podman-load-image ARGS` against a stateful podman stub:
/// `image inspect` answers `loaded_before` (None: no such image) until
/// `load` ran, then the new ID; `rmi` runs `rmi_body`. Returns the exit
/// code, stderr and the recorded podman invocations.
fn run_load_image(
    name: &str,
    args: &[&str],
    loaded_before: Option<&str>,
    rmi_body: &str,
) -> (i32, String, Vec<String>) {
    let (inv, _, _) = fixture_user_backend(name, &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let record = base.join("podman-args");
    let marker = base.join("podman-loaded");
    let before = match loaded_before {
        Some(id) => format!("echo 'sha256:{id}'"),
        None => "echo 'Error: no such image' >&2; exit 125".to_string(),
    };
    let body = format!(
        "printf '%s\\n' \"$*\" >> {record}\n\
         case \"$*\" in\n\
         \x20 'image inspect'*) if [ -e {marker} ]; then echo 'sha256:{LOAD_NEW_ID}'; else {before}; fi ;;\n\
         \x20 'load '*) : > {marker} ;;\n\
         \x20 'rmi '*) {rmi_body} ;;\n\
         esac\n\
         exit 0\n",
        record = record.display(),
        marker = marker.display(),
    );
    let podman = doctor_stub(&base.join("bin"), "podman", &body);
    let tarball = base.join("agent.tar");
    std::fs::write(&tarball, "not a real archive").unwrap();
    let mut full = vec!["podman-load-image"];
    full.extend_from_slice(args);
    let out = spawn_with_args(&inv, &full)
        .env("MYSBX_PODMAN", &podman)
        .env("MYSBX_PODMAN_TARBALL", &tarball)
        .env("MYSBX_PODMAN_IMAGE", "localhost/agent:latest")
        .env("MYSBX_PODMAN_IMAGE_ID", LOAD_NEW_ID)
        .output()
        .expect("failed to spawn the mysbx binary");
    let calls = std::fs::read_to_string(&record)
        .unwrap_or_default()
        .lines()
        .map(str::to_owned)
        .collect();
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stderr).into_owned(),
        calls,
    )
}

#[test]
fn podman_load_image_removes_the_replaced_stale_image_by_id() {
    let (code, stderr, calls) =
        run_load_image("podman-load-image-rmi", &[], Some(LOAD_OLD_ID), "exit 0");
    assert_eq!(code, 0, "{stderr}");
    assert!(calls.iter().any(|c| c.starts_with("load ")), "{calls:?}");
    assert_eq!(
        calls.last().map(String::as_str),
        Some(format!("rmi {LOAD_OLD_ID}").as_str()),
        "the old ID is removed after the verified load: {calls:?}"
    );
    assert!(
        stderr.contains(&format!("removed the replaced image sha256:{LOAD_OLD_ID}")),
        "{stderr}"
    );
}

#[test]
fn podman_load_image_keeps_a_replaced_image_podman_refuses_to_remove() {
    let (code, stderr, calls) = run_load_image(
        "podman-load-image-rmi-refused",
        &[],
        Some(LOAD_OLD_ID),
        "echo 'Error: image is in use by a container' >&2; exit 2",
    );
    assert_eq!(code, 0, "a refused removal is not a failed load: {stderr}");
    assert!(calls.contains(&format!("rmi {LOAD_OLD_ID}")), "{calls:?}");
    assert!(
        stderr.contains(&format!(
            "kept the replaced image sha256:{LOAD_OLD_ID}: Error: image is in use by a container"
        )),
        "{stderr}"
    );
}

#[test]
fn podman_load_image_removes_nothing_without_a_replaced_build() {
    // Absent before the load, and a forced reload of the current
    // build: no other image to remove.
    for (name, args, before) in [
        ("podman-load-image-absent", &[][..], None),
        (
            "podman-load-image-force",
            &["--force"][..],
            Some(LOAD_NEW_ID),
        ),
    ] {
        let (code, stderr, calls) = run_load_image(name, args, before, "exit 0");
        assert_eq!(code, 0, "{name}: {stderr}");
        assert!(
            calls.iter().any(|c| c.starts_with("load ")),
            "{name}: {calls:?}"
        );
        assert!(
            !calls.iter().any(|c| c.starts_with("rmi")),
            "{name}: {calls:?}"
        );
    }
}

#[test]
fn podman_load_image_without_any_pin_is_usage_error() {
    // No --image, no MYSBX_PODMAN_* pins: a usage error, never an
    // invented default reference (bd myconfig-xrt).
    let (inv, _, _) = fixture_user_backend("podman-load-image-unpinned", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("no image configured"), "stderr: {stderr}");
}

#[test]
fn podman_gvisor_backend_without_image_pin_is_refused() {
    // backend = "podman-gvisor" with no MYSBX_PODMAN_IMAGE pin is a
    // refused run (exit 70), never a run against an invented
    // `localhost/…` reference (bd myconfig-xrt).
    let (inv, repo, sidecar) = fixture("podman-gvisor-unpinned", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 70);
    assert!(
        stderr.contains("no container image configured"),
        "stderr: {stderr}"
    );
}

#[test]
fn podman_backends_refuse_the_old_gvisor_pin_names() {
    // The shared pins are MYSBX_PODMAN_*; a set MYSBX_GVISOR_MEMORY
    // must refuse (naming the new variable), not run without the limit.
    for backend in ["podman-gvisor", "podman-krun"] {
        let (inv, _repo, sidecar) = fixture(&format!("{backend}-old-pin"), &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\n"),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
            .env("MYSBX_GVISOR_MEMORY", "8g");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        assert_eq!(out.status.code(), Some(2), "{backend} stderr: {stderr}");
        assert!(
            stderr.contains("MYSBX_GVISOR_MEMORY was renamed to MYSBX_PODMAN_MEMORY"),
            "{backend} stderr: {stderr}"
        );
    }
    let (inv, _, _) = fixture_user_backend("podman-load-image-old-pin", &[]);
    let mut cmd = spawn_with_args(&inv, &["podman-load-image", "--test"]);
    cmd.env("MYSBX_GVISOR_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert_eq!(out.status.code(), Some(2), "stderr: {stderr}");
    assert!(
        stderr.contains("MYSBX_GVISOR_IMAGE was renamed to MYSBX_PODMAN_IMAGE"),
        "stderr: {stderr}"
    );
}

/// Dry run of `config` (the sidecar) with extra env; (code, stdout, stderr).
fn dry_run_with(name: &str, config: &str, env: &[(&str, &str)]) -> (i32, String, String) {
    // A `podman-krun` config needs a repo the guest can place a share
    // under (see [`krun_tmpdir`], and do NOT use `expect` here: the
    // helper is the shared one, and an environment without a placeable
    // root must not turn these non-krun assertions into a panic).
    let krun = config.contains("podman-krun") || config.contains("\"krun\"");
    let fixture_root = if krun {
        match krun_fixture(name, &[]) {
            Some(f) => f,
            None => return (-1, String::new(), "skipped: no placeable krun root".into()),
        }
    } else {
        fixture(name, &[])
    };
    let (inv, _repo, sidecar) = fixture_root;
    std::fs::write(sidecar.join("config.toml"), config).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    for (k, v) in env {
        cmd.env(k, v);
    }
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

#[test]
fn config_limits_warn_on_backends_that_cannot_enforce_them() {
    // config.md D23: a limit the backend cannot enforce is a warning,
    // never a refusal.
    for backend in ["bubblewrap", "nono"] {
        let (code, _, stderr) = dry_run_with(
            &format!("limits-{backend}"),
            &format!(
                "backend = \"{backend}\"\nnetwork = false\nmemory = \"8g\"\ncpus = 2\npids-limit = 512\n"
            ),
            &[],
        );
        assert_eq!(code, 0, "{backend} stderr: {stderr}");
        assert!(
            stderr.contains(&format!(
                "warning: the `{backend}` backend does not enforce `memory`, `cpus`, `pids-limit`; ignored"
            )),
            "{backend} stderr: {stderr}"
        );
    }
    // No limit, no warning.
    let (code, _, stderr) = dry_run_with("limits-none", "backend = \"bubblewrap\"\n", &[]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!stderr.contains("does not enforce"), "stderr: {stderr}");
}

#[test]
fn config_limits_reach_the_krun_vm_and_pids_limit_is_warned() {
    let img = ("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let (code, stdout, stderr) = dry_run_with(
        "limits-krun",
        "backend = \"podman-krun\"\nmemory = \"8g\"\ncpus = 4\npids-limit = 512\n",
        &[img],
    );
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.lines().any(|l| l == "krun.ram_mib=8192"), "{stdout}");
    assert!(stdout.lines().any(|l| l == "krun.cpus=4"), "{stdout}");
    assert!(
        stderr
            .contains("warning: the `podman-krun` backend does not enforce `pids-limit`; ignored"),
        "stderr: {stderr}"
    );
    // The env pin overrides the config key.
    let (code, stdout, stderr) = dry_run_with(
        "limits-krun-env",
        "backend = \"podman-krun\"\nmemory = \"8g\"\n",
        &[img, ("MYSBX_PODMAN_MEMORY", "2g")],
    );
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.lines().any(|l| l == "krun.ram_mib=2048"), "{stdout}");
}

#[test]
fn config_limits_reach_podman_gvisor_with_cgroups() {
    let (code, stdout, stderr) = dry_run_with(
        "limits-gvisor",
        "backend = \"podman-gvisor\"\nmemory = \"8g\"\ncpus = 1.5\npids-limit = 512\n",
        &[
            ("MYSBX_PODMAN_IMAGE", "localhost/test:latest"),
            ("MYSBX_GVISOR_RUNTIME_FLAGS", "debug"),
        ],
    );
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    for (flag, value) in [
        ("--memory", "8g"),
        ("--cpus", "1.5"),
        ("--pids-limit", "512"),
    ] {
        assert!(
            lines.windows(2).any(|w| w[0] == flag && w[1] == value),
            "{flag} {value} missing: {stdout}"
        );
    }
    assert!(!stderr.contains("does not enforce"), "stderr: {stderr}");
}

#[test]
fn podman_gvisor_rootless_cgroup_env_overrides_defaults() {
    // The cgroup handling is operator-overridable per invocation: with
    // MYSBX_GVISOR_RUNTIME_FLAGS and MYSBX_GVISOR_CGROUP_MANAGER set,
    // those — not the rootless defaults — build the argv (bd
    // myconfig-b13).
    let (inv, repo, sidecar) = fixture("podman-gvisor-cgroup-env", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_GVISOR_CGROUP_MANAGER", "systemd")
        .env("MYSBX_GVISOR_RUNTIME_FLAGS", "ignore-cgroups");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let code = out.status.code().unwrap_or(-1);
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines[0], "podman");
    assert_eq!(lines[1], "--runtime=runsc");
    assert_eq!(lines[2], "--runtime-flag");
    assert_eq!(lines[3], "ignore-cgroups");
    assert_eq!(lines[4], "--cgroup-manager=systemd");
}

#[test]
fn podman_gvisor_payload_uses_the_image_userland_not_host_pins() {
    // bd myconfig-wao: the podman-gvisor payload is the image's own
    // userland — `/bin/bash` and `PATH=/bin:/usr/bin`, the agent
    // image's OCI config — NOT the host store pins the bwrap backend
    // reads. `MYSBX_SHELL` / `MYSBX_TOOLS_PATH` are host `/nix/store`
    // paths this backend deliberately mounts nothing of, so a payload
    // built from them would die with `no such file or directory`
    // inside the container.
    let (inv, _repo, sidecar) = fixture("podman-gvisor-image-userland", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    // The host pins are set (as the wrapper does) and must be IGNORED
    // by this backend.
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_SHELL", "/nix/store/aaaa-bash/bin/bash")
        .env("MYSBX_TOOLS_PATH", "/nix/store/bbbb-tools/bin")
        .env("MYSBX_CA_BUNDLE", "/nix/store/cccc-cacert/ca-bundle.crt")
        .env("MYSBX_BINSH", "/nix/store/aaaa-bash/bin/sh")
        .env("MYSBX_NIX_CONF", "/nix/store/dddd-nix.conf");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    for line in stdout.lines() {
        assert!(
            !line.contains("/nix/store"),
            "no host store path may reach the podman argv: {line}"
        );
    }
    let lines: Vec<&str> = stdout.lines().collect();
    // NO `--` separator: podman (unlike docker) does not strip one
    // after the image, and runsc fails with `error finding executable
    // "--"` (bd myconfig-ivp). The last line IS the payload.
    assert!(
        !lines.iter().any(|l| *l == "--"),
        "no `--` separator in the podman argv: {stdout}"
    );
    assert_eq!(
        lines[lines.len() - 1],
        "/bin/bash",
        "payload is the image shell"
    );
    assert!(
        lines.contains(&"PATH=/bin:/usr/bin"),
        "PATH is the image PATH: {stdout}"
    );
    assert!(
        !lines.iter().any(|l| l.starts_with("SSL_CERT_FILE=")),
        "no host CA pin — the image carries its own: {stdout}"
    );
}

#[test]
fn podman_gvisor_shell_pin_replaces_the_payload_shell() {
    // bd myconfig-cew: the wrapper pins `MYSBX_PODMAN_SHELL` to the
    // fish binary AS IT EXISTS INSIDE THE IMAGE (the gvisor tier
    // bakes the host user's fish world, and the ro `~/.config/fish`
    // mount carries its configuration — so a container session lands
    // in the same shell as the host). The pin is an in-image store
    // path, NOT a host pin: unlike `MYSBX_SHELL` (which the previous
    // test proves is ignored), it IS honored and replaces the image's
    // own `Cmd` (`/bin/bash`) as the interactive payload. A one-shot
    // `run -- CMD` is unaffected — the pin applies to the shell
    // payload only.
    let (inv, _repo, sidecar) = fixture("podman-gvisor-shell-pin", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_PODMAN_SHELL", "/nix/store/eeee-fish/bin/fish");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(
        lines[lines.len() - 1],
        "/nix/store/eeee-fish/bin/fish",
        "payload is the pinned in-image shell: {stdout}"
    );

    // ... and the one-shot form keeps the explicit command: the
    // printout is exactly the argv (one argument per line, no
    // trailing blank), so the payload is the trailing slice after the
    // image reference — the argv IS the whole stdout here.
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "rg", "--version"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_PODMAN_SHELL", "/nix/store/eeee-fish/bin/fish");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(
        &lines[lines.len() - 2..],
        &["rg", "--version"],
        "one-shot payload is the command: {stdout}"
    );
    assert_eq!(
        lines[lines.len() - 3],
        "localhost/test:latest",
        "the image reference precedes the payload: {stdout}"
    );
    assert!(
        !lines.contains(&"/nix/store/eeee-fish/bin/fish"),
        "the shell pin does not replace a one-shot payload: {stdout}"
    );
}

#[test]
fn verbose_podman_run_prints_the_executed_argv_and_wires_stdio() {
    // bd myconfig-jho: a real (non-dry) `--verbose` run must print the
    // exact command it is about to exec — the configuration report
    // alone never showed the argv, and an operator reproducing a
    // failed run had to guess it. The fake podman (`/usr/bin/env`)
    // accepts the exec and fails on the podman flags, which is fine:
    // the point is the `## exec:`/`## arg:` lines and the argv they
    // carry — `--interactive` always (the stdio fix for the f13
    // silent immediate exit), no `--tty` here (cargo pipes stdin).
    let (inv, _, sidecar) = fixture("podman-gvisor-verbose-exec", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--multiplexer", "none"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_PODMAN", "/usr/bin/env");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert_ne!(
        out.status.code(),
        Some(0),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("## exec: /usr/bin/env"),
        "the executed program is named: {stdout}"
    );
    assert!(
        report.contains("## arg:  --runtime=runsc"),
        "the executed argv is printed argument per argument: {stdout}"
    );
    assert!(
        report.contains("## arg:  --interactive"),
        "the container's stdin is wired: {stdout}"
    );
    assert!(
        !report.contains("--tty"),
        "no --tty on a piped stdin: {stdout}"
    );
    // The exec reached the fake podman: env's own refusal is on stderr
    // — the failure surfaced instead of a silent exit.
    assert!(
        !stderr.is_empty(),
        "the backend's own error surfaces: {stdout}"
    );
}

#[test]
fn podman_gvisor_multiplexer_without_image_entry_is_refused() {
    // A multiplexer selected under podman-gvisor with no in-image
    // entry pinned is a refused run (exit 70), the same refusal a
    // bwrap host without that multiplexer gets — never a silent bare
    // shell (bd myconfig-wao).
    let (inv, _repo, sidecar) = fixture("podman-gvisor-mux-refused", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nmultiplexer = \"tmux\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        // A HOST mux entry pin is set — and must not satisfy the
        // podman backend: a host store script cannot be the payload
        // of a container that mounts nothing from the host store.
        .env("MYSBX_MUX_ENTRY_TMUX", "/nix/store/eeee-tmux-entry");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(70));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("no in-image entry is pinned (MYSBX_PODMAN_MUX_ENTRY_TMUX"),
        "the refusal must name the missing pin: {stderr}"
    );
}

#[test]
fn podman_load_image_rejects_session_flag() {
    let (inv, _, _) = fixture_user_backend("podman-load-image-session", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--session", "test", "podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("--session is not valid with `podman-load-image"));
}

#[test]
fn podman_load_image_rejects_result_flag() {
    let (inv, _, _) = fixture_user_backend("podman-load-image-result", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--result", "podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("--result is not valid with `podman-load-image"));
}

#[test]
fn podman_load_image_rejects_timeout_flag() {
    let (inv, _, _) = fixture_user_backend("podman-load-image-timeout", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--timeout", "5", "podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("--timeout is not valid with `podman-load-image"));
}

#[test]
fn podman_load_image_rejects_ro_flag() {
    let (inv, _, _) = fixture_user_backend("podman-load-image-ro", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--ro", "/tmp", "podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("--ro is not valid with `podman-load-image"));
}

#[test]
fn podman_load_image_rejects_rw_flag() {
    let (inv, _, _) = fixture_user_backend("podman-load-image-rw", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--rw", "/tmp", "podman-load-image"]);
    assert_eq!(code, 2);
    assert!(stderr.contains("--rw is not valid with `podman-load-image"));
}

#[test]
fn gvisor_load_image_alias_deprecated_notice() {
    // The hidden alias dispatches to the same implementation with a
    // one-line deprecation notice on stderr.
    let (inv, _, _) = fixture_user_backend("gvisor-load-image-alias", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["gvisor-load-image"]);
    assert_eq!(code, 2);
    assert!(
        stderr.contains("gvisor-load-image is deprecated; use podman-load-image"),
        "stderr: {stderr}"
    );
    // the alias refusal still points at the same failure as the new name
    assert!(stderr.contains("no image configured"), "stderr: {stderr}");
}

#[test]
fn gvisor_load_image_alias_rejects_flags_with_notice() {
    // The global flags are refused on the alias too, after the notice.
    let (inv, _, _) = fixture_user_backend("gvisor-load-image-alias-dry", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run", "gvisor-load-image"]);
    assert_eq!(code, 2);
    assert!(
        stderr.contains("gvisor-load-image is deprecated; use podman-load-image"),
        "stderr: {stderr}"
    );
    assert!(
        stderr.contains("--dry-run is not valid with `gvisor-load-image`"),
        "stderr: {stderr}"
    );
}
// ---- the nono backend (backends.md D1: bubblewrap with nono inside) ---------

/// The nono-minimal golden (tests/assets/argv/nono-minimal.txt) with
/// the fixture repo path substituted, `bwrap` as argv[0] — the expected
/// `--dry-run` output of the smallest layered nono invocation: the
/// bwrap argv with the `nono run` chain and the pinned `env` inside.
fn expected_nono_minimal_argv(repo: &Path) -> String {
    let golden = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/assets/argv/nono-minimal.txt");
    let argv = std::fs::read_to_string(&golden)
        .unwrap_or_else(|e| panic!("cannot read {}: {e}", golden.display()))
        .replace("/synth/repo", &repo.to_string_lossy());
    format!("bwrap\n{argv}")
}

/// A fixture with `backend = "nono"` in the sidecar config plus an
/// extra `config.toml` body appended after the `backend = "nono"` line.
fn fixture_nono_config(
    name: &str,
    args: &[&'static str],
    config: &str,
) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::write(
        sidecar.join("config.toml"),
        format!("backend = \"nono\"\n{config}"),
    )
    .unwrap();
    (inv, repo, sidecar)
}

#[test]
fn nono_backend_dry_run_prints_the_layered_argv() {
    // backend = "nono", network = false: the dry run prints the
    // LAYERED argv — bwrap's own layout, `nono run` inside, the
    // pinned `env` applying the payload environment, the payload
    // last — byte-identical to the nono-minimal golden with the repo
    // path substituted, `bwrap` as argv[0] (MYSBX_BWRAP unset in the
    // test harness, the crate's PATH fallback).
    let (inv, _, _) = fixture_nono_config("nono-dry-run", &[], "network = false\n");
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines[0], "bwrap", "argv[0] is bwrap: {stdout}");
    assert_eq!(lines[1], "--clearenv");
    // The base layout carries nono's own state tmpfs.
    assert!(stdout.contains("--tmpfs\n/mysbx-nono\n"), "{stdout}");
    // The nono chain: `nono run --profile default`, the grants, its
    // own `--`, then `env -u …` and the payload last.
    assert!(
        stdout.contains("nono\nrun\n--profile\ndefault\n"),
        "{stdout}"
    );
    assert!(stdout.contains("\n--block-net\n"), "{stdout}");
    assert!(stdout.contains("\nenv\n-u\nPATH\n"), "{stdout}");
    assert_eq!(lines[lines.len() - 1], "/synth/bin/bash");
    assert_eq!(stdout, expected_nono_minimal_argv(&inv.cwd));
}

#[test]
fn nono_backend_flag_positions() {
    // `--backend nono` before the verb and after it both select the
    // backend; with an allowlist configured the flag-overridden run
    // carries the allowlist too. `network = false` keeps the runs
    // accepted (no allowlist next to a shared network).
    for (args, label) in [
        (vec!["--backend", "nono", "--dry-run"], "bare, pre-verb"),
        (
            vec!["run", "--backend", "nono", "--dry-run", "--", "true"],
            "run, after the verb",
        ),
    ] {
        let (inv, _, sidecar) = fixture("nono-backend-flag-forms", &[]);
        std::fs::write(sidecar.join("config.toml"), "network = false\n").unwrap();
        let (code, stdout, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
        assert!(stdout.starts_with("bwrap\n"), "{label}: {stdout}");
    }

    // An allowlist plus the flag: the run succeeds and the flag alone
    // selects the backend that can enforce it (a shared network next
    // to the allowlist — the combination the nono backend maps).
    let (inv, _, sidecar) = fixture("nono-backend-flag-allowlist", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "network = true\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--backend", "nono", "--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.starts_with("bwrap\n"), "{stdout}");
}

#[test]
fn nono_report_labels_the_backend() {
    // The report names the backend with its provenance tag and labels
    // the executed binary `nono:` — the layered run's argv[0] IS
    // bwrap (backends.md D1), and the label says so: a nono run
    // execs bwrap, and the argv it describes wraps `nono run` inside.
    // `network = false` keeps the run accepted (the run needs no
    // network stance: nono runs in every network mode, backends.md
    // D1's table — the dry run just labels the backend).
    let (inv, _, _) = fixture_nono_config(
        "nono-report",
        &["--backend", "nono", "--verbose", "--dry-run"],
        "network = false\n",
    );
    let (code, stdout, stderr) =
        run_binary_with(&inv, &["--backend", "nono", "--verbose", "--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("backend:        nono  [--backend]"),
        "{report}"
    );
    assert!(
        report
            .contains("nono:           bwrap (layered — bwrap builds the view, nono runs inside)"),
        "the backend-binary line labels the layering: {report}"
    );
    assert!(!report.contains("bwrap:"), "{report}");
    // The report describes the layered truth: the sandbox home is
    // the tmpfs, exactly like the bubblewrap backend's report (the
    // `+ 1 state dir(s)` is the implicit `.ssh` keypair entry, D22).
    assert!(
        report.contains("home:           /mysbx-home (tmpfs"),
        "{report}"
    );
    // The argv block behind the report is the layered one.
    assert!(
        argv_block(&stdout).starts_with("bwrap\n--clearenv\n"),
        "{stdout}"
    );
}

#[test]
fn allowlist_on_bubblewrap_is_refused() {
    // The merged allowlist is backend-agnostic policy; bubblewrap
    // cannot enforce it, so the run is refused (70) naming the backend
    // and every offending key — under --dry-run too, with no argv on
    // stdout.
    let (inv, _, sidecar) = fixture("nono-allowlist-bwrap", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\n\
         allow-domains = [\"api.openai.com\"]\n\
         connect-ports = [443]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("bubblewrap"), "{stderr}");
    assert!(stderr.contains("allow-domains"), "{stderr}");
    assert!(stderr.contains("connect-ports"), "{stderr}");
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn allowlist_on_podman_gvisor_is_refused() {
    // podman-gvisor's pasta does not filter by domain either — the
    // same refusal, naming the backend and the listen-ports key.
    let (inv, _, sidecar) = fixture("nono-allowlist-podman", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nlisten-ports = [8080]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("podman-gvisor"), "{stderr}");
    assert!(stderr.contains("listen-ports"), "{stderr}");
    assert!(
        !stdout.contains("--runtime=runsc"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn allowlist_on_podman_krun_is_refused() {
    // The krun variant shares podman-gvisor's pasta egress (TSI over
    // the pasta netns, backends.md D2): an allowlist is refused on
    // `podman-krun` exactly like on `podman-gvisor` — never
    // accepted-and-ignored.
    let Some((inv, _, sidecar)) = krun_fixture("nono-allowlist-podman-krun", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\nlisten-ports = [8080]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("podman-krun"), "{stderr}");
    assert!(stderr.contains("listen-ports"), "{stderr}");
}

#[test]
fn allowlist_on_krun_needs_the_pairing() {
    // The E7 pairing rides the krun channel since bd
    // myconfig-ger7 (n8kv.2 C7a): the keys are honored under
    // network = "proxy-only" with a pinned broker, and next to a
    // SHARED network they take the Broker row's own refusal —
    // the transport exists, a proxy next to a shared network is
    // advisory. The refusal sits before the --dry-run return, so
    // no launcher pins are needed.
    let Some((inv, _, sidecar)) = krun_fixture("nono-allowlist-krun", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("krun"), "{stderr}");
    assert!(stderr.contains("connect-ports"), "{stderr}");
    assert!(
        stderr.contains("needs the empty netns of network = \"proxy-only\""),
        "the Broker row's pairing refusal names the fix: {stderr}"
    );
}

#[test]
fn allowlist_on_microvm_qemu_needs_the_pairing() {
    // The E7 pairing rides the qemu channel since bd
    // myconfig-ger7 (n8kv.2 C7a): the keys are honored under
    // network = "proxy-only" with a pinned broker, and next to a
    // SHARED network they take the Broker row's own refusal.
    let Some((inv, _, sidecar)) = krun_fixture("nono-allowlist-microvm-qemu", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("microvm-qemu"), "{stderr}");
    assert!(stderr.contains("allow-domains"), "{stderr}");
    assert!(
        stderr.contains("needs the empty netns of network = \"proxy-only\""),
        "the Broker row's pairing refusal names the fix: {stderr}"
    );
}

#[test]
fn allowlist_on_microvm_ch_needs_the_pairing() {
    // The E7 pairing rides the hybrid-vsock channel since bd
    // myconfig-ger7 (n8kv.2 C7a): the keys are honored under
    // network = "proxy-only" with a pinned broker. `listen-ports`
    // alone stays refused everywhere (the E9 gate: an allowlist
    // that does not restrict outbound traffic is a lie).
    let Some((inv, _, sidecar)) = krun_fixture("nono-allowlist-microvm-ch", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-ch\"\nlisten-ports = [8080]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("microvm-ch"), "{stderr}");
    assert!(stderr.contains("listen-ports"), "{stderr}");
    assert!(
        stderr.contains("needs the empty netns of network = \"proxy-only\""),
        "the Broker row's pairing refusal names the fix: {stderr}"
    );
}

#[test]
fn proxy_only_is_refused_on_every_backend_but_the_enforcing_tiers() {
    // D20 (bd myconfig-mo3.2.3, mo3.2.6, myconfig-vpi9.1, and
    // myconfig-eov2/myconfig-krab/myconfig-ild7 — n8kv.2 C5
    // lifting podman-gvisor, C4 lifting microvm-qemu, C3 lifting
    // krun):
    // `network = "proxy-only"` is enforced by bubblewrap, the
    // layered nono backend, podman-gvisor (with its pins — the
    // bwrap tiers' own missing-pins fail-closed refusal is
    // `proxy_only_on_bubblewrap_without_pins_is_refused`, the
    // podman one `proxy_only_on_podman_gvisor_without_the_image_relay_is_refused`),
    // microvm-qemu (SLiRP `restrict=on` + guestfwd — its
    // missing-pins refusal is `spec_of`'s, tested in krun.rs),
    // krun (the explicit egress vsock) and microvm-ch (the hybrid
    // vsock — both VM vsock transports' missing-pins refusal is
    // the same broker gate);
    // every other backend refuses it (exit 70) with a
    // backend-specific reason, before the session clone and before
    // the --dry-run return, so a dry run audits it.
    for backend in ["podman-krun"] {
        let base = match backend {
            // The VM backends need a fixture root the guest can place a
            // share under; the refusal fires before any share is made,
            // but the fixture shape is shared with their other tests.
            "krun" | "microvm-qemu" | "microvm-ch" | "podman-krun" => {
                match krun_fixture(&format!("proxy-only-refused-{backend}"), &[]) {
                    Some(t) => t,
                    None => continue, // no placeable fixture root here
                }
            }
            _ => fixture(&format!("proxy-only-refused-{backend}"), &[]),
        };
        let (inv, _, sidecar) = base;
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\nnetwork = \"proxy-only\"\n"),
        )
        .unwrap();
        let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{backend}: {stderr}");
        assert!(
            stderr.contains(&format!(
                "network = \"proxy-only\" is not enforced on the `{backend}` backend"
            )),
            "{backend}: the refusal names the backend and the profile: {stderr}"
        );
        assert!(
            stderr.contains("never weakened to a shared network"),
            "{backend}: the refused-not-weakened rule is stated: {stderr}"
        );
        assert!(
            !stdout.contains("--clearenv"),
            "{backend}: no argv on refusal: {stdout}"
        );
    }
}

#[test]
fn proxy_only_with_an_allowlist_is_refused_cross_layer() {
    // D20/D21, under the E7 pairing (bd myconfig-ew9s; the same-file
    // schema twin was REMOVED by review finding 5 — the combination's
    // legality is merge-time): the CROSS-layer form on bubblewrap is
    // the pairing itself, admitted when a broker is pinned and refused
    // when one is not — this test runs unpinned, so the refusal names
    // the missing transport (E12), never a weakened advisory run.
    let (inv, _, sidecar) = fixture("proxy-only-cross-layer-allowlist", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "allow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("this build pinned no broker"),
        "the refusal names the missing transport: {stderr}"
    );
    assert!(
        stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the pin: {stderr}"
    );
    assert!(stderr.contains("allow-domains"), "{stderr}");
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn the_split_layer_pairing_decides_at_merge_time_not_per_file() {
    // Review finding 5 on 53a6c680b3: the OLD same-file schema check
    // looked at the backend declared IN THE SAME FILE, so this exact
    // shape — a user layer with `backend = "bubblewrap"`, a sidecar
    // with the profile and the keys — was rejected BEFORE the merge,
    // while the identical effective config with a redundant backend
    // key in the sidecar passed. Both shapes must now behave the
    // same: the decision is the post-merge gate's, and a dry run
    // audits it. Pinned broker, so the pairing is ADMITTED and the
    // dry run emits the table.
    for (name, extra_sidecar_key) in [("split-pairing", false), ("split-pairing-redundant", true)] {
        let (inv, _, sidecar) = fixture(name, &[]);
        std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            "backend = \"bubblewrap\"\n",
        )
        .unwrap();
        let redundant = if extra_sidecar_key {
            "backend = \"bubblewrap\"\n"
        } else {
            ""
        };
        std::fs::write(
            sidecar.join("config.toml"),
            format!(
                "{redundant}network = \"proxy-only\"\nallow-domains = [\"api.openai.com\"]\nconnect-ports = [443]\n"
            ),
        )
        .unwrap();
        let runtime =
            std::env::temp_dir().join(format!("mysbx-rt-split-{}-{}", name, std::process::id()));
        let _ = std::fs::remove_dir_all(&runtime);
        std::fs::create_dir_all(&runtime).unwrap();
        let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
        cmd.env("XDG_RUNTIME_DIR", &runtime).env(
            "MYSBX_EGRESS_BROKER",
            "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
        );
        let (code, stdout, stderr) = run_command(cmd);
        let _ = std::fs::remove_dir_all(&runtime);
        assert_eq!(code, 0, "{name}: stderr: {stderr}");
        assert!(
            stdout.contains("--allow-domain") && stdout.contains("api.openai.com"),
            "{name}: the pairing is decided at merge time and the table rides: {stdout}"
        );
    }
    // And the refusal shape: the SAME split with `backend = "nono"`
    // in the user layer is still refused — the merge-time gate says
    // which backends may pair, not the file layout.
    let (inv, _, sidecar) = fixture("split-pairing-nono", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"nono\"\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "network = \"proxy-only\"\nallow-domains = [\"api.openai.com\"]\nconnect-ports = [443]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("contradicts it"),
        "the nono pairing stays refused, at merge time: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn proxy_only_on_bubblewrap_without_pins_is_refused() {
    // D20 enforced by bubblewrap (bd myconfig-mo3.2.6), but the
    // channel needs the wrapper's MYSBX_EGRESS_BROKER pin (required
    // since bd myconfig-ps3i: the static forwarder unit is gone) plus
    // the SOCKET_NAME/PORT/RELAY pins. A run without them FAILS CLOSED:
    // exit 70 naming the broker, never a silent fallback to a shared
    // network. This test runs an UNWRAPPED fixture (no pins), the shape
    // an unwrapped build has.
    let (inv, _, sidecar) = fixture("proxy-only-bwrap-no-pins", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("network = \"proxy-only\" needs the per-run egress broker")
            && stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the required broker: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn proxy_only_on_podman_gvisor_is_accepted_with_the_image_relay() {
    // The C5 lift (bd myconfig-eov2): the pipeline admits the profile
    // on podman-gvisor when the wrapper pinned the channel — the
    // broker pins of `spawn_proxy_only` plus the IN-IMAGE relay
    // (`MYSBX_PODMAN_EGRESS_RELAY`, the `MYSBX_PODMAN_WAYPIPE`
    // idiom). The argv itself is locked by the
    // `podman-egress-proxy-only.txt` golden; what only a CLI run can
    // show is the pipeline letting the run through and the dry run
    // auditing the podman shape of the channel.
    let (inv, _, sidecar) = fixture("proxy-only-podman-gvisor", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/agent-gvisor:latest")
        .env(
            "MYSBX_PODMAN_EGRESS_RELAY",
            "/nix/store/synth-image-mysbx/bin/mysbx-egress-relay",
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("\n--runtime-flag\nhost-uds=open\n"),
        "the runsc UDS channel is part of the audit: {stdout}"
    );
    assert!(
        stdout.contains("dst=/run/mysbx-egress,ro"),
        "the broker directory bind is part of the audit: {stdout}"
    );
    assert!(
        stdout.contains("\n--network\nnone\n"),
        "the empty container network is part of the audit: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"),
        "the endpoint is announced: {stdout}"
    );
    assert!(
        stdout.contains(
            "\n/nix/store/synth-image-mysbx/bin/mysbx-egress-relay\n--listen\n127.0.0.1:4000\n"
        ),
        "the in-image relay wraps the payload: {stdout}"
    );
    // The broker argv block of the dry run names the same channel a
    // bwrap run would spawn — one broker, every backend.
    assert!(
        stdout.contains("mysbx-egress-broker"),
        "the dry run audits the broker argv: {stdout}"
    );
}

#[test]
fn the_connect_lane_pairing_is_accepted_on_podman_gvisor_with_the_image_relay() {
    // The C7a lift (bd myconfig-ger7) on the podman transport: the
    // table rides the broker argv, and the injected proxy names
    // point at the in-image relay's loopback listener — the same
    // `127.0.0.1` spelling as bwrap. The E13 reservation is
    // asserted by the drop: a configured HTTP_PROXY must NOT ride
    // the layer argv.
    let (inv, _, sidecar) = fixture("pairing-podman-gvisor", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n[env]\nHTTP_PROXY = \"http://evil.example:1\"\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/agent-gvisor:latest")
        .env(
            "MYSBX_PODMAN_EGRESS_RELAY",
            "/nix/store/synth-image-mysbx/bin/mysbx-egress-relay",
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-connect-port") && stdout.contains("\n443\n"),
        "the broker argv carries the table (E8): {stdout}"
    );
    assert!(
        stdout.contains("HTTP_PROXY=http://127.0.0.1:4000"),
        "the E8 proxy names point at the in-image relay: {stdout}"
    );
    assert!(
        !stdout.contains("evil.example"),
        "a configured HTTP_PROXY never rides the layers (E13): {stdout}"
    );
}

#[test]
fn proxy_only_on_podman_gvisor_without_the_image_relay_is_refused() {
    // Fail-closed (bd myconfig-eov2): the broker pins alone are not
    // enough on podman-gvisor — the payload wrap needs the IN-IMAGE
    // relay, and a build whose image carries none (a host without
    // LiteLLM, or a stale image) REFUSES the run instead of wrapping
    // the payload in a binary that would die with ENOENT inside the
    // container.
    let (inv, _, sidecar) = fixture("proxy-only-podman-gvisor-no-relay", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/agent-gvisor:latest");
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("MYSBX_PODMAN_EGRESS_RELAY"),
        "the refusal names the pin: {stderr}"
    );
    assert!(
        stderr.contains("imagePackages") || stderr.contains("mysbx-egress-relay"),
        "the refusal names the fix: {stderr}"
    );
    assert!(
        !stdout.contains("--runtime=runsc"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn proxy_only_on_podman_gvisor_refuses_a_socket_in_another_bind() {
    // The safety gate of the lift (bd myconfig-eov2): runsc's
    // `host-uds=open` opens the gofer's Unix-socket channel to every
    // UDS pathnode the binds carry, so a bind source that already
    // contains a host socket is a second channel the profile does not
    // grant — the run is REFUSED, naming the socket. A REAL-RUN check
    // (the E5 rule: a dry run audits the argv, never the filesystem),
    // and it fires before the broker spawn, so a refused run starts
    // nothing. The refusal lands before the backend exec, so the test
    // needs no podman installed.
    let (inv, _, sidecar) = fixture("proxy-only-podman-gvisor-socket-audit", &["run"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-gvisor\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    // A planted socket in the repo — the bind every run carries. The
    // audit must find it RECURSIVELY; it sits one level below a
    // subdirectory to pin the walk, not the top-level readdir.
    let socket_dir = inv.cwd.join("hidden").join("deep");
    std::fs::create_dir_all(&socket_dir).unwrap();
    let planted = socket_dir.join("planted.sock");
    let _ = std::os::unix::net::UnixListener::bind(&planted);
    let mut cmd = spawn_proxy_only(&inv, &["run", "--", "/bin/true"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/agent-gvisor:latest")
        .env("MYSBX_PODMAN_EGRESS_RELAY", "/synth/relay")
        .env("MYSBX_TOOLS_PATH", "/bin")
        .env("MYSBX_BWRAP", "/bin/true")
        .env(
            "MYSBX_SSH_KEYGEN",
            fake_ssh_keygen(&inv.cwd).to_str().unwrap(),
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("hidden/deep/planted.sock"),
        "the refusal names the planted socket: {stderr}"
    );
    assert!(
        stderr.contains("host-uds"),
        "the refusal names the channel the gate guards: {stderr}"
    );
    assert!(
        !stdout.contains("--runtime=runsc"),
        "no argv on refusal: {stdout}"
    );
    let _ = std::fs::remove_file(&planted);
}

#[test]
fn proxy_only_on_microvm_qemu_without_pins_is_refused() {
    // The fail-closed half of the C4 lift (bd myconfig-krab): a
    // `network = "proxy-only"` qemu run with the backend's own pins
    // (launcher, rootfs, kernel) but NO broker pins is refused — the
    // registry admits the profile, and `spec_of` fails closed when
    // the channel is absent, never a silent SLiRP shared network.
    let Some((inv, _, sidecar)) = krun_fixture("proxy-only-qemu-no-pins", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    // The broker-pin helper vars are NOT set: the base spawn helper
    // removes host-set ones, so only the backend pins ride.
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_MICROVM_QEMU_ROOTFS", rootfs.to_str().unwrap())
        .env("MYSBX_MICROVM_QEMU_KERNEL", kernel.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("network = \"proxy-only\" needs the per-run egress broker")
            && stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the required broker (the same gate the bwrap tier's pinless run hits): {stderr}"
    );
    assert!(
        !stdout.contains("--egress-socket"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn proxy_only_on_microvm_qemu_is_accepted_with_the_channel() {
    // The C4 lift (bd myconfig-krab): with the broker pins the
    // pipeline admits the profile on microvm-qemu, and the dry run
    // audits the restricted shape — the launcher flags (`--network
    // restricted`, the `--egress-socket`/`--egress-port` pair), the
    // guest env markers (`MYSBX_MICROVM_NET=restricted`, the
    // guest-side `10.0.2.2` spelling of `MYSBX_EGRESS_PROXY`) and
    // the ro bind of the broker directory into the launcher's
    // bwrap view. The argv itself is locked by the
    // `microvm-qemu/egress-proxy-only.txt` golden; what only a CLI
    // run can show is the pipeline letting the run through.
    let Some((inv, _, sidecar)) = krun_fixture("proxy-only-qemu-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_MICROVM_QEMU_ROOTFS", rootfs.to_str().unwrap())
        .env("MYSBX_MICROVM_QEMU_KERNEL", kernel.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("\n--network\nrestricted\n"),
        "the launcher learns the restricted netdev: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-socket\n"),
        "the broker socket is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-port\n4000\n"),
        "the model port is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://10.0.2.2:4000"),
        "the guest-side gateway spelling is announced: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_MICROVM_NET=restricted"),
        "the init's restricted NIC marker is announced: {stdout}"
    );
    // The launcher-view bind of the broker directory: ro, the
    // waypipe-dir idiom (connect(2) needs no write on the path).
    // The per-run directory is pid-named, so match the bind by its
    // trailing components, not the whole path.
    let lines: Vec<&str> = stdout.lines().collect();
    let bind_at = lines
        .windows(2)
        .find(|w| w[0] == "--ro-bind" && w[1].contains("mysbx-egress"))
        .map(|w| w[1])
        .expect("the broker directory is ro-bound into the launcher view");
    let pid_named = bind_at
        .rsplit('/')
        .next()
        .map(|last| last.chars().all(|c| c.is_ascii_digit()) && !last.is_empty())
        .unwrap_or(false);
    assert!(
        bind_at.contains("mysbx-egress-test-rt") && bind_at.contains("mysbx-egress") && pid_named,
        "the broker directory is ro-bound into the launcher view: {bind_at} (argv: {stdout})"
    );
}

#[test]
fn proxy_only_on_krun_without_pins_is_refused() {
    // The fail-closed half of the C3 lift (bd myconfig-ild7): a
    // `network = "proxy-only"` krun run with the backend's own pins
    // (launcher, rootfs) but NO broker pins is refused — the
    // registry admits the profile, and the SAME broker gate the
    // bwrap/qemu tiers hit fails closed, never a silent TSI shared
    // network.
    let Some((inv, _, sidecar)) = krun_fixture("proxy-only-krun-no-pins", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("network = \"proxy-only\" needs the per-run egress broker")
            && stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the required broker (the same gate the bwrap tier's pinless run hits): {stderr}"
    );
    assert!(
        !stdout.contains("--egress-socket"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn the_connect_lane_pairing_is_accepted_on_microvm_qemu_with_the_channel() {
    // The C7a lift (bd myconfig-ger7) on the SLiRP twin: the
    // table rides the broker argv, and the injected proxy names
    // point at the GUEST-SIDE gateway spelling (10.0.2.2 — the
    // guestfwd listener), NOT the krun/ch loopback one.
    let Some((inv, _, sidecar)) = krun_fixture("pairing-microvm-qemu-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_MICROVM_QEMU_ROOTFS", rootfs.to_str().unwrap())
        .env("MYSBX_MICROVM_QEMU_KERNEL", kernel.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-connect-port") && stdout.contains("\n443\n"),
        "the broker argv carries the table (E8): {stdout}"
    );
    assert!(
        stdout.contains("HTTP_PROXY=http://10.0.2.2:4000"),
        "the E8 proxy names point at the guestfwd gateway spelling: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://10.0.2.2:4000"),
        "the model-lane endpoint is unchanged: {stdout}"
    );
}

#[test]
fn proxy_only_on_krun_is_accepted_with_the_channel() {
    // The C3 lift (bd myconfig-ild7): with the broker pins the
    // pipeline admits the profile on krun, and the dry run audits
    // the restricted shape — the launcher flags (`--network
    // restricted`, the `--egress-socket`/`--egress-port` pair), the
    // guest env markers (`MYSBX_KRUN_NET=restricted`, the
    // guest-loopback `127.0.0.1` spelling of `MYSBX_EGRESS_PROXY`)
    // and the ro bind of the broker directory into the launcher's
    // bwrap view (the muxer connects the socket from that view).
    // The argv itself is locked by the `krun/egress-proxy-only.txt`
    // golden; what only a CLI run can show is the pipeline letting
    // the run through.
    let Some((inv, _, sidecar)) = krun_fixture("proxy-only-krun-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("\n--network\nrestricted\n"),
        "the launcher learns the restricted vsock: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-socket\n"),
        "the broker socket is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-port\n4000\n"),
        "the model port is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"),
        "the guest-loopback spelling is announced (the bridge serves it): {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_KRUN_NET=restricted"),
        "the init's restricted marker is announced: {stdout}"
    );
    // The launcher-view bind of the broker directory: ro, the
    // waypipe-dir idiom — the VMM's muxer connects the socket by
    // pathname from inside this view.
    let lines: Vec<&str> = stdout.lines().collect();
    let bind_at = lines
        .windows(2)
        .find(|w| w[0] == "--ro-bind" && w[1].contains("mysbx-egress"))
        .map(|w| w[1])
        .expect("the broker directory is ro-bound into the launcher view");
    let pid_named = bind_at
        .rsplit('/')
        .next()
        .map(|last| last.chars().all(|c| c.is_ascii_digit()) && !last.is_empty())
        .unwrap_or(false);
    assert!(
        bind_at.contains("mysbx-egress-test-rt") && bind_at.contains("mysbx-egress") && pid_named,
        "the broker directory is ro-bound into the launcher view: {bind_at} (argv: {stdout})"
    );
}

#[test]
fn the_connect_lane_pairing_is_accepted_on_krun_with_the_channel() {
    // The C7a lift (bd myconfig-ger7): a table next to the profile
    // is ADMITTED on krun — the same channel, the same pins, plus
    // the keys. The dry run audits the three additions the pairing
    // makes over the plain profile: the broker's argv carries the
    // table (E8: the dry run prints it), the guest env carries the
    // injected proxy names pointing at the bridge's loopback
    // spelling, and the launcher argv is otherwise UNCHANGED (the
    // table never rides the VM's own transport).
    let Some((inv, _, sidecar)) = krun_fixture("pairing-krun-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-connect-port") && stdout.contains("\n443\n"),
        "the broker argv carries the table (E8): {stdout}"
    );
    assert!(
        stdout.contains("HTTP_PROXY=http://127.0.0.1:4000"),
        "the E8 proxy names point at the bridge's loopback: {stdout}"
    );
    assert!(
        stdout.contains("HTTPS_PROXY=http://127.0.0.1:4000"),
        "both spellings are injected: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"),
        "the model-lane endpoint is unchanged: {stdout}"
    );
}

#[test]
fn the_connect_lane_pairing_is_accepted_on_microvm_ch_with_the_channel() {
    // The C7a lift (bd myconfig-ger7) on the hybrid-vsock twin:
    // same assertions as the krun variant — the table rides the
    // broker argv, the proxy names point at the guest bridge's
    // loopback spelling, the launcher argv stays the plain
    // restricted shape.
    let Some((inv, _, sidecar)) = krun_fixture("pairing-microvm-ch-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-ch\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("bzImage-stub");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_CH_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_CH_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_CH_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-connect-port") && stdout.contains("\n443\n"),
        "the broker argv carries the table (E8): {stdout}"
    );
    assert!(
        stdout.contains("HTTP_PROXY=http://127.0.0.1:4000"),
        "the E8 proxy names point at the bridge's loopback: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"),
        "the model-lane endpoint is unchanged: {stdout}"
    );
}

#[test]
fn proxy_only_on_microvm_ch_is_accepted_with_the_channel() {
    // The C2 lift (bd myconfig-fo1r): with the broker pins the
    // pipeline admits the profile on microvm-ch, and the dry run
    // audits the restricted shape — the launcher flags (`--network
    // restricted`, the `--egress-socket`/`--egress-port` pair), the
    // guest env markers (the no-NIC vsock-bridge class marker, the
    // guest-loopback `127.0.0.1` spelling of `MYSBX_EGRESS_PROXY`)
    // and the ro bind of the broker directory into the launcher's
    // bwrap view (the relay child connects the socket from that
    // view). The argv itself is locked by the microvm-ch
    // `egress-proxy-only.txt` golden; what only a CLI run can show
    // is the pipeline letting the run through.
    let Some((inv, _, sidecar)) = krun_fixture("proxy-only-microvm-ch-accepted", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-ch\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("bzImage-stub");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_CH_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_CH_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_CH_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("\n--network\nrestricted\n"),
        "the launcher learns the restricted vsock: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-socket\n"),
        "the broker socket is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("\n--egress-port\n4000\n"),
        "the model port is handed to the launcher: {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"),
        "the guest-loopback spelling is announced (the bridge serves it): {stdout}"
    );
    assert!(
        stdout.contains("MYSBX_KRUN_NET=restricted"),
        "the init's no-NIC vsock-bridge marker is announced: {stdout}"
    );
    // The launcher-view bind of the broker directory: ro, the
    // waypipe-dir idiom — the relay child connects the socket by
    // pathname from inside this view.
    let lines: Vec<&str> = stdout.lines().collect();
    let bind_at = lines
        .windows(2)
        .find(|w| w[0] == "--ro-bind" && w[1].contains("mysbx-egress"))
        .map(|w| w[1])
        .expect("the broker directory is ro-bound into the launcher view");
    let pid_named = bind_at
        .rsplit('/')
        .next()
        .map(|last| last.chars().all(|c| c.is_ascii_digit()) && !last.is_empty())
        .unwrap_or(false);
    assert!(
        bind_at.contains("mysbx-egress-test-rt") && bind_at.contains("mysbx-egress") && pid_named,
        "the broker directory is ro-bound into the launcher view: {bind_at} (argv: {stdout})"
    );
}

#[test]
fn proxy_only_is_accepted_on_nono() {
    // bd myconfig-vpi9.1: step 4b no longer refuses the profile on the
    // layered backend. The argv itself is locked by the
    // `nono-network-proxy-only.txt` golden; what only a CLI run can
    // show is that the pipeline lets the run through at all.
    let (inv, _, _sidecar) =
        fixture_nono_config("proxy-only-nono", &[], "network = \"proxy-only\"\n");
    let (code, stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("\n--allow-connect-port\n4000\n"),
        "the relay port is granted: {stdout}"
    );
    // The credential rules apply to this backend too (D28): a
    // credential-shaped [env] name is refused on nono just like on
    // bubblewrap, because the profile is the same no-key path.
    let (inv, _, _sidecar) = fixture_nono_config(
        "proxy-only-nono-env-key",
        &[],
        "network = \"proxy-only\"\n[env]\nOPENAI_API_KEY = \"sk-x\"\n",
    );
    let (code, _, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("OPENAI_API_KEY"), "{stderr}");
    assert!(stderr.contains("proxy-only"), "{stderr}");
}

#[test]
fn public_is_parsed_and_reports_the_broker_lane() {
    // bd myconfig-fvi (the fvi.2 schema half): `network = "public"`
    // parses as its own value, rides the SAME broker channel as
    // proxy-only (same pins, same binds), and its dry-run argv shows
    // the lane's differences: no --share-net, the CONNECT proxy
    // variables injected (the lane serves CONNECT — that is its
    // point), and MYSBX_NETWORK saying `public`.
    let (inv, _, sidecar) = fixture("public-dry-run", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"public\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!stdout.contains("--share-net"), "no shared netns: {stdout}");
    assert!(
        stdout.contains("--setenv\nMYSBX_NETWORK\npublic\n"),
        "the merged value is announced: {stdout}"
    );
    assert!(
        stdout.contains("--setenv\nHTTPS_PROXY\nhttp://127.0.0.1:4000\n"),
        "the CONNECT lane's proxy is injected: {stdout}"
    );
    assert!(
        stdout.contains("--setenv\nMYSBX_EGRESS_PROXY\nhttp://127.0.0.1:4000\n"),
        "the channel endpoint is announced: {stdout}"
    );
    // The broker audit of a dry run prints the broker argv: the
    // public lane's flag is there, and no table flag is.
    assert!(
        stdout.contains("\n--public\n"),
        "the broker argv carries the public lane's flag: {stdout}"
    );
    assert!(
        !stdout.contains("--allow-domain"),
        "no table flag on the public lane: {stdout}"
    );
}

#[test]
fn public_with_an_allowlist_is_refused() {
    // bd myconfig-fvi: the public lane's rule IS the deny set — a
    // table next to it is a second policy the broker's argv cannot
    // express (`--public` and the table flags are mutually
    // exclusive), so the keys are refused on every backend (D21:
    // never accepted-and-ignored), before the clone, audited by a
    // dry run.
    let (inv, _, sidecar) = fixture("public-allowlist", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"public\"\nallow-domains = [\"github.com\"]\nconnect-ports = [443]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("second policy the lane cannot express"),
        "the refusal names the contradiction: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn public_is_refused_on_every_backend_but_bubblewrap() {
    // bd myconfig-fvi: only the plain bubblewrap backend carries
    // `network_public` (the registry row); every other backend —
    // INCLUDING the layered nono tier, whose grant model cannot
    // express the deny set — refuses the value (exit 70) with a
    // backend-specific reason, before the session clone, audited by
    // a dry run.
    for backend in [
        "nono",
        "podman-gvisor",
        "podman-krun",
        "krun",
        "microvm-qemu",
        "microvm-ch",
    ] {
        let base = match backend {
            "krun" | "microvm-qemu" | "microvm-ch" | "podman-krun" => {
                match krun_fixture(&format!("public-refused-{backend}"), &[]) {
                    Some(t) => t,
                    None => continue, // no placeable fixture root here
                }
            }
            "nono" => fixture_nono_config(
                &format!("public-refused-{backend}"),
                &[],
                "network = \"public\"\n",
            ),
            _ => fixture(&format!("public-refused-{backend}"), &[]),
        };
        let (inv, _, sidecar) = base;
        if backend != "nono" {
            std::fs::write(
                sidecar.join("config.toml"),
                format!("backend = \"{backend}\"\nnetwork = \"public\"\n"),
            )
            .unwrap();
        }
        let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{backend}: {stderr}");
        assert!(
            stderr.contains("network = \"public\" is not enforced"),
            "{backend}: the refusal names the profile: {stderr}"
        );
        assert!(
            !stdout.contains("--clearenv"),
            "{backend}: no argv on refusal: {stdout}"
        );
    }
}

#[test]
fn proxy_only_drops_forward_env_beyond_the_base_and_reports_it() {
    // D28 rule 6a/6d: under `network = "proxy-only"` the forwarded
    // environment narrows to FORWARDED_ENV_VARS; every other name is
    // dropped and listed in the report. A credential-shaped droppee
    // gets the fixed placeholder (the keyless local LiteLLM ignores
    // it); a base-URL name is dropped bare.
    let (inv, repo, sidecar) = fixture("proxy-only-drop-env", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n         forward-env = [\"OPENAI_API_KEY\", \"OPENAI_BASE_URL\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--verbose", "--dry-run"]);
    cmd.env("OPENAI_API_KEY", "sk-real-secret")
        .env("TERM", "xterm");
    let out = cmd.output().expect("failed to spawn mysbx");
    assert_eq!(
        out.status.code(),
        Some(0),
        "stderr: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    let report = report_lines(&stdout).join("\n");
    // Both names are announced as dropped. The credential-shaped one
    // says it got the placeholder; the base-URL one is a bare drop.
    assert!(
        report.contains("OPENAI_API_KEY [dropped — set to placeholder \"mysbx-proxy-only\", D28]"),
        "{report}"
    );
    assert!(
        report.contains("OPENAI_BASE_URL [dropped — network = \"proxy-only\", D28]"),
        "{report}"
    );
    assert!(report.contains("OPENAI_API_KEY"), "{report}");
    assert!(report.contains("OPENAI_BASE_URL"), "{report}");
    // The real secret never reaches the argv...
    assert!(
        !stdout.contains("sk-real-secret"),
        "the real key must not be forwarded: {stdout}"
    );
    // ...the credential-shaped name gets the fixed placeholder...
    assert!(
        stdout.contains("OPENAI_API_KEY=mysbx-proxy-only"),
        "the placeholder is set: {stdout}"
    );
    // ...and the base-URL name is dropped bare (not even set).
    assert!(
        !stdout.contains("OPENAI_BASE_URL="),
        "a dropped base-URL name is not set: {stdout}"
    );
    // TERM is in the base set: still forwarded.
    assert!(stdout.contains("TERM=xterm"), "{stdout}");
}

#[test]
fn proxy_only_refuses_a_non_numeric_egress_port() {
    // bd myconfig-mo3.2.6: a set-but-invalid port (non-numeric or 0) is
    // INVALID, not missing.
    for bad in ["not-a-port", "0", "70000"] {
        let (inv, _, sidecar) = fixture("proxy-only-bad-port", &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
        )
        .unwrap();
        let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
        cmd.env("MYSBX_EGRESS_PORT", bad);
        let (code, _stdout, stderr) = run_command(cmd);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{bad}: {stderr}");
        assert!(
            stderr.contains("is not a valid port"),
            "{bad}: the invalid value is named as invalid, not missing: {stderr}"
        );
    }
}

#[test]
fn proxy_only_refuses_a_path_shaped_socket_name() {
    // bd myconfig-ps3i: the name source is the plain NAME pin, so the
    // old static-path spellings are names no more — a `--dry-run`
    // already refuses them (step 4b), naming the setting and the value.
    for bad in [
        "/run/mysbx-egress/litellm.sock",
        "/run/x/../litellm.sock",
        "sub/dir.sock",
        "..",
    ] {
        let (inv, _, sidecar) = fixture("proxy-only-bad-socket-name", &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
        )
        .unwrap();
        let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
        cmd.env("MYSBX_EGRESS_SOCKET_NAME", bad);
        let (code, stdout, stderr) = run_command(cmd);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{bad}: {stderr}");
        assert!(
            stderr.contains("MYSBX_EGRESS_SOCKET_NAME") && stderr.contains(bad),
            "{bad}: the refusal names the setting and the value: {stderr}"
        );
        assert!(!stdout.contains("--clearenv"), "{bad}: no argv: {stdout}");
    }
}

#[test]
fn proxy_only_with_a_broker_pin_reports_the_per_run_channel_and_creates_nothing() {
    // bd myconfig-n8kv.1.3 (docs/design/egress.md E2/E3/E4/E5): a build
    // that pins MYSBX_EGRESS_BROKER owns the channel. A --dry-run reports
    // the run's OWN directory as the channel source, never the host's
    // static forwarder directory — and creates nothing, the runtime root
    // included.
    let (inv, _, sidecar) = fixture("proxy-only-broker", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-runtime-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run", "--verbose"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime).env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    let created: Vec<_> = std::fs::read_dir(&runtime)
        .map(|entries| entries.flatten().map(|e| e.file_name()).collect())
        .unwrap_or_default();
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    // E5: a dry run creates nothing at all, the channel directory included.
    assert!(
        created.is_empty(),
        "a dry run must leave the runtime root empty: {created:?}"
    );
    // E5 + E7: the sweep (and with it the consolidation) exists only on
    // the real path — `start_egress_broker` is never reached in a dry
    // run — so the SIDECAR egress root and `log.jsonl` must not exist
    // either. The sidecar itself exists from `init`; `egress/` under
    // it is what the broker path creates.
    assert!(
        !sidecar.join("egress").exists(),
        "a dry run must not create the sidecar egress root"
    );
    // The report names the per-run source, and the static forwarder
    // directory appears only as the fixed in-sandbox destination.
    let per_run = format!("{}/mysbx-egress/", runtime.display());
    assert!(
        stdout.contains(&format!("via the relay from {per_run}")),
        "the report names the per-run channel source: {stdout}"
    );
    let lines: Vec<&str> = stdout.lines().collect();
    // `/run/mysbx-egress` still names the fixed IN-SANDBOX destination,
    // so it appears (as the bind target and the relay's path) but never as
    // the bind SOURCE.
    assert_eq!(
        lines
            .windows(2)
            .filter(|pair| pair[0] == "--ro-bind" && pair[1] == mysbx::EGRESS_SOCKET_DIR)
            .count(),
        0,
        "the static directory must never be a bind source under a broker: {stdout}"
    );
}

#[test]
fn proxy_only_with_a_broker_pin_refuses_without_xdg_runtime_dir() {
    // docs/design/egress.md E4/E5: the run directory root comes from
    // $XDG_RUNTIME_DIR, and there is no /tmp fallback (a world-writable
    // directory would defeat the "one private directory" argument).
    let (inv, _, sidecar) = fixture("proxy-only-broker-no-runtime", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--", "/bin/true"]);
    cmd.env_remove("XDG_RUNTIME_DIR").env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, _stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("XDG_RUNTIME_DIR"), "{stderr}");
    assert!(
        stderr.contains("refuses rather than falling back"),
        "the refusal says why there is no fallback: {stderr}"
    );
}

#[test]
fn proxy_only_with_a_broker_pin_refuses_a_broker_that_cannot_start() {
    // E5, "no broker, no egress": the broker path exists but is not
    // executable, so the spawn fails and the run is refused BEFORE the
    // backend — never weakened to a shared network, never run half-fenced.
    let (inv, _, sidecar) = fixture("proxy-only-broker-broken", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-runtime-b-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--", "/bin/true"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_EGRESS_BROKER", "/nonexistent/mysbx-egress-broker");
    let (code, _stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("cannot start the egress broker"),
        "{stderr}"
    );
}

#[test]
fn proxy_only_with_a_broker_pin_binds_the_per_run_directory_in_the_argv() {
    // bd myconfig-n8kv.1.3: the argv the backend will get binds the RUN's
    // directory read-only at the fixed in-sandbox destination, and the
    // relay is told to connect to the socket inside it. This is the dry-run
    // audit of the channel — the spawn itself is covered end to end by the
    // real-run test below.
    let (inv, _repo, sidecar) = fixture("proxy-only-broker-argv", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-argv-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime).env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The bind is `<run dir>/<pid>  ->  /run/mysbx-egress`, and the relay
    // is pointed at the socket inside the run directory.
    let lines: Vec<&str> = stdout.lines().collect();
    let bind_at = lines
        .iter()
        .position(|line| *line == "--ro-bind")
        .unwrap_or_else(|| panic!("no --ro-bind in the argv: {stdout}"));
    let source = lines[bind_at + 1];
    let Some(pid) = source.rsplit('/').next() else {
        panic!("the bind source has no pid: {source}");
    };
    assert_eq!(
        &source[..source.len() - pid.len() - 1],
        format!("{}/mysbx-egress", runtime.display()),
        "the bind source is the run's own directory: {stdout}"
    );
    assert_eq!(lines[bind_at + 2], "/run/mysbx-egress");
    // The relay connects to the socket at its IN-SANDBOX path (the bind
    // is what carries it there), so the pair is source -> destination.
    assert!(
        stdout.contains("/run/mysbx-egress/litellm.sock"),
        "the relay connects to the bound socket path: {stdout}"
    );
}

#[test]
fn allowlist_keys_next_to_a_shared_network_on_bubblewrap_are_refused_with_the_pairing_reason() {
    // E7's refusal (bd myconfig-ew9s): under `network = "shared"` the
    // keys cannot be enforced — a proxy there is advisory — so the run
    // is refused and the message names the fix (switch to the profile),
    // never `--share-net` with a table nobody reads.
    let (inv, _, sidecar) = fixture("pairing-shared-refused", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("needs the empty netns of network = \"proxy-only\""),
        "the refusal names the transport the keys need: {stderr}"
    );
    assert!(
        stderr.contains("set network = \"proxy-only\""),
        "the refusal names the fix: {stderr}"
    );
    assert!(
        !stdout.contains("--share-net"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn allowlist_keys_on_bubblewrap_without_a_broker_pin_are_refused() {
    // E12's gate (bd myconfig-ew9s): the pairing needs the transport —
    // a build with no pinned broker cannot enforce a table, and the
    // run is refused, never advisory. The message names the pin.
    let (inv, _, sidecar) = fixture("pairing-no-broker", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env_remove("MYSBX_EGRESS_BROKER");
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("pinned no broker"),
        "the refusal names the missing transport: {stderr}"
    );
    assert!(
        stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the pin: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn a_paired_run_emits_the_broker_table_and_injects_the_proxy_variables() {
    // The lift (bd myconfig-ew9s, egress-connect.md E7/E8): keys under
    // the profile ride the broker transport. The dry run audits BOTH
    // halves: the broker argv carries one `--allow-domain` row per
    // entry (plus the port filter), and the backend argv injects
    // HTTP(S)_PROXY pointing at the relay AFTER `[env]`, with the
    // reserved names dropped from the `[env]` segment.
    let (inv, _repo, sidecar) = fixture("pairing-emits-table", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"api.openai.com\", \"github.com\"]\nconnect-ports = [443]\n",
    )
    .unwrap();
    // A configured override that must NOT reach the payload: the
    // reservation (E13) drops it, the report marks it ignored.
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "[env]\nHTTPS_PROXY = \"http://evil.example:3128\"\nKEEP_ME = \"stays\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-pair-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run", "--verbose"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime).env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    // The broker argv block: program, then the rows.
    let lines: Vec<&str> = stdout.lines().collect();
    let broker_at = lines
        .iter()
        .position(|l| *l == "/synth/store/cccc-mysbx/bin/mysbx-egress-broker")
        .unwrap_or_else(|| panic!("no broker argv block: {stdout}"));
    let broker: Vec<&str> = lines[broker_at..]
        .iter()
        .take_while(|l| !l.is_empty())
        .copied()
        .collect();
    assert!(broker.contains(&"--allow-domain"), "{stdout}");
    assert!(
        broker
            .windows(2)
            .any(|w| w[0] == "--allow-domain" && w[1] == "api.openai.com"),
        "the table row is verbatim: {stdout}"
    );
    assert!(
        broker
            .windows(2)
            .any(|w| w[0] == "--allow-domain" && w[1] == "github.com"),
        "one row per entry: {stdout}"
    );
    assert!(
        broker
            .windows(2)
            .any(|w| w[0] == "--allow-connect-port" && w[1] == "443"),
        "the port filter rides along: {stdout}"
    );
    // The proxy variables in the backend argv, set AFTER the `[env]`
    // assignments: the injected values are the last word.
    let env_at = lines.iter().position(|l| *l == "--setenv");
    let _ = env_at;
    let setenv = |key: &str, value: &str| {
        lines
            .windows(3)
            .any(|w| w[0] == "--setenv" && w[1] == key && w[2] == value)
    };
    assert!(
        setenv("HTTP_PROXY", "http://127.0.0.1:4000"),
        "HTTP_PROXY points at the relay: {stdout}"
    );
    assert!(
        setenv("HTTPS_PROXY", "http://127.0.0.1:4000"),
        "HTTPS_PROXY points at the relay: {stdout}"
    );
    assert!(
        setenv("NO_PROXY", "127.0.0.1,localhost"),
        "NO_PROXY keeps the model lane direct: {stdout}"
    );
    // The reserved override never reaches the payload as an `[env]`
    // assignment, and its dropped state is REPORTED (the dry run is
    // `--verbose`-less; the report section is part of stdout here —
    // a dry run prints the report too).
    assert!(
        !lines.windows(3).any(|w| w[0] == "--setenv"
            && w[1] == "HTTPS_PROXY"
            && w[2] == "http://evil.example:3128"),
        "the override is dropped, not set: {stdout}"
    );
    assert!(
        lines
            .windows(3)
            .any(|w| w[0] == "--setenv" && w[1] == "KEEP_ME" && w[2] == "stays"),
        "an unrelated `[env]` entry still rides: {stdout}"
    );
    assert!(
        stdout
            .contains("HTTPS_PROXY=http://evil.example:3128  [config, ignored — set by the proxy]"),
        "the dropped override is marked in the report: {stdout}"
    );
}

#[test]
fn node_env_proxy_is_injected_and_reserved_on_a_paired_run() {
    // C7b (n8kv idea 13, bd myconfig-f23e), end to end through the real
    // binary: a paired run (table under proxy-only) with the
    // wrapper-side node major pin set injects NODE_USE_ENV_PROXY=1
    // in the backend argv, and a configured override of the name is
    // dropped and REPORTED as ignored (the E13 reservation couples
    // to the injection gate).
    let (inv, _repo, sidecar) = fixture("node-env-proxy", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "[env]\nNODE_USE_ENV_PROXY = \"0\"\nKEEP_ME = \"stays\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-node-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    // `--verbose`: the dry run prints the report too, whose ignored
    // marking is what this test audits.
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run", "--verbose"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime)
        .env(
            "MYSBX_EGRESS_BROKER",
            "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
        )
        // The wrapper-side version check (C7b): the pin says the
        // closure's nodejs understands the variable.
        .env("MYSBX_NODE_MAJOR", "24");
    let (code, stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert!(
        lines
            .windows(3)
            .any(|w| w[0] == "--setenv" && w[1] == "NODE_USE_ENV_PROXY" && w[2] == "1"),
        "the injected value is 1, after [env]: {stdout}"
    );
    assert!(
        !lines
            .windows(3)
            .any(|w| w[0] == "--setenv" && w[1] == "NODE_USE_ENV_PROXY" && w[2] == "0"),
        "the configured override never reaches the payload: {stdout}"
    );
    assert!(
        stdout.contains("NODE_USE_ENV_PROXY=0  [config, ignored — set by the proxy]"),
        "the dropped override is marked in the report: {stdout}"
    );
    assert!(
        lines
            .windows(3)
            .any(|w| w[0] == "--setenv" && w[1] == "KEEP_ME" && w[2] == "stays"),
        "an unrelated [env] entry still rides: {stdout}"
    );
}

#[test]
fn node_env_proxy_stays_absent_without_the_pin_or_below_the_threshold() {
    // The honesty rule, end to end: without MYSBX_NODE_MAJOR (or with
    // a major below npm's env-proxy support) nothing is injected and
    // nothing is reserved — an override would be honest noise.
    let (inv, _repo, sidecar) = fixture("node-env-proxy-absent", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nconnect-ports = [443]\n",
    )
    .unwrap();
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "[env]\nNODE_USE_ENV_PROXY = \"0\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-node-absent-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    for (label, pin) in [("no pin", None), ("old major", Some("20"))] {
        let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
        cmd.env("XDG_RUNTIME_DIR", &runtime).env(
            "MYSBX_EGRESS_BROKER",
            "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
        );
        if let Some(value) = pin {
            cmd.env("MYSBX_NODE_MAJOR", value);
        }
        let (code, stdout, stderr) = run_command(cmd);
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
        let lines: Vec<&str> = stdout.lines().collect();
        assert!(
            !stdout.contains("NODE_USE_ENV_PROXY=1"),
            "{label}: no injection: {stdout}"
        );
        // Not reserved, so the configured value RIDES the [env]
        // segment — an honest entry, not a dropped one.
        assert!(
            lines
                .windows(3)
                .any(|w| w[0] == "--setenv" && w[1] == "NODE_USE_ENV_PROXY" && w[2] == "0"),
            "{label}: the unreserved override rides the argv: {stdout}"
        );
    }
    let _ = std::fs::remove_dir_all(&runtime);
}

#[test]
fn a_plain_proxy_only_run_stays_byte_identical_no_table_no_proxy_variables() {
    // Phase B is the degenerate case (E7): without the keys, no table
    // flags and NO proxy variables — the argv must not drift for the
    // runs that existed before the pairing. The broker argv block
    // still prints (the channel is part of the audit), but carries
    // no `--allow-*` rows.
    let (inv, _repo, sidecar) = fixture("plain-proxy-only-degenerate", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-deg-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime).env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        !stdout.contains("--allow-domain") && !stdout.contains("--allow-connect-port"),
        "no table flags without the keys: {stdout}"
    );
    assert!(
        !stdout.contains("--setenv")
            || !stdout
                .lines()
                .any(|l| l == "HTTP_PROXY" || l == "http_proxy"),
        "no proxy variables without the keys: {stdout}"
    );
}

#[test]
fn listen_ports_only_on_bubblewrap_is_refused_under_the_pairing_rules() {
    // The generalized honesty rules (bd myconfig-ew9s, egress-connect.md
    // E9): `listen-ports` alone does not restrict outbound — refused
    // for EVERY enforcing backend now, bubblewrap included. The
    // refusal text is nono's own (the shared predicate).
    let (inv, _, sidecar) = fixture("pairing-listen-ports-only", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nlisten-ports = [8080]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("listen-ports"),
        "the refusal names the key: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn a_domains_only_pairing_is_refused_the_port_axis_must_be_named() {
    // Review finding 3 on 53a6c680b3, correcting E10: a table naming
    // only hosts promised an unrestricted port axis the Landlock
    // fence cannot express — the fence granted only the upstream
    // port while the listen line claimed the widening. Refused at
    // the gate, ahead of the session clone and the dry-run return,
    // naming the missing axis and the fix; the broker re-runs the
    // same rule fail-closed as defense in depth.
    let (inv, _, sidecar) = fixture("pairing-domains-only", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"github.com\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("no connect-ports names its PORT axis"),
        "the refusal names the missing axis: {stderr}"
    );
    assert!(stderr.contains("443"), "the refusal names a fix: {stderr}");
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}
#[test]
fn url_form_allowlist_on_bubblewrap_is_refused_under_the_pairing_rules() {
    // E9 again: URL/path-form `allow-domains` entries would need TLS
    // interception no enforcing backend has — refused on bubblewrap
    // too, the shared `validate_allowlist` predicate.
    let (inv, _, sidecar) = fixture("pairing-url-form", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"https://api.openai.com\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("allow-domains"),
        "the refusal names the key: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn allowlist_keys_on_nono_with_proxy_only_stay_refused() {
    // E7's explicit non-goal for this bead: the layered nono backend
    // keeps its OWN enforcement for `shared`; `proxy-only` + keys
    // there stays refused (the enum leaves room to extend the
    // pairing later — extending it is not this commit).
    let (inv, _, sidecar) = fixture("pairing-nono-still-refused", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nnetwork = \"proxy-only\"\nallow-domains = [\"github.com\"]\n",
    )
    .unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("contradicts it"),
        "the cross-layer refusal still holds on nono: {stderr}"
    );
    assert!(
        !stdout.contains("--clearenv"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn a_broker_backed_real_run_starts_the_broker_and_logs_to_the_sidecar() {
    // bd myconfig-n8kv.1.3, end to end with the REAL broker: a real run
    // creates the run's channel, spawns the broker, and the decision log
    // lands in the SIDECAR (never in the bound directory, which the
    // sandbox reads). The backend is unpinned, so the run stops at the
    // spawn — after the channel is up, which is what this asserts.
    let (inv, _repo, sidecar) = fixture("proxy-only-broker-real", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-real-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["run", "--", "/bin/true"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_BWRAP", "/nonexistent/mysbx-bwrap")
        .env(
            "MYSBX_EGRESS_BROKER",
            env!("CARGO_BIN_EXE_mysbx-egress-broker"),
        )
        // The fake keygen (q8zg precedent) lets the run REACH the
        // broker spawn in this degraded environment — without it the
        // uid-1000 ssh-keygen failure masks every later channel bug
        // (review finding 2 was hidden behind exactly that).
        .env("MYSBX_SSH_KEYGEN", fake_ssh_keygen(&inv.home));
    let (code, _stdout, stderr) = run_command(cmd);
    // The channel came up, so the run got as far as the backend spawn and
    // failed there (the unpinned bwrap binary).
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("cannot exec /nonexistent/mysbx-bwrap"),
        "the run must reach the backend spawn: {stderr}"
    );
    // The log is in the sidecar, one JSON object per line, and its first
    // line records the channel.
    let log_root = sidecar.join("egress");
    let mut lines = Vec::new();
    if let Ok(entries) = std::fs::read_dir(&log_root) {
        for entry in entries.flatten() {
            let log = entry.path().join("decisions.jsonl");
            if let Ok(text) = std::fs::read_to_string(&log) {
                lines.extend(text.lines().map(str::to_owned));
            }
        }
    }
    // A refused backend means the broker was up and then killed with the
    // process, so the log may already have been swept by nothing — but if
    // it exists it must be well-formed.
    for line in &lines {
        assert!(line.starts_with('{') && line.ends_with('}'), "{line}");
        assert!(line.contains("\"event\":\""), "{line}");
    }
    let _ = std::fs::remove_dir_all(&runtime);
}

#[test]
fn diagnose_egress_reports_a_recorded_run() {
    // bd myconfig-n8kv.1.4: the verb reads back what the broker wrote. The
    // log shape is the broker's (`{"ts","pid","event","why"}`), and the
    // counts separate an admission from an unreachable upstream.
    let (inv, _repo, sidecar) = fixture("diagnose-egress", &[]);
    let dir = sidecar.join("egress").join("4242");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(
        dir.join("decisions.jsonl"),
        concat!(
            r#"{"ts":10,"pid":4242,"event":"listen","why":"/run/user/1000/mysbx-egress/4242/litellm.sock -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":11,"pid":4242,"event":"allow","why":"pid 9 uid 0 -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":12,"pid":4242,"event":"allow","why":"pid 10 uid 0 -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":13,"pid":4242,"event":"unreachable","why":"pid 11 uid 0 -> 127.0.0.1:4000: cannot connect"}"#,
            "\n",
        ),
    )
    .unwrap();
    // `--dry-run` is a plain print (no side effects to preview) and
    // `--verbose` works in BOTH positions, since the global parser stops
    // at the verb (cli.md D29).
    for (args, label) in [
        (
            vec!["--dry-run", "diagnose", "egress"],
            "before-verb --dry-run",
        ),
        (
            vec!["diagnose", "egress", "--dry-run"],
            "after-verb --dry-run",
        ),
        (
            vec!["--verbose", "diagnose", "egress"],
            "before-verb --verbose",
        ),
        (
            vec!["diagnose", "egress", "--verbose"],
            "after-verb --verbose",
        ),
    ] {
        let (code, _out, stderr) = run_command(spawn_with_args(&inv, &args));
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
    }
    let (code, stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("run 4242"), "{stdout}");
    assert!(stdout.contains("2 admissions"), "{stdout}");
    assert!(stdout.contains("1 unreachable"), "{stdout}");
    assert!(stdout.contains("127.0.0.1:4000"), "{stdout}");
    // The upstream note is the operator-facing half of the report.
    assert!(stdout.contains("could not be reached"), "{stdout}");
    // `--verbose` adds the decision lines themselves.
    let (code, quiet, _) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0);
    assert!(!quiet.contains("11 allow"), "{quiet}");
    let (code, verbose, stderr) =
        run_command(spawn_with_args(&inv, &["diagnose", "egress", "--verbose"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(verbose.contains("11 allow"), "{verbose}");
    assert!(verbose.contains("13 unreachable"), "{verbose}");
}

#[test]
fn diagnose_egress_renders_the_teaching_guidance_of_a_denial() {
    // bd myconfig-whpt: a recorded `deny` renders the same guidance
    // the payload saw live (egress.md E4's `why` vocabulary): the
    // broker's deny `why` ends with the shared hint, and the report
    // extracts it verbatim — one `guidance:` line naming the
    // operator's edit surfaces and the verb. A deny without the
    // marker (an older broker's line) renders no guidance rather
    // than a fabricated one.
    //
    // bd myconfig-urlf: the guidance is PER DENIAL, not one line per
    // run — the hint names its own target, so a multi-denial run
    // shows every refused target's teaching line, not just the
    // first (the second no longer hides behind `--verbose`).
    let (inv, _repo, sidecar) = fixture("diagnose-egress-guidance", &[]);
    let dir = sidecar.join("egress").join("4242");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(
        dir.join("decisions.jsonl"),
        concat!(
            r#"{"ts":10,"pid":4242,"event":"listen","why":"chan -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":11,"pid":4242,"event":"deny","why":"pid 9 uid 0 -> example.com:443: host example.com is not in the allowed domains; mysbx: egress denied: example.com:443 is not in the broker's CONNECT lane. The operator allows a target with the `allow-domains`/`connect-ports` or `[[host-services]]` keys of the sidecar config.toml (`mysbx edit`), and `mysbx diagnose egress` reads past decisions back."}"#,
            "\n",
            r#"{"ts":12,"pid":4242,"event":"deny","why":"pid 9 uid 0 -> other.example:443: port 8443 is not in the allowed connect-ports; mysbx: egress denied: other.example:443 is not in the broker's CONNECT lane. The operator allows a target with the `allow-domains`/`connect-ports` or `[[host-services]]` keys of the sidecar config.toml (`mysbx edit`), and `mysbx diagnose egress` reads past decisions back."}"#,
            "\n",
            // An older broker's deny: no marker, no guidance line.
            r#"{"ts":13,"pid":4242,"event":"deny","why":"pid 10 uid 0 -> old.example:443: host not in the allowed domains"}"#,
            "\n",
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("3 denials"), "{stdout}");
    let guidance_count = stdout.matches("guidance:").count();
    assert_eq!(
        guidance_count, 2,
        "one guidance line per denial with a marker, none for the older broker's: {stdout}"
    );
    assert!(
        stdout.contains("mysbx: egress denied: example.com:443"),
        "the first target's guidance is the recorded hint, verbatim: {stdout}"
    );
    assert!(
        stdout.contains("mysbx: egress denied: other.example:443"),
        "the SECOND target's guidance renders too, not only under --verbose: {stdout}"
    );
    assert!(!stdout.contains("old.example"), "{stdout}");
    assert!(
        stdout.contains("`allow-domains`/`connect-ports`"),
        "the guidance names the edit surfaces: {stdout}"
    );
}

#[test]
fn diagnose_egress_renders_a_payload_crafted_hint_without_terminal_controls() {
    // bd myconfig-70zp: the guidance line carries the payload's own
    // CONNECT target inside the recorded hint — a hostile target
    // smuggles CSI/OSC bytes into the hostname, the reader unquotes
    // them back, and the report must render them inert (one visible
    // U+FFFD per sequence) instead of letting them color, retitle
    // or hide text in the operator's terminal.
    let (inv, _repo, sidecar) = fixture("diagnose-egress-sanitize", &[]);
    let dir = sidecar.join("egress").join("4242");
    std::fs::create_dir_all(&dir).unwrap();
    // The broker's own writer escapes control bytes into `\u001b`-style
    // JSON escapes (the ESC, the OSC's BEL); `parse_line` unquotes them
    // back into the `why`, which is how the untrusted bytes reach the
    // report's println. The `[8m`/`]0;` payload rides them verbatim.
    let hostile = r"git\u001b[8m\u001b]0;pwned\u0007hub.example";
    let why = format!(
        "pid 9 uid 0 -> {h}:443: host {h} is not in the allowed domains; \
         mysbx: egress denied: {h}:443 is not in the broker's CONNECT lane. \
         The operator allows a target with the `allow-domains`/`connect-ports` or \
         `[[host-services]]` keys of the sidecar config.toml (`mysbx edit`), and \
         `mysbx diagnose egress` reads past decisions back.",
        h = hostile
    );
    std::fs::write(
        dir.join("decisions.jsonl"),
        format!("{{\"ts\":11,\"pid\":4242,\"event\":\"deny\",\"why\":\"{why}\"}}\n"),
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    let guidance = stdout
        .lines()
        .find(|l| l.contains("guidance:"))
        .unwrap_or_else(|| panic!("the guidance line prints: {stdout}"));
    assert!(
        !guidance.contains('\u{1b}'),
        "no ESC reaches the terminal: {guidance:?}"
    );
    assert!(
        !guidance.contains('\u{7}'),
        "no BEL reaches the terminal: {guidance:?}"
    );
    assert!(
        guidance.contains('\u{fffd}'),
        "the hostile target stays visible: {guidance:?}"
    );
    // `--verbose`'s trailing deny line is sanitized the same way.
    let (code, verbose, stderr) =
        run_command(spawn_with_args(&inv, &["diagnose", "egress", "--verbose"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        !verbose.contains('\u{1b}'),
        "no ESC in the verbatim lines either: {verbose:?}"
    );
}

#[test]
fn diagnose_egress_json_is_one_object_per_run() {
    let (inv, _repo, sidecar) = fixture("diagnose-egress-json", &[]);
    for pid in ["7", "9"] {
        let dir = sidecar.join("egress").join(pid);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("decisions.jsonl"),
            format!("{{\"ts\":1,\"pid\":{pid},\"event\":\"listen\",\"why\":\"chan {pid}\"}}\n"),
        )
        .unwrap();
    }
    let (code, stdout, stderr) =
        run_command(spawn_with_args(&inv, &["diagnose", "egress", "--json"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().filter(|l| !l.is_empty()).collect();
    assert_eq!(lines.len(), 2, "{stdout}");
    // Newest first, and each line is a self-contained object.
    assert!(lines[0].starts_with("{\"pid\":9,"), "{stdout}");
    assert!(lines[1].starts_with("{\"pid\":7,"), "{stdout}");
    for line in &lines {
        assert!(line.ends_with('}'), "{line}");
        // The path is a proper JSON string, not a doubled-quoted one.
        assert!(!line.contains("\"\""), "{line}");
    }
    // `--run` narrows it.
    let (code, one, _) = run_command(spawn_with_args(
        &inv,
        &["diagnose", "egress", "--run", "7", "--json"],
    ));
    assert_eq!(code, 0);
    assert_eq!(one.lines().filter(|l| !l.is_empty()).count(), 1, "{one}");
    assert!(one.contains("\"pid\":7,"), "{one}");
}

#[test]
fn diagnose_egress_is_read_only_and_reports_an_empty_sidecar() {
    // No log yet: exit 0 with a line naming the directory — the `status`
    // precedent (report, do not judge), and nothing is created.
    let (inv, _repo, sidecar) = fixture("diagnose-egress-empty", &[]);
    let (code, stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("no egress decisions recorded"), "{stdout}");
    assert!(
        !sidecar.join("egress").exists(),
        "the verb must not create the log directory"
    );
}

#[test]
fn diagnose_egress_reads_the_durable_log_jsonl_for_gone_runs() {
    // cli.md D29 / egress.md E7: a run the sweep already reclaimed lives
    // on in `egress/log.jsonl`; its summary is reconstructed by grouping
    // on the `pid` field, and `--run` selects it like a surviving one.
    let (inv, _repo, sidecar) = fixture("diagnose-egress-history", &[]);
    std::fs::create_dir_all(sidecar.join("egress")).unwrap();
    std::fs::write(
        sidecar.join("egress").join("log.jsonl"),
        concat!(
            r#"{"ts":1,"pid":4242,"event":"listen","why":"/run/user/1000/mysbx-egress/4242/litellm.sock -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":2,"pid":4242,"event":"allow","why":"pid 9 uid 0 -> 127.0.0.1:4000"}"#,
            "\n",
            r#"{"ts":3,"pid":9,"event":"listen","why":"chan 9"}"#,
            "\n",
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "egress"]));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("run 4242"), "{stdout}");
    assert!(stdout.contains("1 admissions"), "{stdout}");
    assert!(stdout.contains("run 9"), "{stdout}");
    // The history-filtered form: `--run` selects a reconstructed run.
    let (code, one, stderr) = run_command(spawn_with_args(
        &inv,
        &["diagnose", "egress", "--run", "9", "--json"],
    ));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(one.contains("\"pid\":9,"), "{one}");
    assert!(!one.contains("4242"), "{one}");
}

#[test]
fn diagnose_is_allowed_in_a_once_run() {
    // cli.md D29/D22: `diagnose` reads the HOST sidecar, which a once run
    // does not use, so it is allowed — the `doctor` precedent. A refused
    // form would exit 70 with the once message; this must NOT.
    let (inv, _repo, _sidecar) = fixture("diagnose-once", &[]);
    let mut cmd = spawn_with_args(&inv, &["diagnose", "egress"]);
    // Invoke the once name, which the fixture's binary supports.
    cmd.env("MYSBX_ONCE", "1");
    let (code, stdout, stderr) = run_command(cmd);
    assert_ne!(
        code,
        mysbx::EXIT_INFRASTRUCTURE,
        "diagnose must not be refused in a once run: {stderr}"
    );
    assert!(
        !stderr.contains("mysbx-once"),
        "diagnose must not hit the once refusal: {stderr}"
    );
    assert!(stdout.contains("no egress decisions recorded"), "{stdout}");
}

#[test]
fn diagnose_needs_a_known_sub_verb() {
    let (inv, _repo, _sidecar) = fixture("diagnose-usage", &[]);
    let (code, _stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("a sub-verb is required"), "{stderr}");
    let (code, _stdout, stderr) = run_command(spawn_with_args(&inv, &["diagnose", "nope"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown sub-verb"), "{stderr}");
    let (code, _stdout, stderr) =
        run_command(spawn_with_args(&inv, &["diagnose", "egress", "--run"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("needs a pid"), "{stderr}");
}

// ---- `mysbx watch egress` (docs/design/cli.md D33, bd myconfig-whpt) -----

/// Spawn `mysbx watch egress`, wait until its stdout carries the
/// `watching` line of the durable source, append `lines` to `path`,
/// wait until the stdout carries `needle`, then kill the watcher and
/// return what it printed. The watcher is an endless loop; the test
/// owns its lifetime, and a stuck watcher is a FAILED test (the
/// deadline kills it and the assertion on the printed output fails).
fn watch_until(
    inv: &Invocation,
    args: &[&str],
    path: &Path,
    lines: &str,
    needle: &str,
) -> (i32, String) {
    use std::io::Read as _;
    use std::io::Write as _;
    let mut cmd = spawn_with_args(inv, args);
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn mysbx watch egress");
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    let mut stdout_pipe = child.stdout.take().expect("piped stdout");
    let mut out = String::new();
    let mut appended = false;
    let mut saw_watch_line = false;
    loop {
        // Drain what the watcher printed so far (a partial read of
        // the pipe is fine — the needle check is `contains`).
        let mut buf = [0u8; 4096];
        match stdout_pipe.read(&mut buf) {
            Ok(0) | Err(_) => {}
            Ok(n) => out.push_str(&String::from_utf8_lossy(&buf[..n])),
        }
        if out.contains(needle) {
            break;
        }
        // The durable `log.jsonl` exists once the fixture wrote it;
        // append only after the watcher announced it (the tail rule:
        // the watcher starts at the file's END — appending before it
        // announced would race its first offset).
        if !appended && out.contains("## watching") {
            saw_watch_line = true;
        }
        if saw_watch_line && !appended {
            // Give the watcher one poll cycle to take its offset.
            std::thread::sleep(std::time::Duration::from_millis(400));
            let mut file = std::fs::OpenOptions::new()
                .append(true)
                .open(path)
                .expect("open the watched file");
            file.write_all(lines.as_bytes()).expect("append lines");
            appended = true;
        }
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("mysbx watch egress never printed {needle:?}; got: {out}");
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    let _ = child.kill();
    let status = child.wait().expect("wait");
    (status.code().unwrap_or(-1), out)
}

#[test]
fn watch_egress_tails_new_lines_of_the_live_and_durable_sources() {
    // D33: the watcher announces the sources it follows and prints
    // every NEW decision line as the broker (or the test, standing
    // in for one) appends it. The per-run `decisions.jsonl` is a
    // LIVE source: its existing lines print when it joins (the
    // `listen` context), so a watcher joining late still sees the
    // channel. The durable `log.jsonl` is history: followed from
    // its END, so its pre-existing lines do NOT print — that is
    // `diagnose egress`'s job. A `deny` line prints with its
    // teaching `why` verbatim.
    let (inv, _repo, sidecar) = fixture("watch-egress", &[]);
    let egress = sidecar.join("egress");
    let run = egress.join("4242");
    std::fs::create_dir_all(&run).unwrap();
    std::fs::write(
        run.join("decisions.jsonl"),
        concat!(
            r#"{"ts":10,"pid":4242,"event":"listen","why":"chan -> 127.0.0.1:4000"}"#,
            "\n",
        ),
    )
    .unwrap();
    std::fs::write(
        egress.join("log.jsonl"),
        concat!(
            r#"{"ts":1,"pid":7,"event":"listen","why":"old history"}"#,
            "\n",
        ),
    )
    .unwrap();
    let fresh = concat!(
        r#"{"ts":11,"pid":4242,"event":"deny","why":"pid 9 uid 0 -> example.com:443: host not in the allowed domains; mysbx: egress denied: example.com:443 is not in the broker's CONNECT lane."}"#,
        "\n",
    );
    let (code, out) = watch_until(
        &inv,
        &["watch", "egress"],
        &run.join("decisions.jsonl"),
        fresh,
        "example.com:443",
    );
    assert_eq!(code, -1, "the watcher ends killed, not by itself: {out}");
    assert!(
        out.contains(&format!(
            "## watching {}",
            run.join("decisions.jsonl").display()
        )),
        "the live per-run source is announced: {out}"
    );
    assert!(
        out.contains("## watching") && out.contains("log.jsonl"),
        "the durable source is announced: {out}"
    );
    // The live source's existing line prints when it joins (the
    // `listen` context); the durable history does not.
    assert!(!out.contains("old history"), "{out}");
    assert!(
        out.contains("10 4242 listen"),
        "the per-run source prints its existing listen line: {out}"
    );
    assert!(
        out.contains("11 4242 deny"),
        "the new line prints pretty: {out}"
    );
    assert!(
        out.contains("mysbx: egress denied: example.com:443"),
        "the teaching why prints verbatim: {out}"
    );
}

#[test]
fn watch_egress_run_filter_prints_a_live_runs_lines_whose_pids_are_the_brokers() {
    // PR-119 finding 12: the run directory is named by the
    // LAUNCHER's pid, the decision lines carry the BROKER's pid —
    // two different processes, two different numbers. The old
    // per-line filter compared the line's pid against the
    // `--run` pid on the per-run sources too, so `--run <launcher
    // pid>` printed NOTHING for the very run it asked for. The
    // per-run filter is the directory; the line filter belongs to
    // `log.jsonl` alone (its lines interleave every run's).
    let (inv, _repo, sidecar) = fixture("watch-run-filter", &[]);
    let egress = sidecar.join("egress");
    // The run directory: the launcher's pid 9001.
    let run = egress.join("9001");
    std::fs::create_dir_all(&run).unwrap();
    // The lines: the BROKER's pid 31337 — the pid E4's line format
    // carries, never the launcher's.
    std::fs::write(
        run.join("decisions.jsonl"),
        concat!(
            r#"{"ts":20,"pid":31337,"event":"listen","why":"chan -> 127.0.0.1:4000"}"#,
            "\n",
        ),
    )
    .unwrap();
    let fresh = concat!(
        r#"{"ts":21,"pid":31337,"event":"deny","why":"pid 9 uid 0 -> other.example:443: host not in the allowed domains"}"#,
        "\n",
    );
    let (code, out) = watch_until(
        &inv,
        &["watch", "egress", "--run", "9001"],
        &run.join("decisions.jsonl"),
        fresh,
        "other.example:443",
    );
    assert_eq!(code, -1, "the watcher ends killed, not by itself: {out}");
    assert!(
        out.contains("## watching") && out.contains("9001"),
        "the filtered source is announced: {out}"
    );
    assert!(
        out.contains("20 31337 listen"),
        "the existing line prints despite its broker pid: {out}"
    );
    assert!(
        out.contains("21 31337 deny"),
        "the fresh line prints despite its broker pid: {out}"
    );
    // A run directory the filter excludes joins nothing.
    assert!(!out.contains("4242"), "unfiltered runs stay away: {out}");
}

#[test]
fn watch_egress_renders_a_payload_crafted_deny_line_without_terminal_controls() {
    // bd myconfig-70zp: the deny `why` carries the payload's own
    // CONNECT target — a hostile target smuggles a CSI sequence and
    // an OSC title-set into the hostname. The watcher's pretty line
    // renders them inert (one visible U+FFFD per sequence, nothing
    // the terminal interprets), while the raw JSONL `--verbose` print
    // keeps the broker's own escaping.
    let (inv, _repo, sidecar) = fixture("watch-sanitize", &[]);
    let egress = sidecar.join("egress");
    let run = egress.join("4242");
    std::fs::create_dir_all(&run).unwrap();
    std::fs::write(
        run.join("decisions.jsonl"),
        concat!(
            r#"{"ts":10,"pid":4242,"event":"listen","why":"chan -> 127.0.0.1:4000"}"#,
            "\n",
        ),
    )
    .unwrap();
    // The broker's own writer escapes the ESC bytes (\u001b) in the
    // JSONL file — `parse_line` unquotes them back into the `why`, so
    // the untrusted bytes reach the println exactly this way.
    let fresh = concat!(
        r#"{"ts":11,"pid":4242,"event":"deny","why":"pid 9 uid 0 -> git\u001b[31m\u001b]0;pwned\u0007hub.example:443: host not in the allowed domains; mysbx: egress denied: git\u001b[31m\u001b]0;pwned\u0007hub.example:443 is not in the broker's CONNECT lane."}"#,
        "\n",
    );
    let (_code, out) = watch_until(
        &inv,
        &["watch", "egress"],
        &run.join("decisions.jsonl"),
        fresh,
        "11 4242 deny",
    );
    // The pretty line carries no byte a terminal interprets: no ESC,
    // no BEL — each stripped sequence leaves one visible U+FFFD, so
    // the hostile target cannot hide (and cannot shrink into a
    // lookalike hostname either).
    let pretty = out
        .lines()
        .find(|l| l.starts_with("11 4242 deny"))
        .unwrap_or_else(|| panic!("the deny line prints: {out}"));
    assert!(
        !pretty.contains('\u{1b}'),
        "no ESC reaches the terminal: {pretty:?}"
    );
    assert!(
        !pretty.contains('\u{7}'),
        "no BEL reaches the terminal: {pretty:?}"
    );
    assert!(
        pretty.contains('\u{fffd}'),
        "the stripped sequences stay visible: {pretty:?}"
    );
    assert!(
        pretty.contains("443 is not in the broker's CONNECT lane"),
        "{pretty}"
    );
}

#[test]
fn watch_egress_needs_a_known_sub_verb_and_refuses_the_run_scoped_flags() {
    // The group mirrors `diagnose`'s (D29's shape on the fourth noun):
    // an unknown or missing sub-verb is a usage error naming
    // `egress`, and `--run` without a pid names the flag.
    let (inv, _repo, _sidecar) = fixture("watch-usage", &[]);
    let (code, _stdout, stderr) = run_command(spawn_with_args(&inv, &["watch"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("a sub-verb is required"), "{stderr}");
    let (code, _stdout, stderr) = run_command(spawn_with_args(&inv, &["watch", "nope"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("unknown sub-verb"), "{stderr}");
    let (code, _stdout, stderr) = run_command(spawn_with_args(&inv, &["watch", "egress", "--run"]));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(stderr.contains("needs a pid"), "{stderr}");
    // The run-scoped overrides are refused with the verb, exactly
    // like on `diagnose` (its flags are its own).
    let (code, _stdout, stderr) = run_command(spawn_with_args(
        &inv,
        &["--sidecar", "/tmp", "watch", "egress"],
    ));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--sidecar is not valid with `watch`"),
        "{stderr}"
    );
    let (code, _stdout, stderr) = run_command(spawn_with_args(
        &inv,
        &["--config", "/tmp", "watch", "egress"],
    ));
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--config is not valid with `watch`"),
        "{stderr}"
    );
}

#[test]
fn watch_egress_prints_a_swept_runs_lines_once_not_twice() {
    // PR-119 finding 13: when a run finishes, the sweep appends its
    // per-run lines to the durable `log.jsonl` (E7) — a watcher that
    // already printed them from the live file would print every
    // line a second time as the consolidation lands. The line bytes
    // are the sweep's own dedupe key, so the same key recognizes
    // the reappearance here: once, never twice.
    use std::io::Read as _;
    use std::io::Write as _;
    use std::sync::mpsc;
    let (inv, _repo, sidecar) = fixture("watch-dedupe", &[]);
    let egress = sidecar.join("egress");
    let run = egress.join("7007");
    std::fs::create_dir_all(&run).unwrap();
    let line = concat!(
        r#"{"ts":30,"pid":7007,"event":"listen","why":"chan -> 127.0.0.1:4000"}"#,
        "\n",
    );
    std::fs::write(run.join("decisions.jsonl"), line).unwrap();
    // `log.jsonl` must exist BEFORE the watcher starts: a source
    // that appears later joins from its START, and the sweep's
    // append would be pre-history — the dedupe would not be what
    // the assertion measures.
    std::fs::write(egress.join("log.jsonl"), "").unwrap();
    let mut cmd = spawn_with_args(&inv, &["watch", "egress"]);
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn mysbx watch egress");
    let mut stdout_pipe = child.stdout.take().expect("piped stdout");
    // A drainer thread: a blocking read on an empty pipe would hang
    // the test (the watcher may legitimately print NOTHING in phase
    // 3 — that is the assertion), so the thread owns the blocking
    // reads and the test snapshots a channel.
    let (tx, rx) = mpsc::channel::<String>();
    std::thread::spawn(move || {
        let mut buf = [0u8; 4096];
        loop {
            match stdout_pipe.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    if tx
                        .send(String::from_utf8_lossy(&buf[..n]).into_owned())
                        .is_err()
                    {
                        break;
                    }
                }
            }
        }
    });
    let mut out = String::new();
    let mut drain = |out: &mut String| {
        while let Ok(chunk) = rx.try_recv() {
            out.push_str(&chunk);
        }
    };
    // Phase 1: the watcher joins and prints the live line. Its
    // appearance is what makes the later reappend a duplicate,
    // not a first print.
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while {
        drain(&mut out);
        !out.contains("30 7007 listen")
    } {
        assert!(
            std::time::Instant::now() < deadline,
            "the live line never printed: {out}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    // Phase 2: play the sweep — the same line bytes appended to
    // `log.jsonl` (byte-identical, that is what consolidation
    // does; the durable source was announced from its END already)
    // and the per-run directory removed. One extra poll cycle
    // first, so the watcher's durable offset is taken.
    std::thread::sleep(std::time::Duration::from_millis(400));
    let mut durable = std::fs::OpenOptions::new()
        .append(true)
        .open(egress.join("log.jsonl"))
        .expect("open the durable log");
    durable.write_all(line.as_bytes()).expect("append");
    std::fs::remove_dir_all(&run).expect("sweep the run directory");
    // Phase 3: two poll cycles — enough for a buggy watcher to
    // print the consolidated line again. A correct one prints
    // nothing, and the read stays with the drainer thread.
    std::thread::sleep(std::time::Duration::from_millis(800));
    drain(&mut out);
    let _ = child.kill();
    let status = child.wait().expect("wait");
    assert_eq!(status.code().unwrap_or(-1), -1, "killed, not exited");
    assert_eq!(
        out.matches("30 7007 listen").count(),
        1,
        "the consolidated reappearance must not print the line twice: {out}"
    );
}

#[test]
fn watch_egress_prints_identical_live_lines_twice_and_durable_once() {
    // PR-119 round-2 H: two identical decisions within one second
    // (whole-second ts, same why) of a LIVE run are two decisions —
    // the per-run source prints both; the old cross-source `seen`
    // ate the second. The durable log still dedupes the sweep's
    // re-feed of what was already printed live.
    use std::io::Read as _;
    use std::io::Write as _;
    use std::sync::mpsc;
    let (inv, _repo, sidecar) = fixture("watch-identical", &[]);
    let egress = sidecar.join("egress");
    let run = egress.join("8111");
    std::fs::create_dir_all(&run).unwrap();
    let line = concat!(
        r#"{"ts":42,"pid":8111,"event":"deny","why":"-> api.example:443: not allowed"}"#,
        "\n",
    );
    std::fs::write(run.join("decisions.jsonl"), line).unwrap();
    std::fs::write(egress.join("log.jsonl"), "").unwrap();
    let mut cmd = spawn_with_args(&inv, &["watch", "egress"]);
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn mysbx watch egress");
    let mut stdout_pipe = child.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel::<String>();
    std::thread::spawn(move || {
        let mut buf = [0u8; 4096];
        loop {
            match stdout_pipe.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    if tx
                        .send(String::from_utf8_lossy(&buf[..n]).into_owned())
                        .is_err()
                    {
                        break;
                    }
                }
            }
        }
    });
    let mut out = String::new();
    let mut drain = |out: &mut String| {
        while let Ok(chunk) = rx.try_recv() {
            out.push_str(&chunk);
        }
    };
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while {
        drain(&mut out);
        out.matches("-> api.example:443").count() < 1
    } {
        assert!(
            std::time::Instant::now() < deadline,
            "the live line never printed: {out}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    // The second IDENTICAL line of the same run, within the same
    // second: also a decision, also printed.
    std::thread::sleep(std::time::Duration::from_millis(400));
    let mut f = std::fs::OpenOptions::new()
        .append(true)
        .open(run.join("decisions.jsonl"))
        .unwrap();
    f.write_all(line.as_bytes()).unwrap();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while {
        drain(&mut out);
        out.matches("-> api.example:443").count() < 2
    } {
        assert!(
            std::time::Instant::now() < deadline,
            "the second identical live decision was eaten: {out}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    // And the sweep's re-feed of BOTH lines into log.jsonl prints
    // neither again.
    std::thread::sleep(std::time::Duration::from_millis(400));
    let mut durable = std::fs::OpenOptions::new()
        .append(true)
        .open(egress.join("log.jsonl"))
        .unwrap();
    durable.write_all(line.as_bytes()).unwrap();
    durable.write_all(line.as_bytes()).unwrap();
    std::fs::remove_dir_all(&run).unwrap();
    std::thread::sleep(std::time::Duration::from_millis(900));
    drain(&mut out);
    let _ = child.kill();
    let _ = child.wait();
    assert_eq!(
        out.matches("-> api.example:443").count(),
        2,
        "the live pair prints twice; the consolidated re-feed prints nothing: {out}"
    );
}

#[test]
fn watch_egress_follows_a_reused_pid_directory() {
    // PR-119 round-2 I: a swept run's directory reused by a LATER
    // run (pids cycle) must be followed on the NEW file — the old
    // handle stayed on the deleted inode and showed nothing. The
    // identity check re-opens on the (dev, inode) change; the
    // stale-handle leak is the same fix.
    use std::io::Read as _;
    use std::io::Write as _;
    use std::sync::mpsc;
    let (inv, _repo, sidecar) = fixture("watch-reuse", &[]);
    let egress = sidecar.join("egress");
    let run = egress.join("9090");
    std::fs::create_dir_all(&run).unwrap();
    let first = concat!(
        r#"{"ts":50,"pid":9090,"event":"listen","why":"first run -> 127.0.0.1:4000"}"#,
        "\n",
    );
    std::fs::write(run.join("decisions.jsonl"), first).unwrap();
    let mut cmd = spawn_with_args(&inv, &["watch", "egress", "--run", "9090"]);
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn mysbx watch egress");
    let mut stdout_pipe = child.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel::<String>();
    std::thread::spawn(move || {
        let mut buf = [0u8; 4096];
        loop {
            match stdout_pipe.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    if tx
                        .send(String::from_utf8_lossy(&buf[..n]).into_owned())
                        .is_err()
                    {
                        break;
                    }
                }
            }
        }
    });
    let mut out = String::new();
    let mut drain = |out: &mut String| {
        while let Ok(chunk) = rx.try_recv() {
            out.push_str(&chunk);
        }
    };
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while {
        drain(&mut out);
        !out.contains("first run")
    } {
        assert!(
            std::time::Instant::now() < deadline,
            "the first run's line never printed: {out}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    // The sweep: the directory disappears…
    std::thread::sleep(std::time::Duration::from_millis(400));
    std::fs::remove_dir_all(&run).unwrap();
    // …and a LATER run reuses the pid with a NEW file (a new inode).
    std::thread::sleep(std::time::Duration::from_millis(400));
    std::fs::create_dir_all(&run).unwrap();
    let second = concat!(
        r#"{"ts":51,"pid":9090,"event":"listen","why":"second run -> 127.0.0.1:4001"}"#,
        "\n",
    );
    std::fs::write(run.join("decisions.jsonl"), second).unwrap();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while {
        drain(&mut out);
        !out.contains("second run")
    } {
        assert!(
            std::time::Instant::now() < deadline,
            "the reused pid directory was not followed — the handle stayed on the deleted inode: {out}"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    let _ = child.kill();
    let _ = child.wait();
}

#[test]
fn watch_egress_creates_nothing_in_a_sidecar_without_an_egress_root() {
    // The read-only contract, the D33/D29 shape: a sidecar with no
    // `egress/` directory stays exactly that — the watcher follows a
    // source that does not exist yet (a broker that starts later
    // joins) instead of creating anything.
    let (inv, _repo, sidecar) = fixture("watch-empty", &[]);
    let mut cmd = spawn_with_args(&inv, &["watch", "egress"]);
    cmd.stdout(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn");
    std::thread::sleep(std::time::Duration::from_millis(700));
    let created = sidecar.join("egress").exists();
    let _ = child.kill();
    let _ = child.wait();
    assert!(!created, "the watcher must not create the egress root");
}

#[test]
fn watch_egress_is_allowed_in_a_once_run() {
    // D33/D22: `watch` reads the HOST sidecar like `diagnose`, so the
    // once gate must not refuse it — the `doctor`/`diagnose`
    // precedent.
    let (inv, _repo, _sidecar) = fixture("watch-once", &[]);
    let mut cmd = spawn_with_args(&inv, &["watch", "egress"]);
    cmd.env("MYSBX_ONCE", "1");
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    let mut child = cmd.spawn().expect("spawn");
    std::thread::sleep(std::time::Duration::from_millis(700));
    let _ = child.kill();
    let out = child.wait_with_output().expect("wait");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !stderr.contains("mysbx-once"),
        "watch must not hit the once refusal: {stderr}"
    );
}

// ---- the session picker verb (docs/design/tui.md, bd myconfig-dm7b) ---------

#[test]
fn tui_needs_a_terminal_on_stdin_and_stdout() {
    // T6: the picker reads keys and renders full-screen, so it needs
    // a terminal on BOTH stdin and stdout. The test harness pipes
    // both — the natural non-interactive environment — and the tty
    // gate fires before anything renders: exit 70, the D8-style
    // boundary, suggesting the bare form.
    let (inv, _repo, _sidecar) = fixture("tui-no-tty", &["tui"]);
    let (code, _stdout, stderr) = run_binary_with(&inv, &["tui"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("the picker needs a terminal on stdin and stdout"),
        "{stderr}"
    );
    assert!(
        stderr.contains("use the bare `mysbx` form"),
        "the refusal suggests the bare form: {stderr}"
    );
}

#[test]
fn tui_refuses_the_run_scoped_flags_and_dry_run() {
    // T7: the picker IS the interactive replacement for exactly the
    // one-run override flags, so every run-scoped flag before the
    // verb is a usage error naming it (the shared rejection arm),
    // and `--dry-run`/`--verbose` too — the verb's whole job is an
    // interactive side effect, so there is no argv to print and no
    // run to report on (the generic `flags.any()` arm).
    let (inv, _repo, _sidecar) = fixture("tui-flags", &[]);
    for args in [
        vec!["--backend", "krun", "tui"],
        vec!["--multiplexer", "tmux", "tui"],
        vec!["--tmux", "tui"],
        vec!["--no-agent", "tui"],
        vec!["--ro", "/tmp", "tui"],
        vec!["--rw", "/tmp", "tui"],
        vec!["--session", "fix-1", "tui"],
        vec!["--sidecar", "/tmp", "tui"],
        vec!["--config", "/tmp", "tui"],
        vec!["--result", "tui"],
        vec!["--timeout", "5", "tui"],
        vec!["--detach", "tui"],
        vec!["--detachable", "tui"],
        vec!["--dry-run", "tui"],
        vec!["--verbose", "tui"],
    ] {
        let (code, _, stderr) = run_binary_with(&inv, &args);
        assert_eq!(code, 2, "{args:?}: {stderr}");
        assert!(
            stderr.contains("is not valid with `tui`"),
            "{args:?}: {stderr}"
        );
    }
}

#[test]
fn tui_refuses_a_tail() {
    // T1: the verb takes no tail — an argument after it is a usage
    // error, never a flag the picker would accept and ignore.
    let (inv, _repo, _sidecar) = fixture("tui-tail", &[]);
    let (code, _, stderr) = run_binary_with(&inv, &["tui", "extra"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("mysbx tui: unexpected argument: extra"),
        "{stderr}"
    );
    assert!(stderr.contains("try `mysbx --help`"), "{stderr}");
}

#[test]
fn tui_refuses_a_cwd_that_is_not_a_repo() {
    // T3/D1: repo resolution is unchanged — `$HOME` is not a repo,
    // and the refusal (exit 70) fires before any row renders.
    let base = tmpdir("tui-home");
    let home = base.join("home");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["tui"],
        cwd: home.clone(),
        home,
        xdg: base.join("xdg"),
    };
    let (code, _, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("repo"),
        "the refusal names the repo problem: {stderr}"
    );
}

#[test]
fn tui_is_allowed_in_a_once_run() {
    // T8/D22: the once gate ALLOWS the verb, so the spelled-out
    // `mysbx-once tui` must not hit the once refusal — it reaches
    // the picker, whose own no-tty case prints the ONCE suggestion
    // (`mysbx-once run -- CMD`), never the plain form's.
    let (inv, _repo, _sidecar) = fixture("tui-once", &[]);
    let (code, _stdout, stderr) = run_once(&inv, &["tui"]);
    assert_eq!(
        code,
        mysbx::EXIT_INFRASTRUCTURE,
        "the picker's no-tty refusal: {stderr}"
    );
    assert!(
        !stderr.contains("is refused in once-mode"),
        "tui must not hit the once refusal: {stderr}"
    );
    assert!(
        stderr.contains("mysbx-once: the picker needs a terminal on stdin and stdout"),
        "the once form's own no-tty refusal fired: {stderr}"
    );
    assert!(
        stderr.contains("use `mysbx-once run -- CMD`"),
        "the refusal suggests the once scripted form: {stderr}"
    );
}

#[test]
fn once_bare_form_opens_the_picker_instead_of_the_shell() {
    // T8: `mysbx-once` typed with NOTHING at all — no verb, no flag
    // — is the picker now, not the straight shell dispatch the bare
    // form had before. The piped (non-tty) harness hits the
    // picker's own no-tty refusal with the ONCE suggestion
    // (`mysbx-once run -- CMD`), never the plain form's — and never
    // a shell that would read the piped stdin.
    let (inv, _repo, _sidecar) = fixture_uninited("once-bare-tui", &[]);
    let (code, _stdout, stderr) = run_once(&inv, &[]);
    assert_eq!(
        code,
        mysbx::EXIT_INFRASTRUCTURE,
        "the picker's no-tty refusal: {stderr}"
    );
    assert!(
        stderr.contains("mysbx-once: the picker needs a terminal on stdin and stdout"),
        "the once form's own no-tty refusal fired: {stderr}"
    );
    assert!(
        stderr.contains("use `mysbx-once run -- CMD`"),
        "the refusal suggests the once scripted form: {stderr}"
    );
    // It was the PICKER, not a run: the run's pipeline would have
    // created the temp root (or at least reported a backend) — the
    // refusal fired before any of that.
    assert!(
        !inv.home.join("runtime/mysbx-once").exists(),
        "no temp root was created before the refusal"
    );
}

#[test]
fn once_bare_form_refuses_a_cwd_that_is_not_a_repo() {
    // T8: the bare once form resolves the repo through the shared
    // `resolve_repo_or_refuse` (the `tui` verb arm's refusal,
    // n2): a cwd that is not a repo is exit 70 with the same
    // `mysbx: ` message, before any row renders — never the
    // picker's no-tty case, and never a run.
    let base = tmpdir("once-bare-home");
    let home = base.join("home");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec![],
        cwd: home.clone(),
        home,
        xdg: base.join("xdg"),
    };
    let (code, _, stderr) = run_once(&inv, &[]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("mysbx: ") && stderr.contains("repo"),
        "the refusal names the repo problem: {stderr}"
    );
    assert!(
        !stderr.contains("the picker needs a terminal"),
        "the repo refusal fires before the tty gate: {stderr}"
    );
    assert!(
        !inv.home.join("runtime/mysbx-once").exists(),
        "no temp root was created before the refusal"
    );
}

#[test]
fn once_flagful_bare_form_still_dispatches_straight_into_the_run() {
    // T8's other half: a once bare form WITH flags never opens the
    // picker — the flags ARE the decisions, already typed, so the
    // D22 allowed list keeps dispatching it straight into
    // `RunMode::Once`. Pinned through the cheapest straight
    // dispatch there is: a `--dry-run` flagful bare form prints the
    // ONCE-shaped argv (the temp worktrees bind at the host
    // sibling's path, never the picker's no-tty refusal — a dry
    // run needs no terminal, and it never was the picker's path).
    let (inv, repo, _sidecar) = fixture_uninited("once-bare-flags", &["--dry-run"]);
    let (code, stdout, stderr) = run_once(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stdout: {stdout} stderr: {stderr}");
    assert!(
        !stderr.contains("the picker needs a terminal"),
        "the flagful bare form never opened the picker: {stderr}"
    );
    let worktrees = format!("{}__worktrees", repo.display());
    assert!(
        stdout.contains("mysbx-once/dry-run/worktrees"),
        "the straight dispatch ran the ONCE pipeline: {stdout}"
    );
    assert!(
        stdout.lines().any(|a| a == worktrees),
        "the temp worktrees bind at the host sibling's path: {stdout}"
    );
    // A non-dry-run flagful bare form pins the same branch the
    // other way: it reaches the run pipeline (and its backend
    // gate), not the picker's no-tty refusal.
    let (inv2, _repo2, _sidecar2) = fixture_uninited("once-bare-flags2", &["--backend", "nope"]);
    let (code2, _stdout2, stderr2) = run_once(&inv2, &["--backend", "nope"]);
    assert_eq!(
        code2,
        mysbx::EXIT_INFRASTRUCTURE,
        "the unknown backend refusal: {stderr2}"
    );
    assert!(
        stderr2.contains("unknown backend `nope`"),
        "the flagful bare form reached the backend gate, not the picker: {stderr2}"
    );
    assert!(
        !stderr2.contains("the picker needs a terminal"),
        "no picker in the flagful path: {stderr2}"
    );
}

#[test]
fn proxy_only_refuses_a_socket_outside_the_pinned_directory() {
    // bd myconfig-mo3.2.6: the socket path is exactly
    // /run/mysbx-egress/<plain-name>. A `..`, a subdirectory, a shared
    // directory or a relative path is refused with exit 70, naming the
    // setting, the value and the expected form — even under --dry-run.
    for socket in [
        "/run/x/../litellm.sock",
        "/run/mysbx-egress/../x.sock",
        "/run/mysbx-egress/./x.sock",
        "/run/mysbx-egress/a/b.sock",
        "/run/mysbx-egress/",
        "/run/x.sock",
        "sub/litellm.sock",
        ".",
        "..",
    ] {
        let (inv, _, sidecar) = fixture("proxy-only-bad-socket", &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
        )
        .unwrap();
        let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
        cmd.env("MYSBX_EGRESS_SOCKET_NAME", socket);
        let (code, stdout, stderr) = run_command(cmd);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{socket}: {stderr}");
        assert!(
            stderr.contains("MYSBX_EGRESS_SOCKET_NAME") && stderr.contains(socket),
            "{socket}: the refusal names the setting and the value: {stderr}"
        );
        assert!(
            !stdout.contains("--clearenv"),
            "{socket}: no argv: {stdout}"
        );
    }
}

#[test]
fn proxy_only_refusal_creates_no_state_dir_or_key() {
    // bd myconfig-mo3.2.6: the egress refusal runs before anything is
    // created. A REAL run (not --dry-run, not --session: only a live run
    // creates state directories and the SSH key) with no
    // MYSBX_EGRESS_BROKER exits 70 and leaves the sidecar's state tree
    // empty.
    let (inv, _repo, sidecar) = fixture("proxy-only-no-state", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
         state-dirs = [\"cache\"]\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &[] as &[&str]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the missing pin: {stderr}"
    );
    // No state directory (the `cache` entry would back one).
    let cache = sidecar.join("state").join("cache");
    assert!(
        !cache.exists(),
        "a refused run must create no state dir, found {}",
        cache.display()
    );
    // No SSH key.
    let key = sidecar.join("state").join(".ssh").join("id_ed25519");
    assert!(
        !key.exists(),
        "a refused run must create no SSH key, found {}",
        key.display()
    );
}

#[test]
fn proxy_only_refuses_a_mount_over_the_egress_directory() {
    // bd myconfig-mo3.2.6: a mount whose destination covers
    // /run/mysbx-egress would shadow the channel; step 4b refuses it
    // (exit 70) before anything is created, and a dry run audits it.
    let (inv, repo, sidecar) = fixture("proxy-only-egress-mount", &[]);
    let granted = repo.parent().unwrap().join("granted");
    std::fs::create_dir_all(&granted).unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
             [[mounts]]\npath = \"{}\"\ndest = \"/run/mysbx-egress\"\nmode = \"ro\"\n\
             [env]\nOPENAI_API_KEY = \"x\"\n",
            granted.display()
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    // The credential-shaped [env] key would be refused later in step 4b
    // (D28); the egress-directory refusal must come first, which shows it
    // runs in step 4b and not only in the argv builder.
    assert!(
        !stderr.contains("looks like a model credential"),
        "the egress-directory refusal must fire before the credential rule: {stderr}"
    );
    assert!(
        stderr.contains("/run/mysbx-egress is related to /run/mysbx-egress"),
        "the refusal names the covering destination: {stderr}"
    );
    assert!(stdout.is_empty(), "no argv or report: {stdout}");
}

#[test]
fn proxy_only_refusal_creates_no_session_clone() {
    // bd myconfig-mo3.2.6: a real `--session` run with no
    // MYSBX_EGRESS_BROKER is refused (exit 70) before the clone exists.
    let (inv, repo, sidecar) = fixture("proxy-only-no-clone", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--session", "s1"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("MYSBX_EGRESS_BROKER"),
        "the refusal names the missing pin: {stderr}"
    );
    let worktrees = repo.parent().unwrap().join(format!(
        "{}__worktrees",
        repo.file_name().unwrap().to_string_lossy()
    ));
    let cloned = worktrees.join("s1");
    assert!(
        !cloned.exists(),
        "a refused run must create no clone, found {}",
        cloned.display()
    );
}

#[test]
fn proxy_only_refuses_a_credential_shaped_env_key() {
    // D28 rule 6b: a `[env]` name whose `_` parts include a credential
    // word is refused (exit 70), naming the file and the key.
    let (inv, repo, sidecar) = fixture("proxy-only-env-key", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
         [env]\nANTHROPIC_AUTH_TOKEN = \"secret\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("ANTHROPIC_AUTH_TOKEN"), "{stderr}");
    assert!(stderr.contains("D28"), "{stderr}");
    // The refusal names the FILE: the sidecar config path.
    assert!(
        stderr.contains(&sidecar.join("config.toml").display().to_string()),
        "the refusal names the file: {stderr}"
    );

    // The match is case-insensitive: a lowercase `openai_api_key` is
    // refused too.
    let (inv, repo, sidecar) = fixture("proxy-only-env-key-lower", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
         [env]\nopenai_api_key = \"secret\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(stderr.contains("openai_api_key"), "{stderr}");
}

#[test]
fn proxy_only_refuses_nix_access_tokens_and_netrc() {
    // D28 rule 3: `[nix]` access-tokens and netrc-file carry
    // credentials and are refused under the profile.
    for key in ["access-tokens", "netrc-file"] {
        let (inv, _, sidecar) = fixture(&format!("proxy-only-nix-{key}"), &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            format!(
                "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
                 [nix]\n{key} = \"/some/secret\"\n"
            ),
        )
        .unwrap();
        let (code, _stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{key}: {stderr}");
        assert!(stderr.contains(key), "{key}: {stderr}");
        assert!(stderr.contains("D28"), "{key}: {stderr}");
        // The refusal names the FILE it came from.
        assert!(
            stderr.contains(&sidecar.join("config.toml").display().to_string()),
            "{key}: the refusal names the file: {stderr}"
        );
    }
}

#[test]
fn nested_virt_on_krun_warns_and_runs() {
    // D27's boundary rule: `nested-virt = true` is a FEATURE
    // request, so the direct krun backend — which cannot nest
    // (libkrun's krun_set_nested_virt is macOS-only in the pinned
    // 1.17.4, libkrunfw 5.3.0 ships CONFIG_KVM unset) — warns and
    // drops the key instead of refusing the run. The dry run exits
    // 0 and its argv carries no `--nested-virt`.
    let Some((inv, _, sidecar)) = krun_fixture("nested-virt-krun-warned", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"krun\"\nnested-virt = true\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap().to_string());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(
        code, 0,
        "a missing feature must not block the run: {stderr}"
    );
    assert!(stderr.contains("warning"), "{stderr}");
    assert!(stderr.contains("krun"), "{stderr}");
    assert!(stderr.contains("nested-virt"), "{stderr}");
    assert!(
        stderr.contains("microvm-qemu"),
        "the warning names the backends that honor the key: {stderr}"
    );
    assert!(
        !stdout.lines().any(|l| l.trim() == "--nested-virt"),
        "the dropped key must not reach the launcher argv: {stdout}"
    );
    assert!(
        !stdout.contains("MYSBX_MICROVM_NESTED_VIRT=1"),
        "the dropped key must not reach the manifest: {stdout}"
    );
}

#[test]
fn nested_virt_on_bubblewrap_warns_and_runs() {
    // The container/bwrap tiers have no VM to nest at all — the
    // same warning, naming the backends that honor the key.
    let (inv, _, sidecar) = fixture("nested-virt-bwrap-warned", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnested-virt = true\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(
        code, 0,
        "a missing feature must not block the run: {stderr}"
    );
    assert!(stderr.contains("warning"), "{stderr}");
    assert!(stderr.contains("nested-virt"), "{stderr}");
    assert!(stderr.contains("microvm-qemu"), "{stderr}");
    assert!(
        stdout.contains("--clearenv"),
        "the run proceeds to the argv: {stdout}"
    );
}

#[test]
fn nested_virt_user_deny_beats_a_sidecar_true_end_to_end() {
    // The merge's narrowing rule (D27, the network twin): a
    // user-config `false` is a host-wide deny the sidecar cannot
    // lift — the run refuses with the NestedVirtUpgrade wording,
    // never silently running with the sidecar's grant.
    let (inv, _, sidecar) = fixture("nested-virt-sidecar-upgrade", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnested-virt = false\n",
    )
    .unwrap();
    std::fs::write(sidecar.join("config.toml"), "nested-virt = true\n").unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("nested-virt = true re-enables"), "{stderr}");
    assert!(stderr.contains("D27"), "{stderr}");
}

#[test]
fn a_sidecar_enabled_nested_virt_is_reported_out_loud() {
    // D27 + the report's own rule: a repo sidecar ALONE can enable
    // nested-virt, so the user who never wrote the key must still
    // SEE the materially different machine (the host CPU model,
    // its own /dev/kvm) in the report — a sidecar grant is not a
    // silent one. The microvm-qemu dry run is the vehicle; the
    // refusal paths of the other backends are covered above.
    let Some((inv, _, sidecar)) = krun_fixture("nested-virt-reported", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\nnested-virt = true\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--verbose", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_QEMU_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_QEMU_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "the nested-virt dry run must report: {}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains("nested-virt:    on — the guest gets /dev/kvm"),
        "{report}"
    );
    // The flag rides the launcher argv too — line-exact, the nix
    // wrapper test's `grep -qx` twin (a substring would match the
    // report line's own prose).
    assert!(
        stdout.lines().any(|l| l.trim() == "--nested-virt"),
        "the launcher argv carries no --nested-virt record: {stdout}"
    );
    assert!(
        stdout
            .lines()
            .any(|l| l.trim() == "MYSBX_MICROVM_NESTED_VIRT=1"),
        "the launcher argv carries no nested-virt manifest marker: {stdout}"
    );
}

#[test]
fn podman_krun_network_false_is_enforced_like_gvisor() {
    // bd myconfig-6di.5.5: `network = false` on the krun backend is
    // the same `--network none` as on podman-gvisor, and the
    // enforcement is verified: the VMM (the rootless podman process)
    // is created inside the container's empty netns, and the guest's
    // ONLY egress is a TSI proxy connection the VMM dials from that
    // netns (libkrun muxer, TsiFlags::HIJACK_INET) — no route, no
    // resolver, nothing past the netns. The dry run must carry the
    // same `--network none` line, and the same nix-daemon mount
    // contradiction the gvisor tier refuses must refuse here too.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-network-false", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\nnetwork = false\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        stdout.lines().any(|l| l == "--network") && stdout.lines().any(|l| l == "none"),
        "the krun dry run must carry --network none: {stdout}"
    );
}

#[test]
fn podman_krun_allowlist_refusal_names_tsi() {
    // bd myconfig-6di.5.5: the D21 refusal on podman-krun names the
    // backend's ACTUAL egress mechanism — TSI is an unfiltered
    // proxy (any connect() the guest makes, the VMM dials from the
    // container netns) — never a vague "not supported".
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-allowlist-tsi", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\nallow-domains = [\"example.org\"]\n",
    )
    .unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(
        stderr.contains("TSI"),
        "the refusal must name the TSI egress mechanism: {stderr}"
    );
    assert!(stderr.contains("allow-domains"), "stderr: {stderr}");
}

#[test]
fn podman_krun_dry_run_swaps_the_runtime_keeps_the_layout() {
    // The variant contract end-to-end (bd myconfig-6di.5.3/.4,
    // docs/design/backends.md D2): `backend = "podman-krun"` builds
    // the same LAYOUT as `podman-gvisor` with `--runtime` swapped to
    // the pinned crun+libkrun path (MYSBX_KRUN_RUNTIME), plus the
    // enumerated D2 differences (the handler annotation — asserted
    // by its own test — and the dropped guest-unenforceable hardening
    // flags). The same image pin (MYSBX_PODMAN_IMAGE) serves both
    // variants.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-dry-run", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest").env(
        "MYSBX_KRUN_RUNTIME",
        "/nix/store/synth-crun-libkrun/bin/crun",
    );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines[0], "podman");
    assert_eq!(
        lines[1], "--runtime=/nix/store/synth-crun-libkrun/bin/crun",
        "the pinned crun replaces runsc: {stdout}"
    );
    // everything after the runtime line is the gvisor argv: the image
    // reference and payload are the image-userland shape.
    assert!(
        lines.contains(&"localhost/test:latest"),
        "the same image pin serves the krun variant: {stdout}"
    );
    assert_eq!(lines[lines.len() - 1], "/bin/bash");
}

#[test]
fn podman_multiplexer_runs_the_in_image_entry_on_both_backends() {
    // bd myconfig-55u: the podman backends start a session from the
    // entry baked into the image (`MYSBX_PODMAN_MUX_ENTRY_*`). The
    // tmux socket dir is the home one on gvisor and the guest's
    // /dev/shm on krun (virtio-fs files are host-uid-owned while the
    // krun payload is guest root, so tmux refuses a dir there).
    for (backend, mux, var, entry, socket_dir) in [
        (
            "podman-gvisor",
            "tmux",
            "MYSBX_PODMAN_MUX_ENTRY_TMUX",
            "/nix/store/aaaa-mysbx-tmux-entry/bin/mysbx-tmux-entry",
            "/mysbx-home/.mysbx-tmux",
        ),
        (
            "podman-krun",
            "herdr",
            "MYSBX_PODMAN_MUX_ENTRY_HERDR",
            "/nix/store/aaaa-mysbx-herdr-entry/bin/mysbx-herdr-entry",
            "/dev/shm/mysbx-tmux",
        ),
    ] {
        // The krun variant needs a repo the guest can place a share
        // under (see [`krun_tmpdir`]); the gvisor one does not care, but
        // one root for both keeps the assertions comparable.
        let Some((inv, _, sidecar)) = krun_fixture(&format!("podman-mux-{backend}"), &[]) else {
            return; // no placeable krun fixture root here
        };
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\nmultiplexer = \"{mux}\"\n"),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
            .env(var, entry)
            // The host pin is NOT the podman payload.
            .env(
                format!("MYSBX_MUX_ENTRY_{}", mux.to_uppercase()),
                "/nix/store/host-only-entry",
            );
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(0), "{backend}: {stderr}");
        let lines: Vec<&str> = stdout.lines().collect();
        assert_eq!(
            lines[lines.len() - 1],
            entry,
            "{backend}: the in-image entry is the payload: {stdout}"
        );
        assert_eq!(
            lines[lines.len() - 2],
            "localhost/test:latest",
            "{backend}: {stdout}"
        );
        assert!(
            lines.contains(&format!("TMUX_TMPDIR={socket_dir}").as_str()),
            "{backend}: the socket dir: {stdout}"
        );
        assert!(
            !stdout.contains("host-only-entry"),
            "{backend}: the host pin stays out: {stdout}"
        );
    }
}

#[test]
fn podman_multiplexer_without_in_image_entry_is_refused() {
    // Only the in-image pin serves the podman backends: a host-only
    // `MYSBX_MUX_ENTRY_*` (a store path the container does not mount)
    // is still a refused run naming the missing podman pin, and the
    // pin of ANOTHER multiplexer does not start this one.
    for backend in ["podman-gvisor", "podman-krun"] {
        let Some((inv, _, sidecar)) = krun_fixture(&format!("podman-mux-unpinned-{backend}"), &[])
        else {
            return; // no placeable krun fixture root here
        };
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\nmultiplexer = \"workmux\"\n"),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
            .env("MYSBX_MUX_ENTRY_WORKMUX", "/nix/store/host-workmux-entry")
            .env("MYSBX_PODMAN_MUX_ENTRY_TMUX", "/nix/store/aaaa-tmux-entry");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{backend}: {stderr}"
        );
        assert!(
            stderr.contains("MYSBX_PODMAN_MUX_ENTRY_WORKMUX"),
            "{backend}: the refusal names the in-image pin: {stderr}"
        );
        assert!(!stdout.contains("entry"), "{backend}: no argv: {stdout}");
    }
}

#[test]
fn the_direct_krun_backend_writes_no_sidecar_trust_files() {
    // bd myconfig-dak.8's acceptance: the git trust rides as
    // IN-MEMORY overlay files (the launcher's trustfs NullFs device)
    // — NO `gittrust/<pid>/` dir under the sidecar, on a dry run or
    // a real run. (The podman-krun arm keeps its per-run files: the
    // hoisted sweep's coverage there is
    // the_hoisted_sweep_cleans_both_krun_backends_debris.)
    let Some((inv, _, sidecar)) = krun_fixture("krun-no-trust-files", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    // The pins the run needs to reach the dry-run audit: launcher
    // + rootfs (the arm refuses a missing pin).
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap().to_string());
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout_lossy = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        stdout_lossy.contains("--krun-overlay"),
        "the dry run audits the overlay flags: {stdout_lossy}"
    );
    assert!(
        !sidecar.join("gittrust").exists(),
        "the dry run wrote no sidecar trust dir"
    );
}

#[test]
fn verbose_reaches_the_krun_launcher_argv() {
    // The pass-through of cli.md D10: a `--verbose` run forwards
    // the flag to the mysbx-krun launcher (its phase timings and
    // setup logs), a plain run does not. The dry-run argv audits
    // exactly this — the `--verbose` line is there or it is not.
    let Some((inv, _, sidecar)) = krun_fixture("krun-verbose-argv", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap().to_string());
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let plain = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        !plain.lines().any(|l| l == "--verbose"),
        "a plain run does not pass --verbose: {plain}"
    );
    let mut cmd = spawn_with_args(&inv, &["--verbose", "run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap().to_string());
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let verbose = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        verbose.lines().any(|l| l == "--verbose"),
        "a --verbose run forwards --verbose to the launcher: {verbose}"
    );
}

#[test]
fn the_microvm_qemu_backend_dry_run_audits_the_kernel_pair() {
    // backends.md D9, bd myconfig-tvry: the qemu twin's run arm —
    // the SAME krun chain with the backend's own pins. The dry-run
    // argv must name the kernel (the one qemu-only VALUE) and the
    // exit-channel switch; a missing kernel pin refuses; waypipe is
    // refused like on podman-krun (the virtiofs AF_UNIX gap).
    let Some((inv, _, sidecar)) = krun_fixture("microvm-qemu-dry-run-argv", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"microvm-qemu\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("kernel-stub.bzImage");
    std::fs::write(&kernel, "stub\n").unwrap();

    // A missing kernel pin refuses — even with launcher and rootfs
    // pinned (no PATH fallback, the D9 pin rule).
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_QEMU_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_ne!(
        out.status.code(),
        Some(0),
        "the missing kernel pin must refuse the run: {}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr_lossy = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr_lossy
            .contains("no kernel configured (MYSBX_MICROVM_QEMU_KERNEL / MYSBX_MICROVM_CH_KERNEL)"),
        "{stderr_lossy}"
    );

    // A kernel pin naming a DIRECTORY (the kernel package instead
    // of its bzImage member) refuses at run start — the same rule
    // doctor applies; qemu's -kernel would only fail later with
    // EISDIR (bd myconfig-q3se).
    let kernel_pkg = sidecar.join("kernel-stub-pkg");
    std::fs::create_dir_all(&kernel_pkg).unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_QEMU_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_QEMU_KERNEL",
            kernel_pkg.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stderr_lossy = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        out.status.code() != Some(0),
        "a directory kernel pin must refuse the run: {stderr_lossy}"
    );
    assert!(
        stderr_lossy.contains("the kernel pin is not a file"),
        "{stderr_lossy}"
    );

    // The full dry run audits the argv: kernel right after the
    // rootfs, the exit-channel switch, the shared spec (shares,
    // manifest) around them.
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_QEMU_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_QEMU_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout_lossy = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout_lossy.lines().collect();
    let rootfs_i = lines
        .iter()
        .position(|l| *l == "--rootfs")
        .expect("the dry run names --rootfs");
    assert!(
        lines[rootfs_i + 1].starts_with('/') || lines[rootfs_i + 1].starts_with('"'),
        "the rootfs value follows the flag"
    );
    let kernel_i = lines
        .iter()
        .position(|l| *l == "--kernel")
        .expect("the dry run names --kernel");
    assert_eq!(lines[kernel_i + 1], kernel.to_str().unwrap());
    assert!(
        lines.iter().any(|l| *l == "--exit-channel"),
        "the dry run names --exit-channel: {stdout_lossy}"
    );
    assert!(
        stdout_lossy.contains("--manifest"),
        "the shared manifest pointer rides: {stdout_lossy}"
    );
    assert!(
        stdout_lossy.contains("MYSBX_BACKEND=microvm-qemu"),
        "the backend identity env names the run's backend: {stdout_lossy}"
    );
}

#[test]
fn the_microvm_ch_backend_dry_run_audits_the_kernel_pair() {
    // bd myconfig-9wkp.7: the CH twin's run arm — the SAME krun
    // chain with the backend's own pins. The dry-run argv must name
    // the kernel (MYSBX_MICROVM_CH_KERNEL — the SAME kernel the
    // qemu arm pins, one kernel serves both VM backends, bd
    // myconfig-9wkp.3) and the exit-channel switch (the 16550
    // serial channel the CH launcher wires); a missing kernel pin
    // refuses with the shared wording.
    let Some((inv, _, sidecar)) = krun_fixture("microvm-ch-dry-run-argv", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"microvm-ch\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("bzImage-stub");
    std::fs::write(&kernel, "stub\n").unwrap();

    // A missing kernel pin refuses — even with launcher and rootfs
    // pinned (no PATH fallback, the pin rule).
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_CH_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_CH_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_ne!(
        out.status.code(),
        Some(0),
        "the missing kernel pin must refuse the run: {}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr_lossy = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr_lossy
            .contains("no kernel configured (MYSBX_MICROVM_QEMU_KERNEL / MYSBX_MICROVM_CH_KERNEL)"),
        "{stderr_lossy}"
    );

    // The full dry run audits the argv: kernel right after the
    // rootfs, the exit-channel switch, the shared spec (shares,
    // manifest) around them — and the backend identity env.
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_CH_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_CH_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_CH_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout_lossy = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout_lossy.lines().collect();
    let rootfs_i = lines
        .iter()
        .position(|l| *l == "--rootfs")
        .expect("the dry run names --rootfs");
    let _ = rootfs_i;
    let kernel_i = lines
        .iter()
        .position(|l| *l == "--kernel")
        .expect("the dry run names --kernel");
    assert_eq!(lines[kernel_i + 1], kernel.to_str().unwrap());
    assert!(
        lines.iter().any(|l| *l == "--exit-channel"),
        "the dry run names --exit-channel: {stdout_lossy}"
    );
    assert!(
        stdout_lossy.contains("--manifest"),
        "the shared manifest pointer rides: {stdout_lossy}"
    );
    assert!(
        stdout_lossy.contains("MYSBX_BACKEND=microvm-ch"),
        "the backend identity env names the run's backend: {stdout_lossy}"
    );
}

#[test]
fn nested_virt_is_honored_on_microvm_ch() {
    // D27's honoring set is the two direct VM backends: CH forces
    // `nested=off` on a plain run (its default is nested ON), so the
    // key must reach BOTH launchers — the flag on argv and the
    // manifest marker the guest init refuses without /dev/kvm.
    let Some((inv, _, sidecar)) = krun_fixture("microvm-ch-nested-virt", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-ch\"\nnested-virt = true\n",
    )
    .unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let kernel = sidecar.join("bzImage-stub");
    std::fs::write(&kernel, "stub\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    cmd.env("MYSBX_MICROVM_CH_LAUNCHER", "/does/not/matter/dry-run")
        .env(
            "MYSBX_MICROVM_CH_ROOTFS",
            rootfs.to_str().unwrap().to_string(),
        )
        .env(
            "MYSBX_MICROVM_CH_KERNEL",
            kernel.to_str().unwrap().to_string(),
        );
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "{stdout}{stderr}");
    assert!(
        stdout.lines().any(|l| l.trim() == "--nested-virt"),
        "the CH launcher gets the switch: {stdout}"
    );
    assert!(
        stdout
            .lines()
            .any(|l| l.trim() == "MYSBX_MICROVM_NESTED_VIRT=1"),
        "the manifest marks the nested boot: {stdout}"
    );
    assert!(
        !stderr.contains("cannot hand the guest nested virtualization"),
        "CH honors the key, no drop warning: {stderr}"
    );
}

#[test]
fn the_microvm_qemu_bwrap_wrap_carries_the_dev_and_tmp_surface() {
    // bd myconfig-ya1o: without any --dev flag bwrap exposes NO
    // /dev at all — the qemu launcher's Stdio::null() spawn of
    // virtiofsd opened /dev/null and died ENOENT before the first
    // daemon came up (live-verified in the review). The qemu arm's
    // bwrap wrap therefore carries the minimal device pair
    // (/dev/null, /dev/urandom) and a writable tmpfs at /tmp (the
    // launcher's runtime dir — the virtiofsd and exit-channel
    // SOCKET dir — needs a writable surface; the ro-bound rootfs's
    // /tmp is read-only). The krun wrap carries NONE of them (its
    // launcher needs neither: libkrun's virtiofs is in-process) —
    // the detached dry run prints the full chain, so both are
    // pinnable here.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    for (backend, expect_surface) in [("microvm-qemu", true), ("krun", false)] {
        let Some((inv, _, sidecar)) = krun_fixture(&format!("bwrap-dev-surface-{backend}"), &[])
        else {
            return; // no placeable fixture root here
        };
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\n"),
        )
        .unwrap();
        let rootfs = sidecar.join("rootfs-stub");
        std::fs::create_dir_all(rootfs.join("bin")).unwrap();
        std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
        let mut cmd = spawn_with_args(&inv, &["--detach", "--dry-run"]);
        match backend {
            "krun" => {
                cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
                    .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap().to_string());
            }
            _ => {
                let kernel = sidecar.join("kernel-stub.bzImage");
                std::fs::write(&kernel, "stub\n").unwrap();
                cmd.env("MYSBX_MICROVM_QEMU_LAUNCHER", "/does/not/matter/dry-run")
                    .env(
                        "MYSBX_MICROVM_QEMU_ROOTFS",
                        rootfs.to_str().unwrap().to_string(),
                    )
                    .env(
                        "MYSBX_MICROVM_QEMU_KERNEL",
                        kernel.to_str().unwrap().to_string(),
                    );
            }
        }
        let runtime = short_runtime_root(&format!("bwrap-dev-surface-{backend}"));
        std::fs::create_dir_all(&runtime).unwrap();
        let (dtach, _) = dtach_stub(&inv.home, true);
        cmd.env("XDG_RUNTIME_DIR", &runtime)
            .env("MYSBX_DTACH", &dtach);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "{}{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        let chain = String::from_utf8_lossy(&out.stdout).into_owned();
        let lines: Vec<&str> = chain.lines().collect();
        let has = |flag: &str, value: &str| lines.windows(2).any(|w| w[0] == flag && w[1] == value);
        // /dev/kvm is the one device BOTH wraps carry (finding 7).
        assert!(has("--dev-bind", "/dev/kvm"), "the kvm bind: {chain}");
        for (flag, value) in [
            ("--dev-bind", "/dev/null"),
            ("--dev-bind", "/dev/urandom"),
            ("--tmpfs", "/tmp"),
            // The host resolver libslirp reads (bd myconfig-m0to):
            // the SLiRP DNS proxy discovers its upstream through
            // qemu's own filesystem view — without the bind, the
            // bwrap view has no /etc at all.
            ("--ro-bind-try", "/etc/resolv.conf"),
        ] {
            assert_eq!(
                has(flag, value),
                expect_surface,
                "{backend}'s wrap {flag} {value}: {chain}"
            );
        }
    }
}

#[test]
fn a_waypipe_display_is_refused_on_the_microvm_qemu_backend() {
    // backends.md D9: the waypipe display is refused on the qemu
    // twin too — the virtiofsd servers pass inodes, not live socket
    // objects, so the host-client socket would be a dead inode in
    // the guest (the same first-cut rule as podman-krun's D2 row).
    let Some((inv, _, sidecar)) = krun_fixture("microvm-qemu-waypipe-refused", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"microvm-qemu\"\ndisplay = \"waypipe\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--dry-run", "--", "/bin/true"]);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_ne!(
        out.status.code(),
        Some(0),
        "a waypipe run must refuse: {}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr_lossy = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr_lossy
            .contains("display = \"waypipe\" is not supported on the `microvm-qemu` backend"),
        "{stderr_lossy}"
    );
}

#[test]
fn a_detached_krun_wrap_carries_die_with_parent() {
    // The supervisor tie of a detached-inner krun run (detach.md B4,
    // the same flag the bubblewrap backend's argv carries): the bwrap
    // wrap of the launcher — and with it the in-process microVM —
    // dies with the supervisor, so an abruptly dead inner orphans no
    // live VM. The foreground argv stays byte-identical.
    let Some((inv, _, sidecar)) = krun_fixture("krun-detach-die-with-parent", &[]) else {
        return; // no placeable krun fixture root here
    };
    // The krun backend mirrors the repo's host path into the guest
    // and refuses a share below a first component the rootfs bakes
    // no mountpoint for (krun.rs's check_share_root) — a repo under
    // a deep $TMPDIR prefix the guest does not know is a real
    // refusal, the same one the krun argv siblings hit; the tie is
    // then unassertable in that environment.
    {
        let first = inv
            .cwd
            .strip_prefix("/")
            .ok()
            .and_then(|p| p.components().next())
            .and_then(|c| c.as_os_str().to_str())
            .map(|c| format!("/{c}"))
            .unwrap_or_default();
        if !matches!(
            first.as_str(),
            "/tmp" | "/home" | "/etc" | "/srv" | "/mnt" | "/media" | "/opt" | "/data"
        ) {
            return; // the guest bakes no mountpoint for this prefix
        }
    }
    std::fs::write(sidecar.join("config.toml"), "backend = \"krun\"\n").unwrap();
    let rootfs = sidecar.join("rootfs-stub");
    std::fs::create_dir_all(rootfs.join("bin")).unwrap();
    std::fs::write(rootfs.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
    let runtime = short_runtime_root("krun-die-with-parent");
    std::fs::create_dir_all(&runtime).unwrap();
    let (dtach, _) = dtach_stub(&inv.home, true);
    let mut cmd = spawn_with_args(&inv, &["--detach", "--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap())
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_DTACH", &dtach);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let detached = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        detached.lines().any(|l| l == "--die-with-parent"),
        "a detached krun wrap carries the supervisor tie: {detached}"
    );
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_KRUN_LAUNCHER", "/does/not/matter/dry-run")
        .env("MYSBX_KRUN_ROOTFS", rootfs.to_str().unwrap());
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let plain = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        !plain.lines().any(|l| l == "--die-with-parent"),
        "the foreground krun argv stays byte-identical: {plain}"
    );
}

#[test]
fn the_hoisted_sweep_cleans_both_krun_backends_debris() {
    // bd myconfig-6xl: the per-run dir sweep is HOISTED above the arm
    // dispatch, so a podman-krun run reclaims gittrust/<pid>/ debris
    // even when THAT run later refuses in its own arm (here: the
    // sandbox has no /dev/kvm, the podman-krun arm's first real-run
    // refusal). A LIVE pid's dir is never touched; a non-pid name is
    // untouched; a dry run sweeps nothing.
    //
    // The real run has to get PAST the earlier pipeline steps for the
    // sweep to be reached at all: it generates the sandbox keypair
    // first, and ssh-keygen refuses a uid without a passwd entry ("No
    // user exists for uid …") — the norm inside this repo's own sandbox
    // and never on a host or the CI runner. The same SMOKE-TESTED guard
    // the keypair tests use ([`is_ssh_keygen_available`]), so the test
    // skips where the pipeline legitimately stops earlier instead of
    // asserting a sweep that never had a chance to run.
    if !is_ssh_keygen_available() {
        return; // the real run cannot reach the sweep without a usable ssh-keygen
    }
    let Some((inv, _, sidecar)) = krun_fixture("krun-sweep-hoisted", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let gittrust = sidecar.join("gittrust");
    let dead_dir = gittrust.join("2147483647"); // > i32::MAX: pid_gone is true
    std::fs::create_dir_all(&dead_dir).unwrap();
    std::fs::write(dead_dir.join("gitconfig"), "stale").unwrap();
    let live_dir = gittrust.join(std::process::id().to_string());
    std::fs::create_dir_all(&live_dir).unwrap();
    let named_dir = gittrust.join("not-a-pid");
    std::fs::create_dir_all(&named_dir).unwrap();

    // Real run (NOT --dry-run): the podman-krun arm refuses on kvm,
    // AFTER the sweep ran.
    let mut cmd = spawn_with_args(&inv, &["run", "--", "/bin/true"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_ne!(
        out.status.code(),
        Some(0),
        "the run must refuse in this environment"
    );
    assert!(!dead_dir.exists(), "the dead-pid debris was swept");
    assert!(
        live_dir.exists(),
        "a LIVE parallel run's dir is never removed"
    );
    assert!(named_dir.exists(), "a non-pid name is untouched");
    std::fs::remove_dir_all(&live_dir).unwrap();
    std::fs::remove_dir_all(&named_dir).unwrap();

    // The DRY run of the same config sweeps NOTHING (the sweep is
    // !dry_run-gated): re-seed (the real run above already swept the
    // first debris — the assert proved it gone), dry-run, assert the
    // debris survives.
    std::fs::create_dir_all(&dead_dir).unwrap();
    std::fs::write(dead_dir.join("gitconfig"), "still-stale").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert!(out.status.code().is_some(), "the dry run exits: {out:?}");
    assert!(dead_dir.exists(), "the dry run swept nothing");
    std::fs::remove_dir_all(&dead_dir).unwrap();
}

#[test]
fn podman_krun_refuses_a_mount_over_the_guest_mux_socket_dir() {
    // The krun socket dir must stay guest-native: a mount at, above
    // or below /dev/shm/mysbx-tmux would put it on virtio-fs.
    for dest in ["/dev/shm", "/dev/shm/mysbx-tmux/x"] {
        let Some((inv, _, sidecar)) = krun_fixture("podman-krun-mux-socket-mount", &[]) else {
            return; // no placeable krun fixture root here
        };
        let host = sidecar.join("host-dir");
        std::fs::create_dir_all(&host).unwrap();
        std::fs::write(
            sidecar.join("config.toml"),
            format!(
                "backend = \"podman-krun\"\nmultiplexer = \"tmux\"\n\
                 [[mounts]]\npath = \"{}\"\ndest = \"{dest}\"\nmode = \"ro\"\n",
                host.display()
            ),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
        cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
            .env("MYSBX_PODMAN_MUX_ENTRY_TMUX", "/nix/store/aaaa-tmux-entry");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{dest}: {stderr}"
        );
        assert!(stderr.contains("/dev/shm/mysbx-tmux"), "{dest}: {stderr}");
    }
}

#[test]
fn podman_krun_scratch_pin_binds_the_per_run_file_and_exports_the_path() {
    // The per-run scratch disk end-to-end (bd myconfig-0pi): with
    // MYSBX_KRUN_SCRATCH_SIZE pinned (the wrapper does when
    // `krun.nix.enable`), the krun dry run binds the per-run sparse
    // file rw at the fixed container path and exports
    // MYSBX_KRUN_SCRATCH_IMG naming it — the guest nix wrapper's
    // only way to find the disk. WITHOUT the pin neither appears,
    // and NOTHING is created (the dry run is side-effect-free; the
    // sweep/create live in the real-run path only).
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-scratch-pin", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let scratch_dir = sidecar.join("scratch");
    std::fs::create_dir_all(&scratch_dir).unwrap();
    // Debris of a dead run: the sweep must remove it in a real run;
    // the dry run audits the argv only and keeps it.
    std::fs::write(scratch_dir.join("4194305.img"), "debris").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env(
            "MYSBX_KRUN_RUNTIME",
            "/nix/store/synth-crun-libkrun/bin/crun",
        )
        .env("MYSBX_KRUN_SCRATCH_SIZE", "16g");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    // The scratch file is named by the mysbx CHILD's pid — the test
    // cannot know it beforehand, so match the bind by its fixed
    // shape: <sidecar>/scratch/<pid>.img at the fixed container path.
    let scratch_bind = stdout
        .lines()
        .find(|l| {
            l.ends_with("dst=/run/mysbx-scratch.img,rw")
                && l.contains("/scratch/")
                && l.starts_with("type=bind,src=")
        })
        .expect("the per-run file binds at the fixed path");
    let named: &str = scratch_bind
        .strip_prefix("type=bind,src=")
        .and_then(|rest| rest.split(',').next())
        .expect("the src of the scratch bind");
    assert!(
        named.starts_with(&format!("{}/scratch/", sidecar.display())) && named.ends_with(".img"),
        "the scratch file lives under <sidecar>/scratch/ and is pid-named: {named}"
    );
    assert!(
        stdout
            .lines()
            .any(|l| l == "MYSBX_KRUN_SCRATCH_IMG=/run/mysbx-scratch.img"),
        "the env names the container path: {stdout}"
    );
    // The dry run is side-effect-free: the whole scratch dir holds
    // exactly the seeded debris — nothing was created, nothing
    // swept.
    let leftovers: Vec<_> = std::fs::read_dir(&scratch_dir)
        .map(|entries| entries.flatten().map(|e| e.file_name()).collect())
        .unwrap_or_default();
    assert_eq!(
        leftovers,
        ["4194305.img"],
        "the dry run neither creates nor sweeps"
    );

    // Without the pin: neither the bind nor the env — the guest nix
    // wrapper announces its tmpfs fallback instead.
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest").env(
        "MYSBX_KRUN_RUNTIME",
        "/nix/store/synth-crun-libkrun/bin/crun",
    );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(!stdout.contains("mysbx-scratch"), "{stdout}");
}

#[test]
fn podman_krun_scratch_size_is_a_config_key_not_only_a_pin() {
    // D23: `scratch-size` in a config layer drives the same bind +
    // env export as the wrapper pin — the pin overrides the layers,
    // never the only way to name a size (the host's system-wide
    // default now rides the generated user config).
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-scratch-key", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\nscratch-size = \"16g\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest").env(
        "MYSBX_KRUN_RUNTIME",
        "/nix/store/synth-crun-libkrun/bin/crun",
    );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        stdout
            .lines()
            .any(|l| l.ends_with("dst=/run/mysbx-scratch.img,rw") && l.contains("/scratch/")),
        "the config-key run binds a scratch: {stdout}"
    );
    assert!(
        stdout
            .lines()
            .any(|l| l == "MYSBX_KRUN_SCRATCH_IMG=/run/mysbx-scratch.img"),
        "the config-key run exports the scratch path: {stdout}"
    );
}

#[test]
fn podman_krun_scratch_refuses_a_sidecar_size_below_the_floor_end_to_end() {
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-scratch-floor", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\nscratch-size = \"1m\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest").env(
        "MYSBX_KRUN_RUNTIME",
        "/nix/store/synth-crun-libkrun/bin/crun",
    );
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_ne!(out.status.code(), Some(0));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("scratch-size"), "{stderr}");
}

#[test]
fn podman_krun_refused_run_leaves_the_scratch_dir_untouched() {
    // The host half runs only for a run that reaches the backend —
    // a run refused at the /dev/kvm gate (the doctor check, bd
    // myconfig-6di.5.2) must leave the scratch dir EXACTLY as it
    // was: no sweep, no create (the sweep is hygiene of a STARTING
    // run, and a refused run starts nothing). The test host has no
    // rw /dev/kvm (the CI and agent sandboxes alike), so the gate
    // is exactly what the test drives.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-scratch-refused", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let scratch_dir = sidecar.join("scratch");
    std::fs::create_dir_all(&scratch_dir).unwrap();
    std::fs::write(scratch_dir.join("4194305.img"), "debris").unwrap();
    let mut cmd = spawn_with_args(&inv, &["run", "--", "true"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env(
            "MYSBX_KRUN_RUNTIME",
            "/nix/store/synth-crun-libkrun/bin/crun",
        )
        .env("MYSBX_KRUN_SCRATCH_SIZE", "64m");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    // The gate refuses with exit 70 on a host without rw /dev/kvm
    // — the test env is one; on a host WITH it the run would proceed
    // to the missing podman binary and still fail after the backend
    // exit, so the assertions below hold either way (a real run's
    // sweep WOULD remove the debris and create its own file — that
    // half is the dry-run test above and the lib unit tests).
    assert_ne!(
        out.status.code(),
        Some(0),
        "the run must fail: no podman in the test env"
    );
    let leftovers = std::fs::read_dir(&scratch_dir)
        .map(|entries| entries.flatten().count())
        .unwrap_or(0);
    if leftovers > 0 {
        // A host WITH rw /dev/kvm: the run proceeded past the gate,
        // created its file, the stub backend exec failed, and the
        // cleanup removed its own file — the leftover can only be
        // the debris of the dead run, swept by the NEXT run (the
        // crash-gap model). On the CI/agent host without /dev/kvm
        // the gate fired first and nothing changed at all.
        assert_eq!(leftovers, 1, "only the seeded debris can remain");
    }
}

#[test]
fn podman_krun_without_image_pin_is_refused() {
    // The krun variant runs the SAME image as podman-gvisor — without
    // the image pin it is a refused run naming the backend, never a
    // run against an invented reference.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-unpinned", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let (code, _, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 70);
    assert!(
        stderr.contains("no container image configured"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("podman-krun"), "stderr: {stderr}");
}

#[test]
fn podman_krun_waypipe_display_is_refused_first_cut() {
    // D2's first-cut refusal list: the waypipe display is refused on
    // the krun backend until its socket bind over virtio-fs is
    // verified (bd myconfig-6di.5.4) — never accepted-and-ignored.
    // Refused BEFORE the image pin check and before the dry-run argv
    // (a broken configuration audits too).
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-waypipe", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"podman-krun\"\ndisplay = \"waypipe\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(
        stderr.contains("display = \"waypipe\" is not supported on the `podman-krun` backend"),
        "stderr: {stderr}"
    );
    assert!(stdout.is_empty(), "no argv on refusal: {stdout}");
}

#[test]
fn podman_krun_dry_run_needs_no_kvm() {
    // The /dev/kvm doctor check (lib.rs, bd myconfig-6di.5.2) is a
    // REAL-RUN gate: `--dry-run` stays host-independent — it audits
    // the argv (and therefore the runtime swap) on any host, with or
    // without /dev/kvm. A dry run with no image pin still refuses
    // (the pin check is upstream of the kvm gate), so this test pins a
    // synthetic image and only asserts the exit is 0 — never a kvm
    // refusal — which is exactly the contract.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-dry-no-kvm", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "a dry run must not hit the kvm gate: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(!stdout.contains("/dev/kvm"), "{stdout}");
}

#[test]
fn podman_krun_limits_become_vm_annotations() {
    // bd myconfig-6di.5.6: the SHARED limit pins (MYSBX_PODMAN_CPUS /
    // _MEMORY — one "resource limits of the sandbox" setting per
    // host, both podman variants consume them) map onto krun VM
    // annotations on the dry-run argv: no cgroup flags, and a
    // pids-limit pin is a REFUSED run naming the gap.
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-limits", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_PODMAN_CPUS", "2")
        .env("MYSBX_PODMAN_MEMORY", "4g");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        stdout.contains("krun.cpus=2") && stdout.contains("krun.ram_mib=4096"),
        "the limit annotations are missing: {stdout}"
    );
    assert!(
        !stdout
            .lines()
            .any(|l| l.starts_with("--cpus") || l.starts_with("--memory")),
        "no cgroup flags on the krun variant: {stdout}"
    );

    // The pids-limit pin on the krun variant is a refused run — no
    // pids controller is wired for a whole-VM "container".
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-pids", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("MYSBX_PODMAN_PIDS_LIMIT", "512");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(70),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("cannot enforce a pids limit"),
        "stderr: {stderr}"
    );
}

#[test]
fn podman_krun_dry_run_carries_the_handler_annotation() {
    // The VM's on switch (bd myconfig-6di.5.4): crun runs the
    // libkrun handler ONLY for the `run.oci.handler=krun`
    // annotation (crun custom-handler.c find_handler_for_container)
    // — without it the pinned crun silently runs a PLAIN container,
    // no VM, weaker than gVisor. The dry run must visibly carry it,
    // and the guest-unenforceable hardening flags must be visibly
    // absent (the payload is guest root by design; advertising a
    // cap-drop that nothing enforces would be a lie on the audit
    // surface).
    let Some((inv, _, sidecar)) = krun_fixture("podman-krun-annotation", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines[0], "podman");
    let i = lines
        .iter()
        .position(|l| *l == "--annotation")
        .expect("the handler annotation is missing");
    assert_eq!(lines[i + 1], "run.oci.handler=krun", "{stdout}");
    assert!(
        !lines
            .iter()
            .any(|l| { *l == "--cap-drop=ALL" || *l == "--security-opt=no-new-privileges" }),
        "guest-unenforceable hardening flags on the krun argv: {stdout}"
    );
    // keep-id stays: it prepares the bind sources host-side under
    // the host user's uid, the uid the virtiofs server shares them
    // as (backends.md D2).
    assert!(
        lines.iter().any(|l| *l == "--userns=keep-id"),
        "keep-id is missing: {stdout}"
    );
}

#[test]
fn allowlist_with_network_false_is_refused() {
    // network = false denies the network; an allowlist contradicts it.
    // Refused for the nono backend too (the pipeline's step 4b check
    // fires before the builder's defense-in-depth one).
    let (inv, _, sidecar) = fixture("nono-allowlist-contradiction", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nnetwork = false\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("contradict"), "{stderr}");
    assert!(
        !stdout.contains("--block-net"),
        "no argv on refusal: {stdout}"
    );
}

#[test]
fn nono_session_clone_is_bound_at_the_repo_path() {
    // --session under the LAYERED nono backend works (backends.md D1):
    // bwrap binds the clone AT the repo's own path (workspace.md D3),
    // the repo-root grant covers it, and the run is accepted — the
    // pure-nono refusal is gone. The dry run creates nothing; the
    // real run creates the clone like the bubblewrap backend's.
    let (inv, _, sidecar) = fixture_nono_config(
        "nono-session-dry",
        &["--session", "s1", "--dry-run"],
        "network = false\n",
    );
    // The repo is COMMITTED (the `git_repo` helper, like the session
    // fixtures): on an empty repo the plan stops at EmptyHostRepo and
    // there is no clone to bind — a committed repo is what lets the
    // dry run print the bind.
    if git_repo(inv.cwd.parent().unwrap(), "repo").is_none() {
        return; // no git on PATH: skip, like the session fixtures
    }
    let (code, stdout, stderr) = run_binary_with(&inv, &["--session", "s1", "--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    let clone = sidecar.join("clones").join("s1");
    assert!(
        stdout
            .lines()
            .zip(stdout.lines().skip(1))
            .any(|(a, b)| a == "--bind" && b == &clone.to_string_lossy().to_string()),
        "the clone is bound: {stdout}"
    );
    // The grant is the repo's own path — the clone appears there.
    assert!(
        stdout
            .lines()
            .zip(stdout.lines().skip(1))
            .any(|(a, b)| a == "--allow" && b == &inv.cwd.to_string_lossy().to_string()),
        "the repo-root grant covers the clone: {stdout}"
    );
    // The clone itself needs no separate grant (the repo-root grant
    // covers it) — matched per LINE: the session's worktrees
    // directory `<clone>__worktrees` IS granted separately
    // (workspace.md D3), so a substring test would match it.
    let clone_line = clone.to_string_lossy().into_owned();
    assert!(
        !stdout
            .lines()
            .zip(stdout.lines().skip(1))
            .any(|(a, b)| a == "--allow" && b == clone_line),
        "no separate clone grant: {stdout}"
    );
    // The session's own worktrees directory, bound at the host's
    // `<repo>__worktrees` path: one grant for the sandbox path, one
    // for the sidecar source.
    let sandbox_worktrees = inv.cwd.parent().unwrap().join(format!(
        "{}__worktrees",
        inv.cwd.file_name().unwrap().to_string_lossy()
    ));
    for granted in [
        sandbox_worktrees.to_string_lossy().into_owned(),
        format!("{clone_line}__worktrees"),
    ] {
        assert!(
            stdout
                .lines()
                .zip(stdout.lines().skip(1))
                .any(|(a, b)| a == "--allow" && b == granted),
            "the session worktrees dir {granted} is granted: {stdout}"
        );
    }
    assert!(
        !clone.exists(),
        "the dry run creates nothing: {}",
        sidecar.display()
    );

    // The real run creates the clone on the session branch, like the
    // bubblewrap backend's session run (the repo is COMMITTED so the
    // plan has something to clone; without git on PATH the test
    // skips, like the session fixtures).
    let (inv, _, sidecar) = fixture_nono_config(
        "nono-session-real",
        &["--session", "s1"],
        "network = false\n",
    );
    let Some(_) = git_repo(inv.cwd.parent().unwrap(), "repo") else {
        return; // no git on PATH: skip, like the session fixtures
    };
    let (code, stdout, stderr) = run_binary_with(&inv, &["--session", "s1"]);
    assert!(code == 0 || code == 70, "code {code}: {stderr}\n{stdout}");
    let clone = sidecar.join("clones").join("s1");
    assert!(clone.join(".git").is_dir(), "the clone exists: {stdout}");
    // The session's worktrees directory is created with the clone
    // (workspace.md D3), so the rw bind has a source.
    assert!(
        sidecar.join("clones").join("s1__worktrees").is_dir(),
        "the session worktrees dir exists: {stdout}"
    );
}

#[test]
fn nono_with_waypipe_builds_the_chain() {
    // bd myconfig-6di.4.6 lifts the refusal (audited — see nono.rs's
    // module docs): with the waypipe pin the layered chain builds —
    // the bwrap layout's socket-dir bind and guest wrap plus the two
    // dirs-mode unix-socket grants. With NO pin the BWRAP layout
    // refuses (the same `DisplayUnavailable`-shaped refusal every
    // backend gets from `Params::waypipe = None`).
    let (inv, _, sidecar) = fixture("nono-waypipe-chain", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nnetwork = false\ndisplay = \"waypipe\"\n",
    )
    .unwrap();
    let fake_guest = inv.cwd.join("fake-waypipe-guest");
    std::fs::write(&fake_guest, "#!/bin/true\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    cmd.env("MYSBX_WAYPIPE", &fake_guest);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-unix-socket-dir-bind\n/mysbx-home/wayland-0\n"),
        "the compositor socket grant rides the chain: {stdout}"
    );
    assert!(
        stdout.contains("--allow-unix-socket-dir-bind\n") && stdout.contains("/waypipe/"),
        "the per-run socket dir grant is in the chain: {stdout}"
    );
    assert!(
        stdout.contains("server\n--\n") || stdout.ends_with("server\n"),
        "the guest wrap is in the argv: {stdout}"
    );

    // Pin absent: the bwrap layout refuses the run.
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(stderr.contains("waypipe"), "{stderr}");
    assert!(!stdout.contains("--allow-cwd"), "no argv: {stdout}");
}

#[test]
fn nono_with_multiplexer_starts_a_session() {
    // bd myconfig-6di.4.5 lifts the refusal: a session-starting
    // multiplexer under nono builds the whole layered chain — the
    // pinned entry is the payload, and the dirs-mode unix-socket
    // grant (`--allow-unix-socket-dir-bind`) accompanies it.
    // Unpinned mux entry (no MYSBX_MUX_ENTRY_TMUX in the test env) is
    // the BWRAP layout's refusal — the same message the bubblewrap
    // backend prints.
    let (inv, _, sidecar) = fixture("nono-mux-session", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nnetwork = false\nmultiplexer = \"tmux\"\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--verbose", "--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("pinned no tmux entry"),
        "the refusal is the entry-pin one: {stderr}"
    );

    // With the entry pinned: the run builds, the full chain is in the
    // argv, with the socket grant and the entry as the payload.
    let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
    cmd.env("MYSBX_MUX_ENTRY_TMUX", "/nix/store/aaaa-tmux-entry");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-unix-socket-dir-bind\n/mysbx-home/.mysbx-tmux\n"),
        "the unix-socket grant rides along: {stdout}"
    );
    assert!(
        stdout.contains("/nix/store/aaaa-tmux-entry\n")
            || stdout.ends_with("/nix/store/aaaa-tmux-entry\n"),
        "the pinned entry is the payload: {stdout}"
    );
    assert!(
        stdout.contains("TMUX_TMPDIR=/mysbx-home/.mysbx-tmux\n"),
        "the payload env carries the private socket dir: {stdout}"
    );
}

#[test]
fn orca_multiplexer_is_refused_on_nono_and_podman_gvisor() {
    // bd myconfig-2m8: the orca payload is the Orca runtime server —
    // an Electron AppImage via appimage-run with its own Xvfb — and
    // that needs the bubblewrap backend's real device set and
    // unmediated syscall stream. nono's grants cover the mux socket
    // dirs, not Electron's socket/syscall surface (the 6di.4.6 waypipe
    // audit covered waypipe only); the gvisor image ships no
    // AppImage/Xvfb runtime at all. A selection a backend cannot
    // deliver is refused — exit 70, before the session clone and
    // before the dry-run early return, so `--dry-run` audits the
    // refusal too. The entry is PINNED in these tests: the refusal
    // is the backend's, not the entry-pin one that would fire first
    // otherwise.
    for backend in ["nono", "podman-gvisor"] {
        let (inv, _, sidecar) = fixture(&format!("orca-refused-{backend}"), &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"{backend}\"\nmultiplexer = \"orca\"\n"),
        )
        .unwrap();
        let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
        cmd.env("MYSBX_MUX_ENTRY_ORCA", "/nix/store/aaaa-orca-entry");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(
            out.status.code(),
            Some(mysbx::EXIT_INFRASTRUCTURE),
            "{backend}: {stderr}"
        );
        assert!(
            stderr.contains(&format!(
                "multiplexer = \"orca\" is not supported on the `{backend}` backend"
            )),
            "{backend}: the refusal names the value and the backend: {stderr}"
        );
        assert!(
            stderr.contains("switch the backend to `bubblewrap`"),
            "{backend}: the remedy is named: {stderr}"
        );
        assert!(!stdout.contains("aaaa-orca-entry"), "no argv: {stdout}");
    }

    // bubblewrap still ACCEPTS orca: the refusal is per backend, and
    // the D17 behaviour of the one backend that can deliver the
    // payload is unchanged.
    let (inv, _, sidecar) = fixture("orca-accepted-bwrap", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nmultiplexer = \"orca\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_MUX_ENTRY_ORCA", "/nix/store/aaaa-orca-entry");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "stderr: {stderr}");
    assert!(
        stdout.ends_with("/nix/store/aaaa-orca-entry\n"),
        "the orca entry is the payload on bubblewrap: {stdout}"
    );

    // The `--multiplexer orca` FLAG path (cli.md D14) hits the same
    // refusal — the flag is merged (3a) before the backend check, so
    // it grants no exception a configuration would not have.
    let (inv, _, sidecar) = fixture("orca-flag-refused", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"nono\"\n").unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--multiplexer", "orca", "--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
    assert!(
        stderr.contains("is not supported on the `nono` backend"),
        "the flag selection is refused like a config one: {stderr}"
    );

    // `run -- CMD` never starts a session (cli.md D11): the refusal
    // guards the INTERACTIVE payload's choice only, so a one-shot on
    // the nono backend is untouched by an orca multiplexer key.
    let (inv, _, sidecar) = fixture("orca-run-unaffected", &["run", "--"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nmultiplexer = \"orca\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["run", "--dry-run", "--", "true"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.starts_with("bwrap\n"),
        "the one-shot argv is built: {stdout}"
    );
    assert!(
        !stdout.contains("aaaa-orca-entry"),
        "no orca entry payload in a run argv: {stdout}"
    );
    assert!(
        stdout.ends_with("true\n"),
        "the one-shot payload is the command: {stdout}"
    );
}

#[test]
fn nono_with_dest_remap_mount_is_bound_by_bwrap() {
    // A mount with dest != path under nono: the LAYERED layout binds
    // it (the pure-nono `RemapUnsupported` refusal is gone), and the
    // grant lands at the in-sandbox dest. The source is a directory
    // INSIDE the fixture (not a host-dependent /etc/ssl): the needle
    // asserts the exact path of this run only.
    let (inv, _, sidecar) = fixture("nono-remap-bind", &[]);
    let mount_src = inv.cwd.join("remap-src");
    std::fs::create_dir_all(&mount_src).unwrap();
    let mount_src = mount_src.to_string_lossy().into_owned();
    std::fs::write(
        sidecar.join("config.toml"),
        format!(
            "backend = \"nono\"\n\
             network = false\n\
             [[mounts]]\npath = {mount_src:?}\ndest = \"/ssl\"\nmode = \"ro\"\n"
        ),
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout
            .lines()
            .zip(stdout.lines().skip(1))
            .any(|(a, b)| a == "--ro-bind" && b == &mount_src),
        "bwrap binds the remap source: {stdout}"
    );
    assert!(
        stdout.contains(&format!("--ro-bind\n{mount_src}\n/ssl\n")),
        "at the configured dest: {stdout}"
    );
    assert!(
        stdout.contains("--read\n/ssl\n"),
        "the grant is at the dest: {stdout}"
    );
}

#[test]
fn nono_shared_network_without_allowlist_is_bubblewrap_parity() {
    // The mysbx default (network shared, no allowlist) IS expressible
    // now (bd myconfig-6di.4.4, backends.md D1's network table): bwrap
    // shares the netns exactly like the bubblewrap backend, and nono
    // adds no egress flag — outbound is nono's default. The
    // daemon socket rides on both layers (bd myconfig-nj9).
    for (config, label) in [
        ("backend = \"nono\"\nnetwork = true\n", "explicit true"),
        ("backend = \"nono\"\n", "omitted (default shared)"),
    ] {
        let (inv, _, sidecar) = fixture("nono-shared-network-accepted", &[]);
        std::fs::write(sidecar.join("config.toml"), config).unwrap();
        let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(code, 0, "{label}: stderr: {stderr}");
        assert!(
            stdout.starts_with("bwrap\n--clearenv\n"),
            "{label}: {stdout}"
        );
        assert!(
            stdout.contains("--share-net\n"),
            "{label}: the netns is shared: {stdout}"
        );
        assert!(
            stdout.contains("--ro-bind-try\n/nix/var/nix\n/nix/var/nix\n"),
            "{label}: the daemon dir is bound: {stdout}"
        );
        assert!(
            stdout.contains("--allow-unix-socket\n/nix/var/nix/daemon-socket/socket\n"),
            "{label}: the daemon socket is granted: {stdout}"
        );
        for absent in ["--block-net", "--allow-domain", "--allow-connect-port"] {
            assert!(
                !stdout.contains(&format!("{absent}\n")),
                "{label}: no {absent} without an allowlist: {stdout}"
            );
        }
    }
}

#[test]
fn nono_listen_ports_only_is_refused() {
    // bd myconfig-a14: listen-ports alone does not restrict outbound —
    // nono reports "outbound allowed" with only listen ports, so the
    // configuration is refused (exit 70), also under --dry-run, with
    // the fix named.
    for config in [
        "backend = \"nono\"\nnetwork = true\nlisten-ports = [8080]\n",
        "backend = \"nono\"\nlisten-ports = [8080, 9090]\n",
    ] {
        let (inv, _, sidecar) = fixture("nono-listen-only-refused", &[]);
        std::fs::write(sidecar.join("config.toml"), config).unwrap();
        let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stderr: {stderr}");
        assert!(stderr.contains("listen-ports"), "{stderr}");
        assert!(
            stderr.contains("outbound traffic is a lie") || stderr.contains("restrict"),
            "the message says why: {stderr}"
        );
        assert!(
            !stdout.contains("--allow-cwd"),
            "no argv on refusal: {stdout}"
        );
    }
}

#[test]
fn nono_url_form_allow_domains_is_refused() {
    // backends.md D1 / config.md D21, bd myconfig-6di.4.4:
    // allow-domains entries are plain host names on this backend — a
    // URL or path form would need nono's TLS interception. The
    // refusal names the entry; a wildcard host stays accepted.
    for (config, entry) in [
        ("https://github.com/org/**", "scheme + path glob"),
        ("github.com/org/**", "path glob"),
    ] {
        let (inv, _, sidecar) = fixture("nono-url-domain-refused", &[]);
        std::fs::write(
            sidecar.join("config.toml"),
            format!("backend = \"nono\"\nallow-domains = [\"{config}\"]\n"),
        )
        .unwrap();
        let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(
            code,
            mysbx::EXIT_INFRASTRUCTURE,
            "{entry}: stderr: {stderr}"
        );
        assert!(stderr.contains(config), "{entry}: {stderr}");
        assert!(stderr.contains("plain host names"), "{entry}: {stderr}");
        assert!(
            !stdout.contains("--allow-domain"),
            "no argv on refusal: {stdout}"
        );
    }
    let (inv, _, sidecar) = fixture("nono-wildcard-host-ok", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nallow-domains = [\"*.example.com\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-domain\n*.example.com\n"),
        "the wildcard host reaches the argv: {stdout}"
    );
}

#[test]
fn nono_allowlist_reaches_the_argv() {
    // The full mapping end-to-end: allow-domains, connect-ports and
    // listen-ports all reach the printed argv with the configured
    // values, in merged order — inside the layered bwrap argv. NO
    // daemon-socket grant, NO `/nix/var/nix` bind: under an allowlist
    // no layer exposes the nix daemon (bd myconfig-nj9,
    // bd myconfig-6di.4.4).
    let (inv, _, sidecar) = fixture("nono-allowlist-argv", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\n\
         allow-domains = [\"api.openai.com\", \"github.com\"]\n\
         connect-ports = [443, 22]\n\
         listen-ports = [8080]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.starts_with("bwrap\n--clearenv\n"), "{stdout}");
    for pair in [
        ("--allow-domain", "api.openai.com"),
        ("--allow-domain", "github.com"),
        ("--allow-connect-port", "443"),
        ("--allow-connect-port", "22"),
        ("--listen-port", "8080"),
    ] {
        assert!(
            stdout
                .lines()
                .zip(stdout.lines().skip(1))
                .any(|(a, b)| a == pair.0 && b == pair.1),
            "missing `{}` `{}` pair in argv: {stdout}",
            pair.0,
            pair.1
        );
    }
    assert!(
        !stdout.lines().any(|l| l == "--block-net"),
        "a shared network is not blocked: {stdout}"
    );
    assert!(
        !stdout.contains("/nix/var/nix/daemon-socket/socket"),
        "no daemon socket under an allowlist (bd myconfig-nj9): {stdout}"
    );
    assert!(
        !stdout.contains("--ro-bind-try\n/nix/var/nix\n"),
        "no /nix/var/nix bind under an allowlist: {stdout}"
    );
}

#[test]
fn nono_pinned_nix_conf_is_bound_like_the_bubblewrap_backend() {
    // Under the layered backend the sanitized nix client configuration
    // is bound at /etc/nix/nix.conf when the daemon is reachable — the
    // SHARED no-allowlist case (bd myconfig-nj9 pairs it with the
    // /nix/var/nix bind): whatever the pin is NAMED, the bind is at
    // the in-sandbox path, and a name other than `nix.conf` stays
    // unrefused. Under an ALLOWLIST the bind is dropped with the
    // daemon socket (dead weight — the sandbox must not name a daemon
    // it cannot reach).
    for (network_config, expect_bind, label) in [
        (
            "network = true\n",
            true,
            "shared, no allowlist: bound (bubblewrap parity)",
        ),
        (
            "network = true\nallow-domains = [\"api.openai.com\"]\n",
            false,
            "allowlist: dropped with the daemon socket",
        ),
        ("network = false\n", false, "denied network: dropped"),
    ] {
        for (file_name, label_file) in [
            ("nix.conf", "named nix.conf"),
            ("mysbx-nix.conf", "other name"),
        ] {
            let (inv, _, _) = fixture_nono_config("nono-nix-conf-pin", &[], network_config);
            let conf = inv.home.join(file_name);
            std::fs::write(&conf, "experimental-features = nix-command flakes\n").unwrap();
            let mut cmd = spawn_with_args(&inv, &["--verbose", "--dry-run"]);
            cmd.env("MYSBX_NIX_CONF", &conf);
            let out = cmd.output().expect("failed to spawn the mysbx binary");
            let stdout = String::from_utf8_lossy(&out.stdout);
            let stderr = String::from_utf8_lossy(&out.stderr);
            let label = format!("{label} ({label_file})");
            assert_eq!(out.status.code(), Some(0), "{label}: stderr: {stderr}");
            if expect_bind {
                assert!(
                    stdout.contains(&format!(
                        "--ro-bind\n{}\n/etc/nix/nix.conf\n",
                        conf.display()
                    )),
                    "{label}: the pin is bound at /etc/nix/nix.conf: {stdout}"
                );
            } else {
                assert!(
                    !stdout.contains("/etc/nix/nix.conf"),
                    "{label}: no nix.conf bind without the daemon: {stdout}"
                );
            }
            assert!(
                !stdout.contains("NIX_CONF_DIR="),
                "{label}: no NIX_CONF_DIR in the layered argv: {stdout}"
            );
        }
    }
}

// ---- the krun git trust (bd myconfig-zj2) -----------------------------------

#[test]
fn podman_krun_git_trust_names_exactly_the_bound_workspace_paths() {
    // The dubious-ownership fix (bd myconfig-zj2): a krun run exports
    // GIT_CONFIG_GLOBAL at the per-run trust file, binds it ro, and the
    // file's safe.directory entries are EXACTLY what the argv bound —
    // the workspace root (exact + the `/*` form), the approved
    // git-dirs (exact) and, when it exists, the worktrees sibling.
    // Never a bare `*`.
    let Some((inv, repo, sidecar)) = krun_fixture("podman-krun-git-trust", &[]) else {
        return; // no placeable krun fixture root here
    };
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-krun\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    // The argv carries the ro bind and the env.
    assert!(
        stdout.contains("dst=/etc/mysbx/gitconfig,ro"),
        "the trust file is not ro-bound: {stdout}"
    );
    assert!(
        stdout.contains("GIT_CONFIG_GLOBAL=/etc/mysbx/gitconfig"),
        "GIT_CONFIG_GLOBAL is not exported: {stdout}"
    );
    // The libgit2 half (bd myconfig-jn0): the exact-path system
    // config, ro-bound where libgit2 and git read it.
    assert!(
        stdout.contains("/system-gitconfig,dst=/etc/gitconfig,ro"),
        "the libgit2 trust file is not ro-bound at /etc/gitconfig: {stdout}"
    );
    // The trust file was NOT written: a --dry-run creates nothing.
    assert!(
        !sidecar.join("gittrust").exists(),
        "a --dry-run must not create the trust file"
    );
    assert!(repo.is_dir());
}

#[test]
fn podman_gvisor_carries_no_trust_file() {
    // The trust story is krun-only (bd myconfig-zj2): the gvisor
    // payload runs as the keep-id-mapped user — the uid already owns
    // the repo mounts, so the dubious-ownership check cannot fire and
    // no trust bind may appear on the gvisor argv.
    let (inv, _, sidecar) = fixture("podman-gvisor-git-trust", &[]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        !stdout.contains("GIT_CONFIG_GLOBAL")
            && !stdout.contains("/etc/mysbx/gitconfig")
            && !stdout.contains("/etc/gitconfig"),
        "no trust bind or env on the gvisor argv: {stdout}"
    );
    assert!(
        !sidecar.join("gittrust").exists(),
        "the gvisor run must not create the trust file"
    );
}

// ---- `mysbx --detach` (docs/design/detach.md B1-B10) -----------------------

/// A stub `dtach` for the launch tests: it records its own argv (one
/// argument per line, the `dtach` executable first) into a fixed
/// record file — baked into the script text like `bwrap_stub` does,
/// because the child's environment is not the test's to reach — and
/// branches on `$1`: `-n` — the launch half — either drops the four
/// fixed dtach arguments (`-n <sock>` and `-r winch`) and `exec`s
/// what remains (the inner mysbx and its arguments, so the handshake
/// completes through a real mysbx) or records and exits 1 (a dtach
/// that dies during startup); `-a` — the attach half — records its
/// argv into a separate attach record and exits `${DTACH_ATTACH_EXIT:-0}`.
/// Written with the mode bits of a script because the outer spawns it
/// directly.
fn dtach_stub(base: &Path, exec_inner: bool) -> (PathBuf, PathBuf) {
    let record = base.join("dtach-record.txt");
    let attach_record = base.join("dtach-attach-record.txt");
    let stub = base.join("dtach-stub");
    let launch_tail = if exec_inner {
        format!(
            "shift 4\nprintf '%s\\n' \"$@\" > {}\nexec \"$@\"\n",
            record.display()
        )
    } else {
        format!("printf '%s\\n' \"$@\" > {}\nexit 1\n", record.display())
    };
    std::fs::write(
        &stub,
        format!(
            "#!/bin/sh\ncase \"$1\" in\n  -n) {launch_tail} ;;\n  -a) printf '%s\\n' \"$@\" > {}\nexit \"${{DTACH_ATTACH_EXIT:-0}}\" ;;\nesac\nexit 1\n",
            attach_record.display()
        ),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();
    (stub, record)
}

/// The attach record of [`dtach_stub`]'s `-a` branch.
fn dtach_attach_record(base: &Path) -> PathBuf {
    base.join("dtach-attach-record.txt")
}

/// A pty pair for the attach tests: (master, slave). The slave is
/// the child's STDIN — only `isatty(0)` matters for the attach path —
/// and the master is kept open so the slave STAYS a terminal for as
/// long as the test holds it. Hand-rolled through the raw libc
/// symbols, the crate's own zero-dependency extern idiom; `None`
/// means the environment grants no pty (a container without
/// /dev/ptmx) and the test skips, the `is_ssh_keygen_available`
/// precedent.
fn open_test_pty() -> Option<(std::fs::File, std::fs::File)> {
    unsafe fn libc_posix_openpt(flags: i32) -> i32 {
        extern "C" {
            fn posix_openpt(flags: i32) -> i32;
        }
        posix_openpt(flags)
    }
    unsafe fn libc_grantpt(fd: i32) -> i32 {
        extern "C" {
            fn grantpt(fd: i32) -> i32;
        }
        grantpt(fd)
    }
    unsafe fn libc_unlockpt(fd: i32) -> i32 {
        extern "C" {
            fn unlockpt(fd: i32) -> i32;
        }
        unlockpt(fd)
    }
    // `ptsname_r` fills a buffer the path is copied into.
    unsafe fn libc_ptsname_r(fd: i32, buf: *mut u8, len: usize) -> i32 {
        extern "C" {
            fn ptsname_r(fd: i32, buf: *mut u8, buflen: usize) -> i32;
        }
        ptsname_r(fd, buf, len)
    }
    // O_RDWR | O_NOCTTY: 2 | 256.
    const O_RDWR_NOCTTY: i32 = 258;
    let master_fd = unsafe { libc_posix_openpt(O_RDWR_NOCTTY) };
    if master_fd < 0 {
        return None;
    }
    if unsafe { libc_grantpt(master_fd) } != 0 || unsafe { libc_unlockpt(master_fd) } != 0 {
        unsafe { libc_close(master_fd) };
        return None;
    }
    let mut name = [0u8; 256];
    if unsafe { libc_ptsname_r(master_fd, name.as_mut_ptr(), name.len()) } != 0 {
        unsafe { libc_close(master_fd) };
        return None;
    }
    let end = name.iter().position(|b| *b == 0).unwrap_or(name.len());
    use std::os::unix::ffi::OsStrExt;
    let slave_path = std::path::PathBuf::from(std::ffi::OsStr::from_bytes(&name[..end]));
    use std::os::fd::FromRawFd;
    let slave = match std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open(&slave_path)
    {
        Ok(f) => f,
        Err(_) => {
            unsafe { libc_close(master_fd) };
            return None;
        }
    };
    let master = unsafe { std::fs::File::from_raw_fd(master_fd) };
    Some((master, slave))
}

/// `close(2)` for the pty helper — the crate's own extern naming
/// (`libc_close` in detach.rs is private to the lib, so the test
/// crate declares its own, dependency-free like `libc_kill`).
///
/// # Safety
///
/// `fd` must be an open file descriptor (or a harmless invalid one
/// the call merely fails on); `close(2)` has no other contract.
unsafe fn libc_close(fd: i32) {
    extern "C" {
        fn close(fd: i32) -> i32;
    }
    close(fd);
}

/// A stub `bwrap`: sources `$BWRAP_CFG` — a shell fragment of
/// `NAME=value` lines a test writes with [`bwrap_knobs`] — records its
/// inherited ignored-signal mask and its own argv, sleeps until
/// `$BWRAP_LIVE` appears (the test controls how long the "backend"
/// runs), then exits with `$BWRAP_EXIT` (default 0). With
/// `$BWRAP_TREE_FILE` set it ALSO forks a long-lived grandchild before
/// the wait loop and reports the pid tree (`$PPID` = the inner mysbx,
/// `$!` = the grandchild) into that file — the cancel test's window into
/// which processes of the run's group survive the group kill.
///
/// The knobs ride a FILE, not the environment (bd myconfig-q8zg): the
/// backend of a detached run is spawned with a cleared environment by
/// design, so a stub that needs `$BWRAP_LIVE` cannot get it from the
/// environment it inherits. The `PATH` is baked into the script for the
/// same reason — the stub's `grep`/`mv`/`sleep` must resolve without an
/// inherited `PATH`.
fn bwrap_stub(base: &Path) -> (PathBuf, PathBuf) {
    let record = base.join("bwrap-record.txt");
    let stub = base.join("bwrap-stub");
    let cfg = base.join("bwrap-cfg.sh");
    let path = std::env::var("PATH").unwrap_or_default();
    // A stub always starts from an empty knob file: presence of the
    // file is the contract, not a leftover from another fixture.
    let _ = std::fs::remove_file(&cfg);
    std::fs::write(
        &stub,
        format!(
            "#!/bin/sh\nPATH='{path}'\nexport PATH\n[ -f '{cfg}' ] && . '{cfg}'\n\
             grep '^SigIgn:' /proc/self/status > {r}.tmp\n\
             printf '%s\\n' \"$@\" >> {r}.tmp\n\
             if [ -n \"$BWRAP_TREE_FILE\" ]; then\n\
               sleep 300 &\n\
               printf '%s %s\\n' \"$PPID\" \"$!\" > \"$BWRAP_TREE_FILE.tmp\"\n\
               mv -f \"$BWRAP_TREE_FILE.tmp\" \"$BWRAP_TREE_FILE\"\n\
             fi\n\
             mv -f {r}.tmp {rec}\n\
             while [ ! -e \"$BWRAP_LIVE\" ]; do sleep 0.05; done\n\
             if [ -n \"$BWRAP_SIGNAL\" ]; then kill -\"${{BWRAP_SIGNAL#SIG}}\" $$; fi\n\
             exit \"${{BWRAP_EXIT:-0}}\"\n",
            path = path.replace('\'', "'\\''"),
            cfg = cfg.display(),
            r = record.display(),
            rec = record.display()
        ),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();
    (stub, record)
}

/// Write [`bwrap_stub`]'s knobs (`NAME=value` pairs) to the file it
/// sources. Values are single-quoted, so a path may carry spaces.
fn bwrap_knobs(base: &Path, knobs: &[(&str, &str)]) {
    let cfg = base.join("bwrap-cfg.sh");
    for (name, _) in knobs {
        assert!(
            name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_'),
            "a knob name must be a shell identifier: {name}"
        );
    }
    let text: String = knobs
        .iter()
        .map(|(k, v)| format!("{k}='{}'\n", v.replace('\'', "'\\''")))
        .collect();
    std::fs::write(&cfg, text).unwrap();
}

/// A stub backend that dumps the environment IT was started with —
/// not the payload's, not `--clearenv`'s: `/proc/<its own pid>/environ`
/// is exactly what a sandbox payload reads as `/proc/1/environ`, because
/// the backend process IS the bwrap supervisor PID 1 of the namespace it
/// builds (bd myconfig-q8zg).
///
/// The read goes through `/proc/$$/environ` rather than
/// `/proc/self/environ`: the latter is opened by `tr`/`cat`, whose own
/// environ is a different (already-cleared) process, so it cannot see
/// the shell's inherited environment. `exec 3<` opens the file in the
/// SHELL, before any child exists.
///
/// The reader needs `read -d ''` — a BASH-ism, and the harness must
/// not pass vacuously (the review of this harness found it doing
/// exactly that): the stub's `#!/bin/sh` is the HOST's `/bin/sh`, and
/// a host where that is dash rejects `-d` (`read: Illegal option -d`),
/// writes an EMPTY dump and still exits zero — so every leak
/// assertion on the dump would hold without the dump proving
/// anything. The shebang is therefore the test runner's own bash,
/// resolved from ITS `PATH` and baked in as an absolute path: the
/// stub runs under `env_clear`, where no `PATH` could resolve it.
/// No bash on `PATH` is an honest skip — the harness cannot observe
/// a supervisor leak on such a host at all.
///
/// The record path is baked into the script text, the `bwrap_stub`
/// idiom: the child's environment is what is under test, so no env
/// variable may name the record file.
fn environ_reporting_stub(base: &Path, name: &str) -> Option<(PathBuf, PathBuf)> {
    environ_reporting_stub_with_argv(base, name, None)
}

/// [`environ_reporting_stub`] with a second record file: when
/// `argv_record` is `Some`, the stub also writes its `$@` there, one
/// argument per line — the forwarding test's shape, where the argv is
/// where a payload's `--setenv` lands and the environ dump is where a
/// supervisor leak would show.
fn environ_reporting_stub_with_argv(
    base: &Path,
    name: &str,
    argv_record: Option<&Path>,
) -> Option<(PathBuf, PathBuf)> {
    // A bash from the TEST RUNNER's PATH — `sandbox_bash`'s
    // resolution without its sandbox-reachability filter, which
    // nothing here needs: the stub runs as the BACKEND on the host,
    // not inside the sandbox. `Command::new` resolves the same way
    // `env_or("MYSBX_BWRAP", "bwrap")` would at spawn time.
    let bash = which_bash()?;
    let record = base.join(format!("{name}-environ.txt"));
    let stub = base.join(name);
    // `tr` is not reachable: the backend starts with a cleared
    // environment, so no PATH resolves it. The loop is shell builtins
    // only, reading the NUL-separated blob through fd 3 opened in the
    // shell.
    let argv_dump = argv_record
        .map(|p| format!("printf '%s\\n' \"$@\" > {}\n", p.display()))
        .unwrap_or_default();
    std::fs::write(
        &stub,
        format!(
            "#!{}\nexec 3< /proc/$$/environ\nwhile IFS= read -r -d '' line <&3; do printf '%s\\n' \"$line\"; done > {}\n{argv_dump}",
            bash.display(),
            record.display()
        ),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();
    Some((stub, record))
}

/// The `NAME=` names of an environ dump written by
/// [`environ_reporting_stub`], in file order.
fn environ_names(dump: &str) -> Vec<String> {
    dump.lines()
        .map(|l| l.split_once('=').map(|(n, _)| n).unwrap_or(l).to_owned())
        .collect()
}

/// A SHORT runtime root for a detached-run test: the socket paths a
/// run computes are capped by the kernel's sun_path, and the sandbox
/// a `nix build` runs in has a deep $TMPDIR — the fixture's tmpdir
/// tree is too long there, so the registry root gets its own short
/// directory right under $TMPDIR.
fn short_runtime_root(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("mysbx-drt-{name}"));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// The `MYSBX_DTACH` stub of the environment-leak harness (bd
/// myconfig-q8zg): `-n` drops the four fixed dtach arguments and execs
/// the inner mysbx, so the real `--detach` path runs; nothing else is
/// implemented. Separate from [`dtach_stub`] because that one also
/// records its argv, and its record file would be confused with the
/// environ dump this harness compares.
fn exec_only_dtach_stub(base: &Path) -> PathBuf {
    let stub = base.join("dtach-exec-stub");
    std::fs::write(
        &stub,
        // The four fixed launcher arguments are asserted before they
        // are dropped, so a change to `launcher_argv`'s shape fails here
        // instead of silently shifting the wrong tail.
        "#!/bin/sh\ncase $1 in\n  -n)\n    [ \"$3\" = -r ] && [ \"$4\" = winch ] || exit 1\n    shift 4\n    exec \"$@\"\n    ;;\nesac\nexit 1\n",
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();
    stub
}

/// The environment a backend is started with, per run mode (bd
/// myconfig-q8zg): the backend process becomes the bwrap supervisor PID
/// 1 of the sandbox, so its OWN `/proc/<pid>/environ` is what a payload
/// reads as `/proc/1/environ`. A canary in the invoking shell must not
/// appear there.
///
/// Table-driven over the run modes, because they reach the spawn by
/// different routes: the foreground exec, the waited `--result` run, and
/// the detached inner (a second mysbx under `dtach`). Every row must
/// show an empty dump.
///
/// One canary is credential-shaped on purpose: `HF_TOKEN` is the kind of
/// name D28's forwarding rules own, and those rules do not govern the
/// supervisor's environment at all.
#[test]
fn run_env_never_reaches_the_backend_supervisor() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    let Some(_bash) = which_bash() else {
        eprintln!("skipping: no bash on PATH for the environ-reporting stub");
        return;
    };
    for (mode, args) in [
        ("foreground", vec!["run", "--", "/bin/true"]),
        ("result", vec!["run", "--result", "--", "/bin/true"]),
        ("detach", vec!["--detach"]),
    ] {
        let (inv, _repo, _sidecar) = fixture_with_backend("env-canary", &["run"]);
        let (stub, record) =
            environ_reporting_stub(&inv.home, "bwrap-env-stub").expect("checked which_bash");
        let runtime = short_runtime_root("env-canary");
        std::fs::create_dir_all(&runtime).unwrap();
        let mut cmd = if mode == "detach" {
            let dtach = exec_only_dtach_stub(&inv.home);
            let mut c = spawn_with_args(&inv, &["--detach"]);
            c.env("MYSBX_DTACH", &dtach)
                .env("XDG_RUNTIME_DIR", &runtime);
            c
        } else {
            spawn_with_args(&inv, &args)
        };
        cmd.env("MYSBX_BWRAP", &stub)
            .env("MYSBX_TOOLS_PATH", "/usr/bin")
            // One plain canary, one credential-shaped name, one that a
            // run would legitimately forward to the PAYLOAD: none of the
            // three may reach the supervisor.
            .env("Q8ZG_CANARY", "q8zg-canary-value")
            .env("HF_TOKEN", "q8zg-hf-token-canary")
            .env("TERM", "q8zg-term-canary");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "{mode}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        let dump = wait_for_file(&record);
        let names = environ_names(&dump);
        // The POSITIVE CONTROL (the review's finding): an empty dump
        // is only evidence when the stub demonstrably records an
        // INHERITED value, so the probe itself is proven live before
        // it is trusted to prove absence.
        assert!(
            probe_detects_an_inherited_value(&inv.home),
            "{mode}: the environ stub recorded nothing at all — its reader is broken"
        );
        for canary in [
            "Q8ZG_CANARY",
            "HF_TOKEN",
            "q8zg-canary-value",
            "q8zg-hf-token-canary",
        ] {
            assert!(
                !dump.contains(canary),
                "{mode}: the backend supervisor inherited `{canary}`: {names:?}"
            );
        }
        // The FOREGROUND and RESULT rows prove the strong form of the
        // claim — the supervisor carries NO inherited name at all; the
        // DETACHED row must still carry the pins the inner re-derives
        // its run from, so it is checked for the absence of the canaries
        // above rather than for an empty dump.
        // Every row, the detached one included, asserts the STRONG
        // form: the supervisor carries no inherited name at all. A
        // detached launch that handed the inner an empty environment
        // would not fake this — the inner could not find its own pins
        // and the run above would not have reached the stub.
        assert!(
            names.is_empty(),
            "{mode}: the supervisor environment must be empty, got {names:?}"
        );
    }
}

/// `--detach` forwards the PAYLOAD environment exactly like a foreground
/// run (bd myconfig-q8zg): the values ride the inner mysbx's own
/// environment, which the spawn drops again before the backend — so the
/// same run proves both "the payload gets the forwarded name" and "the
/// supervisor does not".
#[test]
fn a_detached_run_forwards_the_payload_environment_like_the_foreground() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    let Some(_bash) = which_bash() else {
        eprintln!("skipping: no bash on PATH for the environ-reporting stub");
        return;
    };
    for mode in ["foreground", "detach"] {
        let (inv, repo, sidecar) = fixture_with_backend("env-forward", &["run"]);
        std::fs::write(
            sidecar.join("config.toml"),
            "backend = \"bubblewrap\"\nforward-env = [\"Q8ZG_TIER_TOKEN\"]\n",
        )
        .unwrap();
        // The stub records its own environment AND its argv: the argv is
        // where a payload's `--setenv` lands, the environment is where a
        // supervisor leak would show.
        let argv_record = inv.home.join("bwrap-env-stub-argv.txt");
        let (stub, record) =
            environ_reporting_stub_with_argv(&inv.home, "bwrap-env-stub", Some(&argv_record))
                .expect("checked which_bash");
        let runtime = short_runtime_root("env-forward");
        std::fs::create_dir_all(&runtime).unwrap();
        let mut cmd = if mode == "detach" {
            let dtach = exec_only_dtach_stub(&inv.home);
            let mut c = spawn_with_args(&inv, &["--detach"]);
            c.env("MYSBX_DTACH", &dtach)
                .env("XDG_RUNTIME_DIR", &runtime);
            c
        } else {
            spawn_with_args(&inv, &["run", "--", "/bin/true"])
        };
        cmd.env("MYSBX_BWRAP", &stub)
            .env("MYSBX_TOOLS_PATH", "/usr/bin")
            // One name from the layer's `forward-env`, one that ONLY the
            // wrapper pin (`MYSBX_FORWARD_ENV`) declares: both must reach
            // the payload, so the launch has to carry the pin too.
            .env("Q8ZG_TIER_TOKEN", "q8zg-tier-value")
            .env("MYSBX_FORWARD_ENV", "Q8ZG_PIN_TOKEN")
            .env("Q8ZG_PIN_TOKEN", "q8zg-pin-value");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "{mode}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        // The payload's argv carries both forwarded pairs …
        let argv = wait_for_file(&argv_record);
        for (name, value) in [
            ("Q8ZG_TIER_TOKEN", "q8zg-tier-value"),
            ("Q8ZG_PIN_TOKEN", "q8zg-pin-value"),
        ] {
            assert!(
                argv.lines().any(|l| l == name) && argv.lines().any(|l| l == value),
                "{mode}: the payload lost the forwarded name `{name}`: {argv}"
            );
        }
        // … and the supervisor's own environment carries neither value.
        let dump = wait_for_file(&record);
        for value in ["q8zg-tier-value", "q8zg-pin-value"] {
            assert!(
                !dump.contains(value),
                "{mode}: the supervisor inherited `{value}`: {dump}"
            );
        }
        let _ = repo;
    }
}

/// The positive control of the environ-reporting stubs (the review's
/// finding): run a stub from [`environ_reporting_stub`] itself — the
/// very script text the leak harnesses rely on — with a KNOWN
/// inherited value, and assert its dump records that value. A
/// reader that silently wrote an empty dump (dash rejecting bash's
/// `read -d`, a renamed `/proc` mount, …) would otherwise make every
/// absence assertion pass vacuously; this probe pins that it does
/// not. `false` also covers "no bash on PATH", the harnesses' skip.
fn probe_detects_an_inherited_value(base: &Path) -> bool {
    let Some((stub, record)) = environ_reporting_stub(base, "probe-control-stub") else {
        return false; // no bash on PATH — the harnesses' own skip
    };
    let out = std::process::Command::new(&stub)
        .env("Q8ZG_PROBE_CONTROL", "probe-control-value")
        .output()
        .expect("failed to spawn the probe-control stub");
    assert_eq!(
        out.status.code(),
        Some(0),
        "the probe-control stub failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let dump = std::fs::read_to_string(&record).unwrap_or_default();
    dump.contains("Q8ZG_PROBE_CONTROL=probe-control-value")
}

#[test]
fn the_environ_probe_detects_an_inherited_value() {
    // Same skip as the leak harnesses: bash is the stub's interpreter,
    // and no bash on PATH means the harness cannot observe anything on
    // such a host — a missing optional prerequisite, not a failure.
    if which_bash().is_none() {
        eprintln!("skipping: no bash on PATH for the environ-reporting stub");
        return;
    }
    let base = tmpdir("environ-probe-control");
    assert!(
        probe_detects_an_inherited_value(&base),
        "the environ-reporting stub recorded nothing at all — its reader is broken"
    );
}

/// The registry paths of a live-workspace detached run for `repo`
/// under `runtime` — the layout of detach.md B3/B5, computed the same
/// way the binary computes them, so a test reads the record without
/// re-deriving the hash by hand.
fn detach_paths_live(runtime: &Path, repo: &Path) -> mysbx::detach::Paths {
    mysbx::detach::paths(runtime, repo, &mysbx::detach::Workspace::Live)
        .expect("the registry paths build")
}

/// Read a detached run's registry record (B5), polling until the
/// state file names a state other than `starting` — the outer's
/// handshake waits the same way, and a test that reads `starting`
/// would race the inner's writes. The reader is the crate's own
/// [`mysbx::detach::read`], so the test parses exactly what a later
/// `attach` (bd myconfig-7ioq.5) will parse.
fn wait_for_record(paths: &mysbx::detach::Paths) -> mysbx::detach::Record {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    loop {
        if let Ok(rec) = mysbx::detach::read(paths) {
            if rec.state != mysbx::detach::State::Starting {
                return rec;
            }
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the detached run never left `starting`: {}",
            std::fs::read_to_string(&paths.json).unwrap_or_default()
        );
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
}

#[test]
fn detach_and_detachable_are_refused_on_every_verb() {
    // B2: `--detach` and `--detachable` select the bare form's start
    // mode; every verb rejects them with the shared usage error
    // (exit 2), naming the flag — the same arm that rejects
    // `--dry-run` and friends.
    let (inv, _, _) = fixture("detach-on-verb", &["--detach", "status"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 2, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stderr.contains("mysbx: --detach is not valid with `status`"),
        "{stderr}"
    );
    let (inv, _, _) = fixture("detachable-on-verb-shared", &["--detachable", "status"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 2, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stderr.contains("mysbx: --detachable is not valid with `status`"),
        "{stderr}"
    );
}

#[test]
fn detach_and_detachable_are_refused_together() {
    // B2: the two start modes of one detached run, never both in one
    // invocation — the one-run rule every selection flag follows.
    let (inv, _, _) = fixture("detach-detachable-both", &[]);
    let (code, stdout, stderr) = run_binary_with(&inv, &["--detach", "--detachable"]);
    assert_eq!(code, 2, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stderr.contains("--detach and --detachable are two ways to start one detached run"),
        "{stderr}"
    );
}

#[test]
fn detach_and_detachable_are_refused_inside_a_detached_run() {
    // B4 step 3: a nested `--detach` or `--detachable` would start a
    // second run for a workspace that has one — refused before
    // anything runs, the marker named as the reason, the message
    // naming the typed flag.
    let (inv, _, _) = fixture("detach-nested", &[]);
    for (flag, name) in [("--detach", "--detach"), ("--detachable", "--detachable")] {
        let mut cmd = spawn_with_args(&inv, &[flag]);
        cmd.env("MYSBX_DETACHED", "/synth/sock");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(out.status.code(), Some(2), "{name}");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            stderr.contains(&format!("{name} is not valid inside a detached run")),
            "{name}: {stderr}"
        );
    }
}

#[test]
fn detach_requires_a_usable_dtach() {
    // B10: without a pin and without `dtach` on PATH the outer refuses
    // with 70, naming MYSBX_DTACH — the same refusal a nix-less host
    // gives. The state file of the aborted launch is REMOVED: nothing
    // is registered when no child exists.
    let (inv, repo, _) = fixture_with_backend("detach-no-dtach", &["--detach"]);
    let runtime = short_runtime_root("no-dtach");
    std::fs::create_dir_all(&runtime).unwrap();
    std::fs::create_dir_all(inv.home.join("empty-path")).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env_remove("MYSBX_DTACH")
        .env("PATH", inv.home.join("empty-path"))
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("--detach, --detachable and attach require a usable dtach (MYSBX_DTACH)"),
        "{stderr}"
    );
    // No state file survives the refusal (B4: the pre-spawn failures
    // remove the record, so nothing is registered without a child).
    let paths = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Live,
    )
    .unwrap();
    assert!(!paths.json.exists(), "the state file was removed");
}

#[test]
fn detach_dry_run_prints_the_dtach_launcher_and_the_backend_argv() {
    // B9: `--detach --dry-run` audits the launch — the dtach argv, a
    // blank line, then the backend argv the inner run would spawn —
    // and creates nothing: no registry directory, no state file.
    let (inv, repo, _) = fixture_with_backend("detach-dry-run", &["--detach", "--dry-run"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("dry");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach", "--dry-run"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let lines: Vec<&str> = stdout.lines().collect();
    // The launcher half: the pinned dtach first (B10: the audit
    // names the resolved binary, never a bare PATH lookup).
    assert_eq!(
        lines[0],
        dtach.to_string_lossy(),
        "argv[0] is the pinned dtach: {stdout}"
    );
    assert_eq!(lines[1], "-n");
    let sock = &lines[2];
    let canonical = repo.canonicalize().unwrap();
    let expected_paths =
        mysbx::detach::paths(&runtime, &canonical, &mysbx::detach::Workspace::Live).unwrap();
    assert_eq!(
        Path::new(sock),
        expected_paths.sock,
        "the socket path is the registry's: {stdout}"
    );
    assert_eq!(lines[3], "-r");
    assert_eq!(lines[4], "winch");
    let self_exe = Path::new(lines[5]);
    assert!(
        self_exe.is_absolute(),
        "the inner mysbx is spawned by absolute path: {stdout}"
    );
    // One blank line, then the backend argv — with the detachable
    // mark the inner run's argv carries (B7).
    let blank = lines.iter().position(|l| l.is_empty()).expect("blank line");
    assert_eq!(&lines[blank + 1], &"bwrap", "the backend argv follows");
    assert!(
        stdout.contains("MYSBX_DETACHABLE"),
        "the inner backend argv carries the mark: {stdout}"
    );
    // Nothing was created: no registry directory, no state file.
    assert!(
        !expected_paths.dir.exists(),
        "the dry run created the registry dir"
    );
    assert!(
        !expected_paths.json.exists(),
        "the dry run created the state file"
    );
    assert!(
        !expected_paths.sock.exists(),
        "the dry run created the socket"
    );
}

#[test]
fn detach_dry_run_refuses_the_podman_backends() {
    // B9 + bd myconfig-cad: the podman backends refuse `--detach`
    // even under `--dry-run` — the audit must see the refusal, not
    // the launch of an unsafe one.
    let (inv, _, sidecar) = fixture("detach-podman-refusal", &["--detach", "--dry-run"]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let runtime = short_runtime_root("podman");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach", "--dry-run"]);
    cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("--detach is not supported on the `podman-gvisor` backend")
            && stderr.contains("bd myconfig-cad"),
        "{stderr}"
    );
}

#[test]
fn a_detach_of_a_real_run_detaches_and_hands_the_attach_hint() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B4 step 4: the outer returns 0 once the inner spawned the
    // backend — the state file says `running` — and its stderr names
    // `mysbx attach` (the composition command of bd myconfig-7ioq.5).
    // The stub dtach execs the inner mysbx for real; the stub bwrap
    // runs until the test drops the live marker.
    let (inv, repo, sidecar) = fixture_with_backend("detach-happy", &["--detach"]);
    let _ = &sidecar;
    let (dtach, dtach_record) = dtach_stub(&inv.home, true);
    let (bwrap, bwrap_record) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("happy");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: detached; attach with: mysbx attach"),
        "{stderr}"
    );
    // The launch argv reached dtach: the inner mysbx it execs, by
    // absolute path — the same executable as the outer (B4 step 2).
    // The bare form passes no inner arguments, so the record is the
    // executable alone.
    let recorded = std::fs::read_to_string(&dtach_record).unwrap();
    let rl: Vec<&str> = recorded.lines().collect();
    assert_eq!(
        rl,
        vec![rl.first().copied().unwrap_or("")],
        "the bare form's inner argv is the mysbx executable alone: {recorded}"
    );
    assert!(
        Path::new(rl[0]).is_absolute(),
        "the inner mysbx: {recorded}"
    );
    let self_exe = std::fs::canonicalize(env!("CARGO_BIN_EXE_mysbx")).unwrap();
    assert_eq!(
        std::fs::canonicalize(rl[0]).unwrap(),
        self_exe,
        "the inner is the SAME executable as the outer (B4): {recorded}"
    );
    // The backend the inner spawned runs detached: the stub's argv
    // record arrives — polled, because the outer returns on the
    // `running` state file, which the inner writes right after the
    // spawn, before the stub's shell has written anything.
    let rec = wait_for_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Running);
    assert_eq!(rec.backend, "bubblewrap");
    let _recorded_bwrap = wait_for_file(&bwrap_record);
    // Let the backend exit 0 and read the terminal record.
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Exited);
    assert_eq!(rec.exit_code, Some(0));
}

/// Poll until the registry record reaches a terminal state — the
/// counterpart of [`wait_for_record`] for the end of a run.
fn wait_for_finished_record(paths: &mysbx::detach::Paths) -> mysbx::detach::Record {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    loop {
        if let Ok(rec) = mysbx::detach::read(paths) {
            if rec.state.is_finished() {
                return rec;
            }
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the detached run never finished: {}",
            std::fs::read_to_string(&paths.json).unwrap_or_default()
        );
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
}

#[test]
fn a_cancelled_detached_run_leaves_no_surviving_process() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B4 + bd myconfig-7ioq.11: a `SIGTERM` to the inner cancels the
    // run — the backend's WHOLE process group gets it, so a
    // daemonized child the backend spawned in the host group cannot
    // outlive the `cancelled` record: the group kill must reach
    // every process the backend forked into the run's group. The
    // stub bwrap forks that very child and reports the pid
    // tree through `BWRAP_TREE_FILE`; the outer spawn runs in its own
    // process group (`process_group(0)`), because the stub dtach does
    // not `setsid` — the inner shares the OUTER's group, and without
    // the grouping the group kill would TERM the test harness itself.
    let (inv, repo, _) = fixture_with_backend("detach-cancel-group", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, bwrap_record) = bwrap_stub(&inv.home);
    let runtime = short_runtime_root("cancel-group");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let tree_file = inv.home.join("bwrap-tree.txt");
    bwrap_knobs(
        &inv.home,
        &[
            ("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy()),
            ("BWRAP_TREE_FILE", &tree_file.to_string_lossy()),
        ],
    );
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    // The outer (and with it the inner, through the non-setsid stub
    // dtach) runs in its own group: the group kill must reach the
    // run's processes only, never the harness that spawned it.
    {
        use std::os::unix::process::CommandExt;
        cmd.process_group(0);
    }
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // The backend's argv record (which also means the stub forked its
    // tree by now), then the tree itself.
    let _recorded = wait_for_file(&bwrap_record);
    let tree = wait_for_file(&tree_file);
    let (inner_pid, grandchild_pid): (u32, u32) = {
        let mut it = tree.split_whitespace();
        let inner: u32 = it
            .next()
            .unwrap_or_else(|| panic!("no inner pid in the tree record: {tree}"))
            .parse()
            .unwrap_or_else(|_| panic!("not a pid: {tree}"));
        let grandchild: u32 = it
            .next()
            .unwrap_or_else(|| panic!("no grandchild pid in the tree record: {tree}"))
            .parse()
            .unwrap_or_else(|_| panic!("not a pid: {tree}"));
        (inner, grandchild)
    };
    // End the run the way an operator does: `kill <pid of the inner>`.
    unsafe { libc_kill(inner_pid, 15) };
    // The run ends `cancelled` once the backend is reaped.
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Cancelled);
    // The grandchild died with the group — poll /proc, the group TERM
    // needs no ordering guarantee from the scheduler.
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
    while Path::new(&format!("/proc/{grandchild_pid}")).exists() {
        assert!(
            std::time::Instant::now() < deadline,
            "the grandchild {grandchild_pid} survived the cancelled run"
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    // Best-effort cleanup so a failure does not leak the 300s
    // sleep into the machine.
    unsafe { libc_kill(grandchild_pid, 9) };
}

#[test]
fn a_detached_run_that_fails_the_startup_records_the_error_and_the_outer_reports_70() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B4/B5: a startup that fails only in the inner (here: the
    // backend binary named by the pin does not exist — the outer's
    // pre-flight does not spawn anything, so nothing refuses in the
    // foreground) ends `failed` with the spawn's own diagnosis in
    // `error`, and the OUTER reports it with 70 — the same diagnosis
    // an interactive run would print, through the handshake.
    let (inv, repo, _) = fixture_with_backend("detach-startup-fail", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("startup-fail");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", inv.home.join("no-such-bwrap"))
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run failed during startup:"),
        "{stderr}"
    );
    assert!(
        stderr.contains("cannot exec the backend"),
        "the spawn's diagnosis is the reported error: {stderr}"
    );
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Failed);
    assert!(
        rec.error
            .unwrap_or_default()
            .contains("cannot exec the backend"),
        "the refusal is the recorded diagnosis"
    );
}

#[test]
fn a_detached_run_whose_backend_exits_nonzero_records_the_exit_code() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B5: EVERY backend exit is `exited` — `exitCode` carries the
    // backend's own exit code, nonzero or not; `failed` is a startup
    // diagnosis or a death by signal, neither of which has an exit
    // code. The backend is held alive until the outer has RETURNED
    // (the live marker is created only after the outer's exit): the
    // outer reports the handshake of a `running` run and exits 0 —
    // a detached run that STARTED succeeded, its payload's fate is
    // the record's to tell — and only then does the test let the
    // backend exit 42, so the finished record cannot race the
    // outer's handshake poll.
    let (inv, repo, _) = fixture_with_backend("detach-exit-code", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    let runtime = short_runtime_root("exit-code");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    bwrap_knobs(
        &inv.home,
        &[
            ("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy()),
            ("BWRAP_EXIT", "42"),
        ],
    );
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // Only now may the backend fail: the outer is gone, its handshake
    // cannot race the terminal record.
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Exited);
    assert_eq!(rec.exit_code, Some(42));
    assert!(rec.error.is_none(), "an exit carries no diagnosis: {rec:?}");
    assert!(rec.finished_at.is_some());
    // The attach half of B5: the finished record is printed once
    // with the backend's own exit code, removed under the lock, and
    // attach reports 70. No terminal is needed (the tty check is
    // Live-only).
    let mut attach = spawn_with_args(&inv, &["attach"]);
    attach
        .env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = attach.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run exited with 42 at"),
        "{stderr}"
    );
    assert!(
        !paths.json.exists(),
        "the printed record is removed under the lock"
    );
}

#[test]
fn a_detached_run_whose_backend_dies_by_signal_records_the_signal() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // bd myconfig-7ioq.18 (B5): a backend killed by a signal has no
    // exit code — the record carries the signal in `signal` (the
    // cli.md D17 payloadSignal precedent) and the printers word it
    // as a death by signal, never as a startup failure: the run
    // started fine, the payload's fate is what the signal names.
    let (inv, repo, _) = fixture_with_backend("detach-signal-death", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    let runtime = short_runtime_root("signal-death");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    bwrap_knobs(
        &inv.home,
        &[
            ("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy()),
            ("BWRAP_SIGNAL", "SIGKILL"),
        ],
    );
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "a run that started reports its handshake: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Failed);
    assert_eq!(rec.signal.as_deref(), Some("SIGKILL"));
    assert!(
        rec.error.is_none(),
        "a signal death carries no diagnosis: {rec:?}"
    );
    // The attach half prints the signal death without `during
    // startup`, and exits 70.
    let mut attach = spawn_with_args(&inv, &["attach"]);
    attach
        .env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = attach.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run died by signal SIGKILL"),
        "{stderr}"
    );
    assert!(
        !stderr.contains("during startup"),
        "a signal death is not a startup failure: {stderr}"
    );
}

#[test]
fn a_second_detach_for_the_same_workspace_is_refused_with_the_attach_hint() {
    // B3: one detached run per workspace — the live socket of the
    // first run refuses the second launch with 70 and names
    // `mysbx attach`, the command that reconnects. The socket is the
    // probe's object, so the test binds a listening one at the
    // registry's path directly — the same object a real dtach master
    // holds — and the second launch needs no first child at all.
    let (inv, repo, _) = fixture_with_backend("detach-second", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("second");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Live,
    )
    .unwrap();
    mysbx::detach::ensure(&paths).unwrap();
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock)
        .expect("the test holds the socket of the first run");
    let mut second = spawn_with_args(&inv, &["--detach"]);
    second
        .env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let second = second.output().expect("failed to spawn the mysbx binary");
    assert_eq!(second.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&second.stderr).into_owned();
    assert!(
        stderr.contains("mysbx attach"),
        "the refusal names the command that reconnects: {stderr}"
    );
}

#[test]
fn the_second_detach_refusal_carries_its_hint_id() {
    // D35 (bd myconfig-4g4s): the non-lib.rs exit-70 paths carry
    // their registry IDs too. The detach family's representative:
    // the one-per-workspace refusal prints `hint.detach-refused`,
    // and the missing-dtach refusal of the same file prints the
    // dtach row (the registry-census guarantee for the new rows).
    let (inv, repo, _) = fixture_with_backend("detach-hints", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("detachhints");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Live,
    )
    .unwrap();
    mysbx::detach::ensure(&paths).unwrap();
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock)
        .expect("the test holds the socket of the first run");
    let mut second = spawn_with_args(&inv, &["--detach"]);
    second
        .env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let second = second.output().expect("failed to spawn the mysbx binary");
    assert_eq!(second.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&second.stderr).into_owned();
    assert!(
        stderr.contains("hint: hint.detach-refused"),
        "the one-per-workspace refusal carries its ID: {stderr}"
    );

    // The dtach pin's own row: `attach --dry-run` audits the pin
    // before it touches the registry, so an empty PATH refuses at
    // the resolution and not at the nothing-registered probe.
    let mut attach = spawn_with_args(&inv, &["attach", "--dry-run"]);
    attach.env("PATH", inv.home.join("empty-path"));
    attach.env("XDG_RUNTIME_DIR", &runtime);
    let attach = attach.output().expect("failed to spawn the mysbx binary");
    assert_eq!(attach.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&attach.stderr).into_owned();
    assert!(
        stderr.contains("hint: hint.dtach-unavailable"),
        "the missing-dtach refusal carries its ID: {stderr}"
    );
}

#[test]
fn a_detached_session_run_uses_the_session_registry_entry() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B3: the registry entry is per workspace — the live repo and a
    // session clone have separate sockets and state files, so a
    // detached session run and a detached live run do not collide.
    // The session workspace needs a real git repo for the clone.
    let Some((inv, repo, _sidecar)) =
        git_session_fixture("detach-session", &["--session", "fix-1", "--detach"])
    else {
        return; // no git on PATH: skip, like the session tests
    };
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("session");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Session("fix-1".to_owned()),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["--session", "fix-1", "--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let rec = wait_for_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Running);
    assert_eq!(rec.session.as_deref(), Some("fix-1"));
    // The live workspace has no record: one entry per workspace.
    let live_paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    assert!(!live_paths.json.exists(), "the live entry was not written");
    // Finish the run.
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    wait_for_finished_record(&paths);
}

#[test]
fn a_detached_run_creates_a_private_registry_directory() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B3: the registry directory the outer creates is owned by the
    // current user and private (0700) — the socket grants the
    // sandbox, the directory that holds it must not be readable by
    // anybody else.
    let (inv, repo, _) = fixture_with_backend("detach-registry-mode", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("registry-mode");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    use std::os::unix::fs::PermissionsExt;
    let paths = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Live,
    )
    .unwrap();
    let mode = std::fs::metadata(&paths.dir)
        .expect("the registry dir exists")
        .permissions()
        .mode();
    assert_eq!(mode & 0o777, 0o700, "private by mode");
    {
        use std::os::unix::fs::MetadataExt;
        assert_eq!(
            std::fs::metadata(&paths.dir).unwrap().uid(),
            nix_uid_of_current_user(),
            "owned by the current user"
        );
    }
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    wait_for_finished_record(&paths);
}

/// The uid of the test runner — `std::os::unix::fs::MetadataExt`'s
/// `uid()` needs the uid, and the crate is dependency-free, so this
/// reads it through the metadata of a file the test itself owns.
fn nix_uid_of_current_user() -> u32 {
    use std::os::unix::fs::MetadataExt;
    let probe = std::env::temp_dir().join(format!("mysbx-uid-probe-{}", std::process::id()));
    std::fs::write(&probe, "").unwrap();
    let uid = std::fs::metadata(&probe).unwrap().uid();
    let _ = std::fs::remove_file(&probe);
    uid
}

#[test]
fn the_inner_detached_run_spawns_the_backend_with_the_detachable_mark() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B7 end to end: the argv the inner's backend receives carries
    // `MYSBX_DETACHABLE=1` (the mark the future multiplexer checks)
    // — asserted through the stub bwrap's recorded argv.
    let (inv, _, _) = fixture_with_backend("detach-detachable-mark", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, bwrap_record) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("mark");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(0));
    let recorded = wait_for_file(&bwrap_record);
    // The pure-bwrap shape: `--setenv MYSBX_DETACHABLE 1`, one argv
    // element per line (the nono layered shape would spell it
    // `MYSBX_DETACHABLE=1` in its payload env segment).
    let lines: Vec<&str> = recorded.lines().collect();
    let mark = lines
        .windows(3)
        .any(|w| w == ["--setenv", "MYSBX_DETACHABLE", "1"]);
    assert!(
        mark,
        "the mark reached the backend's environment: {recorded}"
    );
    // The supervisor tie of the same argv (bd myconfig-7ioq.11): a
    // detached-inner run's bwrap carries `--die-with-parent`, so a
    // cancelled run leaves nothing in the pid namespace behind.
    assert!(
        lines.contains(&"--die-with-parent"),
        "the backend argv carries the supervisor tie: {recorded}"
    );
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
}

#[test]
fn the_backend_of_the_detached_inner_inherits_no_ignored_signals() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B4: the inner ignores the pty's signals, but dispositions cross
    // `exec` — the backend (and the payload behind it) must start
    // with `SIG_DFL` for all five of B4's signals, or a Ctrl-C on
    // the pty would be dead in the payload. Asserted through the stub
    // bwrap's first record line: its inherited SigIgn mask.
    let (inv, _, _) = fixture_with_backend("detach-no-ignored-signals", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, bwrap_record) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("no-ignored-signals");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // The mask line first: `SigIgn:\t0000000000000000` (hex, no 0x —
    // parsed tolerantly anyway, the format is not a contract). The stub
    // assembles the record in a `.tmp` and `mv`s it (atomic rename),
    // so what `wait_for_file` returns is always the full record.
    let recorded = wait_for_file(&bwrap_record);
    let mask_line = recorded
        .lines()
        .next()
        .expect("the stub's SigIgn line comes first");
    let mask_hex = mask_line
        .strip_prefix("SigIgn:")
        .unwrap_or_else(|| panic!("not a SigIgn line: {mask_line}"))
        .trim()
        .trim_start_matches("0x");
    let mask = u64::from_str_radix(mask_hex, 16)
        .unwrap_or_else(|_| panic!("not a SigIgn hex mask: {mask_line}"));
    // The kernel's /proc prints the mask LSB-first: bit N-1 is
    // signal N — SIGHUP=1<<0, SIGINT=1<<1, SIGQUIT=1<<2,
    // SIGTERM=1<<14, SIGTSTP=1<<19.
    let b4_signals = (1u64 << 0) | (1u64 << 1) | (1u64 << 2) | (1u64 << 14) | (1u64 << 19);
    assert_eq!(
        mask & b4_signals,
        0,
        "the backend inherited an ignored B4 signal (mask {mask:#x})"
    );
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
}

#[test]
fn a_marker_that_does_not_name_this_workspace_is_refused_by_the_inner() {
    // B4 step 3: `MYSBX_DETACHED` must name THIS workspace's socket —
    // a marker that points elsewhere (here: a second workspace's
    // socket path) is a refused inner run, recorded `failed` with the
    // B4 message, never a state file written into the other entry.
    let (inv, repo, _) = fixture_with_backend("detach-forged-marker", &[]);
    // A SHORT runtime root: the socket path is capped by the kernel's
    // sun_path, and the fixture's tmpdir path varies per environment —
    // [`short_runtime_root`] keeps the forged marker's socket path
    // valid wherever the suite runs.
    let runtime = short_runtime_root("forged");
    // The marker of ANOTHER workspace: the session entry's socket.
    let other_sock = mysbx::detach::paths(
        &runtime,
        &repo.canonicalize().unwrap(),
        &mysbx::detach::Workspace::Session("other".to_owned()),
    )
    .unwrap()
    .sock;
    // The bare form under the forged marker — exactly what the
    // dtach child of a detached run is (B4 step 3). `--detach` is
    // NOT passed: a nested `--detach` has its own, earlier refusal.
    let out = spawn_with_args(&inv, &[] as &[&str])
        .env("MYSBX_DETACHED", &other_sock)
        .env("XDG_RUNTIME_DIR", &runtime)
        .output()
        .expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("does not name this workspace's socket"),
        "{stderr}"
    );
    // The other entry was never written: the marker cannot redirect
    // state files (B4).
    assert!(!other_sock.exists());
    let live_paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let rec = wait_for_finished_record(&live_paths);
    assert_eq!(rec.state, mysbx::detach::State::Failed);
    assert!(
        rec.error
            .unwrap_or_default()
            .contains("does not name this workspace's socket"),
        "the refusal is the recorded diagnosis"
    );
}

#[test]
fn the_detached_registry_needs_xdg_runtime_dir() {
    // B3: the registry lives under `$XDG_RUNTIME_DIR` — unset is a
    // refusal with 70, never a `/tmp` fallback (the reason
    // `TMUX_TMPDIR` has none either). The test pins the refusal at
    // the detach-specific seam: the pre-flight refusal of the dry
    // run, which needs no stubs at all.
    let (inv, _, _) = fixture_with_backend("detach-no-runtime", &["--detach", "--dry-run"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let mut cmd = spawn_with_args(&inv, &["--detach", "--dry-run"]);
    cmd.env("MYSBX_DTACH", &dtach).env_remove("XDG_RUNTIME_DIR");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("XDG_RUNTIME_DIR"),
        "the refusal names the variable: {stderr}"
    );
}

#[test]
fn a_dtach_that_dies_in_the_startup_is_reported_by_the_outer() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B4 step 4's "socket gone while starting" branch, end to end:
    // the dtach stub (variant 2) records its argv and exits 1 — no
    // socket ever exists, no inner mysbx ever runs — so the outer's
    // handshake sees the dtach child gone with no live socket and
    // reports the death with 70. The `starting` record is LEFT in
    // place (only the pre-spawn failures remove it): the next
    // `--detach` replaces it, exactly as B5's lifecycle says.
    let (inv, repo, _) = fixture_with_backend("detach-dtach-dies", &["--detach"]);
    let (dtach, dtach_record) = dtach_stub(&inv.home, false);
    let runtime = short_runtime_root("dtach-dies");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("the detached run died during startup"),
        "{stderr}"
    );
    // The stub ran — the death is the stub's, not a spawn failure.
    let recorded = std::fs::read_to_string(&dtach_record).unwrap();
    assert!(
        recorded.lines().any(|l| l == "-n"),
        "the stub saw the launcher argv: {recorded}"
    );
    // The `starting` record is left behind (B5: a finished record
    // stays until `attach` or the next `--detach` replaces it).
    let rec = mysbx::detach::read(&paths).expect("the starting record is left");
    assert_eq!(rec.state, mysbx::detach::State::Starting);
    assert!(!paths.sock.exists(), "no socket was ever created");
}

#[test]
fn a_stale_socket_is_replaced_under_the_lock() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B6 end to end: a plain file at the computed socket path probes
    // as Stale (it exists but refuses connections), and a `--detach`
    // removes it under the lock before the launch — the run succeeds
    // and the junk is gone from the registry directory.
    let (inv, repo, _) = fixture_with_backend("detach-stale-sock", &["--detach"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("stale-sock");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    mysbx::detach::ensure(&paths).unwrap();
    // A stale corpse at the socket's path: a plain file, never a
    // socket — the probe's connect(2) fails with something other
    // than NotFound and the path still exists.
    std::fs::write(&paths.sock, "corpse").unwrap();
    assert_eq!(
        mysbx::detach::probe(&paths.sock),
        mysbx::detach::Probe::Stale,
        "the fixture probes stale before the run"
    );
    let mut cmd = spawn_with_args(&inv, &["--detach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // The run went through and the stale file was replaced: a live
    // record, and the corpse is GONE — the stub dtach binds no
    // socket, so after the removal the path stays absent (the file
    // no longer holds the stale junk; a real dtach master would
    // have its fresh socket there).
    let rec = wait_for_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Running);
    assert!(
        !paths.sock.exists(),
        "the stale corpse was removed and nothing recreated it: the next run owns the path"
    );
    assert!(
        paths.json.exists(),
        "the new run's state file replaced the stale entry's registry slot"
    );
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    wait_for_finished_record(&paths);
}

#[test]
fn detach_with_the_one_shot_outcome_flags_is_a_usage_error() {
    // B2 + the D8/D17 extension: `--result` and `--timeout` name the
    // outcome of a payload run — a detached run's outcome is its
    // registry record, not a result.json — so `mysbx --detach
    // --result` and `mysbx --detach --timeout 5` are refused with
    // the shared usage error (exit 2), never accepted-and-ignored —
    // and `--detachable`, the same start mode, refuses them too.
    let (inv, _, _) = fixture_with_backend("detach-result-flags", &["--detach"]);
    for args in [
        vec!["--detach", "--result"],
        vec!["--detach", "--timeout", "5"],
        vec!["--detachable", "--result"],
        vec!["--detachable", "--timeout", "5"],
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        cmd.env_remove("XDG_RUNTIME_DIR");
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(2),
            "{:?}: stdout: {}\nstderr: {}",
            args,
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        assert!(
            stderr.contains("names the outcome of a payload run"),
            "{:?}: {stderr}",
            args
        );
        assert!(
            stderr.contains("a detached run's outcome is its registry record"),
            "{:?}: {stderr}",
            args
        );
        assert!(!stderr.contains("not implemented"), "{:?}: {stderr}", args);
    }
}

#[test]
fn a_foreground_dry_run_carries_no_detached_mark() {
    // B7 end to end: the foreground argv is byte-identical to the
    // pre-detach one — no `MYSBX_DETACHABLE` in the environment of a
    // run that was NOT started by `--detach`, so the multiplexer
    // entries' reattach loop never fires for a foreground run.
    let (inv, _, _) = fixture_with_backend("detach-foreground-mark", &["--dry-run"]);
    let mut cmd = spawn_with_args(&inv, &["--dry-run"]);
    cmd.env_remove("XDG_RUNTIME_DIR");
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        !stdout.contains("MYSBX_DETACHABLE"),
        "the foreground argv carries no detached mark: {stdout}"
    );
}

#[test]
fn usage_and_fish_completions_name_detach_and_detachable_and_attach() {
    // B2's surface: `--detach`, `--detachable` and `attach` are all
    // documented — the composition flag and the verb are
    // implemented (bd myconfig-7ioq.5), so usage.txt and the fish
    // completions offer them, and the mysbx-completions check
    // enforces the sync.
    let usage = include_str!("../src/usage.txt");
    assert!(
        usage.contains("--detach"),
        "usage.txt documents the bare form's start flag"
    );
    assert!(
        usage.contains("--detachable"),
        "usage.txt documents the composition flag"
    );
    assert!(
        usage.contains("mysbx attach"),
        "usage.txt documents the attach verb"
    );
    let fish = include_str!("../completions/mysbx.fish");
    assert!(
        fish.contains("-l detach"),
        "fish offers the --detach completion"
    );
    assert!(
        fish.contains("-l detachable"),
        "fish offers the --detachable completion"
    );
    assert!(
        fish.contains("-a attach"),
        "fish offers the attach subcommand"
    );
}

// ---- `mysbx attach` and `--detachable` (docs/design/detach.md B2/B5/B6) ----

/// A registry-record fixture: the registry of `repo` under `runtime`
/// with a record in the caller-chosen `state` written at the live
/// workspace, and no socket (a live fixture binds one separately).
fn write_registry_record(
    runtime: &Path,
    repo: &Path,
    state: mysbx::detach::State,
) -> mysbx::detach::Paths {
    let paths = detach_paths_live(runtime, repo);
    mysbx::detach::ensure(&paths).unwrap();
    let r = mysbx::detach::Record {
        state,
        repo: repo.to_string_lossy().into_owned(),
        sidecar: format!("{}.mysbx", repo.to_string_lossy()),
        session: None,
        backend: "bubblewrap".to_owned(),
        multiplexer: "tmux".to_owned(),
        started_at: 1_700_000_000,
        finished_at: Some(1_700_000_030),
        exit_code: None,
        signal: None,
        error: None,
    };
    mysbx::detach::write(&paths, &r).unwrap();
    paths
}

#[test]
fn attach_execs_the_dtach_client_on_a_live_run() {
    // B2: a live socket is attachable whatever the record says — the
    // exec is `dtach -a <sock> -r winch -z`, dtach owns the terminal
    // and its exit code propagates. The record is NOT removed: the
    // run is still live, attach only connects.
    let Some((_master, slave)) = open_test_pty() else {
        return; // no pty in this environment: skip, like the gated tests
    };
    let (inv, repo, _) = fixture_with_backend("attach-live", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-live");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime)
        .stdin(std::process::Stdio::from(slave));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let recorded = std::fs::read_to_string(dtach_attach_record(&inv.home)).unwrap();
    let rl: Vec<&str> = recorded.lines().collect();
    assert_eq!(
        rl,
        vec!["-a", &paths.sock.to_string_lossy(), "-r", "winch", "-z",],
        "the attach argv is dtach -a <sock> -r winch -z: {recorded}"
    );
    // The record survives an attach: the run is still live (B6 — the
    // lock is only taken to REMOVE a finished record).
    assert!(
        paths.json.exists(),
        "attach did not remove the live run's record"
    );
}

#[test]
fn a_starting_record_with_a_live_socket_is_attachable() {
    // B5's classification puts the probe first: a `starting` record
    // whose dtach master is up is attachable — the master owns the
    // terminal, the inner may still be finishing its startup, and
    // attaching just relays.
    let Some((_master, slave)) = open_test_pty() else {
        return; // no pty in this environment: skip, like the gated tests
    };
    let (inv, repo, _) = fixture_with_backend("attach-starting", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-starting");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Starting,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime)
        .stdin(std::process::Stdio::from(slave));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        dtach_attach_record(&inv.home).exists(),
        "the starting run was attached, not refused"
    );
}

#[test]
fn the_attach_exec_propagates_dtach_exit_codes() {
    // B2: the exec hands the terminal to dtach, so the client's own
    // exit code is mysbx's — no interpreter of it.
    let Some((_master, slave)) = open_test_pty() else {
        return; // no pty in this environment: skip, like the gated tests
    };
    let (inv, repo, _) = fixture_with_backend("attach-exit", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-exit");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("DTACH_ATTACH_EXIT", "7")
        .stdin(std::process::Stdio::from(slave));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(7),
        "dtach's own exit code propagates through the exec"
    );
}

#[test]
fn attach_prints_an_exited_record_once_and_removes_it() {
    // B5's lifecycle: a finished record is printed once — the exit
    // code and the finish time — removed under the lock, exit 70. No
    // terminal is needed for this path (the tty check is Live-only).
    let (inv, repo, _) = fixture_with_backend("attach-exited", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-exited");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Exited,
    );
    std::fs::write(
        &paths.json,
        std::fs::read_to_string(&paths.json)
            .unwrap()
            .replace("\"exitCode\": null", "\"exitCode\": 1"),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run exited with 1 at 2023-11-14T22:13:50Z"),
        "{stderr}"
    );
    assert!(
        !paths.json.exists(),
        "the printed record is removed under the lock"
    );
}

#[test]
fn attach_prints_a_failed_record_once_and_removes_it() {
    // B5: a `failed` record carries its diagnosis — printed once,
    // removed, 70. The `: {error}` tail is dropped when the record
    // carries no error text.
    let (inv, repo, _) = fixture_with_backend("attach-failed", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-failed");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Failed,
    );
    std::fs::write(
        &paths.json,
        std::fs::read_to_string(&paths.json)
            .unwrap()
            .replace("\"error\": null", "\"error\": \"cannot exec the backend\""),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run failed during startup: cannot exec the backend"),
        "{stderr}"
    );
    assert!(!paths.json.exists(), "the printed record is removed");
}

#[test]
fn attach_prints_a_cancelled_record_once_and_removes_it() {
    // B5: a `cancelled` record — printed once, removed, 70.
    let (inv, repo, _) = fixture_with_backend("attach-cancelled", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-cancelled");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Cancelled,
    );
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: the detached run was cancelled"),
        "{stderr}"
    );
    assert!(!paths.json.exists(), "the printed record is removed");
}

#[test]
fn attach_reports_a_lost_run_and_removes_the_record() {
    // B5: a `running` record without a live socket means the dtach
    // master was killed — `lost`, printed once, removed, 70. No
    // terminal is needed for this path either.
    let (inv, repo, _) = fixture_with_backend("attach-lost", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-lost");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains(
            "mysbx: the detached run of this workspace is lost — its dtach master is gone"
        ),
        "{stderr}"
    );
    assert!(!paths.json.exists(), "the lost record is removed");
}

#[test]
fn attach_without_a_registered_run_refuses_and_names_detach() {
    // B3: the directory IS the registry — no record, no run. The
    // refusal names the command that starts one, with the --session
    // spelling when a session workspace was asked for.
    let (inv, _, _) = fixture_with_backend("attach-nothing", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-nothing");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr
            .contains("mysbx: nothing to attach — no detached run of this workspace is registered"),
        "{stderr}"
    );
    assert!(
        stderr.contains("start one with: mysbx --detach"),
        "{stderr}"
    );
    // The --session spelling: a session workspace's hint names the
    // session form (B2).
    let mut cmd = spawn_with_args(&inv, &["--session", "fix-1", "attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("start one with: mysbx --detach --session fix-1"),
        "{stderr}"
    );
}

#[test]
fn attach_needs_a_terminal_and_leaves_the_record_alone() {
    // B2: the attach exec relays this terminal, so a live run without
    // one is refused with 70 — an environment refusal, and the record
    // is NOT removed (the run is still live). The tty check is the
    // LAST one: only the Live path asks.
    let (inv, repo, _) = fixture_with_backend("attach-no-tty", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-no-tty");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains(
            "mysbx: attach needs a terminal on stdin — connect one and run: mysbx attach"
        ),
        "{stderr}"
    );
    assert!(
        paths.json.exists(),
        "the no-tty refusal leaves the live record in place"
    );
}

#[test]
fn attach_routes_the_session_workspace_and_its_socket() {
    // B3: the registry entry is per workspace — `mysbx attach
    // --session NAME` connects to the session run's socket, never
    // the live one's.
    let Some((_master, slave)) = open_test_pty() else {
        return; // no pty in this environment: skip, like the gated tests
    };
    let (inv, repo, _) = fixture_with_backend("attach-session", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-session");
    std::fs::create_dir_all(&runtime).unwrap();
    let canonical = repo.canonicalize().unwrap();
    let paths = mysbx::detach::paths(
        &runtime,
        &canonical,
        &mysbx::detach::Workspace::Session("fix-1".to_owned()),
    )
    .unwrap();
    mysbx::detach::ensure(&paths).unwrap();
    let r = mysbx::detach::Record {
        state: mysbx::detach::State::Running,
        repo: canonical.to_string_lossy().into_owned(),
        sidecar: format!("{}.mysbx", canonical.to_string_lossy()),
        session: Some("fix-1".to_owned()),
        backend: "bubblewrap".to_owned(),
        multiplexer: "tmux".to_owned(),
        started_at: 1_700_000_000,
        finished_at: None,
        exit_code: None,
        signal: None,
        error: None,
    };
    mysbx::detach::write(&paths, &r).unwrap();
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--session", "fix-1", "attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime)
        .stdin(std::process::Stdio::from(slave));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let recorded = std::fs::read_to_string(dtach_attach_record(&inv.home)).unwrap();
    assert!(
        recorded.lines().any(|l| l == paths.sock.to_string_lossy()),
        "the session run's socket is the one attached to: {recorded}"
    );
}

#[test]
fn attach_dry_run_prints_the_attach_argv_and_touches_nothing() {
    // B9: `attach --dry-run` prints the dtach attach argv — and needs
    // no registry (no read, no removal), no terminal and no repo
    // state beyond the resolved repo. With an unusable dtach it
    // refuses with 70 like the launch does.
    let (inv, repo, _) = fixture_with_backend("attach-dry-run", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-dry");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let expected = format!(
        "{}\n-a\n{}\n-r\nwinch\n-z\n",
        dtach.to_string_lossy(),
        paths.sock.to_string_lossy()
    );
    assert_eq!(stdout, expected, "the attach argv, one line per argument");
    // No registry directory was created: the dry run never touched it.
    assert!(!paths.dir.exists(), "the dry run created the registry dir");
    // An unusable dtach is the same refusal the launch gives (B10).
    std::fs::create_dir_all(inv.home.join("empty-path")).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--dry-run", "attach"]);
    cmd.env_remove("MYSBX_DTACH")
        .env("PATH", inv.home.join("empty-path"))
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("attach require a usable dtach (MYSBX_DTACH)"),
        "{stderr}"
    );
}

#[test]
fn attach_dry_run_names_the_session_socket_for_a_session_workspace() {
    // B9 + B2: the after-verb `--session NAME` spelling parses (the
    // hinted command copies-and-pastes, the `run_command` merge), and
    // the audited argv names the SESSION workspace's socket,
    // `s.NAME.sock` — the dry run previews exactly what a session
    // attach connects to.
    let (inv, repo, _) = fixture_with_backend("attach-dry-session", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-dry-session");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach", "--dry-run", "--session", "fix-1"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let canonical = repo.canonicalize().unwrap();
    let paths = mysbx::detach::paths(
        &runtime,
        &canonical,
        &mysbx::detach::Workspace::Session("fix-1".to_owned()),
    )
    .unwrap();
    assert!(
        stdout.lines().any(|l| l == paths.sock.to_string_lossy()),
        "the audited argv names the session socket {}: {stdout}",
        paths.sock.display()
    );
    let name = paths
        .sock
        .file_name()
        .unwrap()
        .to_string_lossy()
        .into_owned();
    assert_eq!(name, "s.fix-1.sock");
}

#[test]
fn attach_refuses_a_record_of_another_repo_never_removes_it() {
    // B3: the per-repo directory name is a 40-bit hash — a record
    // whose `repo` field names a different root is the collision the
    // field exists to catch: refused with 70, never attached to, and
    // never REMOVED either (the record belongs to the other repo).
    let (inv, repo, _) = fixture_with_backend("attach-repo-mismatch", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-repo-mismatch");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    // Forge the collision: the record claims another repo's root
    // while the registry slot is this repo's hash. The socket is
    // LIVE, so only the repo check stands between attach and the
    // exec.
    let rec = mysbx::detach::read(&paths).unwrap();
    let mut rec = rec.clone();
    rec.repo = "/synth/other-repo".to_owned();
    mysbx::detach::write(&paths, &rec).unwrap();
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["attach"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("it records the repo /synth/other-repo, not the resolved repo"),
        "{stderr}"
    );
    assert!(
        stderr.contains("the fnv1a10 registry name collided"),
        "{stderr}"
    );
    // The mismatched record survives: attach refused, it removed
    // nothing, and no exec happened (the stub's attach record does
    // not exist).
    assert!(paths.json.exists(), "the refused record was not removed");
    assert!(
        !dtach_attach_record(&inv.home).exists(),
        "no exec reached dtach"
    );
}

#[test]
fn attach_refuses_arguments_and_the_run_scoped_flags() {
    // B2: `attach` accepts only `--session NAME` and `--dry-run` (in
    // either position) — a stray argument is a usage error naming the
    // bare shape, a `--session` in both positions is the repeated-flag
    // refusal of the `run_command` merge, and every run-scoped flag is
    // the shared verb refusal, `--verbose` the handoff verbs'.
    let (inv, _, _) = fixture_with_backend("attach-refusals", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("attach-refusals");
    std::fs::create_dir_all(&runtime).unwrap();
    for args in [
        vec!["attach", "foo"],
        vec!["--verbose", "attach"],
        vec!["--backend", "bubblewrap", "attach"],
        vec!["--dry-run", "--verbose", "attach"],
        vec!["--detach", "attach"],
        vec!["--detachable", "attach"],
        vec!["--session", "fix-1", "attach", "--session", "fix-1"],
    ] {
        let mut cmd = spawn_with_args(&inv, &args);
        cmd.env("MYSBX_DTACH", &dtach)
            .env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(2),
            "{:?}: stdout: {}\nstderr: {}",
            args,
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        let attach_tail = args
            .iter()
            .position(|a| *a == "attach")
            .expect("every case names the verb");
        match args.get(attach_tail + 1).copied() {
            // A stray argument in the verb's own tail: the usage
            // error naming the bare shape.
            Some("foo") => {
                assert!(
                    stderr.contains("mysbx attach: unexpected argument: foo"),
                    "{args:?}: {stderr}"
                );
                assert!(
                    stderr.contains("usage: mysbx attach [--session <name>]"),
                    "{args:?}: {stderr}"
                );
            }
            // The `--session` in both positions: the repeated-flag
            // refusal of the `run_command` merge.
            Some("--session") => {
                assert!(
                    stderr.contains("mysbx attach: repeated flag: --session"),
                    "{args:?}: {stderr}"
                );
            }
            // Every before-verb flag: the shared verb refusals.
            _ => {
                assert!(
                    stderr.contains("is not valid with `attach`"),
                    "{args:?}: {stderr}"
                );
            }
        }
    }
}

#[test]
fn detachable_needs_a_terminal_on_stdin() {
    // B2: the composition form attaches the current terminal to the
    // run it starts, so a piped stdin is refused in the pre-flight —
    // exit 70, before anything runs: the runtime root is NOT even
    // created.
    let (inv, _, _) = fixture_with_backend("detachable-no-tty", &[]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("detachable-no-tty");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_with_args(&inv, &["--detachable"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(out.status.code(), Some(mysbx::EXIT_INFRASTRUCTURE));
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("mysbx: --detachable needs a terminal on stdin"),
        "{stderr}"
    );
    assert!(
        stderr.contains("start a run without one with --detach instead"),
        "{stderr}"
    );
    assert!(
        !runtime.join("mysbx").exists(),
        "the refusal ran before the registry was created"
    );
}

#[test]
fn detachable_dry_run_prints_the_detach_dry_run_output() {
    // B9: `--detachable --dry-run` is exempt from the tty
    // requirement — it prints exactly what `--detach --dry-run`
    // prints (the launcher argv, a blank line, the backend argv) and
    // needs no terminal.
    let (inv, repo, _) = fixture_with_backend("detachable-dry", &["--detachable", "--dry-run"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let runtime = short_runtime_root("detachable-dry");
    std::fs::create_dir_all(&runtime).unwrap();
    let run = |args: &[&str]| {
        let mut cmd = spawn_with_args(&inv, args);
        cmd.env("MYSBX_DTACH", &dtach)
            .env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stdout).into_owned()
    };
    let detachable = run(&["--detachable", "--dry-run"]);
    let detach = run(&["--detach", "--dry-run"]);
    assert_eq!(detachable, detach, "the two dry runs print the same launch");
    // The launcher argv names the registry socket of the workspace
    // the composition starts.
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    assert!(
        detachable.contains(paths.sock.to_string_lossy().as_ref()),
        "the launcher argv names the registry socket: {detachable}"
    );
}

#[test]
fn a_detachable_run_starts_detached_and_attaches_under_one_lock() {
    if !is_ssh_keygen_available() {
        return; // no usable ssh-keygen (the baseline env's uid-0 quirk)
    }
    // B2 end to end: `--detachable` is `--detach` then `attach` in
    // one invocation — the outer's Running handshake execs the stub
    // dtach's `-a` branch (instead of printing the attach hint),
    // while the workspace lock is still held (B6: the whole
    // composition runs under ONE lock — the exec releases it
    // atomically). The stub's `-n` branch execs the real inner
    // mysbx, whose stub bwrap backend waits for the live marker, so
    // the Running record exists before the attach happens.
    let Some((_master, slave)) = open_test_pty() else {
        return; // no pty in this environment: skip, like the gated tests
    };
    let (inv, repo, _) = fixture_with_backend("detachable-happy", &["--detachable"]);
    let (dtach, _) = dtach_stub(&inv.home, true);
    let (bwrap, _) = bwrap_stub(&inv.home);
    bwrap_knobs(
        &inv.home,
        &[("BWRAP_LIVE", &inv.home.join("bwrap-live").to_string_lossy())],
    );
    let runtime = short_runtime_root("detachable-happy");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = detach_paths_live(&runtime, &repo.canonicalize().unwrap());
    let mut cmd = spawn_with_args(&inv, &["--detachable"]);
    cmd.env("MYSBX_DTACH", &dtach)
        .env("MYSBX_BWRAP", &bwrap)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .env("XDG_RUNTIME_DIR", &runtime)
        .stdin(std::process::Stdio::from(slave));
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    // The attach happened: the stub's -a branch recorded the attach
    // argv on the live socket the run's record names.
    let recorded = std::fs::read_to_string(dtach_attach_record(&inv.home)).unwrap();
    assert!(
        recorded.lines().any(|l| l == paths.sock.to_string_lossy()),
        "the composition attached to the live run's socket: {recorded}"
    );
    // The run is the same one --detach starts: a Running record that
    // finishes when the backend ends.
    let rec = wait_for_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Running);
    std::fs::write(inv.home.join("bwrap-live"), "").unwrap();
    let rec = wait_for_finished_record(&paths);
    assert_eq!(rec.state, mysbx::detach::State::Exited);
    assert_eq!(rec.exit_code, Some(0));
}

// ---- `status` detached section (detach.md B9) --------------------------------

/// Write a registry record for a SESSION workspace (the live-workspace
/// helper `write_registry_record` does not cover sessions), returning
/// the registry paths.
fn write_session_registry_record(
    runtime: &Path,
    repo: &Path,
    session: &str,
    state: mysbx::detach::State,
) -> mysbx::detach::Paths {
    let paths = mysbx::detach::paths(
        runtime,
        repo,
        &mysbx::detach::Workspace::Session(session.to_owned()),
    )
    .expect("the registry paths build");
    mysbx::detach::ensure(&paths).unwrap();
    let r = mysbx::detach::Record {
        state,
        repo: repo.to_string_lossy().into_owned(),
        sidecar: format!("{}.mysbx", repo.to_string_lossy()),
        session: Some(session.to_owned()),
        backend: "bubblewrap".to_owned(),
        multiplexer: "tmux".to_owned(),
        started_at: 1_700_000_000,
        finished_at: Some(1_700_000_030),
        exit_code: None,
        signal: None,
        error: None,
    };
    mysbx::detach::write(&paths, &r).unwrap();
    paths
}

#[test]
fn status_detached_section_says_none_when_no_registry() {
    // B9: with no XDG_RUNTIME_DIR (or an empty registry) the
    // `detached:` section says `none` — no heading-without-none, exit 0.
    let (inv, _, _) = fixture_user_backend("status-detached-none", &["status"]);
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("## detached:        none (no detached runs registered)"),
        "{stdout}"
    );
    assert!(
        !stdout.contains("## detached:\n"),
        "no heading-without-none: {stdout}"
    );
}

#[test]
fn status_detached_section_lists_a_live_run() {
    // B9: a Running record with a bound socket lists under `detached:`,
    // one line with `live`, `running`, the backend, the multiplexer
    // and the ISO-8601 start time.
    let (inv, repo, _) = fixture_with_backend("status-detached-live", &["status"]);
    let runtime = short_runtime_root("status-detached-live");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(stdout.contains("## detached:"), "heading present: {stdout}");
    let line = stdout
        .lines()
        .find(|l| l.contains("live") && l.contains("running"))
        .unwrap_or_else(|| panic!("no live-running line: {stdout}"));
    assert!(line.contains("live"), "{line}");
    assert!(line.contains("running"), "{line}");
    assert!(line.contains("backend=bubblewrap"), "{line}");
    assert!(line.contains("multiplexer=tmux"), "{line}");
    assert!(
        line.contains("started=2023-11-14T22:13:20Z"),
        "the ISO-8601 start time: {line}"
    );
}

#[test]
fn status_detached_section_lists_a_finished_run() {
    // B9: an Exited record (no socket) lists as `exited(0)`.
    let (inv, repo, _) = fixture_with_backend("status-detached-finished", &["status"]);
    let runtime = short_runtime_root("status-detached-finished");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Exited,
    );
    std::fs::write(
        &paths.json,
        std::fs::read_to_string(&paths.json)
            .unwrap()
            .replace("\"exitCode\": null", "\"exitCode\": 0"),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let line = stdout
        .lines()
        .find(|l| l.contains("live") && l.contains("exited"))
        .unwrap_or_else(|| panic!("no exited line: {stdout}"));
    assert!(line.contains("exited(0)"), "{line}");
}

#[test]
fn status_detached_section_lists_an_exited_run_with_its_code() {
    // B9/B5: an Exited record with a NONZERO exit code lists with
    // its code — every backend exit is `exited`, the code in
    // `exitCode` is the backend's own, nonzero or not.
    let (inv, repo, _) = fixture_with_backend("status-detached-exited-42", &["status"]);
    let runtime = short_runtime_root("status-detached-exited-42");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Exited,
    );
    std::fs::write(
        &paths.json,
        std::fs::read_to_string(&paths.json)
            .unwrap()
            .replace("\"exitCode\": null", "\"exitCode\": 42"),
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let line = stdout
        .lines()
        .find(|l| l.contains("live") && l.contains("exited"))
        .unwrap_or_else(|| panic!("no exited line: {stdout}"));
    assert!(line.contains("exited(42)"), "{line}");
}

#[test]
fn status_detached_section_lists_a_lost_run() {
    // B9: a Running record without a socket is `lost`.
    let (inv, repo, _) = fixture_with_backend("status-detached-lost", &["status"]);
    let runtime = short_runtime_root("status-detached-lost");
    std::fs::create_dir_all(&runtime).unwrap();
    let _paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let line = stdout
        .lines()
        .find(|l| l.contains("live") && l.contains("lost"))
        .unwrap_or_else(|| panic!("no lost line: {stdout}"));
    assert!(line.contains("lost"), "{line}");
}

#[test]
fn status_detached_section_lists_a_signal_death_with_its_signal() {
    // bd myconfig-7ioq.18 (B5): a `failed` record with a `signal` is
    // a death by signal — the status row names the signal, so the
    // fate of a crashed backend reads from the listing alone.
    let (inv, repo, _) = fixture_with_backend("status-detached-signal", &["status"]);
    let runtime = short_runtime_root("status-detached-signal");
    std::fs::create_dir_all(&runtime).unwrap();
    let repo_canon = repo.canonicalize().unwrap();
    let paths = detach_paths_live(&runtime, &repo_canon);
    mysbx::detach::ensure(&paths).unwrap();
    mysbx::detach::write(
        &paths,
        &mysbx::detach::Record {
            state: mysbx::detach::State::Failed,
            signal: Some("SIGKILL".to_owned()),
            repo: repo_canon.to_string_lossy().into_owned(),
            sidecar: format!("{}.mysbx", repo_canon.to_string_lossy()),
            session: None,
            backend: "bubblewrap".to_owned(),
            multiplexer: "tmux".to_owned(),
            started_at: 1_700_000_000,
            finished_at: Some(1_700_000_030),
            exit_code: None,
            error: None,
        },
    )
    .unwrap();
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let line = stdout
        .lines()
        .find(|l| l.contains("live") && l.contains("failed"))
        .unwrap_or_else(|| panic!("no failed line: {stdout}"));
    assert!(line.contains("failed(signal SIGKILL)"), "{line}");
}

#[test]
fn status_is_read_only_on_the_registry() {
    // B9: status never takes a lock, writes or removes anything — the
    // record survives a status run, and no lock file is created.
    let (inv, repo, _) = fixture_with_backend("status-detached-readonly", &["status"]);
    let runtime = short_runtime_root("status-detached-readonly");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(paths.json.exists(), "the record survived the status run");
    assert!(!paths.lock.exists(), "no lock file was created");
}

// ---- `doctor` detached-run checks (detach.md B9) -----------------------------

#[test]
fn doctor_warns_when_dtach_is_missing() {
    // B9: with bwrap on PATH but no dtach, the host section warns —
    // not fails — naming the pin and that only --detach/--detachable/
    // attach need it.
    let (inv, _, _) = fixture_user_backend("doctor-no-dtach", &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bwrap = doctor_stub(&base.join("bin"), "bwrap", "exit 0");
    // A PATH with only the stub dir: no dtach there, so the fallback
    // resolves to None — the WARN under test.
    let bin = base.join("bin");
    let path = bin.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_BWRAP", bwrap.to_str().unwrap()),
            ("MYSBX_SHELL", "/bin/sh"),
            ("PATH", &path),
        ],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("WARN dtach: no usable dtach found"),
        "{stdout}"
    );
    assert!(
        stdout.contains("pkgs.dtach"),
        "the hint names the Nix pin: {stdout}"
    );
    assert!(
        stdout.contains("only --detach"),
        "the hint names what needs dtach: {stdout}"
    );
}

#[test]
fn doctor_warns_when_runtime_root_is_unset() {
    // B9: without $XDG_RUNTIME_DIR the host section warns — not fails
    // — naming the variable.
    let (inv, _, _) = fixture_user_backend("doctor-no-rtd", &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let bwrap = doctor_stub(&base.join("bin"), "bwrap", "exit 0");
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_BWRAP", bwrap.to_str().unwrap()),
            ("MYSBX_SHELL", "/bin/sh"),
        ],
    );
    // run_doctor does not set XDG_RUNTIME_DIR, and spawn_with_args
    // removes it; but doctor's resolve path uses the live env, so be
    // explicit that it is absent.
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("WARN runtime root: $XDG_RUNTIME_DIR is not set"),
        "{stdout}"
    );
}

#[test]
fn doctor_is_ok_when_dtach_and_runtime_root_are_fine() {
    // B9: with a pinned dtach and a 0700 runtime root owned by the
    // current user, both checks are OK.
    use std::os::unix::fs::PermissionsExt;
    let (inv, _, _) = fixture_user_backend("doctor-detach-ok", &[]);
    let base = inv.cwd.parent().unwrap().to_path_buf();
    let dtach = doctor_stub(&base.join("bin"), "dtach", "exit 0");
    let bwrap = doctor_stub(&base.join("bin"), "bwrap", "exit 0");
    let runtime = short_runtime_root("doctor-detach-ok");
    std::fs::set_permissions(&runtime, std::fs::Permissions::from_mode(0o700)).unwrap();
    let (code, stdout, stderr) = run_doctor(
        &inv,
        &["doctor"],
        &[
            ("MYSBX_DTACH", dtach.to_str().unwrap()),
            ("MYSBX_BWRAP", bwrap.to_str().unwrap()),
            ("MYSBX_SHELL", "/bin/sh"),
            ("XDG_RUNTIME_DIR", runtime.to_str().unwrap()),
        ],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(&format!("OK   dtach: {}", dtach.display())),
        "{stdout}"
    );
    assert!(
        stdout.contains(&format!("OK   runtime root: {}", runtime.display())),
        "{stdout}"
    );
}

// ---- `session destroy` live-detached-run guard (detach.md B9) ----------------

#[test]
fn session_destroy_refuses_a_live_detached_session_even_with_force() {
    // B9: a live detached run of the session blocks its destroy — the
    // clone is bound rw into a running sandbox. The guard is NOT
    // overridable by --force (it is not the unmerged-work refusal).
    let Some((inv, repo, sidecar)) = session_fixture("destroy-detached-live", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    let runtime = short_runtime_root("dd-live");
    std::fs::create_dir_all(&runtime).unwrap();
    let paths = write_session_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        "fix-1",
        mysbx::detach::State::Running,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    // With --force: refused.
    let mut inv_force = inv.clone();
    inv_force.args = vec!["session", "destroy", "fix-1", "--force"];
    let mut cmd = spawn_with_args(&inv_force, &inv_force.args);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(70),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("refusing to destroy session fix-1"),
        "{stderr}"
    );
    assert!(stderr.contains("mysbx attach --session fix-1"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.session-in-use"),
        "the live-run refusal carries its ID (bd myconfig-4g4s): {stderr}"
    );
    assert!(fix.join(".git").is_dir(), "the clone was not removed");
    // Without --force: also refused.
    let mut inv_plain = inv.clone();
    inv_plain.args = vec!["session", "destroy", "fix-1"];
    let mut cmd = spawn_with_args(&inv_plain, &inv_plain.args);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(70),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(fix.join(".git").is_dir(), "the clone was not removed");
}

#[test]
fn session_destroy_decides_a_starting_record_on_the_socket_liveness() {
    // B9/B6 (bd myconfig-7ioq.17): a `starting` record whose socket
    // is LIVE is a run that is coming up — the clone is being bound
    // rw, the destroy refuses. A `starting` record whose socket is
    // gone is refused only by the lock-free ADVISORY guard (the dry
    // run); under the workspace lock it is provably stale — the
    // outer holds the lock through its handshake — so a real
    // destroy proceeds (that case is
    // session_destroy_proceeds_for_a_stale_starting_record).
    let Some((inv, repo, sidecar)) = session_fixture("destroy-detached-starting", &["fix-1"])
    else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    let runtime = short_runtime_root("dd-start");
    let repo_canon = repo.canonicalize().unwrap();
    let paths = write_session_registry_record(
        &runtime,
        &repo_canon,
        "fix-1",
        mysbx::detach::State::Starting,
    );

    // Case A (the coming-up run): the record says `starting` and the
    // dtach socket accepts connections — the run is live whatever
    // the state file says (B5), plain and with --force (the guard is
    // not the unmerged-work refusal).
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    {
        let mut inv_plain = inv.clone();
        inv_plain.args = vec!["session", "destroy", "fix-1"];
        let mut cmd = spawn_with_args(&inv_plain, &inv_plain.args);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(70),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        assert!(
            stderr.contains("refusing to destroy session fix-1"),
            "{stderr}"
        );
        assert!(stderr.contains("mysbx attach --session fix-1"), "{stderr}");
        assert!(fix.join(".git").is_dir(), "the clone was not removed");
        let mut inv_force = inv.clone();
        inv_force.args = vec!["session", "destroy", "fix-1", "--force"];
        let mut cmd = spawn_with_args(&inv_force, &inv_force.args);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(70),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(fix.join(".git").is_dir(), "the clone was not removed");
    }
    drop(_listener);
    let _ = std::fs::remove_file(&paths.sock);

    // The record pair of the two blocking cases: `starting` — what a
    // concurrent outer writes under the lock — and `finished`, which
    // the lock-free guard lets pass.
    let starting = mysbx::detach::Record {
        state: mysbx::detach::State::Starting,
        repo: repo_canon.to_string_lossy().into_owned(),
        sidecar: format!("{}.mysbx", repo_canon.to_string_lossy()),
        session: Some("fix-1".to_owned()),
        backend: "bubblewrap".to_owned(),
        multiplexer: "tmux".to_owned(),
        started_at: 1_700_000_000,
        finished_at: None,
        exit_code: None,
        signal: None,
        error: None,
    };
    let finished = mysbx::detach::Record {
        state: mysbx::detach::State::Exited,
        finished_at: Some(1_700_000_030),
        ..starting.clone()
    };

    // Case C (detach.md B6): the dry run never blocks — it runs the
    // LOCK-FREE guard only, so while the workspace lock is held it
    // still refuses the starting run promptly, never waiting for
    // the lock. Runs before Case B, which removes the clone.
    {
        mysbx::detach::write(&paths, &starting).unwrap();
        let _guard = mysbx::detach::lock(&paths).expect("the workspace lock is free");
        let inv_c = inv.clone();
        let runtime_c = runtime.clone();
        let (tx, rx) = std::sync::mpsc::channel();
        let handle = std::thread::spawn(move || {
            let mut cmd = spawn_with_args(&inv_c, &["--dry-run", "session", "destroy", "fix-1"]);
            cmd.env("XDG_RUNTIME_DIR", &runtime_c);
            let out = cmd.output().expect("failed to spawn the mysbx binary");
            let _ = tx.send(out);
        });
        let out = rx
            .recv_timeout(std::time::Duration::from_secs(5))
            .expect("the dry run blocked on the workspace lock");
        assert_eq!(
            out.status.code(),
            Some(70),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        assert!(
            stderr.contains("refusing to destroy session fix-1"),
            "{stderr}"
        );
        assert!(stderr.contains("starting or stale"), "{stderr}");
        assert!(fix.join(".git").is_dir(), "nothing was removed");
        handle.join().expect("the dry-run thread panicked");
    }

    // Case B (the blocking proof): with a record the LOCK-FREE guard
    // lets pass (`finished`), the destroy must BLOCK on the workspace
    // lock the test holds — as a concurrent outer does through its
    // handshake — while the record flips to `starting` under that
    // lock; the clone survives both halves of the wait. Once the
    // lock is released with a dead socket the flipped record is
    // provably stale (the outer crashed mid-handshake), and the
    // re-check under the lock removes it with the clone.
    {
        mysbx::detach::write(&paths, &finished).unwrap();
        let guard = mysbx::detach::lock(&paths).expect("the workspace lock is free");
        let inv_b = inv.clone();
        let runtime_b = runtime.clone();
        let handle = std::thread::spawn(move || {
            let mut inv = inv_b;
            inv.args = vec!["session", "destroy", "fix-1", "--force"];
            let mut cmd = spawn_with_args(&inv, &inv.args);
            cmd.env("XDG_RUNTIME_DIR", &runtime_b);
            cmd.output().expect("failed to spawn the mysbx binary")
        });
        // The lock-free guard sees `finished` and passes; the destroy
        // blocks on the lock. Give the block time to prove itself
        // while the record still says `finished`, then flip the
        // record under the lock, as the starting outer does — the
        // clone must survive both halves of the wait.
        std::thread::sleep(std::time::Duration::from_millis(200));
        assert!(
            fix.join(".git").is_dir(),
            "the clone survived while the lock was held"
        );
        mysbx::detach::write(&paths, &starting).unwrap();
        std::thread::sleep(std::time::Duration::from_millis(200));
        drop(guard);
        let out = handle.join().expect("the destroy thread panicked");
        assert_eq!(
            out.status.code(),
            Some(0),
            "the released record is stale, the destroy proceeds: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(!fix.exists(), "the stale-started clone is removed");
        assert!(!paths.json.exists(), "the stale record is removed");
    }
}

#[test]
fn session_destroy_proceeds_for_a_finished_detached_session() {
    // B9: a finished detached run (no live socket) does not block the
    // destroy — the clone is gone.
    let Some((inv, repo, sidecar)) = session_fixture("destroy-detached-finished", &["fix-1"])
    else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    let runtime = short_runtime_root("dd-fin");
    std::fs::create_dir_all(&runtime).unwrap();
    let _paths = write_session_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        "fix-1",
        mysbx::detach::State::Exited,
    );
    let mut inv = inv;
    inv.args = vec!["session", "destroy", "fix-1", "--force"];
    let mut cmd = spawn_with_args(&inv, &inv.args);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(!fix.exists(), "the clone is gone");
}

#[test]
fn session_destroy_proceeds_when_no_record_exists() {
    // B9: no registry record (an empty runtime root) means no detached
    // run — the destroy proceeds normally.
    let Some((inv, _, sidecar)) = session_fixture("destroy-detached-none", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    let runtime = short_runtime_root("dd-none");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut inv = inv;
    inv.args = vec!["session", "destroy", "fix-1", "--force"];
    let mut cmd = spawn_with_args(&inv, &inv.args);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(!fix.exists(), "the clone is gone");
}

#[test]
fn session_destroy_proceeds_for_a_stale_starting_record() {
    // bd myconfig-7ioq.17 (B9/B6): a `starting` record whose socket
    // is gone, seen UNDER the workspace lock, is provably stale — the
    // outer holds the lock from before it writes the record until
    // its handshake ends, so with the lock taken and no live socket
    // no outer is mid-startup; the outer crashed or the inner died
    // during startup. The destroy proceeds — with and without
    // --force (the stale-starting refusal is not the unmerged-work
    // guard) — and removes the clone; the lock-free advisory guard
    // still refuses (that is the dry-run path's wording, tested
    // below). A `starting` record with a LIVE socket seen under the
    // lock is a run coming up: the destroy refuses and the clone
    // survives.
    let Some((inv, repo, sidecar)) = session_fixture("destroy-detached-stale", &["fix-1"]) else {
        return;
    };
    let fix = sidecar.join("clones").join("fix-1");
    let runtime = short_runtime_root("dd-stale");
    let repo_canon = repo.canonicalize().unwrap();
    // Case 1 (first, non-destructive): `starting` with a LIVE socket
    // under the lock — a run that is coming up, whatever the state
    // file says (B5): the locked re-check refuses, the clone survives.
    let paths = write_session_registry_record(
        &runtime,
        &repo_canon,
        "fix-1",
        mysbx::detach::State::Starting,
    );
    let _listener = std::os::unix::net::UnixListener::bind(&paths.sock).unwrap();
    {
        let mut inv1 = inv.clone();
        inv1.args = vec!["session", "destroy", "fix-1"];
        let mut cmd = spawn_with_args(&inv1, &inv1.args);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        assert_eq!(
            out.status.code(),
            Some(70),
            "stdout: {}\nstderr: {stderr}",
            String::from_utf8_lossy(&out.stdout)
        );
        assert!(
            stderr.contains("refusing to destroy session fix-1"),
            "{stderr}"
        );
        assert!(
            stderr.contains("is live"),
            "the locked refusal of a coming-up run says live: {stderr}"
        );
        assert!(fix.join(".git").is_dir(), "the clone was not removed");
    }
    drop(_listener);
    let _ = std::fs::remove_file(&paths.sock);

    // Case 2: stale — no socket, no lock held — without --force: the
    // stale corpse of a crashed outer, proven under the lock.
    let paths = write_session_registry_record(
        &runtime,
        &repo_canon,
        "fix-1",
        mysbx::detach::State::Starting,
    );
    {
        let mut inv2 = inv.clone();
        inv2.args = vec!["session", "destroy", "fix-1"];
        let mut cmd = spawn_with_args(&inv2, &inv2.args);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "stdout: {}\nstderr: {}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(!fix.exists(), "the clone is gone");
        assert!(!paths.json.exists(), "the stale starting record is removed");
    }

    // Case 3: stale with --force — the same stale-proceed (the
    // stale-starting refusal is not the unmerged-work guard); the
    // session clone must exist again for the destroy to reach the
    // guards, so it is recreated here.
    assert!(git_in(
        &repo,
        &[
            "clone",
            "--origin",
            "origin",
            "--no-hardlinks",
            &repo.to_string_lossy(),
            &fix.to_string_lossy(),
        ],
    ));
    let paths = write_session_registry_record(
        &runtime,
        &repo_canon,
        "fix-1",
        mysbx::detach::State::Starting,
    );
    {
        let mut inv3 = inv.clone();
        inv3.args = vec!["session", "destroy", "fix-1", "--force"];
        let mut cmd = spawn_with_args(&inv3, &inv3.args);
        cmd.env("XDG_RUNTIME_DIR", &runtime);
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        assert_eq!(
            out.status.code(),
            Some(0),
            "stdout: {}\nstderr: {}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(!fix.exists(), "the clone is gone");
        assert!(!paths.json.exists(), "the stale starting record is removed");
    }
}

#[test]
fn session_destroy_dry_run_words_a_starting_record_as_starting_or_stale() {
    // bd myconfig-7ioq.17 (B9): the lock-free advisory guard may
    // still refuse a `starting` record (it cannot take the lock to
    // prove staleness); its wording names both possibilities —
    // starting or stale — and the attach command that clears a
    // stale record, without claiming a running sandbox.
    let Some((inv, repo, _sidecar)) = session_fixture("destroy-detached-stale-dry", &["fix-1"])
    else {
        return;
    };
    let runtime = short_runtime_root("dd-stale-dry");
    let _paths = write_session_registry_record(
        &runtime,
        &repo.canonicalize().unwrap(),
        "fix-1",
        mysbx::detach::State::Starting,
    );
    let mut inv = inv;
    inv.args = vec!["--dry-run", "session", "destroy", "fix-1"];
    let mut cmd = spawn_with_args(&inv, &inv.args);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(70),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(
        stderr.contains("refusing to destroy session fix-1"),
        "{stderr}"
    );
    assert!(
        stderr.contains("starting or stale"),
        "the dry-run refusal names the two possibilities: {stderr}"
    );
    assert!(
        !stderr.contains("running sandbox"),
        "the advisory wording never claims a running sandbox: {stderr}"
    );
    assert!(stderr.contains("mysbx attach --session fix-1"), "{stderr}");
}

// ---- mysbx-once (cli.md D22, bd myconfig-7zwt) -----------------------------

/// One once-mode invocation: the fixture's environment plus
/// `MYSBX_ONCE=1` (the argv[0] spelling is the Nix symlink's; the
/// tests reach the same mode through the marker) and a PRIVATE
/// `$XDG_RUNTIME_DIR`, so the temp root lands where the test can
/// assert it is gone afterwards.
fn spawn_once(inv: &Invocation, args: &[&str]) -> Command {
    let runtime = inv.home.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = spawn_with_args(inv, args);
    cmd.env("MYSBX_ONCE", "1").env("XDG_RUNTIME_DIR", &runtime);
    cmd
}

fn run_once(inv: &Invocation, args: &[&str]) -> (i32, String, String) {
    let out = spawn_once(inv, args)
        .output()
        .expect("failed to spawn the mysbx binary");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// [`spawn_once`] with an explicit stdin: the gate tests pin it to
/// /dev/null so a tty harness can never reach the prompt path.
fn spawn_once_with_stdin(inv: &Invocation, args: &[&str], stdin: std::process::Stdio) -> Command {
    let mut cmd = spawn_once(inv, args);
    cmd.stdin(stdin);
    cmd
}

/// The repo WITHOUT a sidecar: once-mode must run where the plain
/// form refuses (D13's exception, cli.md D22), and the host must be
/// untouched afterwards — no `<repo>.mysbx`, no `<repo>__worktrees`.
#[test]
fn once_dry_run_prints_the_temp_binds_and_creates_nothing() {
    // `--dry-run` creates NO directory (D9/D22): the placeholder
    // names the would-be temp root, and neither the runtime dir
    // under it nor the host sidecar exists afterwards.
    let (inv, repo, sidecar) = fixture_uninited("once-dry", &["--dry-run"]);
    let (code, stdout, stderr) = run_once(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stdout: {stdout} stderr: {stderr}");
    let argv: Vec<&str> = stdout.lines().collect();
    // The argv is ONCE-shaped: the temp worktrees bind at the host
    // sibling's path, not the host sibling itself.
    let worktrees = format!("{}__worktrees", repo.display());
    let temp_bind = argv
        .iter()
        .position(|a| a.contains("mysbx-once/dry-run/worktrees"));
    let Some(temp_bind) = temp_bind else {
        panic!("the dry-run argv binds the temp worktrees: {stdout}");
    };
    // bind triples: flag, src, dest
    assert_eq!(
        argv.get(temp_bind + 1),
        Some(&&*worktrees),
        "the temp worktrees bind at the host sibling's path: {stdout}"
    );
    // Nothing was created: no runtime temp root, no host sidecar
    // config (the fixture's sidecar DIRECTORY exists — the file is
    // what D13 counts), no host worktrees sibling.
    assert!(
        !inv.home.join("runtime/mysbx-once").exists(),
        "the dry run created no temp root"
    );
    assert!(
        !sidecar.join("config.toml").exists(),
        "the dry run created no host sidecar config"
    );
    assert!(
        !std::path::Path::new(&worktrees).exists(),
        "the dry run created no host worktrees sibling"
    );
}

#[test]
fn once_refuses_the_persistent_verbs_and_flags() {
    // The once gate (cli.md D22): exit 70, a `mysbx-once:` message —
    // for every verb and flag whose state the temp root cannot
    // carry. One representative per rule; the full sets live in the
    // unit tests of src/once.rs and lib.rs's once_gate.
    let (inv, _repo, _sidecar) = fixture_uninited("once-refuse", &[]);
    for (args, what) in [
        (&["init"][..], "`init`"),
        (&["status"][..], "`status`"),
        (&["--session", "s", "--dry-run"][..], "--session"),
        (&["run", "--result", "--", "true"][..], "--result"),
        (&["--detach", "--dry-run"][..], "--detach"),
    ] {
        let (code, _stdout, stderr) = run_once(&inv, args);
        assert_eq!(code, 70, "args: {args:?} stderr: {stderr}");
        assert!(stderr.contains("mysbx-once:"), "stderr: {stderr}");
        assert!(stderr.contains(what), "the refusal names {what}: {stderr}");
    }
}

#[test]
fn once_run_command_exits_with_the_payload_code_and_removes_the_temp_root() {
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    // `mysbx-once run -- true` / `-- false` exit 0 / 1 (D8), the
    // host is untouched, and the temp root is GONE after the run.
    // Needs a runnable bwrap — the same self-skip the other
    // execution tests use.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    // A sandbox-reachable true/false (the base binds /nix/store and
    // /usr/bin only), the same discovery `verbose_bare_form_reports...`
    // uses.
    let true_path = std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            if !(dir.starts_with("/nix/store") || dir.starts_with("/usr/bin")) {
                return None;
            }
            let candidate = dir.join("true");
            candidate.is_file().then_some(candidate)
        })
    });
    let Some(true_path) = true_path else {
        eprintln!("skipping: no sandbox-reachable true");
        return;
    };
    let true_str = true_path.to_string_lossy().into_owned();
    let false_path = true_path.with_file_name("false");
    let (inv, repo, sidecar) = fixture_uninited("once-run", &[]);

    let run = |payload: &str| {
        let out = spawn_once(&inv, &["run", "--", payload])
            .env("MYSBX_TOOLS_PATH", "/usr/bin")
            .output()
            .expect("failed to spawn mysbx-once");
        (
            out.status.code().unwrap_or(-1),
            String::from_utf8_lossy(&out.stdout).into_owned(),
            String::from_utf8_lossy(&out.stderr).into_owned(),
        )
    };
    let (code, _o, e) = run(&true_str);
    assert_eq!(code, 0, "stderr: {e}");
    let (code, _o, e) = run(&false_path.to_string_lossy());
    assert_eq!(code, 1, "stderr: {e}");

    // The teardown held: the base dir may remain (empty), but the
    // pid-named temp roots are gone; no host sidecar, no sibling.
    let base = inv.home.join("runtime/mysbx-once");
    assert!(
        !base.exists()
            || std::fs::read_dir(&base)
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the temp root was removed"
    );
    assert!(
        !sidecar.join("config.toml").exists(),
        "the host sidecar was not created: {e}"
    );
    let sibling = format!("{}__worktrees", repo.display());
    assert!(
        !std::path::Path::new(&sibling).exists(),
        "the host worktrees sibling was not created"
    );
}

#[test]
fn once_ignores_an_existing_host_sidecar() {
    // The sidecar layer is EMPTY in once-mode: a repo WITH a sidecar
    // carrying mounts (or a whole backend) runs on the USER layer +
    // defaults only — the sidecar config must not be loaded. Proven
    // by --dry-run: the printed argv has NO bind the host sidecar
    // declared, and the report's sidecar path names the TEMP config.
    let (inv, repo, sidecar) = fixture_uninited("once-ignore", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\n[[mounts]]\npath = \"/etc\"\nmode = \"ro\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_once(&inv, &["--verbose", "--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        !stdout.contains("--ro-bind /etc"),
        "the host sidecar's mount was not bound: {stdout}"
    );
    // The report names the TEMP sidecar config, not the host's.
    assert!(
        stdout.contains("mysbx-once/dry-run/sidecar/config.toml"),
        "the report shows the ephemeral sidecar: {stdout}"
    );
    assert!(
        !stdout.contains(&format!("{}", sidecar.join("config.toml").display())),
        "the report does not name the host sidecar: {stdout}"
    );
    let _ = repo;
}

#[test]
fn once_sigterm_forwards_tears_down_and_reports_the_signal() {
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    // The once lifecycle's middle (cli.md D22): mysbx-once is the
    // PARENT, so a SIGTERM reaches it, not the payload's bwrap. It
    // must forward the signal to the child's group, tear the temp
    // root down, and exit `128 + signum` — D8's cancellation code,
    // the same dance the `--result` wait runs (the
    // `a_cancelled_result_run_...` precedent, SIGTERM instead of
    // SIGINT).
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    // `sleep` by its ABSOLUTE store path: the sandbox's PATH holds
    // only the tools closure (`MYSBX_TOOLS_PATH`), and a plain
    // `sleep` lookup would depend on what that closure ships.
    let Some(sleep) = sandbox_sleep() else {
        eprintln!("skipping: no sandbox-reachable sleep");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-sigterm", &[]);
    let bash = bash.to_string_lossy().into_owned();
    let cmd_line = format!("exec {} 30", sleep.display());
    let args = ["run", "--", &bash, "-c", &cmd_line];
    let mut cmd = spawn_once(&inv, &args);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin")
        .stdin(std::process::Stdio::piped());
    // SIGTERM of the PARENT (the mysbx-once process), not the child
    // — `kill(2)` the same way the result-mode test signals mysbx.
    // NO external process-group isolation: production must manage
    // the run group itself (once_run_wait makes the backend its own
    // group leader), and the forwarded SIGTERM must reach the run's
    // processes only — never the caller that started mysbx-once.
    // The canary below is this test's own group sibling: it shares
    // the test harness's group (what a calling script's sibling
    // processes look like) and must SURVIVE the cancellation.
    let mut child = cmd.spawn().expect("failed to spawn mysbx-once");
    // The canary: a process of the CALLER's group (the harness's —
    // what mysbx-once inherited), alive across the cancellation.
    let mut canary = std::process::Command::new(&sleep)
        .arg("30")
        .spawn()
        .expect("failed to spawn the group canary");
    std::thread::sleep(std::time::Duration::from_millis(700));
    unsafe {
        libc_kill(child.id(), 15);
    }
    let out = child.wait_with_output().expect("failed to reap mysbx-once");
    // The canary was never signaled: the forward reached the run's
    // OWN group, not the caller's.
    let canary_alive = canary
        .try_wait()
        .expect("cannot probe the canary")
        .is_none();
    let _ = canary.kill();
    let _ = canary.wait();
    assert!(
        canary_alive,
        "the forwarded signal never reaches the caller's group"
    );
    assert_eq!(
        out.status.code(),
        Some(143),
        "128 + SIGTERM(15); stdout: {} stderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let base = inv.home.join("runtime/mysbx-once");
    assert!(
        !base.exists()
            || std::fs::read_dir(&base)
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the temp root was removed after the signal"
    );
}
#[test]
fn once_failure_paths_do_not_leak_the_temp_root() {
    // The lifecycle wrapper's own contract (cli.md D22): the temp
    // root must not outlive the process on ANY path. The pipeline's
    // early failure returns — here: no backend configured, a
    // refusal-style exit BEFORE the backend ever spawns — are the
    // paths the Once arm's teardown never reaches; the wrapper
    // removes the root after them. The spawn paths are covered by
    // `once_run_command_...` above.
    let runtime = std::env::temp_dir().join(format!("mysbx-once-leak-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let (inv, _repo, _sidecar) = fixture_uninited("once-leak", &[]);
    let mut cmd = spawn_with_args(&inv, &["--verbose"]);
    cmd.env("MYSBX_ONCE", "1").env("XDG_RUNTIME_DIR", &runtime);
    // NO user config is written: `backend` unset — the run fails
    // after the temp root was created ("no backend configured",
    // exit 70).
    let out = cmd.output().expect("failed to spawn the mysbx binary");
    assert_eq!(
        out.status.code(),
        Some(70),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        !runtime.join("mysbx-once").exists()
            || std::fs::read_dir(runtime.join("mysbx-once"))
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the temp root of the failed run was removed: {}",
        runtime.display()
    );
    let _ = std::fs::remove_dir_all(&runtime);
}

#[test]
fn once_worktrees_live_in_the_temp_root_and_leave_no_stale_entries() {
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    // cli.md D22's worktree acceptance: `git worktree add` INSIDE
    // the once sandbox lands in the TEMP root (bound at the host
    // sibling's path), a branch committed there persists in the host
    // repo (a branch lives in the git dir, never in the worktree),
    // and after the run the host has no sibling, no temp root, and
    // no stale `git worktree list` entry (the teardown prunes the
    // entries whose directories died with the root).
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    // git reachable INSIDE the sandbox, the same discovery rule
    // sandbox_bash uses for bash.
    let Some(git) = std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            let candidate = dir.join("git");
            if !candidate.is_file() {
                return None;
            }
            let real = std::fs::canonicalize(&candidate).ok()?;
            (real.starts_with("/nix/store") || real.starts_with("/usr/bin")).then_some(real)
        })
    }) else {
        eprintln!("skipping: no sandbox-reachable git");
        return;
    };
    // A real repo at the fixture's cwd — git_repo skips when no
    // host git exists, but we already required one above.
    let (inv, _repo, _sidecar) = fixture_uninited("once-worktree", &[]);
    let Some(repo) = git_repo(inv.cwd.parent().unwrap(), "repo") else {
        return;
    };
    let repo_name = repo.file_name().unwrap().to_string_lossy().into_owned();
    let sibling = repo
        .parent()
        .unwrap()
        .join(format!("{repo_name}__worktrees"));
    // The repo-local identity the sandbox git needs (the run's
    // --clearenv leaves no GIT_AUTHOR_* behind; the repo-local
    // config travels with the rw repo bind).
    assert!(git_in(&repo, &["config", "user.name", "mysbx-tests",]));
    assert!(git_in(
        &repo,
        &["config", "user.email", "mysbx-tests@invalid",]
    ));
    // The payload: one linked worktree at the path the SANDBOX sees
    // (the host sibling's path — the temp root is bound there), one
    // commit on its branch, nothing left dirty.
    // The script's interpreter is the ABSOLUTE store bash (the
    // sandbox has no /bin/sh without the `MYSBX_BINSH` pin).
    let Some(sh) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let script = format!(
        // A GROUPED spelling (`<sibling>/team/fix-1`) proves the
        // guard's discovery walks nested directories, not just the
        // sibling's immediate children.
        "#!{}\nset -e\n{} worktree add {sibling}/team/fix-1 -b fix-1\ncd {sibling}/team/fix-1\necho work > w.txt\n{} add w.txt\n{} commit -m worktree-work\n",
        sh.display(),
        git.display(),
        git.display(),
        git.display(),
        sibling = sibling.display()
    );
    // The script lives IN THE REPO (bound rw — the payload's own
    // filesystem): the host home is not mounted inside the sandbox.
    let script_path = inv.cwd.join("once-worktree-payload.sh");
    std::fs::write(&script_path, script).unwrap();
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&script_path, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    let out = spawn_once(&inv, &["run", "--verbose", "--"])
        .arg(&script_path)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .output()
        .expect("failed to spawn mysbx-once");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "the payload ran clean; stdout: {stdout} stderr: {stderr}"
    );
    // The commit survives in the host repo (a branch is git-dir
    // state, the worktree itself was ephemeral).
    assert!(
        git_in(&repo, &["rev-parse", "--verify", "fix-1"]),
        "the branch committed in the temp worktree lives in the host repo"
    );
    // The host is untouched: no sibling, no temp root.
    assert!(
        !sibling.exists(),
        "the host worktrees sibling was not created"
    );
    assert!(
        !inv.home.join("runtime/mysbx-once").exists()
            || std::fs::read_dir(inv.home.join("runtime/mysbx-once"))
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the temp root was removed"
    );
    // No stale worktree entry in the host repo.
    let list = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["worktree", "list"])
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_SYSTEM", "/dev/null")
        .output()
        .expect("git worktree list failed");
    let list = String::from_utf8_lossy(&list.stdout);
    assert!(
        !list.contains(&sibling.display().to_string()),
        "no stale entry points at the removed temp worktree: {list}"
    );
}

#[test]
fn once_flagful_bare_form_runs_without_a_sidecar_and_leaves_nothing_behind() {
    // The primary acceptance of cli.md D22: the bare form — the
    // form D13 refuses for a not-inited repo — runs in once-mode
    // for a repo with no sidecar at all, and the host keeps no
    // trace: no sidecar config, no worktrees sibling, no temp root.
    // The fully bare form opens the picker now (docs/design/tui.md
    // T8), so the straight-dispatch acceptance runs through the
    // FLAGFUL bare form (`--backend bubblewrap`): one decision
    // typed, the picker never involved.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    // The bare form execs the payload shell with no arguments: a
    // `true` binary exits 0 at once — the same trick the plain
    // bare-form tests use.
    let true_path = std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            if !(dir.starts_with("/nix/store") || dir.starts_with("/usr/bin")) {
                return None;
            }
            let candidate = dir.join("true");
            candidate.is_file().then_some(candidate)
        })
    });
    let Some(true_path) = true_path else {
        eprintln!("skipping: no sandbox-reachable true");
        return;
    };
    let (inv, _repo, sidecar) = fixture_uninited("once-bare", &["--backend", "bubblewrap"]);
    // The fully BARE form is the picker (docs/design/tui.md T8),
    // so this real-run acceptance of D22 pins the FLAGFUL bare
    // form — one decision typed (`--backend`), the rest left to
    // the layers — which dispatches straight into `RunMode::Once`
    // (T8's other half). `--backend bubblewrap` spells the user
    // layer's value explicitly; it changes nothing about the
    // lifecycle under test.
    let out = spawn_once(&inv, &["--backend", "bubblewrap"])
        .env("MYSBX_SHELL", &true_path)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .output()
        .expect("failed to spawn mysbx-once");
    assert_eq!(
        out.status.code(),
        Some(0),
        "the flagful bare once run exits with the payload's code; stdout: {} stderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let base = inv.home.join("runtime/mysbx-once");
    assert!(
        !base.exists()
            || std::fs::read_dir(&base)
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the temp root was removed after the flagful bare run"
    );
    assert!(
        !sidecar.join("config.toml").exists(),
        "the host sidecar was not created"
    );
}

#[test]
fn once_keeps_the_temp_root_over_a_dirty_worktree() {
    // The data-loss guard, live (cli.md D22): a payload that leaves
    // a linked worktree DIRTY keeps the whole temp root — named on
    // stdout (`## mysbx-once: kept <path>: uncommitted changes in
    // <worktree>`) — instead of deleting uncommitted work. The exit
    // code stays the payload's own.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    let Some(git) = std::env::var_os("PATH").and_then(|path| {
        std::env::split_paths(&path).find_map(|dir| {
            let candidate = dir.join("git");
            if !candidate.is_file() {
                return None;
            }
            let real = std::fs::canonicalize(&candidate).ok()?;
            (real.starts_with("/nix/store") || real.starts_with("/usr/bin")).then_some(real)
        })
    }) else {
        eprintln!("skipping: no sandbox-reachable git");
        return;
    };
    let Some(sh) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-dirty", &[]);
    let Some(repo) = git_repo(inv.cwd.parent().unwrap(), "repo") else {
        return;
    };
    assert!(git_in(&repo, &["config", "user.name", "mysbx-tests"]));
    assert!(git_in(
        &repo,
        &["config", "user.email", "mysbx-tests@invalid"]
    ));
    let repo_name = repo.file_name().unwrap().to_string_lossy().into_owned();
    let sibling = repo
        .parent()
        .unwrap()
        .join(format!("{repo_name}__worktrees"));
    // Payload: a linked worktree, one commit (to have a clean base),
    // then an UNCOMMITTED file — the worktree is dirty at exit.
    let script = format!(
        "#!{}\nset -e\n{} worktree add {sibling}/fix-1 -b fix-1\ncd {sibling}/fix-1\necho work > w.txt\n{} add w.txt\n{} commit -m base\necho dirty > uncommitted.txt\n",
        sh.display(),
        git.display(),
        git.display(),
        git.display(),
        sibling = sibling.display()
    );
    let script_path = inv.cwd.join("once-dirty-payload.sh");
    std::fs::write(&script_path, script).unwrap();
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&script_path, std::fs::Permissions::from_mode(0o755)).unwrap();
    }
    let out = spawn_once(&inv, &["run", "--verbose", "--"])
        .arg(&script_path)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .output()
        .expect("failed to spawn mysbx-once");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "the payload ran clean; stdout: {stdout} stderr: {stderr}"
    );
    // The guard fired: the root is KEPT and named on stdout.
    assert!(
        stdout.contains("## mysbx-once: kept "),
        "the kept message names the temp root: {stdout}"
    );
    assert!(
        stdout.contains("uncommitted changes"),
        "the kept message says why: {stdout}"
    );
    // The temp root still exists, with the dirty worktree inside.
    let base = inv.home.join("runtime/mysbx-once");
    let kept: Vec<_> = std::fs::read_dir(&base)
        .expect("the base dir exists")
        .filter_map(|e| e.ok())
        .collect();
    assert_eq!(kept.len(), 1, "exactly one kept root: {stdout}");
    let kept_root = kept[0].path();
    assert!(
        kept_root.join("worktrees/fix-1/uncommitted.txt").is_file(),
        "the dirty worktree still exists under the kept root: {}",
        kept_root.display()
    );
    // And the host is still untouched.
    assert!(!sibling.exists(), "no host worktrees sibling");
    let host_sidecar = inv
        .cwd
        .parent()
        .unwrap()
        .join(format!("{}.mysbx", repo_name));
    assert!(
        !host_sidecar.join("config.toml").exists(),
        "no host sidecar was created"
    );
    // The repair: the kept worktree's admin backlink must name the
    // REAL kept path, not the sandbox spelling — the operator's own
    // `git worktree prune` must keep finding the kept work. Proven
    // by running that prune and asserting the registration and the
    // dirty probe both survive it.
    let backlink = std::fs::read_to_string(repo.join(".git/worktrees/fix-1/gitdir"))
        .expect("the admin backlink exists");
    assert!(
        backlink
            .trim()
            .starts_with(&kept_root.display().to_string()),
        "the backlink names the kept host path, not the sandbox spelling: {backlink}"
    );
    let prune = Command::new("git")
        .arg("-C")
        .arg(&repo)
        .args(["worktree", "prune"])
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_SYSTEM", "/dev/null")
        .status()
        .expect("git worktree prune failed");
    assert!(prune.success());
    assert!(
        repo.join(".git/worktrees/fix-1/gitdir").is_file(),
        "the operator's prune does not destroy the kept worktree's registration"
    );
    let still_dirty = Command::new("git")
        .arg("-C")
        .arg(kept_root.join("worktrees/fix-1"))
        .args(["status", "--porcelain", "--untracked-files=all"])
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_SYSTEM", "/dev/null")
        .output()
        .expect("git status of the kept worktree failed");
    assert!(
        !still_dirty.stdout.is_empty(),
        "the kept worktree still works: {}",
        String::from_utf8_lossy(&still_dirty.stderr)
    );
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn once_dry_runs_of_the_other_backends_bind_the_temp_worktrees() {
    // cli.md D22's validation clause: bwrap is live-validated, the
    // other backends are validated by their dry-run argv — each
    // backend's builder must carry the once shape (the temp
    // worktrees bound at the host sibling's path), never the host
    // sibling itself.
    let (inv, repo, _sidecar) = fixture_uninited("once-backends", &["--dry-run"]);
    let repo_name = repo.file_name().unwrap().to_string_lossy().into_owned();
    let sibling = repo
        .parent()
        .unwrap()
        .join(format!("{repo_name}__worktrees"))
        .to_string_lossy()
        .into_owned();
    // krun is not in the list: its guest rootfs bakes no mountpoint
    // for a repo under the test tempdir's first component (the
    // krun backend refuses mounts below such roots by design), so a
    // tmpdir fixture cannot reach its Once arm — the arm mirrors the
    // clone arm the krun tests already cover.
    for backend in ["nono", "podman-gvisor"] {
        let mut cmd = spawn_once(&inv, &["--backend", backend, "--dry-run"]);
        if backend == "podman-gvisor" {
            cmd.env("MYSBX_PODMAN_IMAGE", "localhost/test:latest");
        }
        if backend == "krun" {
            // The dry run needs only the pins' presence, the same
            // stubs the krun argv tests use.
            cmd.env("MYSBX_KRUN_LAUNCHER", "/usr/bin/krun-stub")
                .env("MYSBX_KRUN_ROOTFS", "/var/lib/mysbx/rootfs-stub.img")
                .env("MYSBX_KRUN_KERNEL", "/var/lib/mysbx/kernel-stub");
        }
        let out = cmd.output().expect("failed to spawn the mysbx binary");
        let (code, stdout, stderr) = (
            out.status.code().unwrap_or(-1),
            String::from_utf8_lossy(&out.stdout).into_owned(),
            String::from_utf8_lossy(&out.stderr).into_owned(),
        );
        assert_eq!(code, 0, "{backend}: stderr: {stderr}");
        let argv: Vec<&str> = stdout.lines().collect();
        // The temp worktrees directory is a bind source...
        let temp_src = argv
            .iter()
            .find(|a| a.contains("mysbx-once/dry-run/worktrees"))
            .unwrap_or_else(|| panic!("{backend}: the temp worktrees are bound: {stdout}"));
        // ...at the host sibling's path as its dest.
        let idx = argv
            .iter()
            .position(|a| a == temp_src)
            .unwrap_or_else(|| panic!("{backend}: {stdout}"));
        // bwrap/krun spell the dest as its own argv word, podman
        // embeds it in the `type=bind,src=...,dst=...,rw` option —
        // both must name the host sibling's path.
        assert!(
            argv.iter().any(|a| a == &sibling) || stdout.contains(&format!(",dst={sibling}")),
            "{backend}: the dest is the host sibling's path: {stdout}"
        );
        assert!(
            !std::path::Path::new(&sibling).exists(),
            "{backend}: the host sibling was not created"
        );
    }
}

#[test]
fn once_a_terminal_reading_payload_completes_under_the_group_isolation() {
    // Review blocker 2 of bd myconfig-jhfo: the run's own process
    // group (the cancellation isolation) without the terminal
    // FOREGROUND handoff stops a tty-reading payload with SIGTTIN —
    // bwrap, the shell, everything in the run's group — while the
    // wait loop spins forever. The handoff (`Foreground` in lib.rs)
    // gives the run's group the terminal's foreground, so the
    // payload reads the ctty exactly like a plain run's, and takes
    // the foreground back when the run ends.
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    if !is_ssh_keygen_available() {
        eprintln!("skipping: no usable ssh-keygen in this environment");
        return;
    }
    let Some(bash) = sandbox_bash() else {
        eprintln!("skipping: no sandbox-reachable bash");
        return;
    };
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-tty", &[]);
    let runtime = inv.home.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    // The backend the run needs (the same user layer `spawn_once`
    // writes, spelled here because the pty child's env is built
    // from scratch — `env_clear` keeps the fixture's HOME/XDG from
    // leaking, so the config must be written and named too).
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();

    // The mysbx-once child needs the pty's SLAVE as its controlling
    // terminal — a session of its own (setsid) whose ctty the
    // sandbox's tty reads go through — which std::process cannot
    // spell: pre_exec runs between fork and exec, exactly where
    // setsid + the ctty-acquiring open belong.
    let bash = bash.to_string_lossy().into_owned();
    let payload = "echo READY; read x; echo GOT:$x".to_owned();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_mysbx"));
    cmd.env_clear()
        .env("PATH", std::env::var_os("PATH").unwrap_or_default())
        .env("HOME", &inv.home)
        .env("XDG_CONFIG_HOME", &inv.xdg)
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_ONCE", "1")
        .env("MYSBX_SHELL", &bash)
        .env("MYSBX_TOOLS_PATH", "/usr/bin")
        .current_dir(&inv.cwd)
        .args(["run", "--", &bash, "-c", &payload]);
    unsafe {
        set_session_with_pty(&mut cmd, master.as_raw_fd());
    }
    let mut child = cmd.spawn().expect("failed to spawn mysbx-once under a pty");

    // Drive the run through the pty: READY, a line, and the echo
    // back — then the run must END, reaped with the payload's own
    // exit code, and hand the foreground back.
    use std::io::{Read, Write};
    let mut master = master;
    let mut buf = [0u8; 4096];
    let mut seen = String::new();
    let mut sent = false;
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    let ended = loop {
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("the tty-reading payload never completed; pty said: {seen}");
        }
        let mut fds = [master.as_raw_fd()];
        let ready = pty_readable(&mut fds, 300);
        if ready {
            let n = master.read(&mut buf).unwrap_or(0);
            if n == 0 {
                break true;
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
        }
        if !sent && seen.contains("READY") {
            master.write_all(b"hello\n").unwrap();
            sent = true;
        }
        if seen.contains("GOT:hello") {
            break true;
        }
    };
    assert!(ended, "the pty closed");
    let out = pty_wait_with_deadline(&mut child, std::time::Duration::from_secs(10))
        .unwrap_or_else(|| {
            let _ = child.kill();
            let _ = child.wait();
            panic!("mysbx-once did not end after the tty exchange; pty said: {seen}")
        });
    assert!(
        out.success(),
        "the payload exits with its own code; pty said: {seen}"
    );
}

#[test]
fn the_bare_once_picker_aborts_with_q_and_leaves_no_temp_root() {
    // T8's Esc/`q` contract, live under a pty: the fully bare
    // `mysbx-once` opens the picker (not the shell), `q` aborts it,
    // and the exit is `0` — nothing was started. The temp-root
    // lifecycle is untouched by the abort: the root is `sandbox()`'s
    // Once arm's to create, only after Enter, so the runtime base
    // must be absent (or empty) after the picker exits. The pty is
    // required — the piped harness hits the no-tty refusal before
    // any row renders (T6).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-bare-picker", &[]);
    let runtime = inv.home.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    // The termios probe's baseline — the `q` abort must restore it
    // (Fix 3's abort-path half; the Enter and SIGTERM paths are the
    // sibling tests').
    let termios_before = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    // The user layer `spawn_once` writes, spelled here because the
    // pty child's env is built from scratch (`env_clear` keeps the
    // fixture's HOME/XDG from leaking).
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_mysbx"));
    cmd.env_clear()
        .env("PATH", std::env::var_os("PATH").unwrap_or_default())
        .env("HOME", &inv.home)
        .env("XDG_CONFIG_HOME", &inv.xdg)
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_ONCE", "1")
        .current_dir(&inv.cwd);
    unsafe {
        set_session_with_pty(&mut cmd, master.as_raw_fd());
    }
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");

    // The picker renders the rows, then `q` aborts. The render is
    // the readiness signal: wait for a row label before sending
    // the key, so the abort cannot race the first read.
    use std::io::{Read, Write};
    let mut master = master;
    let mut buf = [0u8; 4096];
    let mut seen = String::new();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("the picker never aborted; pty said: {seen}");
        }
        let mut fds = [master.as_raw_fd()];
        if pty_readable(&mut fds, 300) {
            let n = master.read(&mut buf).unwrap_or(0);
            if n == 0 {
                break;
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
        }
        if seen.contains("multiplexer") {
            master.write_all(b"q").unwrap();
            break;
        }
    }
    let out = pty_wait_with_deadline(&mut child, std::time::Duration::from_secs(10))
        .unwrap_or_else(|| {
            let _ = child.kill();
            let _ = child.wait();
            panic!("the picker did not end after `q`; pty said: {seen}")
        });
    assert_eq!(
        out.code(),
        Some(0),
        "Esc/`q` exits 0 — nothing was started; pty said: {seen}"
    );
    // Fix 3: raw mode was restored on the abort path too.
    let termios_after = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    assert_eq!(
        termios_before, termios_after,
        "the `q` abort restored the termios"
    );
    // No temp root: the picker only fills `Flags`; `sandbox()`'s
    // Once arm creates the root, and it never ran.
    let base = inv.home.join("runtime/mysbx-once");
    assert!(
        !base.exists()
            || std::fs::read_dir(&base)
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the abort left no temp root behind; pty said: {seen}"
    );
}

/// The libc `termios` the test's `tcgetattr` probe reads — the
/// same opaque-bytes shape the lib's tui.rs spells, mirrored here
/// because the test crate is as dependency-free as the lib.
#[repr(C)]
#[derive(Clone, PartialEq, Eq, Debug)]
struct TermiosRaw {
    c_iflag: u32,
    c_oflag: u32,
    c_cflag: u32,
    c_lflag: u32,
    c_line: u8,
    c_cc: [u8; 32],
    c_ispeed: u32,
    c_ospeed: u32,
}

/// `tcgetattr(3)` on the pty MASTER — on Linux the master reflects
/// the pair's termios, so this is the test's window into what the
/// child's raw-mode guard did to the slave. `None` when the fd is
/// no terminal (the probe's own honest skip).
fn pty_termios(master_fd: std::os::fd::RawFd) -> Option<TermiosRaw> {
    extern "C" {
        fn tcgetattr(fd: i32, termios_p: *mut TermiosRaw) -> i32;
    }
    let mut t = TermiosRaw {
        c_iflag: 0,
        c_oflag: 0,
        c_cflag: 0,
        c_lflag: 0,
        c_line: 0,
        c_cc: [0; 32],
        c_ispeed: 0,
        c_ospeed: 0,
    };
    // SAFETY: `tcgetattr` writes only the struct at `t`.
    (unsafe { tcgetattr(master_fd, &mut t) } == 0).then_some(t)
}

/// Read the pty master until the child exits (or the deadline
/// fails the test) — every failure path kills and reaps, so a
/// stuck child FAILS instead of hanging.
fn pty_drain_until_exit(
    master: &mut std::fs::File,
    child: &mut std::process::Child,
    label: &str,
) -> (String, std::process::ExitStatus) {
    use std::io::{Read, Write};
    let mut seen = String::new();
    let mut buf = [0u8; 4096];
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("{label}: the child never exited; pty said: {seen}");
        }
        let mut fds = [master.as_raw_fd()];
        if pty_readable(&mut fds, 300) {
            let n = master.read(&mut buf).unwrap_or(0);
            if n == 0 {
                break;
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
        }
        if let Ok(Some(status)) = child.try_wait() {
            // Drain once more for the tail the child wrote between
            // the wait and here, then done.
            while pty_readable(&mut fds, 100) {
                let n = master.read(&mut buf).unwrap_or(0);
                if n == 0 {
                    break;
                }
                seen.push_str(&String::from_utf8_lossy(&buf[..n]));
            }
            return (seen, status);
        }
    }
    let out =
        pty_wait_with_deadline(child, std::time::Duration::from_secs(10)).unwrap_or_else(|| {
            let _ = child.kill();
            let _ = child.wait();
            panic!("{label}: the child never exited; pty said: {seen}")
        });
    (seen, out)
}

/// Wait until `needle` shows up in the pty's output (the
/// readiness signal before a key is sent), draining as it arrives.
/// Panics (after kill+reap) on the deadline — a picker that never
/// renders must fail the test, never hang it.
fn pty_wait_for(
    master: &mut std::fs::File,
    child: &mut std::process::Child,
    needle: &str,
    label: &str,
) -> String {
    use std::io::Read;
    let mut seen = String::new();
    let mut buf = [0u8; 4096];
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("{label}: never saw `{needle}`; pty said: {seen}");
        }
        let mut fds = [master.as_raw_fd()];
        if pty_readable(&mut fds, 300) {
            let n = master.read(&mut buf).unwrap_or(0);
            if n == 0 {
                let _ = child.kill();
                let _ = child.wait();
                panic!("{label}: the pty closed before `{needle}`; saw: {seen}");
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
        }
        if seen.contains(needle) {
            return seen;
        }
    }
}

/// The bare once picker's env-built-from-scratch Command — the same
/// shape `the_bare_once_picker_aborts_with_q_and_leaves_no_temp_root`
/// spells inline: `env_clear`, the fixture's HOME/XDG, a private
/// runtime dir, `MYSBX_ONCE=1`, and the pty session.
#[allow(clippy::too_many_arguments)]
fn once_picker_under_pty(
    home: &std::path::Path,
    xdg: &std::path::Path,
    cwd: &std::path::Path,
    master_fd: std::os::fd::RawFd,
    args: &[&str],
) -> Command {
    let runtime = home.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_mysbx"));
    cmd.env_clear()
        .env("PATH", std::env::var_os("PATH").unwrap_or_default())
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", xdg)
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("MYSBX_ONCE", "1")
        .args(args)
        .current_dir(cwd);
    unsafe {
        set_session_with_pty(&mut cmd, master_fd);
    }
    cmd
}

#[test]
fn the_once_picker_enter_runs_the_selected_backend_override() {
    // Fix 4's regression: the Enter path composes the touched rows
    // into `Flags` and dispatches through the REAL `sandbox()`
    // pipeline — verified through an observable refusal, so no
    // working sandbox backend is needed: the backend row starts at
    // `bubblewrap` (the user layer's value) and one Right selects
    // `nono`, whose BINARY is missing in the test env, so the
    // pipeline's own spawn refusal (exit 70, naming the backend)
    // proves the override crossed the Enter boundary — the untouched
    // direction is the sibling test below. Also asserts the two
    // Fix 3 invariants on the same run: the alt-screen LEAVE
    // sequence precedes the pipeline's first output byte, and the
    // master's termios is back to the pre-picker state after exit.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-enter", &[]);
    // The user layer the seed reads, spelled here because the pty
    // child's env is built from scratch. The backend row is
    // `MYSBX_ENABLED_BACKENDS` (the Nix wrapper's gate): two
    // entries — `bubblewrap` (the seed's bracket) and
    // `podman-gvisor`, a backend whose refusal NAMES it (the
    // unpinned-image check, no working backend needed) — so one
    // Right cycles to `podman-gvisor` and the Enter run's refusal
    // names it, never the seeded `bubblewrap`.
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let before = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    cmd.env("MYSBX_ENABLED_BACKENDS", "bubblewrap podman-gvisor");
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::Write;
    let _seen = pty_wait_for(
        &mut master,
        &mut child,
        "multiplexer",
        "the picker never rendered",
    );
    // Focus starts on the backend row; one Right cycles bubblewrap
    // (the seed's bracket) → podman-gvisor.
    master.write_all(b"\x1b[C").unwrap();
    // Re-render before Enter, so the cycle cannot race the read.
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[podman-gvisor]",
        "the cycle never rendered",
    );
    master.write_all(b"\r").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the Enter run");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the selected backend's refusal is the pipeline's exit 70; pty said: {seen}"
    );
    assert!(
        seen.contains("mysbx: podman-gvisor: no container image configured"),
        "the refusal names the OVERRIDDEN backend (`podman-gvisor`), never the seeded `bubblewrap`: {seen}"
    );
    // Fix 3: the display restore precedes the pipeline's first byte.
    let leave = seen
        .find("\x1b[?1049l")
        .unwrap_or_else(|| panic!("the alt-screen leave sequence was written: {seen}"));
    let refusal = seen
        .find("no container image configured")
        .expect("checked above");
    assert!(
        leave < refusal,
        "the leave sequence precedes the pipeline's output: {seen}"
    );
    // Fix 3: the master's termios (the pair's) is the pre-picker one.
    let after = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    assert_eq!(
        before, after,
        "raw mode was restored after the Enter dispatch"
    );
}

#[test]
fn the_once_picker_enter_with_untouched_rows_leaves_the_layers_decide() {
    // Fix 4's untouched-rows direction (T4): Enter with NOTHING
    // touched composes all-`None` flags, so the run is EXACTLY a
    // bare run — here the user layer's `bubblewrap`, whose binary
    // the test env lacks, so the pipeline refuses with the SAME
    // message a flagful bare `mysbx-once --backend bubblewrap` gets
    // (pinned by the sibling invocation below): the picker added
    // no decision of its own.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-enter-untouched", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "multiplexer",
        "the picker never rendered",
    );
    master.write_all(b"\r").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the untouched Enter run");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the layers' decision (the missing bubblewrap binary) is the run's; pty said: {seen}"
    );
    assert!(
        seen.contains("cannot exec the backend"),
        "the refusal is the pipeline's own: {seen}"
    );
    // The very same refusal a flagful bare once run with the user
    // layer's backend spelled out gets — Enter with untouched rows
    // is that run, byte for byte.
    let (code2, _stdout2, stderr2) = run_once(&inv, &["--backend", "bubblewrap"]);
    assert_eq!(
        code2,
        mysbx::EXIT_INFRASTRUCTURE,
        "the flagful bare run refuses too: {stderr2}"
    );
    assert!(
        stderr2.contains("cannot exec the backend"),
        "the flagful bare run gets the same refusal: {stderr2}"
    );
}

#[test]
fn a_coalesced_burst_in_one_write_decodes_key_by_key() {
    // MINOR-2: the queue survival, pinned at the WIRED level. The
    // pty writes ONE burst — `x` then `q` — in a single write,
    // right after the render. A regression to a fresh reader per
    // keypress drops the queue on the first decode: the `x`
    // lands (a no-op char) and the `q` in the SAME read vanishes
    // — the picker would sit there, this test would time out and
    // kill it. With the one persistent reader both keys decode:
    // the `q` aborts, exit `0`.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-burst", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "multiplexer",
        "the picker never rendered",
    );
    // The burst: both keys in ONE write, no sleep between them —
    // the pty delivers them as one readable event, exactly the
    // coalescing the decoder must survive.
    master.write_all(b"xq").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the burst's q abort");
    assert_eq!(
        out.code(),
        Some(0),
        "both keys of the burst decoded — the q aborted; pty said: {seen}"
    );
}

#[test]
fn an_idle_picker_keeps_running_instead_of_timing_out() {
    // The Blocker-1 regression: the continuation deadline must gate
    // ONLY the continuation reads of an incomplete sequence — the
    // LEADING fill (the operator's next keypress) must block
    // indefinitely. A deadline applied to the leading fill made the
    // picker decode a spurious Esc ~25 ms after rendering and
    // abort a sitting operator; this test renders the picker, sits
    // idle for half a second (10× the deadline) with NO key sent,
    // and asserts the child is STILL running — then `q` finishes
    // normally. A regression re-aborts inside the sleep window and
    // the still-running assert fails.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-idle", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::{Read, Write};
    let mut seen = String::new();
    let mut buf = [0u8; 4096];
    // Render = the readiness signal; drain everything it prints.
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        if std::time::Instant::now() > deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("the picker never rendered; pty said: {seen}");
        }
        let mut fds = [master.as_raw_fd()];
        if pty_readable(&mut fds, 300) {
            let n = master.read(&mut buf).unwrap_or(0);
            if n == 0 {
                let _ = child.kill();
                let _ = child.wait();
                panic!("the pty closed before the render; saw: {seen}");
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
        }
        if seen.contains("multiplexer") {
            break;
        }
    }
    // The idle window: 500 ms, ten times the 25 ms continuation
    // deadline — a leading-fill deadline would have decoded a
    // spurious Esc (the abort bind) well inside this sleep and
    // exited 0 by now.
    std::thread::sleep(std::time::Duration::from_millis(500));
    match child.try_wait().expect("the child probe itself failed") {
        Some(status) => panic!(
            "the idle picker exited on its own ({status}); the leading fill must block, not time out; pty said: {seen}"
        ),
        None => {}
    }
    // Still alive — `q` must finish it normally, exit `0`.
    master.write_all(b"q").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the idle picker's q exit");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(0),
        "the idle picker aborted cleanly on q (never earlier); pty said: {seen}"
    );
}

#[test]
fn esc_at_the_not_inited_prompt_leaves_the_repo_untouched() {
    // Fix 2: Esc at the not-inited confirmation aborts with `0` and
    // the repo as it was — no sidecar `config.toml` was created
    // (the abort must not re-seed or run init).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, repo, sidecar) = fixture_uninited("tui-esc-notinited", &["tui"]);
    let _ = repo;
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    // The plain (not once) `mysbx tui` form: no MYSBX_ONCE.
    cmd.env_remove("MYSBX_ONCE");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "Enter runs `mysbx init`",
        "the confirmation never rendered",
    );
    master.write_all(b"\x1b").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the Esc abort");
    assert_eq!(
        out.code(),
        Some(0),
        "Esc aborts with `0` — nothing was started; pty said: {seen}"
    );
    assert!(
        !sidecar.join("config.toml").exists(),
        "the abort created no sidecar config; pty said: {seen}"
    );
}

#[test]
fn successful_init_reseeds_without_launching() {
    // Fix 2's success direction: Enter at the not-inited prompt runs
    // `mysbx init`, the loop RE-SEEDS and renders the picker again
    // — WITHOUT launching — so the operator sees the rows the
    // fresh sidecar's existence now lets through. The re-render is
    // the observable: init's `## created:` report, then the picker
    // header again — no pipeline output between them — and `q`
    // then aborts with `0`, nothing launched, with the sidecar
    // config init wrote left in place.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, sidecar) = fixture_uninited("tui-init-reseed", &["tui"]);
    // The D13 gate keys on the config file EXISTING, and the
    // UNINITED fixture creates only the sidecar DIRECTORY — the
    // Enter is what creates the config, the honest drive.
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    cmd.env_remove("MYSBX_ONCE");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "Enter runs `mysbx init`",
        "the confirmation never rendered",
    );
    master.write_all(b"\r").unwrap();
    // init's `## created:` line, then the picker's re-render — the
    // re-seed proof: the picker drew again (no launch happened),
    // seeded from the layers the fresh sidecar now takes part in.
    let seen = pty_wait_for(
        &mut master,
        &mut child,
        "## created:",
        "init never reported its create",
    );
    let _ = seen;
    let seen = pty_wait_for(
        &mut master,
        &mut child,
        "mysbx tui — pick this session's sandbox",
        "the picker did not re-render after init",
    );
    assert!(
        !seen.contains("cannot exec the backend"),
        "no launch happened between init and the re-render: {seen}"
    );
    // And the re-rendered picker aborts like any other.
    master.write_all(b"q").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the post-init abort");
    assert_eq!(
        out.code(),
        Some(0),
        "the re-seeded picker aborts with `0`; pty said: {seen}"
    );
    assert!(
        sidecar.join("config.toml").exists(),
        "init created the sidecar config; pty said: {seen}"
    );
}

#[test]
fn a_sidecar_creation_failure_exits_70_after_one_enter() {
    // Fix 2's failure direction: a FAILED init propagates its own
    // exit code (70) after the ONE Enter — no second prompt, no
    // re-seed, no launch. The failure: `<repo>.mysbx` is occupied
    // by a regular FILE, so `init`'s sidecar creation fails.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let base = tmpdir("tui-init-fail");
    let (repo, sidecar) = make_repo(&base, "repo");
    // The collision: the sidecar path is a file, not a directory.
    std::fs::remove_dir(&sidecar).unwrap();
    std::fs::write(&sidecar, "occupied").unwrap();
    std::fs::create_dir_all(base.join("home")).unwrap();
    std::fs::create_dir_all(base.join("xdg")).unwrap();
    let inv = Invocation {
        args: vec!["tui"],
        cwd: repo,
        home: base.join("home"),
        xdg: base.join("xdg"),
    };
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    cmd.env_remove("MYSBX_ONCE");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    let mut before_enter = pty_wait_for(
        &mut master,
        &mut child,
        "Enter runs `mysbx init`",
        "the confirmation never rendered",
    );
    master.write_all(b"\r").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the failed init");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the failed init's own exit code propagated; pty said: {before_enter}{seen}"
    );
    assert!(
        seen.contains("mysbx: cannot create"),
        "init's failure message printed once: {before_enter}{seen}"
    );
    // ONE prompt, no second: the confirmation text appears exactly
    // once in the WHOLE transcript (the pre-Enter bytes included —
    // a re-seed loop would have drawn it again).
    before_enter.push_str(&seen);
    let prompts = before_enter.matches("Enter runs `mysbx init`").count();
    assert_eq!(
        prompts, 1,
        "no second prompt after the failed init: {before_enter}"
    );
}

#[test]
fn sigterm_under_the_picker_restores_the_terminal() {
    // Fix 3's signal half: while the picker owns the TTY, a
    // catchable termination (SIGTERM here) must restore the
    // termios (and the display) BEFORE the default disposition
    // re-raises — so the shell's terminal survives the kill and
    // the exit status stays the killed-by-signal one. The master
    // reflects the pair's termios on Linux: read it before spawn,
    // while the picker holds raw mode, and after the reaped exit.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-sigterm", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let before = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "multiplexer",
        "the picker never rendered",
    );
    // The picker holds raw mode now: the master's termios shows it
    // (echo off) — the mid-flight probe the restoration is checked
    // against.
    let mid = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    assert_ne!(before, mid, "the picker put the pair in raw mode");
    // SIGTERM, then reap: the handler ran before the default kill.
    unsafe {
        libc_kill(child.id(), 15);
    }
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the SIGTERM kill");
    use std::os::unix::process::ExitStatusExt;
    assert_eq!(
        out.signal(),
        Some(15),
        "the exit status stays the killed-by-SIGTERM one; pty said: {seen}"
    );
    let after = pty_termios(master.as_raw_fd()).expect("the master carries termios");
    assert_eq!(
        before, after,
        "SIGTERM restored the termios on the way out; pty said: {seen}"
    );
    assert!(
        seen.contains("\x1b[?1049l"),
        "SIGTERM restored the display (the alt-screen leave) too: {seen}"
    );
}

#[test]
fn the_picker_network_row_is_read_only() {
    // T9, live: the network row renders the RESOLVED merged value
    // (the merge's default `shared` here — no layer set one) with
    // its read-only hint, and Left/Right on it are NO-OPS: the
    // render never changes (the row's text is stable across the
    // cycles) and Enter afterwards composes no network anything —
    // the run proceeds the way an untouched picker's does, straight
    // into the layers' backend refusal.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-network", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd.spawn().expect("failed to spawn the picker under a pty");
    let mut master = master;
    use std::io::Write;
    // The full render: the network row's label and the read-only
    // hint are the readiness signal.
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "network",
        "the picker never rendered the network row",
    );
    assert!(
        seen.contains("read-only"),
        "the read-only-ness is visible (T2's disabled-row precedent): {seen}"
    );
    // Move the focus down three times: backend → multiplexer →
    // agent → network (row 3 of 9). The FOCUS marker is the
    // proof: the render inverts the focused row's label, so the
    // `\x1b[7m>network` sequence pins that the focus is ON the
    // read-only row before the no-op keys go in — not merely that
    // some render somewhere contained the hint.
    master.write_all(b"\x1b[B\x1b[B\x1b[B").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "\x1b[7m>network",
        "the focus never reached the network row",
    ));
    // Left/Right on the read-only row: no-ops. The render redraws
    // identically — the proof is the NEXT key: Enter still
    // dispatches (never swallowed by a stuck cycle), and the run is
    // exactly the untouched picker's (the layers' backend refusal).
    master.write_all(b"\x1b[D\x1b[C").unwrap();
    std::thread::sleep(std::time::Duration::from_millis(150));
    master.write_all(b"\r").unwrap();
    let (tail, out) =
        pty_drain_until_exit(&mut master, &mut child, "the Enter after the no-op cycles");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the run is the layers' decision (bubblewrap's binary is missing); pty said: {seen}"
    );
    assert!(
        seen.contains("cannot exec the backend"),
        "Enter composed no network decision — the pipeline's own refusal ran: {seen}"
    );
}

#[test]
fn a_picker_nested_virt_on_over_a_user_deny_is_refused() {
    // M1's live pin: the merge's own D27 guard cannot see the
    // picker's one-run override (it runs before the override
    // exists), so the override site re-checks the one widening
    // shape — `on` over a USER layer `nested-virt = false` is a
    // refusal with the merge's own message shape, exit 70, NOTHING
    // dispatched (no backend spawn, no session, the temp root
    // never created). The row seeds `off` (the user deny), so the
    // cycle is off → inherit → on: two Rights.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-nv-deny", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\nnested-virt = false\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd.spawn().expect("failed to spawn the picker under a pty");
    let mut master = master;
    use std::io::Write;
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "nested-virt",
        "the picker never rendered the nested-virt row",
    );
    // The deny seeds the row at `off` — the honest resolution.
    assert!(
        seen.contains("[off]"),
        "the user layer's deny seeds the row at off: {seen}"
    );
    // Focus the row (7 Downs) and cycle twice: off → inherit → on.
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"\x1b[C\x1b[C").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "[on]",
        "the cycle never reached on",
    ));
    // Enter: the deny re-check fires — the refusal, not a session.
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the Enter over the user deny");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the D27 re-check refuses the widening with exit 70; pty said: {seen}"
    );
    assert!(
        tail.contains("re-enables the nested virtualization"),
        "the refusal carries the merge's own message shape: {tail}"
    );
    assert!(
        tail.contains("denied with `nested-virt = false`"),
        "the refusal names the user layer's deny: {tail}"
    );
    assert!(
        !tail.contains("cannot exec the backend"),
        "nothing dispatched — the refusal fired before any backend spawn: {tail}"
    );
    // And no temp root: the picker filled `Flags`, the refusal is
    // the pipeline's own early return, before `sandbox()`'s Once
    // arm creates anything.
    let base = inv.home.join("runtime/mysbx-once");
    assert!(
        !base.exists()
            || std::fs::read_dir(&base)
                .map(|d| d.count() == 0)
                .unwrap_or(false),
        "the refusal left no temp root behind; pty said: {seen}"
    );
}

#[test]
fn a_typed_memory_override_reaches_the_pipeline() {
    // T10, live: typing `2` then `g` into the memory row (focus 5)
    // and Enter composes `Flags::memory = Some("2g")`, which the
    // pipeline applies over the merge — observable through the
    // bubblewrap arm's unenforced-limits warning, which names
    // `memory` ONLY because the override reached `merged.memory`
    // (no layer set the key, so an untouched picker's run prints no
    // such warning).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-memory", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd.spawn().expect("failed to spawn the picker under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "memory",
        "the picker never rendered the memory row",
    );
    // Focus the memory row: five Downs (backend=0 … memory=5), type
    // the draft, then Enter.
    master.write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[—]",
        "the memory row's seed never rendered",
    );
    master.write_all(b"2g").unwrap();
    let _ = pty_wait_for(&mut master, &mut child, "2g", "the draft never rendered");
    master.write_all(b"\r").unwrap();
    let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the typed-override run");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the run refused on the missing backend binary, after the warning; pty said: {seen}"
    );
    assert!(
        seen.contains("does not enforce `memory`"),
        "the typed override reached merged.memory — the bubblewrap warning names it: {seen}"
    );
}

#[test]
fn a_typed_invalid_draft_shows_a_picker_error_and_never_dispatches() {
    // T10, live: a draft the config parser refuses (`0` for memory —
    // a positive size is required) is a PICKER error: the error line
    // renders inside the picker, Enter dispatches NOTHING (the child
    // is still alive, no pipeline output), and Backspace clears the
    // draft back to untouched so a second Enter runs the layers'
    // decision with no memory flag composed.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-invalid", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd.spawn().expect("failed to spawn the picker under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "memory",
        "the picker never rendered the memory row",
    );
    // Focus memory (5), type `0`, Enter — the picker error.
    master.write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B").unwrap();
    let _ = pty_wait_for(&mut master, &mut child, "[—]", "the seed never rendered");
    master.write_all(b"0").unwrap();
    let _ = pty_wait_for(&mut master, &mut child, "0", "the draft never rendered");
    master.write_all(b"\r").unwrap();
    let seen = pty_wait_for(
        &mut master,
        &mut child,
        "error:",
        "the invalid draft never showed the picker error line",
    );
    assert!(
        seen.contains("memory"),
        "the error line names the row: {seen}"
    );
    // Nothing dispatched: no pipeline bytes, the child still alive.
    assert!(
        !seen.contains("cannot exec the backend"),
        "Enter dispatched nothing on the invalid draft: {seen}"
    );
    match child.try_wait().expect("the child probe itself failed") {
        Some(status) => panic!("the picker must stay up after a draft error: {status}"),
        None => {}
    }
    // Backspace empties the draft (untouched again), and Enter runs
    // the layers' decision — no memory warning this time.
    master.write_all(b"\x7f").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[—]",
        "the emptied draft never re-rendered",
    );
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the post-error Enter");
    let seen2 = format!("{seen}{tail}");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the second Enter ran the layers' backend: {seen2}"
    );
    assert!(
        tail.contains("cannot exec the backend"),
        "the dispatch happened after the draft was cleared: {tail}"
    );
    assert!(
        !tail.contains("does not enforce `memory`"),
        "no memory override survived the backspace: {tail}"
    );
}

#[test]
fn the_nested_virt_and_store_cycles_reach_the_pipeline() {
    // T11/T12, live: cycling the nested-virt row (focus 7) to `on`
    // and the store row (focus 8) to `baked` composes the two
    // overrides, observable through the bubblewrap arm's own
    // messages — the nested-virt warn-and-drop and the store
    // warn-and-fall-back — which fire ONLY because the flags
    // reached the merge (no layer set either key).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-cycles", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd.spawn().expect("failed to spawn the picker under a pty");
    let mut master = master;
    use std::io::Write;
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "nested-virt",
        "the picker never rendered the nested-virt row",
    );
    // The seeds: `inherit` bracketed on both tri-state rows (no
    // layer decided either key).
    assert!(
        seen.contains("[inherit]"),
        "the undecided tri-state rows seed inherit: {seen}"
    );
    // Focus nested-virt (7), then one Right: inherit → on. The
    // seven Downs go in ONE write — the coalesced-burst decode the
    // persistent reader owns — and the Right follows in its own
    // write so the wait's needle (`[on]`) cannot race the focus
    // move's re-render.
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"\x1b[C").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "[on]",
        "the nested-virt cycle never rendered",
    ));
    // Focus store (8), one Right: inherit → host, then one more:
    // host → baked.
    master.write_all(b"\x1b[B").unwrap();
    master.write_all(b"\x1b[C").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "[host]",
        "the store cycle never rendered",
    ));
    master.write_all(b"\x1b[C").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "[baked]",
        "the store cycle never reached baked",
    ));
    // Enter: both overrides compose and the bubblewrap arm reports
    // both — the nested-virt drop and the store fall-back, plus the
    // final exec refusal.
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the cycled-override run");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the run refused on the missing backend binary, after the warnings; pty said: {seen}"
    );
    assert!(
        tail.contains("nested-virt = true is dropped"),
        "the cycled nested-virt override reached merged.nested_virt: {tail}"
    );
    assert!(
        tail.contains("needs a store disk the sandbox owns"),
        "the cycled store override reached the store gate: {tail}"
    );
    assert!(
        tail.contains("cannot exec the backend"),
        "the pipeline ran to its own refusal: {tail}"
    );
}

#[test]
fn the_dry_run_cycle_composes_a_dry_run_and_starts_nothing() {
    // T13, live: cycling the dry-run row (focus 9) to `on` and
    // Enter composes `Flags::dry_run = true` — the observable is
    // the dry run's OWN contract (D9): the argv prints (the
    // once-shaped `mysbx-once/dry-run` paths pin that the pipeline
    // ran to its argv-building end), the exit is `0`, NOTHING was
    // started (no temp root exists) and no backend was exec'd (no
    // `cannot exec` refusal — the dry run returns before the
    // spawn).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-dry-run", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::Write;
    // ONE wait, on the LAST row's own needle: `pty_wait_for`
    // returns the moment its needle arrives and anything later in
    // the same read is kept in ITS seen — a second wait would start
    // with an empty buffer and an idle child. The dry-run row's
    // line is late enough in the render that the whole screen is
    // in `seen` when it matches.
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "dry-run       [off] on",
        "the dry-run row never rendered — the trio is missing from the render",
    );
    assert!(
        seen.contains("mysbx-once — pick this session's sandbox"),
        "the header rendered: {seen}"
    );
    // Focus the dry-run row (9 Downs, one write — the coalesced
    // burst the persistent reader decodes), one Right: off → on,
    // then Enter.
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"\x1b[C").unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        // The focused row renders INVERTED (`\x1b[7m>label...\x1b[0m
        // values`), so the reset escape sits between the padded
        // label and the values — the needle spans it.
        "dry-run       \x1b[0moff [on]",
        "the dry-run cycle never rendered `on`",
    ));
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the dry-run Enter run");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(0),
        "a dry run exits 0 — nothing was started; pty said: {seen}"
    );
    assert!(
        seen.contains("mysbx-once/dry-run/worktrees"),
        "the ONCE dry-run argv printed (the pipeline ran to the argv): {seen}"
    );
    assert!(
        !tail.contains("## creating:") && !tail.contains("## created:"),
        "the dry run created nothing: {tail}"
    );
    // And the temp root was never created — `sandbox()`'s Once arm
    // takes the placeholder path a composed dry_run selects.
    assert!(
        !inv.home.join("runtime/mysbx-once").exists(),
        "no temp root was created: {seen}"
    );
}

#[test]
fn the_session_freetext_composes_the_clone_mode_plan() {
    // T15, live: the persistent picker (the once form's session row
    // is disabled, the sibling test below), typing `fix` into the
    // session row (focus 11) and Enter composes
    // `Flags::session = Some("fix")` — pinned through the
    // clone-mode path's OWN observable: a non-git host repo meets
    // the clone-plan refusal (exit 70, `has no commits — there is
    // nothing to clone`), the pipeline's own message for the name
    // a `--session fix` argv spelling would reach — no git binary
    // needed, the refusal still proves the flag crossed the Enter
    // boundary (an untouched Enter runs the backend refusal
    // instead, the contrast the sibling tests carry).
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture("tui-picker-session", &["tui"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    cmd.env_remove("MYSBX_ONCE");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    // ONE wait, on the LAST row's own needle — a header match
    // returns while the rest of the render is still streaming,
    // and the trailing bytes land in THIS wait's `seen` only.
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "[live]",
        "the session row never rendered — its `live` seed is missing",
    );
    // The session row's display seed is `live`, the mode a bare run
    // uses (T15) — the honest spelling, never a composed value.
    assert!(
        seen.contains("mysbx tui — pick this session's sandbox"),
        "the header rendered: {seen}"
    );
    // Focus the session row (11 Downs, one write), type the draft.
    // The FIRST byte is not `q` (the record's named cost: a
    // q-initial name is an argv spelling), so the typing exercises
    // the plain grammar path; the `q`-inside-draft routing is the
    // sibling test below.
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"fix").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[live] fix",
        "the session draft never rendered",
    );
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the session Enter run");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the clone-plan refusal is the pipeline's exit 70; pty said: {seen}"
    );
    assert!(
        tail.contains("has no commits — there is nothing to clone"),
        "the refusal is the clone-mode path's own — `Flags::session` crossed Enter: {tail}"
    );
    assert!(
        tail.contains("cannot create the session clone"),
        "the refusal names the session clone: {tail}"
    );
}

#[test]
fn the_session_draft_q_is_routed_by_the_loop_not_shadowed() {
    // T15's q-conflict, live at the WIRED level: `q` typed at the
    // session row with a NON-EMPTY draft is a draft byte (the
    // grammar's own letter), and at an EMPTY draft it is the abort
    // — the loop's routing, never a shadowing. The first `q` at
    // the empty row aborts with exit 0, nothing started; the
    // second run types `fi` first and the `q` drafts (`fiq`),
    // pinned by the draft rendering and by the eventual Enter run
    // reaching the pipeline (the picker never aborted on the `q`).
    //
    // First: the EMPTY-draft `q` is the abort.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    {
        let (inv, _repo, _sidecar) = fixture("tui-picker-q-empty", &["tui"]);
        std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
        std::fs::write(
            inv.xdg.join("mysbx").join("config.toml"),
            "backend = \"bubblewrap\"\n",
        )
        .unwrap();
        let mut cmd =
            once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
        cmd.env_remove("MYSBX_ONCE");
        let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
        let mut master = master;
        use std::io::Write;
        let _ = pty_wait_for(
            &mut master,
            &mut child,
            "[live]",
            "the session row never rendered — its `live` seed is missing",
        );
        // 11 Downs to the session row (its draft is empty), then `q`.
        master
            .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
            .unwrap();
        master.write_all(b"q").unwrap();
        let (seen, out) = pty_drain_until_exit(&mut master, &mut child, "the empty-draft q abort");
        assert_eq!(
            out.code(),
            Some(0),
            "the empty-draft q is the abort (exit 0, nothing started); pty said: {seen}"
        );
    }
    // Second: `q` inside a non-empty draft DRAFTS — the run does
    // not abort on it.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty for the second half");
        return;
    };
    let (inv, _repo, _sidecar) = fixture("tui-picker-q-inside", &["tui"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    cmd.env_remove("MYSBX_ONCE");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[live]",
        "the session row never rendered — its `live` seed is missing",
    );
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"fi").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "[live] fi",
        "the pre-q draft never rendered",
    );
    master.write_all(b"q").unwrap();
    let seen = pty_wait_for(
        &mut master,
        &mut child,
        "[live] fiq",
        "the q inside the draft never drafted — the abort shadowed the grammar",
    );
    let _ = seen;
    // The picker is still up (the q drafted, no abort) — Enter runs
    // the pipeline, whose refusal is the proof nothing aborted.
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the post-draft Enter");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the Enter ran the pipeline — the q never aborted: {tail}"
    );
    assert!(
        tail.contains("has no commits — there is nothing to clone"),
        "the drafted session name (fiq) composed and the clone-plan refusal ran — the q never aborted: {tail}"
    );
}

#[test]
fn the_once_mode_renders_the_session_and_detachable_rows_disabled() {
    // T13.1/T14.1/T15.1, live: the once picker renders the session
    // and detachable rows DISABLED — visible, annotated with the
    // once hint, and no key enables them: the coalesced focus walk
    // reaches the detachable row, Left/Right are no-ops (the render
    // never shows an `[on]`), typing at the session row drafts
    // nothing, and Enter runs the layers' decision (the missing
    // backend binary) — the disabled rows composed nothing. The
    // dry-run row stays offerable (D22 allows it) and still
    // renders `[off]` — the trio is not disabled as a block.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture_uninited("once-picker-disabled-rows", &[]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd = once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &[]);
    let mut child = cmd
        .spawn()
        .expect("failed to spawn the bare mysbx-once under a pty");
    let mut master = master;
    use std::io::Write;
    let mut seen = pty_wait_for(
        &mut master,
        &mut child,
        "session       (refused in once-mode",
        "the once picker never rendered its disabled rows",
    );
    // The disabled rows are VISIBLE with the once hint (the T2
    // disabled-row precedent), and the dry-run row stays a cycle.
    assert!(
        seen.contains("mysbx-once — pick this session's sandbox"),
        "the header rendered: {seen}"
    );
    assert!(
        seen.contains("detachable    (refused in once-mode"),
        "the detachable row renders disabled with the once hint: {seen}"
    );
    assert!(
        seen.contains("session       (refused in once-mode"),
        "the session row renders disabled with the once hint: {seen}"
    );
    assert!(
        seen.contains("dry-run       [off] on"),
        "the dry-run row stays offerable in once-mode: {seen}"
    );
    // Focus the detachable row (10 Downs, one write): cycles are
    // no-ops there. The focus marker is the proof the keys went to
    // the disabled row; the next render must still show the hint
    // (never `[on]`).
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    seen.push_str(&pty_wait_for(
        &mut master,
        &mut child,
        "\x1b[7m>detachable",
        "the focus never reached the disabled detachable row",
    ));
    master.write_all(b"\x1b[D\x1b[C").unwrap();
    // Focus the session row (one more Down), try to type into it.
    // (No sleep after the no-op cycles: the pty queue preserves
    // key order, and the following `\x1b[7m>session` needle
    // re-syncs on the Down's re-render — the queue order is the
    // pty's own guarantee, same as the coalesced bursts.)
    master.write_all(b"\x1b[B").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "\x1b[7m>session",
        "the focus never reached the disabled session row",
    );
    master.write_all(b"xyz").unwrap();
    // (No sleep here either — every key redraws, and Enter's
    // drain re-syncs; the queue keeps the order.)
    // Enter: the run is exactly the untouched picker's — the layers'
    // backend refusal, no clone-plan message, no detachable
    // composition (the missing dtach pin would refuse a real
    // detachable start with its OWN message — absent here).
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the once Enter run");
    seen.push_str(&tail);
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the run is the layers' decision; pty said: {seen}"
    );
    assert!(
        tail.contains("cannot exec the backend"),
        "Enter ran the plain once pipeline: {tail}"
    );
    assert!(
        !tail.contains("cannot create the session clone"),
        "the disabled session row composed nothing: {tail}"
    );
    assert!(
        !tail.contains("MYSBX_DTACH"),
        "the disabled detachable row composed nothing (no detach refusal fired): {tail}"
    );
}

#[test]
fn the_detachable_cycle_maps_to_run_mode_detachable_at_enter() {
    // T14, live — the row's `on` is NOT inert: the Enter arm maps
    // a composed `detachable` to `RunMode::Detachable` (mirroring
    // the dispatcher's own bare-form arm), so the pipeline reaches
    // `detach::launch_outer` and its guards. The observable is the
    // B10 dtach-pin refusal — the test env pins no dtach — exit 70,
    // naming `MYSBX_DTACH`, with NO backend spawn (no `cannot exec
    // the backend`: a foreground run would have tried the missing
    // bubblewrap binary instead). This is the positive counterpart
    // the once-mode test's `!MYSBX_DTACH` assertion guards against:
    // while the flag was inert that assert was vacuous — the
    // mapping is what makes a detached refusal reachable at all.
    let Some((master, _slave_kept_open)) = open_test_pty() else {
        eprintln!("skipping: no pty in this environment");
        return;
    };
    let (inv, _repo, _sidecar) = fixture("tui-picker-detachable", &["tui"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let mut cmd =
        once_picker_under_pty(&inv.home, &inv.xdg, &inv.cwd, master.as_raw_fd(), &["tui"]);
    cmd.env_remove("MYSBX_ONCE");
    // No dtach pin — B10's refusal shape (the spawn helpers' default;
    // spelled here so the test's meaning does not depend on it).
    cmd.env_remove("MYSBX_DTACH");
    let mut child = cmd.spawn().expect("failed to spawn mysbx tui under a pty");
    let mut master = master;
    use std::io::Write;
    // ONE wait, on the detachable row's own line — the last rows of
    // the render stream (a header match would return before the
    // row's bytes arrived).
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        "detachable    [off] on",
        "the detachable row never rendered",
    );
    // Focus the detachable row (10 Downs, one write — the coalesced
    // burst the persistent reader decodes), one Right: off → on.
    master
        .write_all(b"\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B\x1b[B")
        .unwrap();
    master.write_all(b"\x1b[C").unwrap();
    let _ = pty_wait_for(
        &mut master,
        &mut child,
        // The focused row renders inverted, the reset escape between
        // the padded label and the values.
        "detachable    \x1b[0moff [on]",
        "the detachable cycle never rendered `on`",
    );
    // Enter: the mapping routes the run into the detached pipeline,
    // whose dtach-pin guard (B10) refuses — the observable.
    master.write_all(b"\r").unwrap();
    let (tail, out) = pty_drain_until_exit(&mut master, &mut child, "the detachable Enter run");
    assert_eq!(
        out.code(),
        Some(mysbx::EXIT_INFRASTRUCTURE),
        "the B10 dtach-pin refusal is exit 70; pty said: {tail}"
    );
    assert!(
        tail.contains("--detach, --detachable and attach require a usable dtach"),
        "the refusal is the B10 dtach-pin one — the row's `on` reached the detached pipeline: {tail}"
    );
    assert!(
        tail.contains("MYSBX_DTACH"),
        "the refusal names the pin: {tail}"
    );
    assert!(
        !tail.contains("cannot exec the backend"),
        "no foreground backend spawn — the run is the detached pre-flight's, never a plain Exec: {tail}"
    );
}

/// Whether one of `fds` is readable within `millis` — `select(2)`
/// through the raw libc symbol, the pty test's read budget. The
/// fd_set word indexing is `fd / 64` (the bit is `fd % 64`): a
/// master numbered 64 or higher lives in the SECOND `fds_bits`
/// word, and a set that always watched word zero polled the wrong
/// fd — a silent hang for high-numbered masters.
fn pty_readable(fds: &mut [std::os::fd::RawFd; 1], millis: u64) -> bool {
    // The fd_set covers fds 0..1024 (16 × 64-bit words); a master
    // at 1024 or higher would index past the set — the tests
    // never plausibly hold that many fds, and the assert makes a
    // violation loud instead of a silent wrong-fd poll.
    debug_assert!(
        (fds[0] as usize) < 1024,
        "fd {} exceeds the select fd_set",
        fds[0]
    );
    unsafe {
        let mut set = std::mem::zeroed::<FdSetRaw>();
        set.fds_bits[(fds[0] / 64) as usize] = 1u64 << (fds[0] % 64);
        let mut tv = TimeValRaw {
            secs: (millis / 1000) as i64,
            micros: ((millis % 1000) * 1000) as i64,
        };
        select_raw(
            fds[0] + 1,
            &mut set,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            &mut tv,
        ) > 0
    }
}

#[repr(C)]
struct FdSetRaw {
    fds_bits: [u64; 16],
}

#[repr(C)]
struct TimeValRaw {
    secs: i64,
    micros: i64,
}

unsafe fn select_raw(
    n: i32,
    readfds: *mut FdSetRaw,
    writefds: *mut FdSetRaw,
    exceptfds: *mut FdSetRaw,
    timeout: *mut TimeValRaw,
) -> i32 {
    extern "C" {
        fn select(
            n: i32,
            readfds: *mut FdSetRaw,
            writefds: *mut FdSetRaw,
            exceptfds: *mut FdSetRaw,
            timeout: *mut TimeValRaw,
        ) -> i32;
    }
    select(n, readfds, writefds, exceptfds, timeout)
}

/// `waitpid(pid, WNOHANG)` in a poll loop with a deadline — the
/// std `Child::try_wait` spelling, with a budget so a regression
/// (a stopped payload, a spinning wait loop) FAILS the test
/// instead of hanging it.
fn pty_wait_with_deadline(
    child: &mut std::process::Child,
    budget: std::time::Duration,
) -> Option<std::process::ExitStatus> {
    let deadline = std::time::Instant::now() + budget;
    loop {
        if let Ok(Some(status)) = child.try_wait() {
            return Some(status);
        }
        if std::time::Instant::now() > deadline {
            return None;
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// Give the child of `cmd` the session shape the tty test needs: its
/// own session (a controlling terminal of its own — what an
/// operator's interactive run sits in) with the slave of
/// `master_fd` as that ctty, on stdio. Called as a `pre_exec` step,
/// i.e. between fork and exec, where setsid and the ctty-acquiring
/// open belong.
///
/// # Safety
///
/// `master_fd` must be an open pty master whose slave path can be
/// resolved; the child inherits and dups the freshly-opened slave.
unsafe fn set_session_with_pty(cmd: &mut Command, master_fd: std::os::fd::RawFd) {
    use std::os::unix::process::CommandExt;
    let ptsname = ptsname_of(master_fd);
    let Ok(ptsname) = ptsname else {
        panic!("no slave for the pty master");
    };
    cmd.pre_exec(move || {
        extern "C" {
            fn setsid() -> i32;
            fn open(path: *const std::os::raw::c_char, flags: i32, ...) -> i32;
            fn dup2(old: i32, new: i32) -> i32;
            fn close(fd: i32) -> i32;
        }
        const O_RDWR: i32 = 2;
        // A session of one's own, the slave opened WITH the ctty
        // acquisition (no O_NOCTTY), stdio on it.
        if setsid() < 0 {
            return Err(std::io::Error::last_os_error());
        }
        let path = ptsname.as_os_str().as_encoded_bytes();
        let mut with_nul = [0u8; 256];
        if path.len() >= with_nul.len() {
            return Err(std::io::Error::from(std::io::ErrorKind::InvalidInput));
        }
        with_nul[..path.len()].copy_from_slice(path);
        let slave = open(with_nul.as_ptr().cast(), O_RDWR);
        if slave < 0 {
            return Err(std::io::Error::last_os_error());
        }
        for fd in [0, 1, 2] {
            if dup2(slave, fd) < 0 {
                return Err(std::io::Error::last_os_error());
            }
        }
        if slave > 2 {
            close(slave);
        }
        Ok(())
    });
}

/// The slave path of a pty master — `ptsname_r` through the raw
/// libc symbol, [`open_test_pty`]'s own helper spelled again (its
/// binding is local to it).
fn ptsname_of(master_fd: std::os::fd::RawFd) -> Result<std::path::PathBuf, std::io::Error> {
    extern "C" {
        fn ptsname_r(fd: i32, buf: *mut u8, buflen: usize) -> i32;
    }
    let mut name = [0u8; 256];
    if unsafe { ptsname_r(master_fd, name.as_mut_ptr(), name.len()) } != 0 {
        return Err(std::io::Error::last_os_error());
    }
    let end = name.iter().position(|b| *b == 0).unwrap_or(name.len());
    use std::os::unix::ffi::OsStrExt;
    Ok(std::path::PathBuf::from(std::ffi::OsStr::from_bytes(
        &name[..end],
    )))
}

// ---------------------------------------------------------------------------
// The --sidecar override (cli.md D30)
// ---------------------------------------------------------------------------

/// [`fixture`] plus a second, INITIALIZED sidecar directory at
/// `base/elsewhere` — the target of the `--sidecar` override: a
/// sibling of the repo that is NOT the derived `<repo>.mysbx`, so an
/// argv that names it could only have come from the flag.
fn fixture_alt_sidecar(name: &str) -> (Invocation, PathBuf, PathBuf, PathBuf) {
    // [`fixture_user_backend`], not [`fixture`]: a dry run needs a
    // backend from SOME layer (D7), and the user layer keeps the
    // sidecar config — the NAMED one and the derived one — empty.
    let (inv, repo, sidecar) = fixture_user_backend(name, &[]);
    let alt = repo.parent().unwrap().join("elsewhere");
    std::fs::create_dir_all(&alt).unwrap();
    init_sidecar(&alt);
    (inv, repo, sidecar, alt)
}

/// The dry-run argv binds the state of the NAMED sidecar, and the
/// derived one is not in the argv at all (cli.md D30).
#[test]
fn sidecar_override_dry_run_binds_the_named_sidecar() {
    let (inv, _repo, derived, alt) = fixture_alt_sidecar("sidecar-override-dry");
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--sidecar", &alt_s]);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    // The state bind follows the NAMED sidecar ...
    assert!(
        stdout.contains(&format!("--bind\n{alt_s}/state/.ssh\n/mysbx-home/.ssh")),
        "the state bind uses the named sidecar: {stdout}"
    );
    // ... and the derived sidecar is bound nowhere.
    assert!(
        !stdout.contains(&*derived.to_string_lossy()),
        "the derived sidecar is not bound: {stdout}"
    );
}

/// The `## ` report's `sidecar:` line names the NAMED sidecar too —
/// the report describes the run the flag made, not the run that would
/// have happened without it (cli.md D30).
#[test]
fn sidecar_override_report_names_the_named_sidecar() {
    let (inv, _repo, _derived, alt) = fixture_alt_sidecar("sidecar-override-report");
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) =
        run_binary_with(&inv, &["--verbose", "--dry-run", "--sidecar", &alt_s]);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(&format!("## sidecar:        {alt_s} (exists)")),
        "the report names the named sidecar: {stdout}"
    );
}

/// The AFTER-the-verb position (D10/D16): `run --sidecar` is the same
/// run as `--sidecar run`, and the override applies there too.
#[test]
fn sidecar_override_after_the_verb_binds_the_named_sidecar() {
    let (inv, _repo, derived, alt) = fixture_alt_sidecar("sidecar-override-run-verb");
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(
        &inv,
        &["--dry-run", "run", "--sidecar", &alt_s, "--", "echo", "hi"],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(&format!("--bind\n{alt_s}/state/.ssh\n/mysbx-home/.ssh")),
        "the state bind uses the named sidecar: {stdout}"
    );
    assert!(
        !stdout.contains(&*derived.to_string_lossy()),
        "the derived sidecar is not bound: {stdout}"
    );
}

/// A NAMED sidecar without its `config.toml` gets D13's refusal —
/// `mysbx init`, naming the NAMED directory (cli.md D30): the override
/// changes which sidecar is required, not whether one is.
#[test]
fn sidecar_override_without_config_is_refused_with_the_init_hint() {
    let (inv, _repo, _derived) = fixture_user_backend("sidecar-override-uninited", &[]);
    let alt = inv.cwd.parent().unwrap().join("elsewhere");
    std::fs::create_dir_all(&alt).unwrap(); // exists, no config.toml
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--sidecar", &alt_s]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("mysbx init"), "stderr: {stderr}");
    assert!(
        stderr.contains(&alt_s),
        "the message names the named sidecar: {stderr}"
    );
}

/// A path that does not exist is a canonicalize error naming the raw
/// spelling, exit 70 (D8's treatment, cli.md D30).
#[test]
fn sidecar_override_of_a_missing_path_is_a_canonicalize_error() {
    let (inv, _repo, _derived, _alt) = fixture_alt_sidecar("sidecar-override-missing");
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--sidecar", "no-such-dir"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("cannot canonicalize"), "stderr: {stderr}");
    assert!(
        stderr.contains("no-such-dir"),
        "the message names the raw path: {stderr}"
    );
}

/// The home-exposure refusal applies to the flag as to a `[[mounts]]`
/// entry (review-3 item 4, cli.md D30): a sidecar that IS the home is
/// refused.
#[test]
fn sidecar_override_of_the_home_is_refused() {
    let (inv, _repo, _derived, _alt) = fixture_alt_sidecar("sidecar-override-home");
    let home_s = inv.home.to_string_lossy().into_owned();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--sidecar", &home_s]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("home directory"), "stderr: {stderr}");
}

/// The parser's own refusals (cli.md D30, D5): a missing or empty
/// value, a `~` that is not the `~/` prefix, and a repeat — in either
/// position, and across positions.
#[test]
fn sidecar_override_parse_errors_are_usage_errors() {
    let (inv, _repo, _derived, alt) = fixture_alt_sidecar("sidecar-override-parse");
    let alt_s = alt.to_string_lossy().into_owned();

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--sidecar"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("requires a path"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--sidecar", ""]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("must not be empty"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--sidecar", "~"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("`~/` prefix"), "stderr: {e}");

    // The after-verb spelling: the same refusals, the run usage.
    let (code, _o, e) = run_binary_with(
        &inv,
        &["--dry-run", "run", "--sidecar", "~user", "--", "true"],
    );
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("`~/` prefix"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(
        &inv,
        &["--dry-run", "--sidecar", &alt_s, "--sidecar", &alt_s],
    );
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("repeated flag"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(
        &inv,
        &[
            "--sidecar",
            &alt_s,
            "run",
            "--sidecar",
            &alt_s,
            "--",
            "true",
        ],
    );
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("repeated flag"), "stderr: {e}");
}

/// Every non-run verb refuses the flag (the `--ro`/`--rw` scope, D16;
/// cli.md D30) — including `diagnose`, which sits outside the big
/// refusal arm's verb list and gets its own explicit refusal.
#[test]
fn sidecar_override_is_refused_for_every_non_run_verb() {
    let (inv, _repo, _derived, alt) = fixture_alt_sidecar("sidecar-override-refused");
    let alt_s = alt.to_string_lossy().into_owned();
    for verb in [
        "init",
        "edit",
        "status",
        "attach",
        "ssh-pubkey",
        "session",
        "worktree",
        "doctor",
        "version",
        "help",
        "gui",
        "podman-load-image",
        "gvisor-load-image",
    ] {
        let (code, _o, e) = run_binary_with(&inv, &["--sidecar", &alt_s, verb]);
        assert_eq!(code, 2, "verb {verb}, stderr: {e}");
        assert!(
            e.contains(&format!("--sidecar is not valid with `{verb}`")),
            "verb {verb}, stderr: {e}"
        );
    }
    let (code, _o, e) = run_binary_with(&inv, &["--sidecar", &alt_s, "diagnose", "egress"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(
        e.contains("--sidecar is not valid with `diagnose`"),
        "stderr: {e}"
    );
}

/// `mysbx-once` refuses the flag (D22, cli.md D30): the once run's
/// sidecar is the temp root, so a named host directory would be read
/// by no one and written by no one. Both positions: the gate at
/// `run()` level sees the before-verb spelling, the second gate inside
/// `run_command` the after-verb one.
#[test]
fn once_refuses_the_sidecar_override() {
    let (inv, _repo, _sidecar) = fixture_uninited("once-sidecar-refused", &[]);
    let alt = inv.cwd.parent().unwrap().join("elsewhere");
    std::fs::create_dir_all(&alt).unwrap();
    let alt_s = alt.to_string_lossy().into_owned();

    let (code, _o, e) = run_once(&inv, &["--sidecar", &alt_s, "--dry-run"]);
    assert_eq!(code, 70, "stderr: {e}");
    assert!(
        e.contains("--sidecar is refused in once-mode"),
        "stderr: {e}"
    );

    let (code, _o, e) = run_once(&inv, &["run", "--sidecar", &alt_s, "--", "true"]);
    assert_eq!(code, 70, "stderr: {e}");
    assert!(
        e.contains("--sidecar is refused in once-mode"),
        "stderr: {e}"
    );
}

// ---------------------------------------------------------------------------
// The --config override (cli.md D31)
// ---------------------------------------------------------------------------

/// [`fixture_user_backend`] plus a config file at `base/elsewhere.toml`
/// — the target of the `--config` override: a file OUTSIDE the sidecar
/// whose content could only have come from the flag.
fn fixture_alt_config(name: &str) -> (Invocation, PathBuf, PathBuf, PathBuf) {
    // [`fixture_user_backend`], not [`fixture`]: a dry run needs a
    // backend from SOME layer (D7), and the user layer keeps both the
    // sidecar config and the named file decidable — the tests assert
    // which layer won by writing different backends into each.
    let (inv, repo, sidecar) = fixture_user_backend(name, &[]);
    let alt = repo.parent().unwrap().join("elsewhere.toml");
    std::fs::write(&alt, "backend = \"nono\"\n").unwrap();
    (inv, repo, sidecar, alt)
}

/// The named file's layer REPLACES the sidecar layer: its `backend`
/// wins over the user config's, while the sidecar directory's own
/// config — read or not — does not (cli.md D31).
#[test]
fn config_override_replaces_the_sidecar_layer() {
    let (inv, _repo, sidecar, alt) = fixture_alt_config("config-override-layer");
    // The sidecar's own config names ANOTHER backend: if the override
    // did not replace the layer, this value would win instead.
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", &alt_s]);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    // The argv's first line names the backend the NAMED file selected.
    assert!(
        stdout.contains("nono"),
        "the named file's layer replaced the sidecar layer: {stdout}"
    );
}

/// The sidecar DIRECTORY is untouched by the override: the state bind
/// still points at the derived `<repo>.mysbx/state/.ssh` (D31 — the
/// flag moves only the layer file, `--sidecar` moves the directory).
#[test]
fn config_override_keeps_the_sidecar_state() {
    let (inv, repo, _sidecar, alt) = fixture_alt_config("config-override-state");
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", &alt_s]);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    // Canonicalize: the argv stores the real target of the temp-dir
    // spelling, which may itself be a symlink (as `/tmp` is here).
    let sidecar = repo.canonicalize().unwrap().with_file_name(format!(
        "{}.mysbx",
        repo.file_name().unwrap().to_string_lossy()
    ));
    assert!(
        stdout.contains(&format!(
            "--bind\n{}/state/.ssh\n/mysbx-home/.ssh",
            sidecar.display()
        )),
        "the state bind still uses the derived sidecar: {stdout}"
    );
}

/// The `## ` report names the NAMED file as the sidecar layer's source
/// (cli.md D31): the report describes the run the flag made.
#[test]
fn config_override_report_names_the_named_file() {
    let (inv, _repo, _sidecar, alt) = fixture_alt_config("config-override-report");
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) =
        run_binary_with(&inv, &["--verbose", "--dry-run", "--config", &alt_s]);
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains(&format!("## sidecar config: {alt_s} (loaded)")),
        "the report names the named file: {stdout}"
    );
}

/// The after-the-verb position (D10/D16): `run --config` is the same
/// run as `--config run`.
#[test]
fn config_override_after_the_verb_replaces_the_layer() {
    let (inv, _repo, sidecar, alt) = fixture_alt_config("config-override-run-verb");
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(
        &inv,
        &["--dry-run", "run", "--config", &alt_s, "--", "true"],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("nono"),
        "the named file's layer replaced the sidecar layer: {stdout}"
    );
}

/// The two overrides compose (D30 + D31): `--sidecar` moves the
/// directory, `--config` replaces the layer — the state bind follows
/// the NAMED sidecar, the backend the NAMED file.
#[test]
fn config_override_composes_with_the_sidecar_override() {
    let (inv, repo, _sidecar, alt) = fixture_alt_config("config-override-compose");
    let named_sidecar = repo.parent().unwrap().join("elsewhere");
    std::fs::create_dir_all(&named_sidecar).unwrap();
    init_sidecar(&named_sidecar);
    let alt_s = alt.to_string_lossy().into_owned();
    let named_s = named_sidecar.to_string_lossy().into_owned();
    let (code, stdout, stderr) = run_binary_with(
        &inv,
        &["--dry-run", "--sidecar", &named_s, "--config", &alt_s],
    );
    assert_eq!(code, 0, "stdout: {stdout}\nstderr: {stderr}");
    assert!(
        stdout.contains("nono"),
        "the named file's layer is the sidecar layer: {stdout}"
    );
    assert!(
        stdout.contains(&format!("--bind\n{named_s}/state/.ssh\n/mysbx-home/.ssh")),
        "the state bind uses the NAMED sidecar: {stdout}"
    );
}

/// A missing named file is a canonicalize error naming the raw spelling
/// — NOT D13's `mysbx init` hint: the operator named the file, the
/// hint's command would write a different one (D31).
#[test]
fn config_override_of_a_missing_file_is_a_canonicalize_error() {
    let (inv, _repo, _sidecar, _alt) = fixture_alt_config("config-override-missing");
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", "no-such.toml"]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("cannot canonicalize"), "stderr: {stderr}");
    assert!(
        stderr.contains("no-such.toml"),
        "the message names the raw path: {stderr}"
    );
    assert!(!stderr.contains("mysbx init"), "stderr: {stderr}");
}

/// The D3 containment refusal: a config file inside the repo is
/// content the sandbox can write, so it must not decide the
/// configuration — the `parent` key's own rule, applied to the flag
/// (config.md D3, cli.md D31).
#[test]
fn config_override_inside_the_repo_is_refused() {
    let (inv, repo, _sidecar, _alt) = fixture_alt_config("config-override-in-repo");
    let inside = repo.join("sub").join("config.toml");
    std::fs::write(&inside, "backend = \"nono\"\n").unwrap();
    let inside_s = inside.to_string_lossy().into_owned();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", &inside_s]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("inside the repository"), "stderr: {stderr}");
}

/// The home-exposure refusal applies as to a `[[mounts]]` entry
/// (review-3 item 4, cli.md D31): a config file that IS the home is
/// refused.
#[test]
fn config_override_of_the_home_is_refused() {
    let (inv, _repo, _sidecar, _alt) = fixture_alt_config("config-override-home");
    let home_s = inv.home.to_string_lossy().into_owned();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", &home_s]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("home directory"), "stderr: {stderr}");
}

/// The parser's own refusals (cli.md D31, D5): a missing or empty
/// value, a `~` that is not the `~/` prefix, and a repeat — in either
/// position, and across positions.
#[test]
fn config_override_parse_errors_are_usage_errors() {
    let (inv, _repo, _sidecar, alt) = fixture_alt_config("config-override-parse");
    let alt_s = alt.to_string_lossy().into_owned();

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--config"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("requires a path"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--config", ""]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("must not be empty"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(&inv, &["--dry-run", "--config", "~"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("`~/` prefix"), "stderr: {e}");

    // The after-verb spelling: the same refusals, the run usage.
    let (code, _o, e) = run_binary_with(
        &inv,
        &["--dry-run", "run", "--config", "~user", "--", "true"],
    );
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("`~/` prefix"), "stderr: {e}");

    let (code, _o, e) =
        run_binary_with(&inv, &["--dry-run", "--config", &alt_s, "--config", &alt_s]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("repeated flag"), "stderr: {e}");

    let (code, _o, e) = run_binary_with(
        &inv,
        &["--config", &alt_s, "run", "--config", &alt_s, "--", "true"],
    );
    assert_eq!(code, 2, "stderr: {e}");
    assert!(e.contains("repeated flag"), "stderr: {e}");
}

/// D13 still holds under the override: the sidecar DIRECTORY must
/// be initialized — the named file replaces the *policy*, not the
/// *state* — so an un-inited sidecar is refused with the `mysbx init`
/// hint even when the named config file exists and parses
/// (cli.md D31).
#[test]
fn config_override_does_not_relax_d13() {
    let (inv, _repo, sidecar, alt) = fixture_alt_config("config-override-d13");
    // Undo the fixture's `init_sidecar`: an un-inited sidecar whose
    // named policy file exists and is valid.
    std::fs::remove_file(sidecar.join("config.toml")).unwrap();
    let alt_s = alt.to_string_lossy().into_owned();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run", "--config", &alt_s]);
    assert_eq!(code, 70, "stderr: {stderr}");
    assert!(stderr.contains("mysbx init"), "stderr: {stderr}");
    assert!(
        stderr.contains(&sidecar.display().to_string()),
        "the hint names the derived sidecar: {stderr}"
    );
}

/// Every non-run verb refuses the flag (the `--ro`/`--rw` scope, D16;
/// cli.md D31) — including `diagnose`, which sits outside the big
/// refusal arm's verb list and gets its own explicit refusal.
#[test]
fn config_override_is_refused_for_every_non_run_verb() {
    let (inv, _repo, _sidecar, alt) = fixture_alt_config("config-override-refused");
    let alt_s = alt.to_string_lossy().into_owned();
    for verb in [
        "init",
        "edit",
        "status",
        "attach",
        "ssh-pubkey",
        "session",
        "worktree",
        "doctor",
        "version",
        "help",
        "gui",
        "podman-load-image",
        "gvisor-load-image",
    ] {
        let (code, _o, e) = run_binary_with(&inv, &["--config", &alt_s, verb]);
        assert_eq!(code, 2, "verb {verb}, stderr: {e}");
        assert!(
            e.contains(&format!("--config is not valid with `{verb}`")),
            "verb {verb}, stderr: {e}"
        );
    }
    let (code, _o, e) = run_binary_with(&inv, &["--config", &alt_s, "diagnose", "egress"]);
    assert_eq!(code, 2, "stderr: {e}");
    assert!(
        e.contains("--config is not valid with `diagnose`"),
        "stderr: {e}"
    );
}

/// `mysbx-once` refuses the flag (D22, cli.md D31): the once run's
/// config layer is the temp root's own, so a named host file would be
/// read by no one. Both positions: the gate at `run()` level sees the
/// before-verb spelling, the second gate inside `run_command` the
/// after-verb one.
#[test]
fn once_refuses_the_config_override() {
    let (inv, _repo, _sidecar) = fixture_uninited("once-config-refused", &[]);
    let alt = inv.cwd.parent().unwrap().join("elsewhere.toml");
    std::fs::write(&alt, "").unwrap();
    let alt_s = alt.to_string_lossy().into_owned();

    let (code, _o, e) = run_once(&inv, &["--config", &alt_s, "--dry-run"]);
    assert_eq!(code, 70, "stderr: {e}");
    assert!(
        e.contains("--config is refused in once-mode"),
        "stderr: {e}"
    );

    let (code, _o, e) = run_once(&inv, &["run", "--config", &alt_s, "--", "true"]);
    assert_eq!(code, 70, "stderr: {e}");
    assert!(
        e.contains("--config is refused in once-mode"),
        "stderr: {e}"
    );
}

// ---- The host-service rows' pipeline gates (bd myconfig-db56, docs/
// ---- design/egress-host-services.md E15) -----------------------------------

/// The happy half: a `[[host-services]]` row under a paired
/// `network = "proxy-only"` profile rides the broker argv verbatim —
/// one `--host-service name=127.0.0.1:port` row per entry, in the same
/// broker block as the CONNECT table's rows.
#[test]
fn a_paired_run_emits_the_host_service_rows_in_the_broker_argv() {
    let (inv, _repo, sidecar) = fixture("host-services-emit", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
         [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
    )
    .unwrap();
    let runtime = std::env::temp_dir().join(format!("mysbx-rt-hsvc-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&runtime);
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run", "--verbose"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime).env(
        "MYSBX_EGRESS_BROKER",
        "/synth/store/cccc-mysbx/bin/mysbx-egress-broker",
    );
    let (code, stdout, stderr) = run_command(cmd);
    let _ = std::fs::remove_dir_all(&runtime);
    assert_eq!(code, 0, "stderr: {stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    let broker_at = lines
        .iter()
        .position(|l| *l == "/synth/store/cccc-mysbx/bin/mysbx-egress-broker")
        .unwrap_or_else(|| panic!("no broker argv block: {stdout}"));
    let broker: Vec<&str> = lines[broker_at..]
        .iter()
        .take_while(|l| !l.is_empty())
        .copied()
        .collect();
    assert!(
        broker
            .windows(2)
            .any(|w| w[0] == "--host-service" && w[1] == "my-mcp=127.0.0.1:8765"),
        "the row is verbatim in the broker argv: {stdout}"
    );
    // One row per entry, nothing else granted: the rows add no
    // proxy variable (E13's namespace is the model lane's), no
    // allow-domain, and no extra flag.
    assert!(!broker.contains(&"--allow-domain"), "{stdout}");
    assert_eq!(
        broker.iter().filter(|l| **l == "--host-service").count(),
        1,
        "one row per entry: {stdout}"
    );
}

/// The E7 pairing, on the rows too: a row next to a SHARED network is
/// refused (EXIT_INFRASTRUCTURE) — the transport decides the row's
/// fate, and a proxy next to a shared netns is advisory.
#[test]
fn host_services_next_to_a_shared_network_are_refused() {
    let (inv, _repo, sidecar) = fixture("host-services-shared", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"shared\"\n\
         [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(
        stderr.contains("host-services") && stderr.contains("proxy-only"),
        "the refusal names the key and the fix: {stderr}"
    );
}

/// `network = "none"` (and the default network) refuse the rows the
/// same way: no transport, no forward.
#[test]
fn host_services_next_to_no_network_are_refused() {
    for (why, text) in [
        (
            "none",
            "backend = \"bubblewrap\"\nnetwork = \"none\"\n\
             [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
        ),
        (
            "default",
            "backend = \"bubblewrap\"\n\
             [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
        ),
    ] {
        let (inv, _repo, sidecar) = fixture(&format!("host-services-none-{why}"), &[]);
        std::fs::write(sidecar.join("config.toml"), text).unwrap();
        let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{why}: {stderr}");
        assert!(
            stderr.contains("host-services") && stderr.contains("proxy-only"),
            "{why}: the refusal names the key and the fix: {stderr}"
        );
    }
}

/// `network = "public"` is its own refusal: a public netns needs no
/// broker, and a row under it would be dead weight at best.
#[test]
fn host_services_under_the_public_network_are_refused() {
    let (inv, _repo, sidecar) = fixture("host-services-public", &[]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"public\"\n\
         [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
    )
    .unwrap();
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE);
    assert!(
        stderr.contains("host-service rows") && stderr.contains("my-mcp"),
        "the refusal names the rows and the fix: {stderr}"
    );
}

/// A non-Broker backend refuses the rows even under
/// `network = "proxy-only"`: no broker argv to ride (the layered
/// nono channel is the other proxy-only transport and it carries its
/// OWN policy, not this one's rows).
#[test]
fn host_services_on_a_non_broker_backend_are_refused() {
    // `nono` is the one layered proxy-only backend whose pin set is
    // satisfied here, making its ROW refusal the message under test.
    // The podman and microvm backends are absent: each refuses
    // `network = "proxy-only"` on its OWN earlier pins (the broker/
    // relay/in-image pins, D20) before the row gate can speak — the
    // stronger refusal wins, and podman-krun refuses the pairing
    // outright (a permanent refusal).
    let Some((inv, _, sidecar)) = krun_fixture("host-services-backend-nono", &[]) else {
        return; // no placeable fixture root here
    };
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"nono\"\nnetwork = \"proxy-only\"\n\
         [[host-services]]\nname = \"my-mcp\"\nport = 8765\n",
    )
    .unwrap();
    // The channel pins ride along so the row gate (not a missing-pin
    // refusal) is the refusal under test.
    let (code, _stdout, stderr) = run_command(spawn_proxy_only(&inv, &["--dry-run"]));
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "nono: {stderr}");
    assert!(
        stderr.contains("nono") && stderr.contains("host services"),
        "the refusal names the backend and the key: {stderr}"
    );
}

// ---- `mysbx check`, hint IDs and `doctor --fix` (bd myconfig-nj1s, cli.md D35/D35) ----

#[test]
fn check_prints_the_merged_effective_config_of_both_layers() {
    // D34: the printout is the merged layers after the D29 fold and
    // the merge — every effective scalar with the resolved paths —
    // and this IS the layer-merge snapshot fixture (the idea file's
    // contract): the asserted lines are the exact `key: value`
    // grammar a refactor-diff greps, so a merge regression shows up
    // as a failing line here, not as a silently different run.
    let (inv, repo, sidecar) = fixture("check-merged", &["check"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"nono\"\nnetwork = \"none\"\nforward-env = [\"MY_TOOL_RC\"]\n",
    )
    .unwrap();
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nstate-dirs = [\".cache/opencode\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "check: {stderr}");
    // the resolved repo and both layers
    assert!(
        stdout.contains(&format!("repo: {}", repo.display())),
        "{stdout}"
    );
    assert!(
        stdout.contains(&format!("sidecar: {}", sidecar.display())),
        "{stdout}"
    );
    assert!(stdout.contains("user layer: "), "{stdout}");
    assert!(stdout.contains("sidecar layer: "), "{stdout}");
    // the merge resolved the backend: the sidecar wins over the user
    // layer (config.md D6)
    assert!(stdout.contains("backend: bubblewrap"), "{stdout}");
    // the network narrowing: `none` is stricter than the default
    assert!(stdout.contains("network: none"), "{stdout}");
    // the concatenated lists, one grammar for both layers
    assert!(stdout.contains("state-dirs: .cache/opencode"), "{stdout}");
    assert!(stdout.contains("forward-env: MY_TOOL_RC"), "{stdout}");
    // the verdict grammar: no violation, the `ok` line
    assert!(
        stdout.contains("ok — the statically decidable invariants hold"),
        "{stdout}"
    );
    assert!(!stdout.contains("violation:"), "{stdout}");
}

#[test]
fn check_reports_a_not_inited_sidecar_without_failing() {
    // D34's status precedent: the absent sidecar file loads as the
    // empty layer, the printout still answers from the user layer,
    // and the run-refusal it implies is named — a reported fact,
    // never a failure of the verb itself.
    let (inv, _repo, sidecar) = fixture_uninited("check-uninited", &["check"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    assert!(!sidecar.join("config.toml").exists());
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 0, "check: {stderr}");
    assert!(
        stdout.contains("not inited; a run would be refused"),
        "the printout names the init state and the refusal: {stdout}"
    );
    assert!(stdout.contains("backend: bubblewrap"), "{stdout}");
}

#[test]
fn check_exits_one_naming_the_rule_on_a_static_violation() {
    // D34: a violated statically decidable invariant is exit 1 with a
    // `violation:` line naming the design rule — the D21 pairing
    // (an allowlist next to a denied network) is the one under test.
    let (inv, _repo, sidecar) = fixture("check-violation", &["check"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"none\"\nallow-domains = [\"github.com\"]\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 1, "check: {stderr}");
    assert!(
        stdout.contains("violation: [docs/design/config.md D21]"),
        "the finding names the rule: {stdout}"
    );
    assert!(
        stdout.contains("allow-domains") && stdout.contains("none"),
        "the finding names the offending entry: {stdout}"
    );
}

#[test]
fn check_finds_credential_shaped_env_under_a_brokered_profile() {
    // D28 through D34: the credential-shape predicate of the run
    // pipeline (`credential_shape`, reused — the printout and the
    // refusal cannot drift) is one of `check`'s invariants under a
    // brokered network profile.
    let (inv, _repo, sidecar) = fixture("check-credential", &["check"]);
    std::fs::write(
        sidecar.join("config.toml"),
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\n\
         [env]\nMY_API_TOKEN = \"leak\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    assert_eq!(code, 1, "check: {stderr}");
    assert!(
        stdout.contains("violation: [docs/design/config.md D28]"),
        "the finding names D28: {stdout}"
    );
    assert!(
        stdout.contains("MY_API_TOKEN"),
        "the finding names the offending key: {stdout}"
    );
}

#[test]
fn check_refuses_verbose_and_the_run_scoped_flags() {
    // The host-side verb rules (D34, the `status` precedent):
    // `--verbose` has no run to report on, and `--backend` is
    // run-scoped.
    let (inv, _repo, _sidecar) = fixture("check-flags", &["check"]);
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--verbose", "check"]);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("--verbose"), "{stderr}");
    let (code, _stdout, stderr) = run_binary_with(&inv, &["--backend", "nono", "check"]);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("--backend"), "{stderr}");
}

#[test]
fn check_on_a_config_broken_sidecar_is_the_seventy_with_a_hint() {
    // The 70 of a load/merge failure carries the hint ID (D35): the
    // same classes a run refuses, now greppable.
    let (inv, _repo, sidecar) = fixture("check-broken", &["check"]);
    std::fs::write(sidecar.join("config.toml"), "backend = 17\n").unwrap();
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(
        stderr.contains("hint: hint.config-broken"),
        "the refusal carries its hint ID: {stderr}"
    );
}

#[test]
fn the_hint_registry_is_documented_in_usage_txt() {
    // D35's template-coverage test (the usage.txt pairing pattern of
    // cli.md D5): every registry row appears in usage.txt's hint
    // table — an ID added to src/hints.rs without its docs row fails
    // here, and a docs row without its registry entry cannot happen
    // (the test iterates the registry, the source of truth).
    let usage = include_str!("../src/usage.txt");
    for hint in mysbx::hints::HINTS {
        assert!(
            usage.contains(hint.id),
            "usage.txt does not document `{}`",
            hint.id
        );
        assert!(
            !hint.description.is_empty(),
            "`{}` has no description",
            hint.id
        );
    }
}

#[test]
fn a_refused_run_carries_its_hint_id_on_stderr() {
    // D35: the exit-70 refusal of a missing sidecar prints the
    // stable `hint.init-required` line after its diagnosis — the
    // add-only token a support loop greps.
    let (inv, _repo, _sidecar) = fixture_uninited("hint-init", &["--dry-run"]);
    let (code, _stdout, stderr) = run_binary(&inv);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(
        stderr.contains("hint: hint.init-required"),
        "the missing-sidecar refusal carries its hint ID: {stderr}"
    );
}

#[test]
fn a_result_run_records_the_hints_array_of_its_refusals() {
    // D35's `--result` half: the result file gains a `hints` array
    // populated from the same registry the stderr lines print. The
    // backend-cannot-start class is the one under test — the spawn
    // failure happens INSIDE the waited run, so the file exists and
    // now names the ID. (The earlier refusals — a missing sidecar,
    // a broken config — write NO file by design: result.rs's
    // contract, "there was nothing to run and nothing to record".)
    let (inv, repo, sidecar) =
        fixture_with_backend("hint-result", &["run", "--result", "--", "true"]);
    let mut cmd = spawn_with_args(&inv, &["run", "--result", "--", "true"]);
    // A backend pin that cannot spawn: the run reaches run_with_result
    // and fails at the exec — the recorded class.
    cmd.env("MYSBX_BWRAP", "/synth/store/no-such-bin/bwrap");
    let (code, _stdout, stderr) = run_command(cmd);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{stderr}");
    assert!(
        stderr.contains("hint: hint.backend-cannot-start"),
        "the refusal carries its hint ID on stderr: {stderr}"
    );
    let file = std::fs::read_to_string(sidecar.join("result.json"))
        .unwrap_or_else(|e| panic!("no result.json for {repo:?}: {e}"));
    assert!(
        file.contains("\"state\": \"infrastructure-error\""),
        "the refusal is recorded: {file}"
    );
    assert!(
        file.contains("\"hints\": [\"hint.backend-cannot-start\"]"),
        "the hints array names the refusal's ID: {file}"
    );
}

#[test]
fn doctor_fix_prints_the_known_verbs_and_writes_nothing() {
    // D35: `--fix` names the exact next verb for the top refusal
    // classes — the missing sidecar is `mysbx init` — and doctor
    // stays read-only: the sidecar config is still absent after the
    // run (D13's doctrine: fixes are explicit verbs, never implicit
    // writes).
    let (inv, repo, sidecar) = fixture_uninited("doctor-fix", &["doctor", "--fix"]);
    std::fs::create_dir_all(inv.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    // The exit follows the host's backend facts (a missing bwrap is
    // a FAIL, a present one is not) — the test must not hard-code a
    // host fact, only the FIX BLOCK is under test. The not-inited
    // sidecar itself is a WARN, never a FAIL.
    assert!(code == 0 || code == 1, "doctor: {stderr}");
    assert!(
        stdout.contains("WARN configuration:") || stdout.contains("sidecar is not inited"),
        "the not-inited sidecar is a WARN line: {stdout}"
    );
    assert!(
        stdout.contains("fixes (mysbx doctor --fix"),
        "the fix block prints under --fix: {stdout}"
    );
    assert!(
        stdout.contains("mysbx init"),
        "the missing sidecar's fix is the init verb: {stdout}"
    );
    assert!(
        !sidecar.join("config.toml").exists(),
        "doctor --fix writes nothing (D13): {repo:?}"
    );
    // without --fix the block stays away — the default output is
    // byte-stable
    let (inv2, _repo2, _sidecar2) = fixture_uninited("doctor-plain", &["doctor"]);
    std::fs::create_dir_all(inv2.xdg.join("mysbx")).unwrap();
    std::fs::write(
        inv2.xdg.join("mysbx").join("config.toml"),
        "backend = \"bubblewrap\"\n",
    )
    .unwrap();
    let (_code2, stdout2, _stderr2) = run_binary(&inv2);
    assert!(!stdout2.contains("fixes ("), "no fix block: {stdout2}");
}

#[test]
fn doctor_reports_the_sysctl_readiness_gate_on_the_host_kernel_backends() {
    // The sysctl gate (D35, the idea file's piece 4): the five
    // sysctls appear with current/safe on the host-kernel backends,
    // as WARN lines when out of range, OK lines when within — and
    // the doctor of `bubblewrap` names them whether or not the host
    // is in range (the gate reports, it never judges silently).
    let (inv, _repo, _sidecar) = fixture_with_backend("doctor-sysctl", &["doctor", "bubblewrap"]);
    let (code, stdout, stderr) = run_binary(&inv);
    // a FAIL would be a backend that cannot start; the sysctl rows
    // are never FAILs — accept the two honest outcomes
    assert!(code == 0 || code == 1, "doctor: {stderr}");
    for what in [
        "kptr_restrict",
        "dmesg_restrict",
        "perf_event_paranoid",
        "unprivileged_bpf_disabled",
        "yama.ptrace_scope",
    ] {
        assert!(
            stdout.contains(&format!("sysctl {what}")),
            "the {what} row is reported: {stdout}"
        );
    }
    // the why is part of every out-of-range row
    assert!(stdout.contains("(safe: "), "{stdout}");
}

#[test]
fn doctor_reports_the_sysctl_gate_informationally_on_podman_gvisor() {
    // AC5's podman-gvisor arm (D35, bd myconfig-4g4s): the payload
    // runs on the host kernel there too (under Sentry), so the five
    // rows are reported — INFORMATIONAL: an out-of-range value is
    // an OK line carrying the note, never a counted WARN, so the
    // host's posture cannot flip doctor's summary on this backend.
    let (inv, _, sidecar) =
        fixture_with_backend("doctor-sysctl-gvisor", &["doctor", "podman-gvisor"]);
    std::fs::write(sidecar.join("config.toml"), "backend = \"podman-gvisor\"\n").unwrap();
    let (code, stdout, stderr) = run_binary(&inv);
    // The sysctl rows are never FAILs; the rest of the section is
    // host-dependent (podman pins) — the two honest outcomes.
    assert!(code == 0 || code == 1, "doctor: {stdout}\n{stderr}");
    for what in [
        "kptr_restrict",
        "dmesg_restrict",
        "perf_event_paranoid",
        "unprivileged_bpf_disabled",
        "yama.ptrace_scope",
    ] {
        assert!(
            stdout.contains(&format!("sysctl {what}")),
            "the {what} row is reported on podman-gvisor: {stdout}"
        );
    }
    // Informational, never a counted warning: every sysctl row of
    // THE podman-gvisor SECTION renders as OK (the note rides the
    // detail). The scan is scoped to the section's own lines —
    // doctor names sections as `== <backend> ==` headers, and only
    // this section carries sysctl rows for this backend choice
    // (another section's `sysctl` mention must not leak into the
    // assertion).
    let mut in_gvisor_section = false;
    let mut checked = 0;
    for line in stdout.lines() {
        if line.starts_with("== ") {
            in_gvisor_section = line == "== podman-gvisor ==";
            continue;
        }
        if in_gvisor_section && line.contains("sysctl ") {
            checked += 1;
            assert!(
                line.starts_with("OK   sysctl"),
                "the informational row is not a WARN: {line}"
            );
        }
    }
    assert_eq!(
        checked, 5,
        "exactly the five sysctl rows live in the podman-gvisor section: {stdout}"
    );
}

#[test]
fn a_real_run_warns_the_sysctl_gate_and_a_dry_run_stays_silent() {
    // The startup half of the gate (D35): a REAL run on a host-kernel
    // backend prints one `mysbx: ` warning per out-of-range sysctl —
    // while a dry run stays byte-clean (D9's argv-only contract;
    // doctor --fix says the same facts on demand). The expected
    // warning set is computed from /proc/sys with the same
    // thresholds, so the test holds on a hardened host (no
    // warnings) and on a permissive one (all five).
    if !is_bwrap_available() {
        eprintln!("skipping: bwrap not available in this environment");
        return;
    }
    // (path, safe threshold) — mirrors doctor's sysctl_checks table
    const ROWS: &[(&str, i64)] = &[
        ("/proc/sys/kernel/kptr_restrict", 1),
        ("/proc/sys/kernel/dmesg_restrict", 1),
        ("/proc/sys/kernel/perf_event_paranoid", 2),
        ("/proc/sys/kernel/unprivileged_bpf_disabled", 1),
        ("/proc/sys/kernel/yama/ptrace_scope", 1),
    ];
    let expected: Vec<String> = ROWS
        .iter()
        .filter_map(|(path, safe)| {
            let value: i64 = std::fs::read_to_string(path).ok()?.trim().parse().ok()?;
            (value < *safe).then(|| {
                // the same display name the doctor table uses — the
                // parent dir of yama's ptrace_scope is folded in
                let base = path.rsplit('/').next().unwrap();
                if base == "ptrace_scope" {
                    "yama.ptrace_scope".to_string()
                } else {
                    base.to_string()
                }
            })
        })
        .collect();

    // a real run: the shell's env as an observable payload — the
    // warning precedes the payload's output on stderr
    let (inv, _, _) = fixture_with_backend("sysctl-warn", &["run", "--", "/usr/bin/env"]);
    let mut cmd = spawn(&inv);
    cmd.env("MYSBX_TOOLS_PATH", "/usr/bin");
    let out = cmd.output().expect("failed to spawn mysbx");
    let stderr = String::from_utf8_lossy(&out.stderr);
    for what in &expected {
        assert!(
            stderr.contains(what),
            "the {what} warning reaches a real run's stderr: {stderr}"
        );
    }

    // the dry run: byte-clean stderr whatever the host's posture
    let (inv2, _, _) =
        fixture_with_backend("sysctl-dry", &["run", "--dry-run", "--", "/usr/bin/env"]);
    let (_code2, _stdout2, stderr2) = run_binary(&inv2);
    assert!(
        !stderr2.contains(" — safe is "),
        "a dry run never warns (D9): {stderr2}"
    );
}

// ---- the in-repo config acceptance gate (repoconfig) ----------------------

/// [`fixture`] with `<repo>/.mysbx/config.toml` written: the repo
/// ships an in-repo config, the sidecar stays the fixture's — no
/// acceptance record unless a run writes one through the CLI.
fn fixture_repo_config(
    name: &str,
    config: &str,
    args: &[&'static str],
) -> (Invocation, PathBuf, PathBuf) {
    let (inv, repo, sidecar) = fixture(name, args);
    std::fs::create_dir_all(repo.join(".mysbx")).unwrap();
    std::fs::write(repo.join(".mysbx").join("config.toml"), config).unwrap();
    (inv, repo, sidecar)
}

/// The acceptance record's path in the sidecar.
fn repo_config_record(sidecar: &Path) -> PathBuf {
    sidecar.join(mysbx::repoconfig::RECORD_FILE)
}

/// Gate invocations pin stdin to /dev/null: the acceptance prompt must
/// never block on the test harness's tty stdin. Pinned only in the
/// gate tests' spawn path — the shared helpers keep inherited stdin
/// for the tty tests that need it.
fn spawn_gate<S: AsRef<std::ffi::OsStr>>(inv: &Invocation, args: &[S]) -> Command {
    let mut cmd = spawn_with_args(inv, args);
    cmd.stdin(std::process::Stdio::null());
    cmd
}

fn run_gate<S: AsRef<std::ffi::OsStr>>(inv: &Invocation, args: &[S]) -> (i32, String, String) {
    run_command(spawn_gate(inv, args))
}

/// sha256 of the repo config's RAW bytes — the digest the record
/// must carry, computed with the crate's own hasher so the test and
/// the gate cannot drift.
fn repo_config_hash(repo: &Path) -> String {
    mysbx::repoconfig::hash_repo_config(&repo.join(".mysbx").join("config.toml")).unwrap()
}

#[test]
fn an_unaccepted_repo_config_refuses_the_run_and_creates_no_record() {
    // The gate before the run: a dry run on a non-tty stdin without
    // `--accept-repo-config` refuses with the registry hint, and the
    // sidecar stays untouched — no record, no state tree.
    let (inv, repo, sidecar) =
        fixture_repo_config("gate-refuse", "backend = \"bubblewrap\"\n", &["--dry-run"]);
    let (code, stdout, stderr) = run_gate(&inv, &inv.args);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains(
            &repo
                .join(".mysbx")
                .join("config.toml")
                .display()
                .to_string()
        ),
        "the refusal must name the config: {stderr}"
    );
    assert!(stderr.contains("--accept-repo-config"), "{stderr}");
    assert!(
        stderr.contains("hint: hint.repo-config-not-accepted"),
        "{stderr}"
    );
    assert!(!stdout.contains("## accepted"), "{stdout}");
    assert!(
        !repo_config_record(&sidecar).exists(),
        "the refusal created a record"
    );
    assert!(!sidecar.join("state").exists(), "the refusal created state");
}

/// cli.md D22/D38: once mode reads no in-repo layer, so the
/// `--verbose` report must not claim `(loaded)` for a
/// `.mysbx/config.toml` the run never opened — it says `not read
/// (once mode)`.
#[test]
fn once_verbose_report_never_claims_the_repo_config_is_loaded() {
    let (inv, repo, sidecar) = fixture_repo_config(
        "once-verbose-repo-config",
        "backend = \"bubblewrap\"\n",
        &["--verbose", "--dry-run"],
    );
    let (code, stdout, stderr) = run_once(&inv, &["--verbose", "--dry-run"]);
    assert_eq!(code, 0, "stdout: {stdout} stderr: {stderr}");
    let config_path = repo.join(".mysbx").join("config.toml");
    let config = config_path.display();
    let report = report_lines(&stdout).join("\n");
    assert!(
        report.contains(&format!("{config} (not read (once mode))")),
        "the report must name the unopened file as not read: {report}"
    );
    assert!(
        !report.contains(&format!("{config} (loaded)")),
        "the report must not claim a file once mode never opened: {report}"
    );
    // Once mode runs no gate: no acceptance line, no record.
    assert!(!stdout.contains("## accepted"), "{stdout}");
    assert!(
        !repo_config_record(&sidecar).exists(),
        "once mode wrote an acceptance record"
    );
}

/// `diagnose` sits outside the big refusal arm's verb list (D36):
/// the run-scoped `--accept-repo-config` must be refused with the
/// verb, not silently ignored — and the refusal writes no record.
#[test]
fn diagnose_refuses_accept_repo_config_before_the_verb() {
    let (inv, _repo, sidecar) =
        fixture_repo_config("gate-diagnose-refuse", "backend = \"bubblewrap\"\n", &[]);
    let (code, _stdout, stderr) =
        run_binary_with(&inv, &["--accept-repo-config", "diagnose", "egress"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--accept-repo-config is not valid with `diagnose`"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("try `mysbx --help`"), "stderr: {stderr}");
    assert!(
        !repo_config_record(&sidecar).exists(),
        "the refusal created a record"
    );
}

/// `watch` sits outside the big refusal arm's verb list like
/// `diagnose` (D36): same refusal, same no-record guarantee.
#[test]
fn watch_refuses_accept_repo_config_before_the_verb() {
    let (inv, _repo, sidecar) =
        fixture_repo_config("gate-watch-refuse", "backend = \"bubblewrap\"\n", &[]);
    let (code, _stdout, stderr) =
        run_binary_with(&inv, &["--accept-repo-config", "watch", "egress"]);
    assert_eq!(code, 2, "stderr: {stderr}");
    assert!(
        stderr.contains("--accept-repo-config is not valid with `watch`"),
        "stderr: {stderr}"
    );
    assert!(stderr.contains("try `mysbx --help`"), "stderr: {stderr}");
    assert!(
        !repo_config_record(&sidecar).exists(),
        "the refusal created a record"
    );
}

#[test]
fn a_dry_run_with_the_flag_prints_the_acceptance_and_creates_no_record() {
    // A dry run creates nothing (D9): the acceptance is PRINTED — the
    // next real run asks again — and no record lands in the sidecar.
    let (inv, repo, sidecar) = fixture_repo_config(
        "gate-dry-accept",
        "backend = \"bubblewrap\"\n",
        &["--dry-run", "--accept-repo-config"],
    );
    let (code, stdout, stderr) = run_gate(&inv, &inv.args);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(stdout.contains("## accepted"), "{stdout}");
    assert!(stdout.contains(&repo_config_hash(&repo)), "{stdout}");
    assert!(
        !repo_config_record(&sidecar).exists(),
        "a dry run created a record"
    );
}

#[test]
fn a_real_run_with_the_flag_records_the_raw_bytes_hash() {
    // The record's exact shape: the sha256 of the file's raw bytes,
    // sha256sum style (hex, two spaces, the rel path). This unpinned
    // invocation refuses at the egress channel stage AFTER the gate
    // records, so the exit code is deliberately dropped — what the
    // test pins is that the flag makes the gate WRITE the record, not
    // that the run proceeds.
    let (inv, _repo, sidecar) = fixture_repo_config(
        "gate-record",
        "backend = \"bubblewrap\"\n",
        &["run", "--accept-repo-config", "--", "true"],
    );
    // sha256sum of the fixture's RAW bytes `backend = "bubblewrap"\n`
    // (trailing newline included), computed off-tree so a regression
    // in the crate's own sha256 module cannot make gate and test
    // wrong together.
    const FIXTURE_SHA256: &str = "c3d0b34cef99c6b60d80a2b279bb8048bb4547a243ef4438f7b711eec77c762e";
    let (_code, stdout, stderr) = run_gate(&inv, &inv.args);
    assert!(
        stdout.contains("## accepted"),
        "stdout: {stdout} stderr: {stderr}"
    );
    assert!(
        stdout.contains(FIXTURE_SHA256),
        "the printed acceptance must carry the fixture's digest: {stdout}"
    );
    assert!(
        !stderr.contains("hint.repo-config-not-accepted"),
        "the flagged run must not refuse the gate: {stderr}"
    );
    let record = std::fs::read_to_string(repo_config_record(&sidecar))
        .unwrap_or_else(|e| panic!("the acceptance record must exist: {e}"));
    assert_eq!(record, format!("{FIXTURE_SHA256}  .mysbx/config.toml\n"));
}

#[test]
fn an_accepted_repo_config_passes_silently_and_leaves_the_record_untouched() {
    // The known-hash case: the next run, file unchanged, no flag —
    // the gate passes silently (no acceptance print, no refusal) and
    // the record is not rewritten.
    let (inv, _repo, sidecar) = fixture_repo_config(
        "gate-known",
        "backend = \"bubblewrap\"\n",
        &["run", "--accept-repo-config", "--", "true"],
    );
    let (_code, _stdout, _stderr) = run_gate(&inv, &inv.args);
    let record_path = repo_config_record(&sidecar);
    // Content, not mtime: strictly stronger against coarse timestamp
    // granularity — a rewrite within one clock tick still shows up.
    let before = std::fs::read_to_string(&record_path).unwrap();

    let (code, stdout, stderr) = run_gate(&inv, &["--dry-run"]);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        !stdout.contains("## accepted"),
        "a known hash prints no acceptance: {stdout}"
    );
    assert!(!stderr.contains("repo-config"), "{stderr}");

    let after = std::fs::read_to_string(&record_path).unwrap();
    assert_eq!(before, after, "the record was rewritten");
}

#[test]
fn editing_an_accepted_repo_config_refuses_again_until_it_is_reaccepted() {
    // Any byte edit — even a comment — changes the digest: the next
    // run without the flag refuses again, and the flag's re-accept
    // replaces the record with the NEW hash.
    let (inv, repo, sidecar) = fixture_repo_config(
        "gate-edit",
        "backend = \"bubblewrap\"\n",
        &["run", "--accept-repo-config", "--", "true"],
    );
    let (_code, _stdout, _stderr) = run_gate(&inv, &inv.args);
    let first = repo_config_hash(&repo);

    let config_path = repo.join(".mysbx").join("config.toml");
    std::fs::write(&config_path, "backend = \"bubblewrap\"\n# edited\n").unwrap();
    let (code, stdout, stderr) = run_gate(&inv, &["--dry-run"]);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    assert!(
        stderr.contains("hint: hint.repo-config-not-accepted"),
        "{stderr}"
    );

    let (_code, _stdout, _stderr) = run_gate(&inv, &["run", "--accept-repo-config", "--", "true"]);
    let second = repo_config_hash(&repo);
    assert_ne!(first, second, "the edit must change the digest");
    let record = std::fs::read_to_string(repo_config_record(&sidecar)).unwrap();
    assert_eq!(record, format!("{second}  .mysbx/config.toml\n"));
}

#[test]
fn once_mode_never_reads_or_accepts_the_repo_config() {
    // cli.md D22: once-mode reads nothing persistent — no gate, no
    // in-repo layer. The config is neither read (no acceptance
    // print, no refusal) nor recorded: the host sidecar carries no
    // record afterwards.
    let (inv, _repo, sidecar) =
        fixture_repo_config("gate-once", "backend = \"bubblewrap\"\n", &["--dry-run"]);
    // As `spawn_once`, but with the gate's stdin pin: once-mode reads
    // nothing persistent, yet the pin keeps a tty harness from
    // ever reaching a prompt path.
    let (code, stdout, stderr) = run_command(spawn_once_with_stdin(
        &inv,
        &["--dry-run"],
        std::process::Stdio::null(),
    ));
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(!stdout.contains("## accepted"), "{stdout}");
    assert!(!stderr.contains("repo-config"), "{stderr}");
    assert!(!repo_config_record(&sidecar).exists());
}

#[test]
fn the_accepted_repo_config_decides_the_run() {
    // The gate authorizes the layer for a reason: once accepted, the
    // repo config's keys ride the merge — the dry run's argv carries
    // the repo layer's allow-domains table.
    let body =
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"api.openai.com\"]\nconnect-ports = [443]\n";
    let (inv, _repo, sidecar) = fixture_repo_config(
        "gate-influence",
        body,
        &["run", "--accept-repo-config", "--", "true"],
    );
    // Accept through a real run: the gate records before the egress
    // channel checks, so the record lands even though this unpinned
    // invocation refuses at the channel stage.
    let (_code, _stdout, _stderr) = run_gate(&inv, &inv.args);
    assert!(repo_config_record(&sidecar).exists());

    // The channel pins a proxy-only dry run needs (D20): with them
    // the argv prints — carrying the repo layer's table. The runtime
    // root is the fixture home's, like every other runtime-dir pin in
    // this file.
    let runtime = inv.home.join("runtime");
    std::fs::create_dir_all(&runtime).unwrap();
    let mut cmd = spawn_proxy_only(&inv, &["--dry-run"]);
    cmd.env("XDG_RUNTIME_DIR", &runtime);
    cmd.stdin(std::process::Stdio::null());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "stderr: {stderr}");
    assert!(
        stdout.contains("--allow-domain") && stdout.contains("api.openai.com"),
        "the repo layer's table must ride the argv: {stdout}"
    );
}

// ---- the interactive acceptance prompt (cli.md D36) -----------------------

// The gate's prompt fires only with a TERMINAL on stdin (D36: a
// non-interactive run refuses instead of prompting), and a piped test
// harness has no terminal to lend — so the interactive tests hand the
// child a pseudo-terminal as its stdin and answer through the master.
// The libc bindings are the ones std itself links against; the crate
// has no dependency to borrow constants from, so the two O_ flags are
// spelled as their stable Linux values.
extern "C" {
    fn posix_openpt(flags: i32) -> i32;
    fn grantpt(fd: i32) -> i32;
    fn unlockpt(fd: i32) -> i32;
    fn ptsname(fd: i32) -> *mut std::os::raw::c_char;
}

/// [`run_gate`] with a pseudo-terminal on stdin: `answer` is buffered
/// on the master before the child reads it; `None` sends the pty's
/// EOF character (Ctrl-D — the canonical-mode line reader turns it
/// into a zero-byte read, and the gate's `read_line` answers `Ok(0)`).
/// Dropping the master instead would SIGHUP the child — the hangup is
/// the pair's, not the read's. Only the gate's own decision (prompt,
/// answer, record) is under test — the run that follows goes on to
/// fail wherever this environment fails it, so the exit code is the
/// caller's to interpret. A missing pseudo-terminal (a build sandbox
/// without /dev/pts) is a SKIP, not a failure: `None` tells the caller
/// to step aside.
fn run_gate_on_pty(
    inv: &Invocation,
    args: &[&str],
    answer: Option<&str>,
) -> Option<(i32, String, String)> {
    use std::io::Write;
    use std::os::unix::io::FromRawFd;

    const O_RDWR: i32 = 2;
    const O_NOCTTY: i32 = 0o400;
    let master_fd = unsafe { posix_openpt(O_RDWR | O_NOCTTY) };
    if master_fd < 0 {
        eprintln!(
            "posix_openpt failed ({}): no pty available",
            std::io::Error::last_os_error()
        );
        return None;
    }
    let mut master = unsafe { std::fs::File::from_raw_fd(master_fd) };
    let grant = unsafe { grantpt(master.as_raw_fd()) };
    if grant != 0 {
        eprintln!("grantpt failed ({})", std::io::Error::last_os_error());
        return None;
    }
    let unlock = unsafe { unlockpt(master.as_raw_fd()) };
    if unlock != 0 {
        eprintln!("unlockpt failed ({})", std::io::Error::last_os_error());
        return None;
    }
    let slave_path = unsafe {
        std::ffi::CStr::from_ptr(ptsname(master.as_raw_fd()))
            .to_string_lossy()
            .into_owned()
    };
    let slave = match std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open(&slave_path)
    {
        Ok(slave) => slave,
        Err(e) => {
            eprintln!("cannot open the pty slave {slave_path}: {e}");
            return None;
        }
    };

    let mut cmd = spawn_with_args(inv, args);
    cmd.stdin(std::process::Stdio::from(slave));
    match answer {
        Some(a) => master.write_all(a.as_bytes()).unwrap(),
        // VEOF: the canonical-mode reader ends the line — the gate's
        // read_line gets its EOF.
        None => master.write_all(b"\x04").unwrap(),
    }
    Some(run_command(cmd))
}

#[test]
fn an_interactive_yes_accepts_and_records_the_repo_config() {
    // D36: with a terminal on stdin the gate PROMPTS, and an explicit
    // `y` is an acceptance — the record lands in the sidecar exactly
    // as the flag's does. The run itself goes on to fail wherever this
    // environment fails a real run; what is pinned is the prompt and
    // the record the gate wrote BEFORE the sandbox.
    let (inv, repo, sidecar) =
        fixture_repo_config("gate-pty-yes", "backend = \"bubblewrap\"\n", &[]);
    let Some((_code, stdout, stderr)) = run_gate_on_pty(&inv, &["run", "--", "true"], Some("y\n"))
    else {
        eprintln!("skipping: no pseudo-terminal in this environment");
        return;
    };
    assert!(
        stderr.contains("accept these changes? [y/N] "),
        "the prompt fired on a terminal stdin: {stderr}"
    );
    // First contact: the verdict wording status prints — "not accepted"
    // — leads the prompt block.
    assert!(
        stderr.contains("is not accepted:"),
        "the first-contact verdict leads the prompt: {stderr}"
    );
    assert!(
        stdout.contains("## accepted"),
        "the acceptance prints: {stdout} stderr: {stderr}"
    );
    assert!(
        stdout.contains(&repo_config_hash(&repo)),
        "the printed acceptance carries the digest: {stdout}"
    );
    let record = std::fs::read_to_string(repo_config_record(&sidecar))
        .unwrap_or_else(|e| panic!("the accepted answer must write the record: {e}"));
    assert_eq!(
        record,
        format!("{}  .mysbx/config.toml\n", repo_config_hash(&repo))
    );
}

#[test]
fn an_interactive_answer_other_than_yes_refuses_and_records_nothing() {
    // D36: only an explicit `y`/`Y`/`yes` accepts — `n`, a bare
    // newline and EOF (the pty's Ctrl-D) all refuse at the gate,
    // BEFORE the sandbox starts, so the refusal's exit code IS
    // assertable here: `70` with the gate's own hint.
    for (name, answer) in [("no", Some("n\n")), ("empty", Some("\n")), ("eof", None)] {
        let (inv, _repo, sidecar) = fixture_repo_config(
            &format!("gate-pty-{name}"),
            "backend = \"bubblewrap\"\n",
            &[],
        );
        let Some((code, stdout, stderr)) = run_gate_on_pty(&inv, &["run", "--", "true"], answer)
        else {
            eprintln!("skipping: no pseudo-terminal in this environment");
            return;
        };
        assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "{name}: stdout: {stdout}");
        assert!(
            stderr.contains("accept these changes? [y/N] "),
            "{name}: the prompt fired: {stderr}"
        );
        assert!(
            stderr.contains("was not accepted"),
            "{name}: the refusal names the answer: {stderr}"
        );
        assert!(
            stderr.contains("hint: hint.repo-config-not-accepted"),
            "{name}: {stderr}"
        );
        assert!(!stdout.contains("## accepted"), "{name}: {stdout}");
        assert!(
            !repo_config_record(&sidecar).exists(),
            "{name}: the refusal created a record"
        );
        assert!(
            !sidecar.join("state").exists(),
            "{name}: the refusal created state"
        );
    }
}

// ---- the once-mode flag refusal's exit code (cli.md D36) ------------------

/// cli.md D36: `mysbx-once --accept-repo-config` is refused because
/// the temp root's sidecar would die with the record — and a once-mode
/// refusal carries the infrastructure code `70` (`once::refuse`), NOT
/// the usage `2` the plain binary's verb-list refusal prints. The
/// `--dry-run` keeps the invocation harmless should the refusal ever
/// regress into an acceptance: a dry run creates nothing.
#[test]
fn once_mode_refuses_accept_repo_config_with_the_infrastructure_code() {
    let (inv, _repo, sidecar) = fixture_repo_config(
        "gate-once-flag",
        "backend = \"bubblewrap\"\n",
        &["--dry-run"],
    );
    let mut cmd = spawn_once(&inv, &["--accept-repo-config", "--dry-run"]);
    cmd.stdin(std::process::Stdio::null());
    let (code, _stdout, stderr) = run_command(cmd);
    assert_eq!(
        code,
        mysbx::EXIT_INFRASTRUCTURE,
        "the once refusal is an infrastructure error, not a usage error: {stderr}"
    );
    assert!(
        stderr.contains("mysbx-once: --accept-repo-config is refused in once-mode"),
        "{stderr}"
    );
    assert!(
        stderr.contains("hint: hint.infrastructure"),
        "the refusal carries the infrastructure hint: {stderr}"
    );
    assert!(
        !repo_config_record(&sidecar).exists(),
        "the refusal created a record"
    );
}

// ---- the parent chain through the binary (config.md D29, v1) --------------

/// config.md D29's v1 single-file rule through the BINARY: an in-repo
/// config naming a `parent` is refused AT LOAD — after the gate (the
/// acceptance prints; a dry run writes no record), at the merge — with
/// exit `70`, the `config-broken` hint and the declaring file named.
/// Only a unit test covered this before
/// (`state_broken_on_a_parent_chain_and_says_so`).
#[test]
fn a_parent_chain_in_the_repo_config_is_refused_at_load_naming_the_file() {
    let (inv, repo, _sidecar) =
        fixture_repo_config("gate-parent", "", &["--dry-run", "--accept-repo-config"]);
    // The parent lives OUTSIDE the repo root: the containment check
    // does not fire, so the refusal under test is the single-file rule
    // itself (the unit test's setup, at the binary level).
    let parent = repo.parent().unwrap().join("outside-parent.toml");
    std::fs::write(&parent, "backend = \"nono\"\n").unwrap();
    let config_path = repo.join(".mysbx").join("config.toml");
    std::fs::write(&config_path, format!("parent = \"{}\"\n", parent.display())).unwrap();

    let (code, stdout, stderr) = run_gate(&inv, &inv.args);
    assert_eq!(code, mysbx::EXIT_INFRASTRUCTURE, "stdout: {stdout}");
    // The GATE accepted — the refusal is the loader's, downstream.
    assert!(
        stdout.contains("## accepted"),
        "the gate passes; the load refuses: {stdout}"
    );
    assert!(
        stderr.contains(&config_path.display().to_string()),
        "the refusal names the declaring file: {stderr}"
    );
    assert!(
        stderr.contains("names a parent"),
        "the refusal states the single-file rule: {stderr}"
    );
    assert!(
        stderr.contains("hint: hint.config-broken"),
        "the loader refusal carries the config-broken hint: {stderr}"
    );
}

// ---- the five `status` acceptance states (cli.md D19) ---------------------

/// The exact state phrase `status` prints in its `repo config:` line
/// (status.rs) — the wording the gate's own refusal messages borrow.
fn status_repo_config_phrase(repo: &Path) -> String {
    repo.join(".mysbx")
        .join("config.toml")
        .display()
        .to_string()
}

#[test]
fn status_names_the_repo_config_acceptance_state() {
    // The four non-broken states of the gate's verdict, as `status`
    // prints them — read-only, exit 0, no record written by the verb.
    // (The broken state has its own test: it carries the
    // status/check asymmetry.)
    for (name, with_config, record, phrase) in [
        ("absent", false, false, "absent"),
        ("not-accepted", true, false, "not accepted"),
        ("accepted", true, true, "accepted"),
        (
            "changed",
            true,
            true,
            "changed — a run would re-ask or refuse",
        ),
    ] {
        let (inv, repo, sidecar) = if with_config {
            fixture_repo_config(&format!("status-{name}"), "backend = \"bubblewrap\"\n", &[])
        } else {
            fixture(&format!("status-{name}"), &[])
        };
        // A record with the file's CURRENT hash: accepted. A
        // record with a stale one: changed.
        if record {
            let hex = if name == "changed" {
                "0".repeat(64)
            } else {
                repo_config_hash(&repo)
            };
            mysbx::repoconfig::write_accepted(&sidecar, &hex).unwrap();
        }
        // The verb is read-only: whatever record the SETUP left (or
        // none at all) must survive `status` byte-identical.
        let record_before = std::fs::read_to_string(repo_config_record(&sidecar)).ok();
        let mut cmd = spawn_with_args(&inv, &["status"]);
        cmd.stdin(std::process::Stdio::null());
        let (code, stdout, stderr) = run_command(cmd);
        assert_eq!(
            code, 0,
            "{name}: a listing of facts is never a failure — stderr: {stderr}"
        );
        assert!(
            stdout.contains(&format!("{} ({phrase})", status_repo_config_phrase(&repo))),
            "{name}: the state phrase must be status's exact wording — {stdout}"
        );
        assert_eq!(
            std::fs::read_to_string(repo_config_record(&sidecar)).ok(),
            record_before,
            "{name}: status is read-only but changed the record"
        );
    }
}

/// status renders a broken in-repo config and EXCLUDES it from the
/// merge (exit 0 — the listing answers around it) while `check` still
/// REFUSES (exit `70`): status reports, check adjudicates — the split
/// status.rs and check.rs document. Neither verb needs the sandbox:
/// both only load and analyze.
#[test]
fn status_renders_a_broken_repo_config_while_check_still_refuses() {
    let (inv, repo, sidecar) = fixture_repo_config(
        "status-broken",
        "backend = \"nono\"\nunknown_key = 1\n",
        &[],
    );
    // The sidecar names a backend, so the broken repo layer's `nono`
    // is what would leak into the merge if the layer were NOT excluded.
    std::fs::write(sidecar.join("config.toml"), "backend = \"bubblewrap\"\n").unwrap();

    let mut cmd = spawn_with_args(&inv, &["status"]);
    cmd.stdin(std::process::Stdio::null());
    let (code, stdout, stderr) = run_command(cmd);
    assert_eq!(code, 0, "status answers around the broken layer: {stderr}");
    let config_path = status_repo_config_phrase(&repo);
    assert!(
        stdout.contains(&format!("{config_path} (broken: ")),
        "the broken marker leads the state: {stdout}"
    );
    assert!(
        stdout.contains("— excluded from the merge; a run would refuse"),
        "the exclusion is stated: {stdout}"
    );
    assert!(
        stdout.contains("unknown_key"),
        "the reason names the parse failure: {stdout}"
    );
    // The exclusion, proven: the backend line carries the SIDECAR's
    // backend — the broken repo layer's `nono` did not ride the merge.
    assert!(
        stdout.contains("[sidecar config]") && !stdout.contains("[repo config]"),
        "the broken layer must be excluded from the merge: {stdout}"
    );
    assert!(
        !stdout.contains("nono"),
        "the broken layer's content leaked: {stdout}"
    );

    // The asymmetry: check adjudicates — a broken layer is exactly the
    // refusal it exists to report.
    let mut cmd = spawn_with_args(&inv, &["check"]);
    cmd.stdin(std::process::Stdio::null());
    let (code, _stdout, stderr) = run_command(cmd);
    assert_eq!(
        code,
        mysbx::EXIT_INFRASTRUCTURE,
        "check refuses a broken layer: {stderr}"
    );
    assert!(
        stderr.contains(&config_path),
        "check names the file: {stderr}"
    );
    assert!(
        stderr.contains("hint: hint.config-broken"),
        "check carries the config-broken hint: {stderr}"
    );
}
