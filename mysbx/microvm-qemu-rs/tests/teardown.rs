// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The teardown contract (bd myconfig-1ct7): cleanup lives in
//! Daemons::drop — kill the virtiofsd children, sweep the per-run
//! runtime dir — so the run path must NEVER process::exit inside
//! the guard's scope. These tests drive the REAL built launcher
//! with a virtiofsd STUB (a shell script that creates the socket
//! and sleeps) and a dead qemu pin: the failure path must return
//! 125 AND leave no runtime dir and no stub process behind. The
//! success-side sweep needs a real qemu and lives in the
//! live-validation runbook (bd myconfig-26z4).

use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::{Mutex, OnceLock};
use std::time::{Duration, Instant};

/// The three tests each drive a REAL launcher whose runtime dir
/// lives in the SAME temp dir — the dir-sweep assertion is only
/// sound when no other launcher of this suite is mid-run, so the
/// tests serialize on this lock.
fn suite_lock() -> &'static Mutex<()> {
    static LOCK: OnceLock<Mutex<()>> = OnceLock::new();
    LOCK.get_or_init(|| Mutex::new(()))
}

const EXIT_SETUP: i32 = 125;

fn stub_dir(name: &str) -> PathBuf {
    let dir =
        std::env::temp_dir().join(format!("mysbx-teardown-test-{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).expect("the stub dir");
    dir
}

fn virtiofsd_stub(dir: &PathBuf) -> PathBuf {
    let path = dir.join("virtiofsd-stub.sh");
    // The stub records its own pid ($$) and EXECs sleep: with exec,
    // the recorded pid names the exact process the launcher's
    // Daemons::drop kills — pidfile semantics mirror "did the drop
    // reap its child". A non-exec stub would leave `sleep` as sh's
    // child, which a single kill() can never reach (bd
    // myconfig-tjwy).
    let pidfile = dir.join("virtiofsd-stub.pid");
    std::fs::write(
        &path,
        format!(
            "#!/bin/sh
# A stub virtiofsd: create the socket named by --socket-path=...,
# record the pid, then serve (sleep) until killed — a process that
# OUTLIVES the launcher if the teardown is broken.
for a in \"$@\"; do
  case \"$a\" in
    --socket-path=*) s=${{a#--socket-path=}}; : > \"$s\" ;;
  esac
done
echo $$ > {pidfile}
exec sleep 600
",
            pidfile = pidfile.display()
        ),
    )
    .expect("the stub script");
    make_executable(&path);
    path
}

/// Whether a process is still alive, read from /proc DIRECTLY — a
/// nix build sandbox has no `ps` on PATH (the thing build
/// 2026-10-24 caught it), and /proc is the source `ps` would read
/// anyway (bd myconfig-p9zu).
fn pid_alive(pid: u32) -> bool {
    // A zombie (reparented child awaiting init's reap) is already dead
    // the way the launcher is concerned: a SIGKILLed launcher leaves its
    // children zombies, not running processes.
    let stat = std::fs::read_to_string(format!("/proc/{pid}/stat")).unwrap_or_default();
    if stat.is_empty() {
        return false;
    }
    let state = stat
        .rsplit_once(')')
        .and_then(|(_, rest)| rest.trim_start().chars().next());
    !matches!(state, Some('Z') | Some('X'))
}

/// Read the stub's pidfile, retrying briefly: the stub records its
/// pid moments after spawn, and the reader must not race that.
fn read_pid(pidfile: &std::path::Path) -> Option<u32> {
    let deadline = Instant::now() + Duration::from_secs(2);
    loop {
        if let Some(pid) = std::fs::read_to_string(pidfile)
            .ok()
            .and_then(|s| s.trim().parse::<u32>().ok())
        {
            return Some(pid);
        }
        if Instant::now() > deadline {
            return None;
        }
        std::thread::sleep(Duration::from_millis(20));
    }
}

#[cfg(unix)]
fn make_executable(path: &std::path::Path) {
    use std::os::unix::fs::PermissionsExt;
    let mut perm = std::fs::metadata(path)
        .expect("the stub's metadata")
        .permissions();
    perm.set_mode(0o755);
    std::fs::set_permissions(path, perm).expect("the stub's mode");
}

#[cfg(not(unix))]
fn make_executable(_path: &std::path::Path) {}

/// No runtime dir of the launcher's exact shape (`mysbx-microvm-qemu-<pid>`,
/// digits only) may exist after a run returned: the pid names the
/// dir, so another test's LIVE dir would false-positive on a bare
/// prefix match — the shape check keeps the assertion precise.
fn no_runtime_dir() -> bool {
    std::fs::read_dir(std::env::temp_dir())
        .map(|it| {
            it.filter_map(|e| e.ok())
                .filter(|e| {
                    let name = e.file_name();
                    let name = name.to_string_lossy();
                    match name.strip_prefix("mysbx-microvm-qemu-") {
                        Some(pid) => !pid.is_empty() && pid.bytes().all(|b| b.is_ascii_digit()),
                        None => false,
                    }
                })
                .next()
                .is_none()
        })
        .unwrap_or(true)
}

fn run_launcher(
    launcher: &std::path::Path,
    virtiofsd: &std::path::Path,
    qemu: &str,
) -> std::process::Output {
    let rootfs = stub_dir("rootfs");
    let stage = stub_dir("stage");
    Command::new(launcher)
        .arg("--rootfs")
        .arg(&rootfs)
        .arg("--kernel")
        .arg("/does/not/matter/bzImage")
        .arg("--ro-device")
        .arg(format!("stage-ro={}", stage.display()))
        .arg("--manifest")
        .arg(format!("{}/manifest", stage.display()))
        .arg("--")
        .arg("/bin/true")
        .env("MYSBX_MICROVM_QEMU_VIRTIOFSD", virtiofsd)
        .env("MYSBX_MICROVM_QEMU_QEMU", qemu)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .expect("the launcher runs")
}

/// A stub virtiofsd that never creates its socket: the readiness
/// wait must time out (100 × 10 ms), the run must REFUSE with 125,
/// and the already-spawned stub plus the runtime dir must be gone
/// when the launcher returns — the failure path the old
/// process::exit code skipped the guard on.
#[test]
fn a_readiness_timeout_kills_the_daemons_and_sweeps_the_dir() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("readiness");
    let virtiofsd = dir.join("virtiofsd-silent.sh");
    std::fs::write(
        &virtiofsd,
        "#!/bin/sh
# A stub virtiofsd that serves NOTHING: no socket file, just a
# sleep the launcher's kill must reach — EXEC so the killed pid IS
# the sleeper (a bare child sleep would be reparented and outlive
# the launcher, bd myconfig-6mkm).
exec sleep 600
",
    )
    .expect("the silent stub");
    make_executable(&virtiofsd);
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        "/does/not/matter/while-readiness-fails",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(stderr.contains("timed out waiting for the"), "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// A live stub daemon set and a DEAD qemu pin: the spawn failure
/// happens with every daemon serving — the old code exited without
/// the drop and orphuned them all.
#[test]
fn a_qemu_spawn_failure_kills_the_daemons_and_sweeps_the_dir() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("qemu-dead-pin");
    let virtiofsd = virtiofsd_stub(&dir);
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        "/does/not/exist/qemu-system-x86_64",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("2 virtiofsd daemons ready"), "{stderr}");
    assert!(stderr.contains("cannot spawn qemu"), "{stderr}");
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// The stub processes themselves: nothing the launcher spawned may
/// outlive it by two seconds (the kill + reap is the drop's first
/// half — a leak here means the guard never ran). The check reads
/// the stub's own pidfile (recorded before exec sleep, so the pid
/// IS the sleeper) straight from /proc — no ps, and no
/// cross-process string greps that can never co-occur in one
/// process's args (bd myconfig-tjwy/p9zu). Serialized on the
/// suite lock like the other two: the runtime-dir scan only holds
/// while no other launcher of this suite is mid-run.
#[test]
fn no_stub_daemon_survives_a_failed_run() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("stub-survival");
    let virtiofsd = virtiofsd_stub(&dir);
    let pidfile = dir.join("virtiofsd-stub.pid");
    // Negative control FIRST: spawn the stub directly, prove the
    // pidfile + /proc check can actually see a live stub — so the
    // assertion below cannot regress into another vacuous pass.
    let mut control = Command::new(&virtiofsd)
        .arg(format!("--socket-path={}", dir.join("control").display()))
        .spawn()
        .expect("the control stub spawns");
    let control_pid = read_pid(&pidfile).expect("the control stub records its pid");
    assert!(
        pid_alive(control_pid),
        "the /proc check cannot see a live stub — the leak check is vacuous"
    );
    let _ = control.kill();
    let _ = control.wait();
    let _ = std::fs::remove_file(&pidfile);

    let _output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        "/does/not/exist/qemu-system-x86_64",
    );
    // The launcher spawns one virtiofsd per device (root + stage =
    // two stubs) but they share the pidfile path — the last writer
    // wins, and both had the same fate in the same kill loop, so
    // the recorded one is a sound witness.
    let pid = read_pid(&pidfile).expect("no stub recorded its pid — the fixture is broken");
    let deadline = Instant::now() + Duration::from_secs(2);
    while pid_alive(pid) {
        if Instant::now() > deadline {
            panic!("a virtiofsd stub (pid {pid}) survived the launcher's teardown");
        }
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// A stub virtiofsd that logs more than a pipe holds (64 KiB) BEFORE
/// it serves: the launcher must drain the daemon's stderr, or the
/// stub blocks on the full pipe, never creates its socket, and the
/// run fails readiness.
#[test]
fn a_chatty_daemon_does_not_block_on_its_stderr_pipe() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("chatty");
    let virtiofsd = dir.join("virtiofsd-chatty.sh");
    std::fs::write(
        &virtiofsd,
        "#!/bin/sh
yes 'virtiofsd chatter' | head -n 20000 >&2
for a in \"$@\"; do
  case \"$a\" in
    --socket-path=*) s=${a#--socket-path=}; : > \"$s\" ;;
  esac
done
exec sleep 600
",
    )
    .expect("the chatty stub");
    make_executable(&virtiofsd);
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        "/does/not/exist/qemu-system-x86_64",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("2 virtiofsd daemons ready"), "{stderr}");
    assert!(!stderr.contains("virtiofsd chatter"), "{stderr}");
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// A daemon that fails to serve: its last stderr lines ride the
/// readiness refusal, so the cause is visible without --verbose.
#[test]
fn a_readiness_failure_reports_the_daemons_stderr() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("readiness-log");
    let virtiofsd = dir.join("virtiofsd-failing.sh");
    std::fs::write(
        &virtiofsd,
        "#!/bin/sh
echo 'virtiofsd-stub: cannot open the shared directory' >&2
exec sleep 600
",
    )
    .expect("the failing stub");
    make_executable(&virtiofsd);
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        "/does/not/matter/while-readiness-fails",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(
        stderr.contains("virtiofsd-stub: cannot open the shared directory"),
        "{stderr}"
    );
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// A stub qemu that records its pid and sleeps: the launcher's qemu
/// child, so the tests can observe the wait loop and teardown.
fn qemu_stub(dir: &PathBuf) -> PathBuf {
    let path = dir.join("qemu-stub.sh");
    let pidfile = dir.join("qemu-stub.pid");
    std::fs::write(
        &path,
        format!(
            "#!/bin/sh
echo $$ > {pidfile}
exec sleep 600
",
            pidfile = pidfile.display()
        ),
    )
    .expect("the qemu stub script");
    make_executable(&path);
    path
}

/// Spawn the launcher (unlike `run_launcher`, which waits for its
/// exit) so the test can signal it mid-run.
fn spawn_launcher(
    launcher: &std::path::Path,
    virtiofsd: &std::path::Path,
    qemu: &std::path::Path,
) -> std::process::Child {
    let rootfs = stub_dir("rootfs");
    let stage = stub_dir("stage");
    Command::new(launcher)
        .arg("--rootfs")
        .arg(&rootfs)
        .arg("--kernel")
        .arg("/does/not/matter/bzImage")
        .arg("--ro-device")
        .arg(format!("stage-ro={}", stage.display()))
        .arg("--manifest")
        .arg(format!("{}/manifest", stage.display()))
        .arg("--")
        .arg("/bin/true")
        .env("MYSBX_MICROVM_QEMU_VIRTIOFSD", virtiofsd)
        .env("MYSBX_MICROVM_QEMU_QEMU", qemu)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the launcher runs")
}

unsafe extern "C" {
    fn kill(pid: i32, sig: i32) -> i32;
}

const SIGHUP: i32 = 1;
const SIGTERM: i32 = 15;
const SIGKILL: i32 = 9;

fn wait_pid_gone(pid: u32) {
    let deadline = Instant::now() + Duration::from_secs(2);
    while pid_alive(pid) {
        if Instant::now() > deadline {
            panic!("the stub daemon (pid {pid}) survived the launcher's teardown");
        }
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// A SIGTERM to the launcher itself: the handler sets the stop flag,
/// the wait loop forwards TERM to qemu, reaps it, and the run returns
/// 128+15 = 143 — with the Daemons guard killing virtiofsd and
/// sweeping the runtime dir (detach.md F1).
#[test]
fn a_sigterm_unwinds_through_the_daemons_guard() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sigterm");
    let virtiofsd = virtiofsd_stub(&dir);
    let qemu = qemu_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        &qemu,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    let qemu_pid = read_pid(&dir.join("qemu-stub.pid")).expect("qemu stub pid");
    unsafe {
        kill(child.id() as i32, SIGTERM);
    }
    let status = child.wait().expect("the launcher exits");
    // The launcher re-raises the caught signal after the guard ran, so
    // the parent sees a genuine signal death (the shell's 128+signum).
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&status),
        Some(SIGTERM),
        "the launcher dies by the caught signal"
    );
    wait_pid_gone(vfs_pid);
    wait_pid_gone(qemu_pid);
    assert!(no_runtime_dir(), "the runtime dir survived the signal");
}

/// The same unwind for SIGHUP (the terminal closing): the launcher
/// dies by the caught signal after the guard ran (detach.md F1).
#[test]
fn a_sighup_unwinds_through_the_daemons_guard() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sighup");
    let virtiofsd = virtiofsd_stub(&dir);
    let qemu = qemu_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        &qemu,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    unsafe {
        kill(child.id() as i32, SIGHUP);
    }
    let status = child.wait().expect("the launcher exits");
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&status),
        Some(SIGHUP),
        "the launcher dies by the caught signal"
    );
    wait_pid_gone(vfs_pid);
    assert!(no_runtime_dir(), "the runtime dir survived SIGHUP");
}

/// A SIGKILL to the launcher cannot run the guard: the child
/// `PR_SET_PDEATHSIG` armed at spawn must take the daemons with it
/// (detach.md F1 — the kernel-forced backstop).
#[test]
fn a_sigkilled_launcher_leaves_no_daemon_via_pdeathsig() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sigkill");
    let virtiofsd = virtiofsd_stub(&dir);
    let qemu = qemu_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-qemu")).as_path(),
        &virtiofsd,
        &qemu,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    let qemu_pid = read_pid(&dir.join("qemu-stub.pid")).expect("qemu stub pid");
    let launcher_pid = child.id();
    unsafe {
        kill(child.id() as i32, SIGKILL);
    }
    let _ = child.wait();
    wait_pid_gone(vfs_pid);
    wait_pid_gone(qemu_pid);
    // SIGKILL cannot run the guard: the runtime dir stays behind (the
    // test's own cleanup, so the neighbouring `no_runtime_dir`
    // assertion is not tripped by it).
    let _ = std::fs::remove_dir_all(
        std::env::temp_dir().join(format!("mysbx-microvm-qemu-{launcher_pid}")),
    );
}
