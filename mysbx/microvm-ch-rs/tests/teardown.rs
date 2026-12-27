// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! The teardown contract of the CH launcher (bd myconfig-1ct7, the
//! qemu twin's test adapted): cleanup lives in Daemons::drop —
//! kill the virtiofsd AND passt children, sweep the per-run
//! runtime dir — so the run path must NEVER process::exit inside
//! the guard's scope. These tests drive the REAL built launcher
//! with daemon STUBS (shell scripts that create the socket and
//! sleep) and a dead or stubbed CH: a failed run must return 125 AND
//! leave no runtime dir and no stub process behind. A real CH runs
//! in the live-validation runbook only.

use std::io::{BufRead, BufReader};
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::{Mutex, OnceLock};
use std::time::{Duration, Instant};

/// The tests each drive a REAL launcher whose runtime dir lives in
/// the SAME temp dir — the dir-sweep assertion is only sound when
/// no other launcher of this suite is mid-run, so the tests
/// serialize on this lock.
fn suite_lock() -> &'static Mutex<()> {
    static LOCK: OnceLock<Mutex<()>> = OnceLock::new();
    LOCK.get_or_init(|| Mutex::new(()))
}

const EXIT_SETUP: i32 = 125;

fn stub_dir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "mysbx-ch-teardown-test-{name}-{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).expect("the stub dir");
    dir
}

/// A stub that serves the socket flag it is handed, records its
/// pid and EXECs sleep — with exec, the recorded pid names the
/// exact process the launcher's Daemons::drop kills (pidfile
/// semantics mirror "did the drop reap its child"; a non-exec
/// stub would leave `sleep` as sh's child, which a single kill()
/// can never reach, bd myconfig-tjwy).
fn socket_stub(dir: &PathBuf, name: &str) -> PathBuf {
    let path = dir.join(format!("{name}-stub.sh"));
    let pidfile = dir.join(format!("{name}-stub.pid"));
    std::fs::write(
        &path,
        format!(
            "#!/bin/sh
# A stub daemon: create the socket named by --socket-path=... (or
# --socket=... for passt), record the pid, then serve (sleep)
# until killed — a process that OUTLIVES the launcher if the
# teardown is broken.
for a in \"$@\"; do
  case \"$a\" in
    --socket-path=*|--socket=*) s=${{a#*=}}; : > \"$s\" ;;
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
/// nix build sandbox has no `ps` on PATH (the qemu twin's own
/// finding), and /proc is the source `ps` would read anyway.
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

/// No runtime dir of the launcher's exact shape
/// (`mysbx-microvm-ch-<pid>`, digits only) may exist after a run
/// returned.
fn no_runtime_dir() -> bool {
    std::fs::read_dir(std::env::temp_dir())
        .map(|it| {
            it.filter_map(|e| e.ok())
                .filter(|e| {
                    let name = e.file_name();
                    let name = name.to_string_lossy();
                    match name.strip_prefix("mysbx-microvm-ch-") {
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
    passt: &std::path::Path,
    ch: &str,
) -> std::process::Output {
    run_launcher_with(&[], launcher, virtiofsd, passt, ch)
}

fn run_launcher_with(
    flags: &[&str],
    launcher: &std::path::Path,
    virtiofsd: &std::path::Path,
    passt: &std::path::Path,
    ch: &str,
) -> std::process::Output {
    let rootfs = stub_dir("rootfs");
    let stage = stub_dir("stage");
    Command::new(launcher)
        .args(flags)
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
        .env("MYSBX_MICROVM_CH_VIRTIOFSD", virtiofsd)
        .env("MYSBX_MICROVM_CH_PASST", passt)
        .env("MYSBX_MICROVM_CH_CH", ch)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .expect("the launcher runs")
}

/// A stub virtiofsd that never creates its socket: the readiness
/// wait must time out (100 × 10 ms), the run must REFUSE with 125,
/// and the already-spawned stubs plus the runtime dir must be gone
/// when the launcher returns.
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
# the sleeper.
exec sleep 600
",
    )
    .expect("the silent stub");
    make_executable(&virtiofsd);
    let passt = socket_stub(&dir, "passt");
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        "/does/not/matter/while-readiness-fails",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(stderr.contains("timed out waiting for the"), "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// A live stub daemon set and a DEAD CH pin: the spawn failure
/// happens with every daemon serving — the drop must still kill
/// them all and sweep the dir (the passt stub shares the socket
/// contract, so `--network shared` exercises its child slot too).
#[test]
fn a_ch_spawn_failure_kills_the_daemons_and_sweeps_the_dir() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("ch-dead-pin");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        "/does/not/exist/cloud-hypervisor",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("daemons ready"), "{stderr}");
    assert!(stderr.contains("cannot spawn cloud-hypervisor"), "{stderr}");
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the refusal");
}

/// The stub processes themselves: nothing the launcher spawned may
/// outlive it (the kill + reap is the drop's first half — a leak
/// here means the guard never ran). The passt stub is the witness:
/// it is the LAST child of the readiness phase, so its survival
/// would mean the whole kill loop skipped. The check reads the
/// stub's own pidfile straight from /proc. Serialized on the suite
/// lock like the other tests.
#[test]
fn no_stub_daemon_survives_a_failed_run() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("stub-survival");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let pidfile = dir.join("passt-stub.pid");
    // Negative control FIRST: spawn the stub directly, prove the
    // pidfile + /proc check can actually see a live stub — so the
    // assertion below cannot regress into another vacuous pass.
    let mut control = Command::new(&passt)
        .arg(format!("--socket={}", dir.join("control.sock").display()))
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
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        "/does/not/exist/cloud-hypervisor",
    );
    let pid = read_pid(&pidfile).expect("no stub recorded its pid — the fixture is broken");
    let deadline = Instant::now() + Duration::from_secs(2);
    while pid_alive(pid) {
        if Instant::now() > deadline {
            panic!("a passt stub (pid {pid}) survived the launcher's teardown");
        }
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// The sh lines of a stub CH whose guest panics: append CH's pvpanic
/// event (serde_json's pretty form) to the --event-monitor file.
const WRITE_PANIC_EVENT: &str = r#"for a in "$@"; do
  case "$a" in
    --event-monitor=path=*) ev=${a#--event-monitor=path=} ;;
  esac
done
printf '{\n  "source": "guest",\n  "event": "panic",\n  "properties": {\n    "event": "panic"\n  }\n}\n' >> "$ev"
"#;

/// The sh line of a stub CH whose guest init reports `exit 5` on the
/// `--serial=file=` 16550.
const WRITE_EXIT_LINE: &str = r#"for a in "$@"; do
  case "$a" in
    --serial=file=*) echo mysbx-exit:5 > "${a#--serial=file=}" ;;
  esac
done
"#;

/// Run the launcher against a stub CH with this sh body.
fn run_with_ch(name: &str, flags: &[&str], body: &str) -> std::process::Output {
    let dir = stub_dir(name);
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = dir.join("ch-stub.sh");
    std::fs::write(&ch, format!("#!/bin/sh\n{body}")).expect("the CH stub script");
    make_executable(&ch);
    run_launcher_with(
        flags,
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        ch.to_str().expect("a utf-8 stub path"),
    )
}

/// The run reported the guest panic exactly once and failed.
fn assert_panic_reported_once(output: &std::process::Output, killed: bool) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert_eq!(stderr.matches("the guest PANICKED").count(), 1, "{stderr}");
    assert_eq!(stderr.contains("killing the hung VM"), killed, "{stderr}");
    assert!(no_runtime_dir(), "the runtime dir survived the panic");
}

/// A panicked guest that never resets leaves CH running: the launcher
/// must kill it within seconds and report the panic. The stub dies by
/// the SIGTERM.
#[test]
fn a_guest_panic_kills_the_hung_vm_promptly() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    for flags in [&[][..], &["--exit-channel"][..]] {
        let started = Instant::now();
        // EXEC so the launcher's kill reaches the sleeper itself.
        let output = run_with_ch(
            "panic",
            flags,
            &format!("{WRITE_PANIC_EVENT}exec sleep 600\n"),
        );
        assert!(
            started.elapsed() < Duration::from_secs(30),
            "the hung VM was not killed promptly: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_panic_reported_once(&output, true);
    }
}

/// cloud-hypervisor exits 0 on SIGTERM: the kill of a panicked VM must
/// not turn that into a successful run.
#[test]
fn a_panicked_vmm_that_exits_cleanly_on_sigterm_is_a_failure() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    for flags in [&[][..], &["--exit-channel"][..]] {
        let output = run_with_ch(
            "panic-clean-term",
            flags,
            &format!(
                "sleep 600 >/dev/null 2>&1 &
trap \"kill $!; exit 0\" TERM
{WRITE_PANIC_EVENT}wait
"
            ),
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("cloud-hypervisor exited with 0"),
            "{stderr}"
        );
        assert_panic_reported_once(&output, true);
    }
}

/// `panic=-1` with `--guest-reset-action=exit-vmm`: CH exits 0 right
/// after the panic event, before the wait loop polls the event monitor.
#[test]
fn a_vmm_that_exits_zero_on_a_guest_panic_is_a_failure() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    for flags in [&[][..], &["--exit-channel"][..]] {
        let output = run_with_ch(
            "panic-exit-zero",
            flags,
            &format!("{WRITE_PANIC_EVENT}exit 0\n"),
        );
        assert_panic_reported_once(&output, false);
    }
}

/// A CH that needs longer than one event poll to exit on the reset is
/// not killed.
#[test]
fn a_vmm_that_exits_soon_after_a_guest_panic_is_not_killed() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let output = run_with_ch(
        "panic-exit-soon",
        &["--exit-channel"],
        &format!("{WRITE_PANIC_EVENT}sleep 1\nexit 0\n"),
    );
    assert_panic_reported_once(&output, false);
}

/// The payload finished before the guest panicked: its code wins.
#[test]
fn an_exit_line_wins_over_a_late_guest_panic() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let output = run_with_ch(
        "late-panic",
        &["--exit-channel"],
        &format!("{WRITE_EXIT_LINE}{WRITE_PANIC_EVENT}exit 0\n"),
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(5), "{stderr}");
}

/// A guest reboot ends CH with 0, no panic event and no exit line: the
/// run fails and names the reboot as a cause.
#[test]
fn a_guest_reset_without_an_exit_line_is_a_failure() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let output = run_with_ch("reset", &["--exit-channel"], "exit 0\n");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    assert!(stderr.contains("rebooted"), "{stderr}");
    assert!(!stderr.contains("PANICKED"), "{stderr}");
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
    let passt = socket_stub(&dir, "passt");
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        "/does/not/exist/cloud-hypervisor",
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("daemons ready"), "{stderr}");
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
    let passt = socket_stub(&dir, "passt");
    let output = run_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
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

/// A stub CH that records its pid and sleeps: the launcher's CH
/// child, so the tests can observe the wait loop and teardown.
fn ch_stub(dir: &PathBuf) -> PathBuf {
    let path = dir.join("ch-stub.sh");
    let pidfile = dir.join("ch-stub.pid");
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
    .expect("the CH stub script");
    make_executable(&path);
    path
}

/// A stub CH that only SIGKILL ends: an ignored disposition survives
/// exec, so the sleeper ignores SIGTERM too. The trap comes first — a
/// recorded pid or a panic event means SIGTERM is already ignored.
fn term_ignoring_ch_stub(dir: &PathBuf, guest_panics: bool) -> PathBuf {
    let path = dir.join("ch-stub.sh");
    let pidfile = dir.join("ch-stub.pid");
    std::fs::write(
        &path,
        format!(
            "#!/bin/sh
trap '' TERM
echo $$ > {pidfile}
{event}exec sleep 600
",
            pidfile = pidfile.display(),
            event = if guest_panics { WRITE_PANIC_EVENT } else { "" },
        ),
    )
    .expect("the TERM-ignoring CH stub script");
    make_executable(&path);
    path
}

/// Collect the launcher's output, but fail the test instead of
/// hanging it when the launcher does not exit within `limit`.
fn output_within(mut child: std::process::Child, limit: Duration) -> std::process::Output {
    let deadline = Instant::now() + limit;
    while child.try_wait().expect("the launcher's status").is_none() {
        if Instant::now() > deadline {
            let launcher_pid = child.id();
            let _ = child.kill();
            let output = child.wait_with_output().expect("the launcher's output");
            let _ = std::fs::remove_dir_all(
                std::env::temp_dir().join(format!("mysbx-microvm-ch-{launcher_pid}")),
            );
            panic!(
                "the launcher did not exit within {limit:?}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    child.wait_with_output().expect("the launcher's output")
}

/// Spawn the launcher (unlike `run_launcher`, which waits for its
/// exit) so the test can signal it mid-run.
fn spawn_launcher(
    launcher: &std::path::Path,
    virtiofsd: &std::path::Path,
    passt: &std::path::Path,
    ch: &std::path::Path,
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
        .env("MYSBX_MICROVM_CH_VIRTIOFSD", virtiofsd)
        .env("MYSBX_MICROVM_CH_PASST", passt)
        .env("MYSBX_MICROVM_CH_CH", ch)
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

/// The launcher's grace between SIGTERM and SIGKILL (`STOP_GRACE`).
const STOP_GRACE: Duration = Duration::from_secs(3);
/// The launcher's grace for a panicked guest to reset
/// (`PANIC_EXIT_GRACE`).
const PANIC_EXIT_GRACE: Duration = Duration::from_secs(2);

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
/// the wait loop forwards TERM to CH, reaps it, and the run returns
/// 128+15 = 143 — with the Daemons guard killing virtiofsd and
/// sweeping the runtime dir (detach.md F1).
#[test]
fn a_sigterm_unwinds_through_the_daemons_guard() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sigterm");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = ch_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    let passt_pid = read_pid(&dir.join("passt-stub.pid")).expect("passt stub pid");
    let ch_pid = read_pid(&dir.join("ch-stub.pid")).expect("ch stub pid");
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
    wait_pid_gone(passt_pid);
    wait_pid_gone(ch_pid);
    assert!(no_runtime_dir(), "the runtime dir survived the signal");
}

/// A CH that ignores SIGTERM after a guest panic: the launcher
/// escalates to SIGKILL after the grace, reaps it, and still reports
/// the panic.
#[test]
fn a_guest_panic_kills_a_vmm_that_ignores_sigterm() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("panic-ignores-term");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = term_ignoring_ch_stub(&dir, true);
    let started = Instant::now();
    let child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
    );
    let output = output_within(child, Duration::from_secs(20));
    let elapsed = started.elapsed();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("the guest PANICKED"), "{stderr}");
    assert_eq!(output.status.code(), Some(EXIT_SETUP), "{stderr}");
    // Printed only after a successful wait: the launcher reaped CH, not
    // PDEATHSIG.
    assert!(stderr.contains("cloud-hypervisor exited with"), "{stderr}");
    assert!(
        elapsed >= PANIC_EXIT_GRACE + STOP_GRACE,
        "CH died before the SIGKILL escalation ({elapsed:?}): {stderr}"
    );
    wait_pid_gone(read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid"));
    wait_pid_gone(read_pid(&dir.join("passt-stub.pid")).expect("passt stub pid"));
    wait_pid_gone(read_pid(&dir.join("ch-stub.pid")).expect("ch stub pid"));
    assert!(no_runtime_dir(), "the runtime dir survived the panic");
}

/// A CH that ignores the forwarded SIGTERM: the launcher escalates to
/// SIGKILL after the grace, reaps it, and dies by the caught signal.
#[test]
fn a_sigterm_kills_a_vmm_that_ignores_sigterm() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sigterm-ignores-term");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = term_ignoring_ch_stub(&dir, false);
    let child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    let passt_pid = read_pid(&dir.join("passt-stub.pid")).expect("passt stub pid");
    let ch_pid = read_pid(&dir.join("ch-stub.pid")).expect("ch stub pid");
    let signalled = Instant::now();
    unsafe {
        kill(child.id() as i32, SIGTERM);
    }
    let output = output_within(child, Duration::from_secs(20));
    let elapsed = signalled.elapsed();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&output.status),
        Some(SIGTERM),
        "the launcher dies by the caught signal: {stderr}"
    );
    assert!(stderr.contains("stopped by a signal after"), "{stderr}");
    assert!(
        elapsed >= STOP_GRACE,
        "CH died before the SIGKILL escalation ({elapsed:?}): {stderr}"
    );
    wait_pid_gone(vfs_pid);
    wait_pid_gone(passt_pid);
    wait_pid_gone(ch_pid);
    assert!(no_runtime_dir(), "the runtime dir survived the signal");
}

/// A SIGTERM to the launcher while it waits out the grace of a
/// panicked VM: the run still dies by the caught signal.
#[test]
fn a_sigterm_during_the_panic_kill_is_a_signal_death() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("panic-then-sigterm");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = term_ignoring_ch_stub(&dir, true);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
    );
    // The kill line marks the start of the grace: the signal after it
    // lands inside the grace.
    let mut stderr = BufReader::new(child.stderr.take().expect("the launcher's stderr"));
    let mut line = String::new();
    while !line.contains("killing the hung VM") {
        line.clear();
        let read = stderr.read_line(&mut line).expect("the launcher's stderr");
        assert_ne!(read, 0, "the launcher ended without reporting the panic");
    }
    unsafe {
        kill(child.id() as i32, SIGTERM);
    }
    let output = output_within(child, Duration::from_secs(20));
    assert_eq!(
        std::os::unix::process::ExitStatusExt::signal(&output.status),
        Some(SIGTERM),
        "the launcher dies by the caught signal"
    );
    wait_pid_gone(read_pid(&dir.join("ch-stub.pid")).expect("ch stub pid"));
    assert!(no_runtime_dir(), "the runtime dir survived the signal");
}

/// The same unwind for SIGHUP (the terminal closing): the launcher
/// dies by the caught signal after the guard ran (detach.md F1).
#[test]
fn a_sighup_unwinds_through_the_daemons_guard() {
    let _guard = suite_lock().lock().unwrap_or_else(|e| e.into_inner());
    let dir = stub_dir("sighup");
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = ch_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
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
    let virtiofsd = socket_stub(&dir, "virtiofsd");
    let passt = socket_stub(&dir, "passt");
    let ch = ch_stub(&dir);
    let mut child = spawn_launcher(
        PathBuf::from(env!("CARGO_BIN_EXE_mysbx-microvm-ch")).as_path(),
        &virtiofsd,
        &passt,
        &ch,
    );
    let vfs_pid = read_pid(&dir.join("virtiofsd-stub.pid")).expect("virtiofsd stub pid");
    let passt_pid = read_pid(&dir.join("passt-stub.pid")).expect("passt stub pid");
    let ch_pid = read_pid(&dir.join("ch-stub.pid")).expect("ch stub pid");
    let launcher_pid = child.id();
    unsafe {
        kill(child.id() as i32, SIGKILL);
    }
    let _ = child.wait();
    wait_pid_gone(vfs_pid);
    wait_pid_gone(passt_pid);
    wait_pid_gone(ch_pid);
    // SIGKILL cannot run the guard: the runtime dir stays behind (the
    // test's own cleanup, so the neighbouring `no_runtime_dir`
    // assertion is not tripped by it).
    let _ = std::fs::remove_dir_all(
        std::env::temp_dir().join(format!("mysbx-microvm-ch-{launcher_pid}")),
    );
}
