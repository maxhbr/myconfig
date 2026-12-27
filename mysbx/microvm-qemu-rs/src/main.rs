// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! mysbx-microvm-qemu — the qemu twin of the mysbx-krun launcher
//! (docs/design/backends.md D9, bd myconfig-kvq8).
//!
//! The argv contract is the krun launcher's verbatim (mysbx-rs
//! renders the SAME staged spec — flags, shares, manifest pointer,
//! `--` payload) plus the two qemu-only pieces:
//!
//! - `--kernel PATH` — the pinned bzImage libkrun would have
//!   bundled (MYSBX_MICROVM_QEMU_KERNEL of the wrapper).
//! - `--exit-channel` — arm the virtio-serial port the guest init
//!   reports the payload's exit code over (libkrun gets the code
//!   from krun_start_enter; a stock qemu guest PANICS on PID-1
//!   exit, so the code rides out of band — the init writes it to
//!   the port named mysbx-exit, resolved through sysfs because the
//!   friendly /dev/virtio-ports/<name> spelling is a udev symlink
//!   the static-busybox guest never has, bd myconfig-dnmk — before
//!   powering off).
//!
//! What the launcher DOES (the builders.nix chain, rootless):
//!
//! 1. one virtiofsd per device (the root INCLUDED — qemu has no
//!    in-process virtiofs server): `--sandbox none --cache=auto
//!    [--readonly]`, socket in a per-run temp dir
//! 2. wait for every socket (qemu exits if a chardev socket is
//!    dead)
//! 3. write the manifest records into the ro stage dir's slot
//! 4. exec qemu-system-x86_64: -M microvm,accel=kvm:tcg, the
//!    kernel + `-append` cmdline (kernel params, the manifest
//!    pointer; the payload argv rides the MANIFEST's argv records
//!    — the stock kernel's `--` cmdline split is lossy, so a
//!    manifest-bearing run keeps the cmdline payload-free, bd
//!    myconfig-hq7k), one
//!    `-chardev socket` + `-device vhost-user-fs-pci` per device,
//!    the SLiRP `-netdev user` when `--network shared` (the qemu
//!    tier's model), the exit-channel virtserialport
//! 5. wait for qemu, read the exit code off the channel, kill the
//!    daemons, propagate the code
//!
//! The binaries are PINNED (no PATH fallback — the run path's own
//! rule): MYSBX_MICROVM_QEMU_VIRTIOFSD and MYSBX_MICROVM_QEMU_QEMU
//! name absolute paths, set by the nix wrapper
//! (nix/microvm-qemu-launcher.nix). A missing pin is a 125 with a
//! diagnosis, never a silent PATH guess.
//!
//! Zero dependencies by design: the VMM and its daemons are separate
//! PROCESSES invoked by absolute paths — no crates, no dlopen. The raw
//! `extern "C"` surface is the fd-ceiling raise (setrlimit(2), the krun
//! launcher's twin, bd myconfig-qq3i), the signal handlers and the
//! `PR_SET_PDEATHSIG` child pin (detach.md F1).

use std::collections::VecDeque;
use std::io::{BufRead, BufReader};
use std::os::unix::net::UnixStream;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicBool, AtomicI32, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

// The fd ceiling of the virtiofsd children (bd myconfig-qq3i, the
// krun raise's twin): virtiofsd keeps one fd per guest-visited
// inode, so a closure-heavy build inside the guest exhausts the
// INHERITED soft nofile long before the guest kernel's own limits.
// The children run under the launcher's limits, so the raise here
// covers them. Zero dependencies by design, so the raw setrlimit(2)
// surface is declared like the krun launcher's: rlimit is
// { cur, max }, both u64.
const RLIMIT_NOFILE: std::ffi::c_int = 7;
const RLIM_INFINITY: u64 = u64::MAX;

#[repr(C)]
struct Rlimit {
    cur: u64,
    max: u64,
}

unsafe extern "C" {
    fn getrlimit(resource: std::ffi::c_int, rlim: *mut Rlimit) -> std::ffi::c_int;
    fn setrlimit(resource: std::ffi::c_int, rlim: *const Rlimit) -> std::ffi::c_int;
    fn signal(signum: std::ffi::c_int, handler: usize) -> usize;
    fn kill(pid: i32, sig: i32) -> std::ffi::c_int;
    fn prctl(option: std::ffi::c_int, ...) -> std::ffi::c_int;
    fn getppid() -> i32;
    fn getpid() -> i32;
}

const SIGHUP: i32 = 1;
const SIGINT: i32 = 2;
const SIGKILL: i32 = 9;
const SIGTERM: i32 = 15;
/// `SIG_DFL`, the default disposition.
const SIG_DFL: usize = 0;
/// `prctl(2)`'s option: the signal delivered to a child when its
/// parent dies.
const PR_SET_PDEATHSIG: i32 = 1;
/// How long a caught stop signal waits for the VMM to exit before
/// escalating to SIGKILL.
const STOP_GRACE: Duration = Duration::from_secs(3);

/// The signal the launcher caught (0 while none): the handler only
/// records it (async-signal-safe) — the wait loop reacts, so the
/// cleanup stays on the normal path through `Daemons::drop`
/// (detach.md F1).
static STOP_SIGNAL: AtomicI32 = AtomicI32::new(0);
/// Whether the run actually took the stop path (the wait loop saw the
/// flag); a signal that lands after a normal VMM exit must not turn
/// that exit into a signal death.
static STOP_TAKEN: AtomicBool = AtomicBool::new(false);

extern "C" fn on_stop_signal(sig: i32) {
    // Keep the FIRST signal: an operator's escalation must not
    // rename the cause.
    let _ = STOP_SIGNAL.compare_exchange(0, sig, Ordering::SeqCst, Ordering::SeqCst);
}

/// Install TERM/INT/HUP handlers before any daemon is spawned, so a
/// killed launcher still tears its daemons down (detach.md F1).
fn install_signal_handlers() {
    let handler = on_stop_signal as *const () as usize;
    for (sig, name) in [(SIGHUP, "HUP"), (SIGINT, "INT"), (SIGTERM, "TERM")] {
        let previous = unsafe { signal(sig, handler) };
        if previous == usize::MAX {
            eprintln!("mysbx-microvm-qemu: WARNING: cannot install the SIG{name} handler");
        }
    }
}

/// The caught stop signal, or 0.
fn stop_signal() -> i32 {
    STOP_SIGNAL.load(Ordering::SeqCst)
}

/// Die by the signal the run caught: after `run()` returned (the
/// `Daemons` guard already dropped) the default disposition is
/// restored and the signal re-raised, so the parent sees a genuine
/// signal death rather than a normal exit with a made-up code.
fn die_by_caught_signal() -> ! {
    let sig = stop_signal();
    if sig != 0 {
        unsafe {
            signal(sig, SIG_DFL);
            kill(getpid(), sig);
        }
    }
    std::process::exit(EXIT_SETUP)
}

/// Arm `prctl(PR_SET_PDEATHSIG, SIGKILL)` on a child: the daemon dies
/// with the launcher even when the launcher is killed outright
/// (detach.md F1). The expected parent is captured before the fork
/// (the closure runs in the child and cannot re-derive it) and
/// re-checked after arming for the canonical fork race.
unsafe fn die_with_parent(expected_parent: u32) -> std::io::Result<()> {
    if prctl(PR_SET_PDEATHSIG, SIGKILL as i64) != 0 {
        return Err(std::io::Error::last_os_error());
    }
    if getppid() != expected_parent as i32 {
        return Err(std::io::Error::other(
            "the spawning process died before the child could pin itself to it",
        ));
    }
    Ok(())
}

/// Pin `cmd`'s child to this process with `PR_SET_PDEATHSIG` and
/// restore the default dispositions in it: dispositions cross
/// `fork()` until `exec()`, and the launcher's handlers in the child
/// would swallow a signal arriving in that window.
fn pin_to_parent(cmd: &mut Command) {
    use std::os::unix::process::CommandExt;
    let parent = std::process::id();
    unsafe {
        cmd.pre_exec(move || {
            signal(SIGHUP, SIG_DFL);
            signal(SIGINT, SIG_DFL);
            signal(SIGTERM, SIG_DFL);
            die_with_parent(parent)
        });
    }
}

/// Wait for a child while observing the launcher's stop signals: on
/// TERM/INT/HUP the VMM gets SIGTERM, the bounded grace, then
/// SIGKILL, and the wait returns after reaping it so `Daemons::drop`
/// runs.
fn wait_observing_stop(child: &mut Child) -> std::io::Result<std::process::ExitStatus> {
    loop {
        if let Some(status) = child.try_wait()? {
            return Ok(status);
        }
        if stop_signal() != 0 {
            STOP_TAKEN.store(true, Ordering::SeqCst);
            unsafe {
                kill(child.id() as i32, SIGTERM);
            }
            let deadline = Instant::now() + STOP_GRACE;
            loop {
                if let Some(status) = child.try_wait()? {
                    return Ok(status);
                }
                if Instant::now() >= deadline {
                    break;
                }
                std::thread::sleep(Duration::from_millis(20));
            }
            let _ = child.kill();
            return child.wait();
        }
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// Abort a setup phase when a stop signal already arrived (a signal
/// during daemon setup must not launch the VMM): the run returns to
/// the guard, then `main` re-raises the signal.
fn stop_requested_during_setup() -> Option<i32> {
    if stop_signal() == 0 {
        return None;
    }
    STOP_TAKEN.store(true, Ordering::SeqCst);
    Some(EXIT_SETUP)
}

/// Whether the run ended through a caught stop signal.
fn stop_was_taken() -> bool {
    STOP_TAKEN.load(Ordering::SeqCst)
}

/// The fd-ceiling raise (the krun launcher's raise_nofile twin):
/// hard first (the soft cannot exceed it), then the soft,
/// best-effort — a constrained session keeps its own ceiling and
/// the soft then goes to THAT, every refusal is a WARNING, the run
/// never dies over limits. Returns the (soft, hard) pair that
/// stands after the attempt.
fn raise_nofile() -> (u64, u64) {
    unsafe {
        let mut rlim = Rlimit { cur: 0, max: 0 };
        if getrlimit(RLIMIT_NOFILE, &mut rlim) != 0 {
            return (0, 0);
        }
        let hard_before = rlim.max;
        if rlim.max < RLIM_INFINITY {
            rlim.max = RLIM_INFINITY;
            if setrlimit(RLIMIT_NOFILE, &rlim) != 0 {
                rlim.max = hard_before; // the raise failed; keep what stands
                eprintln!(
                    "mysbx-microvm-qemu: WARNING: cannot raise the hard fd limit to infinity (keeping {hard_before})"
                );
            }
        }
        // re-read after the hard attempt so the soft raise uses
        // whatever ceiling actually stands
        if getrlimit(RLIMIT_NOFILE, &mut rlim) != 0 {
            return (0, 0);
        }
        if rlim.cur < rlim.max {
            let soft_before = rlim.cur;
            rlim.cur = rlim.max;
            if setrlimit(RLIMIT_NOFILE, &rlim) != 0 {
                rlim.cur = soft_before;
                eprintln!(
                    "mysbx-microvm-qemu: WARNING: cannot raise the soft fd limit (keeping {soft_before})"
                );
            }
        }
        (rlim.cur, rlim.max)
    }
}

const NOFILE_FLOOR: u64 = 65536;

/// The raise's gate (the krun launcher's ensure_nofile twin): a
/// RETURN, not an exit — run() owns the Daemons guard, and this fires
/// BEFORE any daemon was spawned, so a plain return unwinds the same
/// way the krun launcher's early exit does. Prints the standing pair
/// so a live wedge can name the ceiling the run actually got, and
/// refuses below the floor — a low ceiling guarantees the wedge
/// (virtiofsd pins one fd per guest-visited inode, bd myconfig-qq3i),
/// refusing it makes the cause diagnosable at launch instead of
/// mid-session.
fn ensure_nofile(soft: u64, hard: u64) -> bool {
    eprintln!("mysbx-microvm-qemu: fd ceiling soft={soft} hard={hard}");
    if soft < NOFILE_FLOOR || hard < NOFILE_FLOOR {
        eprintln!(
            "mysbx-microvm-qemu: the fd ceiling after the raise is below {NOFILE_FLOOR} — virtiofsd \
             keeps one fd per guest-visited inode, so a closure-heavy build WILL wedge the \
             guest store on it. Check the session's RLIMIT_NOFILE (systemd LimitNOFILE / \
             myconfig.ai.dev.mysbx.microvm-qemu.userNofileLimit)"
        );
        return false;
    }
    true
}

const EXIT_SETUP: i32 = 125;

/// The device tag of the read-only ROOT (the init mounts it as the
/// real root before anything else) — the krun launcher's constant,
/// shared verbatim.
const FS_ROOT_TAG: &str = "/dev/root";

/// The manifest's SLOT inside the ro stage device (a fixed name —
/// the init reads it at a known path once stage-ro is mounted).
const MANIFEST_SLOT: &str = "manifest";

/// The exit-channel chardev/port ids (a stable guest contract —
/// the init opens the port named mysbx-exit — resolved through
/// sysfs, since /dev/virtio-ports/<name> is a udev symlink the
/// static-busybox guest never has, bd myconfig-dnmk).
const EXIT_CHARDEV: &str = "exitchan";
const EXIT_PORT: &str = "mysbx-exit";

/// The scratch disk's BLOCK id (the guest init finds the device by
/// it, bd myconfig-dak.7 — the same fixed name the krun launcher
/// attaches with krun_add_disk2).
const SCRATCH_DRIVE_ID: &str = "scratch";

/// The guest-own nix store disk's BLOCK id (docs/design/
/// guest-store.md — the same fixed name the krun launcher attaches
/// with krun_add_disk2). The drive is READ-ONLY: QEMU negotiates
/// the write protection down to the virtio config (VIRTIO_BLK_F_RO)
/// and the guest kernel marks the device ro — how the init tells it
/// from the WRITABLE scratch.
const STORE_DRIVE_ID: &str = "nixstore";

/// The per-run dir the virtiofsd sockets and the exit-channel
/// socket live in (the builders.nix chain runs from ONE cwd — the
/// same isolation here: one dir per launcher pid, swept at exit).
fn runtime_dir() -> PathBuf {
    std::env::temp_dir().join(format!("mysbx-microvm-qemu-{}", std::process::id()))
}

// ---------------------------------------------------------------------------
// The flag grammar: krun-rs's verbatim, plus --kernel and
// --exit-channel. The parse is a PURE function over an iterator of
// Strings — unit-tested below without touching the environment.
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq)]
struct Device {
    tag: String,
    host_dir: PathBuf,
    read_only: bool,
}

#[derive(Debug, Clone, PartialEq)]
struct Share {
    tag: String,
    slot: String,
    dest: String,
}

#[derive(Debug, Clone, PartialEq)]
struct OverlayFile {
    fs_tag: String,
    path: String,
    mode: u32,
    data: Vec<u8>,
}

/// The run's network mode (the tri-state of bd myconfig-krab over
/// the original bool): `Shared` keeps the plain SLiRP user netdev,
/// `None` attaches no NIC at all, `Restricted` is the proxy-only
/// channel — SLiRP `restrict=on` plus ONE `guestfwd` of the model
/// port onto the host relay.
#[derive(Debug, Clone, PartialEq)]
enum Network {
    Shared,
    None,
    /// The `--egress-port`/`--egress-socket` pair, filled in by the
    /// post-parse validation (the flags may arrive in any order).
    Restricted(Option<Egress>),
}

/// The restricted netdev's one forward (bd myconfig-krab): the
/// guest-visible port on the FIXED SLiRP gateway (the guest dials
/// `10.0.2.2:<port>`, the address the baked endpoint URLs already
/// carry on this backend) and the HOST-side socket of the per-run
/// egress broker — the relay (below) connects it for every guest
/// connection.
#[derive(Debug, Clone, PartialEq)]
struct Egress {
    port: u16,
    socket: PathBuf,
}

/// The relay binary qemu's libslirp `fork_exec` execs per guest
/// connection (the `guestfwd=…-cmd:` half of the netdev string).
/// PINNED, no PATH fallback — the run path's own rule: the
/// mysbx wrapper sets it from the SAME crate closure the bwrap
/// channel's relay pin uses (`MYSBX_EGRESS_RELAY`), so both
/// channels always name one build. A missing pin is a 125 with a
/// diagnosis, never a silent guess that would render a netdev
/// whose first guest connection dies ENOENT.
fn egress_relay_bin() -> PathBuf {
    std::env::var_os("MYSBX_MICROVM_QEMU_EGRESS_RELAY")
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            eprintln!(
                "mysbx-microvm-qemu: --network restricted needs the egress relay \
                 (MYSBX_MICROVM_QEMU_EGRESS_RELAY), but this build pinned none"
            );
            std::process::exit(125);
        })
}

/// The comma-free guarantee for the `guestfwd` option value: qemu
/// splits netdev options on commas, so a path with a comma would
/// silently truncate the mapping. Whitespace is fine (libslirp's
/// `g_shell_parse_argv` splits the value like a shell), but a
/// path the builder never quotes is safer rejected than guessed.
fn egress_option_safe(path: &Path, what: &str) -> Result<(), String> {
    let text = path.to_string_lossy();
    if text.contains(',') {
        Err(format!("--egress-{what} path `{text}` contains a comma — qemu's netdev option parser would split it"))
    } else if text.split_whitespace().count() != 1 {
        Err(format!(
            "--egress-{what} path `{text}` contains whitespace — the guestfwd argv split would misread it"
        ))
    } else {
        Ok(())
    }
}

#[derive(Debug, Clone, PartialEq)]
struct Config {
    cpus: u8,
    ram_mib: u32,
    rootfs: PathBuf,
    kernel: PathBuf,
    exit_channel: bool,
    /// The nested-virtualization opt-in (docs/design/config.md D27):
    /// `-cpu host` + `accel=kvm` ONLY, so the guest gets VMX/SVM and
    /// `/dev/kvm` — VMs can be developed inside the sandbox. Off by
    /// default: nested VMX widens the host KVM attack surface and
    /// `-cpu host` exposes the host CPU model.
    nested_virt: bool,
    verbose: bool,
    init: Option<String>,
    devices: Vec<Device>,
    shares: Vec<Share>,
    env: Vec<(String, String)>,
    overlays: Vec<OverlayFile>,
    manifest: Option<PathBuf>,
    network: Network,
    workdir: PathBuf,
    scratch: Option<PathBuf>,
    store_disk: Option<PathBuf>,
    payload: Vec<String>,
}

fn usage() -> ! {
    eprintln!(
        "usage: mysbx-microvm-qemu [--cpus N] [--ram MIB] [--verbose] --rootfs DIR \
         --kernel BZIMAGE [--exit-channel] [--nested-virt] [--init PATH] \
         [--ro-device TAG=DIR] [--rw-device TAG=DIR] \
         [--ro-share TAG:SLOT@DEST] [--rw-share TAG:SLOT@DEST] \
         [--manifest FILE] [--network shared|none|restricted \
          (--egress-port PORT --egress-socket PATH)] \
         [--scratch FILE] [--store-disk FILE] [--env K=V]... \
         [--krun-overlay TAG@PATH:MODE:B64]... [--chdir DIR] -- CMD [ARGS...]"
    );
    std::process::exit(2);
}

/// Parse `TAG=DIR` (a device flag's value).
fn add_device(cfg: &mut Config, value: &str, read_only: bool) -> Result<(), String> {
    let Some((tag, dir)) = value.split_once('=') else {
        return Err(format!("device `{value}` is not TAG=DIR"));
    };
    if tag.is_empty() || dir.is_empty() {
        return Err(format!("device `{value}` has an empty tag or dir"));
    }
    cfg.devices.push(Device {
        tag: tag.to_owned(),
        host_dir: PathBuf::from(dir),
        read_only,
    });
    Ok(())
}

/// Parse `TAG:SLOT@DEST` (a share flag's value).
fn add_share(cfg: &mut Config, value: &str, read_only: bool) -> Result<(), String> {
    let Some((tag, rest)) = value.split_once(':') else {
        return Err(format!("share `{value}` is not TAG:SLOT@DEST"));
    };
    let Some((slot, dest)) = rest.split_once('@') else {
        return Err(format!("share `{value}` is not TAG:SLOT@DEST"));
    };
    if tag.is_empty() || slot.is_empty() || dest.is_empty() {
        return Err(format!("share `{value}` has an empty tag, slot or dest"));
    }
    cfg.shares.push(Share {
        tag: tag.to_owned(),
        slot: slot.to_owned(),
        dest: dest.to_owned(),
    });
    // The DEVICE carries the mode (a share is exactly as writable
    // as its device — the krun-rs rule); the flag spelling only
    // selects the parser arm.
    let _ = read_only;
    Ok(())
}

fn add_overlay(cfg: &mut Config, value: &str) -> Result<(), String> {
    // TAG@PATH:MODE:B64 — the krun launcher's encoding verbatim.
    let Some((fs_tag, rest)) = value.split_once('@') else {
        return Err(format!("overlay `{value}` is not TAG@PATH:MODE:B64"));
    };
    let Some((path, rest)) = rest.split_once(':') else {
        return Err(format!("overlay `{value}` is not TAG@PATH:MODE:B64"));
    };
    let Some((mode, b64)) = rest.split_once(':') else {
        return Err(format!("overlay `{value}` is not TAG@PATH:MODE:B64"));
    };
    let Ok(mode) = u32::from_str_radix(mode, 8) else {
        return Err(format!("overlay `{value}`: mode `{mode}` is not octal"));
    };
    let data = unb64(b64)?;
    cfg.overlays.push(OverlayFile {
        fs_tag: fs_tag.to_owned(),
        path: path.to_owned(),
        mode,
        data,
    });
    Ok(())
}

fn parse_args_result(mut args: impl Iterator<Item = String>) -> Result<Config, String> {
    let mut cfg = Config {
        cpus: 2,
        ram_mib: 2048,
        rootfs: PathBuf::new(),
        kernel: PathBuf::new(),
        exit_channel: false,
        nested_virt: false,
        verbose: false,
        init: None,
        devices: Vec::new(),
        shares: Vec::new(),
        env: Vec::new(),
        overlays: Vec::new(),
        manifest: None,
        network: Network::Shared,
        workdir: PathBuf::from("/"),
        scratch: None,
        store_disk: None,
        payload: Vec::new(),
    };
    // The `--` split first: everything after it is the payload, never
    // a flag — the same rule krun-rs applies.
    let payload: Vec<String>;
    let mut egress_port: Option<u16> = None;
    let mut egress_socket: Option<PathBuf> = None;
    loop {
        match args.next() {
            None => return Err("no `--` and no payload".to_owned()),
            Some(a) if a == "--" => {
                payload = args.collect();
                break;
            }
            Some(a) => {
                let mut value_of = |flag: &str| -> Result<String, String> {
                    if a != flag {
                        return Err(format!("internal: expected {flag}, got {a}"));
                    }
                    args.next().ok_or_else(|| format!("{flag} needs a value"))
                };
                let _ = &mut value_of;
                match a.as_str() {
                    "--cpus" => {
                        let v = value_of("--cpus")?;
                        cfg.cpus = v
                            .parse()
                            .map_err(|_| format!("--cpus `{v}` is not a number"))?;
                    }
                    "--ram" => {
                        let v = value_of("--ram")?;
                        cfg.ram_mib = v
                            .parse()
                            .map_err(|_| format!("--ram `{v}` is not a number"))?;
                    }
                    "--verbose" => cfg.verbose = true,
                    "--rootfs" => cfg.rootfs = PathBuf::from(value_of("--rootfs")?),
                    "--kernel" => cfg.kernel = PathBuf::from(value_of("--kernel")?),
                    "--exit-channel" => cfg.exit_channel = true,
                    "--nested-virt" => cfg.nested_virt = true,
                    "--init" => cfg.init = Some(value_of("--init")?),
                    "--ro-device" => add_device(&mut cfg, &value_of("--ro-device")?, true)?,
                    "--rw-device" => add_device(&mut cfg, &value_of("--rw-device")?, false)?,
                    "--ro-share" => add_share(&mut cfg, &value_of("--ro-share")?, true)?,
                    "--rw-share" => add_share(&mut cfg, &value_of("--rw-share")?, false)?,
                    "--env" => {
                        let v = value_of("--env")?;
                        let Some((k, val)) = v.split_once('=') else {
                            return Err(format!("--env `{v}` is not K=V"));
                        };
                        cfg.env.push((k.to_owned(), val.to_owned()));
                    }
                    "--krun-overlay" => add_overlay(&mut cfg, &value_of("--krun-overlay")?)?,
                    "--manifest" => cfg.manifest = Some(PathBuf::from(value_of("--manifest")?)),
                    "--network" => match value_of("--network")?.as_str() {
                        "shared" => cfg.network = Network::Shared,
                        "none" => cfg.network = Network::None,
                        // The proxy-only channel (bd myconfig-krab): the
                        // port the guest dials on the SLiRP gateway and
                        // the broker's socket land on the FLAG PAIR
                        // below (`--egress-port`/`--egress-socket`),
                        // which must accompany it — validated after the
                        // argv is fully parsed.
                        "restricted" => cfg.network = Network::Restricted(None),
                        other => {
                            return Err(format!(
                                "--network `{other}` is not shared|none|restricted"
                            ))
                        }
                    },
                    "--egress-port" => {
                        let v = value_of("--egress-port")?;
                        egress_port = Some(
                            v.parse()
                                .map_err(|_| format!("--egress-port `{v}` is not a number"))?,
                        );
                    }
                    "--egress-socket" => {
                        egress_socket = Some(PathBuf::from(value_of("--egress-socket")?));
                    }
                    "--scratch" => cfg.scratch = Some(PathBuf::from(value_of("--scratch")?)),
                    "--store-disk" => {
                        cfg.store_disk = Some(PathBuf::from(value_of("--store-disk")?))
                    }
                    "--chdir" => cfg.workdir = PathBuf::from(value_of("--chdir")?),
                    other => return Err(format!("unknown argument `{other}`")),
                }
            }
        }
    }
    if cfg.rootfs.as_os_str().is_empty() {
        return Err("no --rootfs".to_owned());
    }
    // The restricted channel's pair must be total (bd myconfig-krab):
    // a restricted netdev without the port or the socket has no
    // forward to render — and a stray pair without `restricted`
    // is argv noise the launcher never honors, refused like any
    // other unknown combination. The paths are comma-free and
    // whitespace-free or the run is refused (qemu splits netdev
    // options on commas; libslirp splits the `-cmd:` value like a
    // shell — a path that could shift the argv would silently
    // miswire the fence).
    match (&mut cfg.network, egress_port, egress_socket) {
        (Network::Restricted(slot), Some(port), Some(socket)) => {
            egress_option_safe(&socket, "socket")?;
            let relay = egress_relay_bin();
            egress_option_safe(&relay, "relay")?;
            *slot = Some(Egress { port, socket });
        }
        (Network::Restricted(_), _, _) => {
            return Err(
                "--network restricted needs --egress-port <port> and --egress-socket <path>"
                    .to_owned(),
            );
        }
        (_, Some(_), _) | (_, _, Some(_)) => {
            return Err("--egress-port/--egress-socket need --network restricted".to_owned());
        }
        _ => {}
    }
    if cfg.kernel.as_os_str().is_empty() {
        return Err("no --kernel".to_owned());
    }
    if payload.is_empty() {
        return Err("no payload after `--`".to_owned());
    }
    cfg.payload = payload;
    Ok(cfg)
}

// The base64 of the overlay values (std RFC 4648, with padding —
// the krun-rs encoding verbatim, so the spec builder's records
// decode identically).
const B64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

fn b64(data: &[u8]) -> String {
    let mut out = String::with_capacity(data.len().div_ceil(3) * 4);
    for chunk in data.chunks(3) {
        let b = [
            chunk[0],
            chunk.get(1).copied().unwrap_or(0),
            chunk.get(2).copied().unwrap_or(0),
        ];
        out.push(B64[(b[0] >> 2) as usize] as char);
        out.push(B64[(((b[0] & 0x03) << 4) | (b[1] >> 4)) as usize] as char);
        out.push(if chunk.len() > 1 {
            B64[(((b[1] & 0x0f) << 2) | (b[2] >> 6)) as usize] as char
        } else {
            '='
        });
        out.push(if chunk.len() > 2 {
            B64[(b[2] & 0x3f) as usize] as char
        } else {
            '='
        });
    }
    out
}

fn unb64(text: &str) -> Result<Vec<u8>, String> {
    let mut vals = Vec::with_capacity(text.len());
    for (i, c) in text.chars().enumerate() {
        if c == '=' {
            break;
        }
        let v = B64
            .iter()
            .position(|&b| b as char == c)
            .ok_or_else(|| format!("base64 byte {i} (`{c}`) is not valid"))?;
        vals.push(v as u8);
    }
    let mut out = Vec::with_capacity(vals.len() * 3 / 4 + 3);
    for chunk in vals.chunks(4) {
        match chunk.len() {
            4 => {
                out.push((chunk[0] << 2) | (chunk[1] >> 4));
                out.push((chunk[1] << 4) | (chunk[2] >> 2));
                out.push((chunk[2] << 6) | chunk[3]);
            }
            3 => {
                out.push((chunk[0] << 2) | (chunk[1] >> 4));
                out.push((chunk[1] << 4) | (chunk[2] >> 2));
            }
            2 => {
                out.push((chunk[0] << 2) | (chunk[1] >> 4));
            }
            _ => return Err("base64 tail is too short".to_owned()),
        }
    }
    Ok(out)
}

/// The manifest records (env/argv/share/chdir, tab-separated,
/// base64 values) — the krun launcher's `manifest_text` plus the
/// one record the qemu bridge adds: the payload argv. The stock
/// kernel's `--` split is LOSSY (init/main.c next_arg
/// whitespace-splits, an `=`-token lands in INIT'S ENVP via
/// repair_env_string, MAX_INIT_ARGS caps the vector at 31), so
/// the cmdline carries NO payload whenever a manifest exists —
/// the argv rides the manifest losslessly instead (bd
/// myconfig-hq7k). One `argv <index> <base64>` record per token,
/// indices 0.. ascending; the init validates the running count
/// against each index, so a truncated or reordered manifest is a
/// diagnosis, never a mangled payload.
fn manifest_text(cfg: &Config) -> String {
    let mut lines = String::new();
    for (k, v) in &cfg.env {
        lines.push_str(&format!("env\t{k}\t{}\n", b64(v.as_bytes())));
    }
    for (i, arg) in cfg.payload.iter().enumerate() {
        lines.push_str(&format!("argv\t{i}\t{}\n", b64(arg.as_bytes())));
    }
    for s in &cfg.shares {
        let mode = cfg
            .devices
            .iter()
            .find(|d| d.tag == s.tag)
            .map(|d| if d.read_only { "ro" } else { "rw" })
            .unwrap_or("rw");
        lines.push_str(&format!(
            "share\t{}\t{}\t{}\t{}\n",
            s.tag, s.slot, s.dest, mode
        ));
    }
    if cfg.workdir.as_os_str() != "/" {
        lines.push_str(&format!(
            "chdir\t{}\n",
            b64(&cfg.workdir.to_string_lossy().into_owned().into_bytes())
        ));
    }
    lines
}

// ---------------------------------------------------------------------------
// The argv synthesis — PURE functions over the config, unit-tested
// below. No environment reads, no fs touches.
// ---------------------------------------------------------------------------

/// One virtiofsd per device, root included: `--sandbox none` (the
/// builders.nix chain — rootless, the daemon re-exports only what
/// the invoking user can already reach), `--cache=auto`, and
/// `--readonly` for ro devices (the SERVER enforces the mode, not
/// the guest kernel — the krun root flag's own semantics).
fn virtiofsd_argv(bin: &Path, socket: &Path, device: &Device) -> Vec<String> {
    let mut argv = vec![
        bin.to_string_lossy().into_owned(),
        format!("--socket-path={}", socket.display()),
        format!("--shared-dir={}", device.host_dir.display()),
        "--sandbox=none".to_owned(),
        "--cache=auto".to_owned(),
    ];
    if device.read_only {
        argv.push("--readonly".to_owned());
    }
    argv
}

/// The guest kernel cmdline: `reboot=t panic=-1` (PID-1 exit
/// panics; -1 + `-no-reboot` makes qemu EXIT on it — the teardown
/// path), the manifest pointer (`mysbx.manifest=TAG:SLOT` — the
/// init's cmdline fallback reads it when its environment carries
/// no pointer, the backend-agnostic bridge), and — ONLY on a
/// manifest-less debug run — the payload argv behind ` -- `.
/// With a manifest the cmdline carries NO payload at all: the
/// kernel's `--` split is lossy (whitespace-split, `=`-tokens to
/// envp, MAX_INIT_ARGS=31), so the argv rides the manifest's
/// records losslessly instead (bd myconfig-hq7k) and the kernel
/// execs the init with no args beyond init= itself.
fn kernel_cmdline(cfg: &Config) -> String {
    // root=/dev/root: the kernel mounts the virtiofs tag FS_ROOT_TAG
    // ("/dev/root") as the root fs itself — libkrun's own contract,
    // which the SHARED init relies on (it never mounts the root).
    // NO rootwait: init/do_mounts.c wait_for_root loops on
    // early_lookup_bdev, which is BLOCK-ONLY (block/early-lookup.c
    // — a virtiofs tag never becomes a block device, so rootwait
    // would hang the boot forever "Waiting for root device
    // /dev/root"). rootfstype=virtiofs stays: the mount_root
    // case-0 arm reaches mount_nodev_root only when root_fs_names
    // is set (bd myconfig-7scm).
    let mut params = String::from("root=/dev/root rootfstype=virtiofs reboot=t panic=-1");
    // console=ttyS0 (bd myconfig-mbib): the kernel's console goes
    // to the ISA serial device — the -serial mon:stdio backend
    // wires it to the caller's stdio, so the boot log, the init's
    // step trace and the payload's stdio all reach the caller.
    params.push_str(" console=ttyS0");
    if let Some(manifest) = &cfg.manifest {
        // The pointer's TAG:SLOT spelling matches
        // MYSBX_VM_MANIFEST's.
        let tag = "stage-ro";
        let _ = manifest; // the file is host-side; the pointer is fixed
        params.push_str(&format!(" mysbx.manifest={tag}:{MANIFEST_SLOT}"));
    }
    if cfg.exit_channel {
        // The init arms its side of the virtio-serial port by this
        // param alone (the env route is libkrun's; the cmdline is
        // qemu's).
        params.push_str(&format!(" mysbx.exit-channel={EXIT_PORT}"));
    }
    if cfg.verbose {
        params.push_str(" mysbx.trace=1");
    }
    // init= names the guest entry (the baked /bin/mysbx-init — the
    // SAME init the krun rootfs serves both backends); without a
    // flag the kernel's default init applies (a debug run against a
    // plain rootfs).
    if let Some(init) = &cfg.init {
        params.push_str(&format!(" init={init}"));
    }
    if cfg.manifest.is_some() {
        // The payload rides the manifest's argv records (bd
        // myconfig-hq7k) — the cmdline stays payload-free, byte-safe
        // against any argument spelling.
        return params;
    }
    // The manifest-less debug run keeps the kernel's own argv
    // route: the `--` split hands the rest to init as $1.. — the
    // lossy limits (MAX_INIT_ARGS, the `=` envp theft) are
    // documented and accepted for a debug path, never the
    // builder's route.
    format!("{params} -- {}", cfg.payload.join(" "))
}

/// The qemu argv (headless microVM, the microvm.nix proven shape):
/// `-M microvm,accel=kvm:tcg` (KVM first, TCG the fallback —
/// D9: boots without /dev/kvm, a diagnosis not a supported mode),
/// or — ONLY under the nested-virt opt-in (docs/design/config.md
/// D27) — `accel=kvm` with NO tcg fallback and `-cpu host`: the
/// guest needs VMX/SVM for its own /dev/kvm, and a TCG guest that
/// silently lacks them would make every nested VM launch a
/// mid-session surprise instead of the launch-time refusal the
/// run path reports. The argv carries one
/// `-chardev socket` + `-device vhost-user-fs-pci` per device,
/// the memfd-shared memory backend vhost-user-fs needs, SLiRP or
/// no netdev, the exit-channel virtserialport, the scratch
/// virtio-blk drive, `-no-reboot` so a panicking guest EXITS
/// instead of hanging.
fn qemu_argv(
    bin: &Path,
    cfg: &Config,
    socket_of: &dyn Fn(&str) -> PathBuf,
    exit_socket: Option<&Path>,
) -> Vec<String> {
    let mut argv = vec![
        bin.to_string_lossy().into_owned(),
        "-name".to_owned(),
        "mysbx".to_owned(),
        "-M".to_owned(),
        if cfg.nested_virt {
            // D27: KVM only — the guest kernel pins KVM in, so a TCG
            // fallback boot would come up WITHOUT VMX/SVM and the
            // run would die at the first nested VM launch, not at
            // the boot where the cause belongs.
            "microvm,accel=kvm,pit=off,pic=off,pcie=on,acpi=on,rtc=on".to_owned()
        } else {
            "microvm,accel=kvm:tcg,pit=off,pic=off,pcie=on,acpi=on,rtc=on".to_owned()
        },
    ];
    if cfg.nested_virt {
        // `-cpu host` is what exposes VMX/SVM: the default qemu64
        // model carries neither, so nested VMs would be impossible
        // no matter the accel. It also exposes the host CPU model —
        // the reason the whole key is opt-in (D27's security note).
        argv.push("-cpu".to_owned());
        argv.push("host".to_owned());
    } else {
        // bd myconfig-cdjk: the DEFAULT model is `max` with the
        // nesting bits masked OFF. Two birds:
        // - `max` under KVM carries every feature KVM's supported-CPUID
        //   reports (host-bounded), so the guest sees the host's
        //   SSE4.2/POPCNT/AVX (x86-64-v2) — qemu64 (the bare-model
        //   default) is x86-64-v1, and every Bun-compiled tool
        //   (`hunk`…) refuses to start on it. Under TCG `max` is
        //   everything TCG can emulate, so the D9 fallback keeps
        //   booting (`host` would break it: host requires KVM).
        // - `vmx=off,svm=off` are load-bearing, not belt-and-braces:
        //   the guest kernel pins KVM in (D27), and a plain `max`
        //   under KVM would expose VMX on any host with nesting
        //   enabled — a run WITHOUT the key would silently get a
        //   working /dev/kvm, breaking D27's "off by default"
        //   security contract.
        argv.push("-cpu".to_owned());
        argv.push("max,vmx=off,svm=off".to_owned());
    }
    argv.extend([
        "-m".to_owned(),
        format!("{}M", cfg.ram_mib),
        "-smp".to_owned(),
        cfg.cpus.to_string(),
        "-nodefaults".to_owned(),
        "-no-user-config".to_owned(),
        "-no-reboot".to_owned(),
        "-kernel".to_owned(),
        cfg.kernel.to_string_lossy().into_owned(),
        "-append".to_owned(),
        kernel_cmdline(cfg),
    ]);
    // The root fs device (the same chardev/device pair shape as
    // every share — qemu has no in-process virtiofs).
    let root_socket = socket_of(FS_ROOT_TAG);
    argv.push("-chardev".to_owned());
    argv.push(format!("socket,id=fsroot,path={}", root_socket.display()));
    argv.push("-device".to_owned());
    argv.push("vhost-user-fs-pci,chardev=fsroot,tag=/dev/root".to_owned());
    // Every staged device.
    for (i, device) in cfg.devices.iter().enumerate() {
        let socket = socket_of(&device.tag);
        argv.push("-chardev".to_owned());
        argv.push(format!("socket,id=fs{i},path={}", socket.display()));
        argv.push("-device".to_owned());
        argv.push(format!(
            "vhost-user-fs-pci,chardev=fs{i},tag={}",
            device.tag
        ));
    }
    // The shared-memory backend vhost-user-fs requires (the
    // microvm.nix pair: -object memory-backend + -numa).
    argv.push("-object".to_owned());
    argv.push(format!(
        "memory-backend-memfd,id=mem,size={}M,share=on",
        cfg.ram_mib
    ));
    argv.push("-numa".to_owned());
    argv.push("node,memdev=mem".to_owned());
    // The network (bd myconfig-dak.6's spelling, the qemu tier's
    // model): SLiRP user mode when shared, NO netdev at all when
    // `none` (bwrap additionally unshare-nets the chain — the
    // shared arm of the run pipeline). The RESTRICTED arm (bd
    // myconfig-krab — n8kv.2 C4): SLiRP with `restrict=on` —
    // restricted mode drops ALL outbound TCP except the
    // guestfwd-listed target and blocks outbound UDP entirely (the
    // fvi.3 libslirp source audit: tcp_input.c drops an inbound
    // SYN unless it targets a guestfwd addr:port; udp.c bails
    // before any socket work) — plus ONE `guestfwd` mapping the
    // guest's `10.0.2.2:<litellm port>` onto the HOST-side egress
    // relay, which qemu's libslirp `fork_exec` (src/misc.c)
    // spawns per guest connection with the stream as the child's
    // fd 0/1/2 — direct exec of the parsed argv, no `/bin/sh`.
    // That is the whole profile: the forwards-only net. The
    // `-cmd:` value must be comma-free (qemu's option parser
    // splits on commas) — validated at parse time below.
    match &cfg.network {
        Network::Shared => {
            argv.push("-netdev".to_owned());
            argv.push("user,id=net0".to_owned());
            argv.push("-device".to_owned());
            argv.push("virtio-net-pci,netdev=net0".to_owned());
        }
        Network::Restricted(egress) => {
            // The pair is total here (parse-time validation): a
            // `None` slot cannot reach the renderer.
            let egress = egress
                .as_ref()
                .expect("parse validated the --egress pair before rendering");
            let relay = egress_relay_bin();
            let fwd = format!(
                "user,id=net0,restrict=on,guestfwd=tcp:10.0.2.2:{}-cmd:{} --guestfwd {}",
                egress.port,
                relay.display(),
                egress.socket.display()
            );
            argv.push("-netdev".to_owned());
            argv.push(fwd);
            argv.push("-device".to_owned());
            argv.push("virtio-net-pci,netdev=net0".to_owned());
        }
        Network::None => {}
    }
    // The scratch disk (bd myconfig-dak.7): the per-run sparse raw
    // file as a real virtio-blk drive, the same block id the init
    // finds it by.
    if let Some(scratch) = &cfg.scratch {
        argv.push("-drive".to_owned());
        argv.push(format!(
            "id={SCRATCH_DRIVE_ID},format=raw,file={},if=none",
            scratch.display()
        ));
        argv.push("-device".to_owned());
        argv.push(format!("virtio-blk-pci,drive={SCRATCH_DRIVE_ID}"));
    }
    // The guest-own nix store disk (docs/design/guest-store.md): the
    // erofs image the wrapper bakes, as a second virtio-blk drive
    // with QEMU's readonly=on — the write protection rides the
    // virtio config (VIRTIO_BLK_F_RO) into the guest kernel, which
    // marks the device ro in /sys/block: the init mounts it at /nix
    // and tells it from the WRITABLE scratch by exactly that flag.
    // No --store-disk attaches nothing; the run keeps the ro host
    // store share (D3's default).
    if let Some(disk) = &cfg.store_disk {
        argv.push("-drive".to_owned());
        argv.push(format!(
            "id={STORE_DRIVE_ID},format=raw,file={},if=none,readonly=on",
            disk.display()
        ));
        argv.push("-device".to_owned());
        argv.push(format!("virtio-blk-pci,drive={STORE_DRIVE_ID}"));
    }
    // The exit channel (D9): the virtio-serial port the guest init
    // writes the payload's exit code to. The launcher connects to
    // the socket AFTER qemu creates it (server=on,wait=off) and
    // reads until EOF.
    if let Some(sock) = exit_socket {
        argv.push("-device".to_owned());
        argv.push("virtio-serial-pci".to_owned());
        argv.push("-chardev".to_owned());
        argv.push(format!(
            "socket,id={EXIT_CHARDEV},path={},server=on,wait=off",
            sock.display()
        ));
        argv.push("-device".to_owned());
        argv.push(format!(
            "virtserialport,chardev={EXIT_CHARDEV},name={EXIT_PORT}"
        ));
    }
    // The serial console (bd myconfig-mbib): -nodefaults kills
    // qemu's default serial backend, and -nographic only
    // redirects what exists — with -nodefaults there is nothing to
    // redirect, so the guest is mute. -serial mon:stdio wires the
    // ISA serial device to the caller's stdio AND keeps the qemu
    // monitor on the same line (mon:stdio), the shape the live
    // probe proved (kernel log + payload stdio on stdout). The
    // guest side pairs with console=ttyS0 in kernel_cmdline —
    // the microvm machine's serial device on x86.
    argv.push("-serial".to_owned());
    argv.push("mon:stdio".to_owned());
    argv.push("-nographic".to_owned());
    argv
}

// ---------------------------------------------------------------------------
// The run path: pins, daemons, qemu, teardown.
// ---------------------------------------------------------------------------

/// The nested-virt host probe (docs/design/config.md D27): a
/// `--nested-virt` launch is accel=kvm with NO tcg fallback, so a
/// host that cannot open /dev/kvm rw cannot boot it — refuse here,
/// where the cause belongs, instead of dying inside QEMU with its
/// raw "Could not access KVM kernel module". A real O_RDWR open,
/// not a mode-bit guess (the pipeline's `kvm_available` rule): a
/// node that exists but is not openable fails the same way. The
/// wrapped run is already gated by the mysbx-rs pre-flight (which
/// ALSO checks the host's nesting sysfs); this is the same refusal
/// for a directly invoked launcher, at the granularity the launcher
/// can see.
fn nested_virt_probe(enabled: bool) -> Result<(), String> {
    if !enabled {
        return Ok(());
    }
    match std::fs::OpenOptions::new()
        .read(true)
        .write(true)
        .open("/dev/kvm")
    {
        Ok(_) => Ok(()),
        Err(e) => Err(format!(
            "--nested-virt needs an openable /dev/kvm on the host (docs/design/config.md \
             D27); the launch has no tcg fallback, so the run is refused here: {e}"
        )),
    }
}

/// A PINNED binary path (no PATH fallback — the run pipeline's own
/// rule): the wrapper sets it; a missing pin is a 125, never a
/// silent guess off the PATH.
fn pinned_bin(var: &str, what: &str) -> Option<PathBuf> {
    match std::env::var_os(var) {
        Some(path) if !path.is_empty() => Some(PathBuf::from(path)),
        _ => {
            eprintln!("mysbx-microvm-qemu: no {what} pinned ({var})");
            eprintln!(
                "  the Nix wrapper pins {var} when the host builds the \
                 microvm-qemu backend; an unwrapped build sets none"
            );
            None
        }
    }
}

/// Ok(()) when the socket came up in the 100 × 10 ms budget, Err(())
/// with the diagnosis printed — the CALLER returns the exit code so
/// the Daemons guard still drops (bd myconfig-1ct7).
fn wait_for_socket(path: &Path, what: &str, log: &DaemonLog) -> Result<(), ()> {
    // The builders.nix wait loop: qemu exits immediately on a dead
    // chardev socket, so every daemon must be serving first. 100 ×
    // 10 ms, the proven budget.
    for _ in 0..100 {
        if path.exists() {
            return Ok(());
        }
        if stop_signal() != 0 {
            STOP_TAKEN.store(true, Ordering::SeqCst);
            return Err(());
        }
        std::thread::sleep(Duration::from_millis(10));
    }
    eprintln!(
        "mysbx-microvm-qemu: timed out waiting for the {what} socket {}",
        path.display()
    );
    for line in log.lock().unwrap_or_else(|e| e.into_inner()).iter() {
        eprintln!("mysbx-microvm-qemu: {what}: {line}");
    }
    Err(())
}

/// How many of a daemon's last stderr lines a non-verbose run keeps
/// for the readiness-failure diagnosis.
const DAEMON_LOG_TAIL: usize = 20;

/// The kept tail of one daemon's stderr (see `drain_stderr`).
type DaemonLog = Arc<Mutex<VecDeque<String>>>;

/// Reads a daemon's piped stderr on a thread for the daemon's whole
/// life: an unread pipe fills (64 KiB) and blocks the daemon on its
/// next log write. `--verbose` forwards every line to the launcher's
/// stderr; otherwise the last DAEMON_LOG_TAIL lines are kept for
/// `wait_for_socket` to print when the daemon never serves.
fn drain_stderr(child: &mut Child, what: String, verbose: bool) -> DaemonLog {
    let log = DaemonLog::default();
    let Some(stderr) = child.stderr.take() else {
        return log;
    };
    let kept = Arc::clone(&log);
    std::thread::spawn(move || {
        let mut reader = BufReader::new(stderr);
        let mut buf = Vec::new();
        loop {
            buf.clear();
            match reader.read_until(b'\n', &mut buf) {
                Ok(0) | Err(_) => break,
                Ok(_) => {}
            }
            let line = String::from_utf8_lossy(&buf).trim_end().to_owned();
            if verbose {
                eprintln!("mysbx-microvm-qemu: {what}: {line}");
                continue;
            }
            let mut kept = kept.lock().unwrap_or_else(|e| e.into_inner());
            if kept.len() == DAEMON_LOG_TAIL {
                kept.pop_front();
            }
            kept.push_back(line);
        }
    });
    log
}

struct Daemons {
    children: Vec<Child>,
    _dir: PathBuf,
}

impl Drop for Daemons {
    // The trap semantics of the builders.nix launcher: the daemons
    // die with the run, whichever way it ends.
    fn drop(&mut self) {
        for child in &mut self.children {
            let _ = child.kill();
            let _ = child.wait();
        }
        let _ = std::fs::remove_dir_all(&self._dir);
    }
}

fn main() {
    let boot_started = Instant::now();
    // Before any daemon is spawned (detach.md F1): a killed launcher
    // still unwinds through the Daemons guard.
    install_signal_handlers();
    let cfg = parse_args_result(std::env::args().skip(1)).unwrap_or_else(|e| {
        eprintln!("mysbx-microvm-qemu: {e}");
        usage();
    });
    // The ONLY process::exit of the run path (bd myconfig-1ct7): it
    // fires AFTER run() returned — after the Daemons guard DROPPED,
    // so the virtiofsd children die and the runtime dir is swept on
    // every path, success and failure alike. Every exit inside run()
    // is a plain `return`, which unwinds through the guard. A run
    // that took a caught signal dies by that signal after the guard.
    let code = run(cfg, boot_started);
    if stop_was_taken() {
        die_by_caught_signal();
    }
    std::process::exit(code);
}

/// The run path (the old main body): owns the Daemons guard for its
/// whole scope and RETURNS the exit code instead of exiting — a
/// return unwinds through the guard's drop (kill the daemons, sweep
/// the per-run dir), a process::exit would NOT (bd myconfig-1ct7:
/// every failure path between the first virtiofsd spawn and the end
/// used to orphan the daemons and leak the runtime dir).
fn run(cfg: Config, boot_started: Instant) -> i32 {
    // The banner (the krun launcher's rule: a hung run must not be
    // a silent one).
    eprintln!(
        "mysbx-microvm-qemu: booting {} cpus {} MiB kernel={} rootfs={}{}",
        cfg.cpus,
        cfg.ram_mib,
        cfg.kernel.display(),
        cfg.rootfs.display(),
        if cfg.nested_virt {
            " (nested-virt)"
        } else {
            ""
        },
    );
    if cfg.verbose {
        eprintln!("mysbx-microvm-qemu: payload: {:?}", cfg.payload);
        eprintln!("mysbx-microvm-qemu: manifest: {:?}", cfg.manifest);
        let network_name = match &cfg.network {
            Network::Shared => "shared".to_owned(),
            Network::None => "none".to_owned(),
            Network::Restricted(egress) => format!(
                "restricted (guestfwd 10.0.2.2:{})",
                egress
                    .as_ref()
                    .expect("parse validated the --egress pair before logging")
                    .port
            ),
        };
        eprintln!("mysbx-microvm-qemu: network: {network_name}");
        eprintln!("mysbx-microvm-qemu: scratch: {:?}", cfg.scratch);
        eprintln!("mysbx-microvm-qemu: store-disk: {:?}", cfg.store_disk);
        eprintln!(
            "mysbx-microvm-qemu: nested-virt: {}",
            if cfg.nested_virt { "on" } else { "off" }
        );
        eprintln!(
            "mysbx-microvm-qemu: {} env entries, {} overlay files",
            cfg.env.len(),
            cfg.overlays.len()
        );
        for d in &cfg.devices {
            eprintln!(
                "mysbx-microvm-qemu: device {} = {} ({})",
                d.tag,
                d.host_dir.display(),
                if d.read_only { "ro" } else { "rw" }
            );
        }
        for s in &cfg.shares {
            eprintln!("mysbx-microvm-qemu: share {}:{}@{}", s.tag, s.slot, s.dest);
        }
    }

    // Nested virt (docs/design/config.md D27): the launch is
    // accel=kvm with no tcg fallback, so the run CANNOT boot when
    // the host has no /dev/kvm — probe it here and refuse with the
    // cause instead of letting QEMU die with its raw "Could not
    // access KVM kernel module" (the pipeline pre-flight in
    // mysbx-rs already gates the wrapped run; this is the same
    // refusal for a directly invoked launcher — the refuse-where-
    // the-cause-belongs rule).
    if let Err(e) = nested_virt_probe(cfg.nested_virt) {
        eprintln!("mysbx-microvm-qemu: {e}");
        return EXIT_SETUP;
    }

    // The overlay files (bd myconfig-dak.8) have no qemu twin yet —
    // the virtiofs NullFs trick is libkrun's own. The git trust on
    // this backend rides the STAGE device (mysbx-rs writes the
    // trust files into the staged tree before the run): REFUSED
    // here, never a silent run without the trust (the payload's
    // git would hit dubious ownership over virtiofs and refuse
    // every command).
    if !cfg.overlays.is_empty() {
        eprintln!(
            "mysbx-microvm-qemu: --krun-overlay files are not supported on this \
             backend (the in-memory trustfs device is libkrun's own); the trust \
             must ride the staged tree instead"
        );
        return EXIT_SETUP;
    }

    let Some(virtiofsd) = pinned_bin("MYSBX_MICROVM_QEMU_VIRTIOFSD", "virtiofsd") else {
        return EXIT_SETUP;
    };
    let Some(qemu) = pinned_bin("MYSBX_MICROVM_QEMU_QEMU", "qemu") else {
        return EXIT_SETUP;
    };

    // The fd ceiling raise (the krun launcher's twin, bd
    // myconfig-qq3i): the virtiofsd children inherit THIS process's
    // limits, so the raise must stand before the first spawn.
    let (soft, hard) = raise_nofile();
    if !ensure_nofile(soft, hard) {
        return EXIT_SETUP;
    }

    // The per-run dir: every socket lives in it, the sweep is the
    // Daemons drop.
    let dir = runtime_dir();
    if let Err(e) = std::fs::create_dir_all(&dir) {
        eprintln!(
            "mysbx-microvm-qemu: cannot create the runtime dir {}: {e}",
            dir.display()
        );
        return EXIT_SETUP;
    }
    let socket_of = |tag: &str| -> PathBuf {
        // A stable, daemon-safe spelling of the tag (the root's
        // "/dev/root" carries a slash).
        let safe = tag.replace('/', "-");
        dir.join(format!("{safe}.sock"))
    };
    let exit_socket = cfg
        .exit_channel
        .then(|| dir.join(format!("{EXIT_PORT}.sock")));

    // One virtiofsd per device, the root INCLUDED (qemu has no
    // in-process server). The root is read-only by design — a
    // sandbox root the payload could write is no sandbox root.
    let mut daemons = Daemons {
        children: Vec::new(),
        _dir: dir.clone(),
    };
    let mut all_devices = vec![Device {
        tag: FS_ROOT_TAG.to_owned(),
        host_dir: cfg.rootfs.clone(),
        read_only: true,
    }];
    all_devices.extend(cfg.devices.iter().cloned());
    let mut device_logs = Vec::with_capacity(all_devices.len());
    for device in &all_devices {
        if stop_requested_during_setup().is_some() {
            return EXIT_SETUP;
        }
        let socket = socket_of(&device.tag);
        let argv = virtiofsd_argv(&virtiofsd, &socket, device);
        if cfg.verbose {
            eprintln!("mysbx-microvm-qemu: spawning {:?}", argv);
        }
        let mut virtiofsd_cmd = Command::new(&virtiofsd);
        virtiofsd_cmd
            .args(&argv[1..])
            .stdout(Stdio::null())
            .stderr(Stdio::piped());
        // The daemon dies with the launcher even on SIGKILL (detach.md
        // F1).
        pin_to_parent(&mut virtiofsd_cmd);
        match virtiofsd_cmd.spawn() {
            Ok(mut child) => {
                device_logs.push(drain_stderr(
                    &mut child,
                    format!("virtiofsd {}", device.tag),
                    cfg.verbose,
                ));
                daemons.children.push(child);
            }
            Err(e) => {
                eprintln!(
                    "mysbx-microvm-qemu: cannot spawn virtiofsd for {} ({}): {e}",
                    device.tag,
                    virtiofsd.display()
                );
                return EXIT_SETUP;
            }
        }
    }
    for (device, log) in all_devices.iter().zip(&device_logs) {
        if wait_for_socket(
            &socket_of(&device.tag),
            &format!("virtiofsd {}", device.tag),
            log,
        )
        .is_err()
        {
            return EXIT_SETUP;
        }
    }
    eprintln!(
        "mysbx-microvm-qemu: {} virtiofsd daemons ready ({:?} total)",
        all_devices.len(),
        boot_started.elapsed()
    );

    // The manifest: the SAME records, written into the ro stage
    // device's dir at its slot — the guest init reads it from the
    // mounted device. A --manifest without a stage-ro device is a
    // 125 (the init would find no file — the krun launcher's own
    // check).
    if let Some(manifest) = &cfg.manifest {
        if !cfg
            .devices
            .iter()
            .any(|d| d.read_only && d.tag == "stage-ro")
        {
            eprintln!(
                "mysbx-microvm-qemu: --manifest needs a stage-ro --ro-device to reach the guest"
            );
            return EXIT_SETUP;
        }
        if let Err(e) = std::fs::write(manifest, manifest_text(&cfg)) {
            eprintln!(
                "mysbx-microvm-qemu: cannot write the manifest {}: {e}",
                manifest.display()
            );
            return EXIT_SETUP;
        }
    }

    // qemu: stdio wired through (the payload's console is the
    // caller's), the daemons die with this process (the drop runs
    // on every exit path below through the Daemons guard).
    let argv = qemu_argv(&qemu, &cfg, &socket_of, exit_socket.as_deref());
    if cfg.verbose {
        eprintln!("mysbx-microvm-qemu: qemu: {:?}", argv);
    }
    // The exit code (D9): with the channel armed, the reader thread
    // connects to the chardev socket WHILE QEMU LIVES (qemu unlinks
    // the socket on exit — a read after vm-wait would race the
    // unlink and lose the code), buffers the one line the guest
    // init writes, and hands it over once qemu has exited. The
    // connect loop retries AS LONG AS qemu lives (bd
    // myconfig-lzu9): a fixed budget that starts before qemu even
    // exec'd would lapse on a slow start (a ~50MB binary on a cold
    // page cache), and then NOTHING would ever consume the socket:
    // the guest's blocking virtio-serial write would wait for a
    // host connection that never comes — PID 1, and with it qemu,
    // would never exit. The child stays a zombie until the wait()
    // below reaps it, so /proc/<pid> reliably says "still alive".
    // The qemu child dies with the launcher even on SIGKILL (detach.md
    // F1); a caught TERM/INT/HUP is forwarded by wait_observing_stop.
    if stop_requested_during_setup().is_some() {
        return EXIT_SETUP;
    }
    let mut qemu_cmd = Command::new(&qemu);
    qemu_cmd.args(&argv[1..]);
    pin_to_parent(&mut qemu_cmd);
    let mut qemu_child = match qemu_cmd.spawn() {
        Ok(child) => child,
        Err(e) => {
            eprintln!(
                "mysbx-microvm-qemu: cannot spawn qemu ({}): {e}",
                qemu.display()
            );
            return EXIT_SETUP;
        }
    };
    let exit_reader = exit_socket.clone().map(|sock| {
        let qemu_pid = qemu_child.id();
        std::thread::spawn(move || read_exit_code(&sock, qemu_pid))
    });

    let vm = match wait_observing_stop(&mut qemu_child) {
        Ok(status) => status,
        Err(e) => {
            eprintln!("mysbx-microvm-qemu: waiting on qemu failed: {e}");
            let _ = qemu_child.kill();
            let _ = qemu_child.wait();
            return EXIT_SETUP;
        }
    };
    if stop_was_taken() {
        eprintln!(
            "mysbx-microvm-qemu: stopped by a signal after {:?}",
            boot_started.elapsed()
        );
        return EXIT_SETUP;
    }
    eprintln!(
        "mysbx-microvm-qemu: qemu exited with {} after {:?} total",
        vm.code().unwrap_or(-1),
        boot_started.elapsed()
    );

    if let Some(reader) = exit_reader {
        match reader.join().ok().flatten() {
            Some(code) => {
                eprintln!("mysbx-microvm-qemu: payload exited with {code}");
                code
            }
            None => {
                eprintln!(
                    "mysbx-microvm-qemu: no exit code on the {EXIT_PORT} channel — \
                     qemu exited without the guest init reporting one (an init \
                     without the channel support, bd myconfig-2l9b, a boot that \
                     died before the payload ran, or a chardev the reader \
                     could not reach)"
                );
                EXIT_SETUP
            }
        }
    } else {
        // Without the channel: qemu's own status is the run's (a
        // panicking guest reboots into -no-reboot's exit; the code the
        // payload exited with is lost — the reason the channel is the
        // builder's DEFAULT).
        vm.code().unwrap_or(EXIT_SETUP)
    }
}

/// Read the exit code the guest init wrote to the channel: one
/// `N\n` line. The connect loop retries while qemu (the pid the
/// caller hands over) is alive — the budget is the GUEST's whole
/// lifetime, so a slow qemu start still connects (bd
/// myconfig-lzu9); once qemu is gone (the child stays a zombie
/// until the caller's wait() reaps it, so kill(pid, 0) is the
/// liveness truth) a short grace covers the exit race, then `None`
/// is a diagnosis, never a guess.
fn read_exit_code(sock: &Path, qemu_pid: u32) -> Option<i32> {
    let read_one = |stream: &mut UnixStream| -> Option<i32> {
        let mut reader = std::io::BufReader::new(stream);
        let mut line = String::new();
        // The read ends at EOF: qemu closes the chardev when it
        // exits, so a code sent before the shutdown arrives as
        // one line, then EOF.
        reader.read_line(&mut line).ok()?;
        line.trim().parse::<i32>().ok()
    };
    loop {
        if let Ok(mut stream) = UnixStream::connect(sock) {
            if let Some(code) = read_one(&mut stream) {
                return Some(code);
            }
            return None; // a connected reader that read no code:
                         // qemu died before the init wrote
        }
        if !pid_alive(qemu_pid) {
            // qemu exited before the socket appeared (or is
            // mid-unlink): a short grace, then the diagnosis.
            for _ in 0..10 {
                if let Ok(mut stream) = UnixStream::connect(sock) {
                    if let Some(code) = read_one(&mut stream) {
                        return Some(code);
                    }
                    return None;
                }
                std::thread::sleep(Duration::from_millis(10));
            }
            return None;
        }
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// Whether the pid is still alive, straight from /proc (the
/// launcher is zero-dependency by design): the zombie a spawned
/// child stays as until its parent reaps it counts as alive, so a
/// missing /proc entry reliably means "the caller's wait() already
/// collected it".
fn pid_alive(pid: u32) -> bool {
    std::path::Path::new(&format!("/proc/{pid}")).exists()
}

// ---------------------------------------------------------------------------
// Unit tests — the pure functions only (the run path needs a real
// qemu/virtiofsd pair and lives in the nix checks, bd
// myconfig-6x9c).
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    fn test_cfg() -> Config {
        Config {
            cpus: 2,
            ram_mib: 2048,
            rootfs: PathBuf::from("/synth/rootfs"),
            kernel: PathBuf::from("/synth/bzImage"),
            exit_channel: true,
            nested_virt: false,
            verbose: false,
            init: None,
            devices: vec![Device {
                tag: "stage-ro".to_owned(),
                host_dir: PathBuf::from("/stage/ro"),
                read_only: true,
            }],
            shares: Vec::new(),
            env: Vec::new(),
            overlays: Vec::new(),
            manifest: Some(PathBuf::from("/stage/ro/manifest")),
            network: Network::Shared,
            workdir: PathBuf::from("/home/synth/repo"),
            scratch: None,
            store_disk: None,
            payload: vec!["/synth/shell".to_owned()],
        }
    }

    #[test]
    fn the_flags_parse_and_default() {
        let cfg = parse_args_result(
            "--cpus 4 --ram 8192 --rootfs /r --kernel /k --exit-channel \
             --ro-device stage-ro=/s/ro --manifest /s/ro/manifest \
             --env A=b --chdir /w -- /bin/sh -c true"
                .split_whitespace()
                .map(str::to_owned),
        )
        .unwrap();
        assert_eq!(cfg.cpus, 4);
        assert_eq!(cfg.ram_mib, 8192);
        assert_eq!(cfg.rootfs, PathBuf::from("/r"));
        assert_eq!(cfg.kernel, PathBuf::from("/k"));
        assert!(cfg.exit_channel);
        assert_eq!(cfg.devices.len(), 1);
        assert!(cfg.devices[0].read_only);
        assert_eq!(cfg.env, vec![("A".to_owned(), "b".to_owned())]);
        assert_eq!(cfg.workdir, PathBuf::from("/w"));
        assert_eq!(
            cfg.payload,
            vec!["/bin/sh".to_owned(), "-c".to_owned(), "true".to_owned()]
        );
    }

    #[test]
    fn a_missing_kernel_refuses() {
        // The one qemu-specific parse refusal: no --kernel, no run.
        let err = parse_args_result(
            "--rootfs /r -- /bin/true"
                .split_whitespace()
                .map(str::to_owned),
        )
        .unwrap_err();
        assert_eq!(err, "no --kernel");
    }

    #[test]
    fn an_unknown_flag_is_the_usage_wording() {
        let err = parse_args_result(
            "--doctor-probe-invalid"
                .split_whitespace()
                .map(str::to_owned),
        )
        .unwrap_err();
        assert_eq!(err, "unknown argument `--doctor-probe-invalid`");
    }

    #[test]
    fn the_overlay_encoding_roundtrips_with_krun_rss_grammar() {
        let cfg = parse_args_result(
            "--rootfs /r --kernel /k \
             --krun-overlay trustfs@/etc/gitconfig:0644:aGVsbG8= \
             -- /bin/true"
                .split_whitespace()
                .map(str::to_owned),
        )
        .unwrap();
        assert_eq!(cfg.overlays.len(), 1);
        assert_eq!(cfg.overlays[0].fs_tag, "trustfs");
        assert_eq!(cfg.overlays[0].path, "/etc/gitconfig");
        assert_eq!(cfg.overlays[0].mode, 0o644);
        assert_eq!(cfg.overlays[0].data, b"hello");
    }

    #[test]
    fn base64_roundtrips() {
        for data in [&b"hello"[..], b"a", b"ab", b"abc", b"\x00\xff\x10"] {
            assert_eq!(unb64(&b64(data)).unwrap(), data);
        }
    }

    #[test]
    fn the_manifest_records_match_the_krun_format() {
        // env/argv/share/chdir, tab-separated, base64 values — the shared
        // guest init parses ONE format for both backends.
        let mut cfg = test_cfg();
        cfg.env.push(("HOME".to_owned(), "/mysbx-home".to_owned()));
        cfg.payload = vec!["/bin/sh".to_owned(), "-c".to_owned(), "exit 7".to_owned()];
        cfg.shares.push(Share {
            tag: "stage-ro".to_owned(),
            slot: "store".to_owned(),
            dest: "/nix/store".to_owned(),
        });
        let text = manifest_text(&cfg);
        let lines: Vec<&str> = text.lines().collect();
        assert!(lines[0].starts_with("env\tHOME\t"));
        // The argv records (bd myconfig-hq7k): indexed, base64, in
        // argv order — lossless for spaces, quotes, `=` and empty
        // tokens alike (the lines below assert the spelling of
        // each record, plus one decoded roundtrip for the value
        // the live run must reproduce: `sh -c "exit 7"` → 7).
        assert_eq!(lines[1], format!("argv\t0\t{}", b64("/bin/sh".as_bytes())));
        assert_eq!(lines[2], format!("argv\t1\t{}", b64("-c".as_bytes())));
        assert_eq!(lines[3], format!("argv\t2\t{}", b64("exit 7".as_bytes())));
        // An EMPTY argv token survives the roundtrip — the kernel
        // cmdline's `--` split would drop it entirely.
        cfg.payload.push(String::new());
        let text = manifest_text(&cfg);
        assert!(text
            .lines()
            .any(|l| l == format!("argv\t3\t{}", b64("".as_bytes()))));
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines[5], "share\tstage-ro\tstore\t/nix/store\tro");
        assert!(lines[6].starts_with("chdir\t"));
        // base64 of /home/synth/repo
        assert!(lines[6].contains("L2hvbWUvc3ludGgvcmVwbw=="));
    }

    #[test]
    fn the_kernel_cmdline_carries_the_pointer_not_the_payload() {
        let mut cfg = test_cfg();
        cfg.init = Some("/bin/mysbx-init".to_owned());
        cfg.payload = vec!["/bin/sh".to_owned(), "-c".to_owned(), "exit 7".to_owned()];
        let cmdline = kernel_cmdline(&cfg);
        assert!(cmdline
            .starts_with("root=/dev/root rootfstype=virtiofs reboot=t panic=-1 console=ttyS0"));
        assert!(cmdline.contains("init=/bin/mysbx-init"));
        assert!(cmdline.contains("mysbx.manifest=stage-ro:manifest"));
        assert!(cmdline.contains("mysbx.exit-channel=mysbx-exit"));
        // The payload NEVER rides the cmdline of a manifest-bearing
        // run (bd myconfig-hq7k): no `--` split, no argv text — the
        // manifest's records carry it losslessly.
        assert!(!cmdline.contains(" -- "));
        assert!(!cmdline.contains("exit 7"));
        // Without an init flag the kernel's default applies — the
        // debug-run path.
        cfg.init = None;
        assert!(!kernel_cmdline(&cfg).contains("init="));
        // And without a MANIFEST (the manifest-less debug run) the
        // kernel's own argv route remains: the payload behind `-- `
        // — documented as lossy, never the builder's route.
        cfg.manifest = None;
        let cmdline = kernel_cmdline(&cfg);
        assert!(cmdline.ends_with(" -- /bin/sh -c exit 7"));
    }

    #[test]
    fn a_verbose_launch_traces_and_a_plain_one_does_not() {
        let mut cfg = test_cfg();
        cfg.verbose = true;
        assert!(kernel_cmdline(&cfg).contains("mysbx.trace=1"));
        cfg.verbose = false;
        assert!(!kernel_cmdline(&cfg).contains("mysbx.trace=1"));
    }

    #[test]
    fn nested_virt_switches_the_cpu_and_drops_the_tcg_fallback() {
        // D27 + bd myconfig-cdjk: the opt-in run carries -cpu host
        // (VMX/SVM for the guest's own /dev/kvm) and accel=kvm with
        // NO tcg fallback — a silent TCG boot would come up without
        // VMX and the run would die at the first nested VM launch,
        // not at the boot. The DEFAULT run carries
        // -cpu max,vmx=off,svm=off: `max` for x86-64-v2 (SSE4.2,
        // Bun tools refuse on qemu64's v1), the masks to keep D27's
        // off-by-default contract (the guest kernel pins KVM in —
        // bare `max` would hand a plain run a working /dev/kvm on
        // any nesting-enabled host).
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let plain = qemu_argv(
            Path::new("/synth/qemu"),
            &test_cfg(),
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        assert!(plain.join("\n").contains("-M\nmicrovm,accel=kvm:tcg"));
        assert!(
            plain.join("\n").contains("-cpu\nmax,vmx=off,svm=off"),
            "the default model is max with the nesting bits masked: {:?}",
            plain
        );

        let mut cfg = test_cfg();
        cfg.nested_virt = true;
        let nested = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        let joined = nested.join("\n");
        assert!(joined.contains("-M\nmicrovm,accel=kvm"));
        assert!(
            !joined.contains("accel=kvm:tcg"),
            "no tcg fallback under the flag"
        );
        assert!(joined.contains("-cpu\nhost"));

        // The flag parses and defaults off.
        let cfg = parse_args_result(
            "--rootfs /r --kernel /k --nested-virt -- /bin/true"
                .split_whitespace()
                .map(str::to_owned),
        )
        .unwrap();
        assert!(cfg.nested_virt);
        assert!(
            !parse_args_result(
                "--rootfs /r --kernel /k -- /bin/true"
                    .split_whitespace()
                    .map(str::to_owned),
            )
            .unwrap()
            .nested_virt
        );
    }

    #[test]
    fn a_nested_virt_launch_refuses_a_host_without_kvm() {
        // D27: the probe mirrors the run refusal — a host that can
        // open /dev/kvm rw may run, a host that cannot is refused
        // BY NAME, never left to QEMU's raw "Could not access KVM
        // kernel module". The kvm-less branch is the only half this
        // test host can pin deterministically: a kvm-equipped host
        // gets the same open the probe does (and the positive half
        // would not discriminate a probe that dropped its check, so
        // the error wording carries the pin too).
        assert_eq!(nested_virt_probe(false), Ok(()));
        match std::fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open("/dev/kvm")
        {
            Ok(_) => assert_eq!(nested_virt_probe(true), Ok(())),
            Err(_) => {
                let e = nested_virt_probe(true).unwrap_err();
                assert!(
                    e.contains("--nested-virt needs an openable /dev/kvm"),
                    "{e}"
                );
            }
        }
    }

    #[test]
    fn the_qemu_argv_has_the_proven_shape() {
        let cfg = test_cfg();
        // The caller's socket mapping (the run path maps "/dev/root"
        // to a daemon-safe file name — mirrored here).
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        let joined = argv.join("\n");
        // The machine: microvm, KVM first, TCG fallback.
        assert!(joined.contains("-M\nmicrovm,accel=kvm:tcg"));
        // The CPU model (bd myconfig-cdjk): `max` — x86-64-v2 under
        // KVM, full TCG emulation under the fallback — with the
        // nesting bits MASKED (D27's off-by-default contract: the
        // guest kernel pins KVM in, bare `max` would hand a plain
        // run a working /dev/kvm on a nesting-enabled host).
        assert!(joined.contains("-cpu\nmax,vmx=off,svm=off"));
        // The kernel pair.
        assert!(joined.contains("-kernel\n/synth/bzImage"));
        // The root chardev + device pair.
        assert!(joined.contains("socket,id=fsroot,path=/run/sock/-dev-root.sock"));
        assert!(joined.contains("vhost-user-fs-pci,chardev=fsroot,tag=/dev/root"));
        // The stage device pair.
        assert!(joined.contains("socket,id=fs0,path=/run/sock/stage-ro.sock"));
        assert!(joined.contains("vhost-user-fs-pci,chardev=fs0,tag=stage-ro"));
        // The shared-memory backend pair.
        assert!(joined.contains("memory-backend-memfd,id=mem,size=2048M,share=on"));
        assert!(joined.contains("-numa\nnode,memdev=mem"));
        // SLiRP when shared.
        assert!(joined.contains("user,id=net0"));
        // The exit channel.
        assert!(joined.contains("virtio-serial-pci"));
        assert!(joined.contains("socket,id=exitchan,path=/run/sock/exit.sock,server=on,wait=off"));
        assert!(joined.contains("virtserialport,chardev=exitchan,name=mysbx-exit"));
        // The teardown pair.
        assert!(joined.contains("-no-reboot"));
        // Headless.
        assert!(joined.contains("-nographic"));
        // The serial console (bd myconfig-mbib): -nodefaults kills
        // the default backend, so the argv must wire stdio itself.
        assert!(joined.contains("-serial\nmon:stdio"));
    }

    #[test]
    fn network_none_means_no_netdev_at_all() {
        let mut cfg = test_cfg();
        cfg.network = Network::None;
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        assert!(!argv.iter().any(|a| a.starts_with("user,id=")));
        assert!(!argv.iter().any(|a| a.contains("virtio-net")));
    }

    /// The restricted netdev (bd myconfig-krab): ONE option carries
    /// the fence and the forward — `restrict=on` (all outbound TCP
    /// dropped except the guestfwd target, UDP blocked) plus the
    /// `guestfwd` mapping `10.0.2.2:<port>` onto the pinned relay,
    /// which the guestfwd connection runs with the socket
    /// argument. The netdev option must be comma-free apart from
    /// qemu's own separators, and the relay/store paths come from
    /// the pin the wrapper sets.
    #[test]
    fn network_restricted_is_the_forwards_only_netdev() {
        // The relay pin this renderer reads.
        std::env::set_var(
            "MYSBX_MICROVM_QEMU_EGRESS_RELAY",
            "/nix/store/synth-relay/bin/mysbx-egress-relay",
        );
        let mut cfg = test_cfg();
        cfg.network = Network::Restricted(Some(Egress {
            port: 4000,
            socket: PathBuf::from("/run/user/1000/mysbx-egress/1234/litellm.sock"),
        }));
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        let netdev = argv
            .iter()
            .find(|a| a.starts_with("user,id=net0"))
            .expect("the restricted netdev");
        assert!(netdev.contains("restrict=on"));
        assert!(netdev.contains(
            "guestfwd=tcp:10.0.2.2:4000-cmd:/nix/store/synth-relay/bin/mysbx-egress-relay --guestfwd /run/user/1000/mysbx-egress/1234/litellm.sock"
        ));
        // The device stays the same NIC either way.
        assert!(argv.iter().any(|a| a == "virtio-net-pci,netdev=net0"));
        std::env::remove_var("MYSBX_MICROVM_QEMU_EGRESS_RELAY");
    }

    /// The comma/whitespace gate (bd myconfig-krab): a broker
    /// socket path carrying a comma or whitespace would split the
    /// netdev option or the libslirp argv, silently miswiring the
    /// forward — refused at parse validation, before qemu ever
    /// sees it.
    #[test]
    fn egress_paths_with_commas_or_whitespace_are_refused() {
        for bad in ["/run/so,cket", "/run/so cket"] {
            let path = PathBuf::from(bad);
            assert!(
                egress_option_safe(&path, "socket").is_err(),
                "{bad} must be refused"
            );
        }
        assert!(egress_option_safe(Path::new("/run/ok.sock"), "socket").is_ok());
    }

    #[test]
    fn the_store_disk_attaches_as_a_read_only_virtio_blk_drive() {
        // docs/design/guest-store.md: the baked store disk is a second
        // virtio-blk drive beside the scratch, with QEMU's readonly=on
        // — the write protection the init later reads as the
        // /sys/block ro flag that tells the two disks apart. Without
        // the flag no drive appears (the run keeps the host store
        // share, D3's default).
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let mut cfg = test_cfg();
        cfg.store_disk = Some(PathBuf::from("/store-disk.img"));
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        assert!(argv
            .iter()
            .any(|a| a == "id=nixstore,format=raw,file=/store-disk.img,if=none,readonly=on"));
        assert!(argv.iter().any(|a| a == "virtio-blk-pci,drive=nixstore"));
        // Without the flag: no drive, no device.
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &test_cfg(),
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        assert!(!argv.iter().any(|a| a.contains("nixstore")));
    }

    #[test]
    fn the_scratch_attaches_as_a_virtio_blk_drive() {
        let mut cfg = test_cfg();
        cfg.scratch = Some(PathBuf::from("/scratch.img"));
        let sockets =
            |tag: &str| PathBuf::from(format!("/run/sock/{}.sock", tag.replace('/', "-")));
        let argv = qemu_argv(
            Path::new("/synth/qemu"),
            &cfg,
            &sockets,
            Some(Path::new("/run/sock/exit.sock")),
        );
        assert!(argv
            .iter()
            .any(|a| a == "id=scratch,format=raw,file=/scratch.img,if=none"));
        assert!(argv.iter().any(|a| a == "virtio-blk-pci,drive=scratch"));
    }

    #[test]
    fn the_virtiofsd_argv_is_the_rootless_proven_line() {
        let argv = virtiofsd_argv(
            Path::new("/synth/virtiofsd"),
            Path::new("/run/sock/ro.sock"),
            &Device {
                tag: "stage-ro".to_owned(),
                host_dir: PathBuf::from("/stage/ro"),
                read_only: true,
            },
        );
        assert_eq!(
            argv,
            vec![
                "/synth/virtiofsd",
                "--socket-path=/run/sock/ro.sock",
                "--shared-dir=/stage/ro",
                "--sandbox=none",
                "--cache=auto",
                "--readonly",
            ]
        );
        // An rw device drops --readonly (the SERVER enforces the
        // mode).
        let argv = virtiofsd_argv(
            Path::new("/synth/virtiofsd"),
            Path::new("/run/sock/rw.sock"),
            &Device {
                tag: "stage-rw".to_owned(),
                host_dir: PathBuf::from("/stage/rw"),
                read_only: false,
            },
        );
        assert!(!argv.iter().any(|a| a == "--readonly"));
    }

    #[test]
    fn a_missing_payload_or_rootfs_refuses() {
        assert!(parse_args_result(
            "--rootfs /r --kernel /k"
                .split_whitespace()
                .map(str::to_owned),
        )
        .is_err());
        assert!(parse_args_result("-- /bin/true".split_whitespace().map(str::to_owned)).is_err());
    }

    /// read_exit_code retries while the qemu pid lives (bd
    /// myconfig-lzu9): a server that appears LATE — after any
    /// fixed budget the old code had — must still be read through.
    /// The liveness truth is the CALLER's pid (this test process),
    /// which stays alive for the whole call.
    #[test]
    fn the_exit_reader_connects_to_a_late_socket() {
        use std::os::unix::net::UnixListener;
        let dir = std::env::temp_dir().join(format!("mysbx-exit-test-late-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("the test dir");
        let sock = dir.join("late.sock");
        // The server appears 1.5s in — past the old 100x10ms budget.
        let sock_path = sock.clone();
        let server = std::thread::spawn(move || {
            std::thread::sleep(Duration::from_millis(1500));
            let listener = UnixListener::bind(&sock_path).expect("the late server binds");
            if let Ok((mut stream, _)) = listener.accept() {
                use std::io::Write;
                let _ = stream.write_all(b"7\n");
            }
        });
        let code = read_exit_code(&sock, std::process::id());
        server.join().expect("the server thread");
        assert_eq!(code, Some(7), "the late socket must still be read");
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A qemu that dies WITHOUT ever creating the socket: the
    /// reader gives up after the grace — bounded, never a hang —
    /// and reports no code.
    #[test]
    fn the_exit_reader_gives_up_when_the_caller_is_gone() {
        let dir = std::env::temp_dir().join(format!("mysbx-exit-test-dead-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("the test dir");
        let sock = dir.join("never.sock");
        // A pid that is gone (the reaped self-child): the loop must
        // exit within its grace, not loop forever.
        let mut child = std::process::Command::new("true")
            .spawn()
            .expect("a dying child");
        let dead_pid = child.id();
        let _ = child.wait();
        let started = Instant::now();
        let code = read_exit_code(&sock, dead_pid);
        assert_eq!(code, None);
        assert!(
            started.elapsed() < Duration::from_secs(5),
            "the reader must not hang on a dead qemu"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// The fd-ceiling raise, the krun launcher's test's twin (bd
    /// myconfig-qq3i): virtiofsd pins one fd per guest-visited
    /// inode, so the raise must not leave the soft limit at a
    /// session's 1024. Best-effort: the test only pins that neither
    /// limit drops and the soft reaches the hard ceiling when the
    /// kernel allows the raises (the CI/sandbox case is the
    /// capped-hard one, where soft == hard afterwards).
    #[test]
    fn raising_nofile_lifts_the_soft_limit_to_the_hard_one() {
        let before = unsafe {
            let mut rlim = Rlimit { cur: 0, max: 0 };
            assert_eq!(getrlimit(RLIMIT_NOFILE, &mut rlim), 0);
            (rlim.cur, rlim.max)
        };
        let (soft, hard) = raise_nofile();
        assert!(
            soft >= before.0,
            "the soft limit must not drop: {before:?} -> ({soft}, {hard})"
        );
        assert!(
            hard >= before.1,
            "the hard limit must not drop: {before:?} -> ({soft}, {hard})"
        );
        assert!(
            soft == hard,
            "best effort: soft should reach the hard ceiling ({soft} vs {hard})"
        );
        // The gate prints the standing pair; a runner that cannot
        // host a session must be refused at launch (the run() path
        // returns EXIT_SETUP), not wedge mid-run. Here a successful
        // raise must always pass it.
        if soft >= NOFILE_FLOOR && hard >= NOFILE_FLOOR {
            assert!(ensure_nofile(soft, hard));
        }
    }

    /// The gate refuses a sub-floor ceiling (the diagnosable
    /// refusal of bd myconfig-qq3i).
    #[test]
    fn the_nofile_gate_refuses_a_low_ceiling() {
        assert!(!ensure_nofile(1024, 524288));
    }

    /// The immediate case: a server that exists up front still
    /// reads (the boot race covered by the old budget).
    #[test]
    fn the_exit_reader_reads_an_immediate_socket() {
        use std::io::Write;
        use std::os::unix::net::UnixListener;
        let dir = std::env::temp_dir().join(format!("mysbx-exit-test-now-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).expect("the test dir");
        let sock = dir.join("now.sock");
        let listener = UnixListener::bind(&sock).expect("the immediate server binds");
        let server = std::thread::spawn(move || {
            if let Ok((mut stream, _)) = listener.accept() {
                let _ = stream.write_all(b"42\n");
            }
        });
        let code = read_exit_code(&sock, std::process::id());
        server.join().expect("the server thread");
        assert_eq!(code, Some(42));
        let _ = std::fs::remove_dir_all(&dir);
    }
}
