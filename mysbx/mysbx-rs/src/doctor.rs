// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! `mysbx doctor` — the host health check of the sandbox backends.
//!
//! Host-side and read-only like `status`, but it probes instead of
//! listing: for the configured backend (or the backends named on the
//! command line) it checks the runtime binaries the wrapper pins, the
//! container image, `/dev/kvm` for krun, the Landlock ABI for nono, a
//! throwaway sandbox start and the model endpoint through the
//! backend's network.
//!
//! Output: `== section ==` headers, one `OK`/`WARN`/`FAIL` line per
//! check with a remediation hint, and a final problem count. A `FAIL`
//! is something that stops the backend from starting; a `WARN` is not
//! (a stale image, an unreachable model endpoint). Components the host
//! does not have on purpose (no endpoint configured, the network
//! denied, a backend that is not configured) are reported as not
//! applicable, never as a failure. A probe that depends on a failed
//! check is a `SKIP` line naming what it depends on.
//!
//! Every probe command is bounded by [`PROBE_TIMEOUT`], the endpoint's
//! name resolution by [`RESOLVE_TIMEOUT`]; a timeout is reported like
//! a failed probe.
//!
//! Exit codes: `0` no `FAIL`, `1` at least one `FAIL`, `2` usage
//! error, `70` when the configuration cannot be loaded.
//!
//! The probe argv builders are pure so the tests assert the exact
//! arguments; the podman runtime settings mirror the ones `sandbox`
//! in lib.rs computes for a run.

use crate::merge;
use crate::repo;
use std::collections::BTreeMap;
use std::ffi::OsStr;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

const USAGE_DOCTOR: &str = "usage: mysbx doctor [--fix] [BACKEND...]";

/// The backends the doctor knows, the same set the run pipeline
/// accepts — RE-EXPORTED from the registry (`backends::NAMES`, bd
/// myconfig-9wkp.2): one table, never a second list. A `const`
/// re-spelling (not a re-derivation) so the existing `BACKENDS`
/// consumers — the doctor listing, the `--<backend>` shorthands
/// and the tests that pin the universe — keep their exact type.
pub use crate::backends::NAMES as BACKENDS;

/// The module option that enables a backend — the hint the disabled
/// refusals print. `bubblewrap` and `nono` are always on, so they have
/// none (and can never be refused). Asked of the registry, never a
/// local match arm (bd myconfig-9wkp.2).
fn enable_option(backend: &str) -> Option<&'static str> {
    crate::backends::find(backend).and_then(|b| b.enable_option)
}

/// The backends THIS host carries: `MYSBX_ENABLED_BACKENDS` (set by the
/// Nix wrapper from the module's opt-in flags), unset meaning every
/// backend the crate knows (the unwrapped-build contract).
///
/// The gate is load-bearing for `podman-krun`, whose bare-`crun` PATH
/// fallback would otherwise silently run an ordinary container instead
/// of a microVM on a host that opted out.
pub fn enabled_backends() -> Vec<&'static str> {
    match std::env::var("MYSBX_ENABLED_BACKENDS") {
        Ok(list) if !list.is_empty() => BACKENDS
            .iter()
            .copied()
            .filter(|b| list.split_whitespace().any(|n| n == *b))
            .collect(),
        _ => BACKENDS.to_vec(),
    }
}

/// Refuse a backend this host opted out of — the shared refusal of the
/// run pipeline and doctor. Prints the message, returns the exit code.
pub fn refuse_disabled(backend: &str) -> i32 {
    diagnostic!("mysbx: backend `{backend}` is disabled on this host");
    diagnostic!(
        "  enable it with {} and rebuild, or pick one of: {}",
        enable_option(backend).unwrap_or("(no option)"),
        enabled_backends().join(", ")
    );
    crate::hints::print(crate::hints::BACKEND_DISABLED);
    crate::EXIT_INFRASTRUCTURE
}

/// The variables that name a model endpoint, in lookup order.
pub const ENDPOINT_VARS: &[&str] = &["OPENAI_BASE_URL", "ANTHROPIC_BASE_URL"];

/// The in-container endpoint probe: any HTTP answer counts as
/// reachable; the URL travels as `$0`, so it needs no quoting.
pub const CURL_CMD: &str = "curl -sS -o /dev/null --max-time 5 -w 'HTTP %{http_code}' \"$0\"";

/// The upper bound of one probe command; a krun startup boots a VM.
pub const PROBE_TIMEOUT: Duration = Duration::from_secs(30);

/// The upper bound of the endpoint's host name resolution.
pub const RESOLVE_TIMEOUT: Duration = Duration::from_secs(5);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Level {
    Ok,
    Warn,
    Fail,
    /// Not run because a check it depends on failed; not counted.
    Skip,
}

/// One check result: one output line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Check {
    pub level: Level,
    pub name: String,
    pub detail: String,
    pub hint: Option<String>,
    /// The exact next verb of `doctor --fix` (PR-119 finding 11,
    /// bd myconfig-4g4s): carried BY THE CHECK, not matched later on
    /// the check NAME — one check name ("runtime root", "Landlock")
    /// covers several distinct failures whose repairs differ, so a
    /// name-substring table printed the same fix for all of them.
    /// `None` on every check without a known repair; the
    /// `known_fixes` table below is gone.
    pub fix: Option<String>,
}

impl Check {
    pub fn ok(name: &str, detail: impl Into<String>) -> Check {
        Check {
            level: Level::Ok,
            name: name.to_owned(),
            detail: detail.into(),
            hint: None,
            fix: None,
        }
    }

    pub fn warn(name: &str, detail: impl Into<String>, hint: impl Into<String>) -> Check {
        Check {
            level: Level::Warn,
            name: name.to_owned(),
            detail: detail.into(),
            hint: Some(hint.into()),
            fix: None,
        }
    }

    /// A probe that was not run because `blockers` failed.
    pub fn skip(name: &str, blockers: &[&str]) -> Check {
        Check {
            level: Level::Skip,
            name: name.to_owned(),
            detail: format!("not run (depends on: {})", blockers.join(", ")),
            hint: None,
            fix: None,
        }
    }

    pub fn fail(name: &str, detail: impl Into<String>, hint: impl Into<String>) -> Check {
        Check {
            level: Level::Fail,
            name: name.to_owned(),
            detail: detail.into(),
            hint: Some(hint.into()),
            fix: None,
        }
    }

    /// Attach the `doctor --fix` verb (the struct's own doc): the
    /// builder of the check names the repair, so the fix can never
    /// disagree with the failure it belongs to.
    pub fn with_fix(mut self, fix: impl Into<String>) -> Check {
        self.fix = Some(fix.into());
        self
    }

    /// The output line: `OK   name: detail`, `FAIL name: detail — hint`.
    pub fn line(&self) -> String {
        let tag = match self.level {
            Level::Ok => "OK  ",
            Level::Warn => "WARN",
            Level::Fail => "FAIL",
            Level::Skip => "SKIP",
        };
        match &self.hint {
            Some(hint) => format!("{tag} {}: {} — {hint}", self.name, self.detail),
            None => format!("{tag} {}: {}", self.name, self.detail),
        }
    }
}

/// A `== title ==` section and its checks.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Section {
    pub title: String,
    pub checks: Vec<Check>,
}

/// The output lines of `sections` plus the summary line, and the
/// number of `FAIL` and `WARN` checks.
pub fn render(sections: &[Section]) -> (Vec<String>, usize, usize) {
    let mut lines = Vec::new();
    let mut problems = 0;
    let mut warnings = 0;
    for section in sections {
        lines.push(format!("== {} ==", section.title));
        for check in &section.checks {
            match check.level {
                Level::Fail => problems += 1,
                Level::Warn => warnings += 1,
                Level::Ok | Level::Skip => {}
            }
            lines.push(check.line());
        }
    }
    lines.push(format!(
        "mysbx doctor: {problems} problem(s), {warnings} warning(s)"
    ));
    (lines, problems, warnings)
}

/// Resolve `name` the way `Command::new` would: a name with a `/` is
/// taken as a path, a bare name is looked up in `path_var`. `None`
/// when no executable regular file is found.
pub fn resolve_executable(name: &str, path_var: Option<&OsStr>) -> Option<PathBuf> {
    if name.is_empty() {
        return None;
    }
    if name.contains('/') {
        let path = PathBuf::from(name);
        return if is_executable(&path) {
            Some(path)
        } else {
            None
        };
    }
    let path_var = path_var?;
    std::env::split_paths(path_var)
        .map(|dir| dir.join(name))
        .find(|candidate| is_executable(candidate))
}

fn is_executable(path: &Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    std::fs::metadata(path)
        .map(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
        .unwrap_or(false)
}

/// The bwrap startup probe (args only, no program name): a throwaway
/// sandbox with the namespaces a run unshares — `--share-net` when the
/// run shares the network — running `shell -c 'exit 0'`.
pub fn bwrap_probe_argv(shell: &str, share_net: bool) -> Vec<String> {
    let mut argv = vec!["--unshare-all".to_owned()];
    if share_net {
        argv.push("--share-net".to_owned());
    }
    for arg in [
        "--die-with-parent",
        "--ro-bind",
        "/",
        "/",
        "--proc",
        "/proc",
        "--dev",
        "/dev",
        "--",
        shell,
        "-c",
        "exit 0",
    ] {
        argv.push(arg.to_owned());
    }
    argv
}

/// The OCI runtime settings of a podman backend run.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PodmanRuntime {
    pub runtime: String,
    pub runtime_flags: Vec<String>,
    pub cgroup_manager: Option<String>,
}

/// The runtime settings `sandbox` in lib.rs uses: runsc for gvisor,
/// the `MYSBX_KRUN_RUNTIME` pin (default `crun`) for krun; a rootless
/// gvisor run defaults to the `ignore-cgroups` runtime flag, a
/// rootless run of either variant to the `cgroupfs` manager. The
/// `Option` arguments are the pins, `None` when unset or empty.
pub fn podman_runtime(
    krun: bool,
    rootless: bool,
    krun_runtime: Option<&str>,
    cgroup_manager: Option<&str>,
    runtime_flags: Option<&str>,
) -> PodmanRuntime {
    let runtime = if krun {
        krun_runtime.unwrap_or("crun").to_owned()
    } else {
        "runsc".to_owned()
    };
    let default_flags = if !krun && rootless {
        "ignore-cgroups"
    } else {
        ""
    };
    let runtime_flags = runtime_flags
        .unwrap_or(default_flags)
        .split_whitespace()
        .map(str::to_owned)
        .collect();
    let cgroup_manager = match cgroup_manager {
        Some(manager) => Some(manager.to_owned()),
        None if rootless => Some("cgroupfs".to_owned()),
        None => None,
    };
    PodmanRuntime {
        runtime,
        runtime_flags,
        cgroup_manager,
    }
}

/// podman's global args for `rt`, in the order the run argv uses.
pub fn podman_global_args(rt: &PodmanRuntime) -> Vec<String> {
    let mut argv = vec![format!("--runtime={}", rt.runtime)];
    for flag in &rt.runtime_flags {
        argv.push("--runtime-flag".to_owned());
        argv.push(flag.clone());
    }
    if let Some(manager) = &rt.cgroup_manager {
        argv.push(format!("--cgroup-manager={manager}"));
    }
    argv
}

/// `podman --runtime=<name> info`: fails when podman does not know a
/// runtime of that name.
pub fn runtime_info_argv(runtime: &str) -> Vec<String> {
    vec![format!("--runtime={runtime}"), "info".to_owned()]
}

/// `podman image inspect --format {{.Id}} <image>`.
pub fn image_id_argv(image: &str) -> Vec<String> {
    ["image", "inspect", "--format", "{{.Id}}", image]
        .iter()
        .map(|s| s.to_string())
        .collect()
}

/// What a podman probe container runs with.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PodmanProbe<'a> {
    pub runtime: &'a PodmanRuntime,
    pub krun: bool,
    pub image: &'a str,
    pub shell: &'a str,
}

fn podman_probe_base(probe: &PodmanProbe<'_>, network: Option<&str>) -> Vec<String> {
    let mut argv = podman_global_args(probe.runtime);
    for arg in ["run", "--rm", "--pull=never", "--userns=keep-id"] {
        argv.push(arg.to_owned());
    }
    if probe.krun {
        argv.push("--annotation".to_owned());
        argv.push("run.oci.handler=krun".to_owned());
        argv.push("--group-add=keep-groups".to_owned());
    }
    argv.push("--read-only".to_owned());
    argv.push("--read-only-tmpfs=true".to_owned());
    if !probe.krun {
        argv.push("--cap-drop=ALL".to_owned());
        argv.push("--security-opt=no-new-privileges".to_owned());
    }
    if let Some(network) = network {
        argv.push("--network".to_owned());
        argv.push(network.to_owned());
    }
    argv.push(probe.image.to_owned());
    argv.push(probe.shell.to_owned());
    argv.push("-c".to_owned());
    argv
}

/// The podman startup probe (args only): a throwaway `--rm` container
/// of the run's image and runtime, without network, running `exit 0`.
pub fn startup_probe_argv(probe: &PodmanProbe<'_>) -> Vec<String> {
    let mut argv = podman_probe_base(probe, Some("none"));
    argv.push("exit 0".to_owned());
    argv
}

/// The podman endpoint probe (args only): like the startup probe, on
/// the run's network (`None` = podman's default), curling `endpoint`.
pub fn endpoint_probe_argv(
    probe: &PodmanProbe<'_>,
    network: Option<&str>,
    endpoint: &str,
) -> Vec<String> {
    let mut argv = podman_probe_base(probe, network);
    argv.push(CURL_CMD.to_owned());
    argv.push(endpoint.to_owned());
    argv
}

/// The model endpoint a run would see: the first of [`ENDPOINT_VARS`]
/// set in the backend pins (`KEY=VALUE` entries), the `[env]` of the
/// configuration, or the forwarded host environment — in that order
/// per variable. Returns `(variable, url)`.
pub fn model_endpoint(
    pinned: &[String],
    configured: &BTreeMap<String, String>,
    forwarded: &[(String, String)],
) -> Option<(String, String)> {
    for var in ENDPOINT_VARS {
        let prefix = format!("{var}=");
        let value = pinned
            .iter()
            .find_map(|entry| entry.strip_prefix(prefix.as_str()))
            .or_else(|| configured.get(*var).map(String::as_str))
            .or_else(|| {
                forwarded
                    .iter()
                    .find(|(name, _)| name.as_str() == *var)
                    .map(|(_, value)| value.as_str())
            });
        if let Some(value) = value.filter(|v| !v.is_empty()) {
            return Some((var.to_string(), value.to_owned()));
        }
    }
    None
}

/// Host and port of an `http://` or `https://` URL; `None` for any
/// other scheme or an unparsable authority.
pub fn host_port(url: &str) -> Option<(String, u16)> {
    let (rest, default_port) = if let Some(rest) = url.strip_prefix("http://") {
        (rest, 80)
    } else if let Some(rest) = url.strip_prefix("https://") {
        (rest, 443)
    } else {
        return None;
    };
    let authority = rest
        .split(|c: char| c == '/' || c == '?' || c == '#')
        .next()
        .unwrap_or("");
    let authority = authority.rsplit('@').next().unwrap_or(authority);
    if authority.is_empty() {
        return None;
    }
    if let Some(bracketed) = authority.strip_prefix('[') {
        let (host, after) = bracketed.split_once(']')?;
        if host.is_empty() {
            return None;
        }
        let port = if after.is_empty() {
            default_port
        } else {
            after.strip_prefix(':')?.parse().ok()?
        };
        return Some((host.to_owned(), port));
    }
    match authority.rsplit_once(':') {
        Some((host, port)) if !host.is_empty() => Some((host.to_owned(), port.parse().ok()?)),
        Some(_) => None,
        None => Some((authority.to_owned(), default_port)),
    }
}

/// The `/dev/kvm` check of the krun variant.
pub fn kvm_check(exists: bool, rw: bool) -> Check {
    if !exists {
        Check::fail(
            "/dev/kvm",
            "missing",
            "load the kvm module (kvm-intel / kvm-amd) and enable virtualization in the \
             firmware, or use the podman-gvisor backend",
        )
    } else if !rw {
        Check::fail(
            "/dev/kvm",
            "not readable+writable for this user",
            "add the user to the `kvm` group (or enable the seat udev ACL) and log in again",
        )
    } else {
        Check::ok("/dev/kvm", "readable+writable")
    }
}

/// The direct-krun rootfs check: the `MYSBX_KRUN_ROOTFS` pin is a
/// directory whose `bin/mysbx-init` entry the VM boots. `None` is
/// "no pin" (an unwrapped build — a blocker, the run refuses a
/// missing launcher too), a path that is not the expected shape
/// fails with the hint.
pub fn krun_rootfs_check(rootfs: Option<PathBuf>) -> Check {
    match rootfs {
        None => Check::fail(
            "rootfs",
            "no rootfs pinned (MYSBX_KRUN_ROOTFS)",
            "the Nix wrapper pins it when the host builds the direct backend \
             (myconfig.ai.dev.mysbx.krun.direct.rootfs), or set MYSBX_KRUN_ROOTFS",
        ),
        Some(path) if path.is_dir() && path.join("bin/mysbx-init").is_file() => {
            Check::ok("rootfs", path.display().to_string())
        }
        Some(path) => Check::fail(
            "rootfs",
            format!(
                "`{}` is not a krun rootfs (expected a directory with bin/mysbx-init)",
                path.display()
            ),
            "rebuild the rootfs (myconfig.ai.dev.mysbx.krun.direct.rootfs) or fix the \
             MYSBX_KRUN_ROOTFS pin",
        ),
    }
}

/// The guest-own store disk check (docs/design/guest-store.md):
/// `None` is the DEFAULT — no disk baked, every run keeps the
/// host-store share (backends.md D3), a green "host" line, not a
/// failure. A pin that is not a readable file is a fail with the
/// option that bakes the disk in the hint. Both VM backends share
/// the one pin (the guest side is shared, D9).
pub fn krun_store_disk_check(disk: Option<PathBuf>) -> Check {
    match disk {
        None => Check::ok("store", "host — the shared host store (no disk baked)"),
        Some(path) if path.is_file() => {
            Check::ok("store", format!("baked disk pinned ({})", path.display()))
        }
        Some(path) => Check::fail(
            "store",
            format!(
                "`{}` is not a readable file (MYSBX_VM_STORE_DISK)",
                path.display()
            ),
            "the Nix wrapper pins it when the host opts in \
             (myconfig.ai.dev.mysbx.vm.store.enable), or fix the \
             MYSBX_VM_STORE_DISK pin",
        ),
    }
}

/// The host's nested-KVM support (docs/design/config.md D27): the
/// `nested` module parameter of kvm-intel/kvm-amd. `None` = no
/// readable parameter (no kvm module, or nesting absent) — only a
/// warn, never a fail: nesting gates ONE opt-in config key, and a
/// host that never sets `nested-virt` must not see a red doctor
/// line over it. The run path REFUSES a `nested-virt = true` run
/// on an unsupported host that HONORS the key; doctor names the same
/// parameter so the refusal is diagnosable before it happens.
pub fn nested_virt_check(intel: Option<&str>, amd: Option<&str>) -> Check {
    let supported = [intel, amd].into_iter().flatten().any(|v| {
        let v = v.trim();
        v == "Y" || v == "1"
    });
    if supported {
        return Check::ok(
            "nested virt",
            "the host enables nested KVM (kvm_intel/kvm_amd nested = Y)",
        );
    }
    Check::warn(
        "nested virt",
        "not enabled on this host",
        "a `nested-virt = true` run needs /sys/module/kvm_intel/parameters/nested \
         (or kvm_amd) to read Y or 1 — set boot.extraModprobeConfig = \"options kvm-intel \
         nested=1\" (kvm-amd on AMD) and reload the kvm module; without it the run refuses",
    )
}

/// Whether a nono run of `merged` emits a TCP PORT rule — the only thing
/// that needs the Landlock V4 ABI. Mirrors `nono::network_flags`: the
/// profile grants the relay's port, and a shared network with an allowlist
/// grants its connect-ports. A shared network WITHOUT an allowlist emits
/// no nono network flag at all (nono allows egress by default; the fence
/// there is bwrap's namespace), so such a host needs no V4.
pub fn nono_needs_port_rules(merged: &merge::Merged) -> bool {
    nono_grants_a_port(merged.network, !merged.connect_ports.is_empty())
}

/// The pure half of [`nono_needs_port_rules`].
pub fn nono_grants_a_port(network: crate::config::Network, has_connect_ports: bool) -> bool {
    if network == crate::config::Network::ProxyOnly {
        return true;
    }
    network.is_shared() && has_connect_ports
}

/// The Landlock check of the nono backend; `abi` is the kernel's Landlock
/// ABI version, `None` when Landlock is unavailable, and `needs_port_rules`
/// says whether this configuration asks nono for a TCP PORT grant.
///
/// Landlock itself is required either way (nono's filesystem layer is
/// Landlock). ABI < 4 is only a failure when port rules are needed: the
/// V4 rules are what carry `--allow-connect-port`, so a config that emits
/// none runs fine on an older kernel.
pub fn landlock_check(abi: Option<i64>, needs_port_rules: bool) -> Check {
    match abi {
        Some(v) if v >= 4 || !needs_port_rules => Check::ok("Landlock", format!("ABI v{v}")),
        Some(v) => Check::fail(
            "Landlock",
            format!("ABI v{v} predates TCP port rules"),
            "this run asks nono for a port grant (`--allow-connect-port`, from \
             network = \"proxy-only\" or an allowlist's connect-ports), which needs \
             Landlock V4+; boot a newer kernel, or use the bubblewrap backend",
        )
        .with_fix(
            "no fix on this host: this kernel predates Landlock ABI v4 — boot a newer kernel, \
             or drop the port grant / use the bubblewrap backend",
        ),
        None => Check::fail(
            "Landlock",
            "not available in this kernel",
            "nono needs Landlock: boot a kernel with CONFIG_SECURITY_LANDLOCK and `landlock` \
             in the `lsm=` list, or use the bubblewrap backend",
        )
        .with_fix(
            "no fix on this host: the kernel has no Landlock — boot a kernel with \
             CONFIG_SECURITY_LANDLOCK and `landlock` in the `lsm=` list, or use the \
             bubblewrap backend",
        ),
    }
}

/// The user-namespace hint of the bwrap-based backends, from the
/// content of `/proc/sys/user/max_user_namespaces`; `None` when the
/// file is unreadable. Only a warning: the startup probe is the
/// verdict.
pub fn userns_check(max_user_namespaces: Option<&str>) -> Option<Check> {
    let value = max_user_namespaces?.trim();
    Some(if value == "0" {
        Check::warn(
            "user namespaces",
            "user.max_user_namespaces is 0",
            "bwrap needs unprivileged user namespaces (NixOS: security.allowUserNamespaces)",
        )
    } else {
        Check::ok(
            "user namespaces",
            format!("user.max_user_namespaces = {value}"),
        )
    })
}

fn short_id(id: &str) -> &str {
    id.get(..12).unwrap_or(id)
}

/// One live virtiofsd instance of a VM-backend run, as the doctor
/// reads it (bd myconfig-qq3i): the pid, its open-fd count and the
/// soft `Max open files` limit that stands for it. `None` marks a
/// limit the doctor could not read — a daemon without a readable
/// limit never decides the verdict.
#[derive(Debug, Clone, PartialEq, Eq)]
struct VirtiofsdFd {
    pid: u32,
    fds: u64,
    soft: Option<u64>,
}

/// The virtiofsd instances of THIS backend's runs under a proc
/// tree: `/proc/<pid>/exe` basename `virtiofsd` (the pinned store
/// binary — unwrapped, unlike the launchers) whose cmdline carries
/// the backend's per-run runtime dir spelling
/// (`mysbx-microvm-qemu-<launcher-pid>/` or the `-ch-` twin — the
/// socket path names it). `backend_dir_prefix` is that
/// `mysbx-<backend>-` spelling; the filter keeps other backends'
/// and foreign virtiofsds out of the section's verdict.
fn virtiofsd_instances(proc: &Path, backend_dir_prefix: &str) -> Vec<VirtiofsdFd> {
    let mut found = Vec::new();
    let Ok(entries) = std::fs::read_dir(proc) else {
        return found;
    };
    for entry in entries.flatten() {
        let pid = match entry.file_name().to_string_lossy().parse::<u32>() {
            Ok(pid) => pid,
            Err(_) => continue,
        };
        let dir = entry.path();
        // readlink(exe) resolves the binary even after an exec;
        // a vanished process between read_dir and here is skipped
        // like any unreadable one
        let Ok(exe) = std::fs::read_link(dir.join("exe")) else {
            continue;
        };
        if exe.file_name().and_then(|n| n.to_str()) != Some("virtiofsd") {
            continue;
        }
        let Ok(cmdline) = std::fs::read(dir.join("cmdline")) else {
            continue;
        };
        // NUL-separated argv: the socket-path argument names the
        // launcher's per-run dir, the one spelling that ties a
        // daemon to THIS backend
        let argv: Vec<String> = cmdline
            .split(|b: &u8| *b == 0)
            .map(|a| String::from_utf8_lossy(a).into_owned())
            .collect();
        if !argv.iter().any(|a| a.contains(backend_dir_prefix)) {
            continue;
        }
        let fds = std::fs::read_dir(dir.join("fd"))
            .map(|d| d.count() as u64)
            .unwrap_or(0);
        let soft = soft_nofile(&dir);
        found.push(VirtiofsdFd { pid, fds, soft });
    }
    found
}

/// The soft `Max open files` limit of a proc entry (the doctor's
/// read-only view — no rlimit syscall of our own). The field is
/// the line's fourth token; an "unlimited" spelling parses to
/// `None`, which the check treats as "never near a ceiling".
fn soft_nofile(proc_dir: &Path) -> Option<u64> {
    let limits = std::fs::read_to_string(proc_dir.join("limits")).ok()?;
    let line = limits.lines().find(|l| l.starts_with("Max open files"))?;
    line.split_whitespace()
        .nth(3)
        .and_then(|v| v.parse::<u64>().ok())
}

/// The fd-headroom check over the discovered instances (bd
/// myconfig-qq3i): every daemon at or past this share of its soft
/// limit raises the WARN.
const VIRTIOFSD_WARN_PCT: u64 = 90;

/// Every daemon at or past [`VIRTIOFSD_WARN_PCT`] of its soft limit
/// raises the WARN (each one is named — two hot daemons must not
/// hide each other); otherwise an OK names the worst ratio. A
/// backend whose sandboxes are not up is a SKIP, never a FAIL —
/// but daemons whose limits the doctor cannot read are reported
/// as such, never silently healthy.
fn virtiofsd_fd_check(instances: &[VirtiofsdFd]) -> Check {
    if instances.is_empty() {
        return Check::skip("virtiofsd fds", &["no running sandbox of this backend"]);
    }
    let pct_of = |i: &VirtiofsdFd| i.fds * 100 / i.soft.unwrap_or(1);
    let ratable: Vec<&VirtiofsdFd> = instances.iter().filter(|i| i.soft.is_some()).collect();
    let hot: Vec<&VirtiofsdFd> = ratable
        .iter()
        .copied()
        .filter(|i| pct_of(i) >= VIRTIOFSD_WARN_PCT)
        .collect();
    let worst = ratable.iter().copied().max_by_key(|i| pct_of(i));
    if let Some(worst) = worst {
        if !hot.is_empty() {
            let pids: Vec<String> = hot
                .iter()
                .map(|i| {
                    format!(
                        "pid {} holds {} fds — {}% of its {} soft limit",
                        i.pid,
                        i.fds,
                        pct_of(i),
                        i.soft.unwrap_or(0)
                    )
                })
                .collect();
            return Check::warn(
                "virtiofsd fds",
                pids.join("; "),
                "virtiofsd pins one fd per guest-visited inode with no \
                 eviction; near the ceiling the guest store wedges with ENFILE \
                 (bd myconfig-qq3i) — drop guest caches (the inode watchdog) or \
                 restart the sandbox run before the ceiling",
            );
        }
        return Check::ok(
            "virtiofsd fds",
            format!(
                "{} daemon(s), worst pid {} at {} of {} fds ({}%)",
                instances.len(),
                worst.pid,
                worst.fds,
                worst.soft.unwrap_or(0),
                pct_of(worst)
            ),
        );
    }
    // daemons are running but no limit of theirs is readable
    let pids: Vec<String> = instances.iter().map(|i| i.pid.to_string()).collect();
    Check::warn(
        "virtiofsd fds",
        format!(
            "{} daemon(s) running (pid {}) but no soft fd limit readable",
            instances.len(),
            pids.join(", pid ")
        ),
        "cannot judge fd headroom without /proc/<pid>/limits — check \
         the daemon runs as this user",
    )
}

/// Whether a `podman image inspect` error says the image is absent.
fn image_unknown(error: &str) -> bool {
    let error = error.to_ascii_lowercase();
    error.contains("image not known") || error.contains("no such image")
}

/// The image check of the podman backends: `inspect` is the image ID
/// `podman image inspect` printed, or its error line when it failed;
/// `expected` is the `MYSBX_PODMAN_IMAGE_ID` pin.
pub fn image_check(image: &str, inspect: Result<&str, &str>, expected: Option<&str>) -> Check {
    let loaded = match inspect {
        Ok(loaded) => loaded,
        Err(error) if image_unknown(error) => {
            return Check::fail(
                "image",
                format!("{image} is not in the podman store ({error})"),
                "run: mysbx podman-load-image",
            );
        }
        Err(error) => {
            return Check::fail(
                "image",
                format!("`podman image inspect {image}` failed: {error}"),
                "check that podman works for this user (podman info)",
            );
        }
    };
    let loaded = loaded.trim();
    let loaded = loaded.strip_prefix("sha256:").unwrap_or(loaded);
    match expected {
        None => Check::ok(
            "image",
            format!(
                "{image} present ({}; no MYSBX_PODMAN_IMAGE_ID pin, freshness not checked)",
                short_id(loaded)
            ),
        ),
        Some(expected) if expected == loaded => {
            Check::ok("image", format!("{image} current ({})", short_id(loaded)))
        }
        Some(expected) => Check::warn(
            "image",
            format!(
                "{image} is stale: loaded {}, this build expects {}",
                short_id(loaded),
                short_id(expected)
            ),
            "run: mysbx podman-load-image",
        ),
    }
}

/// The kernel's Landlock ABI version (`landlock_create_ruleset` with
/// `LANDLOCK_CREATE_RULESET_VERSION`), `None` when unsupported.
fn landlock_abi() -> Option<i64> {
    use std::os::raw::c_long;
    extern "C" {
        fn syscall(num: c_long, ...) -> c_long;
    }
    const SYS_LANDLOCK_CREATE_RULESET: c_long = 444;
    const LANDLOCK_CREATE_RULESET_VERSION: u32 = 1;
    let abi = unsafe {
        syscall(
            SYS_LANDLOCK_CREATE_RULESET,
            std::ptr::null::<u8>(),
            0usize,
            LANDLOCK_CREATE_RULESET_VERSION,
        )
    };
    if abi > 0 {
        Some(abi as i64)
    } else {
        None
    }
}

/// Resolve `host` in a helper thread, bounded by `timeout`: a hanging
/// resolver leaves the thread behind instead of blocking the doctor.
fn resolve_bounded(
    host: &str,
    port: u16,
    timeout: Duration,
) -> Result<Vec<std::net::SocketAddr>, String> {
    use std::net::ToSocketAddrs;
    let (tx, rx) = mpsc::channel();
    let owned = host.to_owned();
    std::thread::spawn(move || {
        let resolved = (owned.as_str(), port)
            .to_socket_addrs()
            .map(|addrs| addrs.collect::<Vec<_>>());
        let _ = tx.send(resolved);
    });
    match rx.recv_timeout(timeout) {
        Ok(Ok(addrs)) => Ok(addrs),
        Ok(Err(e)) => Err(format!("cannot resolve {host}: {e}")),
        Err(_) => Err(format!(
            "resolving {host} timed out after {} s",
            timeout.as_secs()
        )),
    }
}

fn tcp_reachable(host: &str, port: u16) -> Result<(), String> {
    use std::net::TcpStream;
    let addrs = resolve_bounded(host, port, RESOLVE_TIMEOUT)?;
    let mut last = format!("{host} resolves to no address");
    for addr in addrs {
        match TcpStream::connect_timeout(&addr, Duration::from_secs(3)) {
            Ok(_) => return Ok(()),
            Err(e) => last = format!("{addr}: {e}"),
        }
    }
    Err(last)
}

/// The outcome of one probe command.
struct Probe {
    ok: bool,
    timed_out: bool,
    stdout: String,
    stderr: String,
}

impl Probe {
    /// The detail of a failed probe: the timeout, or the last line of
    /// its stderr.
    fn error(&self) -> String {
        if self.timed_out {
            format!("timed out after {} s", PROBE_TIMEOUT.as_secs())
        } else {
            error_line(&self.stderr)
        }
    }
}

/// Read `pipe` to its end in a helper thread; the receiver gets the
/// bytes once the pipe closes.
fn read_pipe<R: Read + Send + 'static>(pipe: Option<R>) -> mpsc::Receiver<Vec<u8>> {
    let (tx, rx) = mpsc::channel();
    if let Some(mut pipe) = pipe {
        std::thread::spawn(move || {
            let mut buf = Vec::new();
            let _ = pipe.read_to_end(&mut buf);
            let _ = tx.send(buf);
        });
    }
    rx
}

/// Run one probe command bounded by [`PROBE_TIMEOUT`]; a command that
/// outlives it is killed. Output a detached grandchild keeps open is
/// given a short grace period, then dropped.
fn run_probe(bin: &Path, argv: &[String]) -> Probe {
    let spawned = Command::new(bin)
        .args(argv)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn();
    let mut child = match spawned {
        Ok(child) => child,
        Err(e) => {
            return Probe {
                ok: false,
                timed_out: false,
                stdout: String::new(),
                stderr: format!("cannot run {}: {e}", bin.display()),
            };
        }
    };
    let stdout = read_pipe(child.stdout.take());
    let stderr = read_pipe(child.stderr.take());
    let deadline = Instant::now() + PROBE_TIMEOUT;
    let (ok, timed_out) = loop {
        match child.try_wait() {
            Ok(Some(status)) => break (status.success(), false),
            Ok(None) if Instant::now() < deadline => {
                std::thread::sleep(Duration::from_millis(20));
            }
            Ok(None) => {
                let _ = child.kill();
                let _ = child.wait();
                break (false, true);
            }
            Err(_) => {
                let _ = child.kill();
                let _ = child.wait();
                break (false, false);
            }
        }
    };
    let grace = Duration::from_secs(2);
    let text = |rx: mpsc::Receiver<Vec<u8>>| {
        let bytes = rx.recv_timeout(grace).unwrap_or_default();
        String::from_utf8_lossy(&bytes).trim().to_owned()
    };
    Probe {
        ok,
        timed_out,
        stdout: text(stdout),
        stderr: text(stderr),
    }
}

/// The last non-empty line of a probe's stderr, shortened — the line
/// podman and bwrap put their error on.
fn error_line(stderr: &str) -> String {
    let line = stderr
        .lines()
        .rev()
        .map(str::trim)
        .find(|l| !l.is_empty())
        .unwrap_or("no error output");
    let mut out: String = line.chars().take(200).collect();
    if line.chars().count() > 200 {
        out.push('…');
    }
    out
}

/// The binary check shared by every backend: resolve the pin (or its
/// PATH fallback) and report it. Returns the resolved path.
fn binary_check(
    checks: &mut Vec<Check>,
    name: &str,
    pin: &str,
    fallback: &str,
    hint: &str,
) -> Option<PathBuf> {
    let value = crate::env_or(pin, fallback);
    let path_var = std::env::var_os("PATH");
    match resolve_executable(&value, path_var.as_deref()) {
        Some(path) => {
            checks.push(Check::ok(name, path.display().to_string()));
            Some(path)
        }
        None => {
            checks.push(
                Check::fail(
                    name,
                    format!("`{value}` is not an executable file ({pin} or PATH)"),
                    hint,
                )
                // The backend binaries are wrapper pins: the Nix
                // option names the module that provides them.
                .with_fix(format!(
                    "install {}, or enable the Nix option that pins {pin}",
                    fallback
                )),
            );
            None
        }
    }
}

/// bwrap binary, sandbox shell, user namespaces and the startup
/// probe — shared by the bubblewrap and nono backends. `share_net` is
/// the run's network sense.
fn bwrap_checks(checks: &mut Vec<Check>, share_net: bool) {
    let bwrap = binary_check(
        checks,
        "bwrap binary",
        "MYSBX_BWRAP",
        "bwrap",
        "install bubblewrap or set MYSBX_BWRAP (the Nix wrapper pins it)",
    );
    let shell = binary_check(
        checks,
        "sandbox shell",
        "MYSBX_SHELL",
        "/bin/sh",
        "set MYSBX_SHELL to an executable shell (the Nix wrapper pins it)",
    );
    let userns = std::fs::read_to_string("/proc/sys/user/max_user_namespaces").ok();
    if let Some(check) = userns_check(userns.as_deref()) {
        checks.push(check);
    }
    let (bwrap, shell) = match (bwrap, shell) {
        (Some(bwrap), Some(shell)) => (bwrap, shell),
        (bwrap, _) => {
            let blocker = if bwrap.is_none() {
                "bwrap binary"
            } else {
                "sandbox shell"
            };
            checks.push(Check::skip("startup probe", &[blocker]));
            return;
        }
    };
    let argv = bwrap_probe_argv(&shell.to_string_lossy(), share_net);
    let probe = run_probe(&bwrap, &argv);
    checks.push(if probe.ok {
        Check::ok(
            "startup probe",
            "a throwaway bwrap sandbox started and exited 0",
        )
    } else {
        Check::fail(
            "startup probe",
            probe.error(),
            "bwrap cannot create its namespaces: check unprivileged user namespaces \
             and that no outer sandbox forbids nesting",
        )
    });
    checks.extend(bwrap_orphan_checks(&std::path::Path::new("/proc")));
}

/// One bwrap process whose option segment carries the mysbx argv
/// signature and whose ppid is 1 — a sandbox whose supervisor died
/// and was reparented to host init (detach.md F1).
#[derive(Debug, Clone, PartialEq, Eq)]
struct BwrapOrphan {
    pid: u32,
    /// The repo root from the `--bind <src> <dest>` whose dest is the
    /// payload's `--chdir` target, or `None` when the argv names no
    /// such bind (a hand-made or old argv).
    repo: Option<String>,
}

/// The ppid of a `/proc/<pid>/stat` line: the state char sits in
/// parentheses (a comm may contain spaces or parens, so split at the
/// LAST `)`), then the state, then the parent pid.
fn stat_ppid(stat: &str) -> Option<u32> {
    let (_, rest) = stat.rsplit_once(')')?;
    let mut fields = rest.split_whitespace();
    let _state = fields.next()?;
    fields.next()?.parse::<u32>().ok()
}

/// The bwrap option segment of an argv: everything before the first
/// `--` (the payload separator). Payload arguments after `--` are the
/// payload's business, never a bwrap option.
fn bwrap_options(argv: &[String]) -> &[String] {
    match argv.iter().position(|a| a == "--") {
        Some(i) => &argv[..i],
        None => argv,
    }
}

/// Whether an argv is the bubblewrap argv of a mysbx run: in the
/// OPTION segment (before `--`), `bwrap`'s `--clearenv` + `--unshare-all`
/// (bwrap.rs builds both for every backend's argv) plus the mysbx
/// sandbox home tmpfs (`--tmpfs /mysbx-home`, `SANDBOX_HOME`). An
/// unrelated bwrap whose payload arguments merely mention the flags is
/// not ours.
fn is_mysbx_bwrap_argv(argv: &[String]) -> bool {
    let opts = bwrap_options(argv);
    let has = |flag: &str| opts.iter().any(|a| a == flag);
    let sandbox_home_tmpfs = opts
        .windows(2)
        .any(|w| w[0] == "--tmpfs" && w[1] == "/mysbx-home");
    has("--clearenv") && has("--unshare-all") && sandbox_home_tmpfs
}

/// The repo root named by a mysbx bwrap argv: the destination of a
/// `--bind SRC DEST` that equals the payload's `--chdir` target. The
/// live and task runs bind the repo at its own host path (`SRC ==
/// DEST`); a clone run binds the session clone (`SRC`) at the repo's
/// host path (`DEST`), so matching the DEST covers both. `None` when
/// the argv carries no such bind — conservative, no guessing from
/// unrelated paths.
fn argv_repo(chdir: &str, argv: &[String]) -> Option<String> {
    let opts = bwrap_options(argv);
    let mut i = 0;
    while i + 2 < opts.len() {
        if opts[i] == "--bind" && opts[i + 2] == chdir {
            return Some(chdir.to_owned());
        }
        i += 1;
    }
    None
}

/// The `--chdir` target of a bwrap argv's option segment, if any.
fn argv_chdir(argv: &[String]) -> Option<&str> {
    bwrap_options(argv)
        .iter()
        .position(|a| a == "--chdir")
        .and_then(|i| bwrap_options(argv).get(i + 1))
        .map(String::as_str)
}

/// The orphaned bwrap sandboxes under `proc` (detach.md F1): exe
/// basename `bwrap`, the mysbx option-segment signature, and ppid 1.
fn bwrap_orphans(proc: &Path) -> Vec<BwrapOrphan> {
    let mut found = Vec::new();
    let Ok(entries) = std::fs::read_dir(proc) else {
        return found;
    };
    for entry in entries.flatten() {
        let pid = match entry.file_name().to_string_lossy().parse::<u32>() {
            Ok(pid) => pid,
            Err(_) => continue,
        };
        let dir = entry.path();
        let Ok(exe) = std::fs::read_link(dir.join("exe")) else {
            continue;
        };
        if exe.file_name().and_then(|n| n.to_str()) != Some("bwrap") {
            continue;
        }
        let Ok(stat) = std::fs::read_to_string(dir.join("stat")) else {
            continue;
        };
        if stat_ppid(&stat) != Some(1) {
            continue;
        }
        let Ok(cmdline) = std::fs::read(dir.join("cmdline")) else {
            continue;
        };
        let argv: Vec<String> = cmdline
            .split(|b: &u8| *b == 0)
            .map(|a| String::from_utf8_lossy(a).into_owned())
            .collect();
        if !is_mysbx_bwrap_argv(&argv) {
            continue;
        }
        let repo = argv_chdir(&argv).and_then(|chdir| argv_repo(chdir, &argv));
        found.push(BwrapOrphan { pid, repo });
    }
    found.sort_by_key(|o| o.pid);
    found
}

/// The doctor check for orphaned bwrap sandboxes: a WARN per orphan
/// (never a FAIL — an orphan does not stop the next start), an OK
/// when none, and no check when the proc root is unreadable.
fn bwrap_orphan_checks(proc: &Path) -> Vec<Check> {
    let orphans = bwrap_orphans(proc);
    if orphans.is_empty() {
        return vec![Check::ok(
            "orphaned sandboxes",
            "none (no mysbx bwrap process reparented to host init)",
        )];
    }
    orphans
        .iter()
        .map(|o| {
            let repo = match &o.repo {
                Some(repo) => format!("repo {repo}"),
                None => "repo unknown (argv names no matching bind)".to_owned(),
            };
            Check::warn(
                "orphaned sandbox",
                format!(
                    "pid {} ({repo}) — a bwrap monitor died and pid 1 was reparented",
                    o.pid
                ),
                format!("kill -9 {}", o.pid),
            )
        })
        .collect()
}

/// `podman ps -a` over the repo's own containers: the stable
/// `mysbx.repo=<fnv1a10>` label (podman_gvisor.rs writes it on every
/// run) finds leftovers of a killed run — conmon daemonizes the
/// container and `--rm` fires only when the payload exits (detach.md
/// F1). One line per container: `<name>\t<status>`.
pub fn podman_leftovers_argv(repo_id: &str) -> Vec<String> {
    [
        "ps",
        "-a",
        "--filter",
        &format!("label=mysbx.repo={repo_id}"),
        "--format",
        "{{.Names}}\t{{.Status}}",
    ]
    .iter()
    .map(|s| s.to_string())
    .collect()
}

/// One leftover container of this repo: its name and podman's status
/// text.
#[derive(Debug, Clone, PartialEq, Eq)]
struct PodmanLeftover {
    name: String,
    status: String,
}

/// Parse one `podman ps` output line (`<name>\t<status>`) — a blank
/// line or a line without a tab is not a container row.
fn parse_podman_leftover(line: &str) -> Option<PodmanLeftover> {
    let (name, status) = line.split_once('\t')?;
    let name = name.trim();
    if name.is_empty() {
        return None;
    }
    Some(PodmanLeftover {
        name: name.to_owned(),
        status: status.trim().to_owned(),
    })
}

/// The leftover containers in `podman ps` output: one per non-empty
/// line.
fn podman_leftovers(text: &str) -> Vec<PodmanLeftover> {
    text.lines().filter_map(parse_podman_leftover).collect()
}

/// The doctor check for leftover containers of THIS repo: a WARN per
/// leftover with the remove command (read-only: doctor never removes
/// anything), an OK when the list is clean. `podman` is `None` when the
/// runtime binary is missing (not applicable). `repo_id` is `None`
/// outside a repo (nothing to filter by — not applicable).
fn podman_leftover_checks(podman: Option<&Path>, repo_id: Option<&str>) -> Vec<Check> {
    let Some(podman) = podman else {
        return vec![Check::ok(
            "leftover containers",
            "not applicable: no podman binary",
        )];
    };
    let Some(repo_id) = repo_id else {
        return vec![Check::ok(
            "leftover containers",
            "not applicable: no repository in the current directory",
        )];
    };
    let answer = run_probe(podman, &podman_leftovers_argv(repo_id));
    if !answer.ok {
        return vec![Check::ok(
            "leftover containers",
            format!("not applicable: podman ps failed: {}", answer.error()),
        )];
    }
    let leftovers = podman_leftovers(&answer.stdout);
    if leftovers.is_empty() {
        return vec![Check::ok(
            "leftover containers",
            format!("none for repo label mysbx.repo={repo_id}"),
        )];
    }
    leftovers
        .iter()
        .map(|l| {
            Check::warn(
                "leftover container",
                format!("{} ({}) — label mysbx.repo={repo_id}", l.name, l.status),
                format!("remove with: podman rm -f {}", l.name),
            )
        })
        .collect()
}

/// nono binary, profile and Landlock.
fn nono_checks(checks: &mut Vec<Check>, merged: &merge::Merged) {
    binary_check(
        checks,
        "nono binary",
        "MYSBX_NONO",
        "nono",
        "install nono or set MYSBX_NONO (the Nix wrapper pins it)",
    );
    let profile = crate::env_or("MYSBX_NONO_PROFILE", "default");
    if profile.contains('/') {
        checks.push(if Path::new(&profile).is_file() {
            Check::ok("nono profile", profile)
        } else {
            Check::fail(
                "nono profile",
                format!("{profile} does not exist"),
                "point MYSBX_NONO_PROFILE at an existing profile file or a profile name",
            )
        });
    } else {
        checks.push(Check::ok(
            "nono profile",
            format!("`{profile}` (a profile name, resolved by nono)"),
        ));
    }
    checks.push(landlock_check(
        landlock_abi(),
        nono_needs_port_rules(merged),
    ));
}

/// The model endpoint of the bwrap-based backends: they share the
/// host network, so a host-side TCP connect is the same path.
fn host_endpoint_check(
    checks: &mut Vec<Check>,
    merged: &merge::Merged,
    forwarded: &[(String, String)],
) {
    if !merged.network.is_shared() {
        checks.push(Check::ok(
            "model endpoint",
            format!(
                "not applicable: the network is {} (network = {})",
                if merged.network.is_none() {
                    "denied"
                } else {
                    "proxy-only"
                },
                // The bool spellings render `false`/`true`; only the
                // profile's string form prints a quoted string.
                if merged.network.is_none() {
                    "false"
                } else {
                    "\"proxy-only\""
                }
            ),
        ));
        return;
    }
    let Some((var, url)) = model_endpoint(&[], &merged.env, forwarded) else {
        checks.push(Check::ok(
            "model endpoint",
            format!(
                "not applicable: none of {} is configured",
                ENDPOINT_VARS.join(", ")
            ),
        ));
        return;
    };
    let Some((host, port)) = host_port(&url) else {
        checks.push(Check::warn(
            "model endpoint",
            format!("{var}={url} is not an http(s) URL"),
            "set it to http://HOST:PORT/…",
        ));
        return;
    };
    checks.push(match tcp_reachable(&host, port) {
        Ok(()) => Check::ok(
            "model endpoint",
            format!("{var}={url} accepts connections (the sandbox shares the host network)"),
        ),
        Err(e) => Check::warn(
            "model endpoint",
            format!("{var}={url}: {e}"),
            "start the model proxy (e.g. litellm.service) or fix the URL",
        ),
    });
}

/// The `network = "proxy-only"` channel check (docs/design/config.md
/// D20, bd myconfig-mo3.2.6; the required broker since bd
/// myconfig-ps3i): the wrapper pins `MYSBX_EGRESS_SOCKET_NAME`,
/// `MYSBX_EGRESS_PORT`, `MYSBX_EGRESS_RELAY` and `MYSBX_EGRESS_ETC`.
/// Report what a `proxy-only` run would use, and probe THROUGH a
/// short-lived per-run broker with a `GET /v1/models` — a host-side
/// probe of the same channel the sandbox reaches, so a broken broker,
/// an old Landlock kernel or a stopped model proxy surfaces here
/// rather than as a sandboxed agent that cannot reach its model.
fn egress_check(checks: &mut Vec<Check>) {
    let (Some(socket_name), Some(port), Some(relay), Some(etc_dir)) = (
        crate::env_opt("MYSBX_EGRESS_SOCKET_NAME"),
        crate::env_opt("MYSBX_EGRESS_PORT"),
        crate::env_opt("MYSBX_EGRESS_RELAY"),
        crate::env_opt("MYSBX_EGRESS_ETC"),
    ) else {
        checks.push(Check::warn(
            "egress channel",
            "network = \"proxy-only\" is not pinned on this host",
            "enable services.litellm and rebuild so the wrapper pins \
             MYSBX_EGRESS_SOCKET_NAME/PORT/RELAY/ETC/BROKER",
        ));
        return;
    };
    // The name pin's shape is the same rule a run enforces in step 4b
    // (`validate_egress_socket`): one plain file-name component.
    if let Err(message) = crate::validate_egress_socket("MYSBX_EGRESS_SOCKET_NAME", &socket_name) {
        checks.push(Check::fail("egress socket name", message, "fix the pin"));
    }
    // The sandbox's name lookup files (bound over /etc/hosts and
    // /etc/nsswitch.conf in a proxy-only run).
    let etc = Path::new(&etc_dir);
    checks.push(
        if etc.join("hosts").is_file() && etc.join("nsswitch.conf").is_file() {
            Check::ok(
                "egress name lookup",
                format!("{etc_dir} (localhost = 127.0.0.1, no DNS)"),
            )
        } else {
            Check::fail(
                "egress name lookup",
                format!("{etc_dir} lacks hosts or nsswitch.conf"),
                "rebuild mysbx from a store that carries mysbx-egress-etc",
            )
        },
    );
    // The relay binary must be the pinned store path (the run needs it).
    checks.push(if Path::new(&relay).is_file() {
        Check::ok(
            "egress relay",
            format!("{relay} (listens on 127.0.0.1:{port} in a proxy-only run)"),
        )
    } else {
        Check::fail(
            "egress relay",
            format!("{relay} does not exist"),
            "rebuild mysbx from a store that carries mysbx-egress-relay",
        )
    });
    // The per-run broker (docs/design/egress.md E1/E5, bd
    // myconfig-n8kv.1.4): a build that pins it needs the binary, a kernel
    // whose Landlock ABI can confine it, and a probe THROUGH it. Each is
    // its own line so a host with a broken broker says which part is
    // wrong, and the probe is SKIPped when a dependency already failed
    // (the `Check::skip` contract). The broker is REQUIRED since the
    // static forwarder unit went away (bd myconfig-ps3i): a build without
    // the pin cannot serve the profile at all.
    let broker = crate::env_opt("MYSBX_EGRESS_BROKER");
    let mut broker_ok = true;
    match broker.as_deref() {
        Some(broker) if is_executable(Path::new(broker)) => checks.push(Check::ok(
            "egress broker",
            format!("{broker} (one process per proxy-only run)"),
        )),
        Some(broker) => {
            broker_ok = false;
            checks.push(Check::fail(
                "egress broker",
                format!("{broker} is not an executable file"),
                "rebuild mysbx from a store that carries mysbx-egress-broker",
            ));
        }
        None => {
            broker_ok = false;
            checks.push(Check::fail(
                "egress broker",
                "MYSBX_EGRESS_BROKER is not pinned",
                "rebuild mysbx from a host config that runs LiteLLM; the static \
                 forwarder unit is gone, so the broker is the only channel",
            ));
        }
    }
    // The broker confines ITSELF with Landlock TCP port rules, so the ABI
    // floor is a broker requirement only.
    if broker.is_some() {
        match landlock_abi() {
            Some(abi) if abi >= crate::landlock::ABI_NET_PORTS => checks.push(Check::ok(
                "egress broker confinement",
                format!("Landlock ABI {abi} confines the broker to one TCP port"),
            )),
            Some(abi) => {
                broker_ok = false;
                checks.push(Check::fail(
                    "egress broker confinement",
                    format!(
                        "Landlock ABI {abi} has no TCP port rules (ABI {} = Linux 6.7 or newer)",
                        crate::landlock::ABI_NET_PORTS
                    ),
                    "a proxy-only run with the broker is refused on this kernel; \
                     use network = \"shared\" or a newer kernel",
                ));
            }
            None => {
                broker_ok = false;
                checks.push(Check::fail(
                    "egress broker confinement",
                    "Landlock is unavailable on this kernel",
                    "a proxy-only run with the broker is refused without Landlock",
                ));
            }
        }
    }
    if !broker_ok {
        checks.push(Check::skip(
            "egress channel probe",
            &["the egress broker or its confinement"],
        ));
        return;
    }
    // With a broker, probe THROUGH it: start one short-lived instance on a
    // throwaway socket, make the same `GET /v1/models` a sandboxed agent
    // makes, and stop it. That exercises the whole path the run will use —
    // the binary, its confinement, its upstream — instead of just asking
    // whether the host's static socket answers (docs/design/egress.md E5).
    let Some(broker) = broker else {
        // `broker_ok` is false here — the None arm already pushed the
        // FAIL; the probe is SKIPped (below, on `!broker_ok`).
        return;
    };
    checks.push(probe_through_broker(&broker, &port));
}

/// Start the per-run broker on a throwaway directory under
/// `$XDG_RUNTIME_DIR`, make one `GET /v1/models` through its socket and
/// stop it (docs/design/egress.md E5). The verdict names what failed:
/// the broker never came up, the request failed, or it answered.
fn probe_through_broker(broker: &str, port: &str) -> Check {
    let Some(runtime) = std::env::var_os("XDG_RUNTIME_DIR") else {
        return Check::skip("egress channel probe", &["$XDG_RUNTIME_DIR"]);
    };
    let runtime = Path::new(&runtime);
    if !runtime.is_absolute() {
        return Check::skip("egress channel probe", &["an absolute $XDG_RUNTIME_DIR"]);
    }
    let port = match port.parse::<u16>() {
        Ok(port) if port != 0 => port,
        _ => return Check::skip("egress channel probe", &["a pinned MYSBX_EGRESS_PORT"]),
    };
    let Some(dir) = crate::egress_run_dir_under(runtime, std::process::id()) else {
        return Check::skip("egress channel probe", &["an absolute $XDG_RUNTIME_DIR"]);
    };
    // A directory of its own: doctor must not disturb a live run's.
    let dir = dir.with_file_name(format!("doctor-{}", std::process::id()));
    if std::fs::create_dir_all(&dir).is_err() {
        return Check::skip("egress channel probe", &["a writable $XDG_RUNTIME_DIR"]);
    }
    let _ = std::fs::set_permissions(
        &dir,
        <std::fs::Permissions as std::os::unix::fs::PermissionsExt>::from_mode(0o700),
    );
    let socket = dir.join("probe.sock");
    let log = dir.join("probe.jsonl");
    // A named pipe would be more code than it is worth here; the broker
    // writes ONE line to stderr on a refusal, so a file it appends to is
    // enough to quote it back.
    let stderr_path = dir.join("probe.stderr");
    let stderr_file = match std::fs::File::create(&stderr_path) {
        Ok(file) => file,
        Err(_) => {
            let _ = std::fs::remove_dir_all(&dir);
            return Check::skip("egress channel probe", &["a writable probe directory"]);
        }
    };
    let child = std::process::Command::new(broker)
        .arg("--listen")
        .arg(&socket)
        .arg("--upstream")
        .arg(format!("127.0.0.1:{port}"))
        .arg("--decision-log")
        .arg(&log)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::from(stderr_file))
        .spawn();
    let mut child = match child {
        Ok(child) => child,
        Err(e) => {
            let _ = std::fs::remove_dir_all(&dir);
            return Check::fail(
                "egress channel probe",
                format!("cannot start {broker}: {e}"),
                "rebuild mysbx from a store that carries mysbx-egress-broker",
            );
        }
    };
    // The broker writes its `listen` line after `bind(2)`, so the log is
    // the readiness signal (a stale socket cannot fool it).
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    let mut bound = false;
    while std::time::Instant::now() < deadline {
        if std::fs::read_to_string(&log)
            .map(|text| text.contains("\"event\":\"listen\""))
            .unwrap_or(false)
        {
            bound = true;
            break;
        }
        if let Ok(Some(_)) = child.try_wait() {
            break;
        }
        std::thread::sleep(Duration::from_millis(50));
    }
    // A broker that never bound is a FAIL with ITS OWN diagnosis: it
    // refused, and its one stderr line says why (a Landlock ABI, the run
    // directory, the socket path) — "start the model proxy" would be the
    // wrong advice for it.
    if !bound {
        let _ = child.kill();
        let _ = child.wait();
        let why = std::fs::read_to_string(&stderr_path).unwrap_or_default();
        let _ = std::fs::remove_dir_all(&dir);
        return Check::fail(
            "egress channel probe",
            format!(
                "the broker never opened its socket: {}",
                if why.trim().is_empty() {
                    "(no diagnosis on stderr)"
                } else {
                    why.trim()
                }
            ),
            "a network = \"proxy-only\" run with this broker is refused; \
             fix the broker's diagnosis or use network = \"shared\"",
        );
    }
    let answer = uds_http_get(&socket.to_string_lossy(), "/v1/models");
    let _ = child.kill();
    let _ = child.wait();
    let _ = std::fs::remove_dir_all(&dir);
    match answer {
        Ok(answer) => Check::ok(
            "egress channel probe",
            format!(
                "through the per-run broker: GET /v1/models answered ({})",
                answer.trim()
            ),
        ),
        // The broker RAN and was confined; only the upstream failed, so
        // this is the proxy, not the channel.
        Err(e) => Check::warn(
            "egress channel probe",
            format!("through the per-run broker: {e}"),
            "start the model proxy (systemctl status litellm.service); the broker \
             started and confined itself",
        ),
    }
}

/// A minimal `GET <path>` over a Unix socket, `Host: localhost`. The
/// answer's first line is returned on success; the full error string
/// otherwise. Bounded I/O so a wedged forwarder cannot hang doctor.
fn uds_http_get(socket: &str, path: &str) -> Result<String, String> {
    use std::io::{Read, Write};
    use std::os::unix::net::UnixStream;
    let mut stream = UnixStream::connect(socket).map_err(|e| format!("cannot connect: {e}"))?;
    stream
        .set_read_timeout(Some(Duration::from_secs(3)))
        .map_err(|e| format!("set timeout: {e}"))?;
    let request = format!("GET {path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n");
    stream
        .write_all(request.as_bytes())
        .map_err(|e| format!("write: {e}"))?;
    let mut answer = Vec::new();
    let mut buf = [0u8; 1024];
    loop {
        match stream.read(&mut buf) {
            Ok(0) => break,
            Ok(n) => {
                answer.extend_from_slice(&buf[..n]);
                if answer.len() > 64 * 1024 {
                    break;
                }
            }
            Err(e) => {
                if answer.is_empty() {
                    return Err(format!("read: {e}"));
                }
                break;
            }
        }
    }
    let text = String::from_utf8_lossy(&answer);
    match text.lines().next() {
        Some(line) if !line.is_empty() => Ok(line.to_owned()),
        _ => Err("empty answer".to_owned()),
    }
}

/// The direct-libkrun backend's checks: `/dev/kvm`, the launcher
/// pin, the rootfs pin, and a launcher self-probe. Deliberately NO
/// VM boot (backends.md D3): doctor stays host-side and cheap — the
/// full boot is the live-validation runbook's probe, not a doctor
/// one; a VM here would pay seconds per doctor call for checks the
/// pins already answer. Also no model-endpoint check: the guest
/// reaches it through the same shared host network the shell
/// already probes elsewhere, and nothing krun-specific gates it
/// (the four checks above are the run's own refusal surface).
fn krun_checks(checks: &mut Vec<Check>) {
    // The same /dev/kvm requirement as the podman-krun variant.
    checks.push(kvm_check(
        Path::new("/dev/kvm").exists(),
        crate::kvm_available(),
    ));
    // The launcher pin with NO PATH fallback — the run path has
    // none either (an unwrapped build has no launcher binary to
    // find on a PATH, and a foreign mysbx-krun there would make
    // doctor green where the run refuses). Doctor and run agree.
    let launcher = match crate::env_opt("MYSBX_KRUN_LAUNCHER") {
        Some(pin) => match resolve_executable(&pin, std::env::var_os("PATH").as_deref()) {
            Some(path) => {
                checks.push(Check::ok("launcher", path.display().to_string()));
                Some(path)
            }
            None => {
                checks.push(Check::fail(
                    "launcher",
                    format!("`{pin}` is not an executable file (MYSBX_KRUN_LAUNCHER)"),
                    "the Nix wrapper pins it when the host builds the direct backend \
                     (myconfig.ai.dev.mysbx.krun.direct.launcher), or set MYSBX_KRUN_LAUNCHER",
                ));
                None
            }
        },
        None => {
            checks.push(Check::fail(
                "launcher",
                "no launcher pinned (MYSBX_KRUN_LAUNCHER)",
                "the Nix wrapper pins it when the host builds the direct backend \
                 (myconfig.ai.dev.mysbx.krun.direct.launcher), or set MYSBX_KRUN_LAUNCHER",
            ));
            None
        }
    };
    // The rootfs pin: a directory, not a binary.
    let rootfs = crate::env_opt("MYSBX_KRUN_ROOTFS").map(PathBuf::from);
    checks.push(krun_rootfs_check(rootfs));
    // The guest-own store disk pin (docs/design/guest-store.md):
    // absent pins are the host-store DEFAULT, so this never fails a
    // stock host — it only names the mode a `store = "baked"` run
    // would find.
    checks.push(krun_store_disk_check(
        crate::env_opt("MYSBX_VM_STORE_DISK").map(PathBuf::from),
    ));
    // The launcher self-probe: an invalid flag makes the launcher
    // print its usage — proof the binary loads and reaches argument
    // parsing. The probe FAILS BY DESIGN (the launcher exits 2 on
    // an unknown argument): only the stderr wording is matched, the
    // exit code is deliberately not consulted. The launcher's
    // libkrun dlopen happens AFTER argument parsing (load_api in
    // main), so this proves the binary, never pays the dlopen. A
    // missing launcher is skipped, never failed.
    match &launcher {
        Some(bin) => {
            let probe = run_probe(bin, &["--doctor-probe-invalid".to_owned()]);
            if probe.stderr.contains("unknown argument") {
                checks.push(Check::ok(
                    "launcher probe",
                    "the launcher runs and reaches argument parsing",
                ));
            } else {
                checks.push(Check::fail(
                    "launcher probe",
                    probe.error(),
                    "run the launcher with no arguments: it prints its usage",
                ));
            }
        }
        None => checks.push(Check::skip("launcher probe", &["launcher"])),
    }
}

/// The microvm-qemu doctor checks (backends.md D9): the SAME shape
/// as the krun arm — the shared /dev/kvm gate, the shared rootfs
/// shape (the guest side is shared) — with the backend's own three
/// pins: launcher, rootfs and the KERNEL libkrun would have
/// bundled. The microvm-ch backend (bd myconfig-9wkp.8) runs the
/// SAME section over its own pin spelling — the checks differ only
/// in the env names and the option paths the hints name.
fn microvm_qemu_checks(checks: &mut Vec<Check>) {
    microvm_vm_checks(
        checks,
        "microvm-qemu",
        "MYSBX_MICROVM_QEMU",
        "myconfig.ai.dev.mysbx.microvm-qemu",
    );
}

/// The microvm-ch doctor checks (bd myconfig-9wkp.8): the qemu
/// section over the CH pin spelling.
fn microvm_ch_checks(checks: &mut Vec<Check>) {
    microvm_vm_checks(
        checks,
        "microvm-ch",
        "MYSBX_MICROVM_CH",
        "myconfig.ai.dev.mysbx.microvm-ch",
    );
}

/// The shared VM-backend section (the qemu arm's original checks,
/// parameterized over the pin spelling).
fn microvm_vm_checks(checks: &mut Vec<Check>, backend: &str, pin: &str, option: &str) {
    let launcher_var = format!("{pin}_LAUNCHER");
    let rootfs_var = format!("{pin}_ROOTFS");
    let kernel_var = format!("{pin}_KERNEL");
    checks.push(kvm_check(
        Path::new("/dev/kvm").exists(),
        crate::kvm_available(),
    ));
    // The nested-KVM support of D27 (docs/design/config.md): a WARN,
    // never a fail — it gates one opt-in config key, not the backend.
    checks.push(nested_virt_check(
        std::fs::read_to_string("/sys/module/kvm_intel/parameters/nested")
            .ok()
            .as_deref(),
        std::fs::read_to_string("/sys/module/kvm_amd/parameters/nested")
            .ok()
            .as_deref(),
    ));
    let launcher = match crate::env_opt(&launcher_var) {
        Some(pin) => match resolve_executable(&pin, std::env::var_os("PATH").as_deref()) {
            Some(path) => {
                checks.push(Check::ok("launcher", path.display().to_string()));
                Some(path)
            }
            None => {
                checks.push(Check::fail(
                    "launcher",
                    format!("`{pin}` is not an executable file ({launcher_var})"),
                    format!(
                        "the Nix wrapper pins it when the host builds the {backend} backend \
                         ({option}.launcher), or set {launcher_var}"
                    ),
                ));
                None
            }
        },
        None => {
            checks.push(Check::fail(
                "launcher",
                format!("no launcher pinned ({launcher_var})"),
                format!(
                    "the Nix wrapper pins it when the host builds the {backend} backend \
                     ({option}.launcher), or set {launcher_var}"
                ),
            ));
            None
        }
    };
    let rootfs = crate::env_opt(&rootfs_var).map(PathBuf::from);
    checks.push(krun_rootfs_check(rootfs));
    // The shared store disk pin (the guest side is shared, D9 —
    // the SAME MYSBX_KRUN_* variable, like the rootfs above).
    checks.push(krun_store_disk_check(
        crate::env_opt("MYSBX_VM_STORE_DISK").map(PathBuf::from),
    ));
    // The one VM-backend-only pin: the kernel image. A file, not a
    // dir — the bzImage the wrapper pins (the SAME kernel serves
    // both VM backends, bd myconfig-9wkp.3).
    match crate::env_opt(&kernel_var) {
        Some(pin) => {
            let path = PathBuf::from(&pin);
            if path.is_file() {
                checks.push(Check::ok("kernel", pin));
            } else {
                checks.push(Check::fail(
                    "kernel",
                    format!("`{pin}` is not a file ({kernel_var})"),
                    format!(
                        "the Nix wrapper pins it when the host builds the {backend} backend \
                         ({option}.kernel), or set {kernel_var}"
                    ),
                ));
            }
        }
        None => checks.push(Check::fail(
            "kernel",
            format!("no kernel pinned ({kernel_var})"),
            format!(
                "the Nix wrapper pins it when the host builds the {backend} backend \
                 ({option}.kernel), or set {kernel_var}"
            ),
        )),
    }
    match &launcher {
        Some(bin) => {
            let probe = run_probe(bin, &["--doctor-probe-invalid".to_owned()]);
            if probe.stderr.contains("unknown argument") {
                checks.push(Check::ok(
                    "launcher probe",
                    "the launcher runs and reaches argument parsing",
                ));
            } else {
                checks.push(Check::fail(
                    "launcher probe",
                    probe.error(),
                    "run the launcher with no arguments: it prints its usage",
                ));
            }
        }
        None => checks.push(Check::skip("launcher probe", &["launcher"])),
    }
    // The live virtiofsd fd headroom (bd myconfig-qq3i): the
    // daemons pin one host fd per guest-visited inode and have no
    // eviction, so the count only grows during a run; a WARN near
    // the ceiling names the daemon while the session can still be
    // saved.
    checks.push(virtiofsd_fd_check(&virtiofsd_instances(
        Path::new("/proc"),
        &format!("mysbx-{backend}-"),
    )));
}

/// podman binary, OCI runtime, `/dev/kvm` (krun), image, startup probe
/// and the model endpoint through the run's network.
fn podman_checks(
    checks: &mut Vec<Check>,
    backend: &str,
    merged: &merge::Merged,
    forwarded: &[(String, String)],
) {
    let krun = backend == "podman-krun";
    // The names of the failed checks the startup probe depends on.
    let mut blockers: Vec<&str> = Vec::new();
    if crate::refuse_renamed_podman_pins("mysbx doctor") {
        blockers.push("pins");
        checks.push(Check::fail(
            "pins",
            "an old MYSBX_GVISOR_* pin is set (named on stderr)",
            "rename it to MYSBX_PODMAN_*; a run refuses the old name",
        ));
    }
    let podman = binary_check(
        checks,
        "podman binary",
        "MYSBX_PODMAN",
        "podman",
        "install podman (NixOS: virtualisation.podman.enable) or set MYSBX_PODMAN",
    );
    if podman.is_none() {
        blockers.push("podman binary");
    }

    if krun {
        let check = kvm_check(Path::new("/dev/kvm").exists(), crate::kvm_available());
        if check.level != Level::Ok {
            blockers.push("/dev/kvm");
        }
        checks.push(check);
    }

    let rootless = unsafe { crate::libc_geteuid() != 0 };
    let (cgroup_env, flags_env) = if krun {
        ("MYSBX_KRUN_CGROUP_MANAGER", "MYSBX_KRUN_RUNTIME_FLAGS")
    } else {
        ("MYSBX_GVISOR_CGROUP_MANAGER", "MYSBX_GVISOR_RUNTIME_FLAGS")
    };
    let krun_runtime = crate::env_opt("MYSBX_KRUN_RUNTIME");
    let cgroup_manager = crate::env_opt(cgroup_env);
    let runtime_flags = crate::env_opt(flags_env);
    let rt = podman_runtime(
        krun,
        rootless,
        krun_runtime.as_deref(),
        cgroup_manager.as_deref(),
        runtime_flags.as_deref(),
    );

    let runtime_check = if krun {
        let path_var = std::env::var_os("PATH");
        match resolve_executable(&rt.runtime, path_var.as_deref()) {
            None => Check::fail(
                "OCI runtime",
                format!(
                    "`{}` is not an executable file (MYSBX_KRUN_RUNTIME or PATH)",
                    rt.runtime
                ),
                "point MYSBX_KRUN_RUNTIME at crun built with libkrun \
                 (myconfig.ai.dev.mysbx.krun.runtime)",
            ),
            Some(path) => {
                let version = run_probe(&path, &["--version".to_owned()]);
                if version.ok && version.stdout.contains("+LIBKRUN") {
                    Check::ok(
                        "OCI runtime",
                        format!("{} (crun with +LIBKRUN)", path.display()),
                    )
                } else if version.ok {
                    Check::fail(
                        "OCI runtime",
                        format!("{} --version does not list +LIBKRUN", path.display()),
                        "pin a crun built with libkrun (myconfig.ai.dev.mysbx.krun.runtime)",
                    )
                } else {
                    Check::fail(
                        "OCI runtime",
                        format!("{} --version failed: {}", path.display(), version.error()),
                        "pin a crun built with libkrun (myconfig.ai.dev.mysbx.krun.runtime)",
                    )
                }
            }
        }
    } else if let Some(podman) = &podman {
        let info = run_probe(podman, &runtime_info_argv(&rt.runtime));
        if info.ok {
            Check::ok(
                "OCI runtime",
                format!("`{}` is registered with podman", rt.runtime),
            )
        } else {
            Check::fail(
                "OCI runtime",
                format!("`{}` is not usable: {}", rt.runtime, info.error()),
                "register it in containers.conf (NixOS: \
                 virtualisation.containers.containersConf.settings.engine.runtimes)",
            )
        }
    } else {
        Check::skip("OCI runtime", &["podman binary"])
    };
    if runtime_check.level == Level::Fail {
        blockers.push("OCI runtime");
    }
    checks.push(runtime_check);

    let image = crate::env_opt("MYSBX_PODMAN_IMAGE");
    match (&image, &podman) {
        (None, _) => {
            blockers.push("image");
            checks.push(Check::fail(
                "image",
                "no image pinned (MYSBX_PODMAN_IMAGE)",
                "the Nix wrapper pins it when the host builds the agent image \
                 (myconfig.ai.dev.mysbx.podman.image), or set MYSBX_PODMAN_IMAGE",
            ));
        }
        (Some(image), Some(podman)) => {
            let inspect = run_probe(podman, &image_id_argv(image));
            let error = inspect.error();
            let result = if inspect.ok {
                Ok(inspect.stdout.as_str())
            } else {
                Err(error.as_str())
            };
            let expected = crate::env_opt("MYSBX_PODMAN_IMAGE_ID");
            let check = image_check(image, result, expected.as_deref());
            if check.level == Level::Fail {
                blockers.push("image");
            }
            checks.push(check);
        }
        (Some(_), None) => checks.push(Check::skip("image", &["podman binary"])),
    }

    let started = match (&podman, &image, blockers.is_empty()) {
        (Some(podman), Some(image), true) => {
            let shell = crate::env_or("MYSBX_PODMAN_SHELL", "/bin/bash");
            let probe = PodmanProbe {
                runtime: &rt,
                krun,
                image: image.as_str(),
                shell: shell.as_str(),
            };
            let started = run_probe(podman, &startup_probe_argv(&probe));
            if started.ok {
                checks.push(Check::ok(
                    "startup probe",
                    "a throwaway container started and exited 0",
                ));
                Some(shell)
            } else {
                let hint = if krun {
                    "try the run by hand; common causes: /dev/kvm reachable only through a \
                     group, missing /etc/subuid and /etc/subgid ranges"
                } else {
                    "common causes: the systemd cgroup manager (`Access denied`: set \
                     MYSBX_GVISOR_CGROUP_MANAGER=cgroupfs), runsc without the ignore-cgroups \
                     runtime flag, missing /etc/subuid and /etc/subgid ranges"
                };
                checks.push(Check::fail("startup probe", started.error(), hint));
                None
            }
        }
        _ => {
            checks.push(Check::skip("startup probe", &blockers));
            None
        }
    };

    let repo_id = crate::repo::resolve_cwd()
        .ok()
        .map(|repo| crate::repo::fnv1a10(&repo.root.to_string_lossy()));
    checks.extend(podman_leftover_checks(
        podman.as_deref(),
        repo_id.as_deref(),
    ));

    if !merged.network.is_shared() {
        checks.push(Check::ok(
            "model endpoint",
            format!(
                "not applicable: the network is {} (network = {})",
                if merged.network.is_none() {
                    "denied"
                } else {
                    "proxy-only"
                },
                if merged.network.is_none() {
                    "false"
                } else {
                    "\"proxy-only\""
                }
            ),
        ));
        return;
    }
    let pinned: Vec<String> = crate::env_or("MYSBX_PODMAN_ENV", "")
        .split_whitespace()
        .map(str::to_owned)
        .collect();
    let Some((var, url)) = model_endpoint(&pinned, &merged.env, forwarded) else {
        checks.push(Check::ok(
            "model endpoint",
            format!(
                "not applicable: none of {} is configured",
                ENDPOINT_VARS.join(", ")
            ),
        ));
        return;
    };
    let (Some(shell), Some(podman), Some(image)) = (started, &podman, &image) else {
        checks.push(Check::skip("model endpoint", &["startup probe"]));
        return;
    };
    let probe = PodmanProbe {
        runtime: &rt,
        krun,
        image: image.as_str(),
        shell: shell.as_str(),
    };
    let network = crate::env_opt("MYSBX_PODMAN_PASTA_SPEC");
    let argv = endpoint_probe_argv(&probe, network.as_deref(), &url);
    let answer = run_probe(podman, &argv);
    checks.push(if answer.ok {
        Check::ok(
            "model endpoint",
            format!(
                "{var}={url} answered inside the container ({})",
                answer.stdout
            ),
        )
    } else {
        Check::warn(
            "model endpoint",
            format!("{var}={url}: {}", answer.error()),
            "the container reaches the host proxy through pasta --map-guest-addr and the \
             LiteLLM forwarder: check MYSBX_PODMAN_PASTA_SPEC and that the forwarder \
             socket and the proxy are up",
        )
    });
}

/// The `dtach` pin check (detach.md B9): `MYSBX_DTACH` resolves to an
/// executable, or `dtach` is on PATH. WARN, not FAIL — only --detach,
/// --detachable and attach need it.
fn dtach_check() -> Check {
    match crate::detach::resolve_dtach() {
        Some(path) => Check::ok("dtach", path.display().to_string()),
        None => Check::warn(
            "dtach",
            "no usable dtach found (MYSBX_DTACH or PATH)",
            "the Nix wrapper pins MYSBX_DTACH (pkgs.dtach in default.nix); only --detach, --detachable and attach need it",
        )
        .with_fix("install dtach, or enable the Nix option that pins MYSBX_DTACH"),
    }
}

/// The host-kernel sysctl readiness gate (bd myconfig-nj1s, the
/// idea file's piece 4): what the host-kernel backends silently
/// rely on. A doctor check — WARN when out of range, never a
/// refusal (NixOS hosts set most of these; the Landlock floor
/// stays the fail-closed refusal it already is). Each row: the
/// sysctl, the value this sandbox model considers safe, and the
/// WHY — read from `/proc/sys`, so no `sysctl` binary is needed.
/// An unreadable path (a container host, a stripped procfs) is
/// skipped, never guessed.
fn sysctl_checks() -> Vec<Check> {
    sysctl_checks_at(false)
}

/// [`sysctl_checks`] with the podman-gvisor arm (D35, AC5): the
/// payload runs on the host kernel there too, but under Sentry's
/// own mediation — the rows stay reported, INFORMATIONAL: an
/// out-of-range value is an OK line carrying the note, never a
/// counted WARN (the gate's refusal weight is the host-kernel
/// backends' alone).
fn sysctl_checks_informational() -> Vec<Check> {
    sysctl_checks_at(true)
}

fn sysctl_checks_at(informational: bool) -> Vec<Check> {
    /// (path, what, safe_threshold, why) — the threshold is the i64
    /// the value is PARSED against, so the row carries one fact the
    /// check tests directly instead of a prose `">= 2"` a magic-string
    /// match re-derived (bd myconfig-97ue).
    const TABLE: &[(&str, &str, i64, &str)] = &[
        (
            "/proc/sys/kernel/kptr_restrict",
            "kptr_restrict",
            1,
            "0 leaks kernel pointers (addresses of kernel objects) to \
             unprivileged users — a sandbox escape helper",
        ),
        (
            "/proc/sys/kernel/dmesg_restrict",
            "dmesg_restrict",
            1,
            "0 lets unprivileged users read the kernel ring buffer — \
             kernel addresses and host secrets leak into the sandbox",
        ),
        (
            "/proc/sys/kernel/perf_event_paranoid",
            "perf_event_paranoid",
            2,
            "< 2 lets unprivileged users profile the kernel and other \
             processes — a side-channel into host memory",
        ),
        (
            "/proc/sys/kernel/unprivileged_bpf_disabled",
            "unprivileged_bpf_disabled",
            1,
            "0 lets unprivileged users load BPF programs — a wide \
             kernel-attack surface the sandbox cannot fence",
        ),
        (
            "/proc/sys/kernel/yama/ptrace_scope",
            "yama.ptrace_scope",
            1,
            "0 lets unprivileged users ptrace any same-uid process — \
             a sandbox payload could trace the host-side mysbx",
        ),
    ];
    let mut out = Vec::new();
    for (path, what, safe, why) in TABLE {
        let value = std::fs::read_to_string(path)
            .ok()
            .map(|v| v.trim().to_owned());
        match value {
            None => out.push(Check::skip(&format!("sysctl {what}"), &["/proc/sys"])),
            Some(v) => {
                let n: i64 = v.parse().unwrap_or(-1);
                let ok = n >= *safe;
                // The printed threshold keeps its prose shape (`>= 2`)
                // — the display of the row's own i64, so the text and
                // the test cannot disagree.
                let safe = format!(">= {safe}");
                if ok {
                    out.push(Check::ok(
                        &format!("sysctl {what}"),
                        format!("{v} (safe: {safe})"),
                    ));
                } else if informational {
                    out.push(Check::ok(
                        &format!("sysctl {what}"),
                        format!(
                            "{what} = {v} — safe is {safe}: {why} \
                             (informational on podman-gvisor: the payload runs \
                             under Sentry's own kernel surface)",
                        ),
                    ));
                } else {
                    out.push(Check::warn(
                        &format!("sysctl {what}"),
                        format!("{what} = {v} — safe is {safe}: {why}"),
                        "a NixOS host sets this (boot.sysctl / security.lockKernelModules class options); the run proceeds — this is readiness, not a refusal",
                    ));
                }
            }
        }
    }
    out
}

/// The startup-WARNING half of the sysctl gate (bd myconfig-nj1s,
/// the idea file's piece 4): one line per out-of-range sysctl of
/// [`sysctl_checks`]'s table, `name: value (safe: …) — why`, or
/// empty when the host is within range (or `/proc/sys` is
/// unreadable — the same skip the doctor check takes). Public so
/// the run pipeline's host-kernel backends warn identically.
pub fn sysctl_warnings() -> Vec<String> {
    sysctl_checks()
        .into_iter()
        .filter(|c| c.level == Level::Warn)
        .map(|c| c.detail)
        .collect()
}

/// The runtime-root check (detach.md B9): `$XDG_RUNTIME_DIR` is set,
/// absolute, owned by the current uid and `0700`. The root ITSELF is
/// stat'd (the `mysbx/` subdir need not pre-exist). WARN, not FAIL —
/// a host that never uses --detach may have no runtime root.
fn runtime_root_check() -> Check {
    let root = match crate::detach::runtime_root_from_env() {
        Ok(root) => root,
        Err(crate::detach::Error::RuntimeDirUnset) => {
            return Check::warn(
                "runtime root",
                "$XDG_RUNTIME_DIR is not set",
                "the detached-run registry lives in $XDG_RUNTIME_DIR/mysbx; only --detach, --detachable and attach need it (detach.md B3)",
            )
            .with_fix(
                "log in through a session manager that sets $XDG_RUNTIME_DIR (systemd, elogind)",
            );
        }
        Err(crate::detach::Error::RuntimeDirRelative(p)) => {
            return Check::warn(
                "runtime root",
                format!("$XDG_RUNTIME_DIR is relative: {}", p.display()),
                "the runtime root must name the per-user tmpfs, not a relative path (detach.md B3)",
            )
            .with_fix("set $XDG_RUNTIME_DIR to the absolute path of the per-user tmpfs");
        }
        Err(_) => {
            return Check::warn(
                "runtime root",
                "$XDG_RUNTIME_DIR is not usable",
                "the detached-run registry lives in $XDG_RUNTIME_DIR/mysbx (detach.md B3)",
            )
            .with_fix("inspect $XDG_RUNTIME_DIR — the detached-run registry needs it usable");
        }
    };
    use std::os::unix::fs::MetadataExt;
    let md = match std::fs::symlink_metadata(&root) {
        Ok(md) => md,
        Err(e) => {
            return Check::warn(
                "runtime root",
                format!("{} does not exist: {e}", root.display()),
                "a session manager sets $XDG_RUNTIME_DIR; only --detach, --detachable and attach need it",
            )
            .with_fix("log in through a session manager that creates the per-user tmpfs");
        }
    };
    let euid = unsafe { crate::libc_geteuid() };
    if md.uid() != euid {
        return Check::warn(
            "runtime root",
            format!(
                "{} is owned by uid {}, not the current user",
                root.display(),
                md.uid()
            ),
            "the runtime root must be owned by the current user (detach.md B3)",
        )
        .with_fix(format!(
            "chown {} to the current user, or re-login so the session manager owns it",
            root.display()
        ));
    }
    if md.mode() & 0o077 != 0 {
        return Check::warn(
            "runtime root",
            format!(
                "{} is group- or world-accessible (mode {:o})",
                root.display(),
                md.mode() & 0o777
            ),
            "the runtime root must be private (mode 0700, detach.md B3)",
        )
        .with_fix(format!("chmod 0700 {}", root.display()));
    }
    Check::ok("runtime root", root.display().to_string())
}

/// The effective configuration and the check describing where it came
/// from: the repo the cwd resolves to, or the user layer alone when
/// there is none. A directory a run refuses (inside a session clone, a
/// forbidden git dir, a repo containing the home) is a `WARN`; the
/// home directory and `/` are "no repo here".
fn effective_config() -> Result<(merge::Merged, Check), String> {
    let home_os = std::env::var_os("HOME").unwrap_or_default();
    let home = Path::new(&home_os);
    let xdg = std::env::var("XDG_CONFIG_HOME").ok();
    match repo::resolve_cwd() {
        Ok(repo) => {
            // Once-mode (cli.md D22): the sidecar layer is EMPTY — an
            // existing host `<repo>.mysbx/config.toml` is ignored, so
            // the effective configuration is the user layer plus the
            // defaults, and the check line says exactly that.
            let (merged, state) = if crate::once::active() {
                // Once-mode ignores the host sidecar (cli.md D22), but
                // the USER layer still loads WITH its parent chain
                // (config.md D29) — the ancestors are part of the user
                // layer, not the sidecar they might live next to. The
                // repo-root containment check is skipped for the same
                // reason a real once-run skips it: its ephemeral
                // sidecar (`<temp>/sidecar`) has no `.mysbx` suffix,
                // so no repo root is derivable from it.
                let user_path = merge::user_config_path(home, xdg.as_deref());
                let user = merge::load_layer_chain(&user_path, "user", home, None)
                    .map_err(|e| e.to_string())?;
                let merged =
                    merge::merge_layers(merge::LayerSet::user_only(&user.top, user.config), home)
                        .map_err(|e| e.to_string())?;
                (
                    merged,
                    Check::ok(
                        "configuration",
                        "once-mode: sidecar ignored, user layer only",
                    ),
                )
            } else {
                // Deliberate refusal on any broken layer — see the
                // "A broken IN-REPO config does NOT silence status"
                // comment in status.rs: validation IS doctor's job.
                let layers = merge::load_layers_read_only(home, xdg.as_deref(), &repo)
                    .map_err(|e| e.to_string())?;
                let merged =
                    merge::merge_layers(layers.layers(), home).map_err(|e| e.to_string())?;
                let state = if repo.sidecar.join("config.toml").is_file() {
                    "sidecar inited"
                } else {
                    "sidecar not inited, user layer only"
                };
                // The top refusal class of the idea file's `--fix`
                // list (bd myconfig-nj1s): a repo without the sidecar
                // config is the exact `hint.init-required` refusal a
                // run prints — doctor names the fix verb instead of
                // hiding the state inside the scope line.
                let check = if repo.sidecar.join("config.toml").is_file() {
                    Check::ok(
                        "configuration",
                        format!("repo {} ({state})", repo.root.display()),
                    )
                } else {
                    Check::warn(
                        "configuration",
                        format!(
                            "repo {} — the sidecar is not inited; a run would be refused",
                            repo.root.display()
                        ),
                        "run: mysbx init (cli.md D13, hint.init-required)",
                    )
                    .with_fix("mysbx init")
                };
                (merged, check)
            };
            Ok((merged, state))
        }
        Err(err) => {
            // No repo: the user layer with its parent chain, plus the
            // defaults. The repo-root containment check has no repo to
            // guard here, so it is skipped (never a false refusal).
            let user_path = merge::user_config_path(home, xdg.as_deref());
            let user = merge::load_layer_chain(&user_path, "user", home, None)
                .map_err(|e| e.to_string())?;
            let merged =
                merge::merge_layers(merge::LayerSet::user_only(&user.top, user.config), home)
                    .map_err(|e| e.to_string())?;
            let check = match err {
                repo::Error::HomeDir(_) | repo::Error::RootDir => Check::ok(
                    "configuration",
                    format!("user layer only (no repo here: {err})"),
                ),
                _ => Check::warn(
                    "configuration",
                    format!("user layer only: {err}"),
                    "a run from this directory is refused; run doctor from the repository",
                ),
            };
            Ok((merged, check))
        }
    }
}

/// `mysbx doctor [BACKEND...]`: check the named backends, or the
/// configured one; see the module doc for output and exit codes.
pub fn run(args: &[String]) -> i32 {
    let mut named: Vec<String> = Vec::new();
    // `doctor --fix` (bd myconfig-nj1s, the idea file's piece 3): the
    // known repair for a FAIL/WARN joins its hint as an explicit
    // `fix:` line — always the exact next verb, never an implicit
    // write (config.md D13's doctrine; doctor stays read-only, the
    // verb is the operator's to type). Fixes live in the shared
    // table below so `render` and the section checks cannot drift.
    let mut fix = false;
    for arg in args {
        match arg.as_str() {
            "-h" | "--help" => {
                println!("{USAGE_DOCTOR}");
                println!(
                    "  checks the configured backend, or each BACKEND named ({})",
                    BACKENDS.join(", ")
                );
                return 0;
            }
            "--fix" => fix = true,
            option if option.starts_with('-') => {
                eprintln!("mysbx doctor: unknown option: {option}");
                eprintln!("{USAGE_DOCTOR}");
                return 2;
            }
            name if BACKENDS.contains(&name) => {
                if !crate::doctor::enabled_backends().iter().any(|b| *b == name) {
                    eprintln!("mysbx doctor: backend `{name}` is disabled on this host");
                    eprintln!(
                        "  enable it with {} and rebuild, or check one of: {}",
                        enable_option(name).unwrap_or("(no option)"),
                        crate::doctor::enabled_backends().join(", ")
                    );
                    return 2;
                }
                if !named.iter().any(|n| n == name) {
                    named.push(name.to_owned());
                }
            }
            other => {
                eprintln!("mysbx doctor: unknown backend: {other}");
                eprintln!("  backends: {}", BACKENDS.join(", "));
                eprintln!("{USAGE_DOCTOR}");
                return 2;
            }
        }
    }

    let (merged, scope) = match effective_config() {
        Ok(x) => x,
        Err(e) => {
            eprintln!("mysbx doctor: {e}");
            crate::hints::print(crate::hints::CONFIG_BROKEN);
            return crate::EXIT_INFRASTRUCTURE;
        }
    };

    let mut header = vec![scope];
    let from_command_line = !named.is_empty();
    let targets: Vec<String> = if from_command_line {
        header.push(Check::ok(
            "backend",
            format!("{} [command line]", named.join(", ")),
        ));
        named
    } else {
        match merged.backend.as_deref() {
            Some(b) if BACKENDS.contains(&b) => {
                // The availability gate (MYSBX_ENABLED_BACKENDS): a
                // configured backend the host opted out of is a fail
                // naming the option — the same message shape the run
                // pipeline prints — and probes nothing.
                if !crate::doctor::enabled_backends().contains(&b) {
                    header.push(Check::fail(
                        "backend",
                        format!("backend `{b}` is disabled on this host"),
                        format!(
                            "enable it with {} and rebuild, or pick one of: {}",
                            enable_option(b).unwrap_or("(no option)"),
                            crate::doctor::enabled_backends().join(", ")
                        ),
                    ));
                    Vec::new()
                } else {
                    header.push(Check::ok("backend", format!("{b} [configuration]")));
                    vec![b.to_owned()]
                }
            }
            Some(b) => {
                header.push(Check::fail(
                    "backend",
                    format!("unknown backend `{b}` in the configuration"),
                    format!("use one of: {}", BACKENDS.join(", ")),
                ));
                Vec::new()
            }
            None => {
                header.push(Check::fail(
                    "backend",
                    "no backend configured",
                    "set `backend = \"<name>\"` in ~/.config/mysbx/config.toml or the sidecar \
                     (mysbx edit), or name one: mysbx doctor <backend>",
                ));
                Vec::new()
            }
        }
    };

    // The detached-run prerequisites (detach.md B9): the dtach pin
    // and the runtime root. Both are WARN, not FAIL — a host that
    // never uses --detach may have neither, and only --detach,
    // --detachable and attach need them.
    header.push(dtach_check());
    header.push(runtime_root_check());

    let forwarded: Vec<(String, String)> = crate::forwarded_env_vars(&merged)
        .into_iter()
        .filter_map(|name| {
            std::env::var(&name)
                .ok()
                .filter(|v| !v.is_empty())
                .map(|v| (name, v))
        })
        .collect();

    let mut sections = vec![Section {
        title: "mysbx doctor".to_owned(),
        checks: header,
    }];
    for backend in &targets {
        let mut checks = Vec::new();
        match backend.as_str() {
            "bubblewrap" => {
                bwrap_checks(&mut checks, merged.network.is_shared());
                // The sysctl readiness gate (bd myconfig-nj1s): the
                // host-kernel tier — meaningful only where the sandbox
                // runs on the host kernel (bubblewrap, nono);
                // informational on podman-gvisor (Sentry), irrelevant
                // on the VM backends (guest kernel).
                checks.extend(sysctl_checks());
                // The brokered channel (D20; the public profile since
                // bd myconfig-fvi): probe it only when the merged
                // network rides the broker, so a shared/none
                // bubblewrap doctor keeps its output.
                if merged.network.is_brokered() {
                    egress_check(&mut checks);
                }
                host_endpoint_check(&mut checks, &merged, &forwarded);
            }
            "nono" => {
                bwrap_checks(&mut checks, merged.network.is_shared());
                checks.extend(sysctl_checks());
                nono_checks(&mut checks, &merged);
                // The brokered channel (D20, bd myconfig-vpi9.1;
                // the public profile since bd myconfig-fvi): the
                // layered nono backend binds the same forwarder
                // socket and wraps the same relay, so the probe is
                // the bubblewrap one.
                if merged.network.is_brokered() {
                    egress_check(&mut checks);
                }
                host_endpoint_check(&mut checks, &merged, &forwarded);
            }
            "krun" => krun_checks(&mut checks),
            "microvm-qemu" => microvm_qemu_checks(&mut checks),
            "microvm-ch" => microvm_ch_checks(&mut checks),
            "podman-gvisor" => {
                podman_checks(&mut checks, backend, &merged, &forwarded);
                // The sysctl gate's informational arm (D35, AC5):
                // reported under Sentry's own mediation, never a
                // counted WARN.
                checks.extend(sysctl_checks_informational());
            }
            _ => podman_checks(&mut checks, backend, &merged, &forwarded),
        }
        sections.push(Section {
            title: backend.clone(),
            checks,
        });
    }
    let others: Vec<&str> = BACKENDS
        .iter()
        .copied()
        .filter(|b| !targets.iter().any(|t| t.as_str() == *b))
        .collect();
    if !targets.is_empty() && !others.is_empty() {
        // Disabled backends are marked in the listing so the absence of
        // their checks reads as a host decision, not an oversight.
        let enabled = crate::doctor::enabled_backends();
        let render_other = |b: &str| {
            if enabled.contains(&b) {
                b.to_owned()
            } else {
                format!("{b} (disabled)")
            }
        };
        sections.push(Section {
            title: "other backends".to_owned(),
            checks: vec![Check::ok(
                "not checked",
                if from_command_line {
                    format!(
                        "{} (check one with: mysbx doctor <backend>)",
                        others
                            .iter()
                            .map(|b| render_other(b))
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                } else {
                    format!(
                        "{} (not configured; check one with: mysbx doctor <backend>)",
                        others
                            .iter()
                            .map(|b| render_other(b))
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                },
            )],
        });
    }

    let (lines, problems, _) = render(&sections);
    for line in &lines {
        println!("{line}");
    }
    // `--fix` (bd myconfig-nj1s): the known repair for the top
    // refusal classes, as explicit `fix:` lines after the summary —
    // the exact next verb, never an implicit write (config.md D13:
    // doctor stays read-only, the verb is the operator's to type).
    // The fix table maps a check to its verb; the four classes the
    // idea file names: the missing sidecar, the missing backend
    // binary, the unset runtime root — and the Landlock ABI floor,
    // which has NO fix on this host (a kernel property), so it is
    // stated as such. Checks outside the table keep their hint.
    if fix {
        let fixes = known_fixes(&sections);
        if !fixes.is_empty() {
            println!("fixes (mysbx doctor --fix — explicit verbs, nothing is written):");
            for (name, verb) in &fixes {
                println!("  fix {name}: {verb}");
            }
        }
    }
    if problems > 0 {
        1
    } else {
        0
    }
}

/// The known-fix classes of `doctor --fix` (bd myconfig-nj1s, PR-119
/// finding 11): each check that HAS a repair carries it in
/// [`Check::fix`], set where the check is BUILT — the fix can never
/// disagree with the failure it names, and a check rename can never
/// silently drop it. This collector only gathers them for the
/// `fixes:` table. `render` prints the table only under `--fix`, so
/// the default doctor output stays byte-stable.
fn known_fixes(sections: &[Section]) -> Vec<(String, String)> {
    let mut out = Vec::new();
    for section in sections {
        for check in &section.checks {
            if matches!(check.level, Level::Warn | Level::Fail) {
                if let Some(fix) = &check.fix {
                    out.push((check.name.clone(), fix.clone()));
                }
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(v: &[&str]) -> Vec<String> {
        v.iter().map(|x| x.to_string()).collect()
    }

    #[test]
    fn backends_cover_the_direct_krun_backend() {
        // bd myconfig-dak.10: `mysbx doctor krun` must be a named
        // backend — the direct-libkrun backend has no podman, no
        // image; its doctor section is its own.
        assert!(BACKENDS.contains(&"krun"));
    }

    /// The env is process-global (the crate runs its unit tests in
    /// threads): every gate test takes the lock for its duration, so
    /// the save/set/restore triple is never interleaved with another
    /// test's — the tests touching MYSBX_ENABLED_BACKENDS serialize
    /// among themselves while the rest of the suite stays parallel.
    static GATE_ENV_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    fn with_enabled_backends<T>(v: Option<&str>, f: impl FnOnce() -> T) -> T {
        let _guard = GATE_ENV_LOCK.lock().unwrap_or_else(|e| e.into_inner());
        let old = std::env::var("MYSBX_ENABLED_BACKENDS").ok();
        match v {
            Some(x) => unsafe { std::env::set_var("MYSBX_ENABLED_BACKENDS", x) },
            None => unsafe { std::env::remove_var("MYSBX_ENABLED_BACKENDS") },
        }
        let out = f();
        match old {
            Some(x) => unsafe { std::env::set_var("MYSBX_ENABLED_BACKENDS", x) },
            None => unsafe { std::env::remove_var("MYSBX_ENABLED_BACKENDS") },
        }
        out
    }

    #[test]
    fn unset_enabled_backends_means_every_backend() {
        // The unwrapped-build contract (bd myconfig-vc8k): no pin, no
        // gate — every backend the crate knows stays selectable.
        with_enabled_backends(None, || {
            assert_eq!(enabled_backends(), BACKENDS.to_vec());
        });
    }

    #[test]
    fn empty_enabled_backends_means_every_backend() {
        // The empty-means-unset rule of `env_or`/`env_opt` applies to
        // the gate too: a wrapper that --set an empty value must not
        // refuse every backend (an unwrapped shell export would).
        with_enabled_backends(Some(""), || {
            assert_eq!(enabled_backends(), BACKENDS.to_vec());
        });
    }

    #[test]
    fn enabled_backends_filters_to_the_pinned_list() {
        // The module layer's flags-off host (bd myconfig-jlam):
        // bubblewrap + nono only.
        with_enabled_backends(Some("bubblewrap nono"), || {
            assert_eq!(enabled_backends(), vec!["bubblewrap", "nono"]);
        });
        // Whitespace-separated in any order, and unknown names in the
        // variable are ignored (the wrapper validates at build time,
        // but the read must be robust anyway).
        with_enabled_backends(Some("microvm-qemu  krun\tpodman-gvisor"), || {
            assert_eq!(
                enabled_backends(),
                vec!["podman-gvisor", "krun", "microvm-qemu"]
            );
        });
        with_enabled_backends(Some("bubblewrap nonsense"), || {
            assert_eq!(enabled_backends(), vec!["bubblewrap"]);
        });
    }

    #[test]
    fn enable_option_names_the_module_flag_of_every_optin_backend() {
        // The refusal's hint: every backend that can be disabled maps
        // to exactly the option that enables it; bubblewrap and nono
        // are always on and have none.
        assert_eq!(
            enable_option("podman-gvisor"),
            Some("myconfig.ai.dev.mysbx.podman.enable")
        );
        assert_eq!(
            enable_option("podman-krun"),
            Some("myconfig.ai.dev.mysbx.podman.enable")
        );
        assert_eq!(
            enable_option("krun"),
            Some("myconfig.ai.dev.mysbx.krun.enable")
        );
        assert_eq!(
            enable_option("microvm-qemu"),
            Some("myconfig.ai.dev.mysbx.microvm-qemu.enable")
        );
        assert_eq!(
            enable_option("microvm-ch"),
            Some("myconfig.ai.dev.mysbx.microvm-ch.enable")
        );
        assert_eq!(enable_option("bubblewrap"), None);
        assert_eq!(enable_option("nono"), None);
    }

    #[test]
    fn enabled_backends_covers_every_gate_test_backend() {
        // Guard against BACKENDS gaining a value the gate helper or
        // its tests do not know: every backend must either map to an
        // enable option or be always-on.
        for b in BACKENDS {
            assert!(
                enable_option(b).is_some() || *b == "bubblewrap" || *b == "nono",
                "backend {b} is neither always-on nor has an enable option"
            );
        }
    }

    #[test]
    fn krun_rootfs_check_names_all_three_states() {
        // No pin: a blocker-grade FAIL naming the pin (an unwrapped
        // build has no rootfs to find, the run refuses it too).
        assert_eq!(
            krun_rootfs_check(None).level,
            Level::Fail,
            "no MYSBX_KRUN_ROOTFS pin must fail"
        );
        // A rootfs-shaped directory: OK.
        let suffix = std::process::id();
        let tmp = std::env::temp_dir().join(format!("mysbx-doctor-rootfs-ok-{suffix}"));
        std::fs::create_dir_all(tmp.join("bin")).unwrap();
        std::fs::write(tmp.join("bin/mysbx-init"), "#!/bin/sh\n").unwrap();
        assert_eq!(
            krun_rootfs_check(Some(tmp.clone())).level,
            Level::Ok,
            "a directory with bin/mysbx-init must pass"
        );
        // Present but the wrong shape: FAIL with the expected shape.
        let bare = std::env::temp_dir().join(format!("mysbx-doctor-rootfs-bare-{suffix}"));
        std::fs::create_dir_all(&bare).unwrap();
        assert_eq!(
            krun_rootfs_check(Some(bare.clone())).level,
            Level::Fail,
            "a directory without bin/mysbx-init must fail"
        );
        std::fs::remove_dir_all(tmp).unwrap();
        std::fs::remove_dir_all(&bare).unwrap();
    }

    #[test]
    fn krun_store_disk_check_names_all_three_states() {
        // No pin: the host-store DEFAULT, an OK line (unlike the
        // rootfs: nothing about a stock host needs the disk).
        let no_pin = krun_store_disk_check(None);
        assert_eq!(
            no_pin.level,
            Level::Ok,
            "no MYSBX_VM_STORE_DISK pin is the default"
        );
        assert!(no_pin.detail.contains("host"));
        // A file-shaped pin: OK, naming the disk.
        let suffix = std::process::id();
        let disk = std::env::temp_dir().join(format!("mysbx-doctor-store-disk-{suffix}"));
        std::fs::write(&disk, b"erofs").unwrap();
        assert_eq!(
            krun_store_disk_check(Some(disk.clone())).level,
            Level::Ok,
            "a readable file pin must pass"
        );
        // Present but the wrong shape (a directory, say): FAIL with
        // the option that bakes the disk in the hint.
        let dir = std::env::temp_dir().join(format!("mysbx-doctor-store-dir-{suffix}"));
        std::fs::create_dir_all(&dir).unwrap();
        let fail = krun_store_disk_check(Some(dir.clone()));
        assert_eq!(fail.level, Level::Fail, "a non-file pin must fail");
        assert!(fail.hint.unwrap().contains("vm.store.enable"));
        std::fs::remove_file(disk).unwrap();
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn check_lines_carry_the_tag_and_the_hint() {
        assert_eq!(Check::ok("a", "fine").line(), "OK   a: fine");
        assert_eq!(Check::warn("b", "meh", "do x").line(), "WARN b: meh — do x");
        assert_eq!(
            Check::fail("c", "broken", "do y").line(),
            "FAIL c: broken — do y"
        );
        assert_eq!(
            Check::skip("d", &["x", "y"]).line(),
            "SKIP d: not run (depends on: x, y)"
        );
    }

    #[test]
    fn render_counts_problems_and_warnings() {
        let sections = vec![
            Section {
                title: "one".into(),
                checks: vec![Check::ok("a", "x"), Check::fail("b", "y", "z")],
            },
            Section {
                title: "two".into(),
                checks: vec![Check::warn("c", "y", "z")],
            },
        ];
        let (lines, problems, warnings) = render(&sections);
        assert_eq!((problems, warnings), (1, 1));
        assert_eq!(lines[0], "== one ==");
        assert_eq!(lines[3], "== two ==");
        assert_eq!(
            lines.last().unwrap(),
            "mysbx doctor: 1 problem(s), 1 warning(s)"
        );
        let (lines, problems, _) = render(&sections[1..]);
        assert_eq!(problems, 0);
        assert_eq!(
            lines.last().unwrap(),
            "mysbx doctor: 0 problem(s), 1 warning(s)"
        );
    }

    #[test]
    fn bwrap_probe_argv_is_exact() {
        let tail = [
            "--die-with-parent",
            "--ro-bind",
            "/",
            "/",
            "--proc",
            "/proc",
            "--dev",
            "/dev",
            "--",
            "/bin/sh",
            "-c",
            "exit 0",
        ];
        // network = false: every namespace unshared
        let mut want = s(&["--unshare-all"]);
        want.extend(s(&tail));
        assert_eq!(bwrap_probe_argv("/bin/sh", false), want);
        // network = true: the run's --share-net right after --unshare-all
        let mut want = s(&["--unshare-all", "--share-net"]);
        want.extend(s(&tail));
        assert_eq!(bwrap_probe_argv("/bin/sh", true), want);
    }

    #[test]
    fn podman_runtime_mirrors_the_run_defaults() {
        // rootless gvisor: ignore-cgroups + cgroupfs
        let rt = podman_runtime(false, true, None, None, None);
        assert_eq!(rt.runtime, "runsc");
        assert_eq!(rt.runtime_flags, s(&["ignore-cgroups"]));
        assert_eq!(rt.cgroup_manager.as_deref(), Some("cgroupfs"));
        // root gvisor: no flags, podman's own cgroup manager
        let rt = podman_runtime(false, false, None, None, None);
        assert!(rt.runtime_flags.is_empty());
        assert_eq!(rt.cgroup_manager, None);
        // rootless krun: the pin, no flags, cgroupfs
        let rt = podman_runtime(true, true, Some("/nix/store/x-crun/bin/crun"), None, None);
        assert_eq!(rt.runtime, "/nix/store/x-crun/bin/crun");
        assert!(rt.runtime_flags.is_empty());
        assert_eq!(rt.cgroup_manager.as_deref(), Some("cgroupfs"));
        // unpinned krun falls back to crun on PATH; pins override
        let rt = podman_runtime(true, false, None, Some("systemd"), Some("a  b"));
        assert_eq!(rt.runtime, "crun");
        assert_eq!(rt.runtime_flags, s(&["a", "b"]));
        assert_eq!(rt.cgroup_manager.as_deref(), Some("systemd"));
    }

    #[test]
    fn podman_probe_argvs_are_exact() {
        let rt = podman_runtime(false, true, None, None, None);
        let probe = PodmanProbe {
            runtime: &rt,
            krun: false,
            image: "localhost/agent:latest",
            shell: "/bin/bash",
        };
        assert_eq!(
            startup_probe_argv(&probe),
            s(&[
                "--runtime=runsc",
                "--runtime-flag",
                "ignore-cgroups",
                "--cgroup-manager=cgroupfs",
                "run",
                "--rm",
                "--pull=never",
                "--userns=keep-id",
                "--read-only",
                "--read-only-tmpfs=true",
                "--cap-drop=ALL",
                "--security-opt=no-new-privileges",
                "--network",
                "none",
                "localhost/agent:latest",
                "/bin/bash",
                "-c",
                "exit 0",
            ])
        );
        let rt = podman_runtime(true, false, Some("/k/crun"), None, None);
        let probe = PodmanProbe {
            runtime: &rt,
            krun: true,
            image: "img",
            shell: "/bin/bash",
        };
        assert_eq!(
            endpoint_probe_argv(
                &probe,
                Some("pasta:--map-guest-addr,10.0.2.2"),
                "http://e/v1"
            ),
            s(&[
                "--runtime=/k/crun",
                "run",
                "--rm",
                "--pull=never",
                "--userns=keep-id",
                "--annotation",
                "run.oci.handler=krun",
                "--group-add=keep-groups",
                "--read-only",
                "--read-only-tmpfs=true",
                "--network",
                "pasta:--map-guest-addr,10.0.2.2",
                "img",
                "/bin/bash",
                "-c",
                CURL_CMD,
                "http://e/v1",
            ])
        );
        // no pasta spec: podman's default network, no --network
        let argv = endpoint_probe_argv(&probe, None, "http://e/v1");
        assert!(!argv.iter().any(|a| a == "--network"), "{argv:?}");
    }

    #[test]
    fn helper_argvs_are_exact() {
        assert_eq!(runtime_info_argv("runsc"), s(&["--runtime=runsc", "info"]));
        assert_eq!(
            image_id_argv("img"),
            s(&["image", "inspect", "--format", "{{.Id}}", "img"])
        );
    }

    #[test]
    fn model_endpoint_prefers_pins_then_config_then_host() {
        let mut configured = BTreeMap::new();
        let forwarded = vec![(
            "OPENAI_BASE_URL".to_string(),
            "http://host:1/v1".to_string(),
        )];
        assert_eq!(
            model_endpoint(&[], &configured, &forwarded),
            Some((
                "OPENAI_BASE_URL".to_string(),
                "http://host:1/v1".to_string()
            ))
        );
        configured.insert("OPENAI_BASE_URL".to_string(), "http://cfg:2/v1".to_string());
        assert_eq!(
            model_endpoint(&[], &configured, &forwarded).unwrap().1,
            "http://cfg:2/v1"
        );
        let pinned = s(&["FOO=bar", "OPENAI_BASE_URL=http://pin:3/v1"]);
        assert_eq!(
            model_endpoint(&pinned, &configured, &forwarded).unwrap().1,
            "http://pin:3/v1"
        );
        // negative: nothing set, or only an empty value
        assert_eq!(model_endpoint(&[], &BTreeMap::new(), &[]), None);
        assert_eq!(
            model_endpoint(&s(&["OPENAI_BASE_URL="]), &BTreeMap::new(), &[]),
            None
        );
        // the second variable when the first is unset
        let pinned = s(&["ANTHROPIC_BASE_URL=http://a:4"]);
        assert_eq!(
            model_endpoint(&pinned, &BTreeMap::new(), &[]),
            Some(("ANTHROPIC_BASE_URL".to_string(), "http://a:4".to_string()))
        );
    }

    #[test]
    fn host_port_parses_http_urls() {
        for (url, want) in [
            ("http://127.0.0.1:4000/v1", Some(("127.0.0.1", 4000u16))),
            ("http://example.org/v1", Some(("example.org", 80))),
            ("https://example.org", Some(("example.org", 443))),
            ("http://user:pw@h:81?x", Some(("h", 81))),
            ("http://[::1]:4000/v1", Some(("::1", 4000))),
            ("http://[::1]/v1", Some(("::1", 80))),
            ("ftp://h", None),
            ("http://", None),
            ("http://h:notaport/", None),
            ("http://:80/", None),
        ] {
            assert_eq!(
                host_port(url),
                want.map(|(h, p)| (h.to_string(), p)),
                "{url}"
            );
        }
    }

    #[test]
    fn nested_virt_check_names_the_parameter_and_never_fails() {
        // D27: Y or 1 on either vendor's module parameter is OK; every
        // other reading (N, unreadable) is a WARN naming the sysfs
        // parameter — never a fail, the key is opt-in and off by
        // default.
        assert_eq!(nested_virt_check(Some("Y"), None).level, Level::Ok);
        assert_eq!(nested_virt_check(None, Some("1\n")).level, Level::Ok);
        assert_eq!(nested_virt_check(Some("N"), None).level, Level::Warn);
        assert_eq!(nested_virt_check(None, None).level, Level::Warn);
        let warn = nested_virt_check(Some("0"), Some("N"));
        assert!(warn.hint.as_deref().unwrap().contains("parameters/nested"));
    }

    #[test]
    fn kvm_check_distinguishes_missing_and_denied() {
        assert_eq!(kvm_check(true, true).level, Level::Ok);
        let denied = kvm_check(true, false);
        assert_eq!(denied.level, Level::Fail);
        assert!(denied.hint.unwrap().contains("`kvm` group"));
        let missing = kvm_check(false, false);
        assert_eq!(missing.level, Level::Fail);
        assert!(missing.detail.contains("missing"));
    }

    #[test]
    fn the_landlock_port_rule_floor_only_applies_when_a_port_is_granted() {
        // bd myconfig-1012: nono emits `--allow-connect-port` only for the
        // proxy-only profile and for a shared network WITH connect-ports.
        // A shared network without an allowlist emits no nono network flag
        // at all (the fence is bwrap's namespace), so ABI 3 must not be
        // reported as a failure there.
        assert_eq!(landlock_check(Some(3), false).level, Level::Ok);
        assert_eq!(landlock_check(Some(3), true).level, Level::Fail);
        assert_eq!(landlock_check(Some(4), true).level, Level::Ok);

        // The predicate mirrors nono::network_flags.
        use crate::config::Network;
        // shared, no allowlist: no port rule.
        assert!(!nono_grants_a_port(Network::Shared, false));
        // shared WITH connect-ports: a port rule.
        assert!(nono_grants_a_port(Network::Shared, true));
        // proxy-only: always one (the relay port).
        assert!(nono_grants_a_port(Network::ProxyOnly, false));
        // denied: no grant at all, only --block-net.
        assert!(!nono_grants_a_port(Network::None, false));
    }

    #[test]
    fn the_broker_is_required_and_judged_by_its_pin() {
        // bd myconfig-ps3i: the static forwarder unit is gone, so the
        // broker is the ONLY channel — a build without the pin is a
        // FAIL, and a pinned broker is judged by its Landlock floor.
        //
        // The pin is read from the process environment, so this test owns
        // the variables for its duration and restores them. No other test
        // in the crate reads or writes a `MYSBX_EGRESS_*` name, so the
        // ownership cannot race (`cargo test` runs these in parallel).
        let key = "MYSBX_EGRESS_BROKER";
        let saved = std::env::var_os(key);
        let run = |value: Option<std::ffi::OsString>| {
            match &value {
                Some(v) => unsafe { std::env::set_var(key, v) },
                None => unsafe { std::env::remove_var(key) },
            }
            // A fixed set of pins, so the only variable is the broker one.
            for (name, val) in [
                ("MYSBX_EGRESS_SOCKET_NAME", "litellm.sock"),
                ("MYSBX_EGRESS_PORT", "4000"),
                (
                    "MYSBX_EGRESS_RELAY",
                    "/nonexistent/mysbx-egress-relay-q1012",
                ),
                ("MYSBX_EGRESS_ETC", "/nonexistent/mysbx-egress-etc-q1012"),
            ] {
                unsafe { std::env::set_var(name, val) };
            }
            let mut checks = Vec::new();
            egress_check(&mut checks);
            for name in [
                "MYSBX_EGRESS_SOCKET_NAME",
                "MYSBX_EGRESS_PORT",
                "MYSBX_EGRESS_RELAY",
                "MYSBX_EGRESS_ETC",
            ] {
                unsafe { std::env::remove_var(name) };
            }
            checks
        };

        // No pin: the broker is REQUIRED, so that is a FAIL and the probe
        // is SKIPped, with no Landlock verdict (there is nothing to
        // confine).
        let unpinned = run(None);
        assert!(
            unpinned
                .iter()
                .any(|c| c.name == "egress broker" && c.level == Level::Fail),
            "a build without the broker must FAIL the egress channel: {unpinned:?}"
        );
        assert!(
            !unpinned
                .iter()
                .any(|c| c.name == "egress broker confinement"),
            "nothing to confine without a broker: {unpinned:?}"
        );
        assert!(
            unpinned
                .iter()
                .any(|c| c.name == "egress channel probe" && c.level == Level::Skip),
            "{unpinned:?}"
        );

        // A pinned broker is judged (the binary is missing here, so the pin
        // check fails and the probe is SKIPped — which is the contract).
        let pinned = run(Some("/nonexistent/mysbx-egress-broker".into()));
        assert!(
            pinned
                .iter()
                .any(|c| c.name == "egress broker" && c.level == Level::Fail),
            "{pinned:?}"
        );
        assert!(
            pinned.iter().any(|c| c.name == "egress broker confinement"),
            "a pinned broker must still be judged by Landlock: {pinned:?}"
        );
        assert!(
            pinned
                .iter()
                .any(|c| c.name == "egress channel probe" && c.level == Level::Skip),
            "{pinned:?}"
        );

        match saved {
            Some(v) => unsafe { std::env::set_var(key, v) },
            None => unsafe { std::env::remove_var(key) },
        }
    }

    #[test]
    fn landlock_and_userns_checks() {
        assert_eq!(
            landlock_check(Some(4), true).line(),
            "OK   Landlock: ABI v4"
        );
        // Landlock itself is always needed (nono's filesystem layer).
        assert_eq!(landlock_check(None, false).level, Level::Fail);
        assert_eq!(landlock_check(None, true).level, Level::Fail);
        assert_eq!(userns_check(None), None);
        assert_eq!(userns_check(Some("63432\n")).unwrap().level, Level::Ok);
        assert_eq!(userns_check(Some("0\n")).unwrap().level, Level::Warn);
    }

    #[test]
    fn the_two_landlock_failures_carry_distinct_fixes() {
        // PR-119 finding 11: one check name ("Landlock") covers two
        // distinct failures — the old name-substring fix table
        // printed the same verb for both. The fix now travels with
        // the check, so the port-rule floor and the missing-Landlock
        // case each name their own repair (and `known_fixes` gathers
        // exactly what the checks carry — nothing matched on prose).
        let floor = landlock_check(Some(3), true);
        let missing = landlock_check(None, true);
        assert_eq!(floor.fix.as_deref().unwrap(), "no fix on this host: this kernel predates Landlock ABI v4 — boot a newer kernel, or drop the port grant / use the bubblewrap backend");
        assert_eq!(missing.fix.as_deref().unwrap(), "no fix on this host: the kernel has no Landlock — boot a kernel with CONFIG_SECURITY_LANDLOCK and `landlock` in the `lsm=` list, or use the bubblewrap backend");
        let ok = landlock_check(Some(4), true);
        assert_eq!(ok.fix, None, "an OK check claims no fix");
    }

    #[test]
    fn known_fixes_gathers_what_the_checks_carry() {
        // The collector is a gatherer now (PR-119 finding 11): it
        // returns exactly the checks that set [`Check::fix`] —
        // a check whose fix is `None` never appears, a renamed
        // check keeps its fix (it travels with the struct).
        let sections = vec![Section {
            title: "t".into(),
            checks: vec![
                Check::ok("fine", "x"),
                Check::warn("no-verb", "x", "y"),
                Check::fail("init-required", "not inited", "hint.init-required")
                    .with_fix("mysbx init"),
            ],
        }];
        assert_eq!(
            known_fixes(&sections),
            vec![("init-required".to_string(), "mysbx init".to_string())]
        );
    }

    #[test]
    fn image_check_reports_absent_stale_and_current() {
        let id = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
        let absent = image_check("img", Err("Error: img: image not known"), Some(id));
        assert_eq!(absent.level, Level::Fail);
        assert!(absent.detail.contains("image not known"));
        assert!(absent.hint.unwrap().contains("mysbx podman-load-image"));
        // any other inspect error names the error, not the load verb
        let broken = image_check("img", Err("Error: database is locked"), Some(id));
        assert_eq!(broken.level, Level::Fail);
        assert!(broken.detail.contains("database is locked"));
        assert!(!broken.hint.unwrap().contains("podman-load-image"));
        let timed_out = image_check("img", Err("timed out after 30 s"), None);
        assert!(!timed_out.hint.unwrap().contains("podman-load-image"));
        let loaded = format!("sha256:{id}\n");
        assert_eq!(
            image_check("img", Ok(loaded.as_str()), Some(id)).line(),
            "OK   image: img current (0123456789ab)"
        );
        let stale = image_check("img", Ok(loaded.as_str()), Some("ffffffffffffffff"));
        assert_eq!(stale.level, Level::Warn);
        assert!(stale.detail.contains("stale"), "{}", stale.detail);
        let unpinned = image_check("img", Ok(loaded.as_str()), None);
        assert_eq!(unpinned.level, Level::Ok);
    }

    #[test]
    fn resolve_executable_finds_only_executable_files() {
        use std::os::unix::fs::PermissionsExt;
        let dir = std::env::temp_dir().join(format!("mysbx-doctor-exe-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("tool");
        std::fs::write(&exe, "#!/bin/sh\n").unwrap();
        std::fs::set_permissions(&exe, std::fs::Permissions::from_mode(0o755)).unwrap();
        let plain = dir.join("plain");
        std::fs::write(&plain, "").unwrap();
        std::fs::set_permissions(&plain, std::fs::Permissions::from_mode(0o644)).unwrap();

        let path_var = std::env::join_paths([Path::new("/nonexistent"), dir.as_path()]).unwrap();
        assert_eq!(
            resolve_executable("tool", Some(path_var.as_os_str())),
            Some(exe.clone())
        );
        assert_eq!(
            resolve_executable(&exe.to_string_lossy(), None),
            Some(exe.clone())
        );
        assert_eq!(
            resolve_executable("plain", Some(path_var.as_os_str())),
            None
        );
        assert_eq!(resolve_executable(&plain.to_string_lossy(), None), None);
        assert_eq!(resolve_executable("tool", None), None);
        assert_eq!(resolve_executable("", Some(path_var.as_os_str())), None);
        assert_eq!(
            resolve_executable(&dir.to_string_lossy(), None),
            None,
            "a directory is not an executable"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn error_line_takes_the_last_non_empty_line() {
        assert_eq!(error_line("a\nError: boom\n\n"), "Error: boom");
        assert_eq!(error_line(""), "no error output");
        assert_eq!(error_line(&"x".repeat(300)).chars().count(), 201);
    }

    #[test]
    fn virtiofsd_fd_check_verdicts() {
        // bd myconfig-qq3i: skip when no daemon runs, OK naming the
        // worst ratio, WARN at >= 90% of the soft ceiling naming
        // EVERY hot daemon, and a running-but-unreadable daemon is
        // never silently healthy.
        assert_eq!(
            virtiofsd_fd_check(&[]),
            Check::skip("virtiofsd fds", &["no running sandbox of this backend"])
        );
        // healthy: worst daemon far from its ceiling, the detail
        // names the worst one and the count
        let ok = virtiofsd_fd_check(&[
            VirtiofsdFd {
                pid: 10,
                fds: 1730,
                soft: Some(8_388_608),
            },
            VirtiofsdFd {
                pid: 11,
                fds: 115_600,
                soft: Some(8_388_608),
            },
        ]);
        assert_eq!(ok.level, Level::Ok);
        assert!(ok.detail.contains("2 daemon(s)"));
        assert!(ok.detail.contains("pid 11 at 115600 of 8388608 fds (1%)"));
        // near the ceiling: WARN names the daemon, the count and
        // the hint names the failure class
        let warn = virtiofsd_fd_check(&[
            VirtiofsdFd {
                pid: 10,
                fds: 1_730,
                soft: Some(8_388_608),
            },
            VirtiofsdFd {
                pid: 11,
                fds: 7_946_680,
                soft: Some(8_388_608),
            },
        ]);
        assert_eq!(warn.level, Level::Warn);
        assert!(warn.detail.contains("pid 11 holds 7946680 fds — 94%"));
        assert!(warn.hint.as_deref().unwrap_or("").contains("myconfig-qq3i"));
        // two hot daemons: both are named, one must not hide the other
        let both_hot = virtiofsd_fd_check(&[
            VirtiofsdFd {
                pid: 30,
                fds: 9_500,
                soft: Some(10_000),
            },
            VirtiofsdFd {
                pid: 31,
                fds: 9_900,
                soft: Some(10_000),
            },
        ]);
        assert_eq!(both_hot.level, Level::Warn);
        assert!(both_hot.detail.contains("pid 30 holds 9500 fds — 95%"));
        assert!(both_hot.detail.contains("pid 31 holds 9900 fds — 99%"));
        // exactly at the boundary warns too
        let at_edge = virtiofsd_fd_check(&[VirtiofsdFd {
            pid: 12,
            fds: 90,
            soft: Some(100),
        }]);
        assert_eq!(at_edge.level, Level::Warn);
        // a daemon with an unreadable limit among readable ones
        // stays counted but never decides the verdict
        let mixed = virtiofsd_fd_check(&[
            VirtiofsdFd {
                pid: 13,
                fds: 5000,
                soft: None,
            },
            VirtiofsdFd {
                pid: 14,
                fds: 1_000,
                soft: Some(8_388_608),
            },
        ]);
        assert_eq!(mixed.level, Level::Ok);
        assert!(mixed.detail.contains("2 daemon(s)"));
        assert!(mixed.detail.contains("pid 14 at 1000 of 8388608"));
        // ONLY unreadable limits: a WARN, never a silent skip or
        // a false "nothing running"
        let only_unreadable = virtiofsd_fd_check(&[VirtiofsdFd {
            pid: 15,
            fds: 5000,
            soft: None,
        }]);
        assert_eq!(only_unreadable.level, Level::Warn);
        assert!(only_unreadable
            .detail
            .contains("running (pid 15) but no soft fd limit readable"));
    }

    #[test]
    fn virtiofsd_instances_discover_over_a_fake_proc() {
        // The discovery half over a fake proc tree: an exe whose
        // basename is virtiofsd AND whose argv names the backend's
        // runtime dir. A foreign virtiofsd (another backend's dir
        // prefix) and a same-named-but-different binary are both
        // invisible; a vanished pid directory (raced exit) is
        // skipped, not an error.
        let suffix = std::process::id();
        let root = std::env::temp_dir().join(format!("mysbx-doctor-virtiofsd-{suffix}"));
        let _ = std::fs::remove_dir_all(&root);
        // OUR daemon: pid 21, 3 fds, soft limit 1048576
        let mine = root.join("21");
        std::fs::create_dir_all(mine.join("fd")).unwrap();
        std::os::unix::fs::symlink("/nix/store/x-virtiofsd/bin/virtiofsd", mine.join("exe"))
            .unwrap();
        std::fs::write(
            &mine.join("cmdline"),
            b"/nix/store/x-virtiofsd/bin/virtiofsd\0--socket-path=/tmp/mysbx-microvm-qemu-1/x.sock\0--shared-dir=/y\0",
        ).unwrap();
        for i in 0..3 {
            std::fs::File::create(mine.join("fd").join(i.to_string())).unwrap();
        }
        std::fs::write(
            &mine.join("limits"),
            "Max open files            1048576              1048576              files\n",
        )
        .unwrap();
        // the OTHER backend's daemon: same exe, the -ch- dir
        let other = root.join("22");
        std::fs::create_dir_all(other.join("fd")).unwrap();
        std::os::unix::fs::symlink("/nix/store/x-virtiofsd/bin/virtiofsd", other.join("exe"))
            .unwrap();
        std::fs::write(
            &other.join("cmdline"),
            b"/nix/store/x-virtiofsd/bin/virtiofsd\0--socket-path=/tmp/mysbx-microvm-ch-2/x.sock\0",
        )
        .unwrap();
        // a non-virtiofsd process
        let shell = root.join("23");
        std::fs::create_dir_all(shell.join("fd")).unwrap();
        std::os::unix::fs::symlink("/nix/store/x-bash/bin/bash", shell.join("exe")).unwrap();
        // a dead entry: an empty dir the read_dir still lists
        std::fs::create_dir_all(root.join("24")).unwrap();

        let found = virtiofsd_instances(&root, "mysbx-microvm-qemu-");
        assert_eq!(
            found,
            vec![VirtiofsdFd {
                pid: 21,
                fds: 3,
                soft: Some(1_048_576)
            }]
        );
        // the -ch- prefix sees only the other daemon — the
        // sections never cross-report
        let ch_found = virtiofsd_instances(&root, "mysbx-microvm-ch-");
        assert_eq!(
            ch_found,
            vec![VirtiofsdFd {
                pid: 22,
                fds: 0,
                soft: None
            }]
        );
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn stat_ppid_reads_the_parent_after_a_hostile_comm() {
        // The comm field is parenthesised and may itself contain spaces
        // or parens (a payload can rename itself), so the split is at
        // the LAST `)`.
        assert_eq!(stat_ppid("123 (bwrap) S 1 123 123 0 -1"), Some(1));
        assert_eq!(stat_ppid("123 (weird ) name) R 42 1 1 0 -1"), Some(42));
        assert_eq!(stat_ppid("123 (bwrap) S"), None);
        assert_eq!(stat_ppid("garbage"), None);
    }

    #[test]
    fn is_mysbx_bwrap_argv_requires_the_option_segment_signature() {
        let argv = |s: &str| -> Vec<String> { s.split_whitespace().map(str::to_owned).collect() };
        assert!(is_mysbx_bwrap_argv(&argv(
            "bwrap --clearenv --unshare-all --tmpfs /mysbx-home --die-with-parent -- /bin/sh"
        )));
        // Missing the sandbox-home tmpfs: not a mysbx argv.
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --clearenv --unshare-all --die-with-parent -- /bin/sh"
        )));
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --clearenv --tmpfs /mysbx-home -- /bin/sh"
        )));
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --unshare-all --tmpfs /mysbx-home -- /bin/sh"
        )));
        // Neither flag nor the tmpfs in the option segment: not ours.
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --bind /x /x -- /bin/bash"
        )));
        // The same generic flags in PAYLOAD arguments (after `--`) must
        // not make an unrelated bwrap look like a mysbx sandbox.
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --bind /x /x -- /usr/bin/tool --clearenv --unshare-all"
        )));
        assert!(!is_mysbx_bwrap_argv(&argv(
            "bwrap --bind /x /x -- /usr/bin/tool --tmpfs /mysbx-home"
        )));
    }

    #[test]
    fn argv_repo_takes_the_bind_of_the_chdir_target_only() {
        let argv: Vec<String> = [
            "--clearenv",
            "--unshare-all",
            "--bind",
            "/home/u/proj",
            "/home/u/proj",
            "--ro-bind",
            "/nix/store",
            "/nix/store",
            "--chdir",
            "/home/u/proj",
            "--",
            "/bin/bash",
        ]
        .iter()
        .map(|s| s.to_string())
        .collect();
        let chdir = argv_chdir(&argv).expect("chdir");
        assert_eq!(argv_repo(chdir, &argv).as_deref(), Some("/home/u/proj"));
        // A clone run binds the clone SOURCE at the repo DEST: the dest
        // match still names the repo root.
        let clone: Vec<String> = [
            "--bind",
            "/sidecar/clones/s1",
            "/home/u/proj",
            "--chdir",
            "/home/u/proj",
            "--",
            "/bin/bash",
        ]
        .iter()
        .map(|s| s.to_string())
        .collect();
        assert_eq!(
            argv_repo("/home/u/proj", &clone).as_deref(),
            Some("/home/u/proj")
        );
        // A --chdir with no matching bind is undecided, not guessed.
        assert_eq!(argv_repo("/tmp/other", &argv), None);
        // Nothing after the payload `--` counts.
        let trick: Vec<String> = ["--chdir", "/x", "--", "--bind", "/x", "/x"]
            .iter()
            .map(|s| s.to_string())
            .collect();
        assert_eq!(argv_repo("/x", &trick), None);
    }

    #[test]
    fn bwrap_orphans_discover_over_a_fake_proc() {
        let root =
            std::env::temp_dir().join(format!("mysbx-doctor-orphans-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        let entry = |pid: u32, exe: &str, ppid: u32, cmdline: &[&str]| {
            let dir = root.join(pid.to_string());
            std::fs::create_dir_all(&dir).unwrap();
            std::os::unix::fs::symlink(exe, dir.join("exe")).unwrap();
            std::fs::write(
                dir.join("stat"),
                format!("{pid} (bwrap) S {ppid} {pid} {pid} 0 -1"),
            )
            .unwrap();
            let mut cmd = Vec::new();
            for a in cmdline {
                cmd.extend_from_slice(a.as_bytes());
                cmd.push(0);
            }
            std::fs::write(dir.join("cmdline"), cmd).unwrap();
        };
        // an orphan of OUR kind with a repo bind
        entry(
            31,
            "/nix/store/x-bubblewrap/bin/bwrap",
            1,
            &[
                "bwrap",
                "--clearenv",
                "--unshare-all",
                "--tmpfs",
                "/mysbx-home",
                "--bind",
                "/home/u/proj",
                "/home/u/proj",
                "--chdir",
                "/home/u/proj",
                "--",
                "/bin/bash",
            ],
        );
        // an orphan whose argv names no matching repo bind
        entry(
            32,
            "/nix/store/x-bubblewrap/bin/bwrap",
            1,
            &[
                "bwrap",
                "--clearenv",
                "--unshare-all",
                "--tmpfs",
                "/mysbx-home",
                "--",
                "/bin/sh",
            ],
        );
        // a LIVE mysbx sandbox (ppid not 1) is not an orphan
        entry(
            33,
            "/nix/store/x-bubblewrap/bin/bwrap",
            500,
            &[
                "bwrap",
                "--clearenv",
                "--unshare-all",
                "--tmpfs",
                "/mysbx-home",
                "--",
                "/bin/sh",
            ],
        );
        // an orphan whose PAYLOAD (after `--`) mentions both flags: not
        // a mysbx argv (the signature lives in the option segment only)
        entry(
            36,
            "/nix/store/x-bubblewrap/bin/bwrap",
            1,
            &[
                "bwrap",
                "--bind",
                "/x",
                "/x",
                "--",
                "/usr/bin/tool",
                "--clearenv",
                "--unshare-all",
                "--tmpfs",
                "/mysbx-home",
            ],
        );
        // an orphan that is not a mysbx argv
        entry(
            34,
            "/nix/store/x-bubblewrap/bin/bwrap",
            1,
            &["bwrap", "--bind", "/x", "/x", "--", "/bin/bash"],
        );
        // an orphan of another exe
        entry(
            35,
            "/nix/store/x-bash/bin/bash",
            1,
            &["bash", "--clearenv", "--unshare-all"],
        );

        let found = bwrap_orphans(&root);
        assert_eq!(
            found,
            vec![
                BwrapOrphan {
                    pid: 31,
                    repo: Some("/home/u/proj".to_owned())
                },
                BwrapOrphan {
                    pid: 32,
                    repo: None
                },
            ]
        );
        let checks = bwrap_orphan_checks(&root);
        assert_eq!(checks.len(), 2);
        assert!(checks.iter().all(|c| c.level == Level::Warn));
        assert!(checks[0].detail.contains("pid 31"));
        assert!(checks[0].detail.contains("/home/u/proj"));
        assert!(checks[0]
            .hint
            .as_deref()
            .unwrap_or("")
            .contains("kill -9 31"));
        assert!(checks[1].detail.contains("repo unknown"));
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn bwrap_orphan_checks_report_ok_when_the_proc_tree_has_none() {
        let root =
            std::env::temp_dir().join(format!("mysbx-doctor-orphans-empty-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(&root).unwrap();
        let checks = bwrap_orphan_checks(&root);
        assert_eq!(checks.len(), 1);
        assert_eq!(checks[0].level, Level::Ok);
        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn podman_leftovers_argv_filters_by_the_repo_label() {
        assert_eq!(
            podman_leftovers_argv("abc1234567"),
            vec![
                "ps",
                "-a",
                "--filter",
                "label=mysbx.repo=abc1234567",
                "--format",
                "{{.Names}}\t{{.Status}}",
            ]
        );
    }

    #[test]
    fn podman_leftovers_parse_name_and_status_per_line() {
        let out = "mysbx-proj-abc-42\tUp 2 hours\nmysbx-proj-abc-41\tExited (0) 3 hours ago\n";
        assert_eq!(
            podman_leftovers(out),
            vec![
                PodmanLeftover {
                    name: "mysbx-proj-abc-42".into(),
                    status: "Up 2 hours".into()
                },
                PodmanLeftover {
                    name: "mysbx-proj-abc-41".into(),
                    status: "Exited (0) 3 hours ago".into()
                },
            ]
        );
        assert!(podman_leftovers("").is_empty());
        assert!(podman_leftovers("no tab here").is_empty());
        assert!(podman_leftovers("\tUp").is_empty());
    }

    #[test]
    fn podman_leftover_checks_report_not_applicable_without_a_binary_or_repo() {
        let none = podman_leftover_checks(None, Some("abc"));
        assert_eq!(none.len(), 1);
        assert_eq!(none[0].level, Level::Ok);
        assert!(none[0].detail.contains("not applicable"));
        let no_repo = podman_leftover_checks(Some(Path::new("/usr/bin/podman")), None);
        assert_eq!(no_repo.len(), 1);
        assert_eq!(no_repo[0].level, Level::Ok);
        assert!(no_repo[0].detail.contains("not applicable"));
    }

    #[test]
    fn podman_leftover_checks_reports_warn_per_container_and_ok_when_clean() {
        use std::os::unix::fs::PermissionsExt;
        let suffix = std::process::id();
        let dir = std::env::temp_dir().join(format!("mysbx-doctor-leftover-{suffix}"));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        // A stub podman: prints two leftover rows on ps -a (or nothing
        // when the marker file is present), records its argv.
        let stub = dir.join("podman");
        let mode = dir.join("clean");
        std::fs::write(
            &stub,
            format!(
                "#!/bin/sh\nif [ -e {mode} ]; then exit 0; fi\nprintf 'mysbx-proj-abc-42\\tUp 2 hours\\nmysbx-proj-abc-41\\tExited (0) 3 hours ago\\n'\n",
                mode = mode.display()
            ),
        )
        .unwrap();
        std::fs::set_permissions(&stub, std::fs::Permissions::from_mode(0o755)).unwrap();

        let checks = podman_leftover_checks(Some(&stub), Some("abc1234567"));
        assert_eq!(checks.len(), 2);
        for c in &checks {
            assert_eq!(c.level, Level::Warn);
            assert!(c.detail.contains("mysbx.repo=abc1234567"));
            assert_eq!(
                c.hint.as_deref().unwrap_or(""),
                format!(
                    "remove with: podman rm -f {}",
                    c.detail.split(' ').next().unwrap()
                )
            );
        }
        assert!(checks[0].detail.contains("mysbx-proj-abc-42"));
        assert!(checks[0].detail.contains("Up 2 hours"));
        assert!(checks[1].detail.contains("Exited (0)"));

        std::fs::write(&mode, "").unwrap();
        let clean = podman_leftover_checks(Some(&stub), Some("abc1234567"));
        assert_eq!(clean.len(), 1);
        assert_eq!(clean[0].level, Level::Ok);
        assert!(clean[0].detail.contains("none"));
        let _ = std::fs::remove_dir_all(&dir);
    }
}
