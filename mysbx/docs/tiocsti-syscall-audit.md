<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Audit: TIOCSTI and the dangerous-syscall class vs the pinned backends

Status: **audited** (bd myconfig-70zp, idea-file item 5 of
[ideas/merged-config-transparency.md](./ideas/merged-config-transparency.md)).
A read-the-pinned-source audit, the clampdown published-matrix pattern:
what each host-kernel backend actually denies, by which mechanism, and on
which kernel versions the mechanism depends.

## Method and pins

| Layer | Pinned version | Source read |
| --- | --- | --- |
| nono (via `myconfig.ai.dev.mysbx.nono.package`, default `pkgs.nono`) | 0.82.0 — both locks agree: the myconfig root `nixpkgs` input and the mysbx sub-flake's own lock both resolve to nixpkgs `c5553…` | tag `v0.61.1`, `crates/nono/src/sandbox/linux.rs` (identical policy shape in 0.82.0 — verified) |
| bubblewrap (via `pkgs.bubblewrap` in nix/mysbx.nix, `MYSBX_BWRAP`) | 0.13.1 (both locks) | upstream `bubblewrap.c` @ master (2026-11) — `--new-session` semantics unchanged since CVE-2017-5226 |
| mysbx nono profile | nix/mysbx.nix `nonoProfileJson`: `groups.include = []`, `/tmp`+`$TMPDIR` read+write only | — |

What a payload's terminal actually is on these backends: bwrap passes
fd 0/1/2 through unchanged, so the payload's stdin IS the invoking
terminal's device; bwrap `--dev /dev` builds a private tmpfs `/dev` but
binds the host's controlling tty at `/dev/console` when stdout is a tty
(bubblewrap.c `SETUP_MOUNT_DEV`, devnodes `null zero full random urandom
tty`, plus `console`). mysbx passes NO `--new-session` and no seccomp
program to bwrap. Under the nono backend, nono's Landlock layer wraps a
process whose fds are the same host tty.

## The per-backend matrix

| Vector | bubblewrap backend | nono backend (Landlock ABI ≥ 5) | nono backend (Landlock ABI < 5) |
| --- | --- | --- | --- |
| `TIOCSTI` on fd 0 / `/dev/tty` / `/dev/console` (inject keystrokes into the parent shell) | **NOT blocked by mysbx** — no seccomp, no `--new-session` (bubblewrap's own README: CVE-2017-5226). Blocked host-side only by `dev.tty.legacy_tiocsti=0` (kernel ≥ 6.2: unprivileged TIOCSTI → EPERM) | **Blocked — EACCES**, incidentally: nono 0.61.1 grants `AccessFs::IoctlDev` only for device inodes under a `Write`/`ReadWrite` path grant (`apply_with_abi`, `is_device_path`/`is_device_directory`; 0.82.0: the same logic in `normalize_path_access`, reached via `apply_with_abi_inner`); the host tty's inode lies under no granted path (the profile grants only the bwrap view: repo, `/mysbx-home`, mounts, `/nix/store` ro, `/tmp`) | **NOT blocked** — pre-V5 Landlock has no IoctlDev axis, and no nono seccomp rule covers `ioctl(2)` |
| `TIOCLINUX` (VT-console injection) | Not blocked by mysbx; inapplicable on a pty (it targets VT consoles, and a terminal-emulator run has none); a physical-console session would be exposed | same, under the same IoctlDev EACCES as above | same |
| keyring: `add_key`/`request_key`/`keyctl` | NOT blocked — no seccomp; only the host sysctl/userns posture | NOT blocked — nono's seccomp filters trap only `socket`/`socketpair`/`io_uring_setup` (static baselines) and `openat`/`openat2`/`connect`/`bind` (supervisor mediation); `deny_keychains_linux` is a filesystem deny under `$HOME` — irrelevant here (mysbx's home is a tmpfs, `groups.include = []`) and unenforceable under Landlock anyway | same |
| `perf_event_open` | NOT blocked by mysbx; host sysctl `perf_event_paranoid ≥ 2` (doctor's sysctl gate warns) | same — no nono filter | same |
| `userfaultfd`, `process_vm_*`, `ptrace` | NOT blocked by mysbx; host posture: `yama.ptrace_scope ≥ 1` (doctor gate), `vm.unprivileged_userfaultfd` | same — no nono filter | same |
| io_uring (`io_uring_setup`/`_enter`/`_register`) | NOT blocked — no seccomp | **Blocked in every restricted network mode** (`EPERM`): nono's `BlockAll`/`TcpOnly` static baselines and the proxy filter deny `io_uring_setup`; NOT blocked under unrestricted-IP `AllowAll` with no baseline | same |
| unprivileged BPF | NOT blocked by mysbx; host sysctl `unprivileged_bpf_disabled ≥ 1` (doctor gate) | same — no nono filter | same |

Non-host-kernel backends are out of this audit's scope by design (the
bead's boundary): `podman-gvisor` runs the payload under Sentry's own
syscall surface, `podman-krun`/`krun`/`microvm-qemu`/`microvm-ch` run a
guest kernel — their TIOCSTI stance is the guest's, and the multiplexer
session's pty is backend-local there.

## Findings

1. **The pinned nono (0.61.1 and 0.82.0, verified at both tags) has NO
   seccomp rule for `ioctl`/TIOCSTI.**
   The kernel-level TIOCSTI protection on the nono backend is entirely
   Landlock V5+ `IoctlDev` — a mechanism nono added so TUIs can do
   `TCGETS`/`TIOCGWINSZ` on devices they are granted, whose security
   value for mysbx is *incidental*: mysbx's profile grants no device
   path at all, so every `ioctl` on the host tty returns `EACCES`. That
   is the desired outcome today, but it is load-bearing accident, not
   policy: a future profile or grant that adds a writable path covering
   a device (or a nono release that re-broadens `is_device_directory`)
   would silently lift it, and kernels below Landlock V5 never had it.
2. **The bubblewrap backend does not block TIOCSTI at all** — no
   `--new-session`, no seccomp filter (both are bubblewrap's documented
   answers, CVE-2017-5226). On the mysbx hosts' kernels (≥ 6.12,
   `dev.tty.legacy_tiocsti = 0`) the kernel itself refuses unprivileged
   TIOCSTI, so the practical exposure today is a host-sysctl away; but
   mysbx neither states nor checks that assumption, and `--new-session`
   has its own cost (greywall's finding: a new session breaks SIGWINCH
   delivery for TUI payloads — exactly the multiplexer sessions mysbx
   runs). Filed as follow-up bead bd myconfig-v1ix (discovered-from
   myconfig-70zp).
3. **The keyring/perf_event_open/userfaultfd/ptrace class is covered
   nowhere in mysbx's backends** — by design, nono's filters are network
   + pathname-mediation only. The existing mitigation is the host sysctl
   posture, which `mysbx doctor`'s readiness gate (bd myconfig-nj1s)
   already reports. `dev.tty.legacy_tiocsti` is NOT in that table; adding
   it is part of the follow-up bead.
4. io_uring is denied by nono in every restricted mode — the one
   dangerous-syscall class the idea file named that the pinned nono
   demonstrably blocks.
