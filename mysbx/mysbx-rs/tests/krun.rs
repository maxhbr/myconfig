// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Golden argv tests of the direct-libkrun backend (`backend =
// "krun"`, docs/design/backends.md D3, bd myconfig-dak.3).
//!
//! Every fixture under `tests/assets/krun/*.txt` is the *expected*
//! launcher argv of [`krun_argv`] for one case, one argument per
//! line, compared byte for byte — the same convention as
//! `tests/argv.rs` and the podman goldens. The builder is pure
//! (paths are synthetic `/synth/...`), so the fixtures need no
//! tempdirs and are machine-independent.

use mysbx::bwrap::{Payload, Workspace};
use mysbx::config::{Mode, Mount, Multiplexer};
use mysbx::krun::{
    backing_paths, git_dir_tag, krun_argv, Params, DEFAULT_CPUS, DEFAULT_RAM_MIB, GUEST_SHARE_ROOT,
    SCRATCH_IMG,
};
use mysbx::merge::Merged;
use mysbx::repo::Repo;
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::path::PathBuf;

/// A synthetic repo (paths need not exist — the builder is pure).
fn synth_repo() -> Repo {
    Repo {
        root: PathBuf::from("/home/synth/repo"),
        sidecar: PathBuf::from("/home/synth/repo.mysbx"),
        git_dirs: Vec::new(),
        worktrees: None,
    }
}

fn base(network: bool) -> Merged {
    let network = if network {
        mysbx::config::Network::Shared
    } else {
        mysbx::config::Network::None
    };
    Merged {
        backend: Some("krun".into()),
        network,
        nested_virt: false,
        mounts: Vec::new(),
        env: BTreeMap::new(),
        nix: BTreeMap::new(),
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
        store: Some(mysbx::config::Store::Host),
        profile: None,
        default_agent: None,
        must_use_session: false,
        masked: Vec::new(),
        protected: Vec::new(),
        hygiene_default: false,
        multiplexer: Multiplexer::None,
        display: mysbx::config::Display::Off,
    }
}

fn make_mount(path: &str, dest: Option<&str>, mode: Mode) -> Mount {
    Mount {
        file: false,
        path: path.to_string(),
        dest: dest.map(|d| d.to_string()),
        mode,
        deny_paths: Vec::new(),
    }
}

fn params<'a>(
    rootfs: &'a str,
    shell: &'a str,
    mux_entry: Option<&'a str>,
    workspace: Workspace<'a>,
) -> Params<'a> {
    Params {
        rootfs,
        shell,
        tools_path: "/synth/bin",
        ca_bundle: None,
        mux_entry,
        agent: None,
        workspace,
        memory: None,
        cpus: None,
        git_trust: None,
        scratch: None,
        store_disk: None,
        verbose: false,
        detachable: false,
        egress: None,
        npmrc: None,
        node_major: None,
    }
}

fn assert_golden(rel: &str, argv: &[String]) {
    let path = format!("tests/assets/krun/{rel}");
    let mut rendered = String::new();
    for arg in argv {
        rendered.push_str(arg);
        rendered.push('\n');
    }
    // The same bless convention as tests/argv.rs:
    // MYSBX_BLESS_GOLDEN=1 rewrites the asset after a deliberate argv
    // change.
    if std::env::var_os("MYSBX_BLESS_GOLDEN").is_some() {
        std::fs::write(&path, &rendered).unwrap_or_else(|e| panic!("cannot bless {path}: {e}"));
        return;
    }
    let expected =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("cannot read golden {path}: {e}"));
    if rendered != expected {
        panic!("golden {rel} mismatch:\n--- expected ---\n{expected}\n--- actual ---\n{rendered}");
    }
}

fn run(cfg: &Merged, repo: &Repo, payload: &Payload, params: &Params<'_>) -> Vec<String> {
    // The resolver fixture pins the goldens — the host's real
    // /etc/resolv.conf differs per machine (bd myconfig-dak.6) — and
    // so does the outer host's name (MYSBX_HOST, the same
    // `MYSBX_RESOLV_SOURCE` pattern).
    std::env::set_var("MYSBX_RESOLV_SOURCE", "tests/assets/krun/resolv.conf");
    std::env::set_var("MYSBX_HOSTNAME", "localhost");
    let host_env = BTreeMap::new();
    krun_argv(cfg, repo, payload, &host_env, params).expect("the argv builds")
}

#[test]
fn a_channel_less_proxy_only_run_is_refused_by_the_builder() {
    // The fail-closed half of the C3 lift (bd myconfig-ild7): a
    // `network = "proxy-only"` run WITHOUT the egress channel is
    // refused by the builder itself, defense in depth next to the
    // pipeline's step-4b gate — never a silent TSI shared network
    // (the implicit vsock would dial from the launcher's netns).
    let mut cfg = base(true);
    cfg.network = mysbx::config::Network::ProxyOnly;
    let params = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    let host_env = BTreeMap::new();
    let err = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &params)
        .expect_err("a channel-less proxy-only krun run must be refused");
    assert!(matches!(err, mysbx::krun::Error::ProxyOnlyRefused), "{err}");
}

#[test]
fn a_channel_without_the_profile_is_refused_by_the_krun_builder() {
    // The inverse gate (bd myconfig-krab's twin): the channel
    // renders only under its profile — a shared run carrying one
    // is a wiring error the builder refuses, not an explicit vsock
    // silently attached to a shared config.
    let mut cfg = base(true);
    let channel = mysbx::bwrap::EgressChannel {
        socket_dir: "/run/user/1000/mysbx-egress/1234",
        socket: "litellm.sock",
        port: 4000,
        relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
        etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
        allow_domains: &[],
        connect_ports: &[],
        public: false,
    };
    let p = mysbx::krun::Params {
        egress: Some(&channel),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let host_env = BTreeMap::new();
    let err = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p)
        .expect_err("a channel on a shared krun run must be refused");
    assert!(
        matches!(err, mysbx::krun::Error::EgressChannelWithoutProfile),
        "{err}"
    );
}

#[test]
fn a_channel_with_a_table_renders_like_a_plain_brokered_run_on_the_krun_builder() {
    // The CONNECT table rides the SAME channel the model lane uses
    // (bd myconfig-ger7 — n8kv.2 C7a): the VM transports are
    // transparent byte pipes to the per-run broker, which polices
    // the table on every backend — so a channel with rows renders
    // exactly like a plain brokered one at the argv level; the
    // table itself lives in the broker's argv and the injected
    // proxy names, not the launcher's. The public flag stays a
    // bubblewrap-only lane (network_public: false, the fvi gate
    // refuses it upstream), so it must not reach this builder —
    // asserted by never carrying it here.
    for (domains, ports) in [
        (vec!["api.openai.com".to_string()], vec![443]),
        (vec![], vec![443]),
    ] {
        let mut cfg = base(true);
        cfg.network = mysbx::config::Network::ProxyOnly;
        let channel = mysbx::bwrap::EgressChannel {
            socket_dir: "/run/user/1000/mysbx-egress/1234",
            socket: "litellm.sock",
            port: 4000,
            relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
            etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
            allow_domains: &domains,
            connect_ports: &ports,
            public: false,
        };
        let p = mysbx::krun::Params {
            egress: Some(&channel),
            ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
        };
        let host_env = BTreeMap::new();
        let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p)
            .expect("a table-carrying channel renders on krun");
        let plain = {
            let plain_channel = mysbx::bwrap::EgressChannel {
                allow_domains: &[],
                connect_ports: &[],
                ..channel
            };
            let plain_p = mysbx::krun::Params {
                egress: Some(&plain_channel),
                ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
            };
            krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &plain_p)
                .expect("the plain brokered channel renders on krun")
        };
        // The launcher argv is byte-identical: the table rides the
        // broker's own argv (spawned host-side), not the VM's. The
        // guest env differs ONLY by the E8 injection below — all
        // six names of it, each an `--env NAME=VALUE` PAIR (the
        // test originally stripped only the values of the first
        // two names, leaving orphan `--env` flags behind).
        let strip = |argv: &[String]| -> Vec<String> {
            let injected = |value: &str| {
                value.starts_with("HTTP_PROXY")
                    || value.starts_with("http_proxy")
                    || value.starts_with("HTTPS_PROXY")
                    || value.starts_with("https_proxy")
                    || value.starts_with("NO_PROXY")
                    || value.starts_with("no_proxy")
                    || value.starts_with("NODE_USE_ENV_PROXY=")
            };
            let mut out: Vec<String> = Vec::new();
            let mut i = 0;
            while i < argv.len() {
                if argv[i] == "--env" && i + 1 < argv.len() && injected(&argv[i + 1]) {
                    i += 2;
                } else {
                    out.push(argv[i].clone());
                    i += 1;
                }
            }
            out
        };
        assert_eq!(strip(&argv), strip(&plain));
    }
}

#[test]
fn proxy_only_golden_renders_the_restricted_vsock_channel() {
    // The lift's argv shape (bd myconfig-ild7 — n8kv.2 C3): the
    // launcher gets `--network restricted` plus the channel pair —
    // the broker socket the VMM's muxer connects per guest
    // connection, and the model port mapped onto the explicit
    // vsock. The guest env carries the krun restricted marker (the
    // init starts the baked vsock bridge) and the guest-loopback
    // `MYSBX_EGRESS_PROXY` spelling (the bridge listens on
    // 127.0.0.1, unlike the qemu gateway). No `--network none` —
    // the explicit vsock IS the fence, and no relay pin rides the
    // argv (the VMM itself is the relay).
    let mut cfg = base(false);
    cfg.network = mysbx::config::Network::ProxyOnly;
    let channel = mysbx::bwrap::EgressChannel {
        socket_dir: "/run/user/1000/mysbx-egress/1234",
        socket: "litellm.sock",
        port: 4000,
        relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
        etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
        allow_domains: &[],
        connect_ports: &[],
        public: false,
    };
    let p = mysbx::krun::Params {
        egress: Some(&channel),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let host_env = BTreeMap::new();
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p)
        .unwrap_or_else(|e| panic!("the restricted argv builds: {e}"));
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--network" && w[1] == "restricted"));
    assert!(
        argv.windows(2).any(|w| w[0] == "--egress-socket"
            && w[1] == "/run/user/1000/mysbx-egress/1234/litellm.sock"),
        "the socket is the broker dir plus the pinned name: {argv:?}"
    );
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--egress-port" && w[1] == "4000"));
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--env" && w[1] == "MYSBX_KRUN_NET=restricted"));
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--env" && w[1] == "MYSBX_EGRESS_PROXY=http://127.0.0.1:4000"));
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--env" && w[1] == "MYSBX_NETWORK=proxy-only"));
    assert!(!argv.iter().any(|a| a == "none"));
    assert!(
        !argv.iter().any(|a| a.contains("aaaa-mysbx")),
        "the relay pin never rides the krun argv — the VMM's muxer is the relay: {argv:?}"
    );
    assert_golden("egress-proxy-only.txt", &argv);
}

#[test]
fn node_env_proxy_injects_on_a_paired_channel_with_a_new_enough_node() {
    // C7b (n8kv idea 13, bd myconfig-f23e): a table-carrying channel
    // gets NODE_USE_ENV_PROXY in the guest env when the wrapper-side
    // node major pin says the nodejs understands it — the krun twin
    // of the bwrap test.
    let mut cfg = base(false);
    cfg.network = mysbx::config::Network::ProxyOnly;
    let channel = mysbx::bwrap::EgressChannel {
        socket_dir: "/run/user/1000/mysbx-egress/1234",
        socket: "litellm.sock",
        port: 4000,
        relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
        etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
        allow_domains: &[],
        connect_ports: &[443],
        public: false,
    };
    let p = mysbx::krun::Params {
        egress: Some(&channel),
        node_major: Some(mysbx::bwrap::NODE_ENV_PROXY_MIN_MAJOR),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &BTreeMap::new(), &p).unwrap();
    assert!(
        argv.windows(2)
            .any(|w| w[0] == "--env" && w[1] == "NODE_USE_ENV_PROXY=1"),
        "a paired channel with node >= {} carries NODE_USE_ENV_PROXY=1: {argv:?}",
        mysbx::bwrap::NODE_ENV_PROXY_MIN_MAJOR
    );
}

#[test]
fn node_env_proxy_absent_without_a_node_pin_or_a_table() {
    // No pin (or no table): nothing injected — the same honesty rule
    // as the bwrap twin.
    let mut cfg = base(false);
    cfg.network = mysbx::config::Network::ProxyOnly;
    let channel = mysbx::bwrap::EgressChannel {
        socket_dir: "/run/user/1000/mysbx-egress/1234",
        socket: "litellm.sock",
        port: 4000,
        relay_bin: "/synth/store/aaaa-mysbx/bin/mysbx-egress-relay",
        etc_dir: "/synth/store/bbbb-mysbx-egress-etc",
        allow_domains: &[],
        connect_ports: &[443],
        public: false,
    };
    let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.egress = Some(&channel);
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &BTreeMap::new(), &p).unwrap();
    assert!(
        !argv.iter().any(|a| a.contains("NODE_USE_ENV_PROXY")),
        "no node pin means no NODE_USE_ENV_PROXY: {argv:?}"
    );
    // And a plain proxy-only run (no table) injects it with a pin
    // either — there is no lane to honor.
    let channel_plain = mysbx::bwrap::EgressChannel {
        connect_ports: &[],
        ..channel
    };
    let p2 = mysbx::krun::Params {
        egress: Some(&channel_plain),
        node_major: Some(mysbx::bwrap::NODE_ENV_PROXY_MIN_MAJOR),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let argv2 = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &BTreeMap::new(), &p2).unwrap();
    assert!(
        !argv2.iter().any(|a| a.contains("NODE_USE_ENV_PROXY")),
        "no table means no NODE_USE_ENV_PROXY: {argv2:?}"
    );
}

#[test]
fn the_npmrc_pin_shares_ro_and_stages_a_slot() {
    // C7b: the generated credential-free `.npmrc` rides the ro staging tree under the
    // `npmrc` slot and is placed at the sandbox home by the guest
    // init's share loop — the two lists (stage_binds / krun_shares)
    // stay in lockstep.
    let cfg = base(false);
    let p = mysbx::krun::Params {
        npmrc: Some("/synth/store/npmrc-mysbx"),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).unwrap();
    assert!(
        binds.iter().any(|(host, ro, slot)| {
            host == "/synth/store/npmrc-mysbx" && *ro && slot == "npmrc"
        }),
        "the npmrc is staged ro under its slot: {binds:?}"
    );
}

#[test]
fn golden_minimal_config() {
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert_golden("minimal.txt", &argv);
}

#[test]
fn a_detached_krun_run_sets_mysbx_detachable_in_the_guest_env() {
    // docs/design/detach.md B7 on the direct backend: the guest env
    // carries `MYSBX_DETACHABLE=1`, set after `[env]`/`TMUX_TMPDIR` in
    // sandbox_env — and a foreground run's env carries it not (B7's
    // byte-identity promise).
    let detached = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &Params {
            detachable: true,
            ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
        },
    );
    let envs: Vec<&str> = detached
        .windows(2)
        .filter(|w| w[0] == "--env")
        .map(|w| w[1].as_str())
        .collect();
    assert!(
        envs.contains(&"MYSBX_DETACHABLE=1"),
        "the detached mark is set: {envs:?}"
    );
    let plain = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    let envs: Vec<&str> = plain
        .windows(2)
        .filter(|w| w[0] == "--env")
        .map(|w| w[1].as_str())
        .collect();
    assert!(
        !envs.iter().any(|e| e.starts_with("MYSBX_DETACHABLE=")),
        "the foreground env carries no mark: {envs:?}"
    );
}

#[test]
fn golden_verbose_forwards_the_flag_to_the_launcher() {
    // The verbose pass-through: mysbx `--verbose` renders the
    // launcher's `--verbose` FIRST — the caller's mode switch, ahead
    // of the VM size it configures. Everything else stays the argv
    // of the plain run.
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &Params {
            verbose: true,
            ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
        },
    );
    assert_golden("verbose.txt", &argv);
}

#[test]
fn golden_one_ro_mount() {
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/home/synth/data", None, Mode::Ro));
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert_golden("ro-mount.txt", &argv);
}

#[test]
fn golden_one_rw_mount_with_explicit_dest() {
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/srv/data"), Mode::Rw));
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert_golden("rw-mount.txt", &argv);
}

#[test]
fn golden_state_dirs() {
    let mut cfg = base(true);
    cfg.state_dirs.push(".cache".into());
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert_golden("state-dirs.txt", &argv);
}

/// The index of `needle` in `argv`, or a panic naming it.
fn pos_of(argv: &[String], needle: &str) -> usize {
    argv.iter()
        .position(|a| a == needle)
        .unwrap_or_else(|| panic!("{needle} missing"))
}

#[test]
fn the_worktrees_sibling_is_an_implicit_rw_share_of_a_live_run() {
    // The workmux `<repo>__worktrees` sibling: shared rw at its real
    // host path when it exists, right after the workspace and before
    // the state dirs — the same implicit bind bwrap/podman add.
    let mut repo = synth_repo();
    repo.worktrees = Some(PathBuf::from("/home/synth/repo__worktrees"));
    let mut cfg = base(true);
    cfg.state_dirs.push(".cache".into());
    let p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    let argv = run(&cfg, &repo, &Payload::Shell, &p);
    let pos = |needle: &str| {
        argv.iter()
            .position(|a| a == needle)
            .unwrap_or_else(|| panic!("{needle} missing"))
    };
    let wt = pos("stage-rw:worktrees@/home/synth/repo__worktrees rw");
    assert_eq!(argv[wt - 1], "--rw-share");
    assert!(pos("stage-rw:workspace@/home/synth/repo rw") < wt);
    assert!(wt < pos("stage-rw:state--cache@/mysbx-home/.cache rw"));
    let binds = mysbx::krun::stage_binds(&cfg, &repo, &p).expect("the stage binds build");
    assert!(binds.contains(&(
        "/home/synth/repo__worktrees".to_owned(),
        false,
        "worktrees".to_owned()
    )));

    // a mount covering the sibling is refused like on bwrap
    cfg.mounts.push(make_mount(
        "/synth/data",
        Some("/home/synth/repo__worktrees"),
        Mode::Ro,
    ));
    let err = krun_argv(&cfg, &repo, &Payload::Shell, &BTreeMap::new(), &p).unwrap_err();
    assert!(
        matches!(&err, mysbx::krun::Error::HiddenMount { hidden, .. }
            if hidden == "/home/synth/repo__worktrees"),
        "{err}"
    );

    // A CLONE run shares the SESSION's own worktrees directory at the
    // same sandbox path (workspace.md D3) — never the host's. Fresh
    // config: the mount added above would (rightly) be refused again.
    let cfg = base(true);
    let clone = params(
        "/synth/rootfs",
        "/synth/shell",
        None,
        Workspace::Clone {
            clone: Path::new("/synth/repo.mysbx/clones/s1"),
            worktrees: Path::new("/synth/repo.mysbx/clones/s1__worktrees"),
        },
    );
    let argv = run(&cfg, &repo, &Payload::Shell, &clone);
    let wt = pos_of(&argv, "stage-rw:worktrees@/home/synth/repo__worktrees rw");
    assert_eq!(argv[wt - 1], "--rw-share");
    assert!(pos_of(&argv, "stage-rw:workspace@/home/synth/repo rw") < wt);
    assert!(mysbx::krun::stage_binds(&cfg, &repo, &clone)
        .expect("the stage binds build")
        .contains(&(
            "/synth/repo.mysbx/clones/s1__worktrees".to_owned(),
            false,
            "worktrees".to_owned()
        )));

    // Without a sibling there is nothing to share.
    let cfg = base(true);
    assert!(!run(&cfg, &synth_repo(), &Payload::Shell, &p)
        .iter()
        .any(|a| a.contains("worktrees")));
    assert!(!mysbx::krun::stage_binds(&cfg, &synth_repo(), &p)
        .expect("the stage binds build")
        .iter()
        .any(|(_, _, slot)| slot == "worktrees"));
}

#[test]
fn approved_git_dirs_are_implicit_rw_shares_of_a_live_run() {
    // bd myconfig-2ww: a repo that is itself a linked worktree has a
    // `.git` FILE pointing at metadata outside the root; the bind
    // backends bind those directories rw, the direct VM backends
    // share them — rw, at their host paths, right after the
    // workspace — so the pointer resolves inside the guest.
    let mut repo = synth_repo();
    repo.git_dirs = vec![PathBuf::from("/home/synth/repo/.git/worktrees/wt")];
    let mut cfg = base(true);
    cfg.git_dirs.push("/home/synth/repo/.git".into());
    let p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    let argv = run(&cfg, &repo, &Payload::Shell, &p);
    let gitdir = "/home/synth/repo/.git/worktrees/wt";
    let slot = git_dir_tag(gitdir);
    let share = format!("stage-rw:{slot}@{gitdir} rw");
    let gd = argv
        .iter()
        .position(|a| a == &share)
        .unwrap_or_else(|| panic!("{share} missing: {argv:?}"));
    assert_eq!(argv[gd - 1], "--rw-share");
    assert!(
        argv.iter()
            .position(|a| a == "stage-rw:workspace@/home/synth/repo rw")
            .unwrap()
            < gd
    );
    // The git dirs come before the worktrees sibling, like bwrap's
    // bind order (backends.md D3).
    repo.worktrees = Some(PathBuf::from("/home/synth/repo__worktrees"));
    let argv = run(&cfg, &repo, &Payload::Shell, &p);
    let gd = argv
        .iter()
        .position(|a| a == &share)
        .unwrap_or_else(|| panic!("{share} missing"));
    let wt = argv
        .iter()
        .position(|a| a == "stage-rw:worktrees@/home/synth/repo__worktrees rw")
        .unwrap();
    assert!(gd < wt);
    let binds = mysbx::krun::stage_binds(&cfg, &repo, &p).expect("the binds build");
    assert!(binds.contains(&(gitdir.to_owned(), false, slot.clone(),)));
    // The backing map (the trust files' second spelling) carries it.
    let backing = backing_paths(&cfg, &repo, &p).expect("the backing map builds");
    assert!(backing.contains(&(
        gitdir.to_owned(),
        format!("{GUEST_SHARE_ROOT}/stage-rw/{slot}")
    )));

    // Without an approval the run is REFUSED — a repo-writable
    // pointer is not a mount specification on this backend either.
    // Both consumption sites refuse: the share list (the argv a
    // dry run audits) and the outer stage binds.
    let mut unapproved = base(true);
    unapproved.git_dirs.clear();
    let err = krun_argv(&unapproved, &repo, &Payload::Shell, &BTreeMap::new(), &p).unwrap_err();
    assert!(err.to_string().contains("is not approved"), "{err}");
    assert!(mysbx::krun::stage_binds(&unapproved, &repo, &p)
        .unwrap_err()
        .to_string()
        .contains("is not approved"));

    // A protected target is refused with the same text as on bwrap.
    let mut protected = synth_repo();
    protected.git_dirs = vec![PathBuf::from("/tmp/evildoer")];
    let err = krun_argv(&cfg, &protected, &Payload::Shell, &BTreeMap::new(), &p).unwrap_err();
    assert!(err.to_string().contains("protected sandbox path"), "{err}");

    // A gitdir under a first component the guest cannot place a
    // share under (no baked mountpoint, `SHARE_ROOTS`) is a
    // REFUSAL — the one honest krun-vs-bwrap divergence: bwrap
    // binds the directory, a VM guest cannot link it (the init
    // can only place shares below the baked roots).
    let mut unplaceable = synth_repo();
    unplaceable.git_dirs = vec![PathBuf::from("/var/lib/some-gitdir")];
    let mut placeable_cfg = base(true);
    placeable_cfg.git_dirs.push("/var/lib/some-gitdir".into());
    let err = krun_argv(
        &placeable_cfg,
        &unplaceable,
        &Payload::Shell,
        &BTreeMap::new(),
        &p,
    )
    .unwrap_err();
    assert!(
        matches!(&err, mysbx::krun::Error::UnknownShareRoot { root, .. } if root == "/var"),
        "{err}"
    );

    // A mount covering the gitdir is refused like every implicit share.
    let mut hiding = base(true);
    hiding.git_dirs.push("/home/synth/repo/.git".into());
    hiding.mounts.push(make_mount(
        "/synth/data",
        Some("/home/synth/repo/.git"),
        Mode::Ro,
    ));
    let err = krun_argv(&hiding, &repo, &Payload::Shell, &BTreeMap::new(), &p).unwrap_err();
    assert!(
        matches!(&err, mysbx::krun::Error::HiddenMount { hidden, .. }
            if hidden == "/home/synth/repo/.git/worktrees/wt"),
        "{err}"
    );

    // A CLONE run shares NONE: the clone carries its own `.git`
    // directory (workspace.md D3), there is nothing to approve.
    let clone = params(
        "/synth/rootfs",
        "/synth/shell",
        None,
        Workspace::Clone {
            clone: Path::new("/synth/repo.mysbx/clones/s1"),
            worktrees: Path::new("/synth/repo.mysbx/clones/s1__worktrees"),
        },
    );
    // Even WITHOUT an approval: the pointer never applies.
    let unapproved_cfg = base(true);
    let argv = run(&unapproved_cfg, &repo, &Payload::Shell, &clone);
    assert!(!argv.iter().any(|a| a.starts_with("stage-rw:g-")));
    assert!(!mysbx::krun::stage_binds(&unapproved_cfg, &repo, &clone)
        .expect("the binds build")
        .iter()
        .any(|(_, _, slot)| slot.starts_with("g-")));
}

#[test]
fn a_mount_covering_a_state_dir_is_refused() {
    // The bwrap/podman `HiddenMount` refusal: a ro config mount of
    // `.claude` would cover the `.claude/projects` state share.
    let mut cfg = base(true);
    cfg.state_dirs.push(".claude/projects".into());
    cfg.mounts.push(make_mount(
        "/synth/claude",
        Some("/mysbx-home/.claude"),
        Mode::Ro,
    ));
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &BTreeMap::new(),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(
        matches!(&err, mysbx::krun::Error::HiddenMount { dest, hidden, .. }
            if dest == "/mysbx-home/.claude" && hidden == "/mysbx-home/.claude/projects"),
        "{err}"
    );
}

#[test]
fn a_mount_below_a_state_dir_is_placed_after_it() {
    // Implicit shares come first, so the init's bind of the mount
    // lands on top of the state share, not under it.
    let mut cfg = base(true);
    cfg.state_dirs.push(".claude".into());
    cfg.mounts.push(make_mount(
        "/synth/settings.json",
        Some("/mysbx-home/.claude/settings.json"),
        Mode::Ro,
    ));
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    let pos = |needle: &str| {
        argv.iter()
            .position(|a| a.ends_with(needle))
            .unwrap_or_else(|| panic!("{needle} missing"))
    };
    assert!(pos("@/mysbx-home/.claude rw") < pos("@/mysbx-home/.claude/settings.json ro"));
}

#[test]
fn golden_command_payload() {
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Command(vec!["/synth/bin/prog".into(), "--flag".into()]),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert_golden("command.txt", &argv);
}

#[test]
fn golden_clone_session() {
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params(
            "/synth/rootfs",
            "/synth/shell",
            None,
            Workspace::Clone {
                clone: Path::new("/synth/repo.mysbx/clones/s1"),
                worktrees: Path::new("/synth/repo.mysbx/clones/s1__worktrees"),
            },
        ),
    );
    assert_golden("clone-session.txt", &argv);
}

#[test]
fn nix_settings_render_as_the_guests_only_nix_config() {
    // The [nix] table (bd myconfig-j23): on the direct-krun guest
    // NIX_CONFIG is the ONLY nix configuration — there is no
    // /etc/nix/nix.conf pin, the rootfs bakes none. It lands after
    // the [env] layer and before the infrastructure block, like on
    // every backend.
    let mut cfg = base(true);
    cfg.env.insert("EDITOR".into(), "repo-nvim".into());
    cfg.nix
        .insert("experimental-features".into(), "nix-command flakes".into());
    let mut host_env = std::collections::BTreeMap::new();
    host_env.insert("TERM".into(), "xterm-256color".into());
    let argv = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap();
    let envs: Vec<&str> = argv
        .windows(2)
        .filter(|w| w[0] == "--env")
        .map(|w| w[1].as_str())
        .collect();
    let editor = envs.iter().position(|e| e.starts_with("EDITOR="));
    let nix = envs
        .iter()
        .position(|e| e.starts_with("NIX_CONFIG=experimental-features = nix-command flakes"));
    let home = envs.iter().position(|e| e.starts_with("HOME="));
    let (Some(editor), Some(nix), Some(home)) = (editor, nix, home) else {
        panic!("missing env entries: {envs:?}");
    };
    assert!(editor < nix && nix < home, "{envs:?}");
}

#[test]
fn infrastructure_environment_values_replace_lower_precedence_duplicates() {
    let mut cfg = base(true);
    cfg.env.insert("HOME".into(), "/config-home".into());
    cfg.env.insert("PATH".into(), "/config-path".into());
    let mut host_env = std::collections::BTreeMap::new();
    host_env.insert("HOME".into(), "/host-home".into());
    host_env.insert("PATH".into(), "/host-path".into());
    let argv = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap();
    let envs: Vec<&str> = argv
        .windows(2)
        .filter(|w| w[0] == "--env")
        .map(|w| w[1].as_str())
        .collect();
    assert_eq!(envs.iter().filter(|e| e.starts_with("HOME=")).count(), 1);
    assert_eq!(
        envs.iter().find(|e| e.starts_with("HOME=")),
        Some(&"HOME=/mysbx-home")
    );
    assert_eq!(
        envs.iter().find(|e| e.starts_with("PATH=")),
        Some(&"PATH=/synth/bin")
    );
}

#[test]
fn backing_paths_map_every_share_to_its_staging_slot() {
    // bd myconfig-n4b: the trust texts must name the share BACKING
    // paths too (nix's libgit2 realpaths the symlinked workspace).
    // The map: the workspace at its repo path, a mount at its dest,
    // the store, and the trust files — each <GUEST_SHARE_ROOT>/
    // <stage-device>/<slot>.
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/git", Some("/srv/gitdir"), Mode::Rw));
    let p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    let map = backing_paths(&cfg, &synth_repo(), &p).expect("the backing map");
    let lookup = |sandbox: &str| {
        map.iter()
            .find(|(s, _)| s == sandbox)
            .map(|(_, b)| b.clone())
            .unwrap_or_else(|| panic!("no backing path for {sandbox}"))
    };
    assert_eq!(lookup("/nix/store"), "/tmp/mysbx-shares/stage-ro/store");
    assert_eq!(
        lookup("/home/synth/repo"),
        "/tmp/mysbx-shares/stage-rw/workspace"
    );
    assert_eq!(
        lookup("/srv/gitdir"),
        "/tmp/mysbx-shares/stage-rw/m-7a9d67a26a"
    );
    // The trustfs shares back at the VIRTUAL device's root (bd
    // myconfig-dak.8): the run's git-trust shares, when the config
    // carries a git trust.
    let trust = mysbx::krun::GitTrust {
        global_text: String::new(),
        system_text: String::new(),
    };
    let p = Params {
        git_trust: Some(&trust),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let map = backing_paths(&cfg, &synth_repo(), &p).expect("the backing map");
    let lookup_b = |sandbox: &str| {
        map.iter()
            .find(|(s, _)| s == sandbox)
            .map(|(_, b)| b.clone())
            .unwrap_or_else(|| panic!("no backing path for {sandbox}"))
    };
    assert_eq!(
        lookup_b("/etc/mysbx/gitconfig"),
        "/tmp/mysbx-shares/trustfs/gittrust-global"
    );
    assert_eq!(
        lookup_b("/etc/gitconfig"),
        "/tmp/mysbx-shares/trustfs/gittrust-system"
    );
}

#[test]
fn the_nix_var_share_rides_only_with_network_and_scratch() {
    // bd myconfig-j23: the host nix db ride-along — a LINKLESS ro
    // slot the init consumes (no sandbox link, NOLINK_DEST), gated
    // on the network (the bwrap tier's /nix/var/nix bind gate) and
    // the scratch (no writable surface, no guest nix state).
    let cfg = base(true); // base: network shared
    let p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    assert!(
        !mysbx::krun::stage_binds(&cfg, &synth_repo(), &p)
            .expect("the stage binds build")
            .iter()
            .any(|(_, _, slot)| slot == "nix-var"),
        "no scratch: no nix-var share"
    );
    let p = Params {
        scratch: Some("/synth/scratch.img"),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).expect("the stage binds build");
    let (src, ro, _) = binds
        .iter()
        .find(|(_, _, slot)| slot == "nix-var")
        .expect("scratch + network: the nix-var share");
    assert_eq!(src, "/nix/var/nix");
    assert!(ro, "the db ride-along is read-only");
    // the argv twin renders it LINKLESS:
    let host_env = std::collections::BTreeMap::new();
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p).unwrap();
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--ro-share" && w[1] == "stage-ro:nix-var@- ro"));
    // network = false: no share, even with a scratch
    let cfg = base(false);
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p).unwrap();
    assert!(!argv
        .windows(2)
        .any(|w| w[0] == "--ro-share" && w[1].starts_with("stage-ro:nix-var")));
}

#[test]
fn a_scratch_param_renders_the_flag_and_the_announcement() {
    // The scratch disk (bd myconfig-dak.7): the flag names the
    // launcher-view SCRATCH_IMG, and the PRESENCE announcement rides
    // the manifest env (the init identifies the disk as the only
    // /dev/vd*, never by name). Without the param neither appears.
    let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.scratch = Some(SCRATCH_IMG);
    let argv = run(&base(true), &synth_repo(), &Payload::Shell, &p);
    let i = argv
        .iter()
        .position(|a| a == "--scratch")
        .expect("the --scratch flag");
    assert_eq!(argv[i + 1], SCRATCH_IMG);
    let j = argv
        .windows(2)
        .position(|w| w[0] == "--env" && w[1] == "MYSBX_VM_SCRATCH=1")
        .expect("the manifest env announcement");
    // The announcement rides AFTER the network flag section, before
    // --chdir (render order: cpus/ram, rootfs, init, devices,
    // manifest, shares, envs, network, scratch, chdir, payload).
    assert!(argv[i + 1..j].iter().all(|a| a != "--chdir"));
    // Without the param: no flag, no announcement.
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert!(!argv.iter().any(|a| a == "--scratch"));
    assert!(!argv.windows(2).any(|w| w[1] == "MYSBX_VM_SCRATCH=1"));
}

#[test]
fn a_store_disk_param_replaces_the_host_store_share() {
    // docs/design/guest-store.md: the erofs image the Nix wrapper
    // bakes REPLACES D3's whole-store share — no store share in the
    // argv, no store slot in the staging binds (a bind would carry
    // the host store the run exists to keep out), the flag names the
    // image and the env announces it (the init mounts it at /nix,
    // identified by the /sys/block ro flag — never by name).
    let cfg = base(true);
    let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.store_disk = Some("/synth/store-disk.img");
    let argv = run(&cfg, &synth_repo(), &Payload::Shell, &p);
    assert!(
        !argv
            .windows(2)
            .any(|w| w[0] == "--ro-share" && w[1] == "stage-ro:store@/nix/store ro"),
        "no host store share in a baked run"
    );
    let i = argv
        .iter()
        .position(|a| a == "--store-disk")
        .expect("the --store-disk flag");
    assert_eq!(argv[i + 1], "/synth/store-disk.img");
    let j = argv
        .windows(2)
        .position(|w| w[0] == "--env" && w[1] == "MYSBX_VM_STORE_DISK=1")
        .expect("the manifest env announcement");
    assert!(argv[i + 1..j].iter().all(|a| a != "--chdir"));
    // The staging binds drop the store slot with the share.
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).expect("the stage binds build");
    assert!(
        !binds.iter().any(|(_, _, slot)| slot == "store"),
        "no host store slot in the staging binds"
    );
    // Without the param: no flag, no announcement — the pre-key argv.
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert!(!argv.iter().any(|a| a == "--store-disk"));
    assert!(
        argv.windows(2)
            .any(|w| w[0] == "--ro-share" && w[1] == "stage-ro:store@/nix/store ro"),
        "the host run keeps the whole-store share"
    );
    assert!(mysbx::krun::stage_binds(
        &cfg,
        &synth_repo(),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    )
    .expect("the stage binds build")
    .iter()
    .any(|(_, _, slot)| slot == "store"));
}

#[test]
fn a_baked_run_needs_no_host_nix_db_ridealong() {
    // The j23 ride-along exists because a COPIED host db can diverge
    // from the LIVE host share (the mxu poison). The baked disk
    // carries its own REGISTERED db — one image, no divergence, no
    // reconcile — so neither the share nor its stage bind appears
    // in a baked run, even with the network and a scratch.
    let cfg = base(true);
    let p = Params {
        scratch: Some("/synth/scratch.img"),
        store_disk: Some("/synth/store-disk.img"),
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let argv = run(&cfg, &synth_repo(), &Payload::Shell, &p);
    assert!(
        !argv
            .windows(2)
            .any(|w| w[0] == "--ro-share" && w[1].starts_with("stage-ro:nix-var")),
        "no nix-var share in a baked run"
    );
    assert!(
        !mysbx::krun::stage_binds(&cfg, &synth_repo(), &p)
            .expect("the stage binds build")
            .iter()
            .any(|(_, _, slot)| slot == "nix-var"),
        "no nix-var stage bind in a baked run"
    );
    // The host run keeps both halves (the share gate of
    // the_nix_var_share_rides_only_with_network_and_scratch pins it;
    // this asserts the baked twin against the same params).
    let host_p = Params {
        scratch: Some("/synth/scratch.img"),
        store_disk: None,
        ..params("/synth/rootfs", "/synth/shell", None, Workspace::Live)
    };
    let argv = run(&cfg, &synth_repo(), &Payload::Shell, &host_p);
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--ro-share" && w[1] == "stage-ro:nix-var@- ro"));
}

#[test]
fn a_mount_never_hides_the_workspace_in_either_store_mode() {
    // The cover check exempts the STORE share by slot (a mount over
    // /nix/store is the placement guard's refusal, not a cover
    // violation). A positional [1..] slice would silently exempt the
    // WORKSPACE once the baked run drops the store share — pin both
    // modes: a mount whose dest covers the workspace is refused
    // either way, naming the workspace as the hidden share.
    for store_disk in [None, Some("/synth/store-disk.img")] {
        let mut cfg = base(true);
        cfg.mounts
            .push(make_mount("/synth/parent", Some("/home/synth"), Mode::Rw));
        let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
        p.store_disk = store_disk;
        let err = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &BTreeMap::new(), &p)
            .expect_err("a mount covering the workspace is a cover violation");
        assert!(
            matches!(&err, mysbx::krun::Error::HiddenMount { hidden, .. }
                if hidden == "/home/synth/repo"),
            "the cover refusal fires with store_disk={store_disk:?}: {err}"
        );
    }
}

#[test]
fn golden_baked_store_disk() {
    // The full baked argv as a golden: minimal config plus the store
    // disk — the store share is GONE, everything else is the
    // minimal.txt twin (the disk changes one section, never the
    // render shape).
    let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.store_disk = Some("/synth/store-disk.img");
    let argv = run(&base(true), &synth_repo(), &Payload::Shell, &p);
    assert_golden("baked-store.txt", &argv);
}

#[test]
fn clone_run_forces_configured_rw_mounts_read_only() {
    // workspace.md D4: in a clone run EVERY configured mount is
    // read-only — the session clone is the only writable bind.
    // Both halves of the backend's mount plumbing must carry the
    // downgrade: the staging binds (which tree a host dir lands in)
    // and the shares (the payload's contract).
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/srv/data"), Mode::Rw));
    let clone_path = Path::new("/synth/repo.mysbx/clones/s1");
    let p = params(
        "/synth/rootfs",
        "/synth/shell",
        None,
        Workspace::Clone {
            clone: clone_path,
            worktrees: Path::new("/synth/repo.mysbx/clones/s1__worktrees"),
        },
    );
    let argv = run(&cfg, &synth_repo(), &Payload::Shell, &p);
    // The share rides the RO staging device, marked ro:
    assert!(argv
        .windows(4)
        .any(|w| w[0] == "--ro-share" && w[1].starts_with("stage-ro:m-")));
    assert!(!argv
        .windows(2)
        .any(|w| w[0] == "--rw-share" && w[1].starts_with("stage-rw:m-")));
    // The staging bind carries the same downgrade:
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).expect("the stage binds build");
    let (bind, ro, slot) = binds
        .iter()
        .find(|(_, _, slot)| slot.starts_with("m-"))
        .expect("the configured mount's staging bind");
    assert_eq!(bind, "/synth/data");
    assert!(ro, "a configured rw mount is ro in a clone run");
    assert!(slot.starts_with("m-"));

    // The same config stays writable in a live run:
    let p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    let argv = run(&cfg, &synth_repo(), &Payload::Shell, &p);
    assert!(argv
        .windows(4)
        .any(|w| w[0] == "--rw-share" && w[1].starts_with("stage-rw:m-")));
    assert!(!argv
        .windows(2)
        .any(|w| w[0] == "--ro-share" && w[1].starts_with("stage-ro:m-")));
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).expect("the stage binds build");
    let (_, ro, _) = binds
        .iter()
        .find(|(_, _, slot)| slot.starts_with("m-"))
        .expect("the configured mount's staging bind");
    assert!(!ro, "the same mount stays rw in a live run");
}

#[test]
fn golden_multiplexer_session() {
    let mut cfg = base(true);
    cfg.multiplexer = Multiplexer::Tmux;
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params(
            "/synth/rootfs",
            "/synth/shell",
            Some("/synth/entry/tmux"),
            Workspace::Live,
        ),
    );
    assert_golden("mux-session.txt", &argv);
}

#[test]
fn a_session_multiplexer_without_an_entry_is_refused() {
    let mut cfg = base(true);
    cfg.multiplexer = Multiplexer::Tmux;
    let host_env = BTreeMap::new();
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert_eq!(
        err,
        mysbx::krun::Error::MultiplexerUnavailable {
            multiplexer: Multiplexer::Tmux,
        }
    );
    // A one-shot command never starts a session (cli.md D11): the
    // same config runs fine as `run -- CMD`.
    let argv = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Command(vec!["/synth/bin/true".into()]),
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert!(argv.is_ok());
}

#[test]
fn a_pids_limit_is_refused() {
    let mut cfg = base(true);
    cfg.pids_limit = Some(100);
    let host_env = BTreeMap::new();
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert_eq!(err, mysbx::krun::Error::PidsLimit { pids: 100 });
}

#[test]
fn fractional_cpus_are_refused_not_rounded() {
    let mut cfg = base(true);
    cfg.cpus = Some("1.5".into());
    let host_env = BTreeMap::new();
    let mut p = params_owned("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.cpus = Some(Cow::from("1.5".to_owned()));
    let _ = &cfg;
    let err = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p).unwrap_err();
    assert!(matches!(
        err,
        mysbx::krun::Error::KrunLimit { key: "cpus", .. }
    ));
}

#[test]
fn limits_size_the_vm() {
    // memory/cpus override the defaults through the pin-shaped
    // params (lib.rs applies the env pins before the builder).
    let cfg = base(true);
    let host_env = BTreeMap::new();
    let mut p = params_owned("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.cpus = Some(Cow::from("4".to_owned()));
    p.memory = Some(Cow::from("8g".to_owned()));
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &host_env, &p).unwrap();
    assert_eq!(argv[argv.len() - 1], "/synth/shell");
    assert!(argv.windows(2).any(|w| w[0] == "--cpus" && w[1] == "4"));
    assert!(argv.windows(2).any(|w| w[0] == "--ram" && w[1] == "8192"));
    // The default sizes appear without any limit.
    let argv = run(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--cpus" && w[1] == DEFAULT_CPUS.to_string()));
    assert!(argv
        .windows(2)
        .any(|w| w[0] == "--ram" && w[1] == DEFAULT_RAM_MIB.to_string()));
}

#[test]
fn env_order_is_forwarded_then_config_then_infrastructure() {
    let mut cfg = base(true);
    cfg.env.insert("EDITOR".into(), "vi".into());
    let mut host_env = BTreeMap::new();
    host_env.insert("TERM".into(), "xterm-256color".into());
    let argv = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap();
    // The --env sequence (bwrap.rs section 6's precedence): TERM
    // (forwarded host var), EDITOR (config layer — wins over the
    // host by being set later), HOME + the XDG block + PATH (the
    // infrastructure block, LAST so no layer can repoint them).
    let envs: Vec<&str> = argv
        .windows(2)
        .filter(|w| w[0] == "--env")
        .map(|w| w[1].as_str())
        .collect();
    let term = envs.iter().position(|e| e.starts_with("TERM="));
    let editor = envs.iter().position(|e| e.starts_with("EDITOR="));
    let home = envs.iter().position(|e| e.starts_with("HOME="));
    let xdg = envs.iter().position(|e| e.starts_with("XDG_CONFIG_HOME="));
    let path = envs.iter().position(|e| e.starts_with("PATH="));
    let (Some(term), Some(editor), Some(home), Some(xdg), Some(path)) =
        (term, editor, home, xdg, path)
    else {
        panic!("missing env entries: {envs:?}");
    };
    assert!(
        term < editor && editor < home && home < xdg && xdg < path,
        "{envs:?}"
    );
}

#[test]
fn network_none_names_the_flag_shared_is_silent() {
    // bd myconfig-dak.6: `none` is the only mode the argv names —
    // shared is the launcher's default (the implicit vsock's TSI).
    let denied = run(
        &base(false),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    let i = denied
        .iter()
        .position(|a| a == "--network")
        .expect("the denied run names --network none");
    assert_eq!(denied[i + 1], "none");

    let shared = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    assert!(!shared.iter().any(|a| a == "--network"));
}

#[test]
fn the_store_share_is_first_and_ro_the_workspace_rw() {
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    // Section 3 order: the staged devices (one per access mode),
    // the store share first (a ro slot like every other), workspace
    // rw second. The sandbox paths are the destinations the payload
    // contract promises; the guest mount root never appears in the
    // argv (the init derives it from the device tag).
    assert_eq!(argv[8], "--ro-device");
    assert_eq!(argv[9], "stage-ro=/mysbx-krun-stage/ro");
    assert_eq!(argv[10], "--rw-device");
    assert_eq!(argv[11], "stage-rw=/mysbx-krun-stage/rw");
    // The manifest pointer (the cmdline-budget finding): the
    // launcher assembles env/shares/chdir into this file instead of
    // the kernel cmdline.
    assert_eq!(argv[12], "--manifest");
    assert_eq!(argv[13], "/mysbx-krun-stage/ro/manifest");
    assert_eq!(argv[14], "--ro-share");
    assert_eq!(argv[15], "stage-ro:store@/nix/store ro");
    assert_eq!(argv[16], "--rw-share");
    assert_eq!(argv[17], "stage-rw:workspace@/home/synth/repo rw");
    assert!(!argv.iter().any(|a| a.contains(GUEST_SHARE_ROOT)));
}

fn params_owned<'a>(
    rootfs: &'a str,
    shell: &'a str,
    mux_entry: Option<&'a str>,
    workspace: Workspace<'a>,
) -> Params<'a> {
    Params {
        rootfs,
        shell,
        tools_path: "/synth/bin",
        ca_bundle: None,
        mux_entry,
        agent: None,
        workspace,
        memory: None,
        cpus: None,
        git_trust: None,
        scratch: None,
        store_disk: None,
        verbose: false,
        detachable: false,
        egress: None,
        npmrc: None,
        node_major: None,
    }
}

use std::path::Path;

#[test]
fn a_root_level_mount_dest_is_refused() {
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/data"), Mode::Rw));
    let host_env = BTreeMap::new();
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(matches!(err, mysbx::krun::Error::RootLevelDest { dest } if dest == "/data"));
}

#[test]
fn a_nix_root_dest_is_refused() {
    // /nix's only surface is the store share's slot: the generic
    // placement would mount a tmpfs over /nix and hide the baked
    // /nix/store link, killing every store-backed payload. A dest
    // below /nix/store itself stays fine (the store share IS it).
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/nix/var"), Mode::Ro));
    std::env::set_var("MYSBX_RESOLV_SOURCE", "tests/assets/krun/resolv.conf");
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &BTreeMap::new(),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(matches!(err, mysbx::krun::Error::NixShareRoot { dest } if dest == "/nix/var"));
}

#[test]
fn a_baked_link_path_dest_is_refused() {
    // /nix/store: the store share's contract path — a configured
    // mount cannot replace it (a mount UNDER it is fine).
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/nix/store"), Mode::Rw));
    let host_env = BTreeMap::new();
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(matches!(err, mysbx::krun::Error::ProtectedDest { dest: d } if d == "/nix/store"));
    // /mysbx-home is a single-component path: the root-level
    // refusal fires first (its link would sit on the ro root
    // anyway, and the init's case analysis never reaches a
    // protected-path check for it).
    cfg.mounts.clear();
    cfg.mounts
        .push(make_mount("/synth/data", Some("/mysbx-home"), Mode::Rw));
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &host_env,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(matches!(err, mysbx::krun::Error::RootLevelDest { dest: d } if d == "/mysbx-home"));
}

#[test]
fn git_trust_registers_two_overlay_files_and_the_env_pin() {
    // bd myconfig-dak.8: the trust rides the ROOT DEVICE as
    // IN-MEMORY overlay files — the renderer emits the
    // --krun-overlay flags (b64 contents), the env pin stays, and
    // NO stage slot exists for either file.
    let cfg = base(true);
    let trust = mysbx::krun::GitTrust {
        global_text: "safe.directory = /tmp/mysbx-shares/stage-rw/workspace\n".to_owned(),
        system_text: "safe.directory = /tmp/mysbx-shares/stage-rw/workspace\n".to_owned(),
    };
    let mut p = params("/synth/rootfs", "/synth/shell", None, Workspace::Live);
    p.git_trust = Some(&trust);
    let argv = krun_argv(&cfg, &synth_repo(), &Payload::Shell, &BTreeMap::new(), &p).unwrap();
    let text = argv.join("\n");
    // The overlay flags name the root device and the device-relative
    // destinations; the contents are the b64 of the texts (the
    // expected triples come from the SAME pub helper the builder
    // uses — pinning the RENDERING, not the encoder).
    for (path, mode, data) in mysbx::krun::trust_overlays(&trust) {
        assert!(
            text.contains(&format!("--krun-overlay\ntrustfs@{path}:{mode:o}:{data}")),
            "the overlay flag of {path}: {text}"
        );
    }
    // GIT_CONFIG_GLOBAL still the env block's LAST entry, after PATH:
    assert!(text.contains("--env\nGIT_CONFIG_GLOBAL=/etc/mysbx/gitconfig"));
    let env_block = text
        .split("--env\n")
        .skip(1)
        .map(|s| s.lines().next().unwrap_or(""))
        .collect::<Vec<_>>();
    assert_eq!(
        env_block[env_block.len() - 1],
        "GIT_CONFIG_GLOBAL=/etc/mysbx/gitconfig"
    );
    // The trust files' GUEST VIEW: two SHARES of the trustfs virtual
    // device (the init mounts + links them at the podman contract's
    // paths):
    assert!(
        text.contains("--ro-share\ntrustfs:gittrust-global@/etc/mysbx/gitconfig ro"),
        "the global config's share record: {text}"
    );
    assert!(
        text.contains("--ro-share\ntrustfs:gittrust-system@/etc/gitconfig ro"),
        "the system config's share record: {text}"
    );
    // But NO stage-slot bind exists (the content is in-memory, no
    // host files to stage):
    let binds = mysbx::krun::stage_binds(&cfg, &synth_repo(), &p).expect("the stage binds build");
    assert!(
        !binds
            .iter()
            .any(|(_, _, slot)| slot.starts_with("gittrust")),
        "the trust files carry no stage bind: {binds:?}"
    );
}

#[test]
fn tmp_is_a_placeable_share_root() {
    // The guest's /tmp is its OWN tmpfs (the base table's row), so a share
    // below it needs no baked mountpoint — the init places it on a surface
    // that already exists. This is what makes /tmp a usable fixture root
    // for the krun tests (and for a user whose repo lives there), so it is
    // pinned rather than left to the refusal below.
    for path in ["/tmp/repo", "/tmp/mysbx-cli-krun-1-repo"] {
        assert_eq!(
            mysbx::krun::placeable_share_root(path),
            Some("/tmp"),
            "{path}"
        );
    }
    // The sandbox home is the other tmpfs surface, the baked roots follow,
    // and everything else is refused — including /nix (its own refusal)
    // and the build sandbox's /build.
    assert_eq!(
        mysbx::krun::placeable_share_root("/mysbx-home/.cache"),
        Some("/mysbx-home")
    );
    assert_eq!(mysbx::krun::placeable_share_root("/srv/data"), Some("/srv"));
    for path in ["/nix/store/x", "/build/repo", "/var/lib/data", "/"] {
        assert_eq!(mysbx::krun::placeable_share_root(path), None, "{path}");
    }
    // The placeable list covers the tmpfs roots and the rootfs's baked
    // mountpoints, nothing else: a root the rootfs bakes but this list
    // forgot would be refused at run time with no test catching it.
    for baked in ["/etc", "/home", "/srv", "/mnt", "/media", "/opt", "/data"] {
        assert_eq!(
            mysbx::krun::placeable_share_root(&format!("{baked}/x")),
            Some(baked),
            "{baked}"
        );
    }
    assert_eq!(
        mysbx::krun::SHARE_ROOTS.len(),
        9,
        "{:?}",
        mysbx::krun::SHARE_ROOTS
    );
    // ...and the refusal agrees with the predicate for the same paths.
    for path in ["/build/repo", "/var/lib/data"] {
        let mut cfg = base(true);
        cfg.mounts
            .push(make_mount("/synth/data", Some(path), Mode::Ro));
        let err = krun_argv(
            &cfg,
            &synth_repo(),
            &Payload::Shell,
            &BTreeMap::new(),
            &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
        )
        .unwrap_err();
        assert!(
            matches!(err, mysbx::krun::Error::UnknownShareRoot { .. }),
            "{path}: {err}"
        );
    }
}

#[test]
fn a_mount_over_the_guest_mux_socket_dir_is_refused_by_the_specific_hazard() {
    // docs/design/config.md D17: the multiplexer socket lives on the
    // guest's own /dev/shm tmpfs, and a share at, below or above it hands
    // the payload a dead socket. That is the DIAGNOSIS the operator needs —
    // not "move it below a baked root", which the generic first-component
    // rule would say for /dev/**. Both spellings of the hazard (at the
    // socket dir, and an ancestor of it) are pinned, for a run WITH and
    // WITHOUT a multiplexer: the share is wrong in both cases, and the
    // message must not depend on which backend spelling built the argv.
    for dest in [
        "/dev/shm/mysbx-tmux",
        "/dev/shm/mysbx-tmux/x",
        "/dev/shm",
        "/dev",
    ] {
        for mux in [Multiplexer::None, Multiplexer::Tmux] {
            let mut cfg = base(true);
            cfg.multiplexer = mux;
            cfg.mounts
                .push(make_mount("/synth/data", Some(dest), Mode::Ro));
            // The entry is a PARAM (the caller pins it), not an env read:
            // a session-starting multiplexer without one would be refused
            // for the missing pin before the share is even looked at.
            let entry = (mux != Multiplexer::None).then_some("/nix/store/aaaa-entry");
            let err = krun_argv(
                &cfg,
                &synth_repo(),
                &Payload::Shell,
                &BTreeMap::new(),
                &params("/synth/rootfs", "/synth/shell", entry, Workspace::Live),
            )
            .unwrap_err();
            assert!(
                matches!(&err, mysbx::krun::Error::KrunMuxSocketDest { dest: d } if d == dest),
                "{dest} with {mux:?}: {err}"
            );
        }
    }
}

#[test]
fn a_dest_below_an_unbaked_share_root_is_refused() {
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/var/lib/data"), Mode::Ro));
    let err = krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &BTreeMap::new(),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .unwrap_err();
    assert!(
        matches!(err, mysbx::krun::Error::UnknownShareRoot { dest, root } if dest == "/var/lib/data" && root == "/var")
    );
    // A dest below a BAKED root passes the guard:
    let mut cfg = base(true);
    cfg.mounts
        .push(make_mount("/synth/data", Some("/srv/data"), Mode::Ro));
    assert!(krun_argv(
        &cfg,
        &synth_repo(),
        &Payload::Shell,
        &BTreeMap::new(),
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    )
    .is_ok());
}

#[test]
fn the_chdir_record_carries_the_repo_root_verbatim() {
    // bd myconfig-mr4: the manifest's chdir record is what the guest
    // init cd's into AND (since the fix) what it exports as PWD, so
    // the record must carry the repo root's OWN spelling. The builder
    // is pure — it never rewrites the root — so a logical (symlinked)
    // repo.root spelling reaches the guest unchanged, and the guest's
    // payload then starts with the sandbox path in $PWD instead of the
    // virtiofs backing path.
    let argv = run(
        &base(true),
        &synth_repo(),
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    let chdir = argv
        .windows(2)
        .find(|w| w[0] == "--chdir")
        .map(|w| &w[1])
        .expect("the --chdir flag");
    assert_eq!(chdir, "/home/synth/repo");
    // A differently spelled root flows through the same way — the
    // regression guard of the parity fix: the builder must not
    // canonicalize the root into the backing spelling.
    let mut repo = synth_repo();
    repo.root = PathBuf::from("/home/synth/repo-linked");
    let argv = run(
        &base(true),
        &repo,
        &Payload::Shell,
        &params("/synth/rootfs", "/synth/shell", None, Workspace::Live),
    );
    let chdir = argv
        .windows(2)
        .find(|w| w[0] == "--chdir")
        .map(|w| &w[1])
        .expect("the --chdir flag");
    assert_eq!(chdir, "/home/synth/repo-linked");
}
