// Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Parse the example configurations in `tests/assets/`.
//!
//! The assets double as documentation: `valid/` files are configurations a
//! user could write, `invalid/` files are the mistakes the strict parser
//! must reject (docs/design/config.md).

use mysbx::config::{Config, Display, Error, Mode, Multiplexer};
use std::path::{Path, PathBuf};

fn asset(rel: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/assets")
        .join(rel)
}

fn load_ok(rel: &str) -> Config {
    let path = asset(rel);
    Config::load(&path).unwrap_or_else(|e| panic!("{rel} should parse, but: {e}"))
}

fn load_err(rel: &str) -> Error {
    let path = asset(rel);
    match Config::load(&path) {
        Ok(_) => panic!("{rel} should have been rejected"),
        Err(e) => e,
    }
}

/// Every asset must be covered by a test, so a newly added file cannot sit
/// there unparsed and unnoticed.
#[test]
fn every_asset_is_exercised() {
    let mut found: Vec<String> = Vec::new();
    for dir in ["valid", "invalid"] {
        let mut entries: Vec<_> = std::fs::read_dir(asset(dir))
            .expect("assets dir exists")
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        entries.sort();
        for name in entries {
            found.push(format!("{dir}/{name}"));
        }
    }
    let expected = vec![
        "valid/empty.toml",
        "valid/full.toml",
        "valid/minimal.toml",
        "valid/parent.toml",
        "valid/profile.toml",
        "valid/relative-and-home-paths.toml",
        "valid/schema-network-proxy-only-with-allowlist.toml",
        "valid/syntax-zoo.toml",
        "valid/user-config.toml",
        "valid/network-string.toml",
        "invalid/schema-bad-mode.toml",
        "invalid/schema-empty-domain.toml",
        "invalid/schema-env-eq-key.toml",
        "invalid/schema-env-flag-key.toml",
        "invalid/schema-nix-bad-key.toml",
        "invalid/schema-nix-env-nix-config.toml",
        "invalid/schema-nix-comment-value.toml",
        "invalid/schema-missing-mount-path.toml",
        "invalid/schema-port-out-of-range.toml",
        "invalid/schema-relative-dest.toml",
        "invalid/schema-repo-table.toml",
        "invalid/schema-state-dirs-climbing.toml",
        "invalid/schema-tilde-user-path.toml",
        "invalid/schema-unknown-key.toml",
        "invalid/schema-multiplexer-unknown-value.toml",
        "invalid/schema-multiplexer-wrong-type.toml",
        "invalid/schema-display-unknown-value.toml",
        "invalid/schema-display-wrong-type.toml",
        "invalid/schema-store-unknown-value.toml",
        "invalid/schema-store-wrong-type.toml",
        "invalid/schema-workmux-key-removed.toml",
        "invalid/schema-wrong-type.toml",
        "invalid/schema-network-value.toml",
        "invalid/schema-parent-empty.toml",
        "invalid/schema-parent-wrong-type.toml",
        "invalid/schema-profile-bad-name.toml",
        "invalid/schema-profile-empty.toml",
        "invalid/schema-profile-once.toml",
        "invalid/schema-profile-wrong-type.toml",
        "invalid/schema-must-use-session-wrong-type.toml",
        "invalid/schema-masked-absolute.toml",
        "invalid/syntax-duplicate-key.toml",
        "invalid/syntax-missing-value.toml",
        "invalid/syntax-unterminated-string.toml",
    ];
    let mut expected: Vec<String> = expected.into_iter().map(String::from).collect();
    expected.sort();
    found.sort();
    assert_eq!(found, expected, "tests/assets changed: update this test");
}

#[test]
fn empty_config() {
    let c = load_ok("valid/empty.toml");
    assert_eq!(c, Config::default());
}

#[test]
fn minimal_config_is_what_init_writes() {
    // docs/design/config.md D13: the repo is implicit, so the sidecar
    // config `mysbx init` writes grants nothing — comments, plus the
    // `multiplexer` key that records the user layer's own value (D17).
    let c = load_ok("valid/minimal.toml");
    assert_eq!(
        c,
        Config {
            multiplexer: Some(Multiplexer::None),
            ..Config::default()
        }
    );
    // No `network` key: the layer decided nothing (tri-state); the
    // shared default is applied after the merge, not here.
    assert_eq!(c.network, None);
    assert!(c.mounts.is_empty());
    assert!(c.env.is_empty());
    // Every other key is present but commented: the file documents the
    // whole schema while deciding nothing (config.md D11/D12).
    let text = std::fs::read_to_string(asset("valid/minimal.toml")).unwrap();
    for key in Config::KEYS {
        let shown = text.contains(&format!("# {key} ="))
            || text.contains(&format!("\n{key} ="))
            || text.contains(&format!("[[{key}]]"))
            || text.contains(&format!("[{key}]"));
        assert!(shown, "minimal.toml does not show `{key}`");
    }
}

#[test]
fn network_accepts_the_string_values_and_the_bool_aliases() {
    use mysbx::config::Network;
    // D20 (and bd myconfig-fvi's `public`): `network` is ONE key
    // with four values; `true`/`false` stay
    // PERMANENT aliases of `shared`/`none`, so a bool config keeps its
    // byte-identical output.
    let c = load_ok("valid/network-string.toml");
    assert_eq!(c.network, Some(Network::ProxyOnly));
    assert_eq!(
        Network::parse("proxy-only", "network").unwrap(),
        Network::ProxyOnly
    );
    // The ordering the merge relies on: none < proxy-only < public
    // < shared (bd myconfig-fvi: public is a widening of proxy-only
    // and a narrowing of shared).
    assert!(Network::None < Network::ProxyOnly);
    assert!(Network::ProxyOnly < Network::Public);
    assert!(Network::Public < Network::Shared);
    // The aliases decode to the canonical values.
    for (spelling, want) in [
        ("network = true\n", Some(Network::Shared)),
        ("network = false\n", Some(Network::None)),
        ("network = \"shared\"\n", Some(Network::Shared)),
        ("network = \"none\"\n", Some(Network::None)),
        ("network = \"proxy-only\"\n", Some(Network::ProxyOnly)),
        ("network = \"public\"\n", Some(Network::Public)),
        ("", None),
    ] {
        let c = Config::parse(spelling).unwrap();
        assert_eq!(c.network, want, "input {spelling:?}");
    }
    // The fvi profile's predicates (bd myconfig-fvi): not shared (no
    // direct route — the broker's socket is the one channel), not a
    // denial, brokered like proxy-only.
    assert!(!Network::Public.is_shared());
    assert!(!Network::Public.is_none());
    assert!(Network::Public.is_public());
    assert!(Network::Public.is_brokered());
    assert!(Network::ProxyOnly.is_brokered());
    assert!(!Network::Shared.is_brokered());
    assert!(!Network::None.is_brokered());
    assert_eq!(Network::Public.name(), "public");
}

#[test]
fn full_config() {
    let c = load_ok("valid/full.toml");
    // parent (D29): the every-key asset inherits from a sibling —
    // parsed as a raw path string here; the chain is folded by the
    // loader, not by `Config::load`.
    assert_eq!(c.parent.as_deref(), Some("parent.toml"));
    assert_eq!(c.backend.as_deref(), Some("bwrap"));
    // profile (D30): this configuration requires the assistant
    // launcher — parsed as a plain string, the grammar was checked at
    // parse time.
    assert_eq!(c.profile.as_deref(), Some("assistant"));
    assert_eq!(c.network, Some(mysbx::config::Network::Shared));
    // nested-virt (D27): tri-state like `network` — this layer denies.
    assert_eq!(c.nested_virt, Some(false));
    // multiplexer (D17): tri-state like `network`; the interactive
    // payload of this layer is a workmux session.
    assert_eq!(c.multiplexer, Some(Multiplexer::Workmux));
    // display (D18): tri-state like `backend`; this layer asks for the
    // waypipe channel.
    assert_eq!(c.display, Some(Display::Waypipe));
    // must-use-session (D35): this layer demands clone mode.
    assert_eq!(c.must_use_session, Some(true));
    // masked/protected (D37): workspace-relative entries, stored
    // verbatim — the argv builders materialize the binds at launch.
    assert_eq!(c.masked, vec![".env", ".cargo/credentials.toml"]);
    assert_eq!(c.protected, vec![".git/config", ".git/hooks", ".mcp.json"]);

    assert_eq!(c.mounts.len(), 2);
    assert_eq!(c.mounts[0].path, "/home/user/.config/pi");
    assert_eq!(c.mounts[0].dest, None);
    assert_eq!(c.mounts[0].mode, Mode::Ro);
    // deny-paths (D37): the per-row subtree veto, stored in the D8
    // spellings for the merge to canonicalize against the row.
    assert_eq!(
        c.mounts[0].deny_paths,
        vec!["/home/user/.config/pi/credentials"]
    );
    assert_eq!(c.mounts[1].path, "/home/user/.cache/mysbx/project");
    assert_eq!(c.mounts[1].dest.as_deref(), Some("/home/user/.cache"));
    assert_eq!(c.mounts[1].mode, Mode::Rw);

    assert_eq!(c.env.len(), 2);
    assert_eq!(c.env["TERM"], "xterm-256color");
    assert_eq!(c.env["LANG"], "C.UTF-8");

    // [nix] (bd myconfig-j23): setting name → value, stored verbatim
    // for the backends to render as NIX_CONFIG.
    assert_eq!(c.nix.len(), 2);
    assert_eq!(c.nix["experimental-features"], "nix-command flakes");
    assert_eq!(c.nix["sandbox"], "false");

    // state-dirs (D15): home-relative entries, stored verbatim — the
    // host backing store is synthesized from the sidecar at run time.
    assert_eq!(
        c.state_dirs,
        vec![".local/share/opencode", ".local/state/opencode"]
    );

    // The network allowlist (bd myconfig-mo3.1/myconfig-6di.2):
    // backend-agnostic policy keys, stored verbatim for the merge to
    // concatenate and deduplicate.
    assert_eq!(c.allow_domains, vec!["api.openai.com", "github.com"]);
    assert_eq!(c.connect_ports, vec![443, 22]);
    assert_eq!(c.listen_ports, vec![8080]);

    // git-dirs (D13) and forward-env (D6): stored verbatim, resolved by
    // the merge.
    assert_eq!(c.git_dirs, vec!["/home/user/src"]);
    assert_eq!(c.forward_env, vec!["OPENAI_API_KEY"]);

    // Resource limits (D23): `cpus` is kept in the string form podman's
    // `--cpus` takes, so an integer and a float spelling stay distinct.
    assert_eq!(c.memory.as_deref(), Some("8g"));
    assert_eq!(c.cpus.as_deref(), Some("4"));
    assert_eq!(c.pids_limit, Some(512));

    // `full.toml` claims to use every schema key: hold it to that.
    let text = std::fs::read_to_string(asset("valid/full.toml")).unwrap();
    for key in Config::KEYS {
        assert!(text.contains(key), "full.toml does not use `{key}`");
    }
}

#[test]
fn profile_names_its_launcher() {
    // config.md D30 (bd myconfig-011r): a valid asset naming a
    // profile — the run requires the mysbx-assistant launcher.
    let c = load_ok("valid/profile.toml");
    assert_eq!(c.profile.as_deref(), Some("assistant"));
    assert_eq!(
        c,
        Config {
            profile: Some("assistant".into()),
            ..Config::default()
        }
    );
}

#[test]
fn profile_refusals_name_the_key() {
    // The invalid assets: every refusal is a Schema error naming
    // `profile` — the operator must know WHICH key of their file is
    // the problem (config.md D11).
    for rel in [
        "invalid/schema-profile-empty.toml",
        "invalid/schema-profile-bad-name.toml",
        "invalid/schema-profile-once.toml",
        "invalid/schema-profile-wrong-type.toml",
    ] {
        let e = load_err(rel);
        let msg = e.to_string();
        assert!(matches!(e, Error::Schema(_)), "{rel}: {msg}");
        assert!(msg.contains("profile"), "{rel}: {msg}");
    }
}

#[test]
fn must_use_session_refusals_name_the_key() {
    // D35's wrong shape: the boolean key given a string — a Schema
    // error naming `must-use-session`, like every other schema edge
    // (config.md D11).
    let e = load_err("invalid/schema-must-use-session-wrong-type.toml");
    let msg = e.to_string();
    assert!(matches!(e, Error::Schema(_)), "{msg}");
    assert!(msg.contains("must-use-session"), "{msg}");
}

#[test]
fn user_config_declares_no_repo() {
    let c = load_ok("valid/user-config.toml");
    assert_eq!(c.backend.as_deref(), Some("bwrap"));
    // The host-wide layer decides nothing about the repo: it is implicit and
    // per-sidecar (docs/design/config.md D13). No [repo] table exists at all.
    assert_eq!(c.mounts.len(), 2);
    assert!(c.mounts.iter().all(|m| m.mode == Mode::Ro));
    assert_eq!(c.env["EDITOR"], "nvim");
}

#[test]
fn relative_and_home_paths_are_stored_verbatim() {
    // docs/design/config.md D8: a mount path may be `~/…`, relative to
    // its own config file, or absolute. Parsing is string-level —
    // expansion and canonicalization happen in `mysbx::merge`, which is
    // the only place that knows `$HOME` and the file the path came from.
    let c = load_ok("valid/relative-and-home-paths.toml");
    let paths: Vec<&str> = c.mounts.iter().map(|m| m.path.as_str()).collect();
    assert_eq!(
        paths,
        ["~/.config/git", "state", "../outside", "/etc/hosts"]
    );
    assert_eq!(c.mounts[1].mode, Mode::Rw);
}

#[test]
fn syntax_zoo() {
    let c = load_ok("valid/syntax-zoo.toml");
    assert_eq!(c.backend.as_deref(), Some("bwrap"));
    assert_eq!(c.network, Some(mysbx::config::Network::None));
    assert_eq!(
        c.env["HASHED"], "home/user/src/pro#ject",
        "`#` inside a string must not start a comment"
    );
    assert_eq!(c.env["WEIRD KEY"], "a\tb");
    assert_eq!(c.env["LITERAL"], r"no \t escape here");
    assert_eq!(c.env["UNICODE"], "ä");
    assert_eq!(c.env["QUOTED"], "he said \"hi\"");
    assert_eq!(c.mounts.len(), 2);
    assert_eq!(c.mounts[1].dest.as_deref(), Some("/mnt/b"));
}

#[test]
fn invalid_syntax_is_reported_with_a_location() {
    for rel in [
        "invalid/syntax-unterminated-string.toml",
        "invalid/syntax-missing-value.toml",
        "invalid/syntax-duplicate-key.toml",
    ] {
        let e = load_err(rel);
        let msg = e.to_string();
        assert!(msg.contains("invalid TOML"), "{rel}: {msg}");
        assert!(msg.contains("line "), "{rel}: {msg}");
        assert!(
            msg.contains(rel.rsplit('/').next().unwrap()),
            "{rel}: {msg}"
        );
    }
}

#[test]
fn invalid_schema_is_reported_with_the_offending_key() {
    let cases = [
        ("invalid/schema-unknown-key.toml", "unknown key `readonly`"),
        ("invalid/schema-bad-mode.toml", "invalid mode `readwrite`"),
        (
            "invalid/schema-wrong-type.toml",
            "invalid network `yes`, expected one of `none`, `proxy-only`, `public`, `shared` or a boolean",
        ),
        (
            "invalid/schema-network-value.toml",
            "invalid network `Internet`, expected one of",
        ),
        // The `network = "proxy-only"` + allowlist combination is NO
        // LONGER a schema error (review finding 5, bd myconfig-ew9s):
        // its legality is a property of the MERGED configuration — the
        // pairing is legal on bubblewrap, refused on every other
        // backend — so the refusal is the post-merge runtime gate's
        // (pinned by a test there).
        // (The same-file asset moved to valid/ and has its own test
        // below.)
        ("invalid/schema-relative-dest.toml", "must be absolute"),
        (
            "invalid/schema-tilde-user-path.toml",
            "only the `~/` prefix is supported",
        ),
        ("invalid/schema-state-dirs-climbing.toml", "sandbox home"),
        (
            "invalid/schema-masked-absolute.toml",
            "must be a relative path below the workspace",
        ),
        (
            "invalid/schema-nix-env-nix-config.toml",
            "write `[nix]` settings instead of setting the variable",
        ),
        (
            "invalid/schema-missing-mount-path.toml",
            "missing required key `path`",
        ),
        ("invalid/schema-repo-table.toml", "unknown key `repo`"),
        (
            "invalid/schema-multiplexer-wrong-type.toml",
            "multiplexer: expected a string",
        ),
        (
            "invalid/schema-multiplexer-unknown-value.toml",
            "invalid multiplexer `zellij`",
        ),
        (
            "invalid/schema-display-unknown-value.toml",
            "invalid display `x11`",
        ),
        (
            "invalid/schema-display-wrong-type.toml",
            "display: expected a string",
        ),
        (
            "invalid/schema-store-unknown-value.toml",
            "invalid store `vm`",
        ),
        (
            "invalid/schema-store-wrong-type.toml",
            "store: expected a string",
        ),
        (
            // The migration message of D17: it must name the key that
            // replaced `workmux`, not merely reject an unknown one.
            "invalid/schema-workmux-key-removed.toml",
            "the `workmux` key was replaced by `multiplexer`",
        ),
        (
            "invalid/schema-env-flag-key.toml",
            "is not a usable variable name",
        ),
        (
            "invalid/schema-env-eq-key.toml",
            "is not a usable variable name",
        ),
        (
            "invalid/schema-nix-bad-key.toml",
            "is not a usable nix setting name",
        ),
        (
            "invalid/schema-nix-comment-value.toml",
            "single directive-free line",
        ),
        (
            "invalid/schema-nix-env-nix-config.toml",
            "write `[nix]` settings instead of setting the variable",
        ),
        (
            "invalid/schema-empty-domain.toml",
            "expected a non-empty domain",
        ),
        (
            "invalid/schema-port-out-of-range.toml",
            "expected a port between 1 and 65535",
        ),
        (
            "invalid/schema-parent-empty.toml",
            "parent: must not be empty",
        ),
        (
            "invalid/schema-parent-wrong-type.toml",
            "parent: expected a string",
        ),
    ];
    for (rel, needle) in cases {
        let e = load_err(rel);
        assert!(
            matches!(e, Error::Schema(_)),
            "{rel}: expected a schema error, got {e}"
        );
        assert!(e.to_string().contains(needle), "{rel}: {e}");
    }
}

#[test]
fn missing_file_is_an_io_error() {
    let e = Config::load(&asset("valid/does-not-exist.toml")).unwrap_err();
    assert!(matches!(e, Error::Io(_)), "{e}");
}

#[test]
fn proxy_only_with_allowlist_parses_the_compatibility_is_merge_time() {
    // Review finding 5 on 53a6c680b3: the combination's legality is a
    // property of the MERGED configuration (pairing on bubblewrap,
    // refusal on every other backend), so a file-local schema check
    // ran too early — a user layer with `backend = "bubblewrap"` plus
    // a sidecar with the profile and keys was rejected BEFORE the
    // merge, while the identical effective config with a redundant
    // backend key in the sidecar passed. The file parses; the
    // post-merge gate decides (its refusal and its pairing both have
    // end-to-end tests in the cli suite).
    let cfg = Config::load(&asset(
        "valid/schema-network-proxy-only-with-allowlist.toml",
    ))
    .unwrap();
    assert_eq!(cfg.network, Some(mysbx::config::Network::ProxyOnly));
    assert_eq!(cfg.allow_domains, vec!["api.openai.com"]);
    // With the backend spelled in the same file, the pairing shape
    // also parses — no schema twin remains for the combination.
    let cfg = Config::parse(
        "backend = \"bubblewrap\"\nnetwork = \"proxy-only\"\nallow-domains = [\"api.openai.com\"]\n",
    )
    .unwrap();
    assert_eq!(cfg.backend.as_deref(), Some("bubblewrap"));
}

// ---- git-dirs approval list (review-2 item 1) ------------------------------

#[test]
fn git_dirs_parses_as_a_list_of_host_paths() {
    let cfg = Config::parse("git-dirs = [\"/abs/main/.git\", \"~/src\"]\n").unwrap();
    assert_eq!(cfg.git_dirs, vec!["/abs/main/.git", "~/src"]);
}

#[test]
fn git_dirs_defaults_to_empty() {
    // Nothing approved unless said: an absent list approves nothing
    // (config.md D13).
    let cfg = Config::parse("backend = \"bubblewrap\"\n").unwrap();
    assert!(cfg.git_dirs.is_empty());
}

#[test]
fn git_dirs_rejects_non_strings_and_bad_tildes() {
    assert!(Config::parse("git-dirs = [1]\n").is_err());
    assert!(Config::parse("git-dirs = \"/not/an/array\"\n").is_err());
    assert!(Config::parse("git-dirs = [\"\"]\n").is_err());
    // `~user` is rejected for git-dirs exactly like for mount paths (D8).
    assert!(Config::parse("git-dirs = [\"~root/x\"]\n").is_err());
}

// ---- forward-env allowlist ------------------------------------------------

#[test]
fn forward_env_parses_as_a_list_of_variable_names() {
    let cfg = Config::parse("forward-env = [\"TIER_TOKEN\", \"ANTHROPIC_AUTH_TOKEN\"]\n").unwrap();
    assert_eq!(cfg.forward_env, vec!["TIER_TOKEN", "ANTHROPIC_AUTH_TOKEN"]);
}

#[test]
fn forward_env_defaults_to_empty() {
    // Neither layer declaring means "use the CLI's built-in default
    // list" (FORWARDED_ENV_VARS, lib.rs) — not "forward nothing".
    let cfg = Config::parse("backend = \"bubblewrap\"\n").unwrap();
    assert!(cfg.forward_env.is_empty());
}

#[test]
fn forward_env_rejects_non_strings_and_empty_names() {
    assert!(Config::parse("forward-env = [1]\n").is_err());
    assert!(Config::parse("forward-env = \"TIER_TOKEN\"\n").is_err());
    assert!(Config::parse("forward-env = [\"\"]\n").is_err());
}

// ---- `[[host-services]]` (docs/design/config.md D34, bd
// ---- myconfig-db56) ------------------------------------------------------

#[test]
fn host_services_rows_parse_with_name_and_port() {
    let c = Config::parse(
        r#"
[[host-services]]
name = "my-mcp"
port = 8765

[[host-services]]
name = "Other-Service"
port = 1
"#,
    )
    .unwrap();
    assert_eq!(c.host_services.len(), 2);
    assert_eq!(c.host_services[0].name, "my-mcp");
    assert_eq!(c.host_services[0].port, 8765);
    // The name is lower-cased at parse: the row's selector matches
    // CONNECT authorities case-insensitively.
    assert_eq!(c.host_services[1].name, "other-service");
    assert_eq!(Config::default().host_services, Vec::new());
}

#[test]
fn host_services_reject_wrong_shapes() {
    // Strict schema (D11): missing keys, unknown keys, wrong types and
    // out-of-range ports are errors naming the row, never warnings.
    for (why, text) in [
        ("missing name", "[[host-services]]\nport = 8\n"),
        ("missing port", "[[host-services]]\nname = \"x\"\n"),
        (
            "unknown key",
            "[[host-services]]\nname = \"x\"\nport = 8\naddr = \"1.2.3.4\"\n",
        ),
        (
            "wrong port type",
            "[[host-services]]\nname = \"x\"\nport = \"8\"\n",
        ),
        (
            "port out of range",
            "[[host-services]]\nname = \"x\"\nport = 0\n",
        ),
        (
            "port too high",
            "[[host-services]]\nname = \"x\"\nport = 65536\n",
        ),
        (
            "localhost name",
            "[[host-services]]\nname = \"localhost\"\nport = 8\n",
        ),
        (
            "ip literal name",
            "[[host-services]]\nname = \"127.0.0.1\"\nport = 8\n",
        ),
        (
            "path in name",
            "[[host-services]]\nname = \"a/b\"\nport = 8\n",
        ),
        ("empty name", "[[host-services]]\nname = \"\"\nport = 8\n"),
        (
            "duplicate name in one file",
            "[[host-services]]\nname = \"x\"\nport = 8\n[[host-services]]\nname = \"X\"\nport = 8\n",
        ),
    ] {
        assert!(Config::parse(text).is_err(), "{why} must be refused");
    }
}
