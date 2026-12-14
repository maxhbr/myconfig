// Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

//! Acceptance records for the in-repo `.mysbx/config.toml` gate: the
//! sidecar stores the sha256 of the repo config the operator accepted,
//! so an edited config must be accepted again before a run uses it.

use crate::merge;
use std::path::{Path, PathBuf};

pub const RECORD_FILE: &str = "accepted-repo-config.txt";

/// The one file v1 accepts (sha256sum style: hex, two spaces, path).
pub(crate) const CONFIG_REL_PATH: &str = ".mysbx/config.toml";

/// The one in-repo config file of a repository: `<repo_root>/.mysbx/config.toml`,
/// spelled from [`CONFIG_REL_PATH`] so the acceptance gate and the
/// read-only consumers can never drift onto a second spelling.
pub fn config_path(repo_root: &Path) -> PathBuf {
    repo_root.join(CONFIG_REL_PATH)
}

/// The ONE predicate for "is the in-repo config there": it counts
/// only as a regular FILE at [`config_path`] — a directory named
/// `.mysbx/config.toml` is not a config. The gate, the acceptance
/// state and the verbose report all ask this, so they can never
/// disagree about what "present" means.
pub fn config_exists(repo_root: &Path) -> bool {
    config_path(repo_root).is_file()
}

/// The acceptance record itself: `<sidecar_dir>/accepted-repo-config.txt`.
pub fn record_path(sidecar_dir: &Path) -> PathBuf {
    sidecar_dir.join(RECORD_FILE)
}

/// The acceptance state of the in-repo config as a READ-ONLY consumer
/// (`mysbx status`, the tui picker) sees it: what a run's gate would
/// decide about this exact file, reported without prompting or writing
/// any record.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum RepoConfigState {
    /// No `.mysbx/config.toml` in the repo.
    Absent,
    /// Present and loadable; its digest matches the acceptance record —
    /// a run reads it without asking.
    Accepted,
    /// Present and loadable; its digest differs from the record — a run
    /// would re-ask or refuse (a non-interactive run refuses; `--accept-repo-config`
    /// accepts silently).
    Changed,
    /// Present and loadable; no record at all. A missing OR a malformed
    /// record lands here: [`read_accepted`] fails closed to "not
    /// accepted", never to acceptance.
    NotAccepted,
    /// Present but not loadable — a parse error or the v1 parent-chain
    /// refusal — so a run would refuse it.
    Broken(BrokenRepoConfig),
}

/// A broken in-repo config: the offending file AND a one-line reason
/// that does not repeat it — the report lines print the path
/// themselves, so a reason carrying it would render the path twice.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct BrokenRepoConfig {
    /// The in-repo config file that could not be loaded.
    pub path: PathBuf,
    /// A short one-line reason WITHOUT the file path.
    pub reason: String,
}

/// Compute [`RepoConfigState`] for the in-repo config of `repo_root`
/// (its config file is [`config_path`] of it) from the repo layer the
/// caller ALREADY loaded: one read, one hash, one parse — the state,
/// its digest and the layer a caller folds into its merge all come
/// from the same bytes, so a report can never print a state computed
/// from different bytes than the merge it shows. `sidecar_dir` is
/// where the acceptance record lives.
///
/// Returns the state and the loaded chain — the layer to fold into a
/// merge (`None` only for [`RepoConfigState::Broken`], whose layer a
/// run would exclude).
pub(crate) fn acceptance_state(
    repo_root: &Path,
    sidecar_dir: &Path,
    loaded: Result<merge::ChainLoaded, merge::Error>,
) -> (RepoConfigState, Option<merge::ChainLoaded>) {
    let config_path = config_path(repo_root);
    let chain = match loaded {
        Ok(c) => c,
        // The load check comes FIRST: the state answers what a run
        // would face, and a run faces the load refusal before any
        // gate could accept the bytes.
        Err(e) => {
            return (
                RepoConfigState::Broken(broken_from_load_error(&config_path, &e)),
                None,
            )
        }
    };
    if !config_exists(repo_root) {
        // An absent file's chain is the empty layer with the nominal
        // path — the shape the read-only load produces for it.
        return (RepoConfigState::Absent, Some(chain));
    }
    // One hash — of the exact bytes the load parsed — classified by
    // the ONE decision point every consumer shares.
    let hash = crate::sha256::sha256_hex(chain.top_text.as_bytes());
    let state = match verdict(&hash, read_accepted(sidecar_dir)) {
        RecordVerdict::Accepted { .. } => RepoConfigState::Accepted,
        RecordVerdict::Changed { .. } => RepoConfigState::Changed,
        RecordVerdict::NotAccepted { .. } => RepoConfigState::NotAccepted,
    };
    (state, Some(chain))
}

/// The record-only verdict for the in-repo config: one hash of the
/// file, one read of the record, no load check. The run gate
/// (`gate_repo_config` in lib.rs) takes this; [`acceptance_state`]
/// shares the classification ([`verdict`]) with a digest it already
/// has, so run and `status` can never disagree about the no-record
/// vs changed-record distinction.
pub(crate) fn record_verdict(
    repo_root: &Path,
    sidecar_dir: &Path,
) -> Result<Option<RecordVerdict>, String> {
    if !config_exists(repo_root) {
        return Ok(None);
    }
    let hash = hash_repo_config(&config_path(repo_root))?;
    Ok(Some(verdict(&hash, read_accepted(sidecar_dir))))
}

/// The ONE decision point that classifies a present config's digest
/// against the acceptance record.
fn verdict(digest: &str, accepted: Option<String>) -> RecordVerdict {
    match accepted {
        Some(a) if a == digest => RecordVerdict::Accepted {
            digest: digest.to_owned(),
        },
        Some(a) => RecordVerdict::Changed {
            accepted: a,
            digest: digest.to_owned(),
        },
        None => RecordVerdict::NotAccepted {
            digest: digest.to_owned(),
        },
    }
}

/// The verdict of [`record_verdict`]: what the acceptance record says
/// about the config's current digest. `Changed` carries the old record
/// as well, so a consumer that shows both digests never needs a second
/// read.
#[derive(Debug)]
pub(crate) enum RecordVerdict {
    /// The digest matches the record.
    Accepted { digest: String },
    /// The record exists but differs — carries the recorded and the
    /// current digest.
    Changed { accepted: String, digest: String },
    /// No usable record at all (missing or malformed); carries the
    /// current digest.
    NotAccepted { digest: String },
}

/// Build the broken state from the loader's error. The structured
/// variants carry the offending file as a FIELD, so the reason is
/// rebuilt from the fields without it — never by parsing the Display
/// output. `Error::Load` carries prose only; the repo layer's load owns
/// its `"<file> (repo config): "` shape and, for the single file v1
/// accepts, that file IS `config_path` — so stripping exactly that
/// prefix is exact, not prose-guessing.
fn broken_from_load_error(config_path: &Path, e: &crate::merge::Error) -> BrokenRepoConfig {
    // A chain ancestor (v1 refuses chains, but their load errors can
    // fire first) names its own file in the reason; the accepted file
    // itself never appears.
    let writer = |file: &Path| {
        if file == config_path {
            String::new()
        } else {
            format!("{}: ", file.display())
        }
    };
    let reason = match e {
        crate::merge::Error::Canonicalize {
            file,
            key,
            raw,
            source,
            ..
        } => format!(
            "{}`{key}`: `{raw}` cannot be canonicalized: {source}",
            writer(file)
        ),
        crate::merge::Error::DenyPathOutsideMount {
            file,
            raw,
            mount,
            resolved,
            ..
        } => format!(
            "{}deny-paths `{raw}` resolves to {}, outside the mount source {}",
            writer(file),
            resolved.display(),
            mount.display()
        ),
        crate::merge::Error::Load(m) => m
            .strip_prefix(&format!("{} (repo config): ", config_path.display()))
            .unwrap_or(m)
            .to_owned(),
        other => other.to_string(),
    };
    BrokenRepoConfig {
        path: config_path.to_path_buf(),
        reason: short_reason(&reason),
    }
}

/// A one-line, length-capped shortening of a load error, for report
/// lines that must stay readable: the full text names the file and the
/// whole reason; the line only needs enough to say WHICH file broke and
/// roughly WHY.
fn short_reason(e: &str) -> String {
    const MAX: usize = 120;
    let first = e.lines().next().unwrap_or_default();
    if first.chars().count() <= MAX {
        first.to_owned()
    } else {
        let cut: String = first.chars().take(MAX).collect();
        format!("{cut}…")
    }
}

/// sha256 of the RAW bytes at `path` — not of the parsed config, so
/// any edit (even a comment) changes the digest.
pub fn hash_repo_config(path: &Path) -> Result<String, String> {
    let bytes = std::fs::read(path).map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    Ok(crate::sha256::sha256_hex(&bytes))
}

/// The accepted digest for `.mysbx/config.toml`, or `None` when the
/// record is missing, malformed or unreadable — unreadable is treated
/// as "not accepted" on purpose: the gate fails closed to a re-ask.
pub fn read_accepted(sidecar_dir: &Path) -> Option<String> {
    let text = std::fs::read_to_string(record_path(sidecar_dir)).ok()?;
    let mut accepted = None;
    for line in text.lines() {
        // `str::lines` already strips the `\r` of a CRLF record.
        if line.trim().is_empty() {
            continue;
        }
        let (hex, rel_path) = line.split_once("  ")?;
        if !is_hex64(hex) || rel_path.is_empty() {
            return None;
        }
        if rel_path == CONFIG_REL_PATH {
            accepted = Some(hex.to_owned());
        }
    }
    accepted
}

/// Rewrite the record with [`CONFIG_REL_PATH`] accepted at digest `hex`.
pub fn write_accepted(sidecar_dir: &Path, hex: &str) -> Result<(), String> {
    if !is_hex64(hex) {
        return Err(format!("not a sha256 hex digest: {hex}"));
    }
    std::fs::create_dir_all(sidecar_dir)
        .map_err(|e| format!("cannot create {}: {e}", sidecar_dir.display()))?;
    let record = record_path(sidecar_dir);
    std::fs::write(&record, format!("{hex}  {CONFIG_REL_PATH}\n"))
        .map_err(|e| format!("cannot write {}: {e}", record.display()))
}

fn is_hex64(s: &str) -> bool {
    s.len() == 64 && s.bytes().all(|b| b.is_ascii_hexdigit())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scratch(name: &str) -> std::path::PathBuf {
        let dir =
            std::env::temp_dir().join(format!("mysbx-repoconfig-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        dir
    }

    #[test]
    fn hash_is_stable_and_matches_the_known_vector() {
        let repo = scratch("hash");
        std::fs::create_dir_all(&repo).unwrap();
        let cfg = repo.join("config.toml");
        std::fs::write(&cfg, b"abc").unwrap();

        let first = hash_repo_config(&cfg).unwrap();
        assert_eq!(
            first,
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        assert_eq!(first, hash_repo_config(&cfg).unwrap());

        // Any byte edit changes the digest — even one outside the TOML.
        std::fs::write(&cfg, b"abc\n").unwrap();
        assert_ne!(first, hash_repo_config(&cfg).unwrap());

        let _ = std::fs::remove_dir_all(&repo);
    }

    #[test]
    fn missing_record_is_none() {
        let sidecar = scratch("missing");
        assert_eq!(read_accepted(&sidecar), None);
    }

    #[test]
    fn round_trip() {
        let sidecar = scratch("roundtrip");
        let hex = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
        write_accepted(&sidecar, hex).unwrap();
        assert_eq!(read_accepted(&sidecar).as_deref(), Some(hex));

        let on_disk = std::fs::read_to_string(sidecar.join(RECORD_FILE)).unwrap();
        assert_eq!(on_disk, format!("{hex}  {CONFIG_REL_PATH}\n"));

        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn malformed_record_is_none() {
        for contents in [
            "not a record\n",
            "e3b0c442  .mysbx/config.toml\n", // one space, not two
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b85g  x\n", // non-hex
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b85  x\n", // 63 hex
        ] {
            let sidecar = scratch("malformed");
            std::fs::create_dir_all(&sidecar).unwrap();
            std::fs::write(sidecar.join(RECORD_FILE), contents).unwrap();
            assert_eq!(read_accepted(&sidecar), None, "record: {contents:?}");
            let _ = std::fs::remove_dir_all(&sidecar);
        }
    }

    #[test]
    fn a_record_of_only_blank_lines_is_none() {
        let sidecar = scratch("blank");
        std::fs::create_dir_all(&sidecar).unwrap();
        std::fs::write(sidecar.join(RECORD_FILE), "\n\n").unwrap();
        assert_eq!(read_accepted(&sidecar), None);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn a_crlf_record_still_matches() {
        let sidecar = scratch("crlf");
        std::fs::create_dir_all(&sidecar).unwrap();
        let hex = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
        std::fs::write(
            sidecar.join(RECORD_FILE),
            format!("{hex}  {CONFIG_REL_PATH}\r\n"),
        )
        .unwrap();
        assert_eq!(read_accepted(&sidecar).as_deref(), Some(hex));
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn config_path_is_the_rel_path_under_the_root() {
        // The single spelling every consumer must use: the same file
        // the gate writes its record against.
        assert_eq!(
            config_path(Path::new("/repo")),
            Path::new("/repo/.mysbx/config.toml")
        );
    }

    // ---- acceptance_state: the read-only consumers' view ------------

    /// A scratch repo root with `<root>/.mysbx/config.toml` holding
    /// `body`, plus an empty sidecar dir. Returns `(root, sidecar)`.
    fn scratch_repo_with_config(
        name: &str,
        body: &str,
    ) -> (std::path::PathBuf, std::path::PathBuf) {
        let root = scratch(name);
        std::fs::create_dir_all(root.join(".mysbx")).unwrap();
        std::fs::write(root.join(CONFIG_REL_PATH), body).unwrap();
        let sidecar = scratch(&format!("{name}-sidecar"));
        std::fs::create_dir_all(&sidecar).unwrap();
        (root, sidecar)
    }

    fn state_of(root: &Path, sidecar: &Path) -> RepoConfigState {
        let loaded = crate::merge::load_repo_layer(&config_path(root), root, Some(root));
        acceptance_state(root, sidecar, loaded).0
    }

    #[test]
    fn state_absent_without_a_repo_config() {
        let root = scratch("state-absent");
        std::fs::create_dir_all(&root).unwrap();
        let sidecar = scratch("state-absent-sidecar");
        std::fs::create_dir_all(&sidecar).unwrap();
        assert_eq!(state_of(&root, &sidecar), RepoConfigState::Absent);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_not_accepted_without_a_record() {
        let (root, sidecar) =
            scratch_repo_with_config("state-not-accepted", "backend = \"nono\"\n");
        assert_eq!(state_of(&root, &sidecar), RepoConfigState::NotAccepted);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_not_accepted_is_fail_closed_on_a_malformed_record() {
        // A malformed record reads as NO record (read_accepted returns
        // None) — the state must fail closed to a re-ask, never to
        // acceptance.
        let (root, sidecar) = scratch_repo_with_config("state-malformed", "backend = \"nono\"\n");
        std::fs::write(sidecar.join(RECORD_FILE), "not a record\n").unwrap();
        assert_eq!(state_of(&root, &sidecar), RepoConfigState::NotAccepted);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_accepted_when_the_digest_matches() {
        let (root, sidecar) = scratch_repo_with_config("state-accepted", "backend = \"nono\"\n");
        let hash = hash_repo_config(&config_path(&root)).unwrap();
        write_accepted(&sidecar, &hash).unwrap();
        assert_eq!(state_of(&root, &sidecar), RepoConfigState::Accepted);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_changed_when_an_accepted_file_is_edited() {
        let (root, sidecar) = scratch_repo_with_config("state-changed", "backend = \"nono\"\n");
        let hash = hash_repo_config(&config_path(&root)).unwrap();
        write_accepted(&sidecar, &hash).unwrap();
        // Any byte edit — even a comment — changes the digest: a run
        // would re-ask or refuse.
        std::fs::write(config_path(&root), "backend = \"nono\"\n# edited\n").unwrap();
        assert_eq!(state_of(&root, &sidecar), RepoConfigState::Changed);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_broken_on_an_unparseable_config() {
        let (root, sidecar) = scratch_repo_with_config("state-broken", "unknown_key = 1\n");
        let broken = match state_of(&root, &sidecar) {
            RepoConfigState::Broken(b) => b,
            other => panic!("expected Broken, got {other:?}"),
        };
        // The report line prints the path itself: the reason must not
        // repeat it — this is the `(repo config)`-prefixed `Error::Load`
        // shape (a parse refusal).
        assert_reason_without_path(&broken, &root);
        assert!(!broken.reason.is_empty(), "the reason must say something");
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_broken_on_a_dangling_mount_and_git_dirs_without_the_path() {
        // The `Error::Canonicalize` shape: its Display leads with the
        // file but NOT with the `(repo config)` prefix, so the reason
        // must be rebuilt from the error's fields — the report line
        // prints the path and must not get it twice.
        let (root, sidecar) = scratch_repo_with_config(
            "state-broken-canon",
            "[[mounts]]\npath = \"no-such-dir-xyz\"\ndest = \"/mnt/x\"\n",
        );
        let broken = match state_of(&root, &sidecar) {
            RepoConfigState::Broken(b) => b,
            other => panic!("expected Broken, got {other:?}"),
        };
        assert_reason_without_path(&broken, &root);
        assert!(broken.reason.contains("mounts"), "{}", broken.reason);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);

        let (root, sidecar) =
            scratch_repo_with_config("state-broken-gitdirs", "git-dirs = [\"no-such-dir-xyz\"]\n");
        let broken = match state_of(&root, &sidecar) {
            RepoConfigState::Broken(b) => b,
            other => panic!("expected Broken, got {other:?}"),
        };
        assert_reason_without_path(&broken, &root);
        assert!(broken.reason.contains("git-dirs"), "{}", broken.reason);
        let _ = std::fs::remove_dir_all(&root);
        let _ = std::fs::remove_dir_all(&sidecar);
    }

    #[test]
    fn state_broken_on_a_parent_chain_and_says_so() {
        // The v1 single-file rule: a `parent` in the in-repo config is
        // refused by the load itself (load_repo_layer), so the state is
        // Broken even though the file parses as TOML.
        let base = scratch("state-parent");
        let root = base.join("repo");
        std::fs::create_dir_all(root.join(".mysbx")).unwrap();
        std::fs::create_dir_all(base.join("outside")).unwrap();
        // The parent lives OUTSIDE the repo root: the containment check
        // does not fire, so the refusal under test is the single-file
        // rule itself.
        std::fs::write(base.join("outside").join("p.toml"), "backend = \"nono\"\n").unwrap();
        std::fs::write(
            root.join(CONFIG_REL_PATH),
            format!(
                "parent = \"{}\"\n",
                base.join("outside").join("p.toml").display()
            ),
        )
        .unwrap();
        let broken = match state_of(&root, &base.join("sidecar")) {
            RepoConfigState::Broken(b) => b,
            other => panic!("expected Broken, got {other:?}"),
        };
        // The parent-chain refusal: the `(repo config)`-prefixed
        // `Error::Load` shape.
        assert_reason_without_path(&broken, &root);
        assert!(broken.reason.contains("parent"), "{}", broken.reason);
        let _ = std::fs::remove_dir_all(&base);
    }

    /// The invariant every Broken reason shares: one line, and no
    /// repetition of the config's own path (the report line prints it).
    fn assert_reason_without_path(broken: &BrokenRepoConfig, root: &Path) {
        let path = config_path(root).display().to_string();
        assert!(
            !broken.reason.contains(&path),
            "the reason must not repeat the path ({path}): {}",
            broken.reason
        );
        assert_eq!(
            broken.reason.lines().count(),
            1,
            "the reason is one line: {}",
            broken.reason
        );
        assert_eq!(broken.path, config_path(root));
    }

    #[test]
    fn a_different_rel_path_is_ignored() {
        let sidecar = scratch("other-rel");
        let hex = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
        // Written by hand: a record line for a FOREIGN rel_path is the
        // one shape `write_accepted` no longer produces.
        std::fs::create_dir_all(&sidecar).unwrap();
        std::fs::write(
            sidecar.join(RECORD_FILE),
            format!("{hex}  other/config.toml\n"),
        )
        .unwrap();
        assert_eq!(read_accepted(&sidecar), None);
        let _ = std::fs::remove_dir_all(&sidecar);
    }
}
