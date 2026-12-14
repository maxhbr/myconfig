// Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

//! Acceptance records for the in-repo `.mysbx/config.toml` gate: the
//! sidecar stores the sha256 of the repo config the operator accepted,
//! so an edited config must be accepted again before a run uses it.

use std::path::Path;

pub const RECORD_FILE: &str = "accepted-repo-config.txt";

/// The one file v1 accepts (sha256sum style: hex, two spaces, path).
pub(crate) const CONFIG_REL_PATH: &str = ".mysbx/config.toml";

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
    let text = std::fs::read_to_string(sidecar_dir.join(RECORD_FILE)).ok()?;
    let mut accepted = None;
    for line in text.lines() {
        let line = line.trim_end();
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

/// Rewrite the record with `rel_path` accepted at digest `hex`.
pub fn write_accepted(sidecar_dir: &Path, rel_path: &str, hex: &str) -> Result<(), String> {
    if !is_hex64(hex) {
        return Err(format!("not a sha256 hex digest: {hex}"));
    }
    std::fs::create_dir_all(sidecar_dir)
        .map_err(|e| format!("cannot create {}: {e}", sidecar_dir.display()))?;
    let record = sidecar_dir.join(RECORD_FILE);
    std::fs::write(&record, format!("{hex}  {rel_path}\n"))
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
        write_accepted(&sidecar, CONFIG_REL_PATH, hex).unwrap();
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
    fn a_different_rel_path_is_ignored() {
        let sidecar = scratch("other-rel");
        let hex = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
        write_accepted(&sidecar, "other/config.toml", hex).unwrap();
        assert_eq!(read_accepted(&sidecar), None);
        let _ = std::fs::remove_dir_all(&sidecar);
    }
}
