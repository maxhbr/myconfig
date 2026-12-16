// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Repository discovery (docs/design/workspace.md, the live repo default).
//!
//! From a starting directory the repository is resolved in three steps:
//!
//! 1. Walk up; the first ancestor `<dir>` with an **existing** `<dir>.mysbx`
//!    directory wins. An existing sidecar is a policy the user wrote, so it
//!    must not be shadowed by a `.git` closer to the start (nested repos,
//!    submodules).
//! 2. Otherwise the git work-tree root: the nearest ancestor containing
//!    `.git` — a file or a directory, so worktrees and submodules resolve.
//! 3. Otherwise the starting directory itself.
//!
//! The sidecar is always `<repo>.mysbx`: repo and sidecar determine each
//! other, and the repo itself is not expressible in the configuration
//! (docs/design/config.md D13).
//!
//! When the root carries a `.git` FILE (linked worktrees, submodules), the
//! git metadata lives OUTSIDE the root; `resolve` parses the file's
//! `gitdir:` pointer and the gitdir's `commondir` file and records both
//! as absolute paths in [`Repo::git_dirs`], so the sandbox can bind
//! them (review-1 finding 4). A `.git` DIRECTORY contributes nothing —
//! it is inside the root and mounted with it.
//!
//! [`Repo::worktrees`]: the workmux `<repo>__worktrees` sibling is
//! recorded — and bound rw by the argv builder — only WHEN IT EXISTS.
//! Resolution probes, it never writes: an interactive run creates the
//! sibling before the argv is built (docs/design/config.md D13), a
//! `run -- CMD` and a `--dry-run` create nothing and keep the narrow
//! sandbox of a checkout without it.
//!
//! The resolution is a pure function over the starting path and the home
//! directory, so the tests run against a temporary directory tree without
//! touching the real environment. `resolve_cwd` is the thin wrapper that
//! reads the real CWD and `$HOME`.

use std::fmt;
use std::path::{Path, PathBuf};

/// A resolved repository and its sidecar.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Repo {
    /// The repository root directory.
    pub root: PathBuf,
    /// The sidecar directory `<root>.mysbx`, always a sibling of `root`.
    pub sidecar: PathBuf,
    /// Absolute git metadata directories this repository needs outside
    /// its root — empty for a plain repository (`.git` is a directory
    /// inside the root, mounted with it), two entries at most for a
    /// linked worktree or submodule: the git dir the `.git` FILE points
    /// at and, when it differs, the common dir its `commondir` file names
    /// (refs, config, objects live there). Without these binds `git
    /// status` and friends fail inside the sandbox, because the `.git`
    /// file's pointer leaves the worktree (review-1 finding 4).
    pub git_dirs: Vec<PathBuf>,
    /// The workmux worktrees sibling
    /// `<parent>/<basename>__worktrees`, bound rw implicitly — but
    /// ONLY when it exists at resolution time, hence `Option`. The
    /// workmux payload (docs/design/config.md D16) creates git
    /// worktrees there; without the bind `workmux add` fails with a
    /// filesystem error naming the path. An interactive run creates
    /// the sibling before the argv is built (D13), so the bind exists
    /// for every session start; a `run -- CMD` and a `--dry-run`
    /// create nothing, and a checkout they start in without a sibling
    /// stays narrow.
    pub worktrees: Option<PathBuf>,
}

/// Why a repository could not be resolved.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    /// The resolved repository is the user's home directory. Never
    /// overridable in the MVP: no run may `rw`-bind the whole home under
    /// a policy nobody wrote.
    HomeDir(PathBuf),
    /// The resolved repository CONTAINS the user's home directory
    /// (review-4 item 2): a `.git` marker or a stale sidecar high up
    /// the tree (`/srv/tree/.git` with `HOME=/srv/tree/users/alice`)
    /// would otherwise make the whole subtree the repo — and the repo
    /// is bound read-write, so the home, `.ssh` and every other
    /// user's files ride along. Exactly as unoverridable as
    /// [`Error::HomeDir`]: the equality check was only ever the
    /// degenerate case of this one.
    HomeAncestorDir {
        /// The discovered repository root, canonicalized.
        root: PathBuf,
        /// The home directory it contains, canonicalized.
        home: PathBuf,
    },
    /// The resolved repository is the filesystem root.
    RootDir,
    /// The filesystem could not be queried.
    Io(String),
    /// A `.git` FILE points at a directory that can never be approved as
    /// git metadata (review-2 item 1): the filesystem root, an
    /// ancestor of the home directory, an ancestor of (or equal to)
    /// the repo root, or the home directory itself. Unlike a merely
    /// unapproved target — which the argv builder refuses against
    /// the `git-dirs` approval list — these are refused at resolution
    /// time, hard: binding any of them would re-expose exactly what
    /// the base table and the home guard keep out, and no
    /// configuration can make them safe.
    GitDirForbidden { gitdir: PathBuf },
    /// The run was started INSIDE a session clone,
    /// `<repo>.mysbx/clones/NAME` (workspace.md D9): the sidecar is
    /// not a checkout, and a sandbox of the clone would be a sandbox
    /// with no defined workspace — the clone run's whole point is
    /// that the clone is bound at the OWNING repo's path, which a
    /// start inside the clone cannot name. The error names the
    /// owning repo and the session, the two facts the operator needs
    /// to stand somewhere defined.
    InsideClone {
        /// The sidecar whose `clones/` subtree the run started in.
        sidecar: PathBuf,
        /// The owning host repo, derived from the sidecar's name —
        /// where the operator stands to run the session.
        repo: PathBuf,
        /// The session whose clone the run started in.
        session: String,
    },
    /// The worktrees sibling exists but is not a plain directory (a
    /// stray FILE, or a symlink): an interactive run creates the
    /// sibling and binds it rw, so a link there would hand the payload
    /// whatever it points at, and a file cannot be bound as a
    /// directory. Refused instead of replaced — the path is operator
    /// state beside the repo (docs/design/config.md D13).
    WorktreesNotDirectory(PathBuf),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::HomeDir(p) => {
                write!(
                    f,
                    "refusing to use the home directory as a repo: {}",
                    p.display()
                )
            }
            Error::HomeAncestorDir { root, home } => write!(
                f,
                "refusing to use {} as a repo: it contains the home directory {} \
                 — the repo is bound read-write, so the whole home would be \
                 exposed to the sandbox; move the .git marker or the sidecar, \
                 or run from a repository below the home",
                root.display(),
                home.display()
            ),
            Error::RootDir => f.write_str("refusing to use / as a repo"),
            Error::Io(m) => f.write_str(m),
            Error::GitDirForbidden { gitdir } => write!(
                f,
                "refusing to bind git metadata {}: a .git file must never point at the filesystem root, the home directory, an ancestor of either, or a directory containing the repo (review-2 item 1)",
                gitdir.display()
            ),
            Error::InsideClone {
                sidecar,
                repo,
                session,
            } => write!(
                f,
                "refusing to run inside the clone of session {session}: this directory is \
                 part of the sidecar {sidecar} — the sidecar is not a checkout; run mysbx in \
                 {repo} (with `--session {session}` for the clone run) instead \
                 (workspace.md D9)",
                sidecar = sidecar.display(),
                repo = repo.display(),
            ),
            Error::WorktreesNotDirectory(p) => write!(
                f,
                "refusing to bind the worktrees sibling {}: it is not a plain directory \
                 — an interactive run creates it (docs/design/config.md D13) and binds \
                 it read-write, so a file or a symlink there is refused; remove it",
                p.display()
            ),
        }
    }
}

impl std::error::Error for Error {}

/// Resolve an explicit task workspace without discovering a repository.
/// The task's `--dir` is the only workspace; cwd, `.git` markers and
/// sibling worktrees are deliberately ignored.
pub fn for_task(dir: &Path, sidecar: PathBuf) -> Result<Repo, Error> {
    let root = std::fs::canonicalize(dir)
        .map_err(|e| Error::Io(format!("cannot canonicalize {}: {e}", dir.display())))?;
    let home = std::env::var_os("HOME").ok_or_else(|| {
        Error::Io("$HOME is not set; refusing to run without the home guard".into())
    })?;
    guarded(
        Repo {
            root,
            sidecar,
            git_dirs: Vec::new(),
            worktrees: None,
        },
        Some(home.as_ref()),
    )
}

/// Resolve the repository for the real current working directory and the
/// real `$HOME`.
pub fn resolve_cwd() -> Result<Repo, Error> {
    let cwd = std::env::current_dir()
        .map_err(|e| Error::Io(format!("cannot determine current directory: {e}")))?;
    // A missing `$HOME` is an error, not a silent guard bypass: every
    // other failure here is loud, and the home guard must never quietly
    // disappear (cron, systemd units, `su` shells).
    let home = std::env::var_os("HOME").ok_or_else(|| {
        Error::Io("$HOME is not set; refusing to run without the home guard".into())
    })?;
    resolve(&cwd, Some(home.as_ref()))
}

/// Resolve the repository for `start`, walking up the directory tree.
///
/// `home` is the user's home directory; both it and the resolved repo are
/// canonicalized before they are compared, so a symlinked home cannot slip
/// past the guard. `home = None` disables the home guard — only reachable
/// from tests; `resolve_cwd` treats a missing `$HOME` as an error so the
/// guard can never silently disappear.
pub fn resolve(start: &Path, home: Option<&Path>) -> Result<Repo, Error> {
    // Step 0 (workspace.md D9): a start inside `<repo>.mysbx/clones/*`
    // is a start inside a SIDECAR — the clones live there, beside
    // `config.toml`, and the sidecar is not a checkout. The
    // sidecar-ancestor walk below would walk PAST the sidecar (the
    // host repo is a SIBLING of it, not an ancestor) and fall through
    // to the clone's own `.git`, running a live sandbox of the CLONE
    // — a sandbox with no defined workspace. Refused instead, naming
    // the owning repo and the session.
    if let Some(err) = inside_a_clone(start) {
        return Err(err);
    }
    // Step 1: an existing sidecar wins, nearest first.
    let mut dir = Some(start);
    while let Some(d) = dir {
        let sidecar = sibling_sidecar(d);
        if sidecar.is_dir() {
            return guarded(repo_at(d, sidecar)?, home);
        }
        dir = d.parent();
    }
    // Step 2: the nearest ancestor with a `.git` entry is the work-tree
    // root; `.git` may be a file (worktrees, submodules).
    let mut dir = Some(start);
    while let Some(d) = dir {
        if d.join(".git").exists() {
            let sidecar = sibling_sidecar(d);
            return guarded(repo_at(d, sidecar)?, home);
        }
        dir = d.parent();
    }
    // Step 3: no sidecar, no git — the starting directory is the repo.
    let sidecar = sibling_sidecar(start);
    guarded(repo_at(start, sidecar)?, home)
}

/// workspace.md D9: whether `start` sits inside a session clone —
/// `<repo>.mysbx/clones/NAME`, any depth — and the refusal error if
/// so. The check walks the ancestors of `start` for a directory that
/// IS a sidecar (`<something>.mysbx`, the same spelling the
/// sidecar-ancestor walk probes siblings for) whose `clones/` subtree
/// contains `start`. The owning repo is derived from the LAYOUT
/// (the `.mysbx` suffix stripped), exactly like the sidecar derives
/// from the repo — so the refusal also fires for a sidecar whose
/// repo has since moved or vanished, which is the honest answer for
/// a directory that is not a checkout in the first place.
///
/// The comparison is on canonicalized paths, so a symlinked spelling
/// of the clone cannot slip past — the same discipline as the home
/// guard.
fn inside_a_clone(start: &Path) -> Option<Error> {
    // The canonicalized start is what the process actually stands in
    // — walking ITS ancestors is what makes a symlinked spelling of
    // a clone unable to slip past (the same discipline as the home
    // guard). An uncanonicalizable start (nonexistent, broken
    // symlink) resolves nowhere and is nobody's clone.
    let start_canon = std::fs::canonicalize(start).ok()?;
    let mut dir = Some(start_canon.as_path());
    while let Some(d) = dir {
        let name = d.file_name()?.to_string_lossy().into_owned();
        let Some(bare) = name.strip_suffix(".mysbx") else {
            dir = d.parent();
            continue;
        };
        // A `*.mysbx` directory: the sidecar spelling. Only its
        // `clones/` subtree is refused here — the rest of a sidecar
        // keeps today's behaviour (the walk continues past it).
        let clones = d.join(crate::session::CLONES_DIR);
        let Some(clones_canon) = std::fs::canonicalize(&clones).ok() else {
            dir = d.parent();
            continue;
        };
        if start_canon.starts_with(&clones_canon) {
            // The session name is the component right below `clones/`
            // — the directory IS the registry (D2), so the name comes
            // from the layout, exactly like the sidecar's repo does.
            let session = start_canon
                .strip_prefix(&clones_canon)
                .ok()
                .and_then(|rest| rest.components().next())
                .and_then(|c| c.as_os_str().to_str())
                .unwrap_or("(unknown)")
                .to_string();
            let repo = d
                .parent()
                .map(|p| p.join(bare))
                .unwrap_or_else(|| d.to_path_buf());
            return Some(Error::InsideClone {
                sidecar: d.to_path_buf(),
                repo,
                session,
            });
        }
        dir = d.parent();
    }
    None
}

/// A `Repo` rooted at `dir`, resolving git metadata that lives OUTSIDE
/// the root: a `.git` FILE points at a gitdir elsewhere (linked
/// worktrees, submodules), whose `commondir` file in turn names the
/// shared metadata dir. Both are recorded as absolute paths so the
/// argv builder can bind them into the sandbox; a `.git` DIRECTORY
/// (plain repository) contributes nothing — it is inside the root and
/// mounted with it. Unparsable or dangling pointers are ignored: repo
/// resolution must stay advisory here, `git` inside the sandbox will
/// give the authoritative error when the metadata is really broken.
fn repo_at(dir: &Path, sidecar: PathBuf) -> Result<Repo, Error> {
    let mut git_dirs = Vec::new();
    let dot_git = dir.join(".git");
    if dot_git.is_file() {
        if let Some(gitdir) = parse_gitdir(&dot_git, dir) {
            if let Some(common) = parse_commondir(&gitdir) {
                if common != gitdir && !git_dirs.contains(&common) {
                    git_dirs.push(common);
                }
            }
            git_dirs.push(gitdir);
        }
    }
    Ok(Repo {
        root: dir.to_owned(),
        sidecar,
        git_dirs,
        worktrees: existing_worktrees(dir),
    })
}

/// Parse a `.git` file's `gitdir: <path>` line (the only line git
/// writes for linked worktrees and submodules). Relative paths are
/// resolved against the worktree root, like git does. Fails soft: an
/// unreadable file, missing pointer, or a target that does not look
/// like git metadata yields `None` — repo resolution stays advisory;
/// `git` inside the sandbox gives the authoritative error when the
/// metadata is really broken. The target must pass [`looks_like_git`],
/// so a hostile `.git` file cannot name an arbitrary host directory
/// and have it recorded (review-2 item 1); what gets BOUND is decided
/// by the approval list, not here.
fn parse_gitdir(dot_git: &Path, worktree_root: &Path) -> Option<PathBuf> {
    let text = std::fs::read_to_string(dot_git).ok()?;
    let line = text.lines().find(|l| l.starts_with("gitdir: "))?;
    let raw = line["gitdir: ".len()..].trim();
    if raw.is_empty() {
        return None;
    }
    let path = Path::new(raw);
    let resolved = if path.is_absolute() {
        path.to_path_buf()
    } else {
        worktree_root.join(path)
    };
    let canon = std::fs::canonicalize(&resolved).ok()?;
    if !looks_like_git(&canon) {
        return None;
    }
    Some(canon)
}

/// A cheap structural check that a directory is git metadata (review-2
/// item 1): git requires `HEAD` and `refs/` in every git dir and every
/// common dir. It is not a content check — an attacker who controls the
/// directory can fake it — but it stops an untrusted `.git` FILE from
/// naming an arbitrary host directory (`gitdir: /`, `gitdir: $HOME`)
/// and having it recorded as metadata. Whether the directory may be
/// BOUND is the argv builder's approval question, not this one.
fn looks_like_git(dir: &Path) -> bool {
    dir.join("HEAD").exists() && dir.join("refs").is_dir()
}

/// Parse a gitdir's `commondir` file: one relative-or-absolute path
/// naming the shared metadata dir (a linked worktree's refs/objects
/// live in the main repository). Fails soft, same as `parse_gitdir`.
fn parse_commondir(gitdir: &Path) -> Option<PathBuf> {
    let text = std::fs::read_to_string(gitdir.join("commondir")).ok()?;
    let raw = text.trim();
    if raw.is_empty() {
        return None;
    }
    let path = Path::new(raw);
    let resolved = if path.is_absolute() {
        path.to_path_buf()
    } else {
        gitdir.join(path)
    };
    let canon = std::fs::canonicalize(&resolved).ok()?;
    if !looks_like_git(&canon) {
        return None;
    }
    Some(canon)
}

/// `<dir>.mysbx` — the sidecar always sits next to the repo
/// (docs/design/config.md D13).
fn sibling_sidecar(dir: &Path) -> PathBuf {
    let mut name = dir.as_os_str().to_owned();
    name.push(".mysbx");
    PathBuf::from(name)
}

/// First 10 hex chars of the FNV-1a 64 hash of `path` — a stable,
/// dependency-free digest for short, collision-unlikely identifiers
/// of a path: the podman container-name suffix and the krun share
/// slots (a share's tag must not contain whitespace or `;`, which a
/// digest always satisfies), and the per-repo directory name of the
/// detached-run registry (detach.md B3).
pub fn fnv1a10(path: &str) -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in path.as_bytes() {
        hash ^= u64::from(*byte);
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    format!("{hash:016x}")[..10].to_owned()
}

/// `<parent>/<basename>__worktrees` — the workmux worktrees sibling
/// (see [`Repo::worktrees`]): the same sibling spelling workmux itself
/// uses (`dirname(top)/<basename>__worktrees`), so the path the
/// sandbox binds is the path `workmux add` computes inside it.
pub fn sibling_worktrees(dir: &Path) -> Option<PathBuf> {
    let name = dir.file_name()?;
    let parent = dir.parent()?;
    let mut sibling = name.to_owned();
    sibling.push("__worktrees");
    Some(parent.join(sibling))
}

/// The worktrees sibling of `dir`, when it already exists as a plain
/// DIRECTORY. A stray FILE of that name is not a worktrees directory
/// (binding a file where a directory belongs fails the bind), and a
/// SYMLINK is refused too: the sibling is bound rw at its own path, so
/// a link would hand the payload whatever it points at. Both are
/// reported by [`ensure_worktrees`], which an interactive run calls.
fn existing_worktrees(dir: &Path) -> Option<PathBuf> {
    let sibling = sibling_worktrees(dir)?;
    match std::fs::symlink_metadata(&sibling) {
        Ok(md) if md.is_dir() => Some(sibling),
        _ => None,
    }
}

/// The workmux worktrees sibling of `repo`, created when it does not
/// exist yet (docs/design/config.md D13): an interactive run binds the
/// sibling rw so `workmux add` and `git worktree add` land there
/// instead of failing on an unbound path, and a session start is
/// exactly the run the operator declared that intent by. A `run --
/// CMD` and a `--dry-run` create nothing — they keep whatever the
/// resolution found.
///
/// Failure modes, all named so the run stops instead of binding
/// nothing silently: a path that is not a directory (a stray FILE of
/// that name, or a symlink to one) is refused rather than replaced, a
/// symlink is refused outright — the sibling is bound rw, so a link
/// would hand the payload whatever it points at — and a create that
/// the filesystem refuses is reported with its own error.
/// Returns the path when it CREATED the directory (the caller reports
/// it), `None` when there was nothing to do. A sibling that already
/// exists is recorded on the repo either way, so the argv builder binds
/// it.
pub fn ensure_worktrees(repo: &mut Repo) -> Result<Option<PathBuf>, Error> {
    if repo.worktrees.is_some() {
        return Ok(None);
    }
    let Some(sibling) = sibling_worktrees(&repo.root) else {
        return Ok(None);
    };
    match std::fs::symlink_metadata(&sibling) {
        Ok(md) if md.file_type().is_symlink() => return Err(Error::WorktreesNotDirectory(sibling)),
        Ok(md) if md.is_dir() => {
            repo.worktrees = Some(sibling);
            return Ok(None);
        }
        Ok(_) => return Err(Error::WorktreesNotDirectory(sibling)),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => {
            return Err(Error::Io(format!(
                "cannot inspect {}: {e}",
                sibling.display()
            )))
        }
    }
    std::fs::create_dir(&sibling).map_err(|e| {
        Error::Io(format!(
            "cannot create the worktrees sibling {}: {e}",
            sibling.display()
        ))
    })?;
    repo.worktrees = Some(sibling.clone());
    Ok(Some(sibling))
}

/// The guard: never operate on `$HOME`, on a directory CONTAINING
/// `$HOME` (review-4 item 2) or on `/`
/// (docs/design/workspace.md). Canonicalize before comparing,
/// otherwise a symlinked home slips past. Also guards the git metadata
/// targets a repo-writable `.git` FILE points at (review-2 item 1):
/// `/`, the home directory, and any ancestor of either — or of the repo
/// root — can never be approved, so they are refused here, hard,
/// instead of reaching the argv builder's approval list at all.
fn guarded(repo: Repo, home: Option<&Path>) -> Result<Repo, Error> {
    let root = std::fs::canonicalize(&repo.root)
        .map_err(|e| Error::Io(format!("cannot canonicalize {}: {e}", repo.root.display())))?;
    if root == Path::new("/") {
        return Err(Error::RootDir);
    }
    if let Some(home) = home {
        let home = std::fs::canonicalize(home)
            .map_err(|e| Error::Io(format!("cannot canonicalize home {}: {e}", home.display())))?;
        // Equal OR an ancestor (review-4 item 2). `Path::starts_with`
        // compares whole COMPONENTS on the two canonical paths, so
        // `/srv/tree` catches `/srv/tree/users/alice` while the
        // lookalike `/srv/treehouse` stays a perfectly ordinary repo
        // root — a string-prefix test would confuse the two. A repo
        // BELOW the home (the normal `~/src/project`) is untouched:
        // the home does not start with it.
        if home.starts_with(&root) {
            return Err(if root == home {
                Error::HomeDir(home)
            } else {
                Error::HomeAncestorDir { root, home }
            });
        }
        for gitdir in &repo.git_dirs {
            // The git dir AT or BELOW home is the normal approved
            // case (`~/src/repo/.git/worktrees/wt`); an ANCESTOR of
            // home (`gitdir: /home`) or home itself is never
            // approvable.
            if home.starts_with(gitdir) {
                return Err(Error::GitDirForbidden {
                    gitdir: gitdir.to_owned(),
                });
            }
        }
        // The worktrees sibling is rw-bound when it exists (see
        // [`Repo::worktrees`]); the same home containment the repo
        // root itself is refused for applies. This can only fire on a
        // hand-made layout (`HOME=<...>/repo__worktrees/users/alice`),
        // but the refusal is cheap and the guard invariant stays
        // uniform: no rw bind of a directory that contains the home.
        if let Some(worktrees) = &repo.worktrees {
            let canonical = std::fs::canonicalize(worktrees).map_err(|e| {
                Error::Io(format!("cannot canonicalize {}: {e}", worktrees.display()))
            })?;
            if home.starts_with(&canonical) {
                return Err(Error::HomeAncestorDir {
                    root: canonical,
                    home,
                });
            }
        }
    }
    for gitdir in &repo.git_dirs {
        // `/` is an ancestor of every path; the explicit check keeps
        // the message honest for it. An ancestor of (or equal to) the
        // repo root would rw-bind a directory containing the worktree.
        if gitdir == Path::new("/") || root.starts_with(gitdir) {
            return Err(Error::GitDirForbidden {
                gitdir: gitdir.to_owned(),
            });
        }
    }
    check_git_dirs_against_sidecar(&repo.git_dirs, &repo.sidecar)?;
    Ok(repo)
}

/// The sidecar half of the git-metadata guard (review-2 item 1),
/// public because the `--sidecar` override (cli.md D30) re-runs it
/// against the NAMED directory: `resolve` checked the rule with the
/// derived `<repo>.mysbx`, and a replaced sidecar must pass the same
/// rule. The sidecar is mysbx's own trusted state — the file that
/// decides what may be bound at all (config.md D2). Binding it (or
/// anything containing it, or anything inside it) would let the
/// payload rewrite its own policy, so a `.git` pointer at the sidecar
/// is refused in EVERY direction, not approvable.
pub fn check_git_dirs_against_sidecar(git_dirs: &[PathBuf], sidecar: &Path) -> Result<(), Error> {
    for gitdir in git_dirs {
        if gitdir.starts_with(sidecar) || sidecar.starts_with(gitdir) {
            return Err(Error::GitDirForbidden {
                gitdir: gitdir.to_owned(),
            });
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A fresh temporary directory per test; hand-rolled, the crate has no
    /// dependencies.
    fn tmpdir(name: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("mysbx-repo-test-{}-{name}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn touch_dir(path: &Path) {
        std::fs::create_dir_all(path).unwrap();
    }

    /// Give a directory the shape git metadata must have (review-2
    /// item 1): `HEAD` and `refs/`.
    fn git_shape(dir: &Path) {
        touch_dir(&dir.join("refs"));
        std::fs::write(dir.join("HEAD"), "ref: refs/heads/main\n").unwrap();
    }

    const FAKE_HOME_SUB: &str = "fake-home";

    /// A home directory that is not the real one, so tests never depend on
    /// the machine.
    fn fake_home(base: &Path) -> PathBuf {
        let home = base.join(FAKE_HOME_SUB);
        touch_dir(&home);
        home
    }

    #[test]
    fn the_git_dirs_guard_against_a_replaced_sidecar_refuses_both_directions() {
        // cli.md D30: the `--sidecar` override re-runs this half with
        // the NAMED sidecar. A `.git` pointer INSIDE the new sidecar,
        // or the new sidecar INSIDE a git dir, is refused in every
        // direction — exactly like the derived sidecar's.
        let sidecar = PathBuf::from("/elsewhere/sidecar");
        assert!(matches!(
            check_git_dirs_against_sidecar(
                &[PathBuf::from("/elsewhere/sidecar/state/git")],
                &sidecar
            ),
            Err(Error::GitDirForbidden { .. })
        ));
        assert!(matches!(
            check_git_dirs_against_sidecar(&[PathBuf::from("/elsewhere")], &sidecar),
            Err(Error::GitDirForbidden { .. })
        ));
        // An unrelated git dir passes: the guard is about the SIDE,
        // not about the tree in general.
        assert!(
            check_git_dirs_against_sidecar(&[PathBuf::from("/somewhere/.git")], &sidecar).is_ok()
        );
        // A lookalike spelling is not containment: whole components,
        // the home-guard's discipline.
        assert!(
            check_git_dirs_against_sidecar(&[PathBuf::from("/elsewhere/sidecar-2")], &sidecar)
                .is_ok()
        );
    }

    #[test]
    fn fnv1a10_is_stable_and_discriminating() {
        // The empty string hashes to the offset basis itself, so the
        // digest is its first 10 hex chars.
        assert_eq!(fnv1a10(""), "cbf29ce484");
        assert_ne!(fnv1a10("/a"), fnv1a10("/b"), "different paths must differ");
    }

    #[test]
    fn sidecar_in_ancestor_wins() {
        let base = tmpdir("sidecar-ancestor");
        let repo = base.join("repo");
        touch_dir(&repo.join("deep").join("sub"));
        touch_dir(&base.join("repo.mysbx"));

        let start = repo.join("deep").join("sub");
        let r = resolve(&start, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, repo);
        assert_eq!(r.sidecar, base.join("repo.mysbx"));
    }

    #[test]
    fn git_root_two_levels_up() {
        let base = tmpdir("git-ancestor");
        let proj = base.join("proj");
        touch_dir(&proj.join("sub").join("deep"));
        touch_dir(&proj.join(".git"));

        let start = proj.join("sub").join("deep");
        let r = resolve(&start, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, proj);
        // The sidecar does not exist yet; it is where `mysbx init` would
        // create it (a run there fails with the init hint, cli.md D13).
        assert_eq!(r.sidecar, base.join("proj.mysbx"));
    }

    #[test]
    fn neither_sidecar_nor_git_falls_back_to_start() {
        let base = tmpdir("fallback");
        let start = base.join("plain").join("sub");
        touch_dir(&start);

        let r = resolve(&start, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, start);
        assert_eq!(r.sidecar, base.join("plain").join("sub.mysbx"));
    }

    #[test]
    fn home_is_rejected() {
        let base = tmpdir("home-guard");
        let home = fake_home(&base);

        let e = resolve(&home, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeDir(_)), "{e}");
    }

    #[test]
    fn symlinked_home_is_rejected() {
        let base = tmpdir("symlink-home-guard");
        let home = fake_home(&base);
        let link = base.join("link-to-home");
        std::os::unix::fs::symlink(&home, &link).unwrap();

        let e = resolve(&link, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeDir(_)), "{e}");
    }

    // ---- a repo root ABOVE the home is refused (review-4 item 2) -------

    #[test]
    fn a_git_root_containing_the_home_is_rejected() {
        // The review's shape: `<base>/tree/.git` with
        // `HOME=<base>/tree/users/alice`. The equality check passed and
        // the implicit rw repo bind then exposed the entire subtree,
        // home and `.ssh` included.
        let base = tmpdir("git-root-above-home");
        let tree = base.join("tree");
        let home = tree.join("users").join("alice");
        touch_dir(&home);
        touch_dir(&tree.join(".git"));
        let start = home.join("project").join("subdir");
        touch_dir(&start);

        let e = resolve(&start, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeAncestorDir { .. }), "{e}");
    }

    #[test]
    fn a_sidecar_root_containing_the_home_is_rejected() {
        // The same invariant for step 1: an EXISTING sidecar high up
        // the tree must not buy a repo root that contains the home.
        let base = tmpdir("sidecar-root-above-home");
        let tree = base.join("tree");
        let home = tree.join("users").join("alice");
        touch_dir(&home);
        touch_dir(&base.join("tree.mysbx"));
        let start = home.join("project").join("subdir");
        touch_dir(&start);

        let e = resolve(&start, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeAncestorDir { .. }), "{e}");
    }

    #[test]
    fn a_symlinked_home_spelling_cannot_slip_past_the_ancestor_guard() {
        // The comparison is on CANONICAL paths: `$HOME` handed in
        // through a symlink must not make the containment invisible.
        let base = tmpdir("symlinked-home-above");
        let tree = base.join("tree");
        let home = tree.join("users").join("alice");
        touch_dir(&home);
        touch_dir(&tree.join(".git"));
        let link = base.join("link-to-home");
        std::os::unix::fs::symlink(&home, &link).unwrap();
        let start = home.join("project");
        touch_dir(&start);

        let e = resolve(&start, Some(&link)).unwrap_err();
        assert!(matches!(e, Error::HomeAncestorDir { .. }), "{e}");
    }

    #[test]
    fn a_repository_below_the_home_stays_allowed() {
        // The normal case must not become collateral damage: a repo
        // INSIDE the home is the everyday layout.
        let base = tmpdir("repo-below-home");
        let home = fake_home(&base);
        let proj = home.join("src").join("project");
        touch_dir(&proj.join(".git"));
        let start = proj.join("sub");
        touch_dir(&start);

        let r = resolve(&start, Some(&home)).unwrap();
        assert_eq!(r.root, proj);
    }

    #[test]
    fn a_lookalike_sibling_of_the_home_stays_allowed() {
        // Component-aware containment, not string prefixes:
        // `<base>/fake-home-2` merely SPELLS like a prefix of
        // `<base>/fake-home`, and is an ordinary repo root.
        let base = tmpdir("lookalike-home");
        let home = fake_home(&base);
        let sibling = base.join(format!("{FAKE_HOME_SUB}-2"));
        touch_dir(&sibling.join(".git"));

        let r = resolve(&sibling, Some(&home)).unwrap();
        assert_eq!(r.root, sibling);
    }

    #[test]
    fn root_is_rejected() {
        let base = tmpdir("root-guard");

        let e = resolve(Path::new("/"), Some(&fake_home(&base))).unwrap_err();
        assert_eq!(e, Error::RootDir);
    }

    #[test]
    fn git_file_worktree_resolves() {
        let base = tmpdir("git-file");
        let wt = base.join("wt");
        touch_dir(&wt.join("sub"));
        std::fs::write(wt.join(".git"), "gitdir: /somewhere/else\n").unwrap();

        let r = resolve(&wt.join("sub"), Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, wt);
        assert_eq!(r.sidecar, base.join("wt.mysbx"));
    }

    #[test]
    fn sidecar_beats_closer_git() {
        // The step-1-beats-step-2 "Watch out": a nested repo or submodule
        // must not shadow the sidecar the user wrote next to the outer repo.
        let base = tmpdir("sidecar-beats-git");
        let outer = base.join("outer");
        touch_dir(&outer.join("inner").join("sub"));
        touch_dir(&outer.join("inner").join(".git"));
        touch_dir(&base.join("outer.mysbx"));

        let r = resolve(&outer.join("inner").join("sub"), Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, outer);
        assert_eq!(r.sidecar, base.join("outer.mysbx"));
    }

    #[test]
    fn symlinked_start_into_home_cannot_slip_past() {
        // The *start* is a symlink to the home itself: guarded() must
        // canonicalize the resolved root before comparing.
        let base = tmpdir("start-symlink");
        let home = fake_home(&base);
        let link = base.join("link-to-home");
        std::os::unix::fs::symlink(&home, &link).unwrap();

        let e = resolve(&link, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeDir(_)), "{e}");
    }

    /// Build a linked-worktree layout: `main/.git` is a plain directory,
    /// `main/.git/worktrees/<name>` holds the per-worktree gitdir, and the
    /// worktree's `.git` is a FILE pointing at it, with a `commondir`
    /// file pointing back at `main/.git` (relative, like real git).
    fn make_worktree(base: &Path) -> (PathBuf, PathBuf) {
        let main = base.join("main");
        let gitdir = main.join(".git").join("worktrees").join("wt");
        git_shape(&gitdir);
        // The common dir needs the shape too — commondir parsing runs
        // the same structural check.
        git_shape(&main.join(".git"));
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", gitdir.display()),
        )
        .unwrap();
        std::fs::write(gitdir.join("commondir"), "../..\n").unwrap();
        (main, worktree)
    }

    #[test]
    fn linked_worktree_resolves_git_dirs() {
        // Review-1 finding 4: a `.git` FILE must yield the gitdir AND the
        // commondir it names, both absolute, so the sandbox can bind
        // them.
        let base = tmpdir("worktree");
        let (main, worktree) = make_worktree(&base);

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, worktree);
        let main_git = main.join(".git");
        let expected = vec![
            std::fs::canonicalize(&main_git).unwrap(),
            std::fs::canonicalize(main_git.join("worktrees").join("wt")).unwrap(),
        ];
        assert_eq!(r.git_dirs, expected);
    }

    #[test]
    fn sidecar_in_worktree_still_resolves_git_dirs() {
        // Step 1 (sidecar wins) must not lose the git metadata either.
        let base = tmpdir("worktree-sidecar");
        let (main, worktree) = make_worktree(&base);
        touch_dir(worktree.join("sibling.mysbx").parent().unwrap());
        let sidecar = base.join("wt.mysbx");
        touch_dir(&sidecar);

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, worktree);
        assert_eq!(r.sidecar, sidecar);
        assert_eq!(r.git_dirs.len(), 2);
        assert!(r
            .git_dirs
            .contains(&std::fs::canonicalize(main.join(".git")).unwrap()));
    }

    #[test]
    fn plain_repository_has_no_external_git_dirs() {
        // A `.git` DIRECTORY is inside the root and mounted with it:
        // `git_dirs` must stay empty.
        let base = tmpdir("plain-git");
        let proj = base.join("proj");
        touch_dir(&proj.join(".git"));

        let r = resolve(&proj, Some(&fake_home(&base))).unwrap();
        assert!(r.git_dirs.is_empty());
    }

    #[test]
    fn dangling_gitdir_pointer_is_ignored() {
        // Fail-soft: a `.git` file pointing nowhere resolves the repo
        // (git itself gives the authoritative error later).
        let base = tmpdir("dangling-gitdir");
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(
            worktree.join(".git"),
            "gitdir: /nonexistent/does-not-exist\n",
        )
        .unwrap();

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, worktree);
        assert!(r.git_dirs.is_empty());
    }

    #[test]
    fn git_file_without_gitdir_line_is_ignored() {
        let base = tmpdir("no-gitdir-line");
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(worktree.join(".git"), "not a gitdir pointer\n").unwrap();

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, worktree);
        assert!(r.git_dirs.is_empty());
    }

    #[test]
    fn crlf_git_file_is_parsed() {
        // A checkout created on Windows carries CRLF line endings; the
        // pointer must still resolve.
        let base = tmpdir("crlf-gitdir");
        let main = base.join("main");
        let gitdir = main.join(".git").join("worktrees").join("wt");
        git_shape(&gitdir);
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\r\n", gitdir.display()),
        )
        .unwrap();

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.git_dirs, vec![std::fs::canonicalize(&gitdir).unwrap()]);
    }

    // ---- adversarial .git pointers (review-2 item 1) ---------------------

    #[test]
    fn gitdir_pointing_at_root_is_refused_by_the_builder() {
        // `gitdir: /` must never be bound. At resolution time the
        // guard cannot be exercised without writing a fake git shape
        // into the real `/` (parse_gitdir fails soft on a non-git
        // root, which is already the safe outcome: nothing is
        // recorded, nothing is bound); the HARD refusal is pinned at
        // the argv builder in tests/argv.rs
        // (root_git_dir_is_refused_even_if_listed), where a Repo
        // carrying `/` as a git dir is refused regardless of the
        // approval list.
        let base = tmpdir("gitdir-root");
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(worktree.join(".git"), "gitdir: /\n").unwrap();

        // Fail-soft here: the root does not look like git metadata,
        // so nothing is recorded and the run proceeds without the
        // bind.
        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert!(r.git_dirs.is_empty());
    }

    #[test]
    fn gitdir_ancestor_of_home_is_refused() {
        // `gitdir: <an ancestor of $HOME>` (here: the base dir that
        // contains the fake home) must never resolve.
        let base = tmpdir("gitdir-home-ancestor");
        let home = fake_home(&base);
        let worktree = base.join("wt");
        touch_dir(&worktree);
        git_shape(&base);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", base.display()),
        )
        .unwrap();

        let e = resolve(&worktree, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::GitDirForbidden { .. }), "{e}");
    }

    #[test]
    fn gitdir_equal_to_home_is_refused() {
        let base = tmpdir("gitdir-home");
        let home = fake_home(&base);
        let worktree = base.join("wt");
        touch_dir(&worktree);
        git_shape(&home);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", home.display()),
        )
        .unwrap();

        let e = resolve(&worktree, Some(&home)).unwrap_err();
        assert!(matches!(e, Error::GitDirForbidden { .. }), "{e}");
    }

    #[test]
    fn gitdir_containing_the_repo_is_refused() {
        // The worktree sits INSIDE the pointed-at directory: binding it
        // rw would expose a directory that contains the repo (and its
        // sidecar), not just git metadata.
        let base = tmpdir("gitdir-repo-ancestor");
        let outer = base.join("outer");
        let worktree = outer.join("wt");
        touch_dir(&worktree);
        git_shape(&outer);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", outer.display()),
        )
        .unwrap();

        let e = resolve(&worktree, Some(&fake_home(&base))).unwrap_err();
        assert!(matches!(e, Error::GitDirForbidden { .. }), "{e}");
    }

    #[test]
    fn gitdir_pointing_at_the_sidecar_is_refused() {
        // The sidecar is mysbx's own policy state: binding it rw would
        // let the payload approve whatever it likes on the next run.
        let base = tmpdir("gitdir-sidecar");
        let worktree = base.join("wt");
        touch_dir(&worktree);
        let sidecar = base.join("wt.mysbx");
        git_shape(&sidecar);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", sidecar.display()),
        )
        .unwrap();

        let e = resolve(&worktree, Some(&fake_home(&base))).unwrap_err();
        assert!(matches!(e, Error::GitDirForbidden { .. }), "{e}");
    }

    #[test]
    fn gitdir_inside_the_sidecar_is_refused() {
        let base = tmpdir("gitdir-in-sidecar");
        let worktree = base.join("wt");
        touch_dir(&worktree);
        let inside = base.join("wt.mysbx").join("state").join("git");
        git_shape(&inside);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", inside.display()),
        )
        .unwrap();

        let e = resolve(&worktree, Some(&fake_home(&base))).unwrap_err();
        assert!(matches!(e, Error::GitDirForbidden { .. }), "{e}");
    }

    #[test]
    fn gitdir_without_git_shape_is_ignored() {
        // A pointer at an ordinary directory (no HEAD, no refs/) is
        // dropped: repo resolution is advisory and the bind would be
        // refused by the approval list anyway, but the Repo must not
        // even carry it.
        let base = tmpdir("gitdir-plain-dir");
        let target = base.join("plain");
        touch_dir(&target);
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", target.display()),
        )
        .unwrap();

        let r = resolve(&worktree, Some(&fake_home(&base))).unwrap();
        assert!(r.git_dirs.is_empty());
    }

    #[test]
    fn gitdir_inside_home_is_fine() {
        // The NORMAL layout: metadata under $HOME (a checkout in the
        // home directory). An at-or-below-home gitdir is the approved
        // case, not a violation.
        let base = tmpdir("gitdir-in-home");
        let home = fake_home(&base);
        let main = home.join("src").join("main");
        let gitdir = main.join(".git").join("worktrees").join("wt");
        git_shape(&gitdir);
        let worktree = base.join("wt");
        touch_dir(&worktree);
        std::fs::write(
            worktree.join(".git"),
            format!("gitdir: {}\n", gitdir.display()),
        )
        .unwrap();

        let r = resolve(&worktree, Some(&home)).unwrap();
        assert_eq!(r.git_dirs, vec![std::fs::canonicalize(&gitdir).unwrap()]);
    }

    #[test]
    fn relative_gitdir_resolves_against_the_worktree() {
        // Submodules use relative gitdir paths (`gitdir: ../.git/modules/x`)
        // and usually have NO commondir file — the gitdir IS the common
        // dir then, so exactly one entry must be recorded.
        let base = tmpdir("relative-gitdir");
        let superp = base.join("super");
        let gitdir = superp.join(".git").join("modules").join("sub");
        git_shape(&gitdir);
        let sub = base.join("super").join("sub");
        touch_dir(&sub);
        std::fs::write(sub.join(".git"), "gitdir: ../.git/modules/sub\n").unwrap();

        let r = resolve(&sub, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, sub);
        assert_eq!(r.git_dirs, vec![std::fs::canonicalize(&gitdir).unwrap()]);
    }

    // ---- the workmux worktrees sibling (see [`Repo::worktrees`]) ----

    #[test]
    fn an_existing_worktrees_sibling_is_recorded() {
        // The workmux convention: `<parent>/<basename>__worktrees`,
        // beside the repo. When the operator already created it, the
        // argv builder binds it rw implicitly.
        let base = tmpdir("worktrees-present");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        touch_dir(&repo.join("sub"));
        let worktrees = base.join("repo__worktrees");
        touch_dir(&worktrees);

        let r = resolve(&repo.join("sub"), Some(&fake_home(&base))).unwrap();
        assert_eq!(r.worktrees, Some(worktrees));
    }

    #[test]
    fn an_absent_worktrees_sibling_resolves_to_none() {
        // Resolution itself never writes: an absent sibling is `None`,
        // which is what a `run -- CMD` and a `--dry-run` keep (the
        // narrow sandbox), and what an interactive run then creates
        // with [`ensure_worktrees`].
        let base = tmpdir("worktrees-absent");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        touch_dir(&repo.join("sub"));

        let r = resolve(&repo.join("sub"), Some(&fake_home(&base))).unwrap();
        assert_eq!(r.worktrees, None);
    }

    #[test]
    fn ensure_worktrees_creates_the_absent_sibling_once() {
        // config.md D13: an interactive run creates the sibling, so the
        // bind it makes has a source. The creation is idempotent —
        // the second call has nothing to do — and the resolved value
        // follows, so the argv builder binds the new directory.
        let base = tmpdir("worktrees-create");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        let sibling = base.join("repo__worktrees");
        let mut r = resolve(&repo, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.worktrees, None);
        assert_eq!(ensure_worktrees(&mut r).unwrap(), Some(sibling.clone()));
        assert!(sibling.is_dir());
        assert_eq!(r.worktrees, Some(sibling));
        // Idempotent: a second call creates nothing and reports nothing.
        assert_eq!(ensure_worktrees(&mut r).unwrap(), None);
    }

    #[test]
    fn ensure_worktrees_refuses_a_symlink() {
        // The sibling is bound rw, so a symlink there would hand the
        // payload whatever it points at; it is refused, not followed
        // and not replaced.
        let base = tmpdir("worktrees-symlink");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        let elsewhere = base.join("elsewhere");
        touch_dir(&elsewhere);
        std::os::unix::fs::symlink(&elsewhere, base.join("repo__worktrees")).unwrap();
        let mut r = resolve(&repo, Some(&fake_home(&base))).unwrap();
        let e = ensure_worktrees(&mut r).unwrap_err();
        assert!(matches!(e, Error::WorktreesNotDirectory(_)), "{e}");
        assert_eq!(r.worktrees, None);
    }

    #[test]
    fn ensure_worktrees_refuses_a_stray_file() {
        // `is_dir`, not `exists`: a FILE of that name cannot be bound as
        // a directory, and replacing it would destroy operator data.
        let base = tmpdir("worktrees-stray-file");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        std::fs::write(base.join("repo__worktrees"), "not a directory\n").unwrap();
        let mut r = resolve(&repo, Some(&fake_home(&base))).unwrap();
        let e = ensure_worktrees(&mut r).unwrap_err();
        assert!(matches!(e, Error::WorktreesNotDirectory(_)), "{e}");
        // The file is untouched.
        assert_eq!(
            std::fs::read_to_string(base.join("repo__worktrees")).unwrap(),
            "not a directory\n"
        );
    }

    #[test]
    fn a_worktrees_file_of_that_name_is_ignored() {
        // `is_dir`, not `exists`: a stray FILE is not a worktrees
        // directory, and binding a file where a directory belongs
        // would fail the bind.
        let base = tmpdir("worktrees-file");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        touch_dir(&repo.join("sub"));
        std::fs::write(base.join("repo__worktrees"), "not a directory\n").unwrap();

        let r = resolve(&repo.join("sub"), Some(&fake_home(&base))).unwrap();
        assert_eq!(r.worktrees, None);
    }

    #[test]
    fn a_worktrees_sibling_containing_the_home_is_refused() {
        // The same uniform guard as the repo root: the sibling is
        // rw-bound when it exists, so one CONTAINING the home would
        // expose the whole home. Only a hand-made layout reaches this
        // (`HOME=<...>/repo__worktrees/users/alice`), but the invariant
        // is cheap to keep uniform.
        let base = tmpdir("worktrees-home");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        touch_dir(&repo.join("sub"));
        let worktrees = base.join("repo__worktrees");
        let home = worktrees.join("users").join("alice");
        touch_dir(&home);

        let e = resolve(&repo.join("sub"), Some(&home)).unwrap_err();
        assert!(matches!(e, Error::HomeAncestorDir { .. }), "{e}");
    }

    // ---- a run inside a clone is refused (workspace.md D9) ------------------

    #[test]
    fn a_run_inside_a_session_clone_is_refused() {
        // The sidecar is not a checkout: `<repo>.mysbx/clones/NAME` is
        // session workspace, and a start there must not silently run
        // a live sandbox of the CLONE (whose `.git` the step-2 walk
        // would find). The refusal names the owning repo and the
        // session.
        let base = tmpdir("inside-clone");
        let repo = base.join("repo");
        touch_dir(&repo);
        touch_dir(&base.join("repo.mysbx").join("clones").join("fix-1"));

        let e = resolve(
            &base.join("repo.mysbx").join("clones").join("fix-1"),
            Some(&fake_home(&base)),
        )
        .unwrap_err();
        match &e {
            Error::InsideClone {
                sidecar,
                repo: owner,
                session,
            } => {
                assert_eq!(sidecar, &base.join("repo.mysbx"));
                assert_eq!(owner, &repo);
                assert_eq!(session, "fix-1");
            }
            other => panic!("wrong error: {other:?}"),
        }
        // The message names the owning repo and the session, so the
        // operator knows where to stand instead.
        let msg = e.to_string();
        assert!(msg.contains("fix-1"), "{msg}");
        assert!(msg.contains(repo.display().to_string().as_str()), "{msg}");
    }

    #[test]
    fn a_run_deep_inside_a_session_clone_is_refused() {
        // Any depth below the clone — the payload may have made
        // subdirectories.
        let base = tmpdir("inside-clone-deep");
        touch_dir(&base.join("repo"));
        let deep = base
            .join("repo.mysbx")
            .join("clones")
            .join("fix-1")
            .join("sub")
            .join("dir");
        touch_dir(&deep);

        let e = resolve(&deep, Some(&fake_home(&base))).unwrap_err();
        assert!(matches!(e, Error::InsideClone { .. }), "{e}");
    }

    #[test]
    fn a_symlinked_spelling_of_a_clone_cannot_slip_past() {
        // Canonicalized comparison, like the home guard: entering the
        // clone through a symlink still refuses.
        let base = tmpdir("inside-clone-symlink");
        touch_dir(&base.join("repo"));
        let clone = base.join("repo.mysbx").join("clones").join("fix-1");
        touch_dir(&clone);
        let link = base.join("link-to-clone");
        std::os::unix::fs::symlink(&clone, &link).unwrap();

        let e = resolve(&link, Some(&fake_home(&base))).unwrap_err();
        assert!(matches!(e, Error::InsideClone { .. }), "{e}");
    }

    #[test]
    fn a_result_file_next_to_the_clones_is_not_a_session() {
        // `clones/fix-1.json` is a FILE (the D5 result file), and a run
        // can never start inside a file — but the CHECK must not trip
        // on the sidecar either: only the `clones/` SUBTREE is
        // refused, the rest of the sidecar keeps today's resolution
        // (the walk continues past it and finds the repo above).
        let base = tmpdir("clones-adjacent");
        let repo = base.join("repo");
        touch_dir(&repo.join(".git"));
        let sidecar = base.join("repo.mysbx");
        touch_dir(&sidecar.join("clones"));
        std::fs::write(sidecar.join("clones").join("fix-1.json"), "{}").unwrap();

        // Inside the sidecar, OUTSIDE clones/: the clones/ subtree is
        // the only refused part — the bare sidecar keeps today's
        // resolution (no `.git` above it, no sidecar-of-sidecar, so
        // the fallback of step 3 applies and the sidecar directory
        // itself resolves as the repo). Pre-existing behaviour, not
        // a clone — pinned here so the clones-only scoping of the
        // D9 check stays narrow.
        let r = resolve(&sidecar, Some(&fake_home(&base))).unwrap();
        assert_eq!(r.root, sidecar);
    }
}
