// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Headless tasks (docs/design/task.md).

mod background;
mod command;
mod description;
pub(crate) use command::{command, toml_command, Options, Request};

use crate::result::{epoch_secs, iso8601, quote, State};
use std::fs::{self, File, TryLockError};
use std::io::{self, Read, Write};
use std::os::fd::AsRawFd;
use std::os::unix::fs::OpenOptionsExt;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

// Keep host writes relative to the locked inode even if the payload
// can rename its work directory through another grant.
fn pinned(dir: &File) -> PathBuf {
    PathBuf::from(format!("/proc/self/fd/{}", dir.as_raw_fd()))
}

fn open_dir(dir: &Path) -> io::Result<File> {
    File::options().read(true).custom_flags(0o200000).open(dir) // Linux O_DIRECTORY
}

fn create(path: &Path) -> io::Result<File> {
    File::options()
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)
}

fn timestamp() -> String {
    iso8601(epoch_secs(SystemTime::now()))
}

const HEADER: &str = "{\"version\":1,\"state\":\"";

pub struct Run {
    lock: File,
    metadata: String,
    pub log: File,
}

impl Drop for Run {
    fn drop(&mut self) {
        // A concurrent fork can briefly hold a duplicate until exec. Close
        // alone would keep the directory locked across that window.
        let _ = self.lock.unlock();
    }
}

impl Run {
    pub fn start(dir: &Path, agent: &str, message: &str) -> io::Result<Self> {
        let lock = open_dir(dir)?;
        lock.try_lock().map_err(|e| match e {
            TryLockError::WouldBlock => {
                io::Error::new(io::ErrorKind::WouldBlock, "task directory in use")
            }
            TryLockError::Error(e) => e,
        })?;
        let root = pinned(&lock);
        for name in ["prompt.md", "log.txt", "status.json"] {
            match root.join(name).symlink_metadata() {
                Err(e) if e.kind() == io::ErrorKind::NotFound => (),
                Err(e) => return Err(e),
                Ok(_) => {
                    return Err(io::Error::new(
                        io::ErrorKind::AlreadyExists,
                        format!("{name} exists; use a fresh task directory"),
                    ))
                }
            }
        }
        create(&root.join("prompt.md"))?.write_all(message.as_bytes())?;
        let log = create(&root.join("log.txt"))?;
        let metadata = format!(
            r#""agent":{},"backend":"bubblewrap","dir":{},"pid":{},"startedAt":{}"#,
            quote(agent),
            quote(&dir.to_string_lossy()),
            std::process::id(),
            quote(&timestamp())
        );
        let run = Self {
            lock,
            metadata,
            log,
        };
        run.publish("starting", None, None, &[])?;
        Ok(run)
    }

    pub fn running(&self) -> io::Result<()> {
        self.publish("running", None, None, &[])
    }

    pub fn finish(&self, state: &State, error: Option<&str>, hints: &[String]) -> io::Result<()> {
        self.publish(state.as_str(), Some(state.exit_code()), error, hints)
    }

    fn publish(
        &self,
        state: &str,
        exit: Option<i32>,
        error: Option<&str>,
        hints: &[String],
    ) -> io::Result<()> {
        let root = pinned(&self.lock);
        let temp = root.join(format!(".status.{}.tmp", std::process::id()));
        let mut file = create(&temp)?;
        writeln!(
            file,
            r#"{HEADER}{state}",{},"finishedAt":{},"exitCode":{},"error":{},"hints":[{}]}}"#,
            self.metadata,
            exit.map_or_else(|| "null".into(), |_| quote(&timestamp())),
            exit.map_or_else(|| "null".into(), |code| code.to_string()),
            error.map_or_else(|| "null".into(), quote),
            hints.iter().map(|h| quote(h)).collect::<Vec<_>>().join(",")
        )?;
        fs::rename(temp, root.join("status.json"))
    }
}

/// Read just the versioned state prefix. Never follow a payload-supplied
/// symlink or block on a FIFO, and never signal a PID from this file.
pub fn status(dir: &Path) -> io::Result<String> {
    let lock = open_dir(dir)?;
    let state = read_state(&lock)?;
    if !matches!(state.as_str(), "starting" | "running") {
        return Ok(state);
    }
    match lock.try_lock_shared() {
        Err(TryLockError::WouldBlock) => Ok(state),
        Err(TryLockError::Error(e)) => Err(e),
        // The supervisor may have published its final state between the
        // first read and releasing the lock.
        Ok(()) => match read_state(&lock)?.as_str() {
            "starting" | "running" => Ok("lost".into()),
            terminal => Ok(terminal.into()),
        },
    }
}

fn read_state(lock: &File) -> io::Result<String> {
    let mut text = String::new();
    File::options()
        .read(true)
        .custom_flags(0o400000 | 0o4000) // Linux O_NOFOLLOW | O_NONBLOCK
        .open(pinned(lock).join("status.json"))?
        .take(65536)
        .read_to_string(&mut text)?;
    let invalid = || io::Error::new(io::ErrorKind::InvalidData, "invalid task status");
    let (state, _) = text
        .strip_prefix(HEADER)
        .and_then(|s| s.strip_suffix("}\n"))
        .and_then(|s| s.split_once("\",\"agent\":"))
        .ok_or_else(invalid)?;
    match state {
        "starting"
        | "running"
        | "completed"
        | "failed"
        | "timed-out"
        | "cancelled"
        | "infrastructure-error" => Ok(state.into()),
        _ => Err(invalid()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn task_refuses_links_in_reserved_files() {
        let temp =
            crate::once::TempRoot::create_under(&std::env::temp_dir().join("task-links")).unwrap();
        let target = temp.root.join("target");
        fs::write(&target, "untouched").unwrap();
        for name in ["prompt.md", "log.txt", "status.json"] {
            let link = temp.worktrees.join(name);
            std::os::unix::fs::symlink(&target, &link).unwrap();
            assert!(Run::start(&temp.worktrees, "pi", "test").is_err());
            assert!(status(&temp.worktrees).is_err());
            assert_eq!(fs::read_to_string(&target).unwrap(), "untouched");
            fs::remove_file(link).unwrap();
        }
        fs::remove_dir_all(temp.root).unwrap();
    }

    #[test]
    fn task_lock_liveness_and_publication() {
        let temp =
            crate::once::TempRoot::create_under(&std::env::temp_dir().join("task-lock")).unwrap();
        let dir = &temp.root;
        let run = Run::start(dir, "pi", "a\nb").unwrap();
        assert_eq!(status(dir).unwrap(), "starting");
        assert!(Run::start(dir, "pi", "other").is_err());
        run.running().unwrap();
        assert_eq!(status(dir).unwrap(), "running");
        drop(run);
        assert_eq!(status(dir).unwrap(), "lost");
        assert!(Run::start(dir, "pi", "other").is_err());
        assert_eq!(fs::read_to_string(dir.join("prompt.md")).unwrap(), "a\nb");
        let run = Run::start(&temp.worktrees, "pi", "x").unwrap();
        run.finish(&State::Failed, Some("a\"b"), &[]).unwrap();
        assert_eq!(status(&temp.worktrees).unwrap(), "failed");
        fs::remove_dir_all(dir).unwrap();
    }
}
