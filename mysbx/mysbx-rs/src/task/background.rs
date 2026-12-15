// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT
//! Host-side re-exec. The child owns validation, the once root and all
//! three files. The launcher never decides success from a writable file.

use std::fs::File;
use std::io::{self, Read, Write};
use std::os::fd::{AsFd, AsRawFd, OwnedFd};
use std::os::unix::net::UnixStream;
use std::os::unix::process::CommandExt;
use std::process::Command;

pub(super) const MARKER: &str = "MYSBX_TASK_DIR";
pub(super) const DIGEST: &str = "MYSBX_TASK_DIGEST";

pub(super) fn launch(dir: &str, digest: Option<&str>) -> io::Result<i32> {
    // Give the headless supervisor a private acknowledgement socket on
    // stdin. Neither the backend nor the broker inherits this descriptor.
    let (mut caller, supervisor) = UnixStream::pair()?;
    caller.shutdown(std::net::Shutdown::Write)?;
    let mut command = Command::new(std::env::current_exe()?);
    command
        .args(std::env::args_os().skip(1))
        .env(MARKER, dir)
        .stdout(io::stderr().as_fd().try_clone_to_owned()?)
        .stdin(OwnedFd::from(supervisor));
    if let Some(digest) = digest {
        command.env(DIGEST, digest);
    } else {
        command.env_remove(DIGEST);
    }
    // SAFETY: setsid is async-signal-safe; no allocation in the child.
    unsafe {
        command.pre_exec(|| {
            if crate::libc_setsid() < 0 {
                return Err(io::Error::last_os_error());
            }
            Ok(())
        });
    }
    let mut child = command.spawn()?;
    drop(command);
    let mut ack = [0];
    if caller.read_exact(&mut ack).is_ok() && ack == [1] {
        println!("{dir}/status.json");
        return Ok(0);
    }
    let exit = child.wait()?;
    diagnostic!("mysbx task: startup failed; check {dir}/log.txt if created");
    Ok(if exit.code() == Some(2) {
        2
    } else {
        crate::EXIT_INFRASTRUCTURE
    })
}

pub(super) fn redirect(log: &File) -> io::Result<()> {
    extern "C" {
        fn dup2(oldfd: i32, newfd: i32) -> i32;
    }
    for fd in [1, 2] {
        // SAFETY: log stays open; only the supervisor's own stdio changes.
        if unsafe { dup2(log.as_raw_fd(), fd) } == -1 {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}

pub(super) fn channel() -> io::Result<UnixStream> {
    let socket = UnixStream::from(io::stdin().as_fd().try_clone_to_owned()?);
    socket.peer_addr()?;
    Ok(socket)
}

pub(super) fn acknowledge() -> io::Result<()> {
    channel()?.write_all(&[1])
}
