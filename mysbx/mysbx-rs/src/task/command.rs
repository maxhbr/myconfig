// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

use super::{status, Run};
use crate::{bwrap::Payload, hints, merge, result::State, AgentSelection, Flags, RunMode};
use std::path::Path;
use std::process::{Command, Stdio};

#[derive(Default)]
pub(crate) struct Options {
    dir: Option<String>,
    prompt: Option<String>,
    prompt_file: Option<String>,
    wait: bool,
}

fn usage() -> i32 {
    eprintln!("usage: mysbx task --wait --dir DIR (--prompt TEXT | --prompt-file FILE) [--agent KIND] [--ro PATH]... [--timeout SECONDS] [--dry-run] [--verbose]\n       mysbx task status DIR");
    2
}

impl Options {
    pub(crate) fn consume<'a>(
        &mut self,
        flag: &str,
        tail: &'a [String],
    ) -> Result<Option<&'a [String]>, i32> {
        let slot = match flag {
            "--dir" => &mut self.dir,
            "--prompt" => &mut self.prompt,
            "--prompt-file" => &mut self.prompt_file,
            "--wait" if self.wait => return Err(usage()),
            "--wait" => {
                self.wait = true;
                return Ok(Some(tail));
            }
            _ => return Ok(None),
        };
        let (value, rest) = tail.split_first().ok_or_else(usage)?;
        if slot.is_some() || value.is_empty() {
            return Err(usage());
        }
        *slot = Some(value.clone());
        Ok(Some(rest))
    }
}

fn infrastructure(error: impl std::fmt::Display) -> i32 {
    hints::refuse(format_args!("task: {error}"), hints::INFRASTRUCTURE)
}

pub(crate) fn command(flags: Flags, args: &[String]) -> i32 {
    if let [verb, dir] = args {
        if verb == "status" && flags == Flags::default() {
            return match status(Path::new(dir)) {
                Ok(state) => {
                    println!("{state}");
                    0
                }
                Err(e) => infrastructure(e),
            };
        }
    }
    let mut options = Options::default();
    let (mut flags, _, rest) = match crate::split_flags(args, flags, Some(&mut options)) {
        Ok(parsed) => parsed,
        Err(code) => return code,
    };
    if !rest.is_empty()
        || !options.wait
        || flags.multiplexer.is_some()
        || matches!(flags.agent, Some(AgentSelection::None))
        || !flags.rw.is_empty()
        || flags.result
        || flags.session.is_some()
        || flags.config.is_some()
        || flags.sidecar.is_some()
        || flags.accept_repo_config
        || flags.detach
        || flags.detachable
        || flags.timeout.is_some_and(|t| t > u32::MAX as u64)
    {
        return usage();
    }
    if flags.backend.as_deref().is_some_and(|b| b != "bubblewrap") {
        return hints::refuse("task supports only bubblewrap", hints::BACKEND_UNKNOWN);
    }
    flags.backend = Some("bubblewrap".into());
    let Some(dir) = options.dir else {
        return usage();
    };
    let prompt = match (options.prompt, options.prompt_file) {
        (Some(text), None) => text,
        (None, Some(path)) => match std::fs::read_to_string(&path) {
            Ok(text) => text,
            Err(e) => return infrastructure(format_args!("{path}: {e}")),
        },
        _ => return usage(),
    };
    if prompt.trim().is_empty() || prompt.contains('\0') {
        return usage();
    }
    let request = match Request::prepare(&mut flags, &dir, &prompt) {
        Ok(request) => request,
        Err(e) => return hints::refuse(e, hints::MOUNT_INVALID),
    };
    crate::sandbox(flags, Payload::Command(Vec::new()), RunMode::Task(&request))
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Request {
    pub dir: String,
    pub message: String,
}

impl Request {
    fn prepare(flags: &mut Flags, dir: &str, prompt: &str) -> Result<Self, String> {
        let home = std::env::var_os("HOME").ok_or("HOME is unset")?;
        let cwd = std::env::current_dir().map_err(|e| e.to_string())?;
        let resolve = |path: &str, flag: &str| {
            merge::resolve_cli_path(path, flag, Path::new(&home), &cwd).map_err(|e| e.to_string())
        };
        let dir = resolve(dir, "--dir")?;
        if !dir.is_dir() {
            return Err("--dir must name a directory".into());
        }
        let mut message = String::from("Complete the following task autonomously. Use tools and iterate as needed until you are satisfied. Verify your work and write the result in the current working directory. Leave prompt.md, log.txt and status.json alone.\n");
        for input in &mut flags.ro {
            let path = resolve(input, "--ro")?;
            if path.starts_with(&dir) || dir.starts_with(&path) {
                return Err("--ro and --dir must not overlap".into());
            }
            *input = path.to_str().ok_or("--ro path must be UTF-8")?.to_owned();
            message.push_str(&format!("Read-only input: {input:?}\n"));
        }
        message.push('\n');
        message.push_str(prompt);
        if message.len() >= 131072 {
            return Err("task message exceeds the Linux single-argument limit".into());
        }
        let dir = dir.to_str().ok_or("--dir path must be UTF-8")?.to_owned();
        flags.rw.push(dir.clone());
        Ok(Self { dir, message })
    }

    pub(crate) fn execute(&self, mut cmd: Command, kind: &str, timeout: Option<u64>) -> i32 {
        let run = match Run::start(Path::new(&self.dir), kind, &self.message) {
            Ok(run) => run,
            Err(e) => return infrastructure(e),
        };
        let outcome = (|| {
            cmd.stdin(Stdio::null())
                .stdout(run.log.try_clone()?)
                .stderr(run.log.try_clone()?);
            crate::wait_backend(cmd, timeout, Some(&|| run.running()))
        })();
        let (state, error) = match outcome {
            Ok((state, _, _)) => (state, None),
            Err(e) => {
                infrastructure(&e);
                (State::InfrastructureError, Some(e.to_string()))
            }
        };
        let ids = hints::take()
            .ids()
            .iter()
            .map(|id| id.to_string())
            .collect::<Vec<_>>();
        if let Err(e) = run.finish(&state, error.as_deref(), &ids) {
            return infrastructure(e);
        }
        state.exit_code()
    }
}
