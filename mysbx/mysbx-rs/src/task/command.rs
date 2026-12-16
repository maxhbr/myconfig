// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

use super::{background, description, status, Run};
use crate::{bwrap::Payload, hints, merge, result::State, AgentSelection, Flags, RunMode};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

#[derive(Default)]
pub(crate) struct Options {
    dir: Option<String>,
    prompt: Option<String>,
    prompt_file: Option<String>,
    wait: bool,
}

const USAGE: &str = "usage: mysbx task [--wait] --dir DIR (--prompt TEXT | --prompt-file FILE) [--agent KIND] [--ro PATH]... [--timeout SECONDS] [--dry-run] [--verbose]\n       mysbx task --toml FILE\n       mysbx task status DIR";

fn usage() -> i32 {
    eprintln!("{USAGE}");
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

pub(super) const ONLY_BACKEND: &str = "bubblewrap";
pub(super) const MAX_TIMEOUT: u64 = u32::MAX as u64;

fn infrastructure(error: impl std::fmt::Display) -> i32 {
    hints::refuse(format_args!("task: {error}"), hints::INFRASTRUCTURE)
}

pub(crate) fn command(flags: Flags, args: &[String]) -> i32 {
    if matches!(args, [flag] if flag == "--help" || flag == "-h") && flags == Flags::default() {
        println!("{USAGE}");
        return 0;
    }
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
        || flags.timeout.is_some_and(|t| t > MAX_TIMEOUT)
    {
        return usage();
    }
    if flags.backend.as_deref().is_some_and(|b| b != ONLY_BACKEND) {
        return hints::refuse("task supports only bubblewrap", hints::BACKEND_UNKNOWN);
    }
    flags.backend = Some(ONLY_BACKEND.into());
    let Some(dir) = options.dir else {
        return usage();
    };
    if options.prompt.is_some() == options.prompt_file.is_some() {
        return usage();
    }
    let (home, cwd) = match (std::env::var_os("HOME"), std::env::current_dir()) {
        (Some(home), Ok(cwd)) => (PathBuf::from(home), cwd),
        (None, _) => return infrastructure("HOME is unset"),
        (Some(_), Err(e)) => {
            return infrastructure(format_args!("cannot determine the working directory: {e}"))
        }
    };
    // The output directory may not exist yet: the run creates it on
    // demand (task.md T2), after every refusal is checked.
    let output = match merge::resolve_cli_new_path(&dir, "--dir", &home, &cwd) {
        Ok(path) => path,
        Err(e) => return hints::refuse(e, hints::MOUNT_INVALID),
    };
    let detached = !options.wait && !flags.dry_run;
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
    let request = match Request::prepare(&mut flags, &output, &prompt, detached) {
        Ok(request) => request,
        Err(e) => return hints::refuse(e, hints::MOUNT_INVALID),
    };
    match handshake(&output, detached, None) {
        Ok(Some(code)) => return code,
        Ok(None) => {}
        Err(code) => return code,
    }
    crate::sandbox(flags, Payload::Command(Vec::new()), RunMode::Task(&request))
}

pub(crate) fn toml_command(flags: Flags, args: &[String]) -> i32 {
    let [file] = args else { return usage() };
    if flags != Flags::default() || file.is_empty() || file.starts_with('-') {
        return usage();
    }
    let home = match std::env::var_os("HOME") {
        Some(home) => home,
        None => return infrastructure("HOME is unset"),
    };
    let loaded = match description::Description::load(Path::new(file), Path::new(&home)) {
        Ok(loaded) => loaded,
        Err(description::LoadError::Schema(error)) => {
            diagnostic!("mysbx: {error}");
            return 2;
        }
        Err(description::LoadError::Runtime(error)) => return infrastructure(error),
    };
    let digest = loaded.digest();
    let description = loaded.description;
    let mut flags = Flags::default();
    flags.dry_run = description.dry_run;
    flags.verbose = description.verbose;
    flags.timeout = description.timeout;
    flags.backend = Some(ONLY_BACKEND.into());
    flags.agent = description.agent.map(AgentSelection::Kind);
    let output = Path::new(&description.dir);
    let detached = !description.wait && !description.dry_run;
    let request = match Request::from_resolved(
        &mut flags,
        output,
        description.ro,
        &loaded.prompt,
        detached,
    ) {
        Ok(request) => request,
        Err(e) => return hints::refuse(e, hints::MOUNT_INVALID),
    };
    match handshake(output, detached, Some(&digest)) {
        Ok(Some(code)) => return code,
        Ok(None) => {}
        Err(code) => return code,
    }
    crate::sandbox(flags, Payload::Command(Vec::new()), RunMode::Task(&request))
}

fn handshake(output: &Path, detached: bool, digest: Option<&str>) -> Result<Option<i32>, i32> {
    let marker = std::env::var_os(background::MARKER);
    if !detached {
        if digest.is_some() && marker.is_some() {
            return Err(infrastructure("task execution mode changed at startup"));
        }
        return Ok(None);
    }
    let Some(path) = output.to_str() else {
        return Err(infrastructure("--dir path must be UTF-8"));
    };
    match marker {
        Some(marker) if marker == path => {
            background::channel()
                .map_err(|e| infrastructure(format_args!("invalid supervisor socket: {e}")))?;
            if digest.is_some_and(|expected| {
                std::env::var(background::DIGEST).ok().as_deref() != Some(expected)
            }) {
                return Err(infrastructure(
                    "task description changed during startup; refusing to execute",
                ));
            }
        }
        Some(_) => return Err(infrastructure("task directory changed at startup")),
        None => {
            return background::launch(path, digest)
                .map(Some)
                .map_err(infrastructure);
        }
    }
    Ok(None)
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Request {
    pub dir: String,
    pub message: String,
    pub detached: bool,
}

fn resolve(path: &str, flag: &str) -> Result<std::path::PathBuf, String> {
    let home = std::env::var_os("HOME").ok_or("HOME is unset")?;
    let cwd = std::env::current_dir().map_err(|e| e.to_string())?;
    merge::resolve_cli_path(path, flag, Path::new(&home), &cwd).map_err(|e| e.to_string())
}

impl Request {
    fn prepare(
        flags: &mut Flags,
        dir: &Path,
        prompt: &str,
        detached: bool,
    ) -> Result<Self, String> {
        let mut inputs = Vec::with_capacity(flags.ro.len());
        for input in &flags.ro {
            let path = resolve(input, "--ro")?;
            inputs.push(path.to_str().ok_or("--ro path must be UTF-8")?.to_owned());
        }
        Self::from_resolved(flags, dir, inputs, prompt, detached)
    }

    pub(super) fn from_resolved(
        flags: &mut Flags,
        dir: &Path,
        inputs: Vec<String>,
        prompt: &str,
        detached: bool,
    ) -> Result<Self, String> {
        if !dir.is_dir() {
            if dir.exists() {
                return Err("--dir must name a directory".into());
            }
            // A dry run creates nothing (task.md T4): it refuses a
            // missing `--dir` instead of creating it, so the preview
            // shows only a directory that exists.
            if flags.dry_run {
                return Err("--dir must name an existing directory for a dry run".into());
            }
            // Every refusal is checked: create the output directory
            // on demand (task.md T2) so the operator can name the
            // directory the results belong in.
            std::fs::create_dir_all(dir)
                .map_err(|e| format!("cannot create --dir {}: {e}", dir.display()))?;
        }
        let dir_text = dir.to_str().ok_or("--dir path must be UTF-8")?;
        if let Some(protected) = crate::bwrap::check_dest(dir_text, false) {
            return Err(format!(
                "--dir {} is a protected sandbox path ({protected}); choose a directory outside it",
                dir.display()
            ));
        }
        let mut message = String::from("Complete the following task autonomously. Use tools and iterate as needed until you are satisfied. Verify your work and write the result in the current working directory. Leave prompt.md, log.txt and status.json alone.\n");
        for input in &inputs {
            if Path::new(input).starts_with(dir) || dir.starts_with(input) {
                return Err("--ro and --dir must not overlap".into());
            }
            message.push_str(&format!("Read-only input: {input:?}\n"));
        }
        message.push('\n');
        message.push_str(prompt);
        if message.len() >= 131072 {
            return Err("task message exceeds the Linux single-argument limit".into());
        }
        let dir = dir_text.to_owned();
        flags.ro = inputs;
        Ok(Self {
            dir,
            message,
            detached,
        })
    }

    pub(crate) fn start(&self, kind: &str) -> Result<Run, i32> {
        let run = Run::start(Path::new(&self.dir), kind, &self.message).map_err(infrastructure)?;
        if self.detached {
            if let Err(e) = background::redirect(&run.log) {
                return Err(run.failed(e.to_string()));
            }
        }
        Ok(run)
    }
}

impl Run {
    pub(crate) fn failed(&self, error: String) -> i32 {
        infrastructure(&error);
        self.record(State::InfrastructureError, Some(error))
    }

    pub(crate) fn execute(
        &self,
        mut cmd: Command,
        timeout: Option<u64>,
        detached: bool,
        teardown: impl FnOnce(),
    ) -> i32 {
        let outcome = (|| {
            cmd.stdin(Stdio::null())
                .stdout(self.log.try_clone()?)
                .stderr(self.log.try_clone()?);
            crate::wait_backend(
                cmd,
                timeout,
                Some(&|| {
                    self.running()?;
                    if detached {
                        background::acknowledge()?;
                    }
                    Ok(())
                }),
            )
        })();
        teardown();
        match outcome {
            Ok((state, _, _)) => self.record(state, None),
            Err(e) => self.failed(e.to_string()),
        }
    }

    fn record(&self, state: State, error: Option<String>) -> i32 {
        let ids = hints::take()
            .ids()
            .iter()
            .map(|id| id.to_string())
            .collect::<Vec<_>>();
        if let Err(e) = self.finish(&state, error.as_deref(), &ids) {
            return infrastructure(e);
        }
        state.exit_code()
    }
}
