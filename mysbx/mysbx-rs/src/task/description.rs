// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

use super::command::{MAX_TIMEOUT, ONLY_BACKEND};
use crate::config::valid_agent_kind;
use crate::toml::{self, Table, Value};
use std::fmt;
use std::os::unix::ffi::OsStrExt;
use std::path::{Component, Path, PathBuf};

#[cfg(test)]
use std::fs;

#[derive(Debug, PartialEq, Eq)]
pub(super) struct Description {
    pub agent: Option<String>,
    pub dir: String,
    pub ro: Vec<String>,
    pub prompt: Prompt,
    pub timeout: Option<u64>,
    pub wait: bool,
    pub dry_run: bool,
    pub verbose: bool,
    pub backend: Option<String>,
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum Prompt {
    Text(String),
    File(String),
}

fn string_value(value: &Value, key: &str) -> Result<String, String> {
    let value = value
        .as_str()
        .ok_or_else(|| format!("`{key}` must be a string"))?;
    if value.contains('\0') {
        return Err(format!("`{key}` must not contain NUL bytes"));
    }
    Ok(value.to_owned())
}

fn path(value: &Value, key: &str) -> Result<String, LoadError> {
    let value = string_value(value, key)?;
    if value.is_empty() {
        return Err(LoadError::Schema(format!(
            "`{key}` must be a nonempty path"
        )));
    }
    Ok(value)
}

fn string(table: &Table, key: &str) -> Result<Option<String>, LoadError> {
    table
        .get(key)
        .map(|value| string_value(value, key).map_err(LoadError::Schema))
        .transpose()
}

fn boolean(table: &Table, key: &str) -> Result<bool, LoadError> {
    table
        .get(key)
        .map(|value| {
            value
                .as_bool()
                .ok_or_else(|| LoadError::Schema(format!("`{key}` must be a boolean")))
        })
        .unwrap_or(Ok(false))
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum LoadError {
    Schema(String),
    Runtime(String),
}

impl fmt::Display for LoadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Schema(message) | Self::Runtime(message) => f.write_str(message),
        }
    }
}

// Parse validation defaults to Schema; filesystem and mount refusals use Runtime.
impl From<String> for LoadError {
    fn from(message: String) -> Self {
        Self::Schema(message)
    }
}

impl From<&str> for LoadError {
    fn from(message: &str) -> Self {
        Self::Schema(message.to_owned())
    }
}

pub(super) struct Loaded {
    pub description: Description,
    pub file: PathBuf,
    pub text: String,
    pub prompt: String,
    pub prompt_file: Option<PathBuf>,
}

impl Loaded {
    pub(super) fn digest(&self) -> String {
        fn field(buffer: &mut Vec<u8>, bytes: &[u8]) {
            buffer.extend_from_slice(&(bytes.len() as u64).to_be_bytes());
            buffer.extend_from_slice(bytes);
        }
        let mut buffer = Vec::new();
        field(&mut buffer, b"mysbx-task-description-v1");
        field(&mut buffer, self.text.as_bytes());
        field(&mut buffer, self.file.as_os_str().as_bytes());
        field(&mut buffer, self.description.dir.as_bytes());
        field(
            &mut buffer,
            &(self.description.ro.len() as u64).to_be_bytes(),
        );
        for input in &self.description.ro {
            field(&mut buffer, input.as_bytes());
        }
        match &self.prompt_file {
            Some(path) => {
                field(&mut buffer, b"prompt-file");
                field(&mut buffer, path.as_os_str().as_bytes());
            }
            None => field(&mut buffer, b"prompt"),
        }
        field(&mut buffer, self.prompt.as_bytes());
        crate::sha256::sha256_hex(&buffer)
    }
}

fn read_regular(path: &Path, key: &str, limit: usize) -> Result<String, String> {
    use std::io::Read;
    use std::os::unix::fs::OpenOptionsExt;
    let file = std::fs::File::options()
        .read(true)
        .custom_flags(0o400000 | 0o4000) // Linux O_NOFOLLOW | O_NONBLOCK
        .open(path)
        .map_err(|e| format!("`{key}`: {}: {e}", path.display()))?;
    if !file.metadata().map(|m| m.is_file()).unwrap_or(false) {
        return Err(format!("`{key}` must name a regular file"));
    }
    let mut text = String::new();
    file.take(limit as u64 + 1)
        .read_to_string(&mut text)
        .map_err(|e| format!("`{key}`: {}: {e}", path.display()))?;
    if text.len() > limit {
        return Err(format!("`{key}` exceeds {limit} bytes"));
    }
    if text.contains('\0') {
        return Err(format!("`{key}` must not contain NUL bytes"));
    }
    Ok(text)
}

fn display_path(path: &Path) -> Result<String, String> {
    path.to_str()
        .map(str::to_owned)
        .ok_or_else(|| format!("{}: path must be UTF-8", path.display()))
}

fn guard_text(path: &Path) -> Option<String> {
    path.to_str().map(str::to_owned)
}
fn contained(base: &Path, raw: &str, key: &str) -> Result<PathBuf, LoadError> {
    let relative = Path::new(raw);
    if relative.is_absolute()
        || raw.starts_with('~')
        || relative
            .components()
            .any(|c| !matches!(c, Component::Normal(_) | Component::CurDir))
    {
        return Err(format!("`{key}` must be a relative path inside the task bundle").into());
    }
    let resolved = base.join(relative);
    let canonical = std::fs::canonicalize(&resolved)
        .map_err(|e| LoadError::Runtime(format!("`{key}`: {}: {e}", resolved.display())))?;
    if !canonical.starts_with(base) {
        return Err(LoadError::Runtime(format!(
            "`{key}` must resolve inside the task bundle"
        )));
    }
    Ok(canonical)
}

/// The validated but not yet created output directory: the deepest
/// existing component, canonicalized, plus the components to create
/// on demand. Every existing component is resolved and checked against
/// the bundle BEFORE anything is created, so a symlink planted along
/// the way cannot redirect creation out of the bundle.
struct DirPlan {
    existing: PathBuf,
    missing: Vec<std::ffi::OsString>,
}

impl DirPlan {
    /// The path the directory will have once created: the canonical
    /// prefix plus the missing components, all normal names.
    fn path(&self) -> PathBuf {
        self.missing
            .iter()
            .fold(self.existing.clone(), |mut path, name| {
                path.push(name);
                path
            })
    }

    fn create(&self, base: &Path) -> Result<PathBuf, LoadError> {
        let mut current = self.existing.clone();
        for name in &self.missing {
            current.push(name);
            std::fs::create_dir(&current).map_err(|e| {
                LoadError::Runtime(format!("`dir`: cannot create {}: {e}", current.display()))
            })?;
            // Re-resolve every created level: a component swapped
            // for a symlink in the gap must not place the new
            // directory outside the bundle.
            current = std::fs::canonicalize(&current)
                .map_err(|e| LoadError::Runtime(format!("`dir`: {}: {e}", current.display())))?;
            if !current.starts_with(base) {
                return Err(LoadError::Runtime(
                    "`dir` must resolve inside the task bundle".into(),
                ));
            }
        }
        Ok(current)
    }
}

fn plan_dir(base: &Path, raw: &str) -> Result<DirPlan, LoadError> {
    let relative = Path::new(raw);
    if relative.is_absolute()
        || raw.starts_with('~')
        || relative
            .components()
            .any(|c| !matches!(c, Component::Normal(_) | Component::CurDir))
    {
        return Err("`dir` must be a relative path inside the task bundle".into());
    }
    let mut existing = base.to_path_buf();
    let mut missing = Vec::new();
    for component in relative.components() {
        let Component::Normal(name) = component else {
            continue;
        };
        if !missing.is_empty() {
            missing.push(name.to_owned());
            continue;
        }
        existing.push(name);
        match std::fs::canonicalize(&existing) {
            Ok(canonical) => {
                if !canonical.starts_with(base) {
                    return Err(LoadError::Runtime(
                        "`dir` must resolve inside the task bundle".into(),
                    ));
                }
                existing = canonical;
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
                missing.push(name.to_owned());
                existing.pop();
            }
            Err(e) => {
                return Err(LoadError::Runtime(format!(
                    "`dir`: {}: {e}",
                    existing.display()
                )));
            }
        }
    }
    if !existing.is_dir() {
        return Err(LoadError::Runtime("`dir` must name a directory".into()));
    }
    if missing.is_empty() && existing == base {
        return Err(LoadError::Schema(
            "`dir` must not be the task bundle root".into(),
        ));
    }
    Ok(DirPlan { existing, missing })
}

impl Description {
    pub(super) fn load(file: &Path, home: &Path) -> Result<Loaded, LoadError> {
        let file = std::fs::canonicalize(file)
            .map_err(|e| LoadError::Runtime(format!("{}: {e}", file.display())))?;
        let text = read_regular(&file, "task description", 131072).map_err(LoadError::Runtime)?;
        let mut description = Self::parse(&text).map_err(|e| match e {
            LoadError::Schema(message) => {
                LoadError::Schema(format!("{}: {message}", file.display()))
            }
            error => error,
        })?;
        let base = file
            .parent()
            .ok_or_else(|| LoadError::Runtime("task description has no parent directory".into()))?;
        // Plan the output directory without creating it: a later
        // refusal — a missing input, an unreadable prompt — must not
        // leave a directory behind.
        let plan = plan_dir(base, &description.dir)?;
        let planned = plan.path();
        if let Some(protected) = crate::bwrap::check_dest(&planned.to_string_lossy(), false) {
            return Err(LoadError::Runtime(format!(
                "`dir` {} is a protected sandbox path ({protected}); choose a directory outside it",
                planned.display()
            )));
        }
        let mut ro = Vec::with_capacity(description.ro.len());
        for (i, raw) in description.ro.iter().enumerate() {
            let key = format!("ro[{i}]");
            let path = contained(base, raw, &key)?;
            let path_text = display_path(&path).map_err(LoadError::Runtime)?;
            crate::merge::resolve_cli_path(&path_text, &key, home, base)
                .map_err(|e| LoadError::Runtime(e.to_string()))?;
            if path.starts_with(&planned) || planned.starts_with(&path) {
                return Err(LoadError::Runtime(format!(
                    "`{key}` and `dir` must not overlap"
                )));
            }
            ro.push(path_text);
        }
        description.ro = ro;
        let (prompt, prompt_file) = match description.prompt {
            Prompt::Text(ref text) => (text.clone(), None),
            Prompt::File(ref raw) => {
                let path = contained(base, raw, "prompt-file")?;
                (
                    read_regular(&path, "prompt-file", 131072).map_err(LoadError::Runtime)?,
                    Some(path),
                )
            }
        };
        if prompt.trim().is_empty() || prompt.len() >= 131072 {
            return Err(LoadError::Schema(
                "task prompt must be nonempty and fit in one Linux argument".into(),
            ));
        }
        // Everything else validated: create the declared output
        // directory on demand — never for a dry run, which must not
        // create task files and refuses a missing `dir` instead. The
        // home guard then runs on a path that exists: the created
        // directory, or (a dry run) the deepest existing component
        // of the plan — the missing remainder is literal names under
        // it, so the guard's answer is the same.
        if description.dry_run && !plan.missing.is_empty() {
            return Err(LoadError::Runtime(
                "`dir` must name an existing directory for a dry run".into(),
            ));
        }
        let (dir, guard_path) = if description.dry_run {
            (planned, plan.existing.clone())
        } else {
            let dir = plan.create(base)?;
            (dir.clone(), dir)
        };
        let dir_text = display_path(&dir).map_err(LoadError::Runtime)?;
        let guard = guard_text(&guard_path).unwrap_or_else(|| dir_text.clone());
        crate::merge::resolve_cli_path(&guard, "dir", home, base)
            .map_err(|e| LoadError::Runtime(e.to_string()))?;
        description.dir = dir_text;
        description.prompt = Prompt::Text(prompt.clone());
        Ok(Loaded {
            description,
            file,
            text,
            prompt,
            prompt_file,
        })
    }

    pub(super) fn parse(text: &str) -> Result<Self, LoadError> {
        let table = toml::parse(text).map_err(|e| LoadError::Schema(e.to_string()))?;
        for key in table.keys() {
            if !matches!(
                key.as_str(),
                "agent"
                    | "dir"
                    | "ro"
                    | "prompt"
                    | "prompt-file"
                    | "timeout"
                    | "wait"
                    | "dry-run"
                    | "verbose"
                    | "backend"
            ) {
                return Err(format!("unknown task key `{key}`").into());
            }
        }
        let dir = path(table.get("dir").ok_or("missing required key `dir`")?, "dir")?;
        let ro = table
            .get("ro")
            .map(|value| {
                value
                    .as_array()
                    .ok_or("`ro` must be an array of strings")?
                    .iter()
                    .enumerate()
                    .map(|(i, value)| path(value, &format!("ro[{i}]")))
                    .collect::<Result<Vec<_>, _>>()
            })
            .transpose()?
            .unwrap_or_default();
        let agent = string(&table, "agent")?;
        if let Some(agent) = &agent {
            if !valid_agent_kind(agent) {
                return Err(format!("invalid agent kind `{agent}`").into());
            }
        }
        let prompt = match (table.get("prompt"), table.get("prompt-file")) {
            (None, None) => return Err("one of `prompt` or `prompt-file` is required".into()),
            (Some(_), Some(_)) => return Err("`prompt` and `prompt-file` are exclusive".into()),
            (Some(value), None) => Prompt::Text(string_value(value, "prompt")?),
            (None, Some(value)) => Prompt::File(path(value, "prompt-file")?),
        };
        if let Prompt::Text(prompt) = &prompt {
            if prompt.trim().is_empty() {
                return Err("prompt must be nonempty".into());
            }
        }
        let timeout = table
            .get("timeout")
            .map(|value| {
                value
                    .as_integer()
                    .filter(|&seconds| (1..=MAX_TIMEOUT as i64).contains(&seconds))
                    .map(|seconds| seconds as u64)
                    .ok_or_else(|| {
                        LoadError::Schema(format!(
                            "`timeout` must be an integer between 1 and {MAX_TIMEOUT}"
                        ))
                    })
            })
            .transpose()?;
        let backend = string(&table, "backend")?;
        if backend
            .as_deref()
            .is_some_and(|backend| backend != ONLY_BACKEND)
        {
            return Err(LoadError::Runtime("task supports only bubblewrap".into()));
        }
        Ok(Self {
            agent,
            dir,
            ro,
            prompt,
            timeout,
            wait: boolean(&table, "wait")?,
            dry_run: boolean(&table, "dry-run")?,
            verbose: boolean(&table, "verbose")?,
            backend,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const FULL: &str = r#"
        agent = "pi"
        dir = "output"
        ro = ["inputs", "manuals/guide.txt"]
        prompt = "Review the repository."
        timeout = 3600
        wait = true
        dry-run = true
        verbose = true
        backend = "bubblewrap"
    "#;

    #[test]
    fn complete_description_parses() {
        assert_eq!(
            Description::parse(FULL).unwrap(),
            Description {
                agent: Some("pi".into()),
                dir: "output".into(),
                ro: vec!["inputs".into(), "manuals/guide.txt".into()],
                prompt: Prompt::Text("Review the repository.".into()),
                timeout: Some(3600),
                wait: true,
                dry_run: true,
                verbose: true,
                backend: Some("bubblewrap".into()),
            }
        );
    }

    fn bundle(name: &str) -> PathBuf {
        use std::os::unix::fs::PermissionsExt;
        // The bundle holds a task `dir`, so the fixture root must
        // dodge the protected host paths (`/tmp` among them) exactly
        // like a real task directory (task.rs uses the same roots).
        let mut roots = Vec::new();
        if let Ok(dir) = std::env::var("CARGO_TARGET_TMPDIR") {
            roots.push(PathBuf::from(dir));
        }
        roots.extend(["/var/tmp", "/build"].iter().map(PathBuf::from));
        if let Some(home) = std::env::var_os("HOME") {
            roots.push(PathBuf::from(home));
        }
        let name = format!("mysbx-description-{}-{name}", std::process::id());
        let base = roots
            .iter()
            .filter(|root| crate::bwrap::check_dest(&root.to_string_lossy(), false).is_none())
            .map(|root| root.join(&name))
            .find(|base| {
                let _ = fs::remove_dir_all(base);
                fs::create_dir_all(base.join("bundle/inputs")).is_ok()
                    && fs::create_dir_all(base.join("bundle/output")).is_ok()
            })
            .unwrap_or_else(|| panic!("no writable non-protected fixture root for {name}"));
        fs::write(base.join("bundle/instructions.md"), "Review the change.").unwrap();
        fs::set_permissions(&base, fs::Permissions::from_mode(0o700)).unwrap();
        base
    }

    fn load_err(file: &Path, home: &Path) -> LoadError {
        match Description::load(file, home) {
            Err(error) => error,
            Ok(_) => panic!("description unexpectedly loaded"),
        }
    }

    #[test]
    fn missing_output_directory_is_created_on_demand() {
        let base = bundle("create-on-demand");
        let file = base.join("bundle/task.toml");
        fs::write(
            &file,
            "dir = 'results/2026/report'\nro = ['inputs']\nprompt = 'x'\n",
        )
        .unwrap();
        let home = base.join("other-home");
        fs::create_dir(&home).unwrap();
        let loaded = Description::load(&file, &home).unwrap();
        let dir = base.join("bundle/results/2026/report");
        assert!(dir.is_dir());
        assert_eq!(loaded.description.dir, dir.to_str().unwrap());
        assert_eq!(
            loaded.description.ro,
            [base.join("bundle/inputs").to_str().unwrap()]
        );
        // A reuse of the now-existing directory plans as itself.
        assert_eq!(
            Description::load(&file, &home).unwrap().description.dir,
            dir.to_str().unwrap()
        );
        let _ = fs::remove_dir_all(base);
    }

    #[test]
    fn a_refusal_before_creation_leaves_no_output_directory() {
        let base = bundle("create-refusals");
        let bundle_dir = base.join("bundle");
        let file = bundle_dir.join("task.toml");
        let home = base.join("other-home");
        fs::create_dir(&home).unwrap();
        for (text, schema) in [
            (
                "dir = 'out/deeper'\nro = ['missing-input']\nprompt = 'x'\n",
                false,
            ),
            (
                "dir = 'out/deeper'\nro = ['inputs/..']\nprompt = 'x'\n",
                true,
            ),
            ("dir = 'out/deeper'\nprompt-file = 'missing.md'\n", false),
            ("dir = 'out/deeper'\nprompt-file = 'inputs'\n", false),
            ("dir = 'instructions.md/out'\nprompt = 'x'\n", false),
        ] {
            fs::write(&file, text).unwrap();
            let error = load_err(&file, &home);
            assert_eq!(matches!(error, LoadError::Schema(_)), schema, "{text}");
            assert!(!bundle_dir.join("out").exists(), "{text}");
        }
        let _ = fs::remove_dir_all(base);
    }

    #[test]
    fn creation_refuses_symlinks_and_files_in_the_path() {
        use std::os::unix::fs::symlink;
        let base = bundle("create-symlink");
        let bundle_dir = base.join("bundle");
        let file = bundle_dir.join("task.toml");
        let home = base.join("other-home");
        fs::create_dir(&home).unwrap();
        let outside = base.join("outside");
        fs::create_dir(&outside).unwrap();
        // A symlinked existing component: the plan resolves it, sees
        // the escape and refuses before anything is created.
        symlink(&outside, bundle_dir.join("link")).unwrap();
        fs::write(&file, "dir = 'link/out'\nprompt = 'x'\n").unwrap();
        assert!(Description::load(&file, &home).is_err());
        assert!(!outside.join("out").exists());
        // An existing regular file as a component: the plan resolves
        // it, `is_dir` fails, the refusal names a directory.
        fs::write(&file, "dir = 'instructions.md/out'\nprompt = 'x'\n").unwrap();
        assert!(Description::load(&file, &home).is_err());
        // A dry run refuses a missing `dir` (it must not create it)
        // but plans an existing one fine.
        fs::remove_file(bundle_dir.join("link")).unwrap();
        fs::write(
            &file,
            "dir = 'planned/deep'\ndry-run = true\nprompt = 'x'\n",
        )
        .unwrap();
        assert!(Description::load(&file, &home).is_err());
        assert!(!bundle_dir.join("planned").exists());
        fs::write(&file, "dir = 'output'\ndry-run = true\nprompt = 'x'\n").unwrap();
        assert!(Description::load(&file, &home).is_ok());
        let _ = fs::remove_dir_all(base);
    }

    #[test]
    fn paths_resolve_within_the_bundle_and_survive_relocation() {
        let base = bundle("relative");
        let file = base.join("bundle/task.toml");
        fs::write(
            &file,
            "dir = 'output'\nro = ['inputs']\nprompt-file = 'instructions.md'\n",
        )
        .unwrap();
        let home = base.join("other-home");
        fs::create_dir(&home).unwrap();
        let before = Description::load(&file, &home).unwrap();
        assert_eq!(
            before.description.dir,
            base.join("bundle/output").to_str().unwrap()
        );
        assert_eq!(
            before.description.ro,
            [base.join("bundle/inputs").to_str().unwrap()]
        );
        assert_eq!(before.prompt, "Review the change.");
        assert_eq!(
            before.description.prompt,
            Prompt::Text(before.prompt.clone())
        );
        let moved = base.join("moved");
        fs::rename(base.join("bundle"), &moved).unwrap();
        let after = Description::load(&moved.join("task.toml"), &home).unwrap();
        assert_eq!(
            after.description.dir,
            moved.join("output").to_str().unwrap()
        );
        assert_eq!(after.description.prompt, Prompt::Text(after.prompt.clone()));
        let _ = fs::remove_dir_all(base);
    }

    #[test]
    fn description_paths_cannot_escape_or_name_special_files() {
        use std::os::unix::fs::symlink;
        let base = bundle("containment");
        let bundle = base.join("bundle");
        let file = bundle.join("task.toml");
        let home = base.join("other-home");
        fs::create_dir(&home).unwrap();
        let outside = base.join("outside");
        fs::create_dir(&outside).unwrap();
        symlink(&outside, bundle.join("escape")).unwrap();
        let inputs = [
            "dir",
            "ro = ['../outside']",
            "ro = ['/etc']",
            "ro = ['~/etc']",
            "ro = ['escape']",
            "prompt-file = '../outside/x'",
        ];
        for line in inputs {
            let text = if line == "dir" {
                "dir = 'escape'\nprompt = 'x'"
            } else {
                "dir = 'output'\nprompt = 'x'\n"
            };
            fs::write(
                &file,
                if line == "dir" {
                    text.into()
                } else {
                    format!("{text}{line}")
                },
            )
            .unwrap();
            assert!(Description::load(&file, &home).is_err(), "{line}");
        }
        for line in [
            "dir = '.'",
            "dir = 'instructions.md'",
            "dir = 'output'\nprompt-file = 'inputs'",
            "dir = 'output'\nro = ['escape/missing']",
        ] {
            fs::write(&file, format!("{line}\nprompt = 'x'\n")).unwrap();
            assert!(Description::load(&file, &home).is_err(), "{line}");
        }
        let _ = fs::remove_dir_all(base);
    }

    #[test]
    fn boundary_values_and_inline_prompt_parse() {
        let description = Description::parse(
            "dir = 'output'\nprompt = \"a\\nb\"\nagent = 'abcdefghijklmnopqrstuvwxyz012345'\ntimeout = 4294967295",
        )
        .unwrap();
        assert_eq!(description.timeout, Some(4294967295));
        assert_eq!(description.prompt, Prompt::Text("a\nb".into()));
        assert_eq!(description.agent.as_deref().map(str::len), Some(32));
        assert!(Description::parse(
            "dir = 'output'\nprompt = 'x'\nagent = 'abcdefghijklmnopqrstuvwxyz0123456'"
        )
        .is_err());
    }

    #[test]
    fn digest_covers_description_paths_and_prompt_content() {
        let base = bundle("digest");
        let file = base.join("bundle/task.toml");
        fs::write(&file, "dir = 'output'\nprompt-file = 'instructions.md'\n").unwrap();
        let home = base.join("home");
        fs::create_dir(&home).unwrap();
        let digest = Description::load(&file, &home).unwrap().digest();
        assert_eq!(digest.len(), 64);
        fs::write(base.join("bundle/instructions.md"), "changed").unwrap();
        assert_ne!(Description::load(&file, &home).unwrap().digest(), digest);
        fs::write(base.join("bundle/instructions.md"), "Review the change.").unwrap();
        let moved = base.join("other");
        fs::rename(base.join("bundle"), &moved).unwrap();
        assert_ne!(
            Description::load(&moved.join("task.toml"), &home)
                .unwrap()
                .digest(),
            digest
        );
        fs::remove_dir_all(base).unwrap();
    }

    #[test]
    fn optional_fields_default() {
        assert_eq!(
            Description::parse(
                r#"dir = "output"
                prompt-file = "instructions.md""#
            )
            .unwrap(),
            Description {
                agent: None,
                dir: "output".into(),
                ro: vec![],
                prompt: Prompt::File("instructions.md".into()),
                timeout: None,
                wait: false,
                dry_run: false,
                verbose: false,
                backend: None,
            }
        );
    }

    #[test]
    fn invalid_descriptions_are_refused() {
        for text in [
            r#"dir = "out"
                prompt = "review"
                command = "sh""#,
            "dir = \"out\"\nprompt = \"review\"\n[env]\nA = \"B\"",
            r#"dir = "out"
                prompt = "review"
                timeout = 0"#,
            r#"dir = "out"
                prompt = "review"
                timeout = -1"#,
            r#"dir = "out"
                prompt = "review"
                timeout = 4294967296"#,
            r#"dir = "out"
                prompt = "review"
                timeout = 2.5"#,
            r#"dir = "out"
                prompt = "review"
                wait = "yes""#,
            r#"dir = "out"
                prompt = "review"
                ro = "inputs""#,
            r#"dir = "out"
                prompt = "review"
                ro = ["inputs", 1]"#,
            r#"dir = "out"
                prompt = "review"
                agent = "Unknown!""#,
            r#"dir = "out"
                prompt = "review"
                backend = "krun""#,
            r#"dir = "out"
                prompt = "   ""#,
            r#"dir = "out"
                prompt = "review"
                prompt-file = "review.md""#,
            "dir = \"out\"\nwait = false\nwait = true\nprompt = \"review\"",
            "\"\"\"unterminated",
            "dir = \"out\"\nprompt = { a = \"b\" }",
            "dir = \"out\"\nprompt = \"review\"\ndry-run = \"yes\"",
            "dir = \"out\"\nprompt = \"review\"\nverbose = 1",
            "dir = \"out\"\nprompt-file = \"\"",
            "dir = \"out\"\nprompt = \"review\"\nro = [\"inputs\", \"\"]",
            "dir = \"out\\u0000bad\"\nprompt = \"review\"",
            "dir = \"out\"\nprompt = \"review\\u0000bad\"",
            r#"dir = "out""#,
            r#"prompt = "review""#,
            r#"dir = ""
                prompt = "review""#,
        ] {
            assert!(Description::parse(text).is_err(), "{text}");
        }
    }
}
