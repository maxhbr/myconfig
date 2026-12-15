// Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
// SPDX-License-Identifier: MIT

use super::command::{MAX_TIMEOUT, ONLY_BACKEND};
use crate::config::valid_agent_kind;
use crate::toml::{self, Table, Value};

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

fn path(value: &Value, key: &str) -> Result<String, String> {
    let value = string_value(value, key)?;
    if value.is_empty() {
        return Err(format!("`{key}` must be a nonempty path"));
    }
    Ok(value)
}

fn string(table: &Table, key: &str) -> Result<Option<String>, String> {
    table
        .get(key)
        .map(|value| string_value(value, key))
        .transpose()
}

fn boolean(table: &Table, key: &str) -> Result<bool, String> {
    table
        .get(key)
        .map(|value| {
            value
                .as_bool()
                .ok_or_else(|| format!("`{key}` must be a boolean"))
        })
        .unwrap_or(Ok(false))
}

impl Description {
    pub(super) fn parse(text: &str) -> Result<Self, String> {
        let table = toml::parse(text).map_err(|e| e.to_string())?;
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
                return Err(format!("unknown task key `{key}`"));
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
                return Err(format!("invalid agent kind `{agent}`"));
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
                        format!("`timeout` must be an integer between 1 and {MAX_TIMEOUT}")
                    })
            })
            .transpose()?;
        let backend = string(&table, "backend")?;
        if backend
            .as_deref()
            .is_some_and(|backend| backend != ONLY_BACKEND)
        {
            return Err("task supports only bubblewrap".into());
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
