<!--
Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
SPDX-License-Identifier: MIT
-->

# Design: headless agent tasks

### T1: one invocation, one agent

```
mysbx task [--agent KIND] [--ro PATH]... --dir DIR
           (--prompt TEXT | --prompt-file FILE) [--timeout SECONDS]
           [--wait] [--dry-run] [--verbose] [--backend bubblewrap]
mysbx task --toml FILE
mysbx task status DIR
```

`--toml FILE` is exclusive: no other CLI arguments, including global flags,
are accepted. The file is a flat TOML table of task options, with no arbitrary
command, arguments, environment, extra writable grants or sandbox
configuration. Supported keys are `agent` (string), `dir` (required string),
`ro` (string array), exactly one of `prompt` (string) and `prompt-file`
(string), `timeout` (positive integer seconds, at most `4294967295`), `wait`,
`dry-run`, `verbose` (booleans) and `backend` (only `"bubblewrap"`). Unknown
keys, nested values, wrong types and empty paths are refused. Paths contain no
NUL bytes, no shell or environment expansion. Double-quoted TOML multiline
strings are unsupported; use `prompt-file` or escaped newlines for longer
prompts.

### T1a: portable task descriptions and paths

All `dir`, `ro` and `prompt-file` paths are relative to the canonical
description's parent and must resolve to existing paths inside that bundle,
including after resolving symlinks. The description and prompt must be
regular files; `dir` must be an existing directory other than the bundle
root. Tilde and absolute paths, parent traversal and escaping symlinks are
refused. Only declared paths are granted. The invocation cwd still selects
the repository independently of the bundle; the description cannot choose a
repository. Moving the whole bundle preserves the task. Keep the description
outside its writable output and do not edit a bundle while a task starts.

The operator authorizes the task, inputs, output and agent execution by
starting it. The checkout and existing writable user grants remain writable;
a prompt asking not to modify them is not an access control. Prompt contents
are visible to the agent as argv and in `prompt.md`, and dry-run output shows
the expanded argv. Review transferred tasks and use a stable, operator-owned
copy and a disposable checkout for untrusted work. Host agent registrations
and user configuration remain host-specific.

The Nix `mysbx-task` wrapper prefixes `task`, **not** `MYSBX_ONCE=1`.
`mysbx-once task` is refused. Only bubblewrap is supported initially.
No multiplexer, terminal, attach operation, scheduler or daemon is needed.

### T2: mounts

Use the [once lifecycle](./cli.md) (D22): run from a repo, apply the
user configuration and CLI grants, skip repo and sidecar policy and
tear down the temporary state after the run. The repo is **still writable**,
as are writable user grants. Use a disposable checkout for untrusted work.
`--dir` names an existing directory, the only additional writable grant
and the sandbox cwd. `--ro` grants inputs. Apply D16 path and policy
checks unchanged, including the home guard and the protected-destination
check. Host paths below `/tmp` cannot be mounted because the sandbox uses
its own `/tmp` tmpfs. Reject overlapping input and output trees. Use a
fresh directory per task.

### T3: prompt delivery

Resolve `--agent`, its pinned shorthand or the user `default-agent` via
[config.md](./config.md) D32. Refuse missing or unknown kinds and
entries without nonempty `prompt-args`. Only the wrapper registry can
specify a command or its arguments. Append `prompt-args` after the
normal argv, then one literal message, never shell syntax. Prefix the
operator's prompt with instructions to use tools, iterate, verify and
write the result to the working directory. The agent owns the tool loop;
mysbx does not retry a failed agent or judge its output.

Save the effective message in `DIR/prompt.md` and set `MYSBX_TASK_PROMPT_FILE`
for the agent. Prompt text is visible in argv and dry runs; avoid secrets.

### T4: startup

The detached supervisor is a new session (`setsid`) of the same binary,
not a dtach client. For `--toml`, the launcher also passes the SHA-256
digest of the description bytes, canonical location, resolved paths and
prompt contents. The supervisor verifies that digest and the private
channel before choosing an execution mode; a changed description refuses
startup. Paths and prompt contents are not reopened after validation.
Repository and read-only input contents are live, not snapshotted. Keep
the caller waiting through validation and backend spawn. A private startup channel, **not** the agent-writable status file,
confirms that the supervisor published `running`. Report startup failure
synchronously. `--wait` runs the same lifecycle in the foreground. A dry
run validates and prints the sandbox argv without creating task files.

### T5: ownership

Hold an exclusive, nonblocking lock on the directory for the run. It
survives renames and is released on process death. Never use a saved PID
as proof of liveness. Reserve `status.json`, `prompt.md` and `log.txt`;
refuse collisions rather than following links or truncating existing data.
Use owner-only files. The backend gets EOF on stdin and writes stdout and
stderr to the same log. Logs are uncapped.

### T6: status

Atomically replace `DIR/status.json` at `starting`, `running` and the
terminal transition. Keep the directory locked and publish the terminal
state only after worktree teardown finishes, including any repairs to kept
worktrees. Version 1 records state, agent, backend, directory,
supervisor PID, start and finish timestamps, interpreted exit code, error
and hint IDs. `task status DIR` works outside a repo and reports `lost`
for a nonterminal record with no lock holder. This is a reader verdict,
not a stored state. The directory is writable by the agent: its contents,
including the record, are for monitoring, not authenticated evidence.

### T7: outcome

Use the [result contract](./cli.md) (D17) for the supervisor and `--wait`:
completed (0), failed (1), timed-out (124), cancelled (129/130/143 for
HUP/INT/TERM) or infrastructure-error (70). A terminal hangup cancels a
`--wait` task. Terminate the backend process group on timeout or
cancellation. Once the supervisor has the backend outcome, the timeout
ends. INT and TERM during cleanup must not interrupt worktree repair or
change the outcome recorded in `status.json`.

Detached success (0) acknowledges startup only. Invalid
syntax exits 2. Refusals before the directory can be safely used write nothing.
