---
name: mysbx-task
description: Write a portable .mysbx-task.toml for a human to start with mysbx-task --toml. Use when planning a long-running task for another agent, especially when the task needs explicit read-only inputs and a safe output directory. You cannot start the task yourself; hand the file to the human.
---

# Plan a mysbx task

Use this skill to write a portable task description for `mysbx-task --toml FILE`.
The file describes what another agent should do, which inputs it may read, and
where it may write.

**Do not start the task.** Agents using this skill cannot start tasks. Create
the TOML file and ask the human to review and run it. The working directory
only locates the TOML file; it does not add a checkout or another writable
mount. The output directory and existing writable user mounts are writable.

## What to create

Create a sibling directory for the task and an existing output directory inside
it:

```text
task-review/
├── task.mysbx-task.toml
├── instructions.md
├── inputs/
│   └── specification.md
└── output/
```

Keep `output/` fresh and empty before the task starts. Put read-only inputs in
`inputs/`, not in `output/`. The TOML's paths are relative to the TOML file,
and every path must resolve inside that directory tree.

Use a unique directory such as:

```text
task-review-$RANDOM/
```

The example uses a directory outside `/tmp`. Do not place the task or its
output below `/tmp`, `/run`, `/nix/store`, or another protected sandbox path.

## Write the TOML file

Use this flat schema:

```toml
agent = "pi"
dir = "output"
ro = ["inputs"]
prompt = "Review the inputs and write findings.md in the current directory."

timeout = 1800
wait = false
```

The keys are:

- `agent` — optional installed agent kind, such as `"pi"`, `"hermes"`,
  `"freehand"`, or `"opencode"`. Ask the human which kind is installed if unsure.
- `dir` — **required** existing output directory. It is the only writable
  workspace and the agent's working directory. It must be a relative path
  inside the task directory and must not be the task directory itself.
- `ro` — optional list of read-only input paths. Each path is relative, must
  exist, and must not overlap `dir`.
- `prompt` — **required unless using `prompt-file`**. Put the full task
  instructions inline as a TOML basic string. Use `\n` for a newline and `\"` for
  a quote. This TOML parser does not support triple-quoted multiline strings.
- `prompt-file` — an alternative to `prompt`, naming a regular file inside the
  task directory. The two prompt keys are mutually exclusive.
- `timeout` — optional positive integer number of seconds. Use it to limit
  long-running work.
- `wait` — optional boolean. Set `true` only if the human wants the command to
  wait for completion instead of returning after startup.
- `dry-run` — optional boolean. Set `true` to let the human preview the
  sandbox command without creating task files.
- `verbose` — optional boolean for a more detailed run report.
- `backend` — optional. The only accepted value is `"bubblewrap"`.

Do not add any other keys. The description cannot define a shell command,
extra writable mounts, environment variables, or sandbox configuration.

## Put the prompt inline

Write the full task directly in `prompt`. Keep it concrete and self-contained:
state the goal, the inputs to read, the files to write, and how to verify the
work. Use `prompt-file` only for longer instructions that are kept as a sibling
file in the same task directory.

The prompt is the task; it is not a request to ask the operator for approval.
The executing agent will do the work autonomously.

## Choose a safe output directory

The executing agent can create, modify, and delete anything under `dir`, as
well as anything writable through existing user-configured mounts. No checkout
is bound implicitly from the working directory. Choose a fresh output directory
that does not contain important data:

- Use a new task directory, not an existing project directory.
- Use an empty `output/` directory for results.
- Put inputs only in `inputs/` under `ro`, never in `output/`.
- Never target a parent directory, the checkout, the home directory, or a
  protected path.
- Do not rely on the prompt to prevent deletion. Choose the directory so
  deletion is harmless.

Example safe setup:

```sh
taskdir="$HOME/mysbx-task-review-$(date +%s)"
mkdir -p "$taskdir/inputs" "$taskdir/output"
# Copy only the inputs the task needs into "$taskdir/inputs/".
```

Write `task.mysbx-task.toml` in `$taskdir` with `dir = "output"` and
`ro = ["inputs"]`.

## Ask the human to start it

After writing the file, tell the human where it is and ask them to start it.
Do not claim the task ran, and do not ask a remote host to start it for you.
The human should review the TOML and task directory, then run from the
checkout they choose:

```sh
mysbx-task --toml /path/to/task-review/task.mysbx-task.toml
```

The working directory only locates the TOML file; it does not select a
checkout or add a writable mount. The task continues after the launcher returns; the command prints the path to
`status.json`. To check progress yourself only after the human starts it, use:

```sh
mysbx-task status /path/to/task-review/output
tail -f /path/to/task-review/output/log.txt
```

If the human wants to inspect the sandbox first, tell them to set
`dry-run = true` in the TOML and run the same command. Review `prompt.md`,
`log.txt`, and `status.json` after execution. The agent can edit those files;
treat `status.json` as monitoring information, not authenticated proof of
success.
