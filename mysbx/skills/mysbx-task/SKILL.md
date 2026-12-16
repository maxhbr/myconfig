---
name: mysbx-task
description: Write a portable <Task_name>.mysbx-task.toml for a human to start with mysbx-task --toml. Use when planning a long-running task for another agent, especially when the task needs explicit read-only inputs and a safe output directory. You cannot start the task yourself; hand the file to the human.
---

# Plan a mysbx task

Use this skill to write a portable task description for `mysbx-task --toml FILE`.
The file describes what another agent should do, which inputs it may read, and
where it may write.

**Name the file `<Task_name>.mysbx-task.toml`** — a descriptive name of the
task, then the `.mysbx-task.toml` suffix (for example
`review-design.mysbx-task.toml`, `migrate-notes.mysbx-task.toml`). The name
makes the bundle findable and states its purpose at a glance.

**Do not start the task.** Agents using this skill cannot start tasks. Create
the TOML file and ask the human to review and run it. The working directory
only locates the TOML file; it does not add a checkout or another writable
mount. The output directory and existing writable user mounts are writable.

## Prefer existing directories as inputs

Do not copy files into a synthetic `inputs/` directory by default. First look
for directories that already hold the information the task needs — a docs
folder, a design-notes directory, a previous task's output, the sources under
discussion — and grant them read-only with `ro`.

Every TOML path is relative to the TOML file and must resolve inside its own
directory tree: `..`, absolute paths and symlinks pointing out are refused.
So to grant an existing directory, place the TOML **at or above** it. For
example, to have an agent review design notes that live in `docs/design/`,
write the TOML into `docs/`:

```text
docs/
├── design/                            # existing helpful information
└── review-design.mysbx-task.toml      # ro = ["design"] grants it read-only
```

```toml
agent = "pi"
dir = "review-output"   # created on demand
ro = ["design"]
prompt = "Review the design notes and write findings.md in the current directory."
```

Compose a synthetic `inputs/` directory only when the needed files are
scattered across trees the TOML cannot sit above, or when a curated copy is
clearer than several `ro` entries. In that case create a dedicated task
directory for the bundle:

```text
task-review/
├── <Task_name>.mysbx-task.toml
├── instructions.md
├── inputs/            # curated copies, granted via ro
└── output/            # optional; created on demand if absent
```

Do not place the task or its output below `/tmp`, `/run`, `/nix/store`, or
another protected sandbox path.

## Write the TOML file

Save it as `<Task_name>.mysbx-task.toml` in the directory chosen above.
Use this flat schema:

```toml
agent = "pi"
dir = "review-output"
ro = ["design"]

prompt = "Review the design notes and write findings.md in the current directory."

timeout = 1800
wait = false
```

The keys are:

- `agent` — optional installed agent kind, such as `"pi"`, `"hermes"`,
  `"freehand"`, or `"opencode"`. Ask the human which kind is installed if unsure.
- `dir` — **required** output directory. It is the only writable workspace and
  the agent's working directory. It may not exist yet: the task creates it on
  demand once everything else validates. It must be a relative path inside
  the TOML's directory tree and must not be the tree's root itself.
- `ro` — optional list of read-only input paths. Each path is relative, must
  exist, and must not overlap `dir`. Prefer existing directories over
  synthetic input copies.
- `prompt` — **required unless using `prompt-file`**. Put the full task
  instructions inline as a TOML basic string. Use `\n` for a newline and `\"` for
  a quote. This TOML parser does not support triple-quoted multiline strings.
- `prompt-file` — an alternative to `prompt`, naming a regular file inside
  the TOML's directory tree. The two prompt keys are mutually exclusive.
- `timeout` — optional positive integer number of seconds. Use it to limit
  long-running work.
- `wait` — optional boolean. Set `true` only if the human wants the command to
  wait for completion instead of returning after startup.
- `dry-run` — optional boolean. Set `true` to let the human preview the
  sandbox command without creating task files. A dry run never creates `dir`.
- `verbose` — optional boolean for a more detailed run report.
- `backend` — optional. The only accepted value is `"bubblewrap"`.

Do not add any other keys. The description cannot define a shell command,
extra writable mounts, environment variables, or sandbox configuration.

## Put the prompt inline

Write the full task directly in `prompt`. Keep it concrete and self-contained:
state the goal, the inputs to read (name the `ro` paths), the files to write,
and how to verify the work. Use `prompt-file` only for longer instructions
that are kept as a sibling file in the same tree.

The prompt is the task; it is not a request to ask the operator for approval.
The executing agent will do the work autonomously.

## Choose a safe output directory

The executing agent can create, modify, and delete anything under `dir`, as
well as anything writable through existing user-configured mounts. No checkout
is bound implicitly from the working directory. Choose a fresh output
directory that does not contain important data:

- Point `dir` at a dedicated new subdirectory, never at a parent, the
  checkout's root, the home directory, or a protected path.
- `dir` may already exist (keep it empty then) or may be absent — the task
  creates it on demand.
- Put inputs under `ro`, never under `dir`; the two must not overlap.
- Do not rely on the prompt to prevent deletion. Choose the directory so
  deletion is harmless.

When the TOML sits at or above existing information directories (the
preferred layout), pick `dir` as a fresh subdirectory that does not exist
yet; the task creates it on demand. Name it clearly (for example
`review-output`) so it is obvious which directory the agent owns.

## Ask the human to start it

After writing the file, tell the human where it is and ask them to start it.
Do not claim the task ran, and do not ask a remote host to start it for you.
The human should review the TOML, then run from the checkout they choose:

```sh
mysbx-task --toml /path/to/docs/review-design.mysbx-task.toml
```

The working directory only locates the TOML file; it does not select a
checkout or add a writable mount. The task continues after the launcher returns; the command prints the path to
`status.json`. To check progress yourself only after the human starts it, use:

```sh
mysbx-task status /path/to/docs/review-output
tail -f /path/to/docs/review-output/log.txt
```

If the human wants to inspect the sandbox first, tell them to set
`dry-run = true` in the TOML and run the same command. Review `prompt.md`,
`log.txt`, and `status.json` after execution. The agent can edit those files;
treat `status.json` as monitoring information, not authenticated proof of
success.
