---
name: commit-all
description: Split all uncommitted changes into small, semantically focused commits and commit them one by one, starting with the current conversation's changes. Use when the user says "commit all", "commit everything", or otherwise asks for the dirty working tree to be turned into a series of commits.
---

# Commit all

Commit the ENTIRE working tree as a series of small, semantically focused
commits. Start with the changes related to the current conversation, then
commit the remaining unrelated changes on top.

## Inventory

Run `git status` and `git diff` (plus `git diff --staged` if something is
already staged) to see everything that is uncommitted, and
`git log --oneline -15` to match the repository's existing message style.

## Partition

Group the changes into semantic parts. Each part must be:

- one logical change — a single feature, fix, refactor, or documentation
  topic
- complete on its own: the commit leaves the repository in a coherent
  state, and its message describes exactly what it contains
- as small as the semantics allow — prefer splitting over lumping, but
  never split changes that belong together

Order the parts: the ones related to the current conversation first, then
everything else. Within the remaining changes, commit foundational changes
(new files or interfaces other parts depend on) before their dependents.

## Commit each part

For each part in order, apply the `commit` skill to just that part:

- stage exactly the paths (`git add <paths>`) or hunks (`git add -p`) of
  the part — nothing else
- write a conventional commit message derived from that part's diff in
  the context of the current history
- end the message with the attribution trailer printed by
  `compute-commit-attribution-trailer.sh` (omit it if the command fails
  or prints nothing)
- do not run builds, tests, linters, or formatters, and do not ask the
  user to confirm before committing

If changes are too entangled to separate cleanly, keep them together in one
commit rather than agonising over the boundary.

## On failure

If a `git commit` fails (for example a pre-commit hook rejects it), stop
and surface the error output so the user can decide how to proceed. Do
**not** try to repair the working tree or amend the change to satisfy the
hook. Leave already-made commits in place and the remaining parts
uncommitted.
