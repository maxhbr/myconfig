---
description: Split all uncommitted changes into semantic commits and commit them one by one
---
Commit ALL uncommitted changes as a series of small but complete commits.

Run `git status` and `git diff` (plus `git diff --staged` if something is
already staged) to inventory everything that is uncommitted. Group the
changes into semantic parts: one logical, self-contained change each, as
small as the semantics allow. Order the parts — changes related to the
current conversation first, remaining changes on top, foundational changes
before their dependents.

Then commit each part in order by following the `commit` skill: stage
exactly that part (by path with `git add <paths>`, or by hunk with
`git add -p`), write a conventional commit message derived from that part's
diff and the repository's message style (`git log --oneline -15`), and end
with the attribution trailer printed by
`compute-commit-attribution-trailer.sh` (omit it if the command fails). Do
not run builds, tests, or linters along the way.

If changes are too entangled to separate cleanly, keep them together in one
commit rather than agonising over the boundary.

If a commit fails (for example a pre-commit hook rejects it), stop and
surface the error output so the user can decide how to proceed. Leave
already-made commits in place.
