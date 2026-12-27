# Drop `herdr-worktree-sibling` once herdr supports a per-repo worktree directory

## What is missing upstream

herdr (checked against `herdr` 0.8.2, re-checked against `master` and the
2026-12-05 preview, see triage below) exposes exactly one worktree option:

```toml
[worktrees]
directory = "~/.herdr/worktrees"   # <root>/<repo-name>/<branch-slug>
```

It is a single global root, expanded once at server start
(`src/app/mod.rs` -> `worktree::expand_tilde_absolute_path`), and the checkout
path is `root.join(repo_name).join(branch_to_path_slug(branch))`
(`src/worktree.rs`, `default_checkout_path`). There are no placeholders
(`{repo_root}`, `{repo_parent}`, ...) and no per-repository override, so the
workmux layout `<parent-of-repo>/<repo-name>__worktrees/<handle>` — used by
`workmux` and by `git branch-to-worktree` in this repo — cannot be expressed
as a value of that option.

## Workaround in this repo

Introduced by commit `5724757a21` on branch `herdr-worktree-location` (see
`git log --follow modules/myconfig.ai.dev/programs/programs.herdr.nix`).

- `modules/myconfig.ai.dev/programs/programs.herdr.nix`
  - `herdr-worktree-sibling` (a `writeShellApplication`): resolves the main
    working tree of the focused pane's repo, slugifies the branch like
    workmux, and calls
    `herdr worktree create --cwd <repo> --branch <b> --path <sibling> --focus`.
  - generated `~/.config/herdr/config.toml`: `keys.new_worktree = ""` unbinds
    the built-in action, and a `[[keys.command]]` entry binds
    `prefix+shift+g` to the script as a popup.
  - `[worktrees] directory` is pinned to herdr's default and only acts as a
    fallback for flows that pass no explicit `--path`.
- `modules/myconfig.ai.dev/programs/programs.herdr.README.md` documents the
  resulting behaviour.

Sandboxed sessions close the same gap with the one-repository argument: a
jail sees exactly one repo, so the global option can be made
repository-local. Since the bubblewrap jail tier was dropped
(commit `87c6d3a429`, superseded by mysbx) this lives in the mysbx tree:

- `mysbx/nix/herdr-entry.nix` — the herdr multiplexer entry: appends a
  session `[worktrees] directory` pointing at the `<parent>/<repo>__worktrees`
  sibling when mysbx bound it rw at its real host path, and leaves the key
  unset (falling back to herdr's default inside the ephemeral tmpfs home)
  when it did not. Checkouts land in
  `<parent-of-repo>/<repo>__worktrees/<repo>/<branch-slug>` — the extra
  `<repo>` level is herdr's fixed `<repo-name>/<branch-slug>` suffix.
- `mysbx/nix/mux-entry-lib.nix` — `worktreesSibling` warns when the sibling
  directory was not bound by this run. (`ensure_worktrees` in
  `mysbx/mysbx-rs/src/repo.rs` creates the sibling and `bwrap.rs` binds
  it.)

## What to do once upstream supports it

Condition: a herdr release lets the worktree checkout path be derived from
the repository (e.g. placeholders in `worktrees.directory` such as
`{repo_parent}/{repo_name}__worktrees/{branch_slug}`, or a per-repo/relative
directory mode). Check with:

```sh
curl -fsSL 'https://raw.githubusercontent.com/herdrdev/herdr/v<VERSION>/docs/next/website/src/data/config-reference.json' \
  | jq '.sections[].keys[] | select(.key | startswith("worktrees"))'
```

Then:

1. Set `[worktrees] directory` (or the new option) to the workmux layout in
   `modules/myconfig.ai.dev/programs/programs.herdr.nix`.
2. Delete the `herdr-worktree-sibling` derivation, its entry in
   `home.packages`, and the `[[keys.command]]` block; restore
   `keys.new_worktree = "prefix+shift+g"` (or drop the key to take the
   default). Fold `herdrConfigCommon` into `herdrConfig`.
3. In `mysbx/nix/herdr-entry.nix`, drop the runtime-appended session
   `[worktrees] directory` and set the new upstream option in the session
   config instead. Keep the generated session config: the host's
   `~/.config/herdr` is deliberately not bound, and `onboarding = false`
   is still needed. Keep creating/binding the sibling directory — it still has to
   exist and be bound before the backend starts.
4. Update `modules/myconfig.ai.dev/programs/programs.herdr.README.md` and
   delete this note.
5. Verify: `nix build .#nixosConfigurations.f13.config.system.build.toplevel`,
   then in a running herdr press `prefix+shift+g` inside a repository and
   check that the checkout appears at
   `<parent-of-repo>/<repo-name>__worktrees/<handle>`.

## Triage 2026-12-26

Condition still not met; blocked upstream.

- Latest stable release is still **v0.9.5** (2026-10-14); the newest artifact
  is a preview (`preview-2026-12-05-47171967debc`). Checked
  `config-reference.json` at that preview tag and at `master`:
  `worktrees.directory` is still the *only* `worktrees.*` key ("Root
  directory under which Herdr creates <repo>/<branch-slug> checkouts."),
  and the only other worktree-related keys are the `keys.*_worktree`
  bindings. `src/worktree.rs` at `master` still has
  `default_checkout_path = root.join(repo_name).join(branch_to_path_slug(branch))`.
- Upstream tracking: issue herdrdev/herdr#261 ("Support placeholders in
  [worktrees].directory for sibling-folder layouts") remains **closed as
  `not planned`** (no change since 2026-08-02). Reopen unlikely; revisit
  only if upstream changes stance.
- Repo state re-verified: `herdr-worktree-sibling` and the `[[keys.command]]`
  binding are still present as described. The former jail-tier section of
  this note (agent-bubblewrap-herdr, herdr-jail-entry,
  herdrJailConfigCommonFile, worktreesSiblingPerm) is **gone** — removed with
  the bubblewrap/jail sandbox tiers in `87c6d3a429` (superseded by mysbx);
  the note's sandbox section above now describes the mysbx replacement
  (`mysbx/nix/herdr-entry.nix`, `mux-entry-lib.nix::worktreesSibling`).
- The `herdr = self.master.herdr` override mentioned in the 2026-10-31
  triage no longer exists in `flake.pkgs_overrides.nix` (that file was
  slimmed since; nothing herdr-related remains).

Next check: after each new herdr release (> 0.9.5 / newer previews),
re-run the config-reference.json query above; also glance at the #261
thread for any upstream change of heart.
