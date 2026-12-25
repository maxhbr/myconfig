# Drop the workmux `nativeCheckInputs` tmux override

The workmux package (flake input `workmux`) is consumed via one place that
adds tmux to the package's check phase:

- `modules/myconfig.ai.dev/myconfig.ai.workmux/default.nix` —
  `workmuxPkg` (feeds `myconfig.ai.dev.workmux.package` and thereby all
  home.packages consumers)

(The former second site, the standalone `runnerExpression` in
`sandboxes/myconfig.ai.qemu-agent-sandbox/`, was removed with the sandbox
tiers in commit 87c6d3a429.)

## Why it exists

Upstream's `flake.nix` builds workmux with `doCheck = true` but
`nativeBuildInputs = [ installShellFiles pkgs.git ]` — no tmux. Since
upstream commit `eb2867fd` ("fix dashboard removal across projects (#272)",
pulled in by the 2026-09-13 flake.lock update) the test
`workflow::remove::tests::remove_uses_context_repository_not_process_cwd`
(`src/workflow/remove.rs`) execs `tmux has-session` via
`TmuxBackend::is_running()`. Without tmux on the build sandbox's PATH the
exec fails with ENOENT and the whole `cargo test` run fails —
deterministically on every remote builder / CI (`ssh-ng://nixBuild@builder.workstation`),
and only accidentally passing on interactive dev machines where tmux is in
the ambient PATH. Upstream's CONTRIBUTING.md documents "tmux (required for
tests)" but the nix packaging does not provide it.

Introduced by commit 79bdd1d43b on branch `f13-build-failure` (upstream issue
tracked as bd myconfig-wrd).

## What to do

Remove the `overrideAttrs` block (keep the plain
`inputs.workmux.packages.${system}.default`) once the locked workmux
revision builds its package with tmux available in the check phase — e.g.
upstream adds `pkgs.tmux` to `nativeBuildInputs`/`nativeCheckInputs`, or
sets `doCheck = false`, or the failing test is made hermetic / skipped
without tmux.

## How to verify

- `nix build .#nixosConfigurations.test-f13.config.system.build.toplevel
  --dry-run` must succeed.
- Direct check: build the workmux derivation alone, e.g.

  ```bash
  nix build --impure --expr '(builtins.getFlake "git+file://'"$PWD"'").inputs.workmux.packages.x86_64-linux.default'
  ```

  must complete including its `cargo test` run (check the log for
  `remove_uses_context_repository_not_process_cwd ... ok`).

## Flaky test skip (`checkFlags`) — resolved

The overrides also used to pass
`--skip=multiplexer::tmux::tests::run_shell_preserves_literal_tmux_formats`
(`src/multiplexer/tmux.rs`): the test raced because it stopped polling as
soon as `format-output` *existed*, but the shell's `>` creates the file
before `printf` writes to it. Upstream fixed this at the pinned rev
`ed6f3ac` ("Publish only after printf finishes":
`printf > format-output.pending && mv ... format-output`), so the skip was
dropped from `workmuxPkg` on branch `drop-workmux-nativecheckinputs`.

## Triage 2026-10-31

Checked the drop condition at locked rev `23c09d88…` (bumped `3cef212` →
`23c09d8` in commit 9853c47162, 2026-10-25) and at upstream `main`: NOT met.

- Upstream `flake.nix`: still `nativeBuildInputs = [ installShellFiles git ]`,
  no tmux in build/check inputs, no `doCheck = false`.
- `src/workflow/remove.rs`:
  `remove_uses_context_repository_not_process_cwd` still drives
  `BackendType::Tmux` → `TmuxBackend::is_running()` → `tmux has-session`.
- `src/multiplexer/tmux.rs`: `run_shell_preserves_literal_tmux_formats`
  still polls `output.exists()` — race not fixed at that rev.
- This note remains the permanent tracking doc per the close reason of bead
  myconfig-wrd (won't file upstream; keep the override).

## Triage 2026-12-14 (pin `ed6f3ac961a3`) — tmux override still required

- Upstream `flake.nix` at `ed6f3ac` and at `main`: still
  `nativeBuildInputs = [ pkgs.installShellFiles pkgs.git ]`, no tmux in
  build/check inputs, no `doCheck = false` → **drop condition NOT met**, the
  `nativeCheckInputs ++ [ pkgs.tmux ]` override stays.
- `src/workflow/remove.rs` at `ed6f3ac`: the test now runs as an isolated
  child process but still reaches `TmuxBackend::is_running()` →
  `tmux has-session`.
- `src/multiplexer/tmux.rs` at `ed6f3ac`: race FIXED
  (`.pending` + `mv` publish) → the `checkFlags` skip was dropped from
  `workmuxPkg` (this branch).
- Verified by building the workmux derivation (incl. `cargo test`) with
  tmux from the override only — the previously skipped test now passes
  deterministically.
- Next check: next workmux pin bump.
