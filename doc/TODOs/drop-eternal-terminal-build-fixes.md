# Drop the eternal-terminal build fixes in flake.pkgs_overrides.nix

Override in `flake.pkgs_overrides.nix` (the herdr part of the former
combined note is done — see "Triage 2026-10-31" below):

```nix
(_self: prev: {
  eternal-terminal = prev.eternal-terminal.overrideAttrs (_old: {
    doCheck = false;
    enableParallelBuilding = false;
  });
})
```

The earlier `postPatch` bumping `set(CMAKE_CXX_STANDARD 17)` → `20` was
dropped when nixpkgs started shipping the package's
`cmake-cxx-version.patch`. That patch was removed upstream again with
the 7.0.0 → 7.1.1 bump (nixpkgs `98a99667`): ET 7.1.1 sets the C++
standard itself, so only `thread-pool-c++20-result-of.patch` remains
at the current pinned rev (see "Triage 2026-12-25" below).

`doCheck = false` and `enableParallelBuilding = false` are needed in the
mysbx build sandbox (`/run/mysbx-nix/state/builds`):

- the Catch2 integration tests spawn an et daemon that `chown`s its socket
  path, which fails with `Error: (22): Invalid argument` there
  (`FATAL ... UserTerminalRouter.cpp:12`);
- at `-j24` the C++20 PCH makes parallel `cc1plus` runs OOM the sandbox
  (`g++: fatal error: Killed signal terminated program cc1plus`).

## What to do

Remove the override once the build sandbox supports the chown-based
integration tests and the C++20 PCH memory footprint, i.e. drop
`doCheck = false`/`enableParallelBuilding = false` first and confirm
`nix build .#nixosConfigurations.test-f13.pkgs.eternal-terminal` passes
its tests there. If a future nixpkgs bump removes or renames the upstream
patches again, the override may shrink to nothing.

## Triage 2026-10-31

- herdr (`herdr = self.master.herdr`): REMOVED. The `nixpkgs` input was
  bumped past the upstream fix; pinned nixpkgs (1c89083e) and `master`
  both evaluate herdr to the same derivation
  (`3jwjwdimj6q5xz7q43nnlhcvhkndqvf1-herdr-0.9.5.drv`, output
  `qrzi3nn4g3pwhhd3zgxxg7n2jcz561kg-herdr-0.9.5` present on
  cache.nixos.org), so the override was a no-op. Split off into its own
  commit; this note now tracks only eternal-terminal.
- eternal-terminal: still BLOCKED. Dropping the override requires a live
  build inside the real mysbx build sandbox
  (`/run/mysbx-nix/state/builds` on f13). This worktree agent runs in a
  sandbox VM without that build environment (no writable /nix/store,
  no /run/mysbx-nix), so the test build cannot be reproduced here.
  Upstream state re-verified at pinned rev 1c89083e:
  `cmake-cxx-version.patch` and `thread-pool-c++20-result-of.patch`
  still applied, upstream `doCheck = true`.
- Next check: on f13 hardware, drop both flags temporarily and run
  `nix build .#nixosConfigurations.test-f13.pkgs.eternal-terminal`
  inside the mysbx build sandbox.

## Triage 2026-12-25 (nixpkgs cdaea04)

The 2026-12-25 `nix flake update` moved the pinned rev to `cdaea04`
(nixos-unstable, 2026-12-24); the package facts above are stale now:

- eternal-terminal is **7.1.1** (nixpkgs `98a99667`, 2026-11-04):
  `cmake-cxx-version.patch` was dropped (ET 7.1.1 sets
  `CMAKE_CXX_STANDARD 20` itself); only
  `thread-pool-c++20-result-of.patch` remains. Upstream still ships
  `doCheck = true`, now via `ctestCheckHook` + a `disabledTests` list.
- The chown root cause is unchanged: the `UserTerminalRouter`
  constructor still calls `FATAL_FAIL(::chown(...))` on its socket
  path (`src/terminal/UserTerminalRouter.cpp`), and the upstream
  `disabledTests` list (daemon pid files, Creation, telemetry,
  PTY/fifo security tests) does NOT cover `UserTerminalRouterTest` or
  the `TerminalServer*` tests, which construct the router in-process.
- The PCH root cause is unchanged: `target_precompile_headers` is
  still in `CMakeLists.txt` (line 418), so the parallel-`cc1plus`
  OOM risk stands.
- STILL BLOCKED, same reason as above: verification needs a live
  build inside the f13 mysbx build sandbox, which this worktree
  agent does not have. No change made to the override; only the
  stale facts were corrected (here and in the override's comment).

## How to verify

```bash
nix build .#nixosConfigurations.test-f13.pkgs.eternal-terminal
nix build --dry-run .#nixosConfigurations.test-f13.config.system.build.toplevel
```
