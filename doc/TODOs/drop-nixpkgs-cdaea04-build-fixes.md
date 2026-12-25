# Drop the nixpkgs cdaea04 (2026-12-24) build-fix overrides

Four overrides in `flake.pkgs_overrides.nix` work around package build
failures that the 2026-12-25 `nix flake update` to nixpkgs `cdaea04`
(nixos-unstable, 2026-12-24) introduced. They broke the p14 (and f13)
toplevel build (see `../_logs/2026-12-25-myconfig-p14-*.log`):

- `platformio-core` — marshmallow build-dep conflict
- `python314` / opentelemetry-instrumentation-fastapi — test failures
- `ranger` — metadata check failure
- `gnustep-base` — clang 23 configure/build failures

The fifth failure of that night, python3.14-marshmallow-3.26.1 for the
litellm chain, disappeared with the lock bump itself once nixpkgs'
top-level marshmallow moved to 4.4.0; only the platformio-internal pin
(see below) still needs handling.

## What to remove, and when

### 1. `platformio-core` python3 stub (marshmallow / flit-core)

- Code: the `platformio-core` overlay block in `flake.pkgs_overrides.nix`
  (`fixMarshmallow`, `python3ForPlatformio`, the `.override` stub).
- Why: nixpkgs pins `marshmallow = 3.26.1` inside the platformio-core
  expression (`pkgs/by-name/pl/platformio-core/package.nix`,
  `python3.override { packageOverrides = ... }`). The pinned derivation
  inherits `build-system = [ flit-core ]` from the scope's marshmallow
  4.4.0 and resolves it to flit-core 4.2.0, but marshmallow 3.26.1's
  pyproject requires `flit_core<4` → `pypaBuildPhase` fails with
  "ERROR Unmet dependencies: flit_core<4 … found: 4.2.0".
- Remove when nixpkgs PR
  [NixOS/nixpkgs#607168 "platformio: remove marshmallow override"](https://github.com/NixOS/nixpkgs/pull/607168)
  (or an equivalent fix building the pin against flit-core 3.x) is merged
  *and* the pinned nixpkgs input contains it.
- Verify with:
  `nix build .#nixosConfigurations.test-p14.pkgs.platformio-core`
  — must succeed without the overlay.

### 2. `python314` opentelemetry-instrumentation-fastapi disabledTests

- Code: the `opentelemetry-instrumentation-fastapi` entry inside the
  second `python314` overlay block in `flake.pkgs_overrides.nix`
  (disables `test_sub_app_fastapi_call`, `test_uninstrument_app`,
  `test_uninstrument_app_after_instrument`, `TestFastAPIFallback`).
- Why: otel-fastapi 0.64b0 test expectations are stale against
  fastapi 0.162.0 (span counts like `7 != 3` in sub-app tests;
  `TestFastAPIFallback` fails because fastapi's middleware stack
  changed and instrumentation is skipped, yet spans appear).
- Remove when an opentelemetry-instrumentation-fastapi release
  compatible with fastapi 0.162.0 lands in nixpkgs, or nixpkgs adds
  the same disabledTests itself.
- Verify with:
  `nix build .#nixosConfigurations.test-p14.pkgs.python314Packages.opentelemetry-instrumentation-fastapi`
  — must succeed without the overlay.

### 3. `ranger` dontCheckPythonMetadata

- Code: the `ranger` overlay block in `flake.pkgs_overrides.nix`.
- Why: ranger 1.9.4-unstable-2026-11-26 installs no dist metadata,
  so `pythonMetadataCheckPhase` aborts with "No package metadata was
  found for ranger".
- Remove when a ranger snapshot that installs proper metadata lands in
  the pinned nixpkgs.
- Verify with:
  `nix build .#nixosConfigurations.test-p14.pkgs.ranger`
  — must succeed without the overlay.

### 4. `gnustep-base` clang 23 fixes

- Code: the `gnustep-base` overlay block in `flake.pkgs_overrides.nix`
  (`-Wno-error=incompatible-pointer-types` +
  `misc/patches/gnustep-base-1.29.0-clang23-nsbackgroundactivity-no-blockscope.patch`).
- Why: clang 23 turned `-Wincompatible-pointer-types` into a hard error,
  which breaks (a) configure's `-fconstant-string-class` check (its test
  assigns `@"…"` to a custom class) and (b) the
  `BLOCK_SCOPE GSScheduledBlock _block;` instance variable in
  `NSBackgroundActivityScheduler.h` (`__block` on ivars is now an error).
- Remove when a gnustep-base release with the upstream master fixes
  (the ivar ships without BLOCK_SCOPE there) is packaged in the pinned
  nixpkgs, or nixpkgs applies equivalent clang 23 fixes.
- Verify with:
  `nix build .#nixosConfigurations.test-p14.pkgs.gnustep-base`
  — must succeed without the overlay (also unblocks `unar` and
  `xarchiver`, which depend on it).

## Regression check

After removing the overrides, rebuild one affected host:

```bash
nix build -L .#nixosConfigurations.test-p14.config.system.build.toplevel
```
