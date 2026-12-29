# Drop the nixpkgs cdaea04 (2026-12-24) build-fix overrides

Overrides in `flake.pkgs_overrides.nix` work around package build
failures that the 2026-12-25 `nix flake update` to nixpkgs `cdaea04`
(nixos-unstable, 2026-12-24) introduced. They broke the p14 (and f13)
toplevel build (see `../_logs/2026-12-25-myconfig-p14-*.log`):

- `python314` / opentelemetry-instrumentation-fastapi — test failures
- `ranger` — metadata check failure

The fifth failure of that night, python3.14-marshmallow-3.26.1 for the
litellm chain, disappeared with the lock bump itself once nixpkgs'
top-level marshmallow moved to 4.4.0.

## What to remove, and when

### 1. `python314` opentelemetry-instrumentation-fastapi disabledTests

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

### 2. `ranger` dontCheckPythonMetadata

- Code: the `ranger` overlay block in `flake.pkgs_overrides.nix`.
- Why: ranger 1.9.4-unstable-2026-11-26 installs no dist metadata,
  so `pythonMetadataCheckPhase` aborts with "No package metadata was
  found for ranger".
- Remove when a ranger snapshot that installs proper metadata lands in
  the pinned nixpkgs.
- Verify with:
  `nix build .#nixosConfigurations.test-p14.pkgs.ranger`
  — must succeed without the overlay.

## Regression check

After removing the overrides, rebuild one affected host:

```bash
nix build -L .#nixosConfigurations.test-p14.config.system.build.toplevel
```
