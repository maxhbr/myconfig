# Drop the freehand anthropic SDK 1.x pin

## What to remove

`pkgs/freehand/default.nix` carries an `anthropic-1x` override that pins
`python3Packages.anthropic` to 1.17.0:

```nix
anthropic-1x = python3Packages.anthropic.overridePythonAttrs (old: rec {
  version = "1.17.0";
  src = fetchFromGitHub { ... tag = "v${version}"; hash = "..."; };
});
```

and uses it in `dependencies` instead of `python3Packages.anthropic`.

## Why it exists

FreeHand (`pyproject.toml`, all releases up to and including 0.1.2)
requires `anthropic>=1.13,<2`: SDK 2.x changes API-key authentication
and even compatible endpoints still require `x-api-key`. nixpkgs only
carries anthropic 2.x.

## When to drop

- microsoft/FreeHand bumps its dependency to `anthropic>=2` (watch
  `pyproject.toml` `dependencies`), or
- the FreeHand package lands in nixpkgs by-name and this package can be
  deleted entirely (check `pkgs/by-name/fr/freehand`).

## How to verify

1. Remove the `anthropic-1x` binding and use `python3Packages.anthropic`
   in `dependencies`.
2. `nix build` the package; the `pythonImportsCheck`/build check fails if
   the sdist's constraint is still `<2` (setuptools dependency check).
3. Run a sandboxed FreeHand session against an Anthropic model through
   LiteLLM and confirm requests authenticate.

## Relevant code

- `pkgs/freehand/default.nix` (the whole pin)
- consumed by `modules/myconfig.ai.dev/programs/programs.freehand`

## Triage 2026-12-25

Both drop conditions re-checked against current upstream and the locked
nixpkgs (root `nixpkgs` input → rev `cdaea047fcab`, 2026-12-24):

- upstream still requires SDK 1.x: FreeHand `pyproject.toml` carries
  `anthropic>=1.13,<2` on `main` AND in the latest release v0.1.6
  (this package pins v0.1.2). Dependabot bumps to 2.x exist but are
  open, not merged (FreeHand#657 → 2.21.0, FreeHand#926 → 2.22.0).
- freehand is still not in nixpkgs: no `pkgs/by-name/fr/freehand` at
  the pinned rev or on master (only the unrelated Adobe
  `libfreehand` exists).

The pin itself re-validated against the new nixpkgs lock: nixpkgs
`anthropic` is now **2.10.0** (expression moved from
`pkgs/by-name/an/anthropic` to
`pkgs/development/python-modules/anthropic`, deps now include `httpx2`
and `opentelemetry-api` — the same dep list 1.17.0's own pyproject
declares, so the override stays a pure version downgrade; 1.17.0 is
the terminal 1.x release, so the pinned version cannot go stale).
`callPackage ./pkgs/freehand` builds end-to-end on python 3.14 with
the pinned `python3.14-anthropic-1.17.0` in `propagatedBuildInputs`
and `bin/freehand --version` reports `freehand 0.1.2`.

Sandbox note for future verifiers: with 8 xdist workers the 1.17.0
pytest suite OOMs on a low-RAM build machine (rotating "worker
crashed" failures in unrelated test files, ~8 GB, no swap);
`nix build --cores 2` runs the same suite green. Host builds with
more RAM are unaffected.

Result: NOT actionable. Flag kept.

Next check: when FreeHand#926 (or a successor bump to `anthropic>=2`)
merges into a release, or freehand lands in nixpkgs by-name.
