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
