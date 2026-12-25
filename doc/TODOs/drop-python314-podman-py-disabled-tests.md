# Drop the python3.14 podman-py disabledTests override

The overlay in `flake.pkgs_overrides.nix` (attribute `python314`, via
the interpreter's `packageOverrides`) appends five test names to
`disabledTests` of the nixpkgs `python314.pkgs.podman` (podman-py 5.8.0)
derivation. The override goes through `packageOverrides` so the
interpreter derivation keeps its outPath (no rebuild cascade).

## Why the override exists

Under Python 3.14, urllib normalizes the percent-encoded unix socket
path in URLs to lowercase (`%2f`), but podman-py 5.8.0's unit tests
assert the literal uppercase form (`%2F`) that requests-mock recorded.
Five tests fail with case-only `AssertionError` mismatches of the shape
`'http://%2Frun%2Fapi.sock/...' != 'http://%2frun%2Fapi.sock/...'`:

- `test_list_sparse_compat_default`
- `test_list_sparse_compat_true`
- `test_list_sparse_libpod_default`
- `test_list_sparse_libpod_false`
- `test_reload_with_compatible_options`

The library behavior is unaffected — only the test expectations are
stale. This broke the f13 build after the 2026-12-25 `nix flake update`
(nixpkgs `c96a1b6b`, python3 → 3.14) with
`error: Cannot build '/nix/store/9ldk5hzd8n0k1nd5axh2lsxafkv96bfx-python3.14-podman-5.8.0.drv'`
(observed in `../_logs/2026-12-25-myconfig-f13-140615.log`).

## What to do

1. Once the pinned nixpkgs input either carries a podman-py release with
   Python-3.14-compatible test expectations, or adds the same
   `disabledTests` itself, remove:
   - the `python314` overlay block from `flake.pkgs_overrides.nix`
     (and its table row in the header).
2. Verify with:
   `nix build .#nixosConfigurations.test-f13.pkgs.python314.pkgs.podman`
   and confirm the test suite passes (`259 passed` baseline; the five
   disabled tests must be back and green before removal).
