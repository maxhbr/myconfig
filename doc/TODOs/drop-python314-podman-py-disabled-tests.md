# Drop the python3.14 podman-py disabledTests override

The overlay in `flake.pkgs_overrides.nix` (attribute `python314`, via
the interpreter's `packageOverrides`) appends five test names to
`disabledTests` of the nixpkgs `python314.pkgs.podman` (podman-py 5.8.0)
derivation. The override goes through `packageOverrides` so the
interpreter derivation keeps its outPath (no rebuild cascade).

## Why the override exists

Under Python 3.14 the recorded request URL keeps the uppercase `%2F` of
the percent-encoded unix socket path, but podman-py 5.8.0's unit tests
lowercase the *expected* side of the URL comparison
(`tests.LIBPOD_URL.lower()`). Five tests fail with case-only `AssertionError`
mismatches of the shape
`'http://%2Frun%2Fapi.sock/...' != 'http://%2frun%2fapi.sock/...'`:

- `test_list_sparse_compat_default`
- `test_list_sparse_compat_true`
- `test_list_sparse_libpod_default`
- `test_list_sparse_libpod_false`
- `test_reload_with_compatible_options`

The library behavior is unaffected — only the test expectations are
stale. This broke the f13 build after the 2026-12-25 `nix flake update`
(nixpkgs `cdaea04` → python3 = python3.14; the failing toplevel was
`27.05.20261224.cdaea04`) with
`error: Cannot build '/nix/store/9ldk5hzd8n0k1nd5axh2lsxafkv96bfx-python3.14-podman-5.8.0.drv'`
(observed in `../_logs/2026-12-25-myconfig-f13-140615.log`).

## Upstream state (verified 2026-12-26)

The fix exists upstream as containers/podman-py commit
`649e91b8fd462d2c1fce54c1d905d3b11c41f7af` ("tests: compare
requests_mock URLs with normalized_url()", 2026-09-24): it adds
`tests.normalized_url()` (case-insensitive comparison of *both* sides)
and converts the five affected tests to use it. However, it landed on
main *after* the `v5.8.0` tag (published 2026-03-25) and **no newer
tag has been released since** (v5.8.0 is still the latest). The pinned
nixpkgs (`cdaea04`) builds from the v5.8.0 tag without the fix.
nixpkgs master carries it as a patch since NixOS/nixpkgs#607418 (merged
2026-12-26, merge commit `3efdbf9be582`).

## What to do

1. Once the pinned nixpkgs input contains `3efdbf9be582`, carries a
   podman-py release
   that contains upstream commit `649e91b` (the next tag after v5.8.0
   will — verify with:
   `curl -s https://raw.githubusercontent.com/containers/podman-py/<tag>/podman/tests/__init__.py | grep normalized_url`),
   or adds the same `disabledTests` itself, remove:
   - the `python314` podman overlay block from `flake.pkgs_overrides.nix`
     (and its table row in the header).
2. Verify with:
   `nix build .#nixosConfigurations.test-f13.pkgs.python314.pkgs.podman`
   and confirm the test suite passes (`259 passed` is the count with
   the five tests disabled; they must be back and green).

The workaround was introduced in f16cf70d308d1b9a2533cba87ae15380f9a45661
("ignore failing tests builds on latest nixpkgs").
