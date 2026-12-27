# Drop the python3.14 fastmcp disabledTests override

The overlay in `flake.pkgs_overrides.nix` (attribute `python314`, via
the interpreter's `packageOverrides`) appends `test_storage_data_structure`
to `disabledTests` of the nixpkgs `python314.pkgs.fastmcp` (3.4.7)
derivation. The override goes through `packageOverrides` so the
interpreter derivation keeps its outPath (no rebuild cascade). It applies
to version 3.4.7 only, so a fastmcp bump runs the test again.

Introduced by commit `e278d5b0c5`.

## Why the override exists

fastmcp 3.4.7's
`tests/server/auth/test_oauth_proxy_storage.py::TestOAuthProxyStorage::test_storage_data_structure`
compares the raw stored OAuth client record against a hardcoded dict.
That dict lacks the mcp SDK's `issuer` field (present in the mcp 1.30.0
that `mcp-nixos` builds against) on
`OAuthClientInformationFull` (SEP-2352), so the SDK's `model_dump()`
emits one key more than the test expects:

```
E   AssertionError: assert {'allowed_red...-client', ...} == {'redirect_ur...['code'], ...}
E     Omitting 22 identical items, use -v to show
E     Left contains 1 more item:
E     {'issuer': None}
```

Library behavior is unaffected — only the test snapshot is stale. The
failure breaks `python3.14-fastmcp-3.4.7` and, through it, `mcp-nixos`
and the f13 toplevel (opencode.json → mcp-nixos → fastmcp) since the
2026-12-25 `nix flake update` to nixos-unstable `cdaea04`:

```
error: Cannot build '/nix/store/40m91kyg5bxy3k7xf3nip79asxk9p2dj-python3.14-fastmcp-3.4.7.drv'.
error: Cannot build '/nix/store/d1j8w7d1xgrfvx2qr94akpv045vwb3zd-mcp-nixos-3.0.2.drv'.
```

(observed in `../_logs/2026-12-25-myconfig-f13-150709.log` and
`../_logs/2026-12-26-myconfig-f13-103853.log`).

## Upstream state (verified 2026-12-26)

- Reported upstream as
  [NixOS/nixpkgs#607352](https://github.com/NixOS/nixpkgs/issues/607352)
  ("mcp-nixos: Build is broken", filed 2026-12-25 against `cdaea04`) —
  same test, same assertion. No fixing nixpkgs PR merged at the time of
  writing; the fastmcp 4.x bump
  ([nixpkgs PR#563493](https://github.com/NixOS/nixpkgs/pull/563493))
  is still open.
- Upstream fastmcp fixed the test on main (the snapshot gained
  `"issuer": None`), but no 3.4.x release carries it: the 3.4.x line
  runs up to v3.4.17 (2026-12-22) and its
  `tests/server/auth/test_oauth_proxy_storage.py` still has no
  `issuer` key (verified against the v3.4.17 tag).

## What to do

1. Once the pinned nixpkgs input either carries a fastmcp release
   whose test snapshot includes the `issuer` key (fastmcp 4.x, or a
   3.4.x release carrying the upstream test fix — verify with:
   `curl -s https://raw.githubusercontent.com/PrefectHQ/fastmcp/<tag>/tests/server/auth/test_oauth_proxy_storage.py | grep -n '"issuer"'`),
   or disables the test itself, remove:
   - the `python314` fastmcp overlay block from `flake.pkgs_overrides.nix`
     (and its table row in the header).
2. Verify with:
   `nix build .#nixosConfigurations.test-f13.pkgs.mcp-nixos`
   and confirm the fastmcp suite passes with
   `test_storage_data_structure` back and green before removal.
