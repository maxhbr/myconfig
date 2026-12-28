# Drop the pr605331 llama-cpp shaderc-sources PR override

The Vulkan build of `llama-cpp-1.2.0` failed on the remote builder
(`../_logs/2026-12-27-myconfig-thing-175303.log`): llama.cpp's
`ggml-vulkan-shaderc-build` external project ran `FetchContent` against
`https://codeload.github.com/google/shaderc/tar.gz/...` (plus glslang,
spirv-tools, spirv-headers), which cannot work inside the Nix build
sandbox (`Could not resolve host: codeload.github.com`).

Upstream fix: nixpkgs PR
[NixOS/nixpkgs#605331 "llama-cpp: add shaderc sources for vulkan build"](https://github.com/NixOS/nixpkgs/pull/605331),
merged to master as `fee8ad71f4561660f642986f15574cf8efc15da7`
(2026-12-26). It prefetches a shaderc checkout laid out like
`utils/git-sync-deps` and passes
`-DGGML_VULKAN_SHADERC_SOURCE_DIR=<store path>` in `cmakeFlags`.

## What to remove

- The `pr605331` input in `flake.nix` (inputs block, "PR overrides"
  section).
- The `llama-cpp` overlay entry in `flake.pkgs_from_prs.nix`
  (`{ input = "pr605331"; pkg = "llama-cpp"; maxVersion = null; }`)
  and its row in the usage table in the same file's header comment.
- The `(import ../../../flake.pkgs_from_prs.nix { inherit inputs; })`
  entry in the `llama-cpp-33657` container's `imports`
  (`hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`) —
  without it the container eval falls back to the stock nixpkgs
  `llama-cpp`, which fetches shaderc from the network at build time.
- The `pr605331` node in `flake.lock` (drops automatically via
  `nix flake lock` / next `nix flake update` after removing the input).

Only the base `llama-cpp` is swapped; `llama-cpp-vulkan` (used by
`myconfig.ai.llmops.llama-cpp` via
`modules/myconfig.ai.llmops/myconfig.ai.llmops.llama-cpp/lib/devices.nix`)
is `llama-cpp.override { vulkanSupport = true; }` in nixpkgs
(`pkgs/by-name/ll/llama-cpp-vulkan/package.nix`) and inherits the fix.

The overlay is applied twice: once for the host eval (via `nixosModules.core`
in `flake.nix`) and once inside the `llama-cpp-33657` container
(`hosts/host.thing/myconfig.ai.llmops.llama-cpp/default.nix`), whose
separate `eval-config.nix` instance does not see host-level
`nixpkgs.overlays`.

## When

The pinned `nixos-unstable` input (`08188e7`, 2026-12-26) predates the
fix and is ~5272 commits behind master; `nixos-unstable-small` also does
not contain it yet. Remove the override once the pinned nixpkgs input
advances past `fee8ad71` — i.e. after the next `nix flake update` that
moves `nixos-unstable`.

Note: `maxVersion` stays `null` because both the PR tree and the pinned
nixpkgs report `llama-cpp` version `1.2.0` — a version guard cannot
self-disable the overlay. The removal is manual.

## Verify

- The fix is present without the overlay:
  ```bash
  nix eval --impure --raw --expr '
    let
      f = (builtins.getFlake "git+file:///home/mhuber/myconfig/myconfig");
      p = f.nixosConfigurations.test-thing.pkgs;
      flags = builtins.concatStringsSep " " p.llama-cpp-vulkan.cmakeFlags;
    in builtins.toString (builtins.match ".*GGML_VULKAN_SHADERC_SOURCE_DIR.*" flags)'
  ```
  must print `GGML_VULKAN_SHADERC_SOURCE_DIR` (empty string = fix missing,
  the build would fetch from the network again).
- Rebuild one affected host afterwards:
  ```bash
  nix build -L .#nixosConfigurations.test-thing.config.system.build.toplevel
  ```
