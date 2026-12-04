# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# llama.cpp v1.1.1 (tag v1.1.1, 1579b02545274244eb159d204218d8dfab37baf0)
# on top of the nixos-unstable llama-cpp (v1.1.0) expression.
#
# The pinned nixpkgs llama-cpp expression is still at v1.0.0, which
# predates everything that makes the models on this host servable:
#
#   - `qwen4exp` Qwen4-35B-A3B (#33626 "model: qwen4"): the `qwen4`
#     tokenizer pre-type (tiktoken ignore_merges), the Qwen4-35B arch
#     metadata, the compact "MMdd...tdML" reasoning layout, the
#     `<|im_start|>tool` role, and the Qwen4Moe* HF class aliases in
#     convert_hf_to_gguf.py. Qwen4 GGUFs do NOT load on older builds
#     (unknown tokenizer pre-type "qwen4").
#   - `inkling2_loop` arch + `inkling2v` vision projector +
#     `draft-dspark` in --spec-type (#32694/#32704).
#   - vulkan: SSM_SCAN optimizations + coopmat2 support (#32916) —
#     benefits the Gated DeltaNet layers of Qwen4/Qwen3.8-Flash-Next
#     on gfx1151.
#
# Based on the nixos-unstable llama-cpp expression (v1.1.0, already
# carrying the post-v1.0.0 packaging rework: `npmRoot = "ui/apps/chat"`,
# the matching npmDepsHash, and `cuda_nvml_dev` in cudaBuildInputs for
# the unconditional <nvml.h> include, #30672) — so unlike the previous
# nixpkgs-1.0.0-based pin, this overlay only has to move the version
# and the source; the packaging rework is inherited. The unstable
# package set is re-imported here rather than via `pkgs.nixos-unstable`
# because the llama-cpp container is a separate nixpkgs eval that does
# not import nixosModules.core (whose overlays provide that attribute).
#
# The pin overrides ALL upstream backends (llama-cpp, llama-cpp-vulkan,
# llama-cpp-rocm) the way version-check.nix requires: the `-vulkan`/`-rocm`
# attributes in nixpkgs are plain `.override { vulkanSupport/rocmSupport =
# true; }` of `llama-cpp`, so they compose with this overlay's overrideAttrs
# and land on the same revision automatically (the version-check assertion
# enforces it at eval time).
#
# NOTE: the unsloth/Inkling-2-Mini-GGUF root-layout files (`inkling2` arch,
# 24 physical layers + loop tensors) are NOT loadable by any build reproducible
# from a git tree — Unsloth's official b12588-mix-c0c3de8 prebuilts merge their
# PR pinset at CI build time, so no single source tree exists for them. Serve
# the ggml-org quants instead.
#
# See doc/TODOs/drop-llama-cpp-unsloth-inkling-fork-pin.md for removal.
{
  inputs,
  ...
}:
let
  # The expression fetches by `tag = "v${finalAttrs.version}"`, but the
  # `hash` next to it is a literal — overriding `version` alone would
  # re-fetch the tag with the v1.1.0 hash and fail. `src` is therefore
  # overridden wholesale; `npmDepsHash` recomputes `npmDeps` because
  # the expression reads it via `finalAttrs`.
  version = "1.1.1";
  tag = "v${version}";
  hash = "sha256-TbaztJwADE4M3BsdAQ/tz44UuzHWDRU6uWZWInzjgLw=";
  # Upstream npm lockfile churned between v1.1.0 and v1.1.1.
  npmDepsHash = "sha256-ogXf1Ay3TnCLbkMcXVHdZhxL3PzJdlMT+RyXpcy/Qrw=";
in
{
  nixpkgs.overlays = [
    (
      final: prev:
      let
        # The unstable package set, with the host's nixpkgs config so
        # allowUnfree (cuda_nvml_dev) applies in the container eval too.
        unstablePkgs = import inputs.nixos-unstable {
          inherit (prev) config system;
        };
      in
      {
        llama-cpp = unstablePkgs.llama-cpp.overrideAttrs (oldAttrs: {
          inherit
            version
            npmDepsHash
            ;
          src = prev.fetchFromGitHub {
            owner = "ggml-org";
            repo = "llama.cpp";
            inherit tag hash;
          };
        });
      }
    )
  ];
}
