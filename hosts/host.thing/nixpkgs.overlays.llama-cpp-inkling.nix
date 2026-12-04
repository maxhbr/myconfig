# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# llama.cpp pinned to ggml-org mainline tag v1.1.1
# (1579b02545274244eb159d204218d8dfab37baf0, "llama.cpp : bump version to
# 1.1.1", #33672). The pinned nixpkgs llama-cpp 1.0.0 (v1.0.0, 2026-11-13)
# predates everything below, so this pin is what makes these servable:
#
#   - `qwen4exp` Qwen4-35B-A3B (#33626 "model: qwen4"): the `qwen4`
#     tokenizer pre-type (tiktoken ignore_merges), the Qwen4-35B arch
#     metadata, the compact "MMdd...tdML" reasoning layout, the
#     `<|im_start|>tool` role, and the Qwen4Moe* HF class aliases in
#     convert_hf_to_gguf.py. Qwen4 GGUFs do NOT load on older builds
#     (unknown tokenizer pre-type "qwen4").
#   - `inkling2_loop` arch + `inkling2v` vision projector +
#     `draft-dspark` in --spec-type (#32694/#32704, previously pinned
#     at 690b87d — kept by moving the pin forward monotonically).
#   - vulkan: SSM_SCAN optimizations + coopmat2 support (#32916) —
#     benefits the Gated DeltaNet layers of Qwen4/Qwen3.8-Flash-Next
#     on gfx1151.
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
{ ... }:
let
  rev = "1579b02545274244eb159d204218d8dfab37baf0";
  # `version` is only used for the package name and LLAMA_BUILD_NUMBER (a
  # cosmetic string in --version output); the source is pinned by `rev`.
  version = "1.1.1";
  hash = "sha256-TbaztJwADE4M3BsdAQ/tz44UuzHWDRU6uWZWInzjgLw=";
  # Upstream moved the web UI from tools/ui to ui/apps/chat after v1.0.0, so
  # the nixpkgs npmRoot (tools/ui) no longer applies. The npmDepsHash is
  # pinned for the rev above (verified via fetchNpmDeps against the tarball).
  npmRoot = "ui/apps/chat";
  npmDepsHash = "sha256-ogXf1Ay3TnCLbkMcXVHdZhxL3PzJdlMT+RyXpcy/Qrw=";
in
{
  nixpkgs.overlays = [
    (final: prev: {
      llama-cpp = prev.llama-cpp.overrideAttrs (oldAttrs: {
        inherit
          version
          npmRoot
          npmDepsHash
          ;
        src = prev.fetchFromGitHub {
          owner = "ggml-org";
          repo = "llama.cpp";
          inherit rev hash;
        };
        # ggml-cuda.cu includes <nvml.h> unconditionally after v1.0.0
        # (SKU-aware FP16/BF16 accumulation gating, #30672); the NVML
        # usage is dlopen'd at runtime, only the header is needed at
        # build time. nixpkgs' cudaBuildInputs does not ship it. Added
        # unconditionally: `cudaSupport` is a callPackage argument and
        # invisible to overrideAttrs, the header-only `cuda_nvml_dev` is
        # closure-cheap, and this way the `.override { cudaSupport =
        # true; }` variant that lib/devices.nix builds inherits the fix.
        buildInputs = (oldAttrs.buildInputs or [ ]) ++ [ prev.cudaPackages.cuda_nvml_dev ];
      });
    })
  ];
}
