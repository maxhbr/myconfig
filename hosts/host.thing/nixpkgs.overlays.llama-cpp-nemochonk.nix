# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# llama.cpp pinned to upstream commit 0447d8f3f12628cf0277c253d0e3291a64922957
# (= release tag b13836, 2026-12-30) as `llama-cpp-nemochonk`.
#
# Why a pin at all: mainline merged the `nemochonk` arch (Mistral 5
# Nano / NemoChonk family, PR ggml-org/llama.cpp#35028) on 2026-12-17
# — one day AFTER the v1.2.0 tag (2026-12-16) that both the pinned
# nixpkgs and nixpkgs master ship. No newer versioned release exists
# yet, so the stock build fails to load any NemoChonk GGUF with
# "unknown architecture".
#
# This is NOT pushed into pkgs.llama-cpp: only the NemoChonk model
# entry (myconfig.ai.llmops.llama-cpp/NemoChonk-Nano-95B.nix) uses it,
# via `serverPackage`, so every other model stays on the mainline
# build of the flake.lock nixpkgs.
#
# Built as the Vulkan flavor: the entry serves on the gfx1151 iGPU via
# Vulkan0. At this rev the Vulkan backend implements every op the
# nemochonk graph needs (LIGHTNING_INDEXER head_size 128, TOP_K,
# TOP_K_MASK, GATED_DELTA_NET, GATED_LINEAR_ATTN, SSM_CONV/SCAN,
# MUL_MAT_ID with MXFP4 experts incl. RDNA3.5 coopmat variants); the
# PR's own validation was Metal/CUDA only, AMD runtime is untested —
# hence the candidate-only deployment.
#
# See doc/TODOs/drop-llama-cpp-nemochonk-pin.md for removal, once a
# versioned llama.cpp release past #35028 reaches the locked nixpkgs.
{ ... }:
let
  rev = "0447d8f3f12628cf0277c253d0e3291a64922957";
  # `version` is only used for the package name and LLAMA_BUILD_NUMBER
  # (a cosmetic string in --version output); the source is pinned by
  # `rev` via the b13836 release tag.
  version = "b13836";
  # Unpacked codeload-tarball hash (same fetchFromGitHub layout the
  # nixpkgs package uses; `vendor/` is populated in the archive, no
  # submodule fetching needed).
  hash = "sha256-zJNaYRdVeRujvHwrz06pB4Bd7Sz9pknnnPSAcbZLzzs=";
  # ui/apps/chat/package.json + package-lock.json are byte-identical
  # to the v1.2.0 tag (verified 2026-12-30), so the nixpkgs v1.2.0
  # npmDepsHash still matches.
  npmDepsHash = "sha256-DTRhawes52okfj8z8F5fhrU7KeAOUoxyAcb1xaaRyiw=";
in
{
  nixpkgs.overlays = [
    (
      final: prev:
      let
        nemochonkPin =
          (prev.llama-cpp.override {
            vulkanSupport = true;
          }).overrideAttrs
            (oldAttrs: {
              inherit
                version
                npmDepsHash
                ;
              src = prev.fetchFromGitHub {
                owner = "ggml-org";
                repo = "llama.cpp";
                inherit rev hash;
              };
              pname = "llama-cpp-nemochonk";
            });
      in
      {
        llama-cpp-nemochonk = nemochonkPin;
      }
    )
  ];
}
