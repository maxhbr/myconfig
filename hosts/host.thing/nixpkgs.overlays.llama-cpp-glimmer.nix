# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# llama.cpp pinned to ggml-org/llama.cpp commit b4db4ebf88c515e9d525c4065748741e0912e829
# (merge commit of PR #35153, "model : support Glimmer 1.5 vision and video
# (mtmd + converter)", 2026-12-18). This is NOT pushed into pkgs.llama-cpp:
# only the Muse-Glimmer-1.5-30B vision variant (myconfig.ai.llmops.llama-cpp/
# Muse-Glimmer-1.5-30B.nix) uses it, via `serverPackage`, so every other model
# stays on the mainline-pinned build (nixpkgs tag v1.1.1).
#
# Why a fork pin at all: mainline v1.1.1 loads the Muse Glimmer 1.5 TEXT side
# natively (arch `muse-glimmer` incl. the hybrid SWA KV cache via
# llama_kv_cache_iswa, plus the `dflash` drafter arch — verified against the
# tensor layouts in the official GGUFs), but the 1.5 VISION projector is a new
# mtmd type (`clip.vision.projector_type = "muse-glimmer-1.5"`,
# PROJECTOR_TYPE_MUSE_GLIMMER_1_5) that only this PR teaches llama.cpp to load.
# Without it, every image request fails with "unknown projector type".
#
# NOT covered by this pin (still an open upstream PR at pin time):
#   - ggml-org/llama.cpp#35154: `--cache-type-k-swa` / `--cache-type-v-swa`
#     (hybrid per-SWA-layer KV quantisation). The model entries therefore
#     quantise the whole KV cache uniformly via the stock -ctk/-ctv flags.
#
# ROCm/HIP feasibility (gfx1151): the PR only touches mtmd (vision) code,
# no new CUDA-specific kernels; the device-default Vulkan/ROCm builds of this
# pin work as well. The vision entries below still default to CUDA0 on the
# RTX 5090 because the mmproj adds ~1.7 GB on top of the ~15.7 GB Q4_K weights.
#
# See doc/TODOs/drop-llama-cpp-glimmer-fork-pin.md for removal, once the
# mainline pin moves past b4db4eb.
{ ... }:
let
  rev = "b4db4ebf88c515e9d525c4065748741e0912e829";
  version = "b4db4eb-glimmer";
  hash = "sha256-+7LW7yrRtrwTX4lB+OBYvILdVK9lTxnYIAXbPxFgIZk=";
  # Same fetchNpmDeps layout as the kolibri pin; the chat-UI lockfile drifted
  # from v1.1.1 upstream (npmDepsHash computed against this exact rev).
  npmRoot = "ui/apps/chat";
  npmDepsHash = "sha256-DTRhawes52okfj8z8F5fhrU7KeAOUoxyAcb1xaaRyiw=";
in
{
  nixpkgs.overlays = [
    (
      final: prev:
      let
        # The fork vendors a shader compiler (shaderc) into the Vulkan backend
        # (runtime shader compilation). Upstream pulls the sources via CMake
        # FetchContent at build time — impossible in the sandbox. The pins
        # live in ggml/src/ggml-vulkan/cmake/shaderc/sources.json at `rev`;
        # bundling them here keeps the build hermetic, and
        # GGML_VULKAN_SHADERC_SOURCE_DIR makes the fork consume the bundle
        # instead of FetchContent.
        ggmlVulkanShadercSrc =
          prev.runCommand "ggml-vulkan-shaderc-src-b64fd42"
            {
              # Shaderc v2026.4 and its DEPS revisions, mirrored from
              # sources.json at rev b4db4eb. Underscored names so the
              # builder env vars expand unambiguously in the shell.
              shaderc_tar = prev.fetchurl {
                url = "https://codeload.github.com/google/shaderc/tar.gz/b64fd42c4a2a9d501c47aca5d3571f7673a5e9cc";
                sha256 = "b0f73c2f50df5f24e78fae6d04f1e95131c65ea3ea13fd8998a317a5d632a51f";
              };
              glslang_tar = prev.fetchurl {
                url = "https://codeload.github.com/KhronosGroup/glslang/tar.gz/e1b562a8bed273a02f30b59b66a5d499793cede5";
                sha256 = "907174a24713c6202c146f164bf81783f1fbc79c8cb821a30f18f159eb980312";
              };
              spirv_tools_tar = prev.fetchurl {
                url = "https://codeload.github.com/KhronosGroup/SPIRV-Tools/tar.gz/ef96ed763b43b59b33b31b362f09a02b729fa1c9";
                sha256 = "82c62146083fd558735a3171cf97cfc47903ca7d368482e87f94bd44883c0f00";
              };
              spirv_headers_tar = prev.fetchurl {
                url = "https://codeload.github.com/KhronosGroup/SPIRV-Headers/tar.gz/04fd3caa1e8267e4d95c806cad901181728e1006";
                sha256 = "392f4801409aad9c4f1b77745f179952fd6264e4c8bd0fc1bc45dfa6807bf6d0";
              };
            }
            ''
              mkdir -p $out
              tar xf $shaderc_tar -C $out --strip-components=1
              mkdir -p $out/third_party/glslang $out/third_party/spirv-tools $out/third_party/spirv-headers
              tar xf $glslang_tar -C $out/third_party/glslang --strip-components=1
              tar xf $spirv_tools_tar -C $out/third_party/spirv-tools --strip-components=1
              tar xf $spirv_headers_tar -C $out/third_party/spirv-headers --strip-components=1
            '';

        # Build all four flavors under this pin; the vision variants run on
        # CUDA0 (RTX 5090) but a Vulkan/ROCm fallback keeps the ad-hoc
        # wrappers usable on the iGPU too. `extraAttrs` appends per-flavor
        # overrides on top of the pin.
        mk =
          args: extraAttrs:
          ((prev.llama-cpp.override args).overrideAttrs (
            oldAttrs:
            {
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
              pname = "llama-cpp-glimmer";
            }
            // extraAttrs oldAttrs
          ));
      in
      {
        llama-cpp-glimmer = mk { } (_: { });
        # The glimmer specialisation runs this build with the router's
        # `--device CUDA0`; without cudaSupport the binary has no CUDA
        # backend and llama-server exits with "invalid device: CUDA0".
        llama-cpp-glimmer-cuda = mk { cudaSupport = true; } (_: { });
        llama-cpp-glimmer-vulkan = mk { vulkanSupport = true; } (oldAttrs: {
          cmakeFlags = (oldAttrs.cmakeFlags or [ ]) ++ [
            "-DGGML_VULKAN_SHADERC_SOURCE_DIR=${ggmlVulkanShadercSrc}"
          ];
        });
        llama-cpp-glimmer-rocm = mk {
          rocmSupport = true;
          rocmGpuTargets = [ "gfx1151" ];
        } (_: { });
      }
    )
  ];
}
