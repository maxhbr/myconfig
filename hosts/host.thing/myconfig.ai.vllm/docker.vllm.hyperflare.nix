# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# NVIDIA Hyperflare (Ignition export + Rust Helios/flare serving) container
# configurations for the RTX 5090 (Blackwell SM120). A separate inference
# backend alongside vLLM/NInfer/SGLang: nothing here changes vLLM behavior.
#
# Reference upstream projects:
#   https://github.com/NVIDIA/hyperflare-inference      (Helios runtime, flare)
#   https://github.com/local-inference-lab/hyperflare-recipes
#   https://github.com/aktor-lab/hyperflare-recipes     (fork, Muse Glimmer EXL3)
#     branch feat/muse-glimmer-1p5-exl3-unified
#     recipe revision e9ca40c4, runtime revision fa06ae29d
#   https://github.com/aktor-lab/Muse-Glimmer-1.5-30B-Hyperflare
#   https://github.com/local-inference-lab/hyperflare-recipes/pull/571
#     (experimental native NVFP4 + DFlash-2, unverified on SM120)
#
# Containerization lives in ./hyperflare/ (Containerfile, export.py,
# hyperflare.sh, common.nix); see ./README.md for the full operator guide.

{
  config,
  pkgs,
  lib,
  ...
}:

let
  hyperflareCommon = import ./hyperflare/common.nix { inherit pkgs; };
  mkHyperflare = hyperflareCommon.mkHyperflareDockerized;

  # Persistent runtime cores/caches/manifests/logs default to
  # $HOME/.cache/hyperflare (persisted via myconfig.persistence.cache-directories)
  # and can be redirected with HYPERFLARE_STORAGE_DIR.
  hyperflarePort = 22550;

  # --- Checkpoints (reuse existing /models downloads where possible) -------
  exl3ModelHostPath = "/models/aktor-lab-Muse-Glimmer-1.5-30B-EXL3-4.0bpw";
  exl3ModelHfRepo = "aktor-lab/Muse-Glimmer-1.5-30B-EXL3-4.0bpw";
  assistantHostPath = "/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant";
  assistantHfRepo = "meta-models/Muse-Glimmer-1.5-30B-NVFP4-assistant";
  nvfp4ModelHostPath = "/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4";
  nvfp4ModelHfRepo = "meta-models/Muse-Glimmer-1.5-30B-NVFP4";

  # --- HF0–HF5 profile definitions ------------------------------------------
  museGlimmerHyperflareProfiles = {
    # HF0 — EXL3 4.0 plain (baseline, no MTP / no assistant)
    "exl3-plain" = {
      description = "HF0: EXL3 4.0 bpw plain, 128K ctx, 8 concurrency, FP8 KV, no speculative decoding";
      purpose = "Hyperflare baseline: ordinary decoding throughput and runtime memory";
      group = "hyperflare";
      groupLabel = "Hyperflare";
      parent = null;
      modelHostPath = exl3ModelHostPath;
      modelHfRepo = exl3ModelHfRepo;
      quantization = "exl3";
      drafterMode = "none";
      draftTokens = 0;
      speculativeGraphBudget = 0;
      adaptiveVerification = false;
      exportMode = "no-mtp";
      contextLength = 131072;
      maxConcurrency = 8;
      kvCacheDtype = "fp8";
    };

    # HF1 — EXL3 4.0 + DFlash-2 NVFP4 (official assistant)
    "exl3-dflash-nvfp4" = {
      description = "HF1: EXL3 4.0 bpw + official NVFP4 DFlash-2 assistant, 15 draft tokens, 16 graph budget";
      purpose = "Official quantized assistant; primary recommended speculative configuration";
      group = "hyperflare";
      groupLabel = "Hyperflare";
      parent = "exl3-plain";
      assistantHostPath = assistantHostPath;
      assistantHfRepo = assistantHfRepo;
      drafterMode = "nvfp4";
      drafterPrecision = "W4A16_NVFP4";
      draftTokens = 15;
      speculativeGraphBudget = 16;
      adaptiveVerification = false;
      exportMode = "mtp";
    };

    # HF2 — EXL3 4.0 + DFlash-2 MXFP8 (high-performance candidate)
    "exl3-dflash-mxfp8" = {
      description = "HF2: EXL3 4.0 bpw + DFlash-2 MXFP8 drafter, 15 draft tokens, 16 graph budget";
      purpose = "Maximum single-user generation performance (reported high-perf RTX 5090 config)";
      group = "hyperflare";
      groupLabel = "Hyperflare";
      parent = "exl3-dflash-nvfp4";
      drafterMode = "online_mxfp8";
      drafterPrecision = "online_mxfp8";
      # The upstream `install.sh --drafter mxfp8` preparation details are not
      # in the repository checkout; do not silently substitute the NVFP4
      # drafter. Requires the verified Ignition flags via
      # HYPERFLARE_EXPORT_EXTRA_ARGS_JSON (see README).
      unverifiedDrafter = true;
      unverifiedReason = "online_mxfp8 drafter preparation (install.sh --drafter mxfp8) is not documented in-repo; --drafter mxfp8 is not assumed to be an ignition flag. Provide verified exportExtraArgs.";
    };

    # HF3 — EXL3 4.0 + DFlash-2 MXFP8, 256K context
    "exl3-dflash-mxfp8-256k" = {
      description = "HF3: HF2 with 256K context";
      purpose = "Community RTX 5090 256K context configuration; long-context prefill and agent workloads";
      group = "hyperflare";
      groupLabel = "Hyperflare";
      parent = "exl3-dflash-mxfp8";
      contextLength = 262144;
    };

    # HF4 — Native Meta NVFP4 (experimental compatibility candidate)
    "nvfp4-plain" = {
      description = "HF4 (experimental): native meta-models NVFP4 target, no assistant, 128K ctx";
      purpose = "Compare Hyperflare vs vLLM with identical target weights";
      group = "hyperflare-experimental";
      groupLabel = "Hyperflare (experimental)";
      parent = null;
      modelHostPath = nvfp4ModelHostPath;
      modelHfRepo = nvfp4ModelHfRepo;
      servedModelName = "Muse-Glimmer-1.5-30B-NVFP4";
      quantization = "nvfp4";
      drafterMode = "none";
      draftTokens = 0;
      speculativeGraphBudget = 0;
      adaptiveVerification = false;
      exportMode = "no-mtp";
      contextLength = 131072;
      maxConcurrency = 8;
      kvCacheDtype = "fp8";
      experimental = true;
      blockedReason = "Native NVFP4 Hyperflare recipe is upstream PR #571 (targets Muse Glimmer 1.5 NVFP4 + DFlash-2 on DGX Spark); SM120/RTX 5090 compatibility unverified. Requires verified recipe/runtime revision overrides.";
    };

    # HF5 — Native Meta NVFP4 + DFlash-2 (experimental compatibility candidate)
    "nvfp4-dflash" = {
      description = "HF5 (experimental): native meta-models NVFP4 target + official DFlash-2 assistant, 15 draft tokens";
      purpose = "Compare equivalent native quantization + assistant against the vLLM deployment";
      group = "hyperflare-experimental";
      groupLabel = "Hyperflare (experimental)";
      parent = "nvfp4-plain";
      assistantHostPath = assistantHostPath;
      assistantHfRepo = assistantHfRepo;
      drafterMode = "nvfp4";
      drafterPrecision = "W4A16_NVFP4";
      draftTokens = 15;
      speculativeGraphBudget = 16;
      adaptiveVerification = false;
      exportMode = "mtp";
      experimental = true;
      blockedReason = "Depends on the unverified native NVFP4 Hyperflare recipe (upstream PR #571, DGX Spark); RTX 5090 SM120 compatibility unconfirmed. Requires verified recipe/runtime revision overrides.";
    };
  };

  museGlimmerHyperflareBase = {
    modelHostPath = exl3ModelHostPath;
    modelHfRepo = exl3ModelHfRepo;
    # Name exposed by the pinned Aktor Lab EXL3 recipe (recipe.py);
    # Hyperflare has no vLLM-style --served-model-name.
    servedModelName = "Muse-Glimmer-1.5-30B";
    containerName = "hyperflare-dockerized-Muse-Glimmer";
    port = hyperflarePort;
    hostBindAddress = "127.0.0.1";
    gpu = 0;
    gpuArchitecture = "sm120";
    contextLength = 131072;
    maxConcurrency = 8;
    kvCacheDtype = "fp8";
    defaultProfile = "exl3-plain";
    profiles = museGlimmerHyperflareProfiles;
    extraConfig = {
      aliases = [
        "hyperflare:muse-glimmer"
        "hyperflare:glimmer"
        "hyperflare:glimmer-plain"
        "hyperflare:glimmer-nvfp4"
        "hyperflare:glimmer-mxfp8"
        "hyperflare:glimmer-256k"
      ];
    };
  };

  hyperflareMuseGlimmer = mkHyperflare museGlimmerHyperflareBase;

  hyperflareBuildImages = pkgs.writeShellApplication {
    name = "hyperflare-build-images";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.podman
    ];
    text = ''
      set -euo pipefail
      exec ${hyperflareMuseGlimmer.hyperflarePkg}/bin/hyperflare build-images --all "$@"
    '';
  };

  benchmarkHyperflare = pkgs.writeShellApplication {
    name = "benchmark-hyperflare";
    runtimeInputs = [
      pkgs.python3
      pkgs.podman
      pkgs.curl
    ];
    text = ''
      exec ${pkgs.python3}/bin/python3 "${../../../tests/benchmark_muse.py}" --backend hyperflare "$@"
    '';
  };

  profileLauncherList = lib.mapAttrsToList (_: pkg: pkg) hyperflareMuseGlimmer.profileLaunchers;
in
{
  imports = [
    {
      # Self-contained defaults consistent with the vLLM/NInfer/SGLang
      # siblings; the llama-swap unit's Podman and NVIDIA CDI start
      # dependencies are declared in ./default.nix.
      virtualisation.podman.enable = lib.mkDefault true;
      hardware.nvidia-container-toolkit.enable = lib.mkDefault true;
    }
  ];

  config = {
    # Per-user CLI tools (mhuber) instead of environment.systemPackages:
    # build-pkg-for-host.sh builds a single entry of home.packages, so this
    # placement enables building/testing the hyperflare tooling without a
    # full system rebuild.
    services.llama-swap.settings.models = hyperflareMuseGlimmer.modelConfig;

    # Publish the Hyperflare endpoint through the same localModels registry
    # the vLLM/NInfer variants use (provider "hyperflare" on the shared
    # port 22550). Inert until a Hyperflare container is actually serving.
    myconfig.ai.llmops.localModels = [
      {
        name = "hyperflare";
        host = "localhost";
        port = hyperflarePort;
        models = [
          {
            # Default profile's shared KV capacity (exl3-plain: 131072). The
            # 256K profile raises --kv-cache-limit to 262144 at launch.
            name = "Muse-Glimmer-1.5-30B";
            contextWindow = 131072;
          }
        ];
      }
    ];

    home-manager.sharedModules = [
      {
        home.packages = [
          hyperflareMuseGlimmer.hyperflarePkg
          hyperflareBuildImages
          benchmarkHyperflare
        ]
        ++ profileLauncherList;

        # Persist exported cores / manifests / caches across reboots (same
        # mechanism as .cache/llama.cpp and .cache/huggingface).
        myconfig.persistence.cache-directories = [ ".cache/hyperflare/" ];
        programs.aichat.settings.clients = [
          {
            type = "openai-compatible";
            name = "hyperflare";
            api_base = "http://localhost:${toString hyperflarePort}/v1";
            models = [
              { name = "Muse-Glimmer-1.5-30B"; }
            ];
          }
        ];
      }
    ];
  };
}
