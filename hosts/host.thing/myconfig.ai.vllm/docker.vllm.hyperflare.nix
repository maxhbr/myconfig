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
  myconfig,
  ...
}:

let
  hyperflareCommon = import ./hyperflare/common.nix { inherit pkgs; };
  mkHyperflare = hyperflareCommon.mkHyperflareDockerized;

  # Persistent runtime cores/caches/manifests/logs default to
  # $HOME/.cache/hyperflare (persisted via myconfig.persistence.cache-directories)
  # and can be redirected with HYPERFLARE_STORAGE_DIR.
  # The ad-hoc profile launchers and the always-on service
  # (myconfig.ai.hyperflare.service) share the one ad-hoc CUDA port with
  # the vLLM/NInfer/SGLang launchers: only one container can run at a
  # time.
  hyperflarePort = 22545;

  # --- Checkpoints (reuse existing /models downloads where possible) -------
  exl3ModelHostPath = "/models/aktor-lab-Muse-Glimmer-1.5-30B-EXL3-4.0bpw";
  exl3ModelHfRepo = "aktor-lab/Muse-Glimmer-1.5-30B-EXL3-4.0bpw";
  assistantHostPath = "/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant";
  assistantHfRepo = "meta-models/Muse-Glimmer-1.5-30B-NVFP4-assistant";

  # --- HF profiles (measured 2026-12-22, RTX 5090, suite standard) ---------
  # exl3-plain (HF0): 87.4 decode / 86.7 e2e tok/s.
  # exl3-dflash-nvfp4 (HF1): 182.6 decode / 104.6 e2e tok/s at 128K — adopted default (now served with a 512K shared KV pool, unmeasured).
  # HF2/HF3 (unverifiable MXFP8 drafter) and HF4/HF5 (experimental native
  # NVFP4, upstream PR #571) were pruned: they never produced numbers and
  # their guards could not be lifted with in-repo information.
  museGlimmerHyperflareProfiles = {
    # HF0 — EXL3 4.0 plain (reference, no MTP / no assistant)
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

    # HF1 — EXL3 4.0 + DFlash-2 NVFP4 (official assistant; adopted default)
    "exl3-dflash-nvfp4" = {
      description = "HF1: EXL3 4.0 bpw + official NVFP4 DFlash-2 assistant, 15 draft tokens, 16 graph budget, 512K shared KV";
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
      # Serving-only (not part of the exported core's identity): the
      # 512K pool reuses the core exported for the 128K profile.
      contextLength = 524288;
      kvCacheLimit = 524288;
    };

    # HF1-256k — HF1 with a 256K shared KV pool (half the default's).
    # contextLength and
    # kvCacheLimit are serving-only (not part of the exported core's
    # identity), so this reuses the exl3-dflash-nvfp4 core: no
    # re-export. The pool is shared across maxConcurrency sequences,
    # so 262144 is a total budget, not a per-request guarantee.
    "exl3-dflash-nvfp4-256k" = {
      description = "HF1-256k: EXL3 4.0 bpw + official NVFP4 DFlash-2 assistant, 15 draft tokens, 16 graph budget, 256K shared KV";
      purpose = "Intermediate-KV variant of the adopted default; only the shared KV pool differs, the exported core is shared";
      group = "hyperflare";
      groupLabel = "Hyperflare";
      parent = "exl3-dflash-nvfp4";
      contextLength = 262144;
      kvCacheLimit = 262144;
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
    contextLength = 524288;
    maxConcurrency = 8;
    kvCacheDtype = "fp8";
    defaultProfile = "exl3-dflash-nvfp4";
    profiles = museGlimmerHyperflareProfiles;
    extraConfig = {
      aliases = [
        "hyperflare:muse-glimmer"
        "hyperflare:glimmer"
        "hyperflare:glimmer-plain"
        "hyperflare:glimmer-nvfp4"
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

  # Boot-time deployment of the Muse-Glimmer Hyperflare container (what
  # the `hyperflare-glimmer-*` specialisation on this host serves instead
  # of the llama-server router). Runs the very same profile launcher as
  # a manual invocation, as the regular user: Podman stays rootless, so
  # the container, its image and the exported cores live in the user's
  # storage, not root's.
  options.myconfig.ai.hyperflare.service = {
    enable = lib.mkEnableOption "deploying the ${museGlimmerHyperflareBase.containerName} Hyperflare container as an always-on rootless-Podman systemd service on port ${toString hyperflarePort}";
    profile = lib.mkOption {
      type = lib.types.str;
      default = "exl3-dflash-nvfp4";
      description = ''
        Profile the service pins the Muse-Glimmer container to
        (see museGlimmerHyperflareProfiles; inspect with
        `hyperflare list-profiles`).
      '';
    };
    port = lib.mkOption {
      type = lib.types.port;
      default = hyperflarePort;
      description = ''
        Host port the service binds the container to (HOST_PORT).
        Defaults to the shared ad-hoc CUDA port the manual profile
        launchers and the vLLM/NInfer/SGLang launchers use, so only
        one of them can run at a time.
      '';
    };
  };

  config = lib.mkMerge [
    {
      # Per-user CLI tools (mhuber) instead of environment.systemPackages:
      # build-pkg-for-host.sh builds a single entry of home.packages, so this
      # placement enables building/testing the hyperflare tooling without a
      # full system rebuild.
      services.llama-swap.settings.models = hyperflareMuseGlimmer.modelConfig;

      # Publish the Hyperflare endpoint through the same localModels registry
      # the vLLM/NInfer variants use (provider "hyperflare" on the shared
      # ad-hoc port 22545). Inert until a Hyperflare container is actually
      # serving.
      myconfig.ai.llmops.localModels = [
        {
          name = "hyperflare";
          host = "localhost";
          port = hyperflarePort;
          models = [
            {
              # Default profile's shared KV capacity (524288). The
              # exl3-dflash-nvfp4-256k profile lowers --kv-cache-limit
              # to 262144 at launch (same exported core).
              name = "Muse-Glimmer-1.5-30B";
              contextWindow = 524288;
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
    }

    # Boot-time deployment of the Muse-Glimmer container (what the
    # `hyperflare-glimmer-*` specialisation on this host serves instead
    # of the llama-server router). Same launcher and lifecycle as a
    # manual invocation: Podman runs rootless under the regular user.
    # Unlike the vLLM/NInfer launchers there is no in-script image
    # build or export, so the runtime image and the profile's exported
    # core must already exist (`hyperflare-build-images`, then
    # `hyperflare run <profile>` once); `serve` refuses to start
    # without them.
    (lib.mkIf config.myconfig.ai.hyperflare.service.enable (
      let
        serviceProfile = config.myconfig.ai.hyperflare.service.profile;
        servicePort = config.myconfig.ai.hyperflare.service.port;
        launcherName = "hyperflare-${museGlimmerHyperflareBase.containerName}-${serviceProfile}";
        # contextLength is inherited through the profile parent chain
        # (common.nix resolveProfile); fall back to the base default.
        profileContextLength =
          name:
          let
            p = museGlimmerHyperflareProfiles.${name};
          in
          if p ? contextLength then
            p.contextLength
          else if (p.parent or null) == null then
            museGlimmerHyperflareBase.contextLength
          else
            profileContextLength p.parent;
      in
      {
        systemd.services.hyperflare-muse-glimmer = {
          description = "Hyperflare Muse-Glimmer-1.5-30B (${serviceProfile}, rootless Podman)";
          wantedBy = [ "multi-user.target" ];
          wants = [ "nvidia-container-toolkit-cdi-generator.service" ];
          after = [ "nvidia-container-toolkit-cdi-generator.service" ];
          # Rootless Podman resolves its user runtime directory through
          # XDG_RUNTIME_DIR, which a system unit does not set on its own.
          # The user has linger enabled, so /run/user/<uid> exists at
          # boot without a login session.
          environment = {
            XDG_RUNTIME_DIR = "/run/user/${toString config.users.users."${myconfig.user}".uid}";
            # HOST_PORT pins the container to the service's configured
            # port; with the default it matches the launchers' shared
            # ad-hoc port.
            HOST_PORT = toString servicePort;
          };
          serviceConfig = {
            User = myconfig.user;
            ExecStart = "${hyperflareMuseGlimmer.profileLaunchers.${serviceProfile}}/bin/${launcherName} serve";
            Restart = "on-failure";
            RestartSec = "10s";
          };
        };

        # Provider "rtx5090" + the profile launcher's name make LiteLLM
        # expose this as `rtx5090:hyperflare-dockerized-Muse-Glimmer-<profile>`
        # (model_name = "<provider>:<model>" in services.litellm). The
        # localModels model name is forwarded upstream as `model`, so it
        # must be a name `flare` accepts for the exported core.
        myconfig.ai.llmops.localModels = [
          {
            name = "rtx5090";
            host = "localhost";
            port = servicePort;
            models = [
              {
                name = "hyperflare-dockerized-Muse-Glimmer-${serviceProfile}";
                contextWindow = profileContextLength serviceProfile;
              }
            ];
          }
        ];
      }
    ))
  ];
}
