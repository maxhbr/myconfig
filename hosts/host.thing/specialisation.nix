{
  config,
  pkgs,
  lib,
  myconfig,
  inputs,
  ...
}:
{
  imports = [
    (
      {
        lib,
        config,
        pkgs,
        ...
      }:
      {
        config = lib.mkIf (config.specialisation != { }) {
          # Config that should only apply to the default system, not the specialised ones
        };
      }
    )
  ];
  specialisation = {
    # qwen-35-122 = {
    #   inheritParentConfig = true;
    #   configuration = {
    #     services.llama-cpp = {
    #       enable = true;
    #       model = "/mnt/disk/models/Qwen3.5-122B-A10B-GGUF/Q5_K_M/Qwen3.5-122B-A10B-Q5_K_M-00001-of-00003.gguf";
    #       port = 22545;
    #       extraFlags = [
    #         "-fa"
    #         "on"
    #       ];
    #     };
    #     services.llama-cpp.settings.device = "Vulkan1";
    #   };
    # };

    # Replace the host's llama-server router on the RTX 5090
    # (`services.llama-cpp`, port 33656) with the always-on
    # ninfer-dockerized-Qwen4-35B-A3B-NVFP4-Abliterated-HC8 container
    # (myconfig.ai.ninfer, port 22545). Both bind CUDA0, so only one of
    # them can run at a time; the specialisation stops the router and
    # lets the NInfer container own the GPU instead.
    #
    # The ad-hoc home-manager llama-server_CUDA0_* wrappers stay
    # available; like a manual `ninfer-…` launch, they just fail while
    # the container holds the card.
    ninfer = {
      inheritParentConfig = true;
      configuration = {
        myconfig.ai.llmops.llama-cpp.serviceVariant = lib.mkForce null;
        myconfig.ai.ninfer.service.enable = true;
        # The router's litellm provider is gone, so the fast-model
        # default must not keep pointing at it; route it through the
        # container instead (3B-active MoE, ~517 tok/s on the 5090).
        myconfig.ai.dev.defaultFastModel = lib.mkForce "ninfer:Qwen4-35B-A3B-NVFP4-Abliterated-HC8";
      };
    };

    # Glimmer: serve the host's llama-cpp service from the fork pin
    # (../nixpkgs.overlays.llama-cpp-glimmer.nix) so the RTX 5090
    # router can load the Muse-Glimmer 1.5 vision projector. The rtx
    # Muse-Glimmer entries detect this (they compare
    # services.llama-cpp.package against the fork in
    # ../myconfig.ai.llmops.llama-cpp/default.nix) and drop their
    # per-model serverPackage, joining the router INI so they are
    # served and published to localModels/LiteLLM; their ad-hoc CUDA0
    # wrappers then run the mainline device-default build (no vision
    # ad hoc). Drop with doc/TODOs/drop-llama-cpp-glimmer-fork-pin.md.
    glimmer = {
      inheritParentConfig = true;
      configuration = {
        # CUDA flavor: the router passes `--device CUDA0`, so the fork
        # build must have a CUDA backend (the plain `llama-cpp-glimmer`
        # has none and fails with "invalid device: CUDA0").
        services.llama-cpp.package = lib.mkForce pkgs.llama-cpp-glimmer-cuda;
      };
    };

    # Replace the host's llama-server router on the RTX 5090
    # (`services.llama-cpp`, port 33656) with the always-on vLLM
    # Muse-Glimmer container (myconfig.ai.vllm.service, port 22545),
    # pinned to one benchmark profile via VLLM_PROFILE. Both bind
    # CUDA0, so only one of them can run at a time; the
    # specialisation stops the router and lets the container own the
    # GPU instead.
    #
    # Measured 2026-12-22 (~/benchmarks/muse-glimmer/vllm/):
    # - dflash-hybrid: 228.9 decode / 213.2 e2e tok/s, 80K ctx —
    #   best overall vLLM profile for mixed short/long generation.
    # - coding: 205.7 / 186.7 tok/s, 80K ctx, text-only — best at
    #   short prompts and 64K prefill.
    # The ad-hoc home-manager llama-server_CUDA0_* wrappers stay
    # available; like a manual `vllm-dockerized-Muse-Glimmer-*`
    # launch, they just fail while the container holds the card.
    vllm-glimmer-dflash-hybrid = {
      inheritParentConfig = true;
      configuration = {
        myconfig.ai.llmops.llama-cpp.serviceVariant = lib.mkForce null;
        myconfig.ai.vllm.service = {
          enable = true;
          profile = "dflash-hybrid";
        };
      };
    };

    vllm-glimmer-coding = {
      inheritParentConfig = true;
      configuration = {
        myconfig.ai.llmops.llama-cpp.serviceVariant = lib.mkForce null;
        myconfig.ai.vllm.service = {
          enable = true;
          profile = "coding";
        };
      };
    };

    # Replace the host's llama-server router on the RTX 5090
    # (`services.llama-cpp`, port 33656) with the always-on Hyperflare
    # Muse-Glimmer container (myconfig.ai.hyperflare.service, port
    # 22545), pinned to the exl3-dflash-nvfp4 profile — the same
    # `HOST_PORT=22545 hyperflare-hyperflare-dockerized-Muse-Glimmer-exl3-dflash-nvfp4 serve`
    # a manual launch runs. Both bind CUDA0, so only one of them can
    # run at a time; the specialisation stops the router and lets the
    # container own the GPU instead. LiteLLM publishes it as
    # `rtx5090:hyperflare-dockerized-Muse-Glimmer-exl3-dflash-nvfp4`.
    # The ad-hoc home-manager hyperflare launchers stay available;
    # like a manual launch, they just fail while the container holds
    # the card.
    hyperflare-glimmer-exl3-dflash-nvfp4 = {
      inheritParentConfig = true;
      configuration = {
        myconfig.ai.llmops.llama-cpp.serviceVariant = lib.mkForce null;
        myconfig.ai.hyperflare.service = {
          enable = true;
          profile = "exl3-dflash-nvfp4";
        };
      };
    };

  };
}
