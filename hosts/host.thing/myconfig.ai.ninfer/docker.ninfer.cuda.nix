# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# CUDA (NVIDIA RTX 5090) NInfer Podman configuration.
#
# Modelled on ../myconfig.ai.vllm/docker.vllm.cuda.nix's
# `vllmQwen38_27B_NVFP4` variant, but using NInfer
# (https://github.com/Neroued/ninfer) instead of vLLM. Serves
# Qwen3.8-27B NVFP4 (https://huggingface.co/neroued/Qwen3.8-27B-nvfp4-NInfer)
# and the Qwen4-35B-A3B NVFP4 Abliterated HC8 v3 artifact
# (https://huggingface.co/WaveCut/Qwen4-35B-A3B-NVFP4-Abliterated-NInfer-v3)
# on the same host port (22545) as the CUDA vLLM variants, so llama-swap
# can swap the engines in and out on the same GPU.

{
  config,
  pkgs,
  lib,
  myconfig,
  ...
}:

let
  common = import ./common.nix {
    inherit pkgs lib;
  };
  mkNinfer = common.mkNinferDockerized;

  port = 22545;
  # Public OpenAI-facing model id (the engine accepts exactly one).
  # Uses the generic "localhost:<port>" name so clients that address
  # the container port directly work without knowing the internal
  # name: the { port = 22545; } entry in myconfig.ai.llmops.localModels
  # (host.thing/default.nix) becomes the "localhost:22545" model on
  # http://localhost:22545/v1 in pi-coding-agent, mirroring the vLLM
  # variants that serve "localhost:$HOST_PORT" alongside their names.
  # Also the model name the aichat client below uses; overridable at
  # launch via the MODEL_ID env var.
  modelId = "localhost:${toString port}";

  # --- Qwen3.8-27B NVFP4 (NInfer artifact) ---
  # The model subvolume is mounted writable at /home/mhuber/models and
  # read-only at /models: downloads write through the former, serving
  # (checks, checksum, bind mount) reads through the latter.
  ninferQwen38_27B_NVFP4 = mkNinfer {
    modelDownloadDir = "/home/mhuber/models/neroued-Qwen3.8-27B-nvfp4-NInfer";
    modelHostDir = "/models/neroued-Qwen3.8-27B-nvfp4-NInfer";
    modelFilename = "qwen3_8_27b_nvfp4.ninfer";
    # Published SHA-256 (model card / README table / SHA256SUMS).
    modelSha256 = "bb3360522a06e136e0367f5703414d26272b7285c8a6ab6194135c17dbd81b32";
    modelHfRepo = "neroued/Qwen3.8-27B-nvfp4-NInfer";
    inherit modelId;
    servedModelName = "Qwen3.8-27B-NVFP4";
    containerName = "ninfer-dockerized-Qwen3.8-27B-NVFP4";
    inherit port;
    # Half of the published saturated RTX 5090 context (252,928, the
    # factory default) so the INT8 KV cache has headroom on the card.
    # Overridable at launch via MAX_CONTEXT.
    maxContext = 126464;
    # Pinned engine source (master @ 2026-08-19); newer than the
    # artifact's minimum_revision (5d2c1f55, see artifact-manifest.json).
    # The image is built from this revision on first launch.
    ninferGitRef = "feaf4dd0983fdaeb2ba4c06eec6da350e644fb3a";
    # This variant is the primary (and only) NInfer model, so it claims
    # the bare "ninfer" alias. llama-swap hard-fails on duplicate
    # aliases, so none of the vLLM-variant aliases (localhost:22545,
    # vllm:*, the bare model names) are reused.
    extraConfig = {
      aliases = [ "ninfer" ];
    };
  };

  # --- Qwen4-35B-A3B NVFP4 Abliterated HC8 (NInfer-all v3 artifact) ---
  # Requires the NInfer-all fork (stock NInfer refuses v3 artifacts of
  # this family); its image is built under its own tag so the 27B
  # variant's `ninfer:local` is left untouched. The HC8 file keeps the
  # hyper-connection matrices as ggml Q8_0 rows (21.46 GiB vs 21.77 GiB):
  # ~6% faster decode without drafts for 0.15% more perplexity, and the
  # file the upstream launcher profiles benchmark (517 tok/s with
  # automatic MTP on an RTX 5090).
  ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8 = mkNinfer {
    modelDownloadDir = "/home/mhuber/models/WaveCut-Qwen4-35B-A3B-NVFP4-Abliterated-NInfer-v3";
    modelHostDir = "/models/WaveCut-Qwen4-35B-A3B-NVFP4-Abliterated-NInfer-v3";
    modelFilename = "Qwen4-35B-A3B-NVFP4-Abliterated-HC8-ninfer-v3.ninfer";
    # SHA256SUMS of the repo; pins the 2026-12-07 MTP block update.
    modelSha256 = "ad0dd507f236ab3d0c9e1b0f53beb2bf27e2969e167325be9deb55bdde7fe681";
    modelHfRepo = "WaveCut/Qwen4-35B-A3B-NVFP4-Abliterated-NInfer-v3";
    # Artifact-unique id; must differ from the 27B's "localhost:22545"
    # because the engine accepts exactly one model and llama-swap fails
    # on duplicate aliases (the factory claims "ninfer:<modelId>").
    modelId = "Qwen4-35B-A3B-NVFP4-Abliterated-HC8";
    servedModelName = "Qwen4-35B-A3B-NVFP4-Abliterated-HC8";
    containerName = "ninfer-dockerized-Qwen4-35B-A3B-NVFP4-Abliterated-HC8";
    inherit port;
    # The 35B-A3B stores about a third of the 27B's KV per token, so the
    # full 262,144-token context fits the RTX 5090.
    maxContext = 262144;
    ninferImage = "ninfer-all:2026-12-12.5";
    ninferGitRef = "de750a70ffbd37810e4a56bc2e63213243a2d115"; # 2026-12-12.5
    ninferRepo = "https://github.com/iamwavecut/ninfer-all.git";
    containerCommand = "serve";
    # The artifact records its hashed n-gram table by digest and refuses
    # to start without it. Upstream's model-catalog and qwen4-35b-a3b.ini
    # pair it with the recommended BF16 table (read from its file
    # through the page cache; costs disk, not GPU memory). The model
    # names the Q8_0 table, so the engine logs a benign warning.
    ngramTableDownloadDir = "/home/mhuber/models/WaveCut-Qwen4-35B-A3B-ngram-table-NInfer-v3";
    ngramTableHostDir = "/models/WaveCut-Qwen4-35B-A3B-ngram-table-NInfer-v3";
    ngramTableFilename = "Qwen4-35B-A3B-ngram-table-BF16-ninfer-v3.ninfer";
    ngramTableSha256 = "2dae82829102881527d4f8401146638d121c784cdbd622dd7661d9a6ae3d5c7b";
    ngramTableHfRepo = "WaveCut/Qwen4-35B-A3B-ngram-table-NInfer-v3";
  };
in
{
  imports = [
    {
      # Self-contained defaults (consistent with the vLLM siblings);
      # the llama-swap unit's Podman and NVIDIA CDI start dependencies
      # are declared in ../myconfig.ai.vllm/default.nix so they are not
      # duplicated.
      virtualisation.podman.enable = lib.mkDefault true;
      # NVIDIA CDI specs come from the same generator that served Docker.
      hardware.nvidia-container-toolkit.enable = lib.mkDefault true;
    }
  ];

  options.myconfig.ai.ninfer.service.enable =
    lib.mkEnableOption "deploying the ${ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.servedModelName} container as an always-on rootless-Podman systemd service on port ${toString port}";

  config = lib.mkMerge [
    {
      environment.systemPackages = [
        ninferQwen38_27B_NVFP4.ninferPkg
        ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.ninferPkg
      ];

      services.llama-swap.settings.models =
        ninferQwen38_27B_NVFP4.modelConfig // ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.modelConfig;

      # Declared next to the variant above (rather than in
      # host.thing/default.nix) so this pull spec isn't silently left
      # behind (and still downloaded) if the variant is ever dropped.
      myconfig.ai.llmops.pull_models.models."/home/mhuber/models" = [
        "neroued/Qwen3.8-27B-nvfp4-NInfer" # ninferQwen38_27B_NVFP4
        # Only the HC8 artifact of the repo; a whole-repo pull would also
        # fetch the plain 21.77 GiB file.
        "WaveCut/Qwen4-35B-A3B-NVFP4-Abliterated-NInfer-v3/Qwen4-35B-A3B-NVFP4-Abliterated-HC8-ninfer-v3.ninfer" # ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8
        "WaveCut/Qwen4-35B-A3B-ngram-table-NInfer-v3/Qwen4-35B-A3B-ngram-table-BF16-ninfer-v3.ninfer" # ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8 (n-gram table)
      ];

      home-manager.sharedModules = [
        {
          programs.aichat.settings.clients = [
            {
              type = "openai-compatible";
              name = "ninfer";
              # Points straight at the container port (like the vllm
              # client), so the model name is the served public model
              # id, not a llama-swap alias.
              api_base = "http://localhost:${toString port}/v1";
              models = [
                { name = modelId; }
                { name = ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.modelId; }
              ];
            }
          ];
        }
      ];
    }

    # Boot-time deployment of the HC8 container (what the `ninfer`
    # specialisation on this host serves instead of the llama-server
    # router). Runs the very same launcher as a manual invocation, as
    # the regular user: Podman stays rootless, so the container and
    # its image live in the user's storage, not root's.
    (lib.mkIf config.myconfig.ai.ninfer.service.enable {
      systemd.services.ninfer-hc8 = {
        description = "NInfer ${ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.servedModelName} (rootless Podman)";
        wantedBy = [ "multi-user.target" ];
        wants = [ "nvidia-container-toolkit-cdi-generator.service" ];
        after = [ "nvidia-container-toolkit-cdi-generator.service" ];
        # Rootless Podman resolves its user runtime directory through
        # XDG_RUNTIME_DIR, which a system unit does not set on its own.
        # The user has linger enabled, so /run/user/<uid> exists at
        # boot without a login session.
        environment.XDG_RUNTIME_DIR = "/run/user/${toString config.users.users."${myconfig.user}".uid}";
        serviceConfig = {
          User = myconfig.user;
          # First start downloads the artifact and builds the image if
          # missing (BUILD_IMAGE=1), so a cold machine can take tens of
          # minutes before the endpoint answers.
          ExecStart = "${ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.ninferPkg}/bin/${ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.containerName}";
          Restart = "on-failure";
          RestartSec = "10s";
        };
      };

      myconfig.ai.llmops.localModels = [
        {
          name = "ninfer";
          host = "localhost";
          inherit port;
          models = [
            {
              # The public model id the container accepts, not a
              # llama-swap alias.
              name = ninferQwen4_35B_A3B_NVFP4_Abliterated_HC8.modelId;
              contextWindow = 262144;
            }
          ];
        }
      ];
    })
  ];
}
