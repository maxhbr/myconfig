# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# CUDA (NVIDIA RTX 5090) vLLM configurations
# Container runtime: Podman (NVIDIA GPU access via CDI; the
# nvidia-container-toolkit cdi-generator service provides the specs).

{
  config,
  pkgs,
  lib,
  myconfig,
  ...
}:

let
  common = import ./common.nix { inherit pkgs; };
  mkVllm = common.mkCudaVllmDockerized;

  # --- Variant 1: Qwen3.8-27B-NVFP4 (base) ---
  vllmQwen38_27B_NVFP4 = mkVllm {
    modelHostPath = "/models/unsloth-Qwen3.8-27B-NVFP4";
    modelHfRepo = "unsloth/Qwen3.8-27B-NVFP4";
    servedModelName = "Qwen3.8-27B-NVFP4";
    containerName = "vllm-dockerized-Qwen3.8-27B-NVFP4";
    port = 22545;
    maxModelLen = 185024;
    extraConfig = { };
  };

  # --- Variant 2: Qwen3.8-27B-MTP-NVFP4 (multi-token prediction) ---
  # NOTE: upstream renamed the repo suffix order from
  # `Text-NVFP4-MTP` (3.6) to `MTP-NVFP4` (3.8); functionally
  # equivalent (NVFP4 weights + MTP draft head).
  # https://huggingface.co/sakamakismile/Qwen3.8-27B-MTP-NVFP4
  vllmQwen38_27B_MTP_NVFP4 = mkVllm {
    modelHostPath = "/models/sakamakismile-Qwen3.8-27B-MTP-NVFP4";
    modelHfRepo = "sakamakismile/Qwen3.8-27B-MTP-NVFP4";
    servedModelName = "Qwen3.8-27B-MTP-NVFP4";
    containerName = "vllm-dockerized-Qwen3.8-27B-MTP-NVFP4";
    port = 22545;
    maxModelLen = 185024;
    extraConfig = {
      localhostAlias = false;
      aliases = [
        "vllm:mtp"
      ];
    };
  };

  # --- Variant 3: Qwen3.6-27B-int4-AutoRound (Intel AutoRound int4) ---
  # NOTE: kept on 3.6 — Intel has not published a Qwen3.8-27B
  # AutoRound int4 checkpoint as of this migration (checked via
  # `curl https://huggingface.co/api/models?author=Intel`, 2026-08).
  vllmQwen36_27B_int4_AutoRound = mkVllm {
    modelHostPath = "/models/Intel-Qwen3.6-27B-int4-AutoRound";
    modelHfRepo = "Intel/Qwen3.6-27B-int4-AutoRound";
    servedModelName = "Qwen3.6-27B-int4-AutoRound";
    containerName = "vllm-dockerized-Qwen3.6-27B-int4-AutoRound";
    port = 22545;
    maxModelLen = 185024;
    extraConfig = {
      localhostAlias = false;
      aliases = [
        "vllm:autoround"
      ];
    };
  };

  # --- Variant 4: Qwen3.6-27B-int4-AutoRound (Lorbus, MTP + reasoning) ---
  # NOTE: kept on 3.6 — Lorbus has not published a Qwen3.8-27B
  # AutoRound checkpoint as of this migration.
  vllmQwen36_27B_int4_AutoRound_Lorbus = mkVllm {
    modelHostPath = "/models/Lorbus-Qwen3.6-27B-int4-AutoRound";
    modelHfRepo = "Lorbus/Qwen3.6-27B-int4-AutoRound";
    servedModelName = "Qwen3.6-27B-int4-AutoRound-Lorbus";
    containerName = "vllm-dockerized-Qwen3.6-27B-int4-AutoRound-Lorbus";
    port = 22545;
    maxModelLen = 262144;
    dtype = "half";
    gpuMemoryUtilization = 0.85;
    maxNumSeqs = 3;
    kvCacheDtype = "tq-t4nc";
    reasoningParser = "qwen3";
    compilationConfig = "none";
    speculativeConfig = "{\"method\": \"mtp\", \"num_speculative_tokens\": 1}";
    extraConfig = {
      localhostAlias = false;
      aliases = [
        "vllm:lorbus"
      ];
    };
  };

  # --- Variant 7: Qwen3.8-27B-NVFP4-RTX5090 (gittensor modelopt NVFP4) ---
  # Flag set mirrors the ad-hoc `podman run docker.io/vllm/vllm-openai:v0.27.1`
  # server used on the RTX 5090. Deviations from that ad-hoc command, per the
  # repo conventions baked into the factory:
  # - model is pulled to the host (/models/gittensor-model-hub-...) and
  #   mounted read-only instead of the container-internal HF cache bind mount
  #   (`-v ~/.cache/huggingface:/root/.cache/huggingface`; MAX_JOBS=2 omitted
  #   likewise, only needed for in-container compilation),
  # - host port publish instead of --network=host/--host/--port.
  vllmQwen38_27B_NVFP4_Cuda = mkVllm {
    modelHostPath = "/models/gittensor-model-hub-Qwen3.8-27B-NVFP4-RTX5090";
    modelHfRepo = "gittensor-model-hub/Qwen3.8-27B-NVFP4-RTX5090";
    servedModelName = "Qwen3.8-27B-NVFP4-RTX5090";
    containerName = "vllm-dockerized-Qwen3.8-27B-NVFP4-CUDA";
    port = 22545;
    dockerImage = "docker.io/vllm/vllm-openai:v0.27.1";
    maxModelLen = 131072;
    dtype = "auto";
    gpuMemoryUtilization = 0.92;
    maxNumSeqs = 4;
    kvCacheDtype = "fp8";
    reasoningParser = "qwen3";
    quantization = "modelopt";
    enablePrefixCaching = true;
    generationConfig = "vllm";
    # NOTE: the dedicated container-tools layer this image expects is not
    # exposed here. Once its pool subdirectory is curated under
    # /home/mhuber/models/pkgs/docker-layers/ (layer name derives from the
    # local package that produced the layers, e.g. `vram`), opt it in:
    # runtimeLayers = [ "<pool-layer-name>" ];
    extraConfig = {
      localhostAlias = false;
    };
  };
  # --- Variant 9: Muse-Glimmer-1.5-30B-NVFP4 (meta-models, Blackwell) ---
  # https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-NVFP4
  # ModelOpt NVFP4 checkpoint (QAD), native only on Blackwell NVFP4
  # tensor cores — RTX 5090 only. The recipe follows the model card's
  # vLLM section (GETTING_STARTED.md, PR vllm-project/vllm#75696):
  # --kv-cache-dtype auto by default, `nvfp4_swa_fp8` for the 4-bit
  # hybrid cache, DFlash-2 speculative decoding opt-in via
  # SPECULATIVE_CONFIG. The plain `muse-glimmer` tag is stale (built
  # from 99a10304d, predating the ModelOpt-quantized-embedding fix
  # 0302f31b, so weight loading crashes on the packed NVFP4
  # embed_tokens); the `muse-glimmer-15` tag carries it. DOCKER_IMAGE
  # still overrides per launch.
  # --- Muse Glimmer base configuration ---
  # Shared settings for every benchmark candidate and practical profile
  # below. Candidate profiles (museGlimmerProfiles) are small overrides on
  # top of this base; see hosts/host.thing/myconfig.ai.vllm/README.md for the full
  # comparison table and how to select a profile (VLLM_PROFILE=... or
  # --list-profiles / --show-profile / --dry-run on the launcher).
  #
  # DFlash-2 assistant checkpoint (only downloaded/mounted when a candidate
  # enables speculative decoding):
  #   https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-NVFP4-assistant
  museGlimmerDraftHostPath = "/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4-assistant";
  museGlimmerDraftHfRepo = "meta-models/Muse-Glimmer-1.5-30B-NVFP4-assistant";

  museGlimmerBase = {
    modelHostPath = "/models/meta-models-Muse-Glimmer-1.5-30B-NVFP4";
    modelHfRepo = "meta-models/Muse-Glimmer-1.5-30B-NVFP4";
    servedModelName = "Muse-Glimmer-1.5-30B-NVFP4";
    containerName = "vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4";
    port = 22545;
    dockerImage = "docker.io/vllm/vllm-openai:muse-glimmer-15";
    maxModelLen = 131072;
    dtype = "auto";
    # The muse-glimmer-15 image uses the extensible KV cache: neither a
    # fraction (0.92) nor 1.0 utilization leaves room for KV blocks on
    # 32 GiB — the torch reservation ceiling (~30.1 GiB) fills the
    # budget (bd myconfig-ro2v and its follow-up). The GPU serves only
    # this LLM, so the KV cache gets an explicit fixed size instead;
    # values measured from vLLM's own startup logs ("to fully utilize
    # gpu memory"): 5450977280 baseline (weights 16.94 GiB + 8.37 GiB
    # activation peak), dflash variants ~2.8 GiB less (draft model).
    kvCacheMemory = 5321000000;
    gpuMemoryUtilization = 1.0;
    maxNumSeqs = 4;
    maxNumBatchedTokens = 1024;
    # `auto` = BF16 KV cache (model default); `nvfp4_swa_fp8` is the 4-bit
    # hybrid cache (NVFP4 global / FP8 SWA).
    kvCacheDtype = "auto";
    # Multimodal: --language-model-only would strip the vision tower.
    languageModelOnly = false;
    # The chat template emits <atem:function_calls> for tool calls; vLLM
    # has no parser for it yet (the model support is still a draft PR),
    # so pass tool definitions via the template instead of the parser.
    toolCallParser = "";
    # Model-specific defaults from the model card.
    generationConfig = "vllm";
    draftModelHostPath = museGlimmerDraftHostPath;
    draftModelHfRepo = museGlimmerDraftHfRepo;
    enableDflash = false;
    extraConfig = {
      localhostAlias = false;
      aliases = [
        "vllm:muse-glimmer"
        "vllm:glimmer"
      ];
    };
  };

  # Controlled benchmark candidates (groups A-H) plus three practical
  # combined profiles. Every entry inherits from its parent via `parent`;
  # unspecified settings come from museGlimmerBase. The original launcher
  # behavior (no VLLM_PROFILE, or VLLM_PROFILE=baseline) is preserved.
  museGlimmerProfiles = {
    # --- A: prefill batch size ---
    baseline = {
      description = "A0 reference: original Muse Glimmer configuration";
      group = "a-baseline";
      groupLabel = "A · baseline";
      parent = null;
    };
    "prefill-2048" = {
      description = "A1: inherit baseline, MAX_NUM_BATCHED_TOKENS=2048";
      group = "a-prefill";
      groupLabel = "A · prefill batch size";
      parent = "baseline";
      maxNumBatchedTokens = 2048;
    };
    "prefill-4096" = {
      description = "A2: inherit baseline, MAX_NUM_BATCHED_TOKENS=4096";
      group = "a-prefill";
      groupLabel = "A · prefill batch size";
      parent = "baseline";
      maxNumBatchedTokens = 4096;
    };
    "prefill-8192" = {
      description = "A3: inherit baseline, MAX_NUM_BATCHED_TOKENS=8192";
      group = "a-prefill";
      groupLabel = "A · prefill batch size";
      parent = "baseline";
      maxNumBatchedTokens = 8192;
    };
    "prefill-16384" = {
      description = "A4: inherit baseline, MAX_NUM_BATCHED_TOKENS=16384";
      group = "a-prefill";
      groupLabel = "A · prefill batch size";
      parent = "baseline";
      maxNumBatchedTokens = 16384;
    };

    # --- B: prefix caching ---
    "prefix-cache-on" = {
      description = "B1: inherit prefill-8192, ENABLE_PREFIX_CACHING=1";
      group = "b-prefix";
      groupLabel = "B · prefix caching";
      parent = "prefill-8192";
      enablePrefixCaching = true;
    };
    "prefix-cache-off" = {
      description = "B2: inherit prefill-8192, ENABLE_PREFIX_CACHING=0";
      group = "b-prefix";
      groupLabel = "B · prefix caching";
      parent = "prefill-8192";
      enablePrefixCaching = false;
    };

    # --- C: hybrid NVFP4/FP8 KV cache ---
    "hybrid-kv" = {
      description = "C1: inherit prefill-8192, KV_CACHE_DTYPE=nvfp4_swa_fp8";
      group = "c-hybrid-kv";
      groupLabel = "C · hybrid KV";
      parent = "prefill-8192";
      kvCacheDtype = "nvfp4_swa_fp8";
    };

    # --- D: DFlash-2 speculative decoding ---
    "dflash-7" = {
      description = "D1: inherit prefill-8192, DFlash on with 7 speculative tokens";
      group = "d-dflash";
      groupLabel = "D · DFlash-2 speculative decoding";
      parent = "prefill-8192";
      enableDflash = true;
      numSpeculativeTokens = 7;
      # Draft model weights (~2 GiB) come on top of the base budget;
      # measured from vLLM's startup log (dflash-15, "to fully utilize
      # gpu memory": 3069032960).
      kvCacheMemory = 3000000000;
    };
    "dflash-15" = {
      description = "D2: inherit prefill-8192, DFlash on with 15 speculative tokens (official default)";
      group = "d-dflash";
      groupLabel = "D · DFlash-2 speculative decoding";
      parent = "prefill-8192";
      enableDflash = true;
      numSpeculativeTokens = 15;
      kvCacheMemory = 3000000000;
    };
    "dflash-hybrid" = {
      description = "D3: inherit dflash-15, KV_CACHE_DTYPE=nvfp4_swa_fp8, 82K ctx (hybrid KV + DFlash does not fit 131K in 32 GiB)";
      group = "d-dflash";
      groupLabel = "D · DFlash-2 speculative decoding";
      parent = "dflash-15";
      kvCacheDtype = "nvfp4_swa_fp8";
      # Measured: the nvfp4_swa_fp8 cache needs 3.76 GiB for one 131072-
      # token request, but the DFlash budget (3 GiB KV + draft weights +
      # activations) tops out at 2.79 GiB usable. 81920 (80*1024) fits:
      # vLLM measured the max servable length at 92032, and 92160 missed
      # that ceiling by a rounding hair (2.79 vs 2.79 GiB).
      maxModelLen = 81920;
    };
    # (dflash-hybrid-2seq was a one-run probe for whether coding's 64K
    # win came from its 2-seq/prefix layout: it measured identical to
    # dflash-hybrid on std-64k (115.0 vs 115.2 tok/s) and worse under
    # concurrency (c2/c4: 200/214 vs 236/321) — the win was text-only's,
    # and the 2-seq cap only throttles. Dominated by dflash-hybrid;
    # 2026-12-22, ~/benchmarks/muse-glimmer/vllm/20261222-145649.)
    "text-only" = {
      description = "E1: inherit prefill-8192, LANGUAGE_MODEL_ONLY=1";
      group = "e-text-only";
      groupLabel = "E · text-only";
      parent = "prefill-8192";
      languageModelOnly = true;
    };
    "text-only-dflash" = {
      description = "E2: inherit dflash-15, LANGUAGE_MODEL_ONLY=1";
      group = "e-text-only";
      groupLabel = "E · text-only";
      parent = "dflash-15";
      languageModelOnly = true;
    };
    "text-only-dflash-hybrid" = {
      description = "E3: inherit dflash-hybrid, LANGUAGE_MODEL_ONLY=1";
      group = "e-text-only";
      groupLabel = "E · text-only";
      parent = "dflash-hybrid";
      languageModelOnly = true;
    };

    # --- F: concurrency and memory budget ---
    "single-sequence" = {
      description = "F1: inherit prefill-8192, MAX_NUM_SEQS=1";
      group = "f-concurrency";
      groupLabel = "F · concurrency/memory";
      parent = "prefill-8192";
      maxNumSeqs = 1;
    };
    "two-sequences" = {
      description = "F2: inherit prefill-8192, MAX_NUM_SEQS=2";
      group = "f-concurrency";
      groupLabel = "F · concurrency/memory";
      parent = "prefill-8192";
      maxNumSeqs = 2;
    };

    # --- G: long context with hybrid KV ---
    "long-context-128k" = {
      description = "G1: inherit hybrid-kv, 128K ctx, 1 seq, 4096 prefill batch, text-only";
      group = "g-long-context";
      groupLabel = "G · long context";
      parent = "hybrid-kv";
      maxModelLen = 131072;
      maxNumSeqs = 1;
      maxNumBatchedTokens = 4096;
      languageModelOnly = true;
    };
    "long-context-256k" = {
      description = "G2: inherit long-context-128k, MAX_MODEL_LEN=262144";
      group = "g-long-context";
      groupLabel = "G · long context";
      parent = "long-context-128k";
      maxModelLen = 262144;
    };
    "long-context-512k" = {
      description = "G3: inherit long-context-128k, MAX_MODEL_LEN=524288";
      group = "g-long-context";
      groupLabel = "G · long context";
      parent = "long-context-128k";
      maxModelLen = 524288;
    };
    "long-context-1m" = {
      description = "G4 (experimental): inherit long-context-128k, MAX_MODEL_LEN=1048576";
      group = "g-long-context";
      groupLabel = "G · long context";
      parent = "long-context-128k";
      maxModelLen = 1048576;
    };

    # --- H: generation config, eager mode, native loading ---
    "generation-auto" = {
      description = "H1: inherit prefill-8192, GENERATION_CONFIG=auto";
      group = "h-runtime";
      groupLabel = "H · runtime knobs";
      parent = "prefill-8192";
      generationConfig = "auto";
    };
    "eager" = {
      description = "H2: inherit prefill-8192, ENFORCE_EAGER=1";
      group = "h-runtime";
      groupLabel = "H · runtime knobs";
      parent = "prefill-8192";
      enableEnforceEager = true;
    };
    "native-model-loading" = {
      description = "H3: inherit prefill-8192, TRUST_REMOTE_CODE=0";
      group = "h-runtime";
      groupLabel = "H · runtime knobs";
      parent = "prefill-8192";
      trustRemoteCode = false;
    };

    # --- Practical combined profiles (proposals for evaluation) ---
    # (balanced was dropped: its only real knob, explicit prefix caching,
    # matches the engine default, so it measured identical to baseline —
    # 2026-12-22, ~/benchmarks/muse-glimmer/vllm/20261222-142711.)
    coding = {
      description = "Practical: 82K ctx, 2 seqs, prefill 8192, hybrid KV, prefix cache on, text-only, DFlash 15 (DFlash + hybrid KV cannot fit 131K in 32 GiB; see dflash-hybrid)";
      group = "practical";
      groupLabel = "Practical profiles";
      parent = null;
      maxModelLen = 81920;
      maxNumSeqs = 2;
      maxNumBatchedTokens = 8192;
      kvCacheDtype = "nvfp4_swa_fp8";
      # DFlash draft weights cap the KV budget below the 3.76 GiB a single
      # 131K request needs in the hybrid cache; keep the DFlash-sized
      # cache and cap the context instead (measured, see dflash-hybrid).
      kvCacheMemory = 3000000000;
      enablePrefixCaching = true;
      languageModelOnly = true;
      enableDflash = true;
      numSpeculativeTokens = 15;
    };
    "long-context" = {
      description = "Practical: 256K ctx, 1 seq, prefill 4096, hybrid KV, prefix cache on, text-only";
      group = "practical";
      groupLabel = "Practical profiles";
      parent = null;
      maxModelLen = 262144;
      maxNumSeqs = 1;
      maxNumBatchedTokens = 4096;
      kvCacheDtype = "nvfp4_swa_fp8";
      enablePrefixCaching = true;
      languageModelOnly = true;
      enableDflash = false;
    };
  };

  vllmMuseGlimmer15_30B_NVFP4 = mkVllm (
    museGlimmerBase
    // {
      profiles = museGlimmerProfiles;
      # Measured 2026-12-22 (~/benchmarks/muse-glimmer/vllm/20261222-133538):
      # dflash-15 decodes 2.4x faster than baseline (168.7 vs 70.8 tok/s)
      # at sub-second TTFT, same 131K context and multimodal support.
      defaultProfile = "dflash-15";
    }
  );
in
{
  imports = [
    {
      # Self-contained defaults for this module (consistent with the ROCm
      # sibling); the llama-swap unit's Podman and NVIDIA CDI start
      # dependencies are declared in myconfig.ai.vllm/default.nix so
      # they are not duplicated.
      virtualisation.podman.enable = lib.mkDefault true;
      # NVIDIA CDI specs come from the same generator that served Docker.
      hardware.nvidia-container-toolkit.enable = lib.mkDefault true;
    }
  ];
  # Boot-time deployment of the Muse-Glimmer vLLM container (what the
  # `vllm-glimmer-*` specialisations on this host serve instead of the
  # llama-server router). Runs the very same launcher as a manual
  # invocation, as the regular user: Podman stays rootless, so the
  # container, its image and the compilation caches live in the user's
  # storage, not root's.
  options.myconfig.ai.vllm.service = {
    enable = lib.mkEnableOption "deploying the ${vllmMuseGlimmer15_30B_NVFP4.servedModelName} vLLM container as an always-on rootless-Podman systemd service on port ${toString vllmMuseGlimmer15_30B_NVFP4.port}";
    profile = lib.mkOption {
      type = lib.types.str;
      default = "dflash-15";
      description = ''
        VLLM_PROFILE the service pins the Muse-Glimmer container to
        (see the profile table in museGlimmerProfiles; inspect with
        `vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4 --list-profiles`).
      '';
    };
  };

  config = lib.mkMerge [
    {
      environment.systemPackages = [
        vllmQwen38_27B_NVFP4.vllmPkg
        vllmQwen38_27B_MTP_NVFP4.vllmPkg
        # vllmQwen36_27B_int4_AutoRound.vllmPkg
        # vllmQwen36_27B_int4_AutoRound_Lorbus.vllmPkg
        vllmQwen38_27B_NVFP4_Cuda.vllmPkg
        vllmMuseGlimmer15_30B_NVFP4.vllmPkg
      ];
      services.llama-swap.settings.models =
        vllmQwen38_27B_NVFP4.modelConfig
        // vllmQwen38_27B_MTP_NVFP4.modelConfig
        # // vllmQwen36_27B_int4_AutoRound.modelConfig
        # // vllmQwen36_27B_int4_AutoRound_Lorbus.modelConfig
        // vllmQwen38_27B_NVFP4_Cuda.modelConfig
        // vllmMuseGlimmer15_30B_NVFP4.modelConfig;

      # Pull specs declared next to the variants above (rather than in
      # host.thing/default.nix) so a spec isn't silently left behind
      # (and still downloaded) if its variant is ever dropped from this
      # file. Only the enabled variants are listed; the commented-out
      # ones would re-join here when re-enabled.
      myconfig.ai.llmops.pull_models.models."/home/mhuber/models" = [
        "unsloth/Qwen3.8-27B-NVFP4" # vllmQwen38_27B_NVFP4
        "sakamakismile/Qwen3.8-27B-MTP-NVFP4" # vllmQwen38_27B_MTP_NVFP4
        "gittensor-model-hub/Qwen3.8-27B-NVFP4-RTX5090" # vllmQwen38_27B_NVFP4_Cuda
        "meta-models/Muse-Glimmer-1.5-30B-NVFP4" # vllmMuseGlimmer15_30B_NVFP4
        # The DFlash-2 assistant checkpoint is intentionally NOT listed here:
        # pull-models would fetch it for every host user even when no DFlash
        # candidate is used. DFlash candidates fetch it on demand in the
        # launcher (`hf download`) when the draft model is actually needed.
      ];
      home-manager.sharedModules = [
        {
          # Per-user CLI for the Muse-Glimmer launcher (same store path as
          # the systemPackages entry above, so no closure change):
          # build-pkg-for-host.sh builds single home.packages entries, and
          # benchmark-muse must be able to drive a launcher freshly built
          # from the working tree (the installed one lags behind module
          # edits until the next switch).
          home.packages = [ vllmMuseGlimmer15_30B_NVFP4.vllmPkg ];
          programs.aichat.settings.clients = [
            {
              type = "openai-compatible";
              name = "vllm";
              # Matches the port all CUDA vllm variants consolidated onto with
              # the Podman/CDI migration.
              api_base = "http://localhost:22545/v1";
              models = [
                { name = "Qwen3.8-27B-NVFP4"; }
                { name = "Qwen3.8-27B-MTP-NVFP4"; }
                # { name = "Qwen3.6-27B-int4-AutoRound"; }
                # { name = "Qwen3.6-27B-int4-AutoRound-Lorbus"; }
                # FP8 is the ROCm variant, served on its own port (22549); add
                # a second client pointing at 22549 to reach it from aichat
                # { name = "Qwen3.8-27B-FP8"; }
                { name = "Qwen3.8-27B-NVFP4-RTX5090"; }
                { name = "Muse-Glimmer-1.5-30B-NVFP4"; }
              ];
            }
          ];
        }
      ];
    }

    # Boot-time deployment of the Muse-Glimmer container (what the
    # `vllm-glimmer-*` specialisations on this host serve instead of the
    # llama-server router). Same launcher and lifecycle as a manual
    # invocation: Podman runs rootless under the regular user (the image
    # must already be pulled or be pullable from the registry; unlike the
    # NInfer launcher there is no in-script image build).
    (lib.mkIf config.myconfig.ai.vllm.service.enable (
      let
        serviceProfile = config.myconfig.ai.vllm.service.profile;
        # The served context is the profile's MAX_MODEL_LEN
        # (dflash-hybrid and coding cap it at 80K; only dflash-15
        # keeps the full 131K).
        serviceContextWindow =
          (vllmMuseGlimmer15_30B_NVFP4.resolvedProfile serviceProfile).maxModelLen or 131072;
      in
      {
        systemd.services.vllm-muse-glimmer = {
          description = "vLLM Muse-Glimmer-1.5-30B-NVFP4 (rootless Podman)";
          wantedBy = [ "multi-user.target" ];
          wants = [ "nvidia-container-toolkit-cdi-generator.service" ];
          after = [ "nvidia-container-toolkit-cdi-generator.service" ];
          # Rootless Podman resolves its user runtime directory through
          # XDG_RUNTIME_DIR, which a system unit does not set on its own.
          # The user has linger enabled, so /run/user/<uid> exists at
          # boot without a login session.
          environment = {
            XDG_RUNTIME_DIR = "/run/user/${toString config.users.users."${myconfig.user}".uid}";
            VLLM_PROFILE = serviceProfile;
          };
          serviceConfig = {
            User = myconfig.user;
            # First start pulls the image and (for DFlash profiles) the
            # assistant checkpoint on demand, so a cold machine can take
            # tens of minutes before the endpoint answers.
            ExecStart = "${vllmMuseGlimmer15_30B_NVFP4.vllmPkg}/bin/${vllmMuseGlimmer15_30B_NVFP4.containerName}";
            Restart = "on-failure";
            RestartSec = "10s";
          };
        };

        # The provider name "vllm" matches the aichat client above; the
        # model names are the --served-model-name list the launcher passes
        # (container port 8000), addressed on the shared host port.
        myconfig.ai.llmops.localModels = [
          {
            name = "vllm";
            host = "localhost";
            port = vllmMuseGlimmer15_30B_NVFP4.port;
            models = [
              {
                name = vllmMuseGlimmer15_30B_NVFP4.servedModelName;
                contextWindow = serviceContextWindow;
              }
              {
                name = "localhost:${toString vllmMuseGlimmer15_30B_NVFP4.port}";
                contextWindow = serviceContextWindow;
              }
            ];
          }
        ];
      }
    ))
  ];
}
