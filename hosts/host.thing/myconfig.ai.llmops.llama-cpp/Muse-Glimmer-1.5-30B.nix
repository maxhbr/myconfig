# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Meta "Muse Glimmer 1.5 30B" (dense causal transformer, ~29.6B, with a
# ~1.8B ViT-G/14 perception encoder), official GGUFs:
#   https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-GGUF
#   https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B (model card)
#   https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B/blob/main/GETTING_STARTED.md
#
# Architecture (from the GGUF headers + config.json): arch `muse-glimmer`
# (native context 1048576, vocab 202048, 52 layers, GQA 32/2 @ head_dim 128,
# gated attention, logit softcap 20.0), hybrid SWA: 13 global attention
# layers every 4th (pattern L,L,L,G), sliding window 2048 — llama.cpp
# serves it with a split kv_base/kv_swa cache (llama_kv_cache_iswa), so the
# 39 SWA layers only ever hold ~2048+ubatch cells and the KV cost is
# dominated by the 13 global layers.
#
# Mainline status of the pinned build (v1.1.1) — verified against the
# official GGUF tensor layouts:
# - TEXT side loads natively: every tensor name in the Q4_K file maps to a
#   v1.1.1 tensor in the muse-glimmer arch table; the same holds for the
#   bundled DFlash-2 drafter (arch `dflash`, spec type `draft-dflash`).
#   No fork needed for text + speculative decoding.
# - VISION does NOT load on v1.1.1: the mmproj declares
#   `clip.vision.projector_type = "muse-glimmer-1.5"`
#   (PROJECTOR_TYPE_MUSE_GLIMMER_1_5), merged upstream only in
#   ggml-org/llama.cpp#35153 (2026-12-18, AFTER the v1.1.1 tag). The vision
#   variant therefore pins the fork via `serverPackage` =
#   llama-cpp-glimmer (../nixpkgs.overlays.llama-cpp-glimmer.nix).
# - The hybrid per-SWA KV quantisation flags --cache-type-k-swa /
#   --cache-type-v-swa (ggml-org/llama.cpp#35154) are NOT merged; entries
#   quantise the whole cache uniformly via the stock cacheType.
#
# Recommended sampling (model card): temperature 1.0, top_p 0.95,
# top_k 64; reasoning_effort low/medium/high/xhigh (default xhigh).
{
  lib,
  modelsPullDir,
  # fork packages from ../nixpkgs.overlays.llama-cpp-glimmer.nix
  glimmerFork,
  glimmerForkVulkan,
}:
let
  modelsDir = "/models/meta-models-Muse-Glimmer-1.5-30B-GGUF";
  mmproj = "mmproj-Muse-Glimmer-1.5-30B-INT4.gguf";

  # The embedded chat template maps reasoning_effort to a numeric
  # "Reasoning strength" system hint (low 8 / medium 32 / high 256 /
  # xhigh 512, default xhigh; anything else raises). Thinking cannot be
  # switched off — no enable_thinking path exists — hence mandatory.
  reasoning = {
    efforts = [
      "low"
      "medium"
      "high"
      "xhigh"
    ];
    default = "xhigh";
    mandatory = true;
  };

  # LFS oids from
  # https://huggingface.co/api/models/meta-models/Muse-Glimmer-1.5-30B-GGUF/tree/main?blobs=true
  sha256s = {
    base = "ded20b3bb3e98b9872a53e6e4c59b4b2e4c77d793c9559ac5c534d415addeb91";
    dflash = "f60ab6dee1087d830cea161e8b9aa0190fe4e1dd857a78caa892aa2664f461d2";
    mmproj = "7b7ccaf0d05732d42c6c41add16616086cffdf426c7c55b9460db82429da2827";
  };

  # Shared body of every entry: weights + drafter pull spec, the card's
  # sampling defaults and the bundled DFlash-2 speculative drafter (the
  # card's llama-server command: --spec-type draft-dflash, n-max 15,
  # drafter fully on the GPU).
  mkGlimmer =
    {
      name,
      serverPackage ? null,
      devices,
      ctxSize,
      cacheType ? null,
      group ? "Muse-Glimmer",
      ttl ? 1800,
      extraParams ? [ ],
      variants ? { },
      # Extra capabilities on top of the thinking/tools/agentic base
      # (e.g. "vision" for the mmproj entries).
      extraCapabilities ? [ ],
    }:
    {
      inherit
        name
        serverPackage
        devices
        ctxSize
        cacheType
        group
        ttl
        variants
        ;
      reasoning = reasoning;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ]
      ++ extraCapabilities;
      path = "${modelsDir}/Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
      sha256 = sha256s.base;
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "meta-models/Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf"
          "meta-models/Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf"
          "meta-models/Muse-Glimmer-1.5-30B-GGUF/${mmproj}"
        ];
      };
      parallel = 1;
      params = [
        # Sampling per the model card.
        "--temp"
        "1.0"
        "--top-p"
        "0.95"
        "--top-k"
        "64"
        # DFlash-2 speculative decoding (bundled INT4 Q4_K drafter).
        "--spec-type"
        "draft-dflash"
        "--model-draft"
        "${modelsDir}/dflash-Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf"
        "--spec-draft-n-max"
        "15"
        "--spec-draft-ngl"
        "all"
      ]
      ++ extraParams;
    };

  # Vision (:mmproj variant) shared shape — the projector needs the
  # post-#35153 fork; max visual tokens per image from the model card.
  # Used on the rtx entry (whose serverPackage is the fork), where
  # applyVariant inherits serverPackage from the base.
  visionVariant = {
    mmproj = "${modelsDir}/${mmproj}";
    capabilities = [ "vision" ];
    params = [
      "--image-max-tokens"
      "4096"
    ];
  };
in
{
  # RTX 5090 (32 GB VRAM): Q4_K weights ~15.7 GB + ~1.9 GB drafter +
  # ~1.7 GB mmproj; q8_0 KV at 131072 ctx ≈ 4.2 GB (13 of 52 layers are
  # the whole-context consumers). Served via the fork pin on CUDA0;
  # serverPackage excludes the entry from the rtx INI router (which
  # runs one build per device) — correct, since the router's binary
  # cannot load the 1.5 projector.
  rtxModels = [
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-INT4";
      serverPackage = glimmerFork;
      devices = [ "CUDA0" ];
      ctxSize = 131072;
      cacheType = "q8_0";
      extraParams = [
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
      variants = {
        mmproj = visionVariant;
      };
    })
  ];

  # gfx1151 (124 GiB GTT pool): same weights fit easily; text loads on
  # the mainline pin (no fork) with double the context. Vision rides
  # along as a separate single-device Vulkan candidate below (the
  # projector needs the fork; variants cannot override serverPackage).
  amdModels = [
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-INT4";
      devices = [
        "Vulkan0"
        "ROCm0"
      ];
      ctxSize = 262144;
      cacheType = "q8_0";
      extraParams = [
        "--no-mmap"
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
    })
  ];

  # Vision on the iGPU as an opt-in candidate: same weights plus the
  # mmproj, served on the Vulkan flavor of the fork pin (single device,
  # own serverPackage — variants cannot override it, hence a separate
  # entry). Ad-hoc only until validated on gfx1151.
  candidateModels = [
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-INT4-mmproj";
      serverPackage = glimmerForkVulkan;
      devices = [ "Vulkan0" ];
      ctxSize = 131072;
      cacheType = "q8_0";
      extraCapabilities = [ "vision" ];
      extraParams = [
        "--no-mmap"
        "--mmproj"
        "${modelsDir}/${mmproj}"
        "--image-max-tokens"
        "4096"
      ];
    })
  ];
}
