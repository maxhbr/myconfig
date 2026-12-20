# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Meta "Muse Glimmer 1.5 30B" (dense causal transformer, ~29.6B, with a
# ~1.8B ViT-G/14 perception encoder). GGUF sources deployed here:
#   https://huggingface.co/meta-models/Muse-Glimmer-1.5-30B-GGUF
#     (official INT4 Q4_K + bundled INT4 dflash drafter + INT4 mmproj)
#   https://huggingface.co/unsloth/Muse-Glimmer-1.5-30B-GGUF
#     (Q8_0 base + dflash/dflash-...-Q8_0 drafter)
#   https://huggingface.co/bartowski/Muse-Glimmer-1.5-30B-GGUF
#     (Q6_K/Q4_K_M base + dflash-...-Q4_0/Q8_0 drafters)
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
#   bundled DFlash-2 drafter (arch `dflash`, spec type `draft-dflash`)
#   and therefore for the unsloth/bartowski twins (same arch, same
#   tensor layout, only different quantisations). No fork needed for
#   text + speculative decoding.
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
  modelsDir = "meta-models-Muse-Glimmer-1.5-30B-GGUF";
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
  # https://huggingface.co/api/models/<repo>/tree/main?blobs=true
  sha256s = {
    meta.base = "ded20b3bb3e98b9872a53e6e4c59b4b2e4c77d793c9559ac5c534d415addeb91";
    meta.dflash = "f60ab6dee1087d830cea161e8b9aa0190fe4e1dd857a78caa892aa2664f461d2";
    meta.mmproj = "7b7ccaf0d05732d42c6c41add16616086cffdf426c7c55b9460db82429da2827";
    unsloth.base = "3ecb6a111c87cd1ebf51898b2f5472d2d4faeb639ca9dfa058d34fac19a3e77f";
    unsloth.dflash = "39f9f578c3a57b6280387c65c9f7092ec25d9c72239a3656506bd666c2d2e164";
    bartowski.base = "4eb99608d4949fe44d907f7b3654e948e1ddab56662c880b8bafd505181f88a3";
    bartowski.q4km = "70c3bdbb72b581b457ec7b53199b9a6411f857f9212faa4c6ae458d302cf3b32";
    bartowski.dflash-q4 = "5cf6f2d53bdd1eace90a5d783cf4d597b702c6ed36b175543420a13d5a2f9935";
    bartowski.dflash-q8 = "1be61a65b35fd9928ce80d54e3f5cac122f7550749739f7e8c8f8180321b9cdfd";
  };

  # Shared body of every entry: the card's sampling defaults plus the
  # DFlash-2 speculative drafter flags (the card's llama-server command:
  # --spec-type draft-dflash, n-max 15, drafter fully on the GPU). Each
  # quant source supplies weights + drafter via the `weights`/`drafter`
  # arguments (attrsets of path/sha256/hf_spec per file role).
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
      dflashParams,
      weights,
      # Drafter pull spec; the entry's hf_spec always includes BOTH the
      # weights and the drafter (plus mmproj where the source has one),
      # so every entry pulls its full set even though the base entry of
      # an optional-DFlash model does not pass the drafter flags.
      drafter,
      extraPull ? [ ],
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
      path = weights.path;
      sha256 = weights.sha256;
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [ weights.hf_spec ] ++ [ drafter.hf_spec ] ++ extraPull;
      };
      parallel = 1;
      params =
        # Sampling per the model card.
        [
          "--temp"
          "1.0"
          "--top-p"
          "0.95"
          "--top-k"
          "64"
        ]
        # DFlash-2 speculative decoding flags (which drafter file those
        # point at is decided by `dflashParams`: always on, or only via
        # the `dflash` variant of an optional-DFlash entry).
        ++ dflashParams
        ++ extraParams;
    };

  # The `--model-draft` block for one drafter file.
  mkDflashParams = drafter: nMax: [
    "--spec-type"
    "draft-dflash"
    "--model-draft"
    drafter.path
    "--spec-draft-n-max"
    (toString nMax)
    "--spec-draft-ngl"
    "all"
  ];

  # --- per-repo file locations -------------------------------------------

  metaWeights = {
    path = "/models/${modelsDir}/Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
    sha256 = sha256s.meta.base;
    hf_spec = "meta-models/Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
  };
  metaDrafter = {
    path = "/models/${modelsDir}/dflash-Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
    hf_spec = "meta-models/Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-INT4-Q4_K.gguf";
  };
  # The INT4 mmproj rides along in every meta entry's pull spec (the
  # rtx vision variant and the gfx vision candidate serve it).
  metaMmprojPull = "meta-models/Muse-Glimmer-1.5-30B-GGUF/${mmproj}";

  unslothWeights = {
    path = "/models/unsloth-Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q8_0.gguf";
    sha256 = sha256s.unsloth.base;
    hf_spec = "unsloth/Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q8_0.gguf";
  };
  unslothDrafter = {
    path = "/models/unsloth-Muse-Glimmer-1.5-30B-GGUF/dflash/dflash-Muse-Glimmer-1.5-30B-Q8_0.gguf";
    hf_spec = "unsloth/Muse-Glimmer-1.5-30B-GGUF/dflash/dflash-Muse-Glimmer-1.5-30B-Q8_0.gguf";
  };

  bartowskiWeights = {
    path = "/models/bartowski-Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q6_K.gguf";
    sha256 = sha256s.bartowski.base;
    hf_spec = "bartowski/Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q6_K.gguf";
  };
  bartowskiWeightsQ4KM = {
    path = "/models/bartowski-Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q4_K_M.gguf";
    sha256 = sha256s.bartowski.q4km;
    hf_spec = "bartowski/Muse-Glimmer-1.5-30B-GGUF/Muse-Glimmer-1.5-30B-Q4_K_M.gguf";
  };
  bartowskiDrafterQ4 = {
    path = "/models/bartowski-Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-Q4_0.gguf";
    hf_spec = "bartowski/Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-Q4_0.gguf";
  };
  bartowskiDrafterQ8 = {
    path = "/models/bartowski-Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-Q8_0.gguf";
    hf_spec = "bartowski/Muse-Glimmer-1.5-30B-GGUF/dflash-Muse-Glimmer-1.5-30B-Q8_0.gguf";
  };

  # Vision (:mmproj variant) shared shape — the projector needs the
  # post-#35153 fork; max visual tokens per image from the model card.
  # Used on the rtx entries (whose serverPackage is the fork), where
  # applyVariant inherits serverPackage from the base. `ctxSize`
  # shrinks the per-request context so the ~1.7 GB projector still
  # fits next to the base weights in the 32 GB VRAM budget.
  mkVisionVariant =
    ctxSize:
    {
      mmproj = "/models/${modelsDir}/${mmproj}";
      capabilities = [ "vision" ];
      params = [
        "--image-max-tokens"
        "4096"
      ];
    }
    // lib.optionalAttrs (ctxSize != null) { inherit ctxSize; };
in
{
  # RTX 5090 (32 GB VRAM). Measured (llama.cpp v1.1.1, -fa on,
  # parallel 1, q8_0 KV, batch 2048/ubatch 512): the hybrid SWA cache
  # puts only the 13 global layers on the ctx-sized pool at
  # ~7.04 KiB/token (7072 MiB per 1M ctx) plus a constant ~52 MiB for
  # the 39 SWA layers — so even the model's full native 1048576 ctx
  # costs only ~7 GB. Budgets incl. mmproj (INT4: 14.6 GB weights +
  # 1.8 GB drafter + 7.0 GB KV + 1.6 GB mmproj + ~2.6 GB compute/
  # CUDA-graph/fragmentation reserve ≈ 27.6 GB; Q4_K_M: ≈ 29.1 GB) —
  # both fit, so every rtx entry serves the full 1M native context.
  # Q6_K (~23.8 GB weights + drafter) only fits 512k with mmproj; its
  # mmproj variant shrinks to 256k to keep vision headroom.
  #
  # NOTE: the pre-2026-12 sizing comments assumed a full-depth KV
  # cache (~13x too large); the llama_kv_cache_iswa split is what
  # makes 1M ctx viable.
  # Outside the glimmer specialisation serverPackage is the fork pin
  # (excludes the entry from the rtx INI router, which runs the
  # mainline build that cannot load the 1.5 projector); inside it
  # the service IS the fork and the entries join the router
  # (see ../default.nix).
  rtxModels = [
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-INT4";
      serverPackage = glimmerFork;
      devices = [ "CUDA0" ];
      ctxSize = 1048576;
      cacheType = "q8_0";
      weights = metaWeights;
      drafter = metaDrafter;
      extraPull = [ metaMmprojPull ];
      dflashParams = mkDflashParams metaDrafter 15;
      extraParams = [
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
      variants = {
        mmproj = mkVisionVariant null;
      };
    })
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-Q6_K";
      serverPackage = glimmerFork;
      devices = [ "CUDA0" ];
      ctxSize = 524288;
      cacheType = "q8_0";
      weights = bartowskiWeights;
      drafter = bartowskiDrafterQ4;
      extraPull = [ metaMmprojPull ];
      dflashParams = mkDflashParams bartowskiDrafterQ4 15;
      extraParams = [
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
      variants = {
        mmproj = mkVisionVariant 262144;
      };
    })
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-Q4_K_M";
      serverPackage = glimmerFork;
      devices = [ "CUDA0" ];
      ctxSize = 1048576;
      cacheType = "q8_0";
      weights = bartowskiWeightsQ4KM;
      drafter = bartowskiDrafterQ4;
      extraPull = [ metaMmprojPull ];
      dflashParams = mkDflashParams bartowskiDrafterQ4 15;
      extraParams = [
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
      variants = {
        mmproj = mkVisionVariant null;
      };
    })
  ];

  # gfx1151 (124 GiB GTT pool): same weights fit easily; text loads on
  # the mainline pin (no fork). Vision rides along as a separate
  # single-device Vulkan candidate below (the projector needs the
  # fork; variants cannot override serverPackage).
  amdModels = [
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-INT4";
      devices = [
        "Vulkan0"
        "ROCm0"
      ];
      ctxSize = 262144;
      cacheType = "q8_0";
      weights = metaWeights;
      drafter = metaDrafter;
      extraPull = [ metaMmprojPull ];
      dflashParams = mkDflashParams metaDrafter 15;
      extraParams = [
        "--no-mmap"
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
    })
    # unsloth Q8_0 (~29.6 GB weights): DFlash is OPTIONAL here — the
    # base entry serves plain (no drafter, full 262144 ctx), the
    # `-dflash` variant adds the ~2.96 GB Q8_0 drafter (still ~33 GB
    # total against the 124 GiB GTT pool).
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-Q8_0";
      devices = [
        "Vulkan0"
        "ROCm0"
      ];
      ctxSize = 262144;
      cacheType = "q8_0";
      weights = unslothWeights;
      drafter = unslothDrafter;
      dflashParams = [ ];
      extraParams = [
        "--no-mmap"
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
      variants = {
        dflash = {
          params = mkDflashParams unslothDrafter 15;
        };
      };
    })
    # bartowski Q6_K twin of the rtx entry: same weights, Q8_0 drafter
    # (GTT has no VRAM pressure), mainline build (no fork needed for
    # text), full 262144 ctx.
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-Q6_K";
      devices = [
        "Vulkan0"
        "ROCm0"
      ];
      ctxSize = 262144;
      cacheType = "q8_0";
      weights = bartowskiWeights;
      drafter = bartowskiDrafterQ8;
      dflashParams = mkDflashParams bartowskiDrafterQ8 15;
      extraParams = [
        "--no-mmap"
        "--batch-size"
        "2048"
        "--ubatch-size"
        "512"
      ];
    })
    # bartowski Q4_K_M twin of the rtx entry: same shape as the Q6_K
    # amd entry (Q8_0 drafter, mainline build, full 262144 ctx).
    (mkGlimmer {
      name = "Muse-Glimmer-1.5-30B-Q4_K_M";
      devices = [
        "Vulkan0"
        "ROCm0"
      ];
      ctxSize = 262144;
      cacheType = "q8_0";
      weights = bartowskiWeightsQ4KM;
      drafter = bartowskiDrafterQ8;
      dflashParams = mkDflashParams bartowskiDrafterQ8 15;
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
      weights = metaWeights;
      drafter = metaDrafter;
      extraPull = [ metaMmprojPull ];
      dflashParams = mkDflashParams metaDrafter 15;
      extraCapabilities = [ "vision" ];
      extraParams = [
        "--no-mmap"
        "--mmproj"
        "/models/${modelsDir}/${mmproj}"
        "--image-max-tokens"
        "4096"
      ];
    })
  ];
}
