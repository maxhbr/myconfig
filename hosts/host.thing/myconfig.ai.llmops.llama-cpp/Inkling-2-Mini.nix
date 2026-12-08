# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Thinking Machines Lab "Inkling 2 Mini" (looped-transformer MoE,
# 5.4B active / 26B total), ggml-org GGUFs:
#   https://huggingface.co/ggml-org/Inkling-2-Mini-GGUF
#   https://unsloth.ai/docs/models/inkling-2-mini
#
# The ggml-org files use the `inkling2_loop` layout, which mainline llama.cpp
# reads only after #32694/#32704 (both merged after the v1.0.0 tag the pinned
# nixpkgs builds), so the host overlay re-pins ALL llama.cpp backends to a
# commit containing them (see ../nixpkgs.overlays.llama-cpp.nix).
# No `serverPackage` needed: the device-default builds read the layout, so
# the entries participate in the routers/llama-swap like any other model
# (rtx INI router on port 33656 included).
#
# Sampling follows the Unsloth guide (temp 1.0 / top-p 1.0 / top-k 0 /
# min-p 0.0, --jinja with the embedded chat template, native 1M context).
# Vision via the Q8_0 mmproj projector on the :mmproj variants (validated
# against the pinned build: `inkling2v` projector loads and ingests images).
#
# Sizing: the KV cache costs ~32 KiB/token (f16 — measured: the 1M-ctx
# f16 cache tried to allocate 32 GiB and OOM'd gfx1151 when another
# model was resident), ~16 KiB/token (q8_0), ~8 KiB/token (q4_0).
# Weights: Q8_0 ≈ 27.6 GB, IQ4_NL ≈ 14.6 GB. Every entry pins an
# explicit ctxSize/cacheType pair sized for its backend:
#   - gfx1151 (124 GiB GTT pool): 524288 ctx + q8_0 KV (Q8_0 ≈ 36 GB
#     total). This is double the 262144 ROCm deep-context cap in
#     doc/qwen38-gfx1151/profiles.md — that cap marks the *tested*
#     configuration, not a hard limit, and the 8 GiB KV is nowhere
#     near the pool.
#   - rtx5090 (32 GB VRAM): IQ4_NL at 262144 ctx + q8_0 KV ≈ 19 GB;
#     Q8_0 at 32768 ctx + q4_0 KV ≈ 28 GB — the tightest entry,
#     mirroring Nanbeige4.3-33B-Q6_K_S; halve its ctxSize if it fails
#     to load. The tngtech NVFP4 entry (RTX-only, see below) runs
#     458752 ctx + q8_0 KV + drafter at the DEFAULT ubatch — the
#     card's 600K figure is optimistic on this machine (524288 still
#     OOM'd), so the base sits at 448 Ki (0.75 x 512k-class KV ≈
#     7.3 GiB, ≈ 28 GiB total). The sweep's UB1024 optimum grows the
#     pp compute buffer from ~3 to ~6 GiB; the fastpp variant buys
#     that back with context (393216) instead of stretching the base
#     past what fits.
#
# Loop guardrails: the model card warns the model "sometimes became stuck in
# long reasoning loops" and recommends output-token limits. The reasoning
# budget is the direct fix — it counts tokens inside the
# <|content_thinking|> block and, when exhausted, force-feeds the
# end-of-thinking tag (with a wrap-up note) so the answer still completes.
# It is a server-side default: clients may override it per request via
# `reasoning_budget_tokens`. --n-predict is only a fallback cap for clients
# that send no max_tokens (LiteLLM always sends one); reasoning-budget then
# binds the thinking part of the same budget.
#
# DSpark speculative decoding on the ggml-org entries is WIRED BUT OFF:
# their only published drafter (unsloth dspark-Inkling-2-Mini-Q8_0.gguf,
# arch `dflash`) fails to load on mainline with a vocab-padding shape
# mismatch (markov_w1 expects the unpadded 200058 vocab, the file stores
# 201024). Flip `dspark` to true to re-try once a compatible drafter or
# upstream fix exists; the hf_spec entry and params are generated
# conditionally. The tngtech NVFP4 entry below pairs with tngtech's own
# DSpark conversion (from the original's mtp.safetensors) instead, which
# the model card reports working on stock upstream builds.
{
  lib,
  modelsPullDir,
}:
let
  modelsDir = "/models/ggml-org-Inkling-2-Mini-GGUF";

  # reasoning_effort (published as LiteLLM `model_info.reasoning`). The
  # embedded template (same in the ggml-org and tngtech GGUFs) maps the
  # effort to a numeric "Thinking effort level" system hint: none 0,
  # minimal 0.1, low 0.2, medium 0.7, high 0.9, xhigh/max 0.99; no
  # effort = 0.9, i.e. high. llama-server's own probe (GET /props
  # chat_template_caps.reasoning_effort_levels) reports
  # none/minimal/low/medium/high/max. Published subset:
  #   - xhigh is an alias of max (same render) -> max only;
  #   - minimal (0.1) is next to indistinguishable from low (0.2);
  #   - none does NOT turn thinking off: llama-server sets
  #     enable_thinking=false, which this template ignores, and the
  #     hint is only a hint (measured through LiteLLM, one hard math prompt:
  #     none 1085 / low 780 / high 2351 / max 4343 completion tokens,
  #     2850 with no effort). Hence mandatory = true: there is no off.
  reasoning = {
    efforts = [
      "low"
      "medium"
      "high"
      "max"
    ];
    default = "high";
    mandatory = true;
  };

  # LFS oids from
  # https://huggingface.co/api/models/ggml-org/Inkling-2-Mini-GGUF/tree/main?blobs=true
  sha256s = {
    Q8_0 = "d57542f8aea5d7639beba5fc4ae7f584754916f63ac5d5a69328c27f652f45da";
    IQ4_NL = "cbdf3fa9dc50a4124977980f37da4f1fa764b0cfe800d275cd43d26ce2a81af4";
    "mmproj-Q8_0" = "233287272ec5ac39b4168677aba54a4c024f202410f5629fac1830e1059f8abb";
    dspark = "2ec78510da837e8fc3be54a14757a0c5fbd2d8d9e85a0d92853fafdf674f3773";
  };

  # tngtech repackage: the NVFP4 expert weights are a bit-exact copy of
  # the original checkpoint (no dequantize→re-quantize round trip) run
  # on llama.cpp's native Blackwell FP4 tensor-core path. NVFP4 has no
  # Vulkan/ROCm kernels, hence RTX-only — the `lib.hasInfix "NVFP4"`
  # filter in default.nix keeps it out of the gfx1151 container. The
  # DSpark drafter here is tngtech's own conversion (NOT the unsloth
  # file described as broken in the header); n-max 1 is the card's
  # measured optimum at temperature 1 (+15 % decode on a desktop
  # 5090). The GGUF bakes the native sampling defaults (temp 1.0,
  # top-k 0, top-p/min-p untruncated), so no sampler flags are needed.
  nvfp4Dir = "/models/tngtech-Inkling-2-Mini-NVFP4-GGUF";
  nvfp4 = {
    name = "tngtech-Inkling-2-Mini-NVFP4-GGUF";
    # `-a Inkling-2-Mini` from the model card's server command.
    aliases = [ "Inkling-2-Mini" ];
    inherit reasoning;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
    path = "${nvfp4Dir}/Inkling-2-Mini-NVFP4.gguf";
    sha256 = "1c0bd89f92e1a156a3d7ad177db9d899f3e4a8bcd94d3dd401a97e98b86f3958";
    pull-models = {
      target_directory = modelsPullDir;
      hf_spec = [
        "tngtech/Inkling-2-Mini-NVFP4-GGUF/Inkling-2-Mini-NVFP4.gguf"
        "tngtech/Inkling-2-Mini-NVFP4-GGUF/Inkling-2-Mini-DSpark-Q8_0.gguf"
      ];
    };
    ctxSize = 458752;
    cacheType = "q8_0";
    parallel = 1;
    ttl = 1800;
    params = [
      # Pin the slot count to 1 (same rationale as mkInkling): the
      # auto mode would quarter the per-request context.
      "--parallel"
      "1"
      "--jinja"
      # No --batch-size/--ubatch-size in the base: the llama-bench sweep
      # (pp4096 @ d8192, CUDA0, 2026-12-07) found UB1024 ~+5 % over the
      # default UB512 — but the bigger compute buffer OOMs at the
      # 600k-class context this base profile targets (see header). The
      # trade is exposed as the `fastpp` variant instead: same model,
      # ~400k ctx, UB1024 batches.
      "--spec-type"
      "draft-dspark"
      "--spec-draft-model"
      "${nvfp4Dir}/Inkling-2-Mini-DSpark-Q8_0.gguf"
      "--spec-draft-n-max"
      "1"
      "--spec-draft-ngl"
      "all"
      # Loop guardrail, same rationale as the ggml-org entries.
      "--reasoning-budget"
      "6144"
      "--reasoning-budget-message"
      "Reasoning budget exhausted. Summarize what you established and give the final answer now."
      "--n-predict"
      "16384"
    ];
    # Second profile for the same weights: keep the sweep's UB1024
    # prefill win (~+5 %) by paying with context. 393216 ctx frees the
    # ~3 GiB the UB1024 compute buffer needs on top of the UB512 one
    # (KV q8_0 ≈ 16 KiB/tok → 6.25 GB, ≈ 512k*16KiB − 400k*16KiB),
    # giving the 600k→512k→400k ladder a fast-prefill rung. Both
    # profiles carry the drafter; only ctx and batch flags differ.
    variants = {
      fastpp = {
        ctxSize = 393216;
        params = [
          "--batch-size"
          "2048"
          "--ubatch-size"
          "1024"
        ];
      };
    };
  };

  mkInkling =
    quant:
    # `dspark` mirrors the guide's optional drafter; currently OFF — see the
    # header comment. When false, the entry serves the base model without
    # speculative decoding.
    dspark: ctxSize: cacheType:
    let
      mmproj = "mmproj-Inkling-2-Mini-${quant}.gguf";
    in
    {
      name = "Inkling-2-Mini-${quant}";
      inherit reasoning;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "${modelsDir}/Inkling-2-Mini-${quant}.gguf";
      sha256 = sha256s.${quant};
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "ggml-org/Inkling-2-Mini-GGUF/Inkling-2-Mini-${quant}.gguf"
          "ggml-org/Inkling-2-Mini-GGUF/${mmproj}"
        ]
        ++ lib.optionals dspark [ "unsloth/Inkling-2-Mini-GGUF/dspark-Inkling-2-Mini-Q8_0.gguf" ];
      };
      inherit
        ctxSize
        cacheType
        ;
      parallel = 1;
      ttl = 1800;
      params = [
        # Pin the slot count to 1: omitting --parallel selects
        # llama.cpp's auto mode (4 slots, unified KV), which would
        # quarter the per-request context at the same --ctx-size.
        "--parallel"
        "1"
        "--jinja"
        "--temp"
        "1.0"
        "--top-p"
        "1.0"
        "--top-k"
        "0"
        "--min-p"
        "0.0"
        # Cap runaway thinking: once 6144 tokens are spent inside the
        # thinking block, the sampler injects the wrap-up message and the
        # end tag, so the model must produce its final answer (it keeps
        # generating within the remaining response budget). LiteLLM caps
        # total output at contextWindow/4 = 262144, well above the
        # 16384 --n-predict cap and 6144 thinking budget; thinking + answer
        # still easily fit.
        "--reasoning-budget"
        "6144"
        "--reasoning-budget-message"
        "Reasoning budget exhausted. Summarize what you established and give the final answer now."
        # Server-side output cap for clients that send no max_tokens;
        # per-request max_tokens/n_predict still overrides it.
        "--n-predict"
        "16384"
      ]
      ++ lib.optionals dspark [
        "--spec-type"
        "draft-dspark"
        "--model-draft"
        "/models/unsloth-Inkling-2-Mini-GGUF/dspark-Inkling-2-Mini-Q8_0.gguf"
        "--spec-draft-n-max"
        "3"
      ];
      variants = {
        # Vision variant: mmproj projector per the guide's server command
        # (the projector is optional; the base entries stay text-only).
        mmproj = {
          mmproj = "${modelsDir}/${mmproj}";
          capabilities = [ "vision" ];
        };
      };
    };
in
{
  # Same names on both hosts (so the shared-name dedup machinery in
  # default.nix — scriptOnlyVulkan1Names, fromRtxModels, pull-models —
  # treats these like any other shared model), but backend-sized
  # ctxSize/cacheType per the header: the rtx config serves its entries
  # on Vulkan0/CUDA0 (INI router + ad-hoc wrappers), the gfx container
  # serves the amd entries on Vulkan0/ROCm0 (llama-swap).
  rtxModels = [
    # Q8_0 only: the IQ4_NL file consistently fails to load on CUDA0 —
    # weights reach 100%, then llama-server exits 1, under both q8_0 and
    # q4_0 KV at 262144 ctx (the Q8_0 entry at 32768/q4_0 loads fine).
    (mkInkling "Q8_0" false 32768 "q4_0")
    nvfp4
  ];

  amdModels = [
    (mkInkling "Q8_0" false 524288 "q8_0")
  ];
}
