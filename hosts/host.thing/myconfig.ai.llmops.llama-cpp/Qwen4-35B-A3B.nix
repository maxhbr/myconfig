# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Qwen4-35B-A3B GGUFs (unsloth). Multi-part GGUFs in per-quant
# subdirectories: `path` is shard 1, llama.cpp chains the remaining
# shards from the same directory (same pattern as
# Qwen3.8-Flash-Next.nix), so `hf_spec` uses the subdirectory form to
# download all shards.
# https://huggingface.co/unsloth/Qwen4-35B-A3B-GGUF
#
# Every quant carries the ~11.5 GB PLE n-gram embedding shard at its
# own quantisation (shard 2 is nearly the same size across all quants)
# — the table quality does not drop much with the LLM weights, so
# smaller quants save less than their name suggests.
#
# Architecture (`qwen4exp`, same arch family as Qwen3.8-Flash-Next):
# hybrid Gated DeltaNet linear attention + Qwen Sparse Attention
# (3:1), 40 layers, 256 experts (8 routed + 1 shared), 1M-token
# native context. Needs the llama.cpp pin moved past the merge of
# ggml-org/llama.cpp#33626 ("model: qwen4", v1.1.1): the Qwen4
# tokenizer pre-type ("qwen4", ignore_merges), the compact
# "mdML" reasoning layout, the `<|im_start|>tool` role and the
# Qwen4-35B arch metadata all land with it — see
# ../nixpkgs.overlays.llama-cpp.nix.
#
# Sampling per the model card: thinking mode temperature=1.0,
# top_p=0.95, top_k=20; non-thinking temperature=0.7, top_p=0.8,
# top_k=20, presence_penalty=1.5. The template exposes
# `reasoning_effort` (xhigh/high/low/off) and `enable_thinking`;
# llama-server maps these via `--chat-template-kwargs` (see the
# Qwen3.6-35B-A3B `preserve_thinking` precedent).
#
# Text-only here: the repo ships mmproj sidecars (mmproj-F16.gguf /
# mmproj-BF16.gguf), but qwen4exp vision serving is untested on
# gfx1151 — add a `:mmproj` variant after a serving test if needed.
{
  modelsPullDir,
}:
let
  # reasoning_effort (published as LiteLLM `model_info.reasoning`).
  # The embedded template accepts xhigh/high/low/off (anything else
  # raises -> HTTP 400; no effort = high) and renders "Reasoning effort
  # is set to <effort>." into the system turn. llama-server maps
  # reasoning_effort=none to enable_thinking=false, which the template
  # turns into effort "off" (empty <think></think>), so "none" is a real
  # off switch. The instruct-general variant only changes sampling and
  # inherits this.
  reasoning_Qwen4 = {
    efforts = [
      "none"
      "low"
      "high"
      "xhigh"
    ];
    default = "high";
  };

  # per the model card, thinking-mode defaults
  recommended_variants_Qwen4_35B_A3B = {
    thinking-general = {
      params = [
        "--temp"
        "1.0"
        "--top-p"
        "0.95"
        "--top-k"
        "20"
        "--min-p"
        "0.0"
        "--presence-penalty"
        "0.0"
      ];
    };
    instruct-general = {
      params = [
        "--temp"
        "0.7"
        "--top-p"
        "0.8"
        "--top-k"
        "20"
        "--min-p"
        "0.0"
        "--presence-penalty"
        "1.5"
      ];
    };
  };

  # Long-context KV-quant variants: ctx scaled inversely to the KV
  # bytes so the VRAM footprint of the f16 131k baseline holds. Only
  # the KV-quant overrides — no sampling variants ride along, because
  # the UD-Q5_K_XL bare name now BAKES the thinking sampling into its
  # base `params` (a sampling variant would append duplicate
  # `--temp`/`--top-p` flags: harmless on the CLI wrappers, which keep
  # the last value, but silently shadowed by the INI router, which
  # keeps the FIRST occurrence — see translateParamsToIni). The
  # UD-IQ4_XS entry below keeps the full set (it does not bake
  # sampling).
  long_ctx_kv_variants = {
    q8_0 = {
      ctxSize = 262144;
      cacheType = "q8_0";
    };
    q4_0 = {
      ctxSize = 524288;
      cacheType = "q4_0";
    };
  };
  long_ctx_variants = recommended_variants_Qwen4_35B_A3B // long_ctx_kv_variants;

  # The MTP head is a STANDALONE draft file in the repo's MTP/ subfolder
  # (base weights NOT included; the head carries only the 1-layer MTP
  # block, 2 GB at Q8_0). Same `-md` + `--spec-type draft-mtp` shape as
  # the Flash-Next entries: sidecar auto-discovery does not search MTP/,
  # so `-md` must be passed explicitly. `--spec-draft-n-max 2` is the
  # unsloth-recommended conservative default; MTP is a single-stream
  # win and a net loss at concurrency, hence `parallel = 1` with the
  # explicit `--parallel 1` (see the Flash-Next `sequential_params`
  # comment for why the flag must be in `params`).
  sequential_params = [
    "--parallel"
    "1"
  ];
  # Host-resident Engram for the 5090 entries — CUDA-only, hence
  # `cudaParams` (not `params`): the same models are re-served on
  # gfx1151 via the `fromRtxModels` twins (which inherit `params`
  # verbatim) and get Vulkan0/ROCm0 ad-hoc wrappers, where forced
  # mmap is actively wrong: upstream disables mmap support on the
  # integrated Vulkan device (ggml-vulkan.cpp: `mmap_support =
  # !is_integrated_gpu`, llama-model.cpp falls back to OFF unless
  # explicitly forced). See the rtxModels comment block for why
  # exactly these three flags (and why `mmap`, not the router global
  # `mlock`).
  rtx_mmap_params = [
    "--load-mode"
    "mmap"
    "--lazy-mode"
    "on"
    "--override-tensor"
    "per_layer_token_embd=CPU"
  ];
  mk_mtp_model = quant: shards: {
    name = "Qwen4-35B-A3B-${quant}-MTP";
    reasoning = reasoning_Qwen4;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
    path = "/models/unsloth-Qwen4-35B-A3B-GGUF/${quant}/Qwen4-35B-A3B-${quant}-00001-of-0000${toString shards}.gguf";
    pull-models = {
      target_directory = modelsPullDir;
      hf_spec = [
        "unsloth/Qwen4-35B-A3B-GGUF/${quant}" # all LLM shards
        "unsloth/Qwen4-35B-A3B-GGUF/MTP/mtp-Qwen4-35B-A3B-Q8_0.gguf"
      ];
    };
    parallel = 1;
    params = sequential_params ++ [
      "--spec-type"
      "draft-mtp"
      "--spec-draft-model"
      "/models/unsloth-Qwen4-35B-A3B-GGUF/MTP/mtp-Qwen4-35B-A3B-Q8_0.gguf"
      "--spec-draft-n-max"
      "2"
    ];
    ttl = 3600;
  };

  # RTX serving of the UD-Q5_K_XL quant, shared by the two entries
  # below. The BARE name carries the model-card thinking sampling
  # (`thinking-general`, temp 1.0 / top_p 0.95 / top_k 20):
  # previously the bare name served llama-server's stock sampling
  # because `variants` params only reach the suffixed
  # `<name>-thinking-general` deployment. `...-plain` keeps that
  # stock-sampling deployment reachable.
  mk_rtx_q5_k_xl =
    {
      name,
      params ? [ ],
      variants ? { },
    }:
    {
      inherit
        name
        params
        variants
        ;
      reasoning = reasoning_Qwen4;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/unsloth-Qwen4-35B-A3B-GGUF/UD-Q5_K_XL/Qwen4-35B-A3B-UD-Q5_K_XL-00001-of-00002.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "unsloth/Qwen4-35B-A3B-GGUF/UD-Q5_K_XL" # both LLM shards
        ];
      };
      ctxSize = 131072;
      parallel = 1;
      # Typed (not a `cudaParams` pin) so variants can override it —
      # `cudaParams` merges last and would win.
      cacheType = "f16";
      cudaParams = rtx_mmap_params ++ [
        "--parallel"
        "1"
        "--batch-size"
        "512"
        "--ubatch-size"
        "512"
      ];
      ttl = 900;
    };

  # Sampling variants for the PLAIN entry only (see the plain entry's
  # comment below for why they cannot live on the thinking base).
  plain_variants = {
    instruct-general = recommended_variants_Qwen4_35B_A3B.instruct-general // {
      # Keep the old suffixed name reachable. An alias (not an empty
      # variant): the params differ from the plain base, so they must
      # be appended (see applyVariant) — and unlike a top-level alias,
      # a VARIANT alias is dropped by fromRtxModels for the gfx1151
      # twin ("variants are dropped for now"), so it cannot collide
      # with anything on the other provider.
      aliases = [ "Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general" ];
    };
  };
in
{
  # gfx1151 (llama-swap container, Vulkan0/ROCm0): Q8_0 (~60 GB) fits
  # the 124 GiB GTT/TTM pool with room for a large KV cache.
  # ctxSize 262144 follows the Qwen3.6-35B-A3B amd precedent (native
  # is 1M; 262k is the practical llama-swap ceiling on this host).
  amdModels = [
    {
      name = "Qwen4-35B-A3B-Q8_0";
      reasoning = reasoning_Qwen4;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/unsloth-Qwen4-35B-A3B-GGUF/Q8_0/Qwen4-35B-A3B-Q8_0-00001-of-00002.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "unsloth/Qwen4-35B-A3B-GGUF/Q8_0" # both LLM shards
        ];
      };
      ctxSize = 262144;
      parallel = 4;
      kvUnified = true;
      variants = recommended_variants_Qwen4_35B_A3B;
      ttl = 3600;
    }
    # ggml-org conversion of the same model
    # (https://huggingface.co/ggml-org/Qwen4-35B-A3B-GGUF): FLAT repo
    # layout, no per-quant subdirectories, so `hf_spec` must list the
    # three Q8_0 shards file-by-file — the `"org/repo"` form would
    # pull the whole repo including the Q2_K/Q4_K quants. Unlike the
    # unsloth conversion, the 20B PLE n-gram table ships at IQ4_NL
    # INSIDE the shards and is skipped by the default `--lazy-mode
    # auto` (lazy-loaded on demand), so the on-disk ~49 GB does not
    # all land in the model's compute memory.
    {
      name = "Qwen4-35B-A3B-ggml-Q8_0";
      reasoning = reasoning_Qwen4;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/ggml-org-Qwen4-35B-A3B-GGUF/Qwen4-35B-A3B-Q8_0-00001-of-00003.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "ggml-org/Qwen4-35B-A3B-GGUF/Qwen4-35B-A3B-Q8_0-00001-of-00003.gguf"
          "ggml-org/Qwen4-35B-A3B-GGUF/Qwen4-35B-A3B-Q8_0-00002-of-00003.gguf"
          "ggml-org/Qwen4-35B-A3B-GGUF/Qwen4-35B-A3B-Q8_0-00003-of-00003.gguf"
          # MTP draft head for the `mtp` variant below. Variants inherit
          # the base's `pull-models` (lib/variants.nix) and cannot add
          # their own specs, so the head must be pulled here.
          "ggml-org/Qwen4-35B-A3B-GGUF/mtp-Qwen4-35B-A3B-Q8_0.gguf"
        ];
      };
      ctxSize = 262144;
      parallel = 4;
      kvUnified = true;
      variants = recommended_variants_Qwen4_35B_A3B // {
        # MTP speculative decoding with the repo's standalone Q8_0
        # head (2 GB; BF16/Q4_0 siblings exist — Q8_0 matches the base
        # quantisation, same pick as the unsloth `-MTP` entry below).
        # A `variants` key rather than a standalone entry, so it shares
        # the base's `pull-models`; flat variant expansion means this
        # entry gets no thinking/instruct sampling sub-variants (same
        # as the standalone `-MTP` entries). Same single-stream win /
        # concurrency-loss caveat and the same explicit `--parallel 1`
        # requirement as `mk_mtp_model`.
        mtp = {
          parallel = 1;
          params = sequential_params ++ [
            "--spec-type"
            "draft-mtp"
            "--spec-draft-model"
            "/models/ggml-org-Qwen4-35B-A3B-GGUF/mtp-Qwen4-35B-A3B-Q8_0.gguf"
            "--spec-draft-n-max"
            "2"
          ];
        };
      };
      ttl = 3600;
    }
  ]
  # MTP speculative decoding, same shapes as the Q8_0 base (262k ctx,
  # unified KV across slots). Passed as a separate model entry (not a
  # `variants` key) so it gets its own llama-swap entry and can be
  # enabled/disabled by swapping the whole model.
  ++ [
    (
      mk_mtp_model "Q8_0" 2
      // {
        ctxSize = 262144;
        kvUnified = true;
        variants = recommended_variants_Qwen4_35B_A3B;
      }
    )
  ];

  # RTX 5090 (32 GB, CUDA0 router): tuned for ONE interactive coding
  # agent — low single-stream latency, reliable tool calls, 131072
  # usable context in one slot. Baseline per the unsloth Qwen4
  # standalone-CUDA measurements (HF discussion #62): UD-IQ4_XS
  # weights (~19 GB transformer shard; the ~10.7 GB PLE shard is
  # mostly NOT resident, see below), FP16 K/V, batch/ubatch 512.
  #
  # Memory layout: transformer weights ~19 GB + FP16 KV cache for the
  # 10 QSA layers + indexer at 131k ctx ~3.8 GB + CUDA context/compute
  # buffers ~1–2 GB → ~24–25 GB of the 32 GB card, leaving headroom
  # for the decode-time MoE workspace.
  #
  # Engram (PLE n-gram table, ~9.4 GB at IQ4_XS in shard 2) stays on
  # the HOST, read per-ubatch via mmap:
  #   - `--load-mode mmap` overrides the router global `load-mode =
  #     mlock` (llama-swap-style `none` would kill both mmap and lazy
  #     reads; `mlock` would read the full 30 GB into RAM first).
  #   - `--lazy-mode on` makes the loader gather only the PLE rows of
  #     the current ubatch from the mapped file (POSIX_MADV_RANDOM on
  #     the table range, llama-model-loader.cpp `lazy_read::add`).
  #     `auto` would also pick the >4 GiB table, `on` pins it.
  #   - `--override-tensor per_layer_token_embd=CPU` is a defensive
  #     pin: under `--lazy-mode on` the PLE tensor returns early from
  #     create_tensor as lazy (CPU buffer) before overrides apply, but
  #     if mmap/lazy ever falls back (no mmap support), this still
  #     keeps the table off the GPU.
  # VRAM numbers above assume the table is NOT GPU-resident — the
  # previous "~32 GB on disk" framing lumped it in; on the 5090 the
  # fit only works WITH the mmap+lazy host path.
  rtxModels = [
    {
      name = "Qwen4-35B-A3B-UD-IQ4_XS";
      reasoning = reasoning_Qwen4;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/unsloth-Qwen4-35B-A3B-GGUF/UD-IQ4_XS/Qwen4-35B-A3B-UD-IQ4_XS-00001-of-00002.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "unsloth/Qwen4-35B-A3B-GGUF/UD-IQ4_XS" # both LLM shards
        ];
      };
      ctxSize = 131072;
      # typed `parallel = 1` is metadata-only (the router only emits the
      # INI `parallel` key above 1) — llama-server would otherwise
      # default to auto (4 slots, unified KV), splitting the 131k cache
      # and halving single-request headroom. The explicit pin lives in
      # `cudaParams` below, same reasoning as `sequential_params` in
      # Qwen3.8-Flash-Next.nix. Keeping it CUDA-only preserves the
      # gfx twins, which run the llama-server auto default today.
      parallel = 1;
      # Typed (not a `cudaParams` pin) so the variants below can
      # override it — `cudaParams` merges last and would win.
      cacheType = "f16";
      cudaParams = rtx_mmap_params ++ [
        "--parallel"
        "1"
        "--batch-size"
        "512"
        "--ubatch-size"
        "512"
      ];
      variants = long_ctx_variants;
      ttl = 900;
    }
    # Default entry: the bare name now serves the model-card
    # thinking sampling. The empty `thinking-general` variant keeps
    # the old suffixed name (`rtx5090:...-thinking-general` in litellm,
    # `...-thinking-general` in the router INI) resolving to the
    # identical deployment: applyVariant APPENDS the variant's (empty)
    # params to the parent's, so the section is byte-identical to the
    # base. Deliberately an empty variant and NOT a top-level alias —
    # fromRtxModels propagates top-level `aliases` to the gfx1151 twin,
    # which would make litellm publish the bare name twice (once per
    # provider) and turn it into a cross-GPU routed model group.
    (mk_rtx_q5_k_xl {
      name = "Qwen4-35B-A3B-UD-Q5_K_XL";
      params = recommended_variants_Qwen4_35B_A3B.thinking-general.params;
      # Only the long-ctx KV-quant variants beside the name-keeping
      # empty variant: they change nothing but ctxSize/cacheType and
      # compose with the baked-in thinking sampling. The
      # `instruct-general` sampling variant must NOT ride along — its
      # appended `--temp`/`--top-p` would be duplicate flags against
      # the base's: harmless on the CLI wrappers (last value wins)
      # but silently shadowed by the INI router, which keeps the
      # FIRST occurrence (see translateParamsToIni).
      variants = long_ctx_kv_variants // {
        thinking-general = { };
      };
    })
    # The pre-change bare-name deployment: NO sampler flags, i.e.
    # llama-server stock sampling (temp 0.8 / top_p 0.95 / top_k 40 /
    # min_p 0.05) — what the 62.2% pass_rate_2 aider polyglot run
    # (local-llm-benchmarks, 2026-12-08) used. Sampling variants must
    # live HERE, not on the thinking base: variant params are
    # APPENDED to the parent's and the INI router keeps the FIRST
    # duplicate flag (lib/router.nix translateParamsToIni), so an
    # instruct variant on the thinking base would silently keep the
    # thinking temp/top_p on the rtx5090 router.
    (mk_rtx_q5_k_xl {
      name = "Qwen4-35B-A3B-UD-Q5_K_XL-plain";
      variants = plain_variants;
    })
    (
      mk_mtp_model "UD-IQ4_XS" 2
      // {
        ctxSize = 131072;
        # cudaParams is replaced wholesale by `//` (mk_mtp_model sets
        # it to []), so re-state the full CUDA-only list here. The
        # `--parallel 1` pin already rides in mk_mtp_model's `params`
        # (via sequential_params, reaching every deployment as before),
        # so this only adds what's CUDA-specific: the host-Engram
        # path, batch sizes, and the FP16 KV pins (same rationale as
        # the base entry).
        cudaParams = rtx_mmap_params ++ [
          "--batch-size"
          "512"
          "--ubatch-size"
          "512"
          "--cache-type-k"
          "f16"
          "--cache-type-v"
          "f16"
          "--spec-draft-type-k"
          "f16"
          "--spec-draft-type-v"
          "f16"
        ];
        variants = recommended_variants_Qwen4_35B_A3B;
      }
    )
    (
      mk_mtp_model "UD-Q5_K_XL" 2
      // {
        ctxSize = 131072;
        # cudaParams is replaced wholesale by `//` (mk_mtp_model sets
        # it to []) — same restatement shape as the UD-IQ4_XS MTP
        # entry above.
        cudaParams = rtx_mmap_params ++ [
          "--batch-size"
          "512"
          "--ubatch-size"
          "512"
          "--cache-type-k"
          "f16"
          "--cache-type-v"
          "f16"
          "--spec-draft-type-k"
          "f16"
          "--spec-draft-type-v"
          "f16"
        ];
        variants = recommended_variants_Qwen4_35B_A3B;
      }
    )
  ];
  # Split across BOTH GPUs via the host's llama-server_<Device> wrapper
  # (scriptOnlyModels in default.nix): "Vulkan0,Vulkan1" makes
  # lib/scripts.nix pass `--split-mode layer --tensor-split`, with
  # Vulkan0 = RTX 5090 (32 GB) first and Vulkan1 = gfx1151 (124 GiB
  # GTT/TTM pool) second. The Q8_0 weights (~60 GB: 38.2 + 21.8 GB
  # shards) do not fit either GPU alone; "4,5" puts ~26.7 GB of
  # weights on the 5090 (~29.5 GB total with the share-proportional
  # KV/compute overhead, measured 26.6 GB at the previous "2,3") and
  # ~33 GB on gfx1151 — the 5090 is the faster device, so give it as
  # much as fits with ~2.5 GB headroom. To spill further layers to the CPU instead, add
  # `--gpu-layers <N>` (N < 40) to `params` — it overrides the
  # hardcoded `--gpu-layers all` because the generated script puts
  # `params` last and llama.cpp keeps the final flag value.
  multiGpuModels = [
    {
      name = "Qwen4-35B-A3B-Q8_0-split";
      reasoning = reasoning_Qwen4;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/unsloth-Qwen4-35B-A3B-GGUF/Q8_0/Qwen4-35B-A3B-Q8_0-00001-of-00002.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "unsloth/Qwen4-35B-A3B-GGUF/Q8_0" # both LLM shards
        ];
      };
      devices = [ "Vulkan0,Vulkan1" ];
      tensorSplit = "4,5";
      ctxSize = 262144;
      parallel = 1;
      kvUnified = true;
      variants = recommended_variants_Qwen4_35B_A3B;
      ttl = 3600;
    }
  ];
}
