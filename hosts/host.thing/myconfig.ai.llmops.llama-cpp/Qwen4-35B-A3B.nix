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

  # RTX 5090 (32 GB): only the UD-Q4 quants fit. UD-IQ4_XS (~32 GB on
  # disk) with a trimmed context is the closest to the 5090's limit;
  # ctxSize 131072 keeps weights + KV within 32 GB.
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
      parallel = 1;
      variants = recommended_variants_Qwen4_35B_A3B;
      ttl = 900;
    }
    (
      mk_mtp_model "UD-IQ4_XS" 2
      // {
        ctxSize = 131072;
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
