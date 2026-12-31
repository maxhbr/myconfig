# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Mistral 5 Nano Preview, NemoChonk family (95.2B total / 6.7B active
# MoE): https://huggingface.co/mistralai/NemoChonk-Nano-95B-A7B-Preview
# GGUF (unsloth, UD quantisations):
#   https://huggingface.co/unsloth/NemoChonk-Nano-95B-A7B-Preview-GGUF
#
# Architecture (verified from the GGUF header): arch `nemochonk`, 40
# blocks, 512 routed experts (10 active) + 1 shared, MoE latent size
# 768, hyper-connection streams 3, hybrid layout — 2 dense-FFN prefix
# blocks, 2 dense tail blocks, 10 full-attention MQA blocks
# (head_count_kv 1, head_dim 256) with a lightning indexer (top_k
# 2048, head_size 128), the remaining 36 blocks recurrent
# (gated-delta-net SSM: group_count 24, state_size 128, inner_size
# 1536 -> GATED_LINEAR_ATTN head_size 64). Native context 1048576,
# vocab ~262k (tekken), embedded mistral_common v15 chat template
# with reasoning_effort low/high/max (default high), tools, vision.
#
# Mainline status: `nemochonk` support merged upstream 2026-12-17
# (PR ggml-org/llama.cpp#35028) — one day after the llama.cpp v1.2.0
# tag that the locked nixpkgs ships. The entry is therefore served
# from the b13836 upstream pin as `serverPackage`
# (../nixpkgs.overlays.llama-cpp-nemochonk.nix). AMD (gfx1151) runtime
# is untested upstream (validation was Metal/CUDA); Vulkan0-only
# candidate until validated.
#
# Quant sizing (GGUF header file_type 38 = MOSTLY_MXFP4_MOE): the MoE
# experts stay MXFP4 even in the "Q8_K_XL" build (only 1d / dense
# tensors are Q8_K), so UD-Q8_K_XL is 2 shards totalling ~54.0 GiB —
# it fits the 124 GiB GTT pool with the KV cache comfortably. The
# KV cost is dominated by the 10 full-attention blocks; the
# recurrent blocks hold a constant-size state.
#
# Vision: the repo ships mmproj-BF16.gguf (~3.1 GiB, pixtral-style
# projector); each entry gets a `:mmproj` variant via the auto-
# generated `variants.mmproj` (same pattern as Nex-N2.5-mini).
#
# MTP draft (mtp-NemoChonk-Nano-95B-A7B-Preview-Q8_0.gguf, ~3.3 GiB)
# exists but is NOT served yet: the MTP graph needs a llama-server
# with the nemochonk MTP path validated on this backend first.
#
# Recommended sampling (model card): temperature 1.0, top_p 1.0,
# min_p 0.005. llama-server defaults match except min_p, so only
# --min-p is passed.
#
# Sizing note: 10 attention blocks * head_count_kv 1 * head_dim 256 *
# 2 (K+V) * 2 bytes (f16) ≈ 10 KiB/token — a 262144-token ctx costs
# ~2.6 GiB KV, leaving ample GTT headroom next to the 54 GiB weights.
{
  modelsPullDir,
  llama-cpp-nemochonk,
}:
let
  modelsDir = "unsloth-NemoChonk-Nano-95B-A7B-Preview-GGUF";

  # The embedded template raises on any effort outside
  # low/high/max; "none"/enable_thinking is not a template path, so
  # thinking cannot be switched off — mandatory.
  reasoning = {
    efforts = [
      "low"
      "high"
      "max"
    ];
    default = "high";
    mandatory = true;
  };

  # LFS oids from
  # https://huggingface.co/api/models/unsloth/NemoChonk-Nano-95B-A7B-Preview-GGUF/tree/main?blobs=true
  # (shard 1 = the `path` target; shard 2 rides along via the subdir
  # pull spec and is loaded by llama-server automatically).
  shard1Sha256 = "6ec65a7884ab65aa334d30bdfd8f918a779ee9d35745221f1950abf883701392";
  mmprojSha256 = "6bbdcc3e5c69bc909d19fbd9f7eaaf35096018354398ec723198d932b0b1087b";
in
{
  amdModels = [
    {
      name = "NemoChonk-Nano-95B-UD-Q8_K_XL";
      reasoning = reasoning;
      capabilities = [
        "thinking"
        "tools"
        "agentic"
      ];
      path = "/models/${modelsDir}/UD-Q8_K_XL/NemoChonk-Nano-95B-A7B-Preview-UD-Q8_K_XL-00001-of-00002.gguf";
      pull-models = {
        target_directory = modelsPullDir;
        hf_spec = [
          "unsloth/NemoChonk-Nano-95B-A7B-Preview-GGUF/UD-Q8_K_XL"
          "unsloth/NemoChonk-Nano-95B-A7B-Preview-GGUF/mmproj-BF16.gguf"
        ];
      };
      sha256 = shard1Sha256;
      devices = [ "Vulkan0" ];
      serverPackage = llama-cpp-nemochonk;
      ctxSize = 262144;
      cacheType = "f16";
      parallel = 1;
      ttl = 3600;
      group = "NemoChonk";
      tags = [
        "candidate"
        "vulkan"
        "Q8_K_XL"
        "mxfp4-moe"
      ];
      variants = {
        mmproj = {
          mmproj = "/models/${modelsDir}/mmproj-BF16.gguf";
          capabilities = [ "vision" ];
        };
      };
      params = [
        "--min-p"
        "0.005"
        "--jinja"
      ];
    }
  ];
}
