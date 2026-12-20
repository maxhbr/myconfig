# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Single source of truth for the model names published by thing's
# LiteLLM proxy (the output of
#   curl http://thing.wg0.maxhbr.local:4000/models
# ). Consumed by both:
#   - hosts/shared.localModels.litellm.nix   (direct localModels providers)
#   - hosts/shared.litellm.proxy.nix          (local LiteLLM proxy: f13, p14)
#
# Each entry is either a bare model-name string or a
# `{ name; contextWindow; maxOutputTokens?; capabilities?; }` attrset. Both numbers
# come from the upstream LiteLLM's `/model/info` (which reports what the
# llama-cpp module declares), falling back to the backend
# llama-server's `--ctx-size` for models that LiteLLM does not describe;
# the rest are bare strings. `capabilities` mirrors the upstream's
# `cap:*` tags (see build_budget_map); entries the upstream describes
# without tags keep their hand-maintained value across a regen only while
# the upstream stays tag-less — a regen re-emits from the scrape.
#
# Regenerate with: ./hosts/shared.localModels.update.sh
[
  {
    name = "Inkling-2-Mini";
    contextWindow = 458752;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Inkling-2-Mini-Q8_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Inkling-2-Mini-Q8_0-mmproj";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
      "vision"
    ];
  }
  {
    name = "gfx1151:InternScience-Agents-A1-Q4_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:InternScience-Agents-A1-Q8_0";
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Kolibri-1.1-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Kolibri-1.1-Q8_0-nothink";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Muse-Glimmer-1.5-30B-INT4";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Muse-Glimmer-1.5-30B-INT4-mmproj";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
      "vision"
    ];
  }
  {
    name = "gfx1151:Nex-N2.5-mini-Q4_K_L";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Nex-N2.5-mini-Q6_K_L";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Nex-N2.5-mini-Q6_K_L-mmproj";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen3-235B-A22B-Instruct-Q2_K_L";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.5-9B-Q5_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-BF16";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-BF16-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-BF16-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-BF16-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-BF16-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-MTP-BF16";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-MTP-BF16-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-MTP-BF16-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-MTP-BF16-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-MTP-BF16-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-Q8_0-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-Q8_0-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q5_K_XL";
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-Q8_0-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-MTP-ngram-Q4_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-Q8_0-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-UD-Q8_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-UD-Q8_K_XL-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-UD-Q8_K_XL-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-UD-Q8_K_XL-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen3.8-27B-UD-Q8_K_XL-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0-MTP";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0-MTP-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0-MTP-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-UD-IQ4_XS";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-UD-IQ4_XS-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-UD-Q5_K_XL";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-ggml-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-ggml-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-ggml-Q8_0-mtp";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:Qwen4-35B-A3B-ggml-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Inkling-2-Mini-Q8_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Inkling-2-Mini-Q8_0-mmproj";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:InternScience-Agents-A1-Q4_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:InternScience-Agents-A1-Q8_0";
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Muse-Glimmer-1.5-30B-INT4";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Nex-N2.5-mini-Q4_K_L";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Nex-N2.5-mini-Q6_K_L";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Nex-N2.5-mini-Q6_K_L-mmproj";
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3-235B-A22B-Instruct-Q2_K_L";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.5-9B-Q5_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-BF16";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-BF16-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-BF16-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-BF16-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-BF16-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-MTP-BF16";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-MTP-BF16-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-MTP-BF16-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-MTP-BF16-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-MTP-BF16-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-Q8_0-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-Q8_0-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q5_K_XL";
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.6-35B-A3B-UD-Q8_K_XL-MTP-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-MTP-Q8_0-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-Q8_0-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-UD-Q8_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-UD-Q8_K_XL-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-UD-Q8_K_XL-instruct-general-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-UD-Q8_K_XL-instruct-reasoning-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen3.8-27B-UD-Q8_K_XL-precise-coding-tasks";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0-MTP";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0-MTP-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0-MTP-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-UD-IQ4_XS";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-UD-IQ4_XS-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-UD-Q5_K_XL";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-ggml-Q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-ggml-Q8_0-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-ggml-Q8_0-mtp";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:Qwen4-35B-A3B-ggml-Q8_0-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-26B-A4B-it-UD-Q6_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-26B-A4B-it-UD-Q8_K_XL";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-26B-A4B-it-qat-q4_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-31B-it-BF16";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-31B-it-UD-Q4_K_XL";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-31B-it-UD-Q5_K_XL";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:ROCm0:gemma-4-31B-it-qat-q4_0";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-26B-A4B-it-UD-Q6_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-26B-A4B-it-UD-Q8_K_XL";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-26B-A4B-it-qat-q4_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-31B-it-BF16";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-31B-it-UD-Q4_K_XL";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-31B-it-UD-Q5_K_XL";
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "gfx1151:gemma-4-31B-it-qat-q4_0";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  "localhost:22545:localhost:22545"
  "localhost:22546:localhost:22546"
  {
    name = "rtx5090:Inkling-2-Mini";
    contextWindow = 458752;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Inkling-2-Mini-Q8_0";
    contextWindow = 32768;
    maxOutputTokens = 8192;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Inkling-2-Mini-Q8_0-mmproj";
    contextWindow = 32768;
    maxOutputTokens = 8192;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
      "vision"
    ];
  }
  {
    name = "rtx5090:InternScience-Agents-A1-Q4_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "rtx5090:InternScience-Agents-A1-Q4_K_M-mmproj";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "vision"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Nex-N2.5-mini-Q4_K_L";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Nex-N2.5-mini-Q4_K_L-mmproj";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [
      "thinking"
      "tools"
      "vision"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen3.5-9B-Q5_K_M";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-instruct-general";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-instruct-reasoning";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-thinking-coding";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-thinking-general";
    contextWindow = 184320;
    maxOutputTokens = 46080;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-instruct-general";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-instruct-reasoning";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-thinking-coding";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen3.6-35B-A3B-UD-Q5_K_XL-thinking-general";
    contextWindow = 262144;
    maxOutputTokens = 262144;
    capabilities = [ "thinking" ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-instruct-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-instruct-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-instruct-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-thinking-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-thinking-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-IQ4_XS-thinking-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general";
    contextWindow = 131072;
    maxOutputTokens = 32768;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general-q4_0";
    contextWindow = 524288;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general-q8_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:gemma-4-26B-A4B-it-UD-Q6_K_XL";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-26B-A4B-it-qat-q4_0";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-26B-A4B-it-qat-q4_0-mmproj";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-26B-A4B-it-qat-q4_0-nothink";
    contextWindow = 262144;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-UD-Q4_K_XL";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-UD-Q4_K_XL-mmproj";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-UD-Q4_K_XL-nothink";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-qat-q4_0";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-qat-q4_0-mmproj";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:gemma-4-31B-it-qat-q4_0-nothink";
    contextWindow = 65536;
    maxOutputTokens = 16384;
    capabilities = [
      "thinking"
      "vision"
    ];
  }
  {
    name = "rtx5090:tngtech-Inkling-2-Mini-NVFP4-GGUF";
    contextWindow = 458752;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "rtx5090:tngtech-Inkling-2-Mini-NVFP4-GGUF-fastpp";
    contextWindow = 393216;
    maxOutputTokens = 65536;
    capabilities = [
      "thinking"
      "tools"
      "agentic"
    ];
  }
  {
    name = "trustedtokens/Qwen/Qwen3.6-35B-A3B-FP8";
    contextWindow = 262144;
    maxOutputTokens = 262144;
  }
  {
    name = "trustedtokens/Qwen/Qwen3.8-27B";
    contextWindow = 1000000;
    maxOutputTokens = 1000000;
  }
  {
    name = "trustedtokens/Qwen/Qwen4-35B-A3B-FP8";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/auto";
    contextWindow = 1000000;
    maxOutputTokens = 1000000;
  }
  {
    name = "trustedtokens/deepseek-ai/DeepSeek-V4.1-Flash-1017";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/google/gemma-4-26B-A4B-it";
    contextWindow = 262144;
    maxOutputTokens = 262144;
  }
  {
    name = "trustedtokens/nvidia/NVIDIA-Nemotron-3.5-Super-VL-120B-A12B";
    contextWindow = 262144;
    maxOutputTokens = 262144;
  }
  {
    name = "trustedtokens/openai/gpt-oss-120b";
    contextWindow = 131072;
    maxOutputTokens = 131072;
  }
  {
    name = "trustedtokens/tencent/Hy4-flash-FP8";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/thinkingmachines/Inkling-2-Mini";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/tng-decision/perplexity-ai/pplx-decider-flash-v1.2";
    contextWindow = 262144;
    maxOutputTokens = 262144;
  }
  {
    name = "trustedtokens/tng-embedding/Alibaba-NLP/gte-Qwen2-7B-instruct";
    contextWindow = 32768;
    maxOutputTokens = 32768;
  }
  {
    name = "trustedtokens/tng-embedding/BAAI/bge-large-en-v1.5";
    contextWindow = 512;
    maxOutputTokens = 512;
  }
  {
    name = "trustedtokens/tng-embedding/Qwen/Qwen3-Embedding-8B";
    contextWindow = 40960;
    maxOutputTokens = 40960;
  }
  {
    name = "trustedtokens/tng-embedding/intfloat/e5-large-v2";
    contextWindow = 512;
    maxOutputTokens = 512;
  }
  {
    name = "trustedtokens/tng-embedding/intfloat/multilingual-e5-large";
    contextWindow = 512;
    maxOutputTokens = 512;
  }
  {
    name = "trustedtokens/tng-embedding/llmrails/ember-v1";
    contextWindow = 512;
    maxOutputTokens = 512;
  }
  {
    name = "trustedtokens/tng-embedding/thenlper/gte-large";
    contextWindow = 512;
    maxOutputTokens = 512;
  }
  {
    name = "trustedtokens/tng-internal/Amazon-FMR/Ergo";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/tng-internal/Qwen/Qwen3Guard-Gen-8B";
    contextWindow = 32768;
    maxOutputTokens = 32768;
  }
  {
    name = "trustedtokens/tng-internal/mistralai/Mistral-Small-3.2-24B-Instruct-2506";
    contextWindow = 30001;
    maxOutputTokens = 30001;
  }
  {
    name = "trustedtokens/tng-internal/tngtech/olmocr-7B-faithful";
    contextWindow = 8192;
    maxOutputTokens = 8192;
  }
  {
    name = "trustedtokens/tng-internal/zai-org/GLM-5.3-long-context";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
  {
    name = "trustedtokens/tngtech/DeepSeek-TNG-R1T2-Chimera";
    contextWindow = 65536;
    maxOutputTokens = 65536;
  }
  {
    name = "trustedtokens/zai-org/GLM-5.3";
    contextWindow = 230000;
    maxOutputTokens = 230000;
  }
  {
    name = "trustedtokens/zai-org/GLM-5.3-Flash";
    contextWindow = 1048576;
    maxOutputTokens = 1048576;
  }
]
