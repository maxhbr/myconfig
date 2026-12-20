# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Exposes the gfx1151 model server running on `thing` as a localModels provider.
# The server listens on `0.0.0.0:80` on `thing` (firewall-restricted to
# wg0, see hosts/host.thing/default.nix), so peers reach it via the
# wg0 IP.
#
# Regenerate with: ./hosts/shared.localModels.update.sh
{
  config,
  pkgs,
  lib,
  myconfig,
  inputs,
  ...
}:
let
  # Model IDs as exposed by `curl https://gfx1151.thing.wg0.maxhbr.local/v1/models`.
  models = [
    "Inkling-2-Mini-Q8_0"
    "Inkling-2-Mini-Q8_0-mmproj"
    "InternScience-Agents-A1-Q4_K_M"
    "InternScience-Agents-A1-Q8_0"
    "Kolibri-1.1-Q8_0"
    "Kolibri-1.1-Q8_0-nothink"
    "Muse-Glimmer-1.5-30B-INT4"
    "Muse-Glimmer-1.5-30B-INT4-mmproj"
    "Muse-Glimmer-1.5-30B-Q4_K_M"
    "Muse-Glimmer-1.5-30B-Q6_K"
    "Muse-Glimmer-1.5-30B-Q8_0"
    "Muse-Glimmer-1.5-30B-Q8_0-dflash"
    "Nex-N2.5-mini-Q4_K_L"
    "Nex-N2.5-mini-Q6_K_L"
    "Nex-N2.5-mini-Q6_K_L-mmproj"
    "Qwen3-235B-A22B-Instruct-Q2_K_L"
    "Qwen3.5-9B-Q5_K_M"
    "Qwen3.8-27B-MTP-Q8_0"
    "Qwen3.8-27B-MTP-Q8_0-general-tasks"
    "Qwen3.8-27B-MTP-Q8_0-instruct-general-tasks"
    "Qwen3.8-27B-MTP-Q8_0-instruct-reasoning-tasks"
    "Qwen3.8-27B-MTP-Q8_0-precise-coding-tasks"
    "Qwen3.8-27B-MTP-Q8_0-q8_0"
    "Qwen3.8-27B-MTP-ngram-Q4_K_XL"
    "Qwen3.8-27B-Q8_0"
    "Qwen3.8-27B-Q8_0-general-tasks"
    "Qwen3.8-27B-Q8_0-instruct-general-tasks"
    "Qwen3.8-27B-Q8_0-instruct-reasoning-tasks"
    "Qwen3.8-27B-Q8_0-precise-coding-tasks"
    "Qwen3.8-27B-Q8_0-q8_0"
    "Qwen3.8-27B-UD-Q8_K_XL"
    "Qwen3.8-27B-UD-Q8_K_XL-general-tasks"
    "Qwen3.8-27B-UD-Q8_K_XL-instruct-general-tasks"
    "Qwen3.8-27B-UD-Q8_K_XL-instruct-reasoning-tasks"
    "Qwen3.8-27B-UD-Q8_K_XL-precise-coding-tasks"
    "Qwen4-35B-A3B-Q8_0"
    "Qwen4-35B-A3B-Q8_0-MTP"
    "Qwen4-35B-A3B-Q8_0-MTP-instruct-general"
    "Qwen4-35B-A3B-Q8_0-MTP-thinking-general"
    "Qwen4-35B-A3B-Q8_0-instruct-general"
    "Qwen4-35B-A3B-Q8_0-thinking-general"
    "Qwen4-35B-A3B-UD-IQ4_XS"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP"
    "Qwen4-35B-A3B-UD-Q5_K_XL"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP"
    "Qwen4-35B-A3B-ggml-Q8_0"
    "Qwen4-35B-A3B-ggml-Q8_0-instruct-general"
    "Qwen4-35B-A3B-ggml-Q8_0-mtp"
    "Qwen4-35B-A3B-ggml-Q8_0-thinking-general"
    "ROCm0:Inkling-2-Mini-Q8_0"
    "ROCm0:Inkling-2-Mini-Q8_0-mmproj"
    "ROCm0:InternScience-Agents-A1-Q4_K_M"
    "ROCm0:InternScience-Agents-A1-Q8_0"
    "ROCm0:Muse-Glimmer-1.5-30B-INT4"
    "ROCm0:Muse-Glimmer-1.5-30B-Q4_K_M"
    "ROCm0:Muse-Glimmer-1.5-30B-Q6_K"
    "ROCm0:Muse-Glimmer-1.5-30B-Q8_0"
    "ROCm0:Muse-Glimmer-1.5-30B-Q8_0-dflash"
    "ROCm0:Nex-N2.5-mini-Q4_K_L"
    "ROCm0:Nex-N2.5-mini-Q6_K_L"
    "ROCm0:Nex-N2.5-mini-Q6_K_L-mmproj"
    "ROCm0:Qwen3-235B-A22B-Instruct-Q2_K_L"
    "ROCm0:Qwen3.5-9B-Q5_K_M"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0-general-tasks"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0-instruct-general-tasks"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0-instruct-reasoning-tasks"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0-precise-coding-tasks"
    "ROCm0:Qwen3.8-27B-MTP-Q8_0-q8_0"
    "ROCm0:Qwen3.8-27B-Q8_0"
    "ROCm0:Qwen3.8-27B-Q8_0-general-tasks"
    "ROCm0:Qwen3.8-27B-Q8_0-instruct-general-tasks"
    "ROCm0:Qwen3.8-27B-Q8_0-instruct-reasoning-tasks"
    "ROCm0:Qwen3.8-27B-Q8_0-precise-coding-tasks"
    "ROCm0:Qwen3.8-27B-Q8_0-q8_0"
    "ROCm0:Qwen3.8-27B-UD-Q8_K_XL"
    "ROCm0:Qwen3.8-27B-UD-Q8_K_XL-general-tasks"
    "ROCm0:Qwen3.8-27B-UD-Q8_K_XL-instruct-general-tasks"
    "ROCm0:Qwen3.8-27B-UD-Q8_K_XL-instruct-reasoning-tasks"
    "ROCm0:Qwen3.8-27B-UD-Q8_K_XL-precise-coding-tasks"
    "ROCm0:Qwen4-35B-A3B-Q8_0"
    "ROCm0:Qwen4-35B-A3B-Q8_0-MTP"
    "ROCm0:Qwen4-35B-A3B-Q8_0-MTP-instruct-general"
    "ROCm0:Qwen4-35B-A3B-Q8_0-MTP-thinking-general"
    "ROCm0:Qwen4-35B-A3B-Q8_0-instruct-general"
    "ROCm0:Qwen4-35B-A3B-Q8_0-thinking-general"
    "ROCm0:Qwen4-35B-A3B-UD-IQ4_XS"
    "ROCm0:Qwen4-35B-A3B-UD-IQ4_XS-MTP"
    "ROCm0:Qwen4-35B-A3B-UD-Q5_K_XL"
    "ROCm0:Qwen4-35B-A3B-UD-Q5_K_XL-MTP"
    "ROCm0:Qwen4-35B-A3B-ggml-Q8_0"
    "ROCm0:Qwen4-35B-A3B-ggml-Q8_0-instruct-general"
    "ROCm0:Qwen4-35B-A3B-ggml-Q8_0-mtp"
    "ROCm0:Qwen4-35B-A3B-ggml-Q8_0-thinking-general"
    "ROCm0:gemma-4-26B-A4B-it-UD-Q6_K_XL"
    "ROCm0:gemma-4-26B-A4B-it-UD-Q8_K_XL"
    "ROCm0:gemma-4-26B-A4B-it-qat-q4_0"
    "ROCm0:gemma-4-31B-it-BF16"
    "ROCm0:gemma-4-31B-it-UD-Q4_K_XL"
    "ROCm0:gemma-4-31B-it-UD-Q5_K_XL"
    "ROCm0:gemma-4-31B-it-qat-q4_0"
    "gemma-4-26B-A4B-it-UD-Q6_K_XL"
    "gemma-4-26B-A4B-it-UD-Q8_K_XL"
    "gemma-4-26B-A4B-it-qat-q4_0"
    "gemma-4-31B-it-BF16"
    "gemma-4-31B-it-UD-Q4_K_XL"
    "gemma-4-31B-it-UD-Q5_K_XL"
    "gemma-4-31B-it-qat-q4_0"
  ];
in
{
  config = {
    myconfig.ai.llmops.localModels = [
      {
        name = "gfx1151.thing.wg0";
        inherit models;
        host = "https://gfx1151.thing.wg0.maxhbr.local/v1";
        port = 80;
      }
    ];
  };
}
