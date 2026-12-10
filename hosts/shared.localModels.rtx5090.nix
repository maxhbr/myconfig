# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Exposes the rtx5090 model server running on `thing` as a localModels provider.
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
  # Model IDs as exposed by `curl https://rtx5090.thing.wg0.maxhbr.local/v1/models`.
  models = [
    "Inkling-2-Mini-Q8_0"
    "Inkling-2-Mini-Q8_0-mmproj"
    "InternScience-Agents-A1-Q4_K_M"
    "InternScience-Agents-A1-Q4_K_M-mmproj"
    "Nex-N2.5-mini-Q4_K_L"
    "Nex-N2.5-mini-Q4_K_L-mmproj"
    "Qwen3.5-9B-Q5_K_M"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-instruct-general"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-instruct-reasoning"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-thinking-coding"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-MTP-thinking-general"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-instruct-general"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-instruct-reasoning"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-thinking-coding"
    "Qwen3.6-35B-A3B-UD-Q5_K_XL-thinking-general"
    "Qwen4-35B-A3B-UD-IQ4_XS"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-instruct-general-q8_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-q8_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-MTP-thinking-general-q8_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-instruct-general"
    "Qwen4-35B-A3B-UD-IQ4_XS-instruct-general-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-instruct-general-q8_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-q8_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-thinking-general"
    "Qwen4-35B-A3B-UD-IQ4_XS-thinking-general-q4_0"
    "Qwen4-35B-A3B-UD-IQ4_XS-thinking-general-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-instruct-general-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-MTP-thinking-general-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general"
    "Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-instruct-general-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-q8_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general"
    "Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general-q4_0"
    "Qwen4-35B-A3B-UD-Q5_K_XL-thinking-general-q8_0"
    "gemma-4-26B-A4B-it-UD-Q6_K_XL"
    "gemma-4-26B-A4B-it-qat-q4_0"
    "gemma-4-26B-A4B-it-qat-q4_0-mmproj"
    "gemma-4-26B-A4B-it-qat-q4_0-nothink"
    "gemma-4-31B-it-UD-Q4_K_XL"
    "gemma-4-31B-it-UD-Q4_K_XL-mmproj"
    "gemma-4-31B-it-UD-Q4_K_XL-nothink"
    "gemma-4-31B-it-qat-q4_0"
    "gemma-4-31B-it-qat-q4_0-mmproj"
    "gemma-4-31B-it-qat-q4_0-nothink"
    "tngtech-Inkling-2-Mini-NVFP4-GGUF"
    "tngtech-Inkling-2-Mini-NVFP4-GGUF-fastpp"
  ];
in
{
  config = {
    myconfig.ai.llmops.localModels = [
      {
        name = "rtx5090.thing.wg0";
        inherit models;
        host = "https://rtx5090.thing.wg0.maxhbr.local/v1";
        port = 80;
      }
    ];
  };
}
