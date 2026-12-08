# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Shared "reasoning effort" metadata type (NOT a NixOS module; imported
# as `import ../lib/reasoning.nix { inherit lib; }`).
#
# Describes which OpenAI-style `reasoning_effort` values a model's chat
# template actually honours. Declared on llama-cpp models
# (myconfig.ai.llmops.llama-cpp.models[*].reasoning), carried through
# myconfig.ai.llmops.localModels[*].models[*].reasoning and published by
# services.litellm.nix as LiteLLM's `model_info.reasoning`:
#
#   model_info.reasoning = {
#     supported_efforts = [ "low" "medium" "high" "max" ];
#     default_effort = "high";
#     mandatory = false;
#   };
#
# llama-server passes `reasoning_effort` to the jinja template as a
# variable; `none`/`off` additionally sets enable_thinking=false. What
# a level *does* is entirely up to the template, so list only the levels
# that change the rendered prompt (llama-server's own probe reports them
# as `chat_template_caps.reasoning_effort_levels` on GET /props).
{ lib }:
let
  inherit (lib) types mkOption;

  # Canonical ascending order (same as llama.cpp's probe candidates and
  # LiteLLM's effort vocabulary).
  effortOrder = [
    "none"
    "minimal"
    "low"
    "medium"
    "high"
    "xhigh"
    "max"
  ];

  effortEnum = types.enum effortOrder;

  sortEfforts = efforts: builtins.filter (e: builtins.elem e efforts) effortOrder;
in
{
  inherit effortOrder;

  type = types.submodule {
    options = {
      efforts = mkOption {
        type = types.listOf effortEnum;
        default = [ ];
        description = ''
          `reasoning_effort` values the model's chat template honours
          (published as `supported_efforts`, sorted ascending). Include
          "none" only when it really turns thinking off. Empty together
          with `mandatory = true` means "always thinks, no effort knob".
        '';
      };
      default = mkOption {
        type = types.nullOr effortEnum;
        default = null;
        description = ''
          Effort the template applies when the request sends none
          (published as `default_effort`). Must be one of `efforts`.
        '';
      };
      mandatory = mkOption {
        type = types.bool;
        default = false;
        description = ''
          True when thinking cannot be switched off (no `none` level, no
          `enable_thinking=false` path in the template).
        '';
      };
    };
  };

  # LiteLLM `model_info.reasoning` for a (non-null) reasoning value.
  # `default_enabled` (thinks without any reasoning_effort) is derived
  # from `default`, matching what LiteLLM reports for hosted models.
  toModelInfo =
    r:
    lib.throwIfNot (r.default == null || builtins.elem r.default r.efforts)
      "reasoning.default = \"${toString r.default}\" is not one of reasoning.efforts [ ${toString r.efforts} ]"
      (
        {
          supported_efforts = sortEfforts r.efforts;
          inherit (r) mandatory;
        }
        // lib.optionalAttrs (r.default != null) {
          default_effort = r.default;
          default_enabled = r.mandatory || r.default != "none";
        }
      );
}
