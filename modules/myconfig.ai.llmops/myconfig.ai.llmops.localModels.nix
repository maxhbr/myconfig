# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  lib,
  config,
  ...
}:
let
  reasoning = import ./lib/reasoning.nix { inherit lib; };
in
{
  options.myconfig.ai.llmops.localModels =
    with lib;
    mkOption {
      type = types.listOf (
        types.submodule {
          options = {
            name = mkOption {
              type = types.nullOr types.str;
              default = null;
              description = "Provider alias for the local server instance (defaults to '<host>:<port>')";
            };
            models = mkOption {
              type = types.listOf (
                types.oneOf [
                  types.str
                  (types.submodule {
                    options = {
                      name = mkOption {
                        type = types.str;
                        description = "Model name";
                      };
                      kind = mkOption {
                        type = types.nullOr (
                          types.enum [
                            "base"
                            "variant"
                            "alias"
                          ]
                        );
                        default = null;
                        description = ''
                          Derived classification of this model entry:
                            - "base":    an unpacked top-level model entry (as declared by
                                         the user in `myconfig.ai.llmops.llama-cpp.models`).
                            - "variant": an entry synthesized from a `variants.<n>` block;
                                         its `name` is `<base>-<n>`.
                            - "alias":   an alternative name for a base/variant model, with
                                         no llama-cpp entry of its own.
                            - null:      classification unknown (e.g. for upstream provider
                                         lists that don't carry this information).
                          This field is computed by the publisher (router.nix /
                          llama-swap.nix) and should not be set by hand.
                        '';
                      };
                      contextWindow = mkOption {
                        type = types.nullOr types.int;
                        default = null;
                        description = ''
                          Effective context window in tokens
                          (ctxSize * parallel from the source model
                          declaration). Null when the source model has no
                          explicit ctxSize (uses its own default).
                          Computed by the publisher (router.nix /
                          llama-swap.nix); should not be set by hand.
                        '';
                      };
                      tags = mkOption {
                        type = types.listOf types.str;
                        default = [ ];
                        description = ''
                          Tags for this model entry. Lineage tags come first
                          (bare model names this entry derives from, ordered
                          from nearest parent to ultimate base model),
                          followed by any user-provided tags declared on the
                          source model (and merged with the variant's own
                          tags for variants). The combined list is
                          deduplicated while preserving the first occurrence.
                          Computed by the publisher (router.nix /
                          llama-swap.nix); should not be set by hand.

                          Lineage conventions:
                            - kind = "base":    lineage = [ ]
                                                (a base has no parent)
                            - kind = "variant": lineage = [ <baseName> ]
                                                (the base it was generated from)
                            - kind = "alias" of a base:    lineage = [ <baseName> ]
                            - kind = "alias" of a variant: lineage = [ <variantName>, <baseName> ]
                                                (parent variant first, then the base
                                                that variant was generated from)
                            - kind = null:      lineage = [ ]
                                                (upstream-provided, no lineage info)

                          User tags propagate from the source model to every
                          derived entry: the base itself, all of its variants,
                          and every alias attached to either.

                          Capability tags: every capability declared on the
                          source model (llama-cpp `capabilities`, e.g. "vision",
                          "tools", "thinking", "agentic") is published by the
                          llama-cpp publishers as `cap:<capability>` in this
                          list, after the backend tag and before the user tags.
                        '';
                      };
                      # The un-prefixed spelling of the capability tags
                      # above, used by shared forward lists
                      # (hosts/shared.localModels.litellm.models.nix) whose
                      # entries the upstream LiteLLM describes WITHOUT
                      # `cap:*` tags: they carry the plain names here and
                      # re-publish them as `model_info.capabilities` via
                      # litellm.proxy.nix. llama-cpp publishers never set it
                      # (they use `tags`); the pi module accepts either
                      # spelling.
                      capabilities = mkOption {
                        type = types.listOf types.str;
                        default = [ ];
                        description = ''
                          Capabilities of the model (e.g. "thinking"),
                          for upstream-published model lists that do not
                          carry `cap:`-prefixed tags. Published to
                          LiteLLM as `model_info.capabilities` by
                          litellm.proxy.nix; consumed by the pi module's
                          reasoning detection.
                        '';
                      };
                      reasoning = mkOption {
                        type = types.nullOr reasoning.type;
                        default = null;
                        description = ''
                          Reasoning-effort metadata (see
                          ./lib/reasoning.nix), published to LiteLLM as
                          `model_info.reasoning`. Copied from the
                          llama-cpp model's `reasoning` by the publishers
                          (router.nix / llama-swap.nix) for the base,
                          variant and alias entries alike.
                        '';
                      };
                    };
                  })
                ]
              );
              default = [ ];
              description = "Model names served by this local server instance (defaults to [name] or ['<host>:<port>'])";
            };
            port = mkOption {
              type = types.int;
              description = "Port the local server is listening on";
            };
            host = mkOption {
              type = types.str;
              default = "localhost";
              description = "Host the local server is listening on";
            };
          };
        }
      );
      default = [ ];
      description = "List of local model server instances (e.g. llama-cpp) available for AI tools";
    };
  config = lib.mkIf (config.myconfig.ai.llmops.localModels != [ ]) {
    systemd.tmpfiles.rules = [
      "d /run/myconfig 0755 root root - -"
      (
        let
          localModelsJson = builtins.toJSON config.myconfig.ai.llmops.localModels;
        in
        "f /run/myconfig/localModels.json 0644 root root - ${localModelsJson}"
      )
    ];
  };
}
