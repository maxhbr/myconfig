# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

{
  pkgs,
  lib,
  config,
  ...
}:
let
  reasoning = import ./lib/reasoning.nix { inherit lib; };
in
{

  imports = [
    #{
    #  # TODO: Litellm is packaged without generated prisma schema and they can not be generated on the fly with being in /nix/store:  https://github.com/NixOS/nixpkgs/issues/432925
    #  config = lib.mkIf (config.myconfig.ai.llmops.enable && config.services.litellm.enable && config.services.litellm.settings.general_settings.disable_spend_logs == false) {
    #    services.litellm = {
    #      settings.general_settings = {
    #        store_prompts_in_spend_logs = true;
    #        # disable_spend_logs = false;
    #        maximum_spend_logs_retention_period = "120d";
    #        database_url = "postgresql://litellm:litellm@127.0.0.1:${toString config.services.postgresql.port}/litellm";
    #      };
    #    };
    #    services.postgresql = {
    #      enable = true;
    #      port = 5432;
    #      ensureDatabases = [ "litellm" ];
    #      authentication = pkgs.lib.mkOverride 10 ''
    #        #type database DBuser origin-address auth-method
    #        local all      all     trust
    #        # ipv4
    #        host  all      all     127.0.0.1/32   trust
    #        # ipv6
    #        host  all      all     ::1/128        trust
    #      '';
    #      initialScript = pkgs.writeText "backend-initScript" ''
    #        CREATE ROLE litellm WITH LOGIN PASSWORD 'litellm' CREATEDB;
    #        CREATE DATABASE litellm;
    #        GRANT ALL PRIVILEGES ON DATABASE litellm TO litellm;
    #      '';
    #    };
    #  };
    #}
  ];
  config = lib.mkIf (config.myconfig.ai.llmops.enable && config.services.litellm.enable) {
    # # The nixpkgs litellm module uses DynamicUser = true, which requires
    # # /var/lib/litellm to be a symlink → /var/lib/private/litellm.
    # # However, its own systemd.tmpfiles.rules creates /var/lib/litellm as a
    # # real directory (via "d /var/lib/litellm/ui"), so when litellm.service
    # # starts, DynamicUser's symlink creation fails with STATUS=238/STATE_DIRECTORY
    # # ("File exists"). On impermanence systems this happens on every boot.
    # #
    # # Fix: run a oneshot service after tmpfiles-setup but before litellm that
    # # converts the real directory to the symlink DynamicUser expects.
    # systemd.services.litellm-state-dir-fix = {
    #   description = "Fix litellm state directory for DynamicUser";
    #   before = [ "litellm.service" ];
    #   wantedBy = [ "litellm.service" ];
    #   after = [ "systemd-tmpfiles-setup.service" ];
    #   serviceConfig = {
    #     Type = "oneshot";
    #     RemainAfterExit = true;
    #     ExecStart = pkgs.writeShellScript "litellm-state-dir-fix" ''
    #       set -euo pipefail
    #       # Ensure the private state directory exists (DynamicUser target)
    #       mkdir -p /var/lib/private/litellm
    #       # If tmpfiles created /var/lib/litellm as a real directory, replace it
    #       # with the relative symlink that DynamicUser expects.
    #       if [ -d /var/lib/litellm ] && [ ! -L /var/lib/litellm ]; then
    #         rm -rf /var/lib/litellm
    #         ln -s private/litellm /var/lib/litellm
    #       elif [ ! -e /var/lib/litellm ]; then
    #         ln -s private/litellm /var/lib/litellm
    #       fi
    #     '';
    #   };
    # };

    services.litellm = {
      host = lib.mkForce "127.0.0.1";
      port = lib.mkForce 4000;
      # `expression`, `prometheus-client` and the other proxy runtime deps
      # are all covered by the nixpkgs `optional-dependencies` lists below
      # (`expression` 5.6.0 is packaged by the pinned `nixpkgs` input now,
      # so no local build is needed anymore).
      package = pkgs.python3Packages.toPythonApplication (
        pkgs.python3Packages.litellm.overridePythonAttrs (oldAttrs: {
          # PEP 517 closure: base dependencies plus the extra lists the
          # nixpkgs module adds for the service: proxy + extra_proxy +
          # proxy-runtime (the last includes prometheus-client, needed
          # for the `prometheus` callback configured below when
          # observability is enabled; `expression` ships in these lists
          # too).
          dependencies =
            (oldAttrs.dependencies or [ ])
            ++ pkgs.python3Packages.litellm.optional-dependencies.proxy
            ++ pkgs.python3Packages.litellm.optional-dependencies.extra_proxy
            ++ pkgs.python3Packages.litellm.optional-dependencies.proxy-runtime;
        })
      );

      settings.general_settings = {
        disable_spend_logs = true;
        request_timeout = 3600; # 60 minutes, upstream default is 600s (10 min)
        # LiteLLM refuses to start with no master key set. Every instance
        # in this deployment is intentionally credential-free (loopback-only
        # forwarding proxies, home-network local-models gateway), so permit
        # the unset key instead of breaking the unauthenticated clients.
        dangerously_permit_weak_or_unset_master_key = true;
        # GET /health sends a *real* chat completion ("test from litellm")
        # to every deployment, with unbounded parallelism by default
        # (asyncio.gather over the whole model_list). For on-demand local
        # backends (llama-swap / llama-server router) a single /health
        # call therefore starts many multi-GB models at once, which
        # OOM'd thing (Strix Halo unified memory) at boot. Together with
        # the per-deployment `disable_background_health_check` flags set
        # below, this makes /health skip the auto-generated local
        # deployments entirely; the concurrency bound keeps any
        # remaining (e.g. externally added) deployments from firing
        # more than a handful of probes in parallel either.
        health_check_skip_disabled_background_models = true;
        health_check_concurrency = 4;
      };
      settings.litellm_settings = {
        # Silently drop OpenAI-spec params the resolved provider does not
        # support instead of failing with UnsupportedParamsError. Clients
        # cannot know which params survive the proxy's per-provider
        # mapping (e.g. pi sends `store: false` to every OpenAI-compatible
        # endpoint; anthropic/… entries reject it), so the proxy is the
        # right place to be lenient.
        drop_params = true;
        # Serve /v1/messages for the `openai/*` deployments below through
        # chat/completions rather than litellm's Responses-API bridge.
        # The bridge sends Anthropic history upstream as Responses `input`
        # items: assistant turns become bare `{role, content}` items with no
        # `type`, and reasoning items carry no `content` array. llama.cpp's
        # Responses implementation requires both, so it answers 400
        # "Cannot determine type of 'item'" / "item['content'] is not an
        # array" on any request that replays an assistant turn. These
        # backends implement chat/completions completely.
        use_chat_completions_url_for_anthropic_messages = true;
      }
      // lib.optionalAttrs config.myconfig.observability.client.enable {
        callbacks = [ "prometheus" ];
      };
      # `mkDefault` (priority 1000) so that a host can override this
      # generated list with a plain `=` (priority 100) while still
      # *merging* (concatenating) with other priority-100 definitions
      # — e.g. the skainet/trustedtokens entries added by the tng.nix
      # flake. Without this, a host that wants to replace the
      # auto-generated prefixed entries has to use `mkForce` (priority
      # 50), which silently discards those other contributors. See
      # hosts/shared.litellm.proxy.nix for the override case.
      settings.model_list = lib.mkDefault (
        lib.optionals (config.myconfig.ai.llmops.localModels != [ ]) (
          lib.concatMap (
            model:
            let
              hostPort = "${model.host}:${toString model.port}";
              providerName = if model.name != null then model.name else hostPort;
              modelNames = if model.models != [ ] then model.models else [ providerName ];
            in
            lib.concatMap (
              modelEntry:
              let
                modelName = if lib.isAttrs modelEntry then modelEntry.name else modelEntry;
                # Computed in router.nix / llama-swap.nix:
                #   - "base" / "variant" -> a real llama-cpp model section,
                #     published as `${providerName}:${modelName}`.
                #   - "alias"            -> piggybacks on a base/variant
                #     model. Additionally emit a bare `${modelName}`
                #     litellm entry so callers can use the short form
                #     across providers (this preserves the old
                #     three-entries-per-alias behaviour where aliases
                #     used to be nested under a parent model entry).
                #   - null               -> upstream-provided name with
                #     no classification (e.g. shared.localModels.litellm.nix);
                #     emit only the prefixed form.
                modelKind = if lib.isAttrs modelEntry then (modelEntry.kind or null) else null;
                modelTags = if lib.isAttrs modelEntry then (modelEntry.tags or [ ]) else [ ];
                modelContextWindow = if lib.isAttrs modelEntry then (modelEntry.contextWindow or null) else null;
                modelReasoning = if lib.isAttrs modelEntry then (modelEntry.reasoning or null) else null;
                # `litellm_params.tags` is LiteLLM's standard tag field
                # (used by tag-based routing and surfaced on
                # /model/info). The list assembled here is, in order
                # (deduped, first occurrence wins):
                #   1. the localModels `kind` ("base"/"variant"/"alias"),
                #      so downstream tools can filter on classification
                #      without re-parsing the model name;
                #   2. the provider name (e.g. "rtx5090", "gfx1151") so
                #      tag-based routing can pin requests to a specific
                #      backend GPU. When `serviceProviderName` is unset,
                #      `providerName` falls back to "<host>:<port>",
                #      which is still a stable per-backend label;
                #   3. the lineage + user-provided tags the publisher
                #      attached (see
                #      `myconfig.ai.llmops.localModels.<provider>.models[*].tags`).
                tagList = lib.unique (
                  (lib.optional (modelKind != null) modelKind) ++ [ providerName ] ++ modelTags
                );
                litellmParams = {
                  model = "openai/${modelName}";
                  api_base = "http://${hostPort}/v1";
                  api_key = "not-needed";
                  request = {
                    allowPrivateNetwork = true;
                  };
                }
                // lib.optionalAttrs (tagList != [ ]) { tags = tagList; }
                // lib.optionalAttrs (modelContextWindow != null) {
                  max_input_tokens = modelContextWindow;
                  max_tokens = lib.min (modelContextWindow / 4) 65536;
                };
                # `model_info.disable_background_health_check` keeps these
                # deployments out of litellm health checks (both the
                # background loop and targeted GET /health runs, once
                # `health_check_skip_disabled_background_models` is set).
                # The backends here are on-demand (llama-swap swaps models
                # in on first request; the llama-server router loads them
                # per `models-max`), so a health probe would actually
                # *start* models — see the general_settings comment
                # above for why that must not happen.
                #
                # `model_info.reasoning` (supported_efforts /
                # default_effort / mandatory) mirrors what LiteLLM reports
                # for hosted models, so clients can tell which
                # `reasoning_effort` values the backend's chat template
                # honours (`supported_openai_params` lists
                # reasoning_effort for every openai/ model regardless).
                modelInfo = {
                  disable_background_health_check = true;
                }
                // lib.optionalAttrs (modelReasoning != null) {
                  reasoning = reasoning.toModelInfo modelReasoning;
                };
                entry = {
                  model_name = "${providerName}:${modelName}";
                  litellm_params = litellmParams;
                  model_info = modelInfo;
                };
              in
              [ entry ]
              ++ lib.optional (modelKind == "alias") {
                model_name = modelName;
                litellm_params = litellmParams;
                model_info = modelInfo;
              }
            ) modelNames
          ) config.myconfig.ai.llmops.localModels
        )
      );
      # settings.router_settings = {
      #   model_group_alias = {
      #     "gpt-4" = "gpt-4o"
      #   };
      # };
    };

    home-manager.sharedModules = [
      {
        home.packages = with pkgs; [
          (writeShellApplication {
            name = "litellm-logs";
            text = ''
              set -euo pipefail
              journalctl --follow --pager-end --unit litellm.service
            '';
          })
          (writeShellApplication {
            name = "litellm-restart";
            text = ''
              set -euo pipefail
              echo "Restarting LiteLLM..."
              sudo systemctl restart litellm.service
              echo "LiteLLM restarted. Check status with: systemctl status litellm.service"
            '';
          })
        ];
      }
    ];
  };
}
