# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# Host-level llama-swap front door for the container inference engines
# (vLLM, NInfer, Hyperflare) on host.thing, next to the deployed
# llama-server router on 33656 (myconfig.ai.llmops.llama-cpp, variant
# "llama-server"). The container factories contribute their entries to
# services.llama-swap.settings.models; this module enables the unit,
# groups them per GPU, and publishes them to localModels/LiteLLM.
#
# Ephemeral backend ports come from llama-swap's ${PORT} macro (each
# factory's cmd takes it as the launcher's host-port argument), so the
# front door port 33658 is the only fixed one (22545/22546 stay
# reserved for ad-hoc started services).
{
  config,
  lib,
  myconfig,
  ...
}:
let
  swapPort = 33658;

  # ROCm/iGPU entries (docker.vllm.rocm.nix); everything else in
  # settings.models targets the RTX 5090 (CUDA).
  rocmModelKeys = [
    "vllm:Qwen3.8-27B-FP8"
    "vllm:Nex-N2.5-mini"
  ];

  swapModels = config.services.llama-swap.settings.models;
  modelKeys = lib.attrNames swapModels;
  prefixOf = key: lib.head (lib.splitString ":" key);

  # One localModels provider per engine prefix (vllm, ninfer,
  # hyperflare), all pointing at the front door. Primary entries use
  # the llama-swap key; each alias is published as a kind="alias"
  # entry so LiteLLM also emits the bare alias form.
  providers = lib.listToAttrs (
    map (
      prefix:
      let
        keys = lib.filter (k: prefixOf k == prefix) modelKeys;
      in
      {
        name = prefix;
        value = {
          name = prefix;
          host = "127.0.0.1";
          port = swapPort;
          models = lib.concatMap (
            key:
            let
              entry = swapModels.${key};
              contextWindow = entry.contextWindow or 32768;
            in
            [
              {
                inherit contextWindow;
                name = key;
              }
            ]
            ++ map (alias: {
              kind = "alias";
              inherit contextWindow;
              name = alias;
            }) (lib.filter (alias: alias != key) (entry.aliases or [ ]))
          ) keys;
        };
      }
    ) (lib.unique (map prefixOf modelKeys))
  );
in
{
  config = lib.mkMerge [
    {
      services.llama-swap = {
        # Disabled whenever an always-on container service takes the shared
        # CUDA port directly (see specialisation.nix); those publish their
        # own localModels provider instead.
        enable = lib.mkDefault (
          !(
            config.myconfig.ai.vllm.service.enable
            || config.myconfig.ai.ninfer.service.enable
            || config.myconfig.ai.hyperflare.service.enable
          )
        );
        port = swapPort;
        listenAddress = "127.0.0.1";
        openFirewall = false;

        settings = lib.mkIf config.services.llama-swap.enable {
          # debug proxy logs, and forward the upstream (container)
          # stdout/stderr to journald: the default logToStdout "proxy"
          # drops it, hiding the actual start/stop failure behind
          # "upstream command exited prematurely".
          logLevel = "debug";
          logToStdout = "both";
          sendLoadingState = true;
          # Ephemeral backend ports stay in the 336xx block.
          startPort = 33660;
          groups = {
            # One CUDA backend at a time; ROCm models run independently on
            # the iGPU, so neither group evicts the other.
            cuda = {
              swap = true;
              exclusive = false;
              members = lib.filter (k: !(lib.elem k rocmModelKeys)) modelKeys;
            };
            rocm = {
              swap = true;
              exclusive = false;
              members = lib.filter (k: lib.elem k rocmModelKeys) modelKeys;
            };
          };
        };
      };
    }
    (lib.mkIf config.services.llama-swap.enable {
      systemd.services.llama-swap = {
        # Rootless Podman needs a real user: the nixpkgs module's
        # DynamicUser hardening would leave the launchers without user
        # storage, $HOME, or a runtime dir.
        environment = {
          XDG_RUNTIME_DIR = "/run/user/${toString config.users.users."${myconfig.user}".uid}";
          # The module also sets XDG_CACHE_HOME=/var/cache/llama-swap,
          # which would send the hyperflare launcher's serve path to a
          # different storage tree than the interactive export/run
          # commands write to (~/.cache/hyperflare, the persisted one).
          # Pin it so both resolve the same exported cores.
          HYPERFLARE_STORAGE_DIR = "/home/${myconfig.user}/.cache/hyperflare";
        };
        serviceConfig = {
          User = lib.mkForce myconfig.user;
          DynamicUser = lib.mkForce false;
          ProtectHome = lib.mkForce false;
          ProtectSystem = lib.mkForce "full";
          PrivateUsers = lib.mkForce false;
          # The container-engine launchers (vLLM/NInfer/Hyperflare) run
          # rootless Podman, which must unshare a user namespace and call
          # the newuidmap/newgidmap setuid helpers; the nixpkgs module's
          # sandbox denies both ("cannot set user namespace",
          # "unshare: Operation not permitted").
          RestrictNamespaces = lib.mkForce false;
          NoNewPrivileges = lib.mkForce false;
          CapabilityBoundingSet = lib.mkForce "~";
          SystemCallFilter = lib.mkForce "~";
          SystemCallErrorNumber = lib.mkForce "";
        };
      };

      myconfig.ai.llmops.localModels = lib.attrValues providers;
    })
  ];
}
