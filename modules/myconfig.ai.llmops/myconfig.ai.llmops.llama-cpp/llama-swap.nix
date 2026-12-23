# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# llama-swap backend for the llama-cpp module.
#
# Consumes `config.myconfig.ai.llmops.llama-cpp.models` and wires it into
# - `services.llama-swap.settings.{models,groups}`
# - `myconfig.ai.llmops.localModels` (so other modules can discover the served models)
# - home-manager packages for each generated llama-server / llama-bench
#   wrapper, plus aggregate `llama-bench-all` / `llama-bench_<device>`
#   runners.
#
# Gated on `config.services.llama-swap.enable`, so hosts that don't run
# llama-swap simply leave their declared models inert. When
# `myconfig.ai.llmops.llama-cpp.serviceVariant = "llama-swap"`, this module
# also auto-enables `services.llama-swap.enable` (mkDefault) so the
# host only needs to set port / listenAddress / openFirewall.
{
  config,
  options,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig.ai.llmops.llama-cpp;
  llamaLib = import ./lib { inherit lib pkgs; };
  inherit (llamaLib) variants scripts;

  hasGpuVariant = llamaLib.devices.mkHasGpuVariant { inherit config options; };
  guardDevice = llamaLib.devices.mkGuardDevice hasGpuVariant;
  inherit (llamaLib.devices) deviceIndex backendForDevice;
  inherit (scripts) mkLlamaScript mkLlamaBenchScript mkLlamaBenchAggregate;

  unpackedModels = variants.unpackModels cfg.models;

  # --- llama-swap model entries -------------------------------------------

  # Generate a single llama-swap model entry backed by a shell application.
  mkModelEntry =
    {
      model,
      device,
      isFirstDevice ? false,
      unlisted ? false,
    }:
    let
      script = mkLlamaScript { inherit model device; };
      modelKey =
        (if unlisted then "unlisted:" else "") + (if isFirstDevice then "" else "${device}:") + model.name;
    in
    {
      "${modelKey}" = {
        cmd = "${lib.getExe script} \${PORT}";
        ttl = model.ttl;
        inherit unlisted;
        aliases = lib.optionals (isFirstDevice && unlisted == false) model.aliases;
      };
    };

  # Generate model entries for a list of devices, optionally marking them
  # as unlisted.
  mkDeviceEntries =
    {
      model,
      devices,
      unlisted ? false,
    }:
    let
      firstDevice = if devices != [ ] then builtins.head devices else null;
    in
    map (
      device:
      let
        isFirstDevice = device == firstDevice;
      in
      mkModelEntry {
        inherit
          model
          device
          isFirstDevice
          unlisted
          ;
      }
    ) devices;

  mkModelEntries =
    model:
    mkDeviceEntries {
      inherit model;
      devices = builtins.filter guardDevice model.devices;
    }
    ++ mkDeviceEntries {
      inherit model;
      devices = builtins.filter guardDevice model.unlistedDevices;
      unlisted = true;
    };

  allModels = lib.mkMerge (lib.concatMap mkModelEntries unpackedModels);

  # --- home-manager scripts ----------------------------------------------

  mkScriptDeviceEntries =
    {
      model,
      devices,
    }:
    lib.concatMap (
      device:
      lib.optionals (guardDevice device) ([
        (mkLlamaScript { inherit model device; })
        (mkLlamaBenchScript { inherit model device; })
      ])
    ) devices;

  mkScriptEntries =
    model:
    mkScriptDeviceEntries {
      inherit model;
      devices = model.devices;
    }
    ++ mkScriptDeviceEntries {
      inherit model;
      devices = model.unlistedDevices;
    };

  allScripts = lib.concatMap mkScriptEntries unpackedModels;

  # Names of all generated llama-bench-* scripts.
  benchScriptNames = lib.concatMap (
    s: lib.optional (lib.hasPrefix "llama-bench_" s.name) s.name
  ) allScripts;

  # All distinct devices that have at least one generated
  # llama-bench_<device>_* script.
  benchDevices = lib.unique (
    lib.concatMap (
      n:
      let
        # Strip the "llama-bench_" prefix, then take everything up to
        # the next "_".
        rest = lib.removePrefix "llama-bench_" n;
        parts = lib.splitString "_" rest;
      in
      lib.optional (parts != [ ]) (builtins.head parts)
    ) benchScriptNames
  );

  # The catch-all aggregate that runs every generated bench script.
  llamaBenchAll = mkLlamaBenchAggregate {
    name = "llama-bench-all";
    scripts = benchScriptNames;
    runtimeInputs = allScripts;
  };

  # Per-device aggregates: llama-bench_CUDA0, llama-bench_Vulkan0, ...
  # NOTE: runtimeInputs is intentionally `allScripts` (not the filtered
  # subset) to match the historical behaviour and preserve closure-equal
  # output paths between refactors.
  llamaBenchPerDevice = map (
    device:
    mkLlamaBenchAggregate {
      name = "llama-bench_${device}";
      scripts = builtins.filter (n: lib.hasPrefix "llama-bench_${device}_" n) benchScriptNames;
      runtimeInputs = allScripts;
    }
  ) benchDevices;

  # --- llama-swap groups (one per (group, GPU)) --------------------------

  # Build groups: one group per (model-group, physical-GPU) pair.
  # Models on different GPUs can run simultaneously. Within the same
  # GPU and group, models swap by default (they share VRAM). The
  # group name comes from the model's `group` attribute (default
  # "default"); swap/exclusive/persistent come from `cfg.groups`.
  allGroups =
    let
      # Build (group-name, gpu-index, model-key) triples for a set of
      # devices. `firstDevice` is the first *listed* (non-unlisted) device
      # for the model; it determines which entry uses an unprefixed key —
      # matching the naming convention used in `mkModelEntry`.
      mkGroupGpuPairs =
        {
          model,
          devices,
          firstDevice,
          unlisted ? false,
        }:
        lib.concatMap (
          device:
          lib.optionals (guardDevice device) ([
            {
              groupName = model.group;
              gpu = deviceIndex device;
              key =
                (if unlisted then "unlisted:" else "")
                + (if device == firstDevice then "" else "${device}:")
                + model.name;
            }
          ])
        ) devices;
      groupGpuPairs = lib.concatMap (
        model:
        let
          firstDevice =
            let
              guarded = builtins.filter guardDevice model.devices;
            in
            if guarded != [ ] then builtins.head guarded else null;
        in
        mkGroupGpuPairs {
          inherit model firstDevice;
          devices = model.devices;
        }
        ++ mkGroupGpuPairs {
          inherit model firstDevice;
          devices = model.unlistedDevices;
          unlisted = true;
        }
      ) unpackedModels;
      # Distinct (group-name, gpu-index) pairs that actually have members.
      groupGpuKeys = lib.unique (
        map (p: {
          name = p.groupName;
          gpu = p.gpu;
        }) groupGpuPairs
      );
      membersFor =
        name: gpu: map (p: p.key) (builtins.filter (p: p.groupName == name && p.gpu == gpu) groupGpuPairs);
      # Look up group settings from cfg.groups, falling back to defaults
      # for groups not explicitly configured.
      groupSettings =
        name:
        cfg.groups.${name} or {
          swap = true;
          exclusive = false;
          persistent = false;
        };
    in
    lib.listToAttrs (
      map (
        gk:
        let
          settings = groupSettings gk.name;
        in
        {
          name = "${gk.name}_gpu${gk.gpu}";
          value = {
            swap = settings.swap;
            exclusive = settings.exclusive;
            persistent = settings.persistent;
            members = membersFor gk.name gk.gpu;
          };
        }
      ) groupGpuKeys
    );

  # --- localModels names ------------------------------------------------
  #
  # Each unpacked model contributes:
  #   - one `{ name; kind; tags; }` entry per device it runs on
  #     (firstDevice is unprefixed; subsequent devices get a "<dev>:" prefix
  #     so they remain distinct in the published list). `_kind` is "base"
  #     or "variant", propagated from `lib/variants.nix:unpackContainedVariants`.
  #     Lineage `tags`:
  #       - base    -> []
  #       - variant -> [ _baseName ]
  #   - one `{ name = alias; kind = "alias"; tags; }` entry per declared
  #     alias. llama-swap itself only registers aliases against the
  #     first-device entry (see `mkModelEntry`), but the alias is still
  #     resolvable on the served port, so we publish it once at the
  #     registry level. Lineage `tags` for the alias depend on its parent:
  #       - alias of base    -> [ <base.name> ]
  #       - alias of variant -> [ <variant.name>, <base.name> ]

  # Lineage tags for a model entry itself (not for its aliases).
  modelLineageTags = m: if m._kind == "variant" then [ m._baseName ] else [ ];

  # Capability tags from the structured `capabilities` declaration
  # (see options.nix): published as `cap:<capability>` in the
  # localModels tags only, not in llama-swap's INI `tags=` key.
  capabilityTags = m: map (c: "cap:${c}") (m._capabilities or [ ]);

  # Lineage tags for an alias of a model: the model's own name first,
  # then (only for a variant parent) the base it came from. This gives
  # an alias of a variant two tags; an alias of a base just one.
  aliasLineageTags = m: [ m.name ] ++ modelLineageTags m;

  # Final `tags` list published for a model entry: lineage first, then
  # the device's llama.cpp backend ("cuda" / "rocm" / "vulkan", from
  # `backendForDevice`) so tag-based routing can pin requests to a
  # specific backend without parsing the device string, then the
  # capability tags (`cap:<capability>`), then the
  # user-provided tags (already pre-merged with the parent's tags in
  # `lib/variants.nix` for variants). Deduped while preserving the
  # first occurrence. Aliases reuse this with the alias-specific
  # lineage. `device` is the resolved llama-cpp device string
  # (e.g. "CUDA0") that this entry is being served on. For aliases —
  # which only register on the firstDevice (see `mkModelEntry`) — we
  # use the firstDevice of the model's `devices` list to derive the
  # backend tag.
  modelTags =
    device: m:
    lib.unique (
      modelLineageTags m
      ++ (lib.optional (backendForDevice device != null) (backendForDevice device))
      ++ capabilityTags m
      ++ (m._userTags or [ ])
    );
  aliasTags =
    device: m:
    lib.unique (
      aliasLineageTags m
      ++ (lib.optional (backendForDevice device != null) (backendForDevice device))
      ++ capabilityTags m
      ++ (m._userTags or [ ])
    );

  # Effective context window for a model entry: the context a SINGLE
  # request can use, i.e. llama.cpp's `n_ctx_seq`, which is exactly
  # `ctxSize` under both slot layouts (see the `ctxSize` option in
  # ./options.nix). null when the model uses its own default.
  #
  # This used to be `ctxSize * parallel`, which advertised `parallel`
  # times the context any single request can address (a 262144-token
  # model with `parallel = 4` was published to LiteLLM — and from there
  # to the agents — as a 1048576-token model).
  effectiveContextWindow = m: m.ctxSize;

  mkModelEntriesForDevices =
    { model, devices }:
    let
      firstDevice = if devices != [ ] then builtins.head devices else null;
    in
    lib.concatMap (
      device:
      lib.optionals (guardDevice device) [
        {
          name = if device == firstDevice then model.name else "${device}:${model.name}";
          kind = model._kind;
          contextWindow = effectiveContextWindow model;
          tags = modelTags device model;
          reasoning = model.reasoning or null;
        }
      ]
    ) devices;

  # Pick the device whose backend tag should be attached to a model's
  # aliases. llama-swap only registers each alias on the
  # firstDevice entry of `model.devices` (see `mkModelEntry`), so the
  # alias is reachable on whichever backend that device names. Fall
  # back to the first `unlistedDevices` entry if `devices` is empty.
  aliasDeviceForModel =
    model:
    let
      ds = model.devices ++ model.unlistedDevices;
      guarded = builtins.filter guardDevice ds;
    in
    if guarded != [ ] then builtins.head guarded else null;

  allModelEntries = lib.concatMap (
    model:
    mkModelEntriesForDevices {
      inherit model;
      devices = model.devices;
    }
    ++ mkModelEntriesForDevices {
      inherit model;
      devices = model.unlistedDevices;
    }
    ++ (map (a: {
      name = a;
      kind = "alias";
      contextWindow = effectiveContextWindow model;
      tags = aliasTags (aliasDeviceForModel model) model;
      reasoning = model.reasoning or null;
    }) model.aliases)
  ) unpackedModels;
in
{
  config = lib.mkMerge [
    # Auto-enable services.llama-swap when the host opts in via the
    # serviceVariant enum, and route the backend-agnostic
    # `myconfig.ai.llmops.llama-cpp.service{Port,ListenAddress,OpenFirewall}`
    # options into the corresponding `services.llama-swap.*` fields.
    # `mkDefault` keeps explicit `services.llama-swap.*` overrides
    # winning (useful in containers where the inner config wants to
    # set things directly).
    (lib.mkIf (cfg.serviceVariant == "llama-swap") {
      services.llama-swap = {
        enable = lib.mkDefault true;
        port = lib.mkDefault cfg.servicePort;
        listenAddress = lib.mkDefault cfg.serviceListenAddress;
        openFirewall = lib.mkDefault cfg.serviceOpenFirewall;
      };
    })

    # Only the llama-swap variant publishes GGUF wrappers here; a host
    # that enables services.llama-swap for other backends (e.g. the
    # container engines on host.thing) supplies its own settings.
    (lib.mkIf (cfg.serviceVariant == "llama-swap" && config.services.llama-swap.enable) {
      myconfig.ai.llmops.localModels = [
        (
          let
            port = config.services.llama-swap.port;
          in
          {
            name =
              if cfg.serviceProviderName != null then cfg.serviceProviderName else "llama-swap-${toString port}";
            models = allModelEntries;
            port = port;
          }
        )
      ];

      services.llama-swap = {
        settings = {
          sendLoadingState = true;
          models = allModels;
          groups = allGroups;
        };
      };

      systemd.services.llama-swap = {
        # https://github.com/nixos/nixpkgs/issues/441531
        environment.XDG_CACHE_HOME = "/var/cache/llama-swap";
        serviceConfig.CacheDirectory = "llama-swap";
      };
    })
  ];
}
