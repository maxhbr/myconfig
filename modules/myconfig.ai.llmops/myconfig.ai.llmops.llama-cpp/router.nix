# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Per-device llama-server router backend for the llama-cpp module.
#
# Two distinct (but related) features live here:
#
#  1. `router.enable` — home-manager wrappers `llama-server_<Device>`
#     that launch llama-server with the device-specific INI preset.
#     Independent of which (if any) system service runs.
#
#  2. `serviceVariant == "llama-server"` — wire the same INI into the
#     upstream nixpkgs `services.llama-cpp` module so a system-managed
#     systemd unit serves the models for `serviceDevice`. Also
#     publishes `myconfig.ai.llmops.localModels` so downstream tools (litellm,
#     opencode, ...) can discover the served models.
#
# The companion variant `serviceVariant == "llama-swap"` lives in
# ./llama-swap.nix.
#
# Per-device wrappers run
#
#   llama-server --models-preset <generated.ini> --models-max <N>
#                --port <port> [extra args]
#
# where `<generated.ini>` contains every model whose `devices ++
# unlistedDevices` list includes `<Device>`. The router lets the user
# (or an upstream proxy) switch between models at runtime via the
# OpenAI-compatible `model` field while keeping a fixed port per
# device.
{
  config,
  options,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig.ai.llmops.llama-cpp;
  rcfg = cfg.router;

  llamaLib = import ./lib { inherit lib pkgs; };
  inherit (llamaLib) variants devices router;

  hasGpuVariant = devices.mkHasGpuVariant { inherit config options; };
  guardDevice = devices.mkGuardDevice hasGpuVariant;
  inherit (devices) backendForDevice;

  unpackedModels = variants.unpackModels cfg.models;

  # Every device declared anywhere (in `devices` or `unlistedDevices`)
  # by any model, filtered by host hardware capability so e.g. a Vulkan
  # device on a CUDA-only host disappears.
  allDevices = lib.unique (
    lib.concatMap (m: builtins.filter guardDevice (m.devices ++ m.unlistedDevices)) unpackedModels
  );

  # Models that include `device` in either `devices` or
  # `unlistedDevices`. The "unlisted" distinction has no router
  # analogue — every section in the INI is API-reachable. We fold both
  # lists in so the router exposes every model the user marked for
  # this device.
  #
  # Models with a per-model `serverPackage` override are excluded: the
  # router uses a single `services.llama-cpp.package` binary for every
  # section in its INI preset, so it cannot serve models that need a
  # different build. Those models are still available via llama-swap
  # and the per-(model, device) script wrappers.
  modelsForDevice =
    device:
    builtins.filter (
      m: m.serverPackage == null && builtins.elem device (m.devices ++ m.unlistedDevices)
    ) unpackedModels;

  # `[*]` shared defaults applied to every model unless overridden in
  # a per-model section. Mirrors the flags that scripts.nix bakes into
  # each generated wrapper.
  globalKeys = {
    gpu-layers = "all";
    flash-attn = "on";
    # llama.cpp 0.4.1 removed `--mlock` in favour of `--load-mode`;
    # `mlock` = read the model into RAM and mlock it (the old
    # `--mlock` behaviour).
    load-mode = "mlock";
    metrics = true;
    no-webui = true;
    # Disable per-slot *context checkpoints* (-ctxcp / --ctx-checkpoints
    # / --swa-checkpoints, default 32 in llama.cpp b9xxx). This is the
    # mechanism that actually hard-aborts on our SWA models. During
    # update_slots, when n_swa forces a partial-cache reuse the server
    # tries to restore a saved context checkpoint via
    # common_prompt_checkpoint::load_tgt -> llama_state_seq_set_data_ext;
    # when the saved blob can't be reloaded into the KV cache it
    # GGML_ABORTs instead of degrading to a full re-prefill:
    #
    #   slot update_slots: ... n_swa = 1024
    #   slot update_slots: ... Checking checkpoint with [..] against ..
    #   state_read_meta: failed to find available cells in kv cache
    #   common.cpp:2093: checkpoint size mismatch: expected N, got 0
    #   state_seq_set_data: error loading state: failed to restore kv cache
    #   -> ggml_abort, the whole llama-server process dies and never recovers
    #
    # With ctx-checkpoints = 0 no checkpoints are ever created
    # (server-context.cpp: `do_checkpoint = n_ctx_checkpoints > 0`), so
    # the restore branch is never taken and the slot falls back to full
    # prompt re-processing (`do_reset`) instead of aborting. Drop this
    # once the upstream restore path degrades gracefully instead of
    # aborting (see ggml-org/llama.cpp PR #15293).
    ctx-checkpoints = 0;

    # Also disable the idle-slot prompt save/restore path
    # (--cache-idle-slots, default-on). It has a separate but related
    # abort site (slot_save_and_clear / state restore) that can fire
    # under the same SWA + RAM-cache-pressure conditions. Keeping it off
    # leaves ordinary same-prompt KV reuse intact.
    cache-idle-slots = false;

    # Increase the server-side slot timeout (seconds). The default (30 s)
    # is hit when a slot waits longer than that for the next generated
    # token — which happens routinely on large Qwen3.8 prompts that need
    # full re-prefilling (SWA forces a reset): the prefill alone can take
    # tens of seconds at > 1 k tokens/s on 40 k-token contexts.
    # See https://github.com/ggml-org/llama.cpp/pull/22907
    timeout = 600;

    # Disable idle sleep — Qwen3.8-27B (same qwen35 CUDA path as
    # Qwen3.6-27B) has a CUDA bug that triggers
    # after the server goes to sleep and wakes up.
    # See https://github.com/ggml-org/llama.cpp/issues/24694
    # sleep-idle-seconds = 500;
    # Disable automatic fit so the router uses our explicit configuration
    # deterministically rather than trying to auto-size.
    fit = "off";
  };

  # Lineage tags for a model entry itself (not for its aliases).
  # `_baseName` and `_kind` come from
  # `lib/variants.nix:unpackContainedVariants`:
  #   - base    -> []
  #   - variant -> [ _baseName ]
  modelLineageTags = m: lib.optional (m._kind or null == "variant") m._baseName;

  # Capability tags derived from the model's structured
  # `capabilities` declaration (see options.nix): each declared
  # capability is published as `cap:<capability>` so tag-based
  # routing / consumers can filter on it. Kept out of the INI
  # `tags=` key (see `sectionFor`): those tags surface in
  # `GET /v1/models` of the live server and mixing derived
  # metadata in would change the served surface.
  capabilityTags = m: map (c: "cap:${c}") (m._capabilities or [ ]);

  # Lineage tags for an alias of a model: the parent's own name
  # first, then (only when the parent is a variant) the base it came
  # from. An alias of a base gets one tag; an alias of a variant gets
  # two.
  aliasLineageTags = m: [ m.name ] ++ modelLineageTags m;

  # Final `tags` list published for a model entry: lineage first, then
  # the device's llama.cpp backend ("cuda" / "rocm" / "vulkan", from
  # `devices.backendForDevice`) so tag-based routing can pin requests
  # to a specific backend without parsing the device string, then the
  # capability tags (`cap:<capability>`), then the
  # user-provided tags (already pre-merged with the parent's tags in
  # `lib/variants.nix` for variants). Deduped while preserving the
  # first occurrence. Aliases reuse this with the alias-specific
  # lineage. `device` is the resolved llama-cpp device string
  # (e.g. "CUDA0") that this entry is being served on.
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

  # Build a single `[<model.name>]` section.
  #
  # On CUDA devices, `cudaParams` (device-scoped tuning, see
  # options.nix) is translated into extra INI keys merged on top of
  # the `params` translation — overriding `[*]` globals and same-key
  # entries from `params` (later section keys win in the cascade
  # merge). On non-CUDA devices it is ignored, mirroring
  # lib/scripts.nix.
  # The `tags` key is llama-server's first-class `--tags` flag — a
  # comma-separated string that llama-server splits into the per-
  # model `tags[]` array surfaced in `GET /v1/models`. We assemble a
  # list of tags here and join with "," at emission time so a future
  # caller can add more tags without restructuring the schema. Tags
  # emitted in order, deduped:
  #   - the `_kind` computed by
  #     `lib/variants.nix:unpackContainedVariants` ("base" / "variant"),
  #     so external tools can distinguish a top-level model from a
  #     variants.<n>-generated one without re-parsing the name;
  #   - lineage tags (`modelLineageTags`): a variant additionally
  #     carries the name of its base model;
  #   - the llama.cpp backend for `device` ("cuda" / "rocm" / "vulkan"),
  #     for backend-aware tag routing; and
  #   - user-provided `tags` from the model declaration (merged with
  #     the parent's `tags` for variants — see `lib/variants.nix`).
  # Aliases don't get their own section (llama-server registers them
  # via the `alias = ` key of the parent section) — they piggyback on
  # the parent's INI tags. Their lineage tag set (which includes the
  # parent's name on top of the base) is published separately via
  # `myconfig.ai.llmops.localModels` below; the user-tag portion is identical
  # to the parent's.
  sectionFor =
    device: m:
    let
      translated = router.translateParamsToIni m.params;
      backendTag = backendForDevice device;
      tagsList = lib.unique (
        (lib.optional (m ? _kind && m._kind != null) m._kind)
        ++ (modelLineageTags m)
        ++ (lib.optional (backendTag != null) backendTag)
        ++ (m._userTags or [ ])
      );
      keys = {
        model = m.path;
      }
      // lib.optionalAttrs (m.mlock != null) { load-mode = if m.mlock then "mlock" else "auto"; }
      # See lib/scripts.nix: `ctxSize` is the PER-REQUEST context, and
      # llama-server only divides `--ctx-size` by the slot count when the
      # KV cache is not unified.
      // lib.optionalAttrs (m.ctxSize != null) {
        ctx-size = (if m.kvUnified then m.ctxSize else m.ctxSize * m.parallel);
      }
      // lib.optionalAttrs (m.cacheType != null) {
        cache-type-k = m.cacheType;
        cache-type-v = m.cacheType;
        spec-draft-type-k = m.cacheType;
        spec-draft-type-v = m.cacheType;
      }
      // lib.optionalAttrs (m.parallel > 1) { parallel = m.parallel; }
      // lib.optionalAttrs m.kvUnified { kv-unified = true; }
      // lib.optionalAttrs (m.aliases != [ ]) { alias = lib.concatStringsSep "," m.aliases; }
      // lib.optionalAttrs (tagsList != [ ]) { tags = lib.concatStringsSep "," tagsList; }
      // translated.keys
      // (
        if backendForDevice device == "cuda" then (router.translateParamsToIni m.cudaParams).keys else { }
      );
    in
    {
      name = m.name;
      inherit keys;
      unhandled =
        translated.unhandled
        ++ (
          if backendForDevice device == "cuda" then
            (router.translateParamsToIni m.cudaParams).unhandled
          else
            [ ]
        );
    };

  # Shared { globals, sections } structure for a device. Used both for
  # the home-manager wrappers' on-disk INI and for the
  # `services.llama-cpp.modelsPreset` attrset.
  iniDataForDevice = device: {
    globals = globalKeys;
    sections = map (sectionFor device) (modelsForDevice device);
  };

  iniForDevice =
    device:
    router.renderIni (
      {
        name = "llama-cpp-router-${device}.ini";
      }
      // iniDataForDevice device
    );

  scriptForDevice =
    device:
    router.mkRouterScript {
      inherit device;
      port = rcfg.basePort;
      iniFile = iniForDevice device;
      modelsMax = rcfg.modelsMax;
    };

  # Skip devices with no models on this host (after guardDevice
  # filtering). Without this we'd emit empty INI files / routers.
  effectiveDevices = builtins.filter (d: modelsForDevice d != [ ]) allDevices;

  allRouterScripts = map scriptForDevice effectiveDevices;

  hmEnabled = lib.hasAttrByPath [ "home-manager" "sharedModules" ] options;

  # --- llama-server service backend --------------------------------------
  #
  # When `serviceVariant == "llama-server"`, configure the upstream
  # nixpkgs `services.llama-cpp` module with the INI preset generated
  # for `serviceDevice`. We also publish `myconfig.ai.llmops.localModels` so
  # discovery-style consumers see the served models.

  isLlamaServerService = cfg.serviceVariant == "llama-server";
  serviceDevice = cfg.serviceDevice;

  serviceModels = if isLlamaServerService then modelsForDevice serviceDevice else [ ];
  serviceModelNames = map (m: m.name) serviceModels;
  serviceModelAliases = lib.unique (lib.concatMap (m: m.aliases) serviceModels);

  # `models` for myconfig.ai.llmops.localModels: one tagged entry per model,
  # plus one tagged entry per alias (so consumers see every
  # API-reachable name as a top-level model). The service serves
  # exactly one model at a time, but every section in the INI is
  # selectable via the OpenAI `model` field, so we publish them all.
  #
  # `_kind` was attached to each unpacked model by
  # `lib/variants.nix:unpackContainedVariants` ("base" or "variant").
  # Aliases are emitted here as additional `{ name; kind = "alias"; tags; }`
  # entries — they have no llama-cpp section of their own, they just
  # piggyback on a base/variant via llama-server's `alias = ` INI key.
  # Lineage `tags`:
  #   - base    -> []
  #   - variant -> [ <baseName> ]
  #   - alias of base    -> [ <base.name> ]
  #   - alias of variant -> [ <variant.name>, <base.name> ]

  # Effective context window for a model entry.
  # The context a single request can actually use, i.e. llama.cpp's
  # `n_ctx_seq` — which is exactly `ctxSize` under both slot layouts (see
  # the `ctxSize` option). null when the model uses its own default.
  effectiveContextWindow = m: m.ctxSize;

  serviceLocalModelsEntries =
    (map (m: {
      name = m.name;
      kind = m._kind;
      contextWindow = effectiveContextWindow m;
      tags = modelTags serviceDevice m;
      reasoning = m.reasoning or null;
    }) serviceModels)
    ++ (lib.concatMap (
      m:
      map (a: {
        name = a;
        kind = "alias";
        contextWindow = effectiveContextWindow m;
        tags = aliasTags serviceDevice m;
        reasoning = m.reasoning or null;
      }) m.aliases
    ) serviceModels);

  serviceModelsPresetFile = if isLlamaServerService then iniForDevice serviceDevice else null;
in
{
  config = lib.mkMerge [
    # --- assertions: serviceVariant <-> serviceDevice consistency --------
    {
      assertions = [
        {
          assertion = !isLlamaServerService || serviceDevice != null;
          message = "myconfig.ai.llmops.llama-cpp.serviceVariant = \"llama-server\" requires myconfig.ai.llmops.llama-cpp.serviceDevice to be set (e.g. \"CUDA0\").";
        }
        {
          assertion =
            !isLlamaServerService
            || serviceDevice == null
            || (serviceModels != [ ] && guardDevice serviceDevice);
          message = "myconfig.ai.llmops.llama-cpp.serviceDevice = \"${toString serviceDevice}\" has no models on this host (no model declares it in devices/unlistedDevices, or the host lacks the required GPU variant).";
        }
        {
          assertion = cfg.serviceVariant != "llama-swap" || cfg.serviceDevice == null;
          message = "myconfig.ai.llmops.llama-cpp.serviceDevice must be null when serviceVariant = \"llama-swap\" (llama-swap is multi-device by design).";
        }
      ];
    }

    # --- home-manager wrappers (router.enable, independent of service) ---
    (lib.mkIf rcfg.enable (
      lib.optionalAttrs hmEnabled {
        home-manager.sharedModules = [
          {
            home.packages = allRouterScripts;
          }
        ];
      }
    ))

    # --- llama-server system service backend -----------------------------
    (lib.mkIf isLlamaServerService {
      services.llama-cpp = {
        enable = true;
        # `services.llama-cpp.package` is set by services.llama-cpp.nix
        # via `lib.mkDefault` to the `serviceDevice` build from
        # lib/devices.nix; the `--device` CLI flag (set below in
        # `settings.device`) selects the device within that backend.
        # Hosts that need a different package can set
        # `services.llama-cpp.package` explicitly with the usual mkForce
        # / mkOverride mechanism.
        openFirewall = cfg.serviceOpenFirewall;
        settings = {
          host = cfg.serviceListenAddress;
          port = cfg.servicePort;
          models-preset = serviceModelsPresetFile;
          models-max = rcfg.modelsMax;
          # Pass the device via the --device CLI flag instead of the
          # LLAMA_ARG_DEVICE env var. The env-var path fails to detect
          # ROCm devices in llama.cpp 0.4.1 ("no ROCm-capable device is
          # detected") while the CLI flag works reliably.
          device = serviceDevice;
        };
      };

      # The device is now passed via the `--device` CLI flag (see
      # `settings.device` above) instead of the `LLAMA_ARG_DEVICE` env
      # var. The env-var path fails to detect ROCm devices in llama.cpp
      # 0.4.1 ("no ROCm-capable device is detected") while the CLI flag
      # works reliably.
      #
      # `CUDA_VISIBLE_DEVICES=` (empty) is required for Vulkan/ROCm so
      # CUDA libs don't fight the active backend. `devices.envForDevice`
      # returns "KEY=VALUE" (and "UNSET:KEY") strings; convert them to
      # the systemd `environment` attrset shape. `UNSET:` entries are
      # skipped here (systemd `environment` has no unset; an unset
      # is achieved by simply not setting the var, which is the default).
      #
      # HOME / XDG_CACHE_HOME: the upstream services.llama-cpp unit runs
      # as a DynamicUser with no $HOME, so the multi-backend build's
      # Vulkan backend resolves its shader cache to `//.cache` and logs
      #   "Failed to create //.cache for shader cache (Read-only file
      #    system)---disabling."
      # on every start. Point HOME at the existing CacheDirectory
      # (/var/cache/llama-cpp) so the pipeline cache lands in a writable,
      # persisted location and warmup is faster on subsequent starts.
      # The upstream `services.llama-cpp` unit hardens the service
      # the same way `services.ollama` does — but with two GPU-relevant
      # omissions that break CUDA `cuInit` on this host:
      #
      #  1. No `SupplementaryGroups` / `DeviceAllow`: a DynamicUser has
      #     no `video`/`render` membership, so it cannot open
      #     `/dev/nvidia*` (root:video 0660) or `/dev/dri/renderD*`
      #     (root:render 0660). CUDA then sees zero devices and
      #     llama-server rejects the device with
      #       error while handling environment variable "LLAMA_ARG_DEVICE":
      #       invalid device: CUDA0
      #     (now fixed by using `--device` CLI flag + the provisions below)
      #  2. `SystemCallFilter = ["@system-service" "~@privileged"]`
      #     omits the `@resources` group that ollama includes. That
      #     group covers the NUMA memory-policy syscalls (`mbind`,
      #     `set_mempolicy`, `get_mempolicy`, `migrate_pages`,
      #     `move_pages`) plus scheduling ones (`sched_setaffinity`,
      #     `setpriority`) that the NVIDIA UVM driver uses for GPU
      #     memory placement. On a Strix Halo (CPU+iGPU unified memory)
      #     + eGPU topology the driver calls these during `cuInit`;
      #     without `@resources` they return EPERM and `cuInit` aborts
      #     with CUDA_ERROR_UNKNOWN, logged as
      #       ggml_cuda_init: failed to initialize CUDA: unknown error
      #
      # Mirror `services.ollama`'s proven GPU-access provisions
      # (SupplementaryGroups + DeviceAllow/DevicePolicy, `@resources`
      # in the syscall filter, `ProcSubset=all` for /proc/meminfo GPU
      # memory detection — the container sibling bind-mounts it for the
      # same reason). Only the system service needs this; the
      # home-manager wrappers run as the regular user (already in
      # `render`/`video`, no seccomp filter).
      systemd.services.llama-cpp.serviceConfig = {
        SupplementaryGroups = [
          "video"
          "render"
        ];
        DevicePolicy = "closed";
        DeviceAllow = [
          # CUDA
          "char-nvidiactl"
          "char-nvidia-caps"
          "char-nvidia-frontend"
          "char-nvidia-uvm"
          # ROCm / Vulkan
          "char-drm"
          "char-fb"
          "char-kfd"
        ];
        # Add `@resources` (NUMA memory-policy + scheduling syscalls
        # the NVIDIA UVM driver needs for cuInit) and widen ProcSubset
        # to `all` so /proc/meminfo is visible for GPU memory detection.
        # `lib.mkForce` overrides the upstream module's plain values.
        SystemCallFilter = lib.mkForce [
          "@system-service @resources"
          "~@privileged"
        ];
        ProcSubset = lib.mkForce "all";
        # llama-server `--load-mode mlock` will try to lock ~2 GB of RAM. The
        # default RLIMIT_MEMLOCK (64 KB) is far too small; set to unlimited so
        # the service can mlock() the full working set without EAGAIN.
        LimitMEMLOCK = -1;
      };

      systemd.services.llama-cpp.environment = {
        HOME = "/var/cache/llama-cpp";
        XDG_CACHE_HOME = "/var/cache/llama-cpp";
      }
      // lib.listToAttrs (
        map (
          kv:
          let
            parts = lib.splitString "=" kv;
            k = builtins.head parts;
            v = lib.concatStringsSep "=" (builtins.tail parts);
          in
          {
            name = k;
            value = v;
          }
        ) (builtins.filter (e: !lib.hasPrefix "UNSET:" e) (devices.envForDevice serviceDevice))
      );

      myconfig.ai.llmops.localModels = [
        {
          name =
            if cfg.serviceProviderName != null then
              cfg.serviceProviderName
            else
              "llama-server-${toString cfg.servicePort}";
          host = "localhost";
          port = cfg.servicePort;
          models = serviceLocalModelsEntries;
        }
      ];
    })
  ];
}
