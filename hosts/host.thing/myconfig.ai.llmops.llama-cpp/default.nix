{
  config,
  pkgs,
  lib,
  myconfig,
  inputs,
  ...
}:
let
  modelsPullDir = "/home/mhuber/models";
  agentsA1 = import ./Agents-A1.nix { inherit modelsPullDir; };
  gemma4 = import ./gemma4.nix { inherit modelsPullDir; };
  # minimaxM2_7 = import ./MiniMax-M2.7-GGUF.nix { inherit modelsPullDir; };
  # nemotron3Super = import ./Nemotron-3-Super.nix { inherit modelsPullDir; };
  kolibri1_1 = import ./Kolibri-1.1.nix {
    inherit modelsPullDir;
    inherit (pkgs) llama-cpp-kolibri;
  };
  museGlimmer = import ./Muse-Glimmer-1.5-30B.nix {
    inherit lib modelsPullDir;
    # In the glimmer specialisation the service binary IS the fork
    # (services.llama-cpp.package), so the rtx entries pass null and join
    # the router INI (a non-null serverPackage excludes them from it) —
    # the vision models then ride the service into localModels/LiteLLM.
    # Everywhere else (parent, ninfer) they keep the fork ad hoc via
    # serverPackage; the CUDA flavor is required because the entries run
    # with `--device CUDA0`.
    glimmerFork =
      if config.services.llama-cpp.package == pkgs.llama-cpp-glimmer-cuda then
        null
      else
        pkgs.llama-cpp-glimmer-cuda;
    glimmerForkVulkan = pkgs.llama-cpp-glimmer-vulkan;
  };
  # mimoV2_6_flash = import ./MiMo-V2.6-Flash.nix { inherit modelsPullDir; };
  # qwen3_6_35B-A3B = import ./Qwen3.6-35B-A3B.nix { inherit modelsPullDir; }; # replaced by Qwen4
  qwen4_35B-A3B = import ./Qwen4-35B-A3B.nix { inherit modelsPullDir; };
  # qwen3_6_35B-A3B-multiGpu = qwen3_6_35B-A3B.multiGpuModels;
  qwen4_35B-A3B-multiGpu = qwen4_35B-A3B.multiGpuModels;
  qwen3_8_27B-multiGpu = qwen3_8_27B.multiGpuModels;
  # hy3-multiGpu = hy3.multiGpuModels;
  # ornith = import ./Ornith-1.0-35B.nix { inherit modelsPullDir; };
  qwen3_235B = import ./Qwen3-235B-A22B.nix { inherit modelsPullDir; };
  qwen3_8_27B = import ./Qwen3.8-27B.nix {
    inherit modelsPullDir;
    sharpTemplate = ../../../modules/myconfig.ai.llmops/myconfig.ai.llmops.llama-cpp/templates/sharp.jinja;
  };
  # hy3 = import ./Hy3-Q2_K_L.nix { inherit modelsPullDir; };
  # nanbeige4_3_33B = import ./Nanbeige4.3-33B-GGUF.nix { inherit modelsPullDir; };
  # The `-MTP` entries need a llama.cpp build with the qwen4exp MTP
  # graph — mainline ships it since the merge of #29761 (llama.cpp
  # v0.6.0), which the pinned nixpkgs already builds, so the stock
  # build is used everywhere.
  # qwen38_flash_next = import ./Qwen3.8-Flash-Next.nix {
  # inherit modelsPullDir;
  # };
  nex_n25_mini = import ./Nex-N2.5-mini.nix { inherit modelsPullDir; };
  # Inkling-2-Mini (ggml-org GGUF, inkling2_loop layout): needs a
  # llama.cpp carrying the #32694/#32704 merges, which the pinned
  # nixpkgs provides. No serverPackage — the entries are
  # ordinary models on every backend, rtx INI router included.
  inkling = import ./Inkling-2-Mini.nix { inherit lib modelsPullDir; };
  # Pure meta_variants -> variants expansion helper (same import as
  # the llama-cpp module's lib/variants.nix): the alias gathering in
  # `fromRtxModels` below reads `m.variants` DIRECTLY (before any
  # `unpackModels` pass), so a model declaring `meta_variants` would
  # contribute its variant aliases only if expanded first.
  variantsLib =
    import ../../../modules/myconfig.ai.llmops/myconfig.ai.llmops.llama-cpp/lib/variants.nix
      { inherit lib; };
  expandModelVariants = m: variantsLib.withExpandedMetaVariants m;
  # Helper to set the llama-swap group on a list of models.
  withGroup = group: map (m: m // { inherit group; });

  sidekickModel = {
    name = "Qwen3.5-9B-Q5_K_M";
    capabilities = [ "thinking" ];
    path = "/models/unsloth-Qwen3.5-9B-GGUF/Qwen3.5-9B-Q5_K_M.gguf";
    pull-models = {
      target_directory = modelsPullDir;
      hf_spec = [ "unsloth/Qwen3.5-9B-GGUF/Qwen3.5-9B-Q5_K_M.gguf" ];
    };
    ctxSize = 262144;
    ttl = 300;
  };

  rtxModels = [
    sidekickModel
  ]
  ++ museGlimmer.rtxModels
  # ++ withGroup "MoE" qwen3_6_35B-A3B.rtxModels
  ++ withGroup "MoE" qwen4_35B-A3B.rtxModels
  ++ gemma4.rtxModels
  ++ agentsA1.rtxModels
  ++ withGroup "MoE" nex_n25_mini.rtxModels
  # ++ withGroup "dense" (qwen3_8_27B.rtxModels ++ nanbeige4_3_33B.rtxModels)
  ++ inkling.rtxModels;

  amdModels = map (model: model // { params = (model.params or [ ]) ++ [ "--no-mmap" ]; }) (
    [ ]
    # ++ withGroup "MoE" qwen3_6_35B-A3B.amdModels
    ++ withGroup "MoE" qwen4_35B-A3B.amdModels
    # ++ withGroup "MoE" ornith.amdModels
    ++ gemma4.amdModels
    # ++ nemotron3Super.amdModels
    ++ agentsA1.amdModels
    ++ qwen3_235B.amdModels
    ++ qwen3_8_27B.amdModels
    ++ kolibri1_1.amdModels
    # ++ qwen38_flash_next.amdModels
    ++ nex_n25_mini.amdModels
    # ++ hy3.amdModels
    # ++ nanbeige4_3_33B.amdModels
    ++ inkling.amdModels
    ++ museGlimmer.amdModels
  );
  # Names of all models that get a host-side Vulkan1 wrapper through
  # `scriptOnlyModels` in `rtx-llama-cpp-config` below (every
  # `amdModels` entry, served with the AMD `--no-mmap` tuning). These
  # must NOT also be given `Vulkan1` via `unlistedDevices` on the RTX
  # models: all-scripts.nix emits one `llama-server_<Device>_<Name>`
  # wrapper per (model, device) from BOTH `models` and
  # `scriptOnlyModels`, and the amd entry differs (`--no-mmap`), so
  # home-manager's buildEnv fails with "two given paths contain a
  # conflicting subpath".
  scriptOnlyVulkan1Names = map (m: m.name) amdModels;

  fromRtxModels =
    let
      # Gather all names and aliases from AMD models, including aliases
      # declared inside variants (which are invisible at the top level
      # but end up as aliases once variants are unpacked) and inside
      # `meta_variants` cells (expanded via `withExpandedMetaVariants`
      # so the same cells' aliases are visible here too).
      allAliasesAndNamesFromAmdModels = lib.concatMap (
        m:
        let
          m' = expandModelVariants m;
        in
        [ m'.name ]
        ++ (m'.aliases or [ ])
        ++ lib.concatMap (v: v.aliases or [ ]) (lib.attrValues (m'.variants or { }))
      ) amdModels;
    in
    map
      (
        {
          name,
          path,
          aliases ? [ ],
          params ? [ ],
          group ? "default",
          # KV-cache shape. This block MUST be carried over: the
          # rebuild below is an explicit allowlist, so anything not
          # named here is silently dropped. `ctxSize` used to be, which
          # meant every RTX model re-served on gfx1151 started without
          # `--ctx-size` (llama-server then falls back to the GGUF's
          # n_ctx_train) AND published `contextWindow = null` into
          # `myconfig.ai.llmops.localModels`. That null propagates to LiteLLM
          # (no `max_input_tokens` / `max_tokens` on the model entry)
          # and from there to the agents, which then have to guess the
          # context window — see
          # modules/myconfig.ai.llmops/docs/debug-litellm-max-output-tokens.md.
          #
          # These values were sized for the RTX 5090's 32 GB; gfx1151
          # has more memory available, so re-using them is safe.
          ctxSize ? null,
          cacheType ? null,
          parallel ? 1,
          kvUnified ? false,
          # Capability metadata must ride along: dropping it here would
          # silently de-classify every RTX model re-served on gfx1151
          # (their litellm entries would lose the cap:* tags). Same for
          # the user `tags`.
          capabilities ? [ ],
          tags ? [ ],
          # Likewise the reasoning-effort metadata (LiteLLM
          # `model_info.reasoning`).
          reasoning ? null,
          ...
        }:
        {
          inherit
            name
            path
            params
            group
            ctxSize
            cacheType
            parallel
            kvUnified
            capabilities
            tags
            reasoning
            ;
          aliases = lib.filter (a: !lib.elem a allAliasesAndNamesFromAmdModels) aliases;
          # variants are dropped for now
        }
      )
      (
        lib.filter (
          m:
          !lib.elem m.name allAliasesAndNamesFromAmdModels
          # NVFP4 quantisation is NVIDIA-only – cannot load on AMD/GFX
          && !(lib.hasInfix "NVFP4" m.name)
        ) rtxModels
      );

  gfx-llama-cpp-config = {
    serviceVariant = "llama-swap";
    # serviceDevice = "Vulkan0"; # only for serviceVariant llama-server
    servicePort = 33657;
    serviceListenAddress = "0.0.0.0";
    serviceOpenFirewall = true;
    serviceProviderName = "gfx1151";
    groups = {
      "Qwen3.8-27B" = {
        swap = true;
        exclusive = false;
      };
      "Muse-Glimmer" = {
        swap = true;
        exclusive = false;
      };
      # "Qwen3.6-35B-A3B" = {
      #   swap = true;
      #   exclusive = false;
      # };
      default = {
        swap = true;
        exclusive = true;
      };
    };
    models =
      map
        (
          model:
          model
          // {
            devices = [
              "Vulkan0"
              "ROCm0"
            ];
          }
        )
        (
          # Kolibri-1.1 carries its own single-backend devices (ROCm0 only:
          # the fork pin has no Vulkan round-nvfp4 kernel, so a forced
          # Vulkan0 entry would generate a broken wrapper), like the
          # candidates below.
          builtins.filter (m: m.name != "Kolibri-1.1-Q8_0") (amdModels ++ fromRtxModels)
        )
      # Candidate profiles carry their own single-backend `devices` and
      # per-model options (serverPackage/extraEnv/noMmap); they must NOT be
      # forced to ["Vulkan0" "ROCm0"], so they are appended AFTER the map.
      ++ kolibri1_1.amdModels
      ++ museGlimmer.candidateModels
      ++ qwen3_8_27B.candidateModels;
  };
  rtx-llama-cpp-config = {
    # Single CUDA0-bound llama-server instance on port 33656 (the new
    # INI-preset-driven router backend). The home-manager
    # llama-server_<Device> wrappers (router.enable = true) still get
    # generated for all three devices so ad-hoc Vulkan0/Vulkan1 access
    # remains available — they just aren't tied to a system service.
    serviceVariant = "llama-server";
    serviceDevice = "CUDA0";
    servicePort = 33656;
    serviceListenAddress = "0.0.0.0";
    serviceOpenFirewall = true;
    serviceProviderName = "rtx5090";
    router.enable = true;
    models =
      map
        (
          model:
          model
          // {
            devices = [
              "Vulkan0"
              "CUDA0"
            ];
            unlistedDevices =
              # Models already served on Vulkan1 via `scriptOnlyModels`
              # (with the AMD `--no-mmap` tuning) only keep ad-hoc ROCm0
              # here — a second Vulkan1 entry would generate a colliding
              # wrapper (see `scriptOnlyVulkan1Names` above).
              if builtins.elem model.name scriptOnlyVulkan1Names then
                [ "ROCm0" ]
              else
                [
                  "Vulkan1"
                  "ROCm0"
                ];
          }
        )
        # The Muse-Glimmer rtx entries carry their own single-backend
        # devices (CUDA0; the amd twins in scriptOnlyModels already own
        # the Vulkan side), like the multi-GPU and candidate models
        # below — they must not be force-mapped onto Vulkan0: outside
        # the glimmer specialisation their ad-hoc wrapper would
        # otherwise resolve to a backendless fork build (the fork pin
        # has no Vulkan flavor at pkgs.llama-cpp-glimmer).
        (builtins.filter (m: !lib.hasPrefix "Muse-Glimmer-1.5-30B" m.name) rtxModels)
      # Models that carry their own `devices` (multi-GPU, single-backend
      # fork pins) are appended AFTER the map so it does not override them.
      ++ museGlimmer.rtxModels;
    scriptOnlyModels =
      map
        (
          model:
          model
          // {
            devices = [
              "Vulkan1"
            ];
          }
        )
        # Kolibri-1.1 must NOT get a Vulkan1 wrapper (its fork pin has
        # no Vulkan round-nvfp4 kernel); appended after the map so it
        # keeps its own devices (ROCm0), like the multi-GPU models.
        (builtins.filter (m: m.name != "Kolibri-1.1-Q8_0") amdModels)
      # Multi-GPU models already carry their own `devices` list (e.g.
      # "Vulkan0,Vulkan1") and must not have it overridden.
      ++ kolibri1_1.amdModels
      ++ qwen3_8_27B-multiGpu
      ++ qwen4_35B-A3B-multiGpu
      # ++ hy3-multiGpu
      # ++ qwen3_6_35B-A3B-multiGpu
      ++ qwen3_8_27B.candidateModels;
  };
in
{
  config = {
    # The amdModels above are served by the `llama-cpp-33657` container,
    # not by the host's own llama-cpp. Their `pull-models` specs would
    # therefore not be picked up by the auto-collector that reads
    # `config.myconfig.ai.llmops.llama-cpp.models` at the host level. Surface
    # them here explicitly so `pull-models` on the host still downloads
    # them into ${modelsPullDir} (the container reads `/models/` via a
    # separate bind mount, which is out of scope for this helper).
    # Each model entry above keeps its own full, self-contained
    # `pull-models.hf_spec` (e.g. the Q8_0 base GGUF is declared by both
    # `Qwen3.8-27B-Q8_0` and `Qwen3.8-27B-MTP-Q8_0`); the merged list is
    # de-duplicated here so `pull-models` does not run the same
    # `hf download` twice.
    #
    # The rtx twins of the shared amd models are NOT listed here: the
    # amd entry already pulls their exact files (same path, same
    # spec), so listing both would only produce duplicates after this
    # `lib.unique` — harmless but noisy. Multi-GPU and candidate
    # models carry their own self-contained specs and are listed.
    #
    # NOTE: the host-level auto-collector (the pull_models bridge
    # module) also collects from the HOST-level
    # `myconfig.ai.llmops.llama-cpp.models` — which, via
    # `fromRtxModels`, includes the rtx twins of the shared amd
    # models — and NixOS concatenates the two declarations BEFORE any
    # dedup runs. This block therefore subtracts the bridge's spec set
    # so specs pulled by both sides are listed once.
    myconfig.ai.llmops.pull_models.models.${modelsPullDir} =
      let
        bridgeSpecs = lib.unique (
          lib.concatMap (m: m.pull-models.hf_spec) (
            builtins.filter (m: (m.pull-models or null) != null) config.myconfig.ai.llmops.llama-cpp.models
          )
        );
      in
      lib.unique (
        builtins.filter (s: !lib.elem s bridgeSpecs) (
          lib.concatMap (m: m.pull-models.hf_spec) (
            builtins.filter (m: (m.pull-models or null) != null) (
              amdModels
              ++ qwen3_8_27B-multiGpu
              ++ qwen4_35B-A3B-multiGpu
              # ++ qwen3_6_35B-A3B-multiGpu
              # ++ hy3-multiGpu
              ++ qwen3_8_27B.candidateModels
              ++ qwen4_35B-A3B.amdModels
              # ++ nex_n25_mini.amdModels
              # ++ nanbeige4_3_33B.amdModels
              # Inkling is served via serverPackage everywhere (no
              # device-default twin), so nothing auto-collects its specs;
              # list them explicitly.
              ++ inkling.amdModels
            )
          )
        )
      );

    myconfig.ai.llmops.llama-cpp = rtx-llama-cpp-config;

    ############
    # Vulkan-only sibling instance running the llama-server router
    # backend (single llama-server bound to Vulkan0 with an INI preset
    # listing every model). Lives in a container so the host can keep
    # its CUDA-using stack on a different port without GPU library
    # conflicts.
    containers.llama-cpp-33657 = {
      autoStart = true;
      privateNetwork = false;
      # hostAddress = "10.233.10.1";
      # localAddress = "10.233.10.2";
      # The container is a separate NixOS eval, so the host-level
      # `_module.args.inputs` (flake.lib.nix mkConfiguration) does not
      # reach its modules. The llama-cpp overlay pins llama-cpp from
      # `inputs.nixos-unstable`, so it needs `inputs` here.
      specialArgs.inputs = inputs;

      # Important: cgroup device permissions
      allowedDevices = [
        {
          node = "/dev/dri/renderD128";
          modifier = "rw";
        }
        {
          node = "/dev/dri/card0";
          modifier = "rw";
        }
        # ROCm runtime needs the KFD node; without it llama-server
        # fails with "no ROCm-capable device is detected".
        {
          node = "/dev/kfd";
          modifier = "rw";
        }
      ];

      # Important: actual device + driver userspace visibility
      bindMounts = {
        "/dev/dri" = {
          hostPath = "/dev/dri";
          isReadOnly = false;
        };
        "/dev/kfd" = {
          hostPath = "/dev/kfd";
          isReadOnly = false;
        };
        "/run/opengl-driver" = {
          hostPath = "/run/opengl-driver";
          isReadOnly = true;
        };
        "/models/" = {
          hostPath = "/models/";
          isReadOnly = true;
        };
        "/proc/meminfo" = {
          hostPath = "/proc/meminfo";
          isReadOnly = true;
        };
      };

      config =
        { pkgs, ... }:
        {
          imports = [
            # The container is a separate nixpkgs eval that host-level
            # overlays (hosts/host.thing/default.nix) do not reach;
            # stock llama-cpp in this eval is v1.1.1.
            ../../../modules/myconfig.ai.llmops/myconfig.ai.llmops.llama-cpp
            ../../../modules/myconfig.ai.llmops/myconfig.ai.llmops.localModels.nix
          ];
          nixpkgs.config = {
            allowUnfree = true;
            allowUnfreePredicate = (_: true);
          };
          environment.systemPackages = with pkgs; [
            nvtopPackages.amd
            rocmPackages.rocm-smi
          ];
          hardware.graphics.enable = true;
          myconfig.ai.llmops.llama-cpp = gfx-llama-cpp-config;
          # The container does not inherit the host's session
          # environment (hardware.Radeon8060S.nix); ROCm needs the
          # gfx-version override for gfx1151 (Strix Halo) or it finds
          # no usable device.
          systemd.services.llama-swap.environment.HSA_OVERRIDE_GFX_VERSION = "11.5.1";
        };
    };
    myconfig.ai.llmops.localModels =
      config.containers.llama-cpp-33657.config.myconfig.ai.llmops.localModels;
    ############
  };
}
