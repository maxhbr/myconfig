# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# NVIDIA Hyperflare container launcher factory (Podman, NVIDIA CDI).
#
# Generates:
#   * a `hyperflare` CLI (build-images / download / export / serve / run /
#     status / list-profiles / show-profile / dry-run + inspection flags),
#   * one profile launcher per profile (`hyperflare-<model>-<profile>`) that
#     pre-selects HYPERFLARE_PROFILE and forwards to the CLI,
#   * a `hyperflare-build-images` convenience wrapper.
#
# The Hyperflare preparation (Ignition) image and the Rust Helios serving
# image are built locally from ./Containerfile (multi-stage: export,
# runtime) with Podman. Exported runtime cores and caches live outside the
# container layers in persistent host directories.

{ pkgs }:

let
  boolFlag = b: if b then "1" else "0";

  # Camel-case profile keys (matching the factory arguments) and the
  # environment variable each maps to in the generated CLI.
  profileEnvNames = {
    modelHostPath = "MODEL_HOST_PATH";
    modelHfRepo = "MODEL_HF_REPO";
    modelRevision = "HYPERFLARE_MODEL_REVISION";
    assistantHostPath = "ASSISTANT_HOST_PATH";
    assistantHfRepo = "ASSISTANT_HF_REPO";
    assistantRevision = "HYPERFLARE_ASSISTANT_REVISION";
    servedModelName = "HYPERFLARE_SERVED_MODEL_NAME";
    containerName = "CONTAINER_NAME";
    port = "HOST_PORT";
    hostBindAddress = "HOST_BIND_ADDRESS";
    gpu = "HYPERFLARE_GPU";
    gpuArchitecture = "HYPERFLARE_GPU_ARCH";
    contextLength = "HYPERFLARE_CONTEXT";
    kvCacheLimit = "HYPERFLARE_KV_CACHE_LIMIT";
    maxConcurrency = "HYPERFLARE_MAX_CONCURRENCY";
    kvCacheDtype = "HYPERFLARE_KV_CACHE_DTYPE";
    drafterMode = "HYPERFLARE_DRAFTER";
    draftTokens = "HYPERFLARE_DRAFT_TOKENS";
    speculativeGraphBudget = "HYPERFLARE_GRAPH_BUDGET";
    adaptiveVerification = "HYPERFLARE_ADAPTIVE_VERIFICATION";
    exportMode = "HYPERFLARE_EXPORT_MODE";
    quantization = "HYPERFLARE_QUANTIZATION";
    recipeRepo = "HYPERFLARE_RECIPE_REPO";
    recipeBranch = "HYPERFLARE_RECIPE_BRANCH";
    recipeRevision = "HYPERFLARE_RECIPE_REVISION";
    runtimeRepo = "HYPERFLARE_RUNTIME_REPO";
    runtimeRevision = "HYPERFLARE_RUNTIME_REVISION";
    cudaDevelImage = "HYPERFLARE_CUDA_DEVEL_IMAGE";
    cudaRuntimeImage = "HYPERFLARE_CUDA_RUNTIME_IMAGE";
    torchCudaArchList = "HYPERFLARE_TORCH_CUDA_ARCH_LIST";
    exportExtraArgs = "HYPERFLARE_EXPORT_EXTRA_ARGS_JSON";
    runtimeExtraArgs = "HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON";
    shmSize = "HYPERFLARE_SHM_SIZE";
  };

  profileMetaKeys = [
    "description"
    "purpose"
    "parent"
    "group"
    "groupLabel"
    "experimental"
    "blockedReason"
    "unverifiedDrafter"
    "unverifiedReason"
    "drafterPrecision"
  ];

  normalizeValue =
    v:
    if builtins.isBool v then
      boolFlag v
    else if builtins.isInt v then
      toString v
    else if builtins.isFloat v then
      let
        str = toString v;
        stripped = builtins.match "(.*\\.[0-9]*[1-9])0*" str;
      in
      if stripped != null then
        builtins.head stripped
      else if builtins.match ".*\\.0+" str != null then
        builtins.head (builtins.match "(.*)\\.[0]+" str)
      else
        str
    else if builtins.isString v then
      v
    else if builtins.isList v then
      builtins.toJSON v
    else
      throw "unsupported Hyperflare profile value type: ${builtins.typeOf v}";

  # `mkHyperflareDockerized` — build the Hyperflare CLI and profile
  # launchers. All attributes are model/backend defaults; `profiles` are
  # declarative overrides resolved in Nix with parent inheritance.
  mkHyperflareDockerized =
    {
      modelHostPath,
      modelHfRepo,
      modelRevision ? "main",
      assistantHostPath ? "",
      assistantHfRepo ? "",
      assistantRevision ? "main",
      servedModelName,
      containerName,
      port,
      hostBindAddress ? "127.0.0.1",
      gpu ? 0,
      gpuArchitecture ? "sm120",
      contextLength ? 131072,
      # Shared KV cache capacity passed to `flare run --kv-cache-limit`
      # (tokens). Empty = derive from contextLength; "0" omits the flag.
      kvCacheLimit ? "",
      maxConcurrency ? 8,
      kvCacheDtype ? "fp8",
      drafterMode ? "none", # none | nvfp4 | online_mxfp8
      draftTokens ? 0,
      speculativeGraphBudget ? 0,
      adaptiveVerification ? false,
      exportMode ? "no-mtp", # no-mtp | mtp
      quantization ? "",
      recipeRepo ? "https://github.com/aktor-lab/hyperflare-recipes.git",
      recipeBranch ? "feat/muse-glimmer-1p5-exl3-unified",
      recipeRevision ? "e9ca40c4",
      runtimeRepo ? "https://github.com/NVIDIA/hyperflare-inference.git",
      runtimeRevision ? "fa06ae29d",
      cudaDevelImage ? "nvidia/cuda:13.2.0-devel-ubuntu24.04",
      cudaRuntimeImage ? "nvidia/cuda:13.2.0-runtime-ubuntu24.04",
      torchCudaArchList ? "12.0",
      exportExtraArgs ? [ ],
      runtimeExtraArgs ? [ ],
      shmSize ? "16g",
      profiles ? { },
      defaultProfile ? null,
      extraConfig ? { },
    }:
    let
      # Podman build context as a self-contained store path. The wrapper
      # embeds CONTEXT_DIR, so the context must be a real runtime
      # dependency: builtins.toString on a plain path (./.) yields a
      # context-free string and the flake-source store copy is not kept
      # on this host when the wrapper builds on a remote builder. The
      # Containerfile only consumes Containerfile + export.py from the
      # context; contents (and thus defsHash/image tag) stay identical.
      # The io_uring seccomp profile rides along so the launcher can pass
      # it to podman (see hyperflare.sh).
      containerContext = pkgs.runCommand "hyperflare-container-context" { } ''
        mkdir -p $out
        cp ${./Containerfile} $out/Containerfile
        cp ${./export.py} $out/export.py
        cp ${./seccomp-io-uring.json} $out/seccomp-io-uring.json
      '';
      containerDir = containerContext;
      defsHash = builtins.substring 0 8 (
        builtins.hashString "sha256" (
          builtins.concatStringsSep "\n" [
            (builtins.readFile ./Containerfile)
            (builtins.readFile ./export.py)
            (builtins.readFile ./hyperflare.sh)
          ]
        )
      );
      scriptTemplate = builtins.readFile ./hyperflare.sh;

      checkProfile =
        name: p:
        let
          unknown = builtins.filter (
            k: !(builtins.elem k profileMetaKeys) && !(builtins.hasAttr k profileEnvNames)
          ) (builtins.attrNames p);
        in
        if unknown != [ ] then
          throw "Hyperflare profile '${name}' has unknown keys: ${builtins.concatStringsSep ", " unknown}"
        else
          true;

      # Guard metadata (experimental, blockedReason, unverifiedDrafter,
      # unverifiedReason, drafterPrecision) inherits from the parent unless
      # overridden: a child that inherits a gated mode must stay gated.
      guardMetaKeys = [
        "experimental"
        "blockedReason"
        "unverifiedDrafter"
        "unverifiedReason"
        "drafterPrecision"
      ];

      resolveProfile =
        name:
        let
          p = profiles.${name} or (throw "unknown Hyperflare profile '${name}'");
          parent = p.parent or null;
          base = if parent == null then { } else resolveProfile parent;
          own = builtins.removeAttrs p profileMetaKeys;
        in
        builtins.seq (checkProfile name p) (base // own);

      resolveProfileMeta =
        name:
        let
          p = profiles.${name} or (throw "unknown Hyperflare profile '${name}'");
          parent = p.parent or null;
          base = if parent == null then { } else resolveProfileMeta parent;
          inherited = builtins.intersectAttrs (builtins.listToAttrs (
            map (k: {
              name = k;
              value = true;
            }) guardMetaKeys
          )) base;
          own = builtins.intersectAttrs (builtins.listToAttrs (
            map (k: {
              name = k;
              value = true;
            }) guardMetaKeys
          )) p;
        in
        inherited // own;

      effectiveRaw =
        name:
        let
          baseDefaults = {
            inherit
              modelHostPath
              modelHfRepo
              modelRevision
              assistantHostPath
              assistantHfRepo
              assistantRevision
              servedModelName
              hostBindAddress
              gpu
              gpuArchitecture
              contextLength
              kvCacheLimit
              maxConcurrency
              kvCacheDtype
              drafterMode
              draftTokens
              speculativeGraphBudget
              adaptiveVerification
              exportMode
              quantization
              recipeRepo
              recipeBranch
              recipeRevision
              runtimeRepo
              runtimeRevision
              cudaDevelImage
              cudaRuntimeImage
              torchCudaArchList
              exportExtraArgs
              runtimeExtraArgs
              shmSize
              ;
            port = toString port;
            containerName = "${containerName}-${name}";
          };
        in
        baseDefaults // resolveProfile name;

      normalizedProfiles = builtins.listToAttrs (
        map (
          name:
          let
            p = profiles.${name};
            eff = effectiveRaw name;
            meta = resolveProfileMeta name;
            env = builtins.listToAttrs (
              map (k: {
                name = profileEnvNames.${k};
                value = normalizeValue eff.${k};
              }) (builtins.attrNames eff)
            );
          in
          {
            inherit name;
            value = {
              description = p.description or "";
              purpose = p.purpose or "";
              parent = p.parent or null;
              group = p.group or "misc";
              groupLabel = p.groupLabel or (p.group or "misc");
              experimental = meta.experimental or false;
              blockedReason = meta.blockedReason or "";
              unverifiedDrafter = meta.unverifiedDrafter or false;
              unverifiedReason = meta.unverifiedReason or "";
              drafterPrecision = meta.drafterPrecision or "";
              inherit env;
            };
          }
        ) (builtins.attrNames profiles)
      );

      profilesJson = pkgs.writeText "${containerName}-profiles.json" (
        builtins.toJSON {
          inherit defaultProfile containerName;
          backend = "hyperflare";
          port = toString port;
          servedModelName = servedModelName;
          defsHash = defsHash;
          contextDir = builtins.toString containerDir;
          profiles = normalizedProfiles;
        }
      );

      defaultProfileStr = if defaultProfile != null then defaultProfile else "";

      # Base defaults interpolated into the script (profile overrides come
      # from the JSON at run time).
      substitutions = {
        "@@PROFILES_JSON@@" = builtins.toJSON (builtins.toString profilesJson);
        "@@CONTEXT_DIR@@" = builtins.toJSON (builtins.toString containerDir);
        "@@DEFS_HASH@@" = builtins.toJSON defsHash;
        "@@DEFAULT_PROFILE@@" = builtins.toJSON defaultProfileStr;
        "@@BASE_MODEL_HOST_PATH@@" = builtins.toJSON modelHostPath;
        "@@BASE_MODEL_HF_REPO@@" = builtins.toJSON modelHfRepo;
        "@@BASE_MODEL_REVISION@@" = builtins.toJSON modelRevision;
        "@@BASE_ASSISTANT_HOST_PATH@@" = builtins.toJSON assistantHostPath;
        "@@BASE_ASSISTANT_HF_REPO@@" = builtins.toJSON assistantHfRepo;
        "@@BASE_ASSISTANT_REVISION@@" = builtins.toJSON assistantRevision;
        "@@BASE_SERVED_MODEL_NAME@@" = builtins.toJSON servedModelName;
        "@@BASE_CONTAINER_NAME@@" = builtins.toJSON containerName;
        "@@BASE_PORT@@" = builtins.toJSON (toString port);
        "@@BASE_HOST_BIND_ADDRESS@@" = builtins.toJSON hostBindAddress;
        "@@BASE_GPU@@" = builtins.toJSON (toString gpu);
        "@@BASE_GPU_ARCH@@" = builtins.toJSON gpuArchitecture;
        "@@BASE_CONTEXT@@" = builtins.toJSON (toString contextLength);
        "@@BASE_KV_CACHE_LIMIT@@" = builtins.toJSON (toString kvCacheLimit);
        "@@BASE_MAX_CONCURRENCY@@" = builtins.toJSON (toString maxConcurrency);
        "@@BASE_KV_CACHE_DTYPE@@" = builtins.toJSON kvCacheDtype;
        "@@BASE_DRAFTER@@" = builtins.toJSON drafterMode;
        "@@BASE_DRAFT_TOKENS@@" = builtins.toJSON (toString draftTokens);
        "@@BASE_GRAPH_BUDGET@@" = builtins.toJSON (toString speculativeGraphBudget);
        "@@BASE_ADAPTIVE_VERIFICATION@@" = builtins.toJSON (boolFlag adaptiveVerification);
        "@@BASE_EXPORT_MODE@@" = builtins.toJSON exportMode;
        "@@BASE_QUANTIZATION@@" = builtins.toJSON quantization;
        "@@BASE_RECIPE_REPO@@" = builtins.toJSON recipeRepo;
        "@@BASE_RECIPE_BRANCH@@" = builtins.toJSON recipeBranch;
        "@@BASE_RECIPE_REVISION@@" = builtins.toJSON recipeRevision;
        "@@BASE_RUNTIME_REPO@@" = builtins.toJSON runtimeRepo;
        "@@BASE_RUNTIME_REVISION@@" = builtins.toJSON runtimeRevision;
        "@@BASE_CUDA_DEVEL_IMAGE@@" = builtins.toJSON cudaDevelImage;
        "@@BASE_CUDA_RUNTIME_IMAGE@@" = builtins.toJSON cudaRuntimeImage;
        "@@BASE_TORCH_CUDA_ARCH_LIST@@" = builtins.toJSON torchCudaArchList;
        "@@BASE_EXPORT_EXTRA_ARGS_JSON@@" = builtins.toJSON (builtins.toJSON exportExtraArgs);
        "@@BASE_RUNTIME_EXTRA_ARGS_JSON@@" = builtins.toJSON (builtins.toJSON runtimeExtraArgs);
        "@@BASE_SHM_SIZE@@" = builtins.toJSON shmSize;
      };
      scriptText =
        builtins.replaceStrings (builtins.attrNames substitutions) (builtins.attrValues substitutions)
          scriptTemplate;

      hyperflarePkg = pkgs.writeShellApplication {
        name = "hyperflare";
        runtimeInputs = [
          pkgs.coreutils
          pkgs.findutils
          pkgs.gnugrep
          pkgs.jq
          pkgs.podman
          (pkgs.python3.withPackages (ps: [ ps.huggingface-hub ]))
        ];
        text = scriptText;
      };

      mkProfileLauncher =
        name:
        pkgs.writeShellApplication {
          name = "hyperflare-${containerName}-${name}";
          runtimeInputs = [ pkgs.coreutils ];
          text = ''
            set -euo pipefail
            export HYPERFLARE_PROFILE="''${HYPERFLARE_PROFILE:-${name}}"
            exec ${hyperflarePkg}/bin/hyperflare "$@"
          '';
        };

      profileLaunchers = builtins.listToAttrs (
        map (name: {
          inherit name;
          value = mkProfileLauncher name;
        }) (builtins.attrNames profiles)
      );
    in
    {
      inherit
        hyperflarePkg
        profileLaunchers
        profilesJson
        defsHash
        ;
      modelConfig = {
        "hyperflare:${servedModelName}" = {
          # ${PORT} is assigned by llama-swap per load; `serve`
          # takes it as its second positional (HOST_PORT).
          cmd = "${hyperflarePkg}/bin/hyperflare serve ${defaultProfileStr} \${PORT}";
          proxy = "http://127.0.0.1:\${PORT}";
          name = servedModelName;
          useModelName = servedModelName;
          aliases = [
            servedModelName
            "localhost:${toString port}"
          ]
          ++ (extraConfig.aliases or [ ]);
          contextWindow =
            if defaultProfile != null && profiles ? ${defaultProfile} then
              (resolveProfile defaultProfile).contextLength or contextLength
            else
              contextLength;
          cmdStop = "${pkgs.podman}/bin/podman stop ${containerName}-${defaultProfileStr}";
          ttl = 0;
        };
      };
    };

in
{
  inherit mkHyperflareDockerized;
}
