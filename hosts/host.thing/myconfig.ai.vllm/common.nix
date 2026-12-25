# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# Common vLLM container launch-script factory (Docker or Podman).
# Provides mkCudaVllmDockerized and mkRocmVllmDockerized. Both backend
# wrappers default containerRuntime to "podman" (GPU via CDI); pass
# "docker" per variant where a real Docker daemon is the runtime.

{ pkgs }:

let
  boolFlag = b: if b then "1" else "0";

  # Camel-case profile keys (matching the factory arguments) and the
  # environment variable each one maps to in the generated launcher.
  profileEnvNames = {
    dtype = "DTYPE";
    gpuMemoryUtilization = "GPU_MEMORY_UTILIZATION";
    kvCacheMemory = "KV_CACHE_MEMORY";
    maxModelLen = "MAX_MODEL_LEN";
    maxNumSeqs = "MAX_NUM_SEQS";
    maxNumBatchedTokens = "MAX_NUM_BATCHED_TOKENS";
    kvCacheDtype = "KV_CACHE_DTYPE";
    reasoningParser = "REASONING_PARSER";
    compilationConfig = "COMPILATION_CONFIG";
    speculativeConfig = "SPECULATIVE_CONFIG";
    quantization = "QUANTIZATION";
    enablePrefixCaching = "ENABLE_PREFIX_CACHING";
    generationConfig = "GENERATION_CONFIG";
    enableEnforceEager = "ENFORCE_EAGER";
    languageModelOnly = "LANGUAGE_MODEL_ONLY";
    enableDflash = "ENABLE_DFLASH";
    numSpeculativeTokens = "NUM_SPECULATIVE_TOKENS";
    trustRemoteCode = "TRUST_REMOTE_CODE";
    toolCallParser = "TOOL_CALL_PARSER";
    hostBindAddress = "HOST_BIND_ADDRESS";
    draftModelHostPath = "DRAFT_MODEL_HOST_PATH";
    draftModelHfRepo = "DRAFT_MODEL_HF_REPO";
    modelHostPath = "MODEL_HOST_PATH";
    modelHfRepo = "MODEL_HF_REPO";
    dockerImage = "DOCKER_IMAGE";
    enableCache = "ENABLE_CACHE";
    cacheDirHost = "CACHE_DIR_HOST";
    cacheDirContainer = "CACHE_DIR_CONTAINER";
  };
  profileMetaKeys = [
    "description"
    "purpose"
    "parent"
    "group"
    "groupLabel"
  ];

  # Build the shared shell-script body for a vLLM container (Docker or Podman).
  # $1 is the optional host port; everything else is passed to vLLM CLI.
  #
  # Backend-specific parts are injected via:
  #   backendDockerImage   – default image (overridable via DOCKER_IMAGE env var)
  #   backendDockerRunArgs – shell fragment for GPU device/group/env flags
  #   containerRuntime     – "docker" or "podman"
  #
  # All remaining parameters are vLLM tuning knobs and model metadata.
  mkVllmDockerized =
    {
      containerRuntime ? "docker", # "docker" or "podman"
      # --- Backend-specific ---
      backendDockerImage, # e.g. "docker.io/vllm/vllm-openai:v0.27.1"
      backendDockerRunArgs, # shell fragment (inside the args=(...) block)
      backendModelArg, # shell fragment for passing model path (e.g. "/model" or "--model" "/model")

      # --- Common model parameters ---
      modelHostPath,
      servedModelName,
      containerName,
      port,
      maxModelLen ? 185024,
      extraConfig ? { },

      # Optional vLLM tuning overrides (null = use script default)
      dtype ? null,
      gpuMemoryUtilization ? null,
      # Fixed KV cache size in bytes for --kv-cache-memory (null = omit
      # the flag). With the extensible KV cache this vLLM build's torch
      # reservation ceiling nearly fills the utilization budget and 0
      # blocks fit; vLLM's own logs then recommend an explicit
      # --kv-cache-memory instead.
      kvCacheMemory ? null,
      maxNumSeqs ? null,
      maxNumBatchedTokens ? null,
      kvCacheDtype ? null,
      reasoningParser ? null,
      compilationConfig ? null,
      speculativeConfig ? null,
      enableEnforceEager ? null, # null = keep existing default (0)
      # Multimodal models must NOT pass --language-model-only (it strips
      # the vision tower); null = keep the existing "1" default.
      languageModelOnly ? null,
      # Tool-call parser for --tool-call-parser; null = keep the "qwen3_xml"
      # default, "" disables the flag entirely (models whose template
      # emits a format vLLM has no parser for).
      toolCallParser ? null,

      # Hugging Face repo for on-demand download (null = skip download)
      modelHfRepo ? null,
      # Optional draft/assistant model (e.g. DFlash-2): its own read-only
      # mount and download repo. Used only when DFlash is enabled or a
      # SPECULATIVE_CONFIG references /draft-model.
      draftModelHostPath ? null,
      draftModelHfRepo ? null,
      # Toggle DFlash-2 speculative decoding. null = keep the "0" default.
      enableDflash ? null,
      # Default number of speculative tokens for the generated DFlash
      # config (overridable via NUM_SPECULATIVE_TOKENS). null = "15".
      numSpeculativeTokens ? null,
      # Default value for TRUST_REMOTE_CODE. null = keep the "1" default.
      trustRemoteCode ? null,
      # Host bind address for the published port (null = "0.0.0.0"; the
      # mapping is still emitted as "$HOST_PORT:8000" in that case, matching
      # the historical behavior).
      hostBindAddress ? null,
      # Persistent compilation caches: enableCache null = enabled iff
      # cacheDirHost != null; a host base directory is mounted rw at
      # cacheDirContainer (writable inside the container). Host subdirs
      # vllm/, torch/, triton/, flashinfer/ are created at launch.
      enableCache ? null,
      cacheDirHost ? null,
      cacheDirContainer ? "/cache",
      # Docker image override; null = backend default (DOCKER_IMAGE env still
      # wins).
      dockerImage ? null,
      # Container-tools layers to lazily expose onto the launched process's
      # PATH; entries are subdirectory names of the host-persistent layer
      # pool /home/mhuber/models/pkgs/docker-layers/<name>/ (directory
      # names derive from the local Nix package that produces the tools, e.g.
      # "vram"). No pulls happen here; the containerRuntime binary's own
      # runtime is always resolvable via static runtimeInputs, so host-nix
      # store rotation cannot break the launcher itself.
      runtimeLayers ? [ ],
      # Optional vLLM --quantization value (e.g. "modelopt"); null = skip the flag
      quantization ? null,
      # Toggle prefix caching (null = engine default, 0 = --no-enable-prefix-caching)
      enablePrefixCaching ? null,
      # Optional vLLM --generation-config value (e.g. "vllm"); null = skip the flag
      generationConfig ? null,
      # Named candidate profiles: attrset name -> { description?; purpose?;
      # parent?; <camelCase tuning knob> = value; ... }. A profile inherits
      # its parent's values and may override any tuning knob. Select one at
      # launch via VLLM_PROFILE; inspect with --list-profiles/--show-profile/
      # --dry-run.
      profiles ? { },
      # Default profile when VLLM_PROFILE is unset. null = no profile (the
      # variant's own defaults, preserved for backward compatibility).
      defaultProfile ? null,
    }:
    let
      img = if dockerImage != null then dockerImage else backendDockerImage;
      runtime = pkgs.${containerRuntime};
      runtimeBin = "${runtime}/bin/${containerRuntime}";
      # Space-separated pool-layer names for the script's lazy PATH block.
      layerNamesForText = builtins.concatStringsSep " " runtimeLayers;

      checkProfile =
        name: p:
        let
          unknown = builtins.filter (
            k: !(builtins.elem k profileMetaKeys) && !(builtins.hasAttr k profileEnvNames)
          ) (builtins.attrNames p);
        in
        if unknown != [ ] then
          throw "vLLM profile '${name}' has unknown keys: ${builtins.concatStringsSep ", " unknown}"
        else
          true;

      resolveProfile =
        name:
        let
          p = profiles.${name} or (throw "unknown vLLM profile '${name}'");
          parent = p.parent or null;
          base = if parent == null then { } else resolveProfile parent;
          own = builtins.removeAttrs p profileMetaKeys;
          # Profiles never bake a derived SPECULATIVE_CONFIG: leaving it out
          # keeps ENABLE_DFLASH / NUM_SPECULATIVE_TOKENS overrides effective.
          # An explicit profile speculativeConfig is still passed through.
          effective = base // own;
        in
        builtins.seq (checkProfile name p) effective;

      normalizeProfileValue =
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
        else
          throw "unsupported vLLM profile value type: ${builtins.typeOf v}";

      normalizedProfiles = builtins.listToAttrs (
        map (
          name:
          let
            p = profiles.${name};
            eff = resolveProfile name;
            env = builtins.listToAttrs (
              map (k: {
                name = profileEnvNames.${k};
                value = normalizeProfileValue eff.${k};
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
              inherit env;
            };
          }
        ) (builtins.attrNames profiles)
      );

      profilesJson = pkgs.writeText "${containerName}-profiles.json" (
        builtins.toJSON {
          inherit
            defaultProfile
            port
            servedModelName
            containerName
            ;
          image = img;
          profiles = normalizedProfiles;
        }
      );

      defaultProfileStr = if defaultProfile != null then defaultProfile else "";

      # Only a genuinely explicit Nix speculativeConfig is baked as the
      # default; DFlash JSON is built at run time from ENABLE_DFLASH and
      # NUM_SPECULATIVE_TOKENS (so env/profile overrides stay effective).
      defaultSpeculativeConfig = speculativeConfig;

      vllmPkg = pkgs.writeShellApplication {
        name = containerName;

        runtimeInputs = [
          pkgs.coreutils
          pkgs.gnugrep
          pkgs.jq
          runtime
          (pkgs.python3.withPackages (ps: [ ps.huggingface-hub ]))
        ];

        text = ''
          set -euo pipefail

          PROFILES_JSON="${profilesJson}"
          CONTAINER_NAME="''${CONTAINER_NAME:-${containerName}}"

          # --- Leading options (positional port/vLLM args still work) ---
          LIST_PROFILES=0
          SHOW_PROFILE=""
          DUMP_PROFILES_JSON=0
          EFFECTIVE_CONFIG_JSON=0
          DRY_RUN="''${DRY_RUN:-0}"
          while [ $# -gt 0 ]; do
            case "$1" in
              --list-profiles)
                LIST_PROFILES=1
                shift
                ;;
              --dump-profiles-json)
                DUMP_PROFILES_JSON=1
                shift
                ;;
              --effective-config-json)
                EFFECTIVE_CONFIG_JSON=1
                shift
                ;;
              --show-profile)
                if [ $# -lt 2 ]; then
                  echo "--show-profile requires a profile name" >&2
                  exit 2
                fi
                SHOW_PROFILE="$2"
                shift 2
                ;;
              --show-profile=*)
                SHOW_PROFILE="''${1#*=}"
                shift
                ;;
              --dry-run)
                DRY_RUN=1
                shift
                ;;
              --)
                shift
                break
                ;;
              *)
                break
                ;;
            esac
          done

          if [ "$DUMP_PROFILES_JSON" = "1" ]; then
            cat "$PROFILES_JSON"
            exit 0
          fi

          if [ "$LIST_PROFILES" = "1" ]; then
            echo "Available profiles for ${servedModelName}:"
            jq -r '.profiles | to_entries | sort_by(.key)[] | "  \(.key) [\(.value.group)] - \(.value.description)"' "$PROFILES_JSON"
            echo "  default profile: $(jq -r '.defaultProfile // "(none)"' "$PROFILES_JSON")"
            exit 0
          fi

          if [ -n "$SHOW_PROFILE" ]; then
            if ! jq -e --arg p "$SHOW_PROFILE" '.profiles | has($p)' "$PROFILES_JSON" >/dev/null; then
              echo "unknown profile: $SHOW_PROFILE (use --list-profiles)" >&2
              exit 2
            fi
            echo "Profile: $SHOW_PROFILE"
            jq -r --arg p "$SHOW_PROFILE" '
              .profiles[$p] as $prof
              | "  parent:      \($prof.parent // "(variant defaults)")",
                "  group:       \($prof.group) (\($prof.groupLabel))",
                "  description: \($prof.description)",
                (if ($prof.purpose // "") != "" then "  purpose:     \($prof.purpose)" else empty end),
                "  settings:",
                ($prof.env | to_entries | sort_by(.key)[] | "    \(.key)=\(.value)")
            ' "$PROFILES_JSON"
            exit 0
          fi

          # --- Profile selection (precedence: env > profile > defaults) ---
          VLLM_PROFILE="''${VLLM_PROFILE:-${defaultProfileStr}}"
          if [ -n "$VLLM_PROFILE" ]; then
            if ! jq -e --arg p "$VLLM_PROFILE" '.profiles | has($p)' "$PROFILES_JSON" >/dev/null; then
              echo "unknown VLLM_PROFILE: $VLLM_PROFILE (use --list-profiles)" >&2
              exit 2
            fi
            while IFS=$'\t' read -r env_name env_val; do
              [ -n "$env_name" ] || continue
              # Only fill variables the caller did not set explicitly
              # (set-but-empty counts as explicit).
              if [ -z "''${!env_name+x}" ]; then
                # shellcheck disable=SC2163
                export "$env_name=$env_val"
              fi
            done < <(jq -r --arg p "$VLLM_PROFILE" '.profiles[$p].env | to_entries[] | "\(.key)\t\(.value)"' "$PROFILES_JSON")
          fi

          # --- Positional port and extra vLLM args ---
          EXTRA_ARGS=()
          if [ $# -gt 0 ]; then
            HOST_PORT="$1"
            shift
            EXTRA_ARGS=("$@")
          else
            HOST_PORT="''${HOST_PORT:-${toString port}}"
          fi
          if ! [[ "$HOST_PORT" =~ ^[0-9]+$ ]]; then
            echo "invalid HOST_PORT: '$HOST_PORT'" >&2
            exit 2
          fi

          # Host-side model checkout.
          MODEL_HOST_PATH="''${MODEL_HOST_PATH:-${modelHostPath}}"

          # Container image (default applied after profile selection so a
          # profile can override it while DOCKER_IMAGE in the env still wins).
          DOCKER_IMAGE="''${DOCKER_IMAGE:-${img}}"

          # vLLM model/server settings.
          DTYPE="''${DTYPE-${if dtype != null then toString dtype else "bfloat16"}}"
          GPU_MEMORY_UTILIZATION="''${GPU_MEMORY_UTILIZATION-${
            if gpuMemoryUtilization != null then normalizeProfileValue gpuMemoryUtilization else "0.93"
          }}"
          KV_CACHE_MEMORY="''${KV_CACHE_MEMORY-${
            if kvCacheMemory != null then toString kvCacheMemory else ""
          }}"
          MAX_MODEL_LEN="''${MAX_MODEL_LEN:-${toString maxModelLen}}"
          MAX_NUM_SEQS="''${MAX_NUM_SEQS-${if maxNumSeqs != null then toString maxNumSeqs else "1"}}"
          MAX_NUM_BATCHED_TOKENS="''${MAX_NUM_BATCHED_TOKENS:-${
            if maxNumBatchedTokens != null then toString maxNumBatchedTokens else "1024"
          }}"
          KV_CACHE_DTYPE="''${KV_CACHE_DTYPE-${if kvCacheDtype != null then kvCacheDtype else ""}}"
          REASONING_PARSER="''${REASONING_PARSER-${if reasoningParser != null then reasoningParser else ""}}"
          COMPILATION_CONFIG="''${COMPILATION_CONFIG-${
            if compilationConfig != null then compilationConfig else ""
          }}"
          SPECULATIVE_CONFIG="''${SPECULATIVE_CONFIG-${
            if defaultSpeculativeConfig != null then defaultSpeculativeConfig else ""
          }}"
          QUANTIZATION="''${QUANTIZATION-${if quantization != null then quantization else ""}}"
          ENABLE_PREFIX_CACHING="''${ENABLE_PREFIX_CACHING-${
            if enablePrefixCaching != null then boolFlag enablePrefixCaching else ""
          }}"
          GENERATION_CONFIG="''${GENERATION_CONFIG-${
            if generationConfig != null then generationConfig else ""
          }}"

          # Toggle flags.
          TRUST_REMOTE_CODE="''${TRUST_REMOTE_CODE:-${
            if trustRemoteCode != null then boolFlag trustRemoteCode else "1"
          }}"
          LANGUAGE_MODEL_ONLY="''${LANGUAGE_MODEL_ONLY-${
            if languageModelOnly != null then boolFlag languageModelOnly else "1"
          }}"
          ENFORCE_EAGER="''${ENFORCE_EAGER-${
            if enableEnforceEager != null then boolFlag enableEnforceEager else "0"
          }}"
          REMOVE_EXISTING_CONTAINER="''${REMOVE_EXISTING_CONTAINER:-1}"

          # Host bind address for the published port.
          HOST_BIND_ADDRESS="''${HOST_BIND_ADDRESS-${
            if hostBindAddress != null then hostBindAddress else "0.0.0.0"
          }}"

          # DFlash-2 speculative decoding.
          ENABLE_DFLASH="''${ENABLE_DFLASH-${if enableDflash != null then boolFlag enableDflash else "0"}}"
          NUM_SPECULATIVE_TOKENS="''${NUM_SPECULATIVE_TOKENS-${
            if numSpeculativeTokens != null then toString numSpeculativeTokens else "15"
          }}"
          DRAFT_MODEL_HOST_PATH="''${DRAFT_MODEL_HOST_PATH-${
            if draftModelHostPath != null then draftModelHostPath else ""
          }}"
          DRAFT_MODEL_HF_REPO="''${DRAFT_MODEL_HF_REPO-${
            if draftModelHfRepo != null then draftModelHfRepo else ""
          }}"

          # Persistent compilation caches.
          ENABLE_CACHE="''${ENABLE_CACHE-${
            if enableCache != null then
              boolFlag enableCache
            else if cacheDirHost != null then
              "1"
            else
              "0"
          }}"
          CACHE_DIR_HOST="''${CACHE_DIR_HOST-${if cacheDirHost != null then cacheDirHost else ""}}"
          CACHE_DIR_CONTAINER="''${CACHE_DIR_CONTAINER-${cacheDirContainer}}"

          # Tool calling flags (required for "auto" tool_choice in OpenAI API).
          ENABLE_AUTO_TOOL_CHOICE="''${ENABLE_AUTO_TOOL_CHOICE-${if toolCallParser == "" then "0" else "1"}}"
          TOOL_CALL_PARSER="''${TOOL_CALL_PARSER-${
            if toolCallParser != null then toolCallParser else "qwen3_xml"
          }}"

          MODEL_HF_REPO="''${MODEL_HF_REPO:-${if modelHfRepo != null then modelHfRepo else ""}}"

          model_download_dir() {
            local host_path="$1"
            case "$host_path" in
              /models/*) printf '/home/mhuber/models/%s' "''${host_path#/models/}" ;;
              *) printf '%s' "$host_path" ;;
            esac
          }

          # DFlash / speculative config.
          # An explicit SPECULATIVE_CONFIG (Nix default, profile or env, e.g.
          # the Lorbus MTP config) is always preserved. DFlash only fills an
          # empty SPECULATIVE_CONFIG when ENABLE_DFLASH=1 (ENABLE_DFLASH=0
          # leaves any explicit non-DFlash speculation untouched).
          if [ "$ENABLE_DFLASH" = "1" ] && [ -z "$SPECULATIVE_CONFIG" ]; then
            if ! [[ "$NUM_SPECULATIVE_TOKENS" =~ ^[0-9]+$ ]]; then
              echo "invalid NUM_SPECULATIVE_TOKENS: '$NUM_SPECULATIVE_TOKENS'" >&2
              exit 2
            fi
            SPECULATIVE_CONFIG="$(jq -cn --argjson n "$NUM_SPECULATIVE_TOKENS" \
              '{method: "dflash", model: "/draft-model", num_speculative_tokens: $n}')"
          fi

          # Optional draft model: only required/validated/mounted when DFlash
          # is enabled or a speculative config references /draft-model.
          NEED_DRAFT=0
          if [ "$ENABLE_DFLASH" = "1" ]; then
            NEED_DRAFT=1
          fi
          case "$SPECULATIVE_CONFIG" in
            *"/draft-model"*) NEED_DRAFT=1 ;;
          esac

          # Persistent cache path (computed without side effects so the
          # inspection modes do not create directories).
          if [ "$ENABLE_CACHE" = "1" ] && [ -z "$CACHE_DIR_HOST" ]; then
            CACHE_TAG="''${DOCKER_IMAGE##*/}"
            CACHE_TAG="''${CACHE_TAG##*:}"
            if [ -z "$CACHE_TAG" ]; then
              CACHE_TAG="latest"
            fi
            CACHE_HOME="''${XDG_CACHE_HOME:-''${HOME:-/home/mhuber}/.cache}"
            CACHE_DIR_HOST="$CACHE_HOME/vllm-dockerized/$CONTAINER_NAME/$CACHE_TAG"
          fi

          if [ "$EFFECTIVE_CONFIG_JSON" = "1" ]; then
            jq -n \
              --arg profile "''${VLLM_PROFILE:-}" \
              --arg container_name "$CONTAINER_NAME" \
              --arg host_port "$HOST_PORT" \
              --arg host_bind_address "$HOST_BIND_ADDRESS" \
              --arg model_host_path "$MODEL_HOST_PATH" \
              --arg served_model_name "${servedModelName}" \
              --arg docker_image "$DOCKER_IMAGE" \
              --arg dtype "$DTYPE" \
              --arg max_model_len "$MAX_MODEL_LEN" \
              --arg gpu_memory_utilization "$GPU_MEMORY_UTILIZATION" \
              --arg kv_cache_memory "''${KV_CACHE_MEMORY:-(unset)}" \
              --arg max_num_seqs "$MAX_NUM_SEQS" \
              --arg max_num_batched_tokens "$MAX_NUM_BATCHED_TOKENS" \
              --arg kv_cache_dtype "$KV_CACHE_DTYPE" \
              --arg enable_prefix_caching "$ENABLE_PREFIX_CACHING" \
              --arg language_model_only "$LANGUAGE_MODEL_ONLY" \
              --arg enforce_eager "$ENFORCE_EAGER" \
              --arg trust_remote_code "$TRUST_REMOTE_CODE" \
              --arg compilation_config "$COMPILATION_CONFIG" \
              --arg speculative_config "$SPECULATIVE_CONFIG" \
              --arg enable_dflash "$ENABLE_DFLASH" \
              --arg num_speculative_tokens "$NUM_SPECULATIVE_TOKENS" \
              --arg generation_config "$GENERATION_CONFIG" \
              --arg tool_call_parser "$TOOL_CALL_PARSER" \
              --arg quantization "$QUANTIZATION" \
              --arg draft_model_host_path "$DRAFT_MODEL_HOST_PATH" \
              --arg draft_model_hf_repo "$DRAFT_MODEL_HF_REPO" \
              --arg enable_cache "$ENABLE_CACHE" \
              --arg cache_dir_host "$CACHE_DIR_HOST" \
              --arg cache_dir_container "$CACHE_DIR_CONTAINER" \
              '{profile: $profile, container_name: $container_name, host_port: $host_port,
                host_bind_address: $host_bind_address, model_host_path: $model_host_path,
                served_model_name: $served_model_name, docker_image: $docker_image,
                dtype: $dtype, max_model_len: $max_model_len,
                gpu_memory_utilization: $gpu_memory_utilization, max_num_seqs: $max_num_seqs,
                kv_cache_memory: $kv_cache_memory,
                max_num_batched_tokens: $max_num_batched_tokens, kv_cache_dtype: $kv_cache_dtype,
                enable_prefix_caching: $enable_prefix_caching, language_model_only: $language_model_only,
                enforce_eager: $enforce_eager, trust_remote_code: $trust_remote_code,
                compilation_config: $compilation_config, speculative_config: $speculative_config,
                enable_dflash: $enable_dflash, num_speculative_tokens: $num_speculative_tokens,
                generation_config: $generation_config, tool_call_parser: $tool_call_parser,
                quantization: $quantization, draft_model_host_path: $draft_model_host_path,
                draft_model_hf_repo: $draft_model_hf_repo, enable_cache: $enable_cache,
                cache_dir_host: $cache_dir_host, cache_dir_container: $cache_dir_container}'
            exit 0
          fi

          DRAFT_MODEL_MOUNT_ARGS=()
          if [ "$NEED_DRAFT" = "1" ]; then
            if [ -z "$DRAFT_MODEL_HOST_PATH" ]; then
              echo "DFlash/speculative draft requested but DRAFT_MODEL_HOST_PATH is empty" >&2
              exit 1
            fi
            if [ "$DRY_RUN" != "1" ]; then
              if [ -n "$DRAFT_MODEL_HF_REPO" ]; then
                echo "Ensuring draft model is present: $DRAFT_MODEL_HF_REPO" >&2
                hf download "$DRAFT_MODEL_HF_REPO" --local-dir "$(model_download_dir "$DRAFT_MODEL_HOST_PATH")"
              fi
              if [ ! -d "$DRAFT_MODEL_HOST_PATH" ]; then
                echo "Draft model directory does not exist: $DRAFT_MODEL_HOST_PATH" >&2
                exit 1
              fi
              if [ ! -f "$DRAFT_MODEL_HOST_PATH/config.json" ]; then
                echo "Draft model directory is missing config.json: $DRAFT_MODEL_HOST_PATH" >&2
                exit 1
              fi
              shopt -s nullglob
              draft_weights=("$DRAFT_MODEL_HOST_PATH"/*.safetensors "$DRAFT_MODEL_HOST_PATH"/*.bin "$DRAFT_MODEL_HOST_PATH"/*.pt)
              shopt -u nullglob
              if [ ''${#draft_weights[@]} -eq 0 ]; then
                echo "Draft model directory contains no weight files: $DRAFT_MODEL_HOST_PATH" >&2
                exit 1
              fi
            fi
            DRAFT_MODEL_MOUNT_ARGS=(-v "$DRAFT_MODEL_HOST_PATH:/draft-model:ro")
          fi

          if [ "$DRY_RUN" != "1" ]; then
            if [ -n "$MODEL_HF_REPO" ]; then
              echo "Ensuring model is present: $MODEL_HF_REPO" >&2
              hf download "$MODEL_HF_REPO" --local-dir "$(model_download_dir "$MODEL_HOST_PATH")"
            fi

            if [ ! -d "$MODEL_HOST_PATH" ]; then
              echo "Model directory does not exist: $MODEL_HOST_PATH" >&2
              exit 1
            fi

            if [ ! -f "$MODEL_HOST_PATH/config.json" ]; then
              echo "Model directory is missing config.json: $MODEL_HOST_PATH" >&2
              exit 1
            fi
          fi

          ${
            if runtimeLayers != [ ] then
              ''
                # Container-tools layers: lazily expose bin dirs of these layers
                # under LAYER_POOL (the pool is host-persistent and is curated per
                # package, e.g. docker layers built by a package named `vram`).
                # Missing layers only warn; startup is never blocked by them.
                LAYER_POOL="''${LAYER_POOL:-/home/mhuber/models/pkgs/docker-layers}"
                # shellcheck disable=SC2043
                for _layer_pkg in ${layerNamesForText}; do
                  if [ -d "$LAYER_POOL/$_layer_pkg/bin" ]; then
                    export PATH="$LAYER_POOL/$_layer_pkg/bin:$PATH"
                  else
                    echo "warn: container tools layer '$_layer_pkg' not found under $LAYER_POOL - continuing without it" >&2
                  fi
                done
              ''
            else
              ""
          }

          # Persistent compilation caches (opt-in; never deletes existing data).
          CACHE_MOUNT_ARGS=()
          CACHE_ENV_ARGS=()
          if [ "$ENABLE_CACHE" = "1" ]; then
            if [ "$DRY_RUN" != "1" ]; then
              mkdir -p "$CACHE_DIR_HOST/vllm" "$CACHE_DIR_HOST/torch" "$CACHE_DIR_HOST/triton" "$CACHE_DIR_HOST/flashinfer"
            fi
            CACHE_MOUNT_ARGS=(-v "$CACHE_DIR_HOST:$CACHE_DIR_CONTAINER")
            CACHE_ENV_ARGS=(
              -e "XDG_CACHE_HOME=$CACHE_DIR_CONTAINER"
              -e "VLLM_CACHE_ROOT=$CACHE_DIR_CONTAINER/vllm"
              -e "TORCHINDUCTOR_CACHE_DIR=$CACHE_DIR_CONTAINER/torch"
              -e "TRITON_CACHE_DIR=$CACHE_DIR_CONTAINER/triton"
              -e "FLASHINFER_CACHE_DIR=$CACHE_DIR_CONTAINER/flashinfer"
            )
          fi

          # Port publish mapping; default omits the bind-address prefix to keep
          # the historical `-p "$HOST_PORT:8000"` form.
          PORT_MAP="$HOST_PORT:8000"
          if [ -n "$HOST_BIND_ADDRESS" ] && [ "$HOST_BIND_ADDRESS" != "0.0.0.0" ]; then
            PORT_MAP="$HOST_BIND_ADDRESS:$HOST_PORT:8000"
          fi

          if [ "$REMOVE_EXISTING_CONTAINER" = "1" ] && [ "$DRY_RUN" != "1" ]; then
            if ${runtimeBin} ps -a --format '{{.Names}}' | grep -Fxq "$CONTAINER_NAME"; then
              ${runtimeBin} rm -f "$CONTAINER_NAME" >/dev/null
            fi
          fi

          args=(
            ${runtimeBin} run
            --rm
            ${backendDockerRunArgs}
            --name "$CONTAINER_NAME"
            --ipc=host
            -p "$PORT_MAP"
            -v "$MODEL_HOST_PATH:/model:ro"
          )
          if [ ''${#DRAFT_MODEL_MOUNT_ARGS[@]} -gt 0 ]; then
            args+=("''${DRAFT_MODEL_MOUNT_ARGS[@]}")
          fi
          if [ ''${#CACHE_MOUNT_ARGS[@]} -gt 0 ]; then
            args+=("''${CACHE_MOUNT_ARGS[@]}")
          fi
          if [ ''${#CACHE_ENV_ARGS[@]} -gt 0 ]; then
            args+=("''${CACHE_ENV_ARGS[@]}")
          fi
          args+=(
            "$DOCKER_IMAGE"
            ${backendModelArg}
            --dtype "$DTYPE"
            --max-model-len "$MAX_MODEL_LEN"
            --max-num-seqs "$MAX_NUM_SEQS"
            --max-num-batched-tokens "$MAX_NUM_BATCHED_TOKENS"
          )

          # With a fixed KV cache size the utilization fraction is left at
          # the engine default (1.0 with the extensible cache); setting both
          # makes vLLM treat the smaller of the two as the cache budget.
          if [ -n "$KV_CACHE_MEMORY" ]; then
            args+=(--kv-cache-memory "$KV_CACHE_MEMORY")
          else
            args+=(--gpu-memory-utilization "$GPU_MEMORY_UTILIZATION")
          fi

          if [ "$TRUST_REMOTE_CODE" = "1" ]; then
            args+=(--trust-remote-code)
          fi

          if [ "$LANGUAGE_MODEL_ONLY" = "1" ]; then
            args+=(--language-model-only)
          fi

          if [ "$ENFORCE_EAGER" = "1" ]; then
            args+=(--enforce-eager)
          fi

          if [ "$ENABLE_AUTO_TOOL_CHOICE" = "1" ]; then
            args+=(--enable-auto-tool-choice)
          fi

          if [ -n "$TOOL_CALL_PARSER" ]; then
            args+=(--tool-call-parser "$TOOL_CALL_PARSER")
          fi

          if [ -n "$KV_CACHE_DTYPE" ]; then
            args+=(--kv-cache-dtype "$KV_CACHE_DTYPE")
          fi

          if [ -n "$REASONING_PARSER" ]; then
            args+=(--reasoning-parser "$REASONING_PARSER")
          fi

          if [ -n "$COMPILATION_CONFIG" ]; then
            args+=(--compilation-config.cudagraph_mode "$COMPILATION_CONFIG")
          fi

          if [ -n "$SPECULATIVE_CONFIG" ]; then
            args+=(--speculative-config "$SPECULATIVE_CONFIG")
          fi

          if [ -n "$QUANTIZATION" ]; then
            args+=(--quantization "$QUANTIZATION")
          fi

          if [ "$ENABLE_PREFIX_CACHING" = "1" ]; then
            args+=(--enable-prefix-caching)
          elif [ "$ENABLE_PREFIX_CACHING" = "0" ]; then
            args+=(--no-enable-prefix-caching)
          fi

          if [ -n "$GENERATION_CONFIG" ]; then
            args+=(--generation-config "$GENERATION_CONFIG")
          fi

          # Append any positional arguments beyond the port.
          if [ ''${#EXTRA_ARGS[@]} -gt 0 ]; then
            args+=("''${EXTRA_ARGS[@]}")
          fi

          if [ -n "''${EXTRA_VLLM_ARGS:-}" ]; then
            # shellcheck disable=SC2206
            extra_args=( $EXTRA_VLLM_ARGS )
            args+=("''${extra_args[@]}")
          fi

          # Always add localhost:$HOST_PORT so callers can address the model
          # generically without knowing the internal model name in advance.
          # Optionally append extra names via EXTRA_SERVED_MODEL_NAMES (space-separated).
          # One --served-model-name flag takes the whole list below (vLLM's
          # flag is multiple-valued); every name addresses the same server.
          all_served_names=("${servedModelName}")
          all_served_names+=("localhost:$HOST_PORT")
          if [ -n "''${EXTRA_SERVED_MODEL_NAMES:-}" ]; then
            # shellcheck disable=SC2206
            all_served_names+=( $EXTRA_SERVED_MODEL_NAMES )
          fi
          args+=(--served-model-name)
          for extra_name in "''${all_served_names[@]}"; do
            args+=("$extra_name")
          done

          echo "Starting vLLM container:"
          echo "  model:              $MODEL_HOST_PATH"
          echo "  served model name:  ${servedModelName}"
          echo "  endpoint:           http://localhost:$HOST_PORT/v1"
          echo "  image:              $DOCKER_IMAGE"
          echo "  gpu utilization:    $GPU_MEMORY_UTILIZATION"
          if [ -n "$KV_CACHE_MEMORY" ]; then
            echo "  kv cache memory:    $KV_CACHE_MEMORY bytes"
          fi
          echo "  bind address:       $HOST_BIND_ADDRESS"
          if [ -n "$VLLM_PROFILE" ]; then
            echo "  profile:            $VLLM_PROFILE"
          fi
          echo

          if [ "$DRY_RUN" = "1" ]; then
            echo "Dry run: no model download, no container start."
            echo "  profile:                 ''${VLLM_PROFILE:-(none)}"
            echo "  model:                   $MODEL_HOST_PATH"
            echo "  image:                   $DOCKER_IMAGE"
            echo "  max_model_len:           $MAX_MODEL_LEN"
            echo "  gpu_memory_utilization:  $GPU_MEMORY_UTILIZATION"
            echo "  kv_cache_memory:         ''${KV_CACHE_MEMORY:-(unset)}"
            echo "  dtype:                   $DTYPE"
            echo "  max_num_seqs:            $MAX_NUM_SEQS"
            echo "  max_num_batched_tokens:  $MAX_NUM_BATCHED_TOKENS"
            echo "  kv_cache_dtype:          ''${KV_CACHE_DTYPE:-(unset)}"
            echo "  enable_prefix_caching:   ''${ENABLE_PREFIX_CACHING:-(unset)}"
            echo "  language_model_only:     $LANGUAGE_MODEL_ONLY"
            echo "  enforce_eager:           $ENFORCE_EAGER"
            echo "  compilation_config:      ''${COMPILATION_CONFIG:-(unset)}"
            echo "  speculative_config:      ''${SPECULATIVE_CONFIG:-(unset)}"
            echo "  enable_dflash:           $ENABLE_DFLASH"
            echo "  num_speculative_tokens:  $NUM_SPECULATIVE_TOKENS"
            echo "  generation_config:       ''${GENERATION_CONFIG:-(unset)}"
            echo "  trust_remote_code:       $TRUST_REMOTE_CODE"
            echo "  host_bind_address:       $HOST_BIND_ADDRESS"
            echo "  draft_model_host_path:   ''${DRAFT_MODEL_HOST_PATH:-(unset)}"
            echo "  draft_model_hf_repo:     ''${DRAFT_MODEL_HF_REPO:-(unset)}"
            echo "  enable_cache:            $ENABLE_CACHE"
            echo "  cache_dir_host:          ''${CACHE_DIR_HOST:-(unset)}"
            echo "  cache_dir_container:     $CACHE_DIR_CONTAINER"
            echo "  container_name:          $CONTAINER_NAME"
            echo "  port_mapping:            -p $PORT_MAP"
            echo
            echo "Generated podman/vLLM argv:"
            for _a in "''${args[@]}"; do
              printf '  %q\n' "$_a"
            done
            exit 0
          fi

          set -x
          exec "''${args[@]}"
        '';
      };
    in
    {
      inherit vllmPkg profilesJson;
      # The raw identity fields (for wiring outside the factory, e.g. the
      # always-on service unit in docker.vllm.cuda.nix).
      inherit servedModelName containerName port;
      # Resolved profile env (VLLM_* names) for evaluation-time lookup
      # (e.g. MAX_MODEL_LEN for a localModels contextWindow).
      resolvedProfile = resolveProfile;
      modelConfig = {
        "vllm:${servedModelName}" = {
          # ${PORT} is assigned by llama-swap per load; the launcher
          # takes it as $1 (HOST_PORT). Only the primary entry on a
          # shared port claims the localhost:<port> alias — duplicate
          # aliases hard-fail llama-swap validation.
          cmd = "${vllmPkg}/bin/${containerName} \${PORT}";
          proxy = "http://127.0.0.1:\${PORT}";
          name = servedModelName;
          useModelName = servedModelName;
          aliases = [
            servedModelName
          ]
          ++ (if extraConfig.localhostAlias or true then [ "localhost:${toString port}" ] else [ ])
          ++ (extraConfig.aliases or [ ]);
          contextWindow =
            if defaultProfile != null && profiles ? ${defaultProfile} then
              (resolveProfile defaultProfile).maxModelLen or maxModelLen
            else
              maxModelLen;
          cmdStop = "${runtimeBin} stop ${containerName}";
          ttl = 0;
        };
      };
    };

in
{
  # CUDA convenience wrapper – pins the NVIDIA image and device flags.
  mkCudaVllmDockerized =
    {
      modelHostPath,
      servedModelName,
      containerName,
      port,
      maxModelLen ? 185024,
      extraConfig ? { },
      # This host serves the CUDA variant on Podman (GPU exposure via CDI — the
      # nvidia-container-toolkit cdi-generator provides the specs); a variant
      # that genuinely needs a Docker daemon can pass its own containerRuntime.
      containerRuntime ? "podman",
      # Optional vLLM tuning overrides (null = use script default)
      dtype ? null,
      gpuMemoryUtilization ? null,
      kvCacheMemory ? null,
      maxNumSeqs ? null,
      maxNumBatchedTokens ? null,
      kvCacheDtype ? null,
      reasoningParser ? null,
      compilationConfig ? null,
      speculativeConfig ? null,
      enableEnforceEager ? null,
      # Multimodal models must NOT pass --language-model-only (it strips
      # the vision tower); null = keep the "1" default.
      languageModelOnly ? null,
      # Tool-call parser override; "" disables --tool-call-parser entirely
      # (models whose template emits a format vLLM has no parser for —
      # also disables --enable-auto-tool-choice, which requires a parser).
      toolCallParser ? null,
      # Hugging Face repo for on-demand download (null = skip download)
      modelHfRepo ? null,
      draftModelHostPath ? null,
      draftModelHfRepo ? null,
      enableDflash ? null,
      numSpeculativeTokens ? null,
      trustRemoteCode ? null,
      hostBindAddress ? null,
      enableCache ? null,
      cacheDirHost ? null,
      cacheDirContainer ? "/cache",
      dockerImage ? null,
      # Container-tools layers lazily exposed via LAYER_POOL (pool subdir names;
      # see the factory's runtimeLayers doc and the generated script block).
      runtimeLayers ? [ ],
      quantization ? null,
      enablePrefixCaching ? null,
      generationConfig ? null,
      profiles ? { },
      defaultProfile ? null,
    }:
    mkVllmDockerized {
      # Pinned (same version as the ad-hoc server variant 7 was modelled
      # on): the baked flag sets (--speculative-config, --quantization, ...)
      # were tuned against this image; a silent :latest upgrade would pull
      # in a changed flag surface. The DOCKER_IMAGE env override still
      # overrides this per launch.
      backendDockerImage = "docker.io/vllm/vllm-openai:v0.27.1";
      backendDockerRunArgs = "--device nvidia.com/gpu=all";
      backendModelArg = "\"/model\"";
      inherit
        modelHostPath
        servedModelName
        containerName
        port
        maxModelLen
        extraConfig
        containerRuntime
        dtype
        gpuMemoryUtilization
        kvCacheMemory
        maxNumSeqs
        maxNumBatchedTokens
        kvCacheDtype
        reasoningParser
        compilationConfig
        speculativeConfig
        enableEnforceEager
        languageModelOnly
        toolCallParser
        modelHfRepo
        draftModelHostPath
        draftModelHfRepo
        enableDflash
        numSpeculativeTokens
        trustRemoteCode
        hostBindAddress
        enableCache
        cacheDirHost
        cacheDirContainer
        dockerImage
        runtimeLayers
        quantization
        enablePrefixCaching
        generationConfig
        profiles
        defaultProfile
        ;
    };

  # ROCm convenience wrapper – pins the ROCm image and AMD device flags.
  mkRocmVllmDockerized =
    {
      modelHostPath,
      servedModelName,
      containerName,
      port,
      maxModelLen ? 185024,
      extraConfig ? { },
      containerRuntime ? "podman",
      # Optional vLLM tuning overrides (null = use script default)
      dtype ? null,
      gpuMemoryUtilization ? null,
      kvCacheMemory ? null,
      maxNumSeqs ? null,
      maxNumBatchedTokens ? null,
      kvCacheDtype ? null,
      reasoningParser ? null,
      compilationConfig ? null,
      speculativeConfig ? null,
      enableEnforceEager ? null,
      # Multimodal models must NOT pass --language-model-only; see the
      # factory's parameter doc. null = keep the "1" default.
      languageModelOnly ? null,
      # Tool-call parser override; "" disables --tool-call-parser.
      toolCallParser ? null,
      # Hugging Face repo for on-demand download (null = skip download)
      modelHfRepo ? null,
      draftModelHostPath ? null,
      draftModelHfRepo ? null,
      enableDflash ? null,
      numSpeculativeTokens ? null,
      trustRemoteCode ? null,
      hostBindAddress ? null,
      enableCache ? null,
      cacheDirHost ? null,
      cacheDirContainer ? "/cache",
      # ROCm: override GFX version (e.g. "11.5.1")
      rocmOverrideGfxVersion ? "11.5.1",
      dockerImage ? null,
      runtimeLayers ? [ ],
      quantization ? null,
      enablePrefixCaching ? null,
      generationConfig ? null,
      profiles ? { },
      defaultProfile ? null,
    }:
    mkVllmDockerized {
      backendDockerImage = "docker.io/rocm/vllm:rocm7.13.0_gfx1151_ubuntu24.04_py3.13_pytorch_2.10.0_vllm_0.19.1";
      backendDockerRunArgs = ''
        --device /dev/kfd
        --device /dev/dri
        --entrypoint vllm
        -e HSA_OVERRIDE_GFX_VERSION="${rocmOverrideGfxVersion}"
      '';
      backendModelArg = "\"serve\" \"/model\"";
      inherit
        modelHostPath
        servedModelName
        containerName
        port
        maxModelLen
        extraConfig
        containerRuntime
        dtype
        gpuMemoryUtilization
        kvCacheMemory
        maxNumSeqs
        maxNumBatchedTokens
        kvCacheDtype
        reasoningParser
        compilationConfig
        speculativeConfig
        enableEnforceEager
        languageModelOnly
        toolCallParser
        modelHfRepo
        draftModelHostPath
        draftModelHfRepo
        enableDflash
        numSpeculativeTokens
        trustRemoteCode
        hostBindAddress
        enableCache
        cacheDirHost
        cacheDirContainer
        dockerImage
        runtimeLayers
        quantization
        enablePrefixCaching
        generationConfig
        profiles
        defaultProfile
        ;
    };
}
