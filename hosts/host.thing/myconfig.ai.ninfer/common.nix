# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# Common NInfer container launch-script factory (Podman or Docker).
#
# NInfer (https://github.com/Neroued/ninfer) is a from-scratch C++/CUDA
# inference engine for a closed set of registered Qwen checkpoints.
# Unlike vLLM there is no public registry image — the engine ships only
# a Dockerfile (see https://github.com/Neroued/ninfer/blob/master/Dockerfile
# and the "Docker" section of the README), so the runtime image is built
# once from a pinned upstream git revision into the local container store
# and tagged `ninfer:local` by default. When that image is missing, the
# launch script itself performs the build, mirroring the upstream README
# (`<runtime> build --tag ninfer:local .` in a clone of the repo at the
# pinned revision) so the variant is turnkey rather than requiring an
# out-of-band build step.
#
# The Dockerfile's unqualified `FROM nvidia/cuda:...` base image still
# needs a default registry to resolve. Podman (c/image) takes that from
# `unqualified-search-registries` in registries.conf, and a bare NixOS
# host ships no such file, so the build passes a generated one-liner
# (`unqualified-search-registries = ["docker.io"]`) through the
# CONTAINERS_REGISTRIES_CONF environment variable instead of touching
# the host. Docker ignores the variable and always defaults to
# Docker Hub anyway.
#
# Model-path constraint (host.thing): the model subvolumes live on a
# Btrfs volume that is exposed *twice* — writable at
# /home/mhuber/models (the download location) and read-only at /models
# (the serving location). The factory therefore takes both paths
# explicitly:
#   modelDownloadDir – writable; the launcher's `hf download` writes here
#   modelHostDir     – read-only; existence checks, checksum verification,
#                      and the container bind mount (`/models:ro`) read here
# Downloads are never pointed at the read-only path, and no path
# rewriting happens inside the script — the variant decides which path
# is which.
#
# Each `.ninfer` artifact is a single file (not a directory checkout
# like vLLM's Hugging Face repos), so only the one required file is
# downloaded. When the model card publishes a SHA-256 for the artifact,
# pass it as `modelSha256` so the script verifies it before every
# launch.
#
# llama-swap aliases must be unique across *all* models (the config
# loader hard-fails on duplicates). The factory only claims
# `ninfer:<modelId>` (one per llama-swap entry); the human-friendly
# bare `ninfer` alias is claimed by the primary variant via
# `extraConfig.aliases` (see ./docker.ninfer.cuda.nix).

{
  pkgs,
  lib,
}:

let
  mkNinferDockerized =
    {
      containerRuntime ? "podman", # "docker" or "podman"

      # --- Model artifact ---
      modelDownloadDir, # writable host dir for `hf download` (e.g. /home/mhuber/models/...)
      modelHostDir, # read-only host dir for checks + the /models bind mount (e.g. /models/...)
      modelFilename, # e.g. "qwen3_8_27b_nvfp4.ninfer"
      modelSha256 ? null, # published SHA-256 of the artifact; null skips verification
      modelHfRepo ? null, # Hugging Face repo for on-demand download; null skips it
      # Optional side artifact: the hashed n-gram table that some
      # NInfer-all models record by digest and refuse to start without
      # (--ngram-table). Published as a separate artifact, possibly in
      # another repo and directory; it is read from its file through the
      # page cache, so it costs disk space, not GPU memory. A model
      # accepts any row format of its table (BF16 recommended; it warns
      # when the format is not the one it names).
      ngramTableDownloadDir ? null,
      ngramTableHostDir ? null,
      ngramTableFilename ? null,
      ngramTableSha256 ? null,
      ngramTableHfRepo ? null,
      # Public OpenAI-facing model id — the engine accepts exactly one
      # (requests with any other model name are rejected). Defaults to
      # the artifact's identity.model_id unless set here; the launch
      # script allows a final override via the MODEL_ID env var. Used
      # as the llama-swap `useModelName`.
      modelId,
      # Display name for the llama-swap entry; the model key is
      # "ninfer:<name>".
      servedModelName,
      containerName,
      port,

      # --- Engine image ---
      # No registry distribution exists upstream; the image is built
      # locally from the pinned git revision when missing.
      ninferImage ? "ninfer:local",
      ninferGitRef, # pinned commit/tag of the engine's git repository
      # Engine repository to clone: stock NInfer (Neroued/ninfer) or
      # NInfer-all (iamwavecut/ninfer-all), which additionally runs the
      # v3 artifacts of the wider model set (e.g. Qwen4-35B-A3B). Build
      # one image tag per repo so the variants cannot clobber each
      # other's image.
      ninferRepo ? "https://github.com/Neroued/ninfer.git",
      # Container command the image is started with. The stock NInfer
      # image has no ENTRYPOINT, so the raw `ninfer-serve` binary is
      # the command; the NInfer-all image installs an entrypoint that
      # dispatches on the first word (`run`, `download`, `serve`, the
      # tool names, anything else is exec'd verbatim) and picks the
      # GPU-architecture build itself, so it must be addressed through
      # its `serve` keyword. In both cases the flags after the command
      # reach the same ninfer-serve CLI.
      containerCommand ? "ninfer-serve",

      # --- NInfer server tuning (defaults = published RTX 5090 profile) ---
      maxContext ? 252928,
      kvCapacity ? "auto",
      kvDtype ? "int8",
      # Sliding-window attention KV dtype (Inkling2's hybrid SWA/global
      # attention only; --swa-kv-dtype). null omits the flag.
      swaKvDtype ? null,
      # Shared context/KV pool budget for the vision encoder
      # (--vision-memory-budget). null keeps the engine default.
      visionMemoryBudget ? null,
      # Prefill chunk size (--prefill-chunk). null keeps the engine
      # default (4096 for Inkling2 anyway).
      prefillChunk ? null,
      maxConcurrency ? 8,
      # Speculative decoding backend; "" disables it by default.
      spec ? "mtp",
      draftTokens ? 3,
      # Pre-rename --lm-head-draft boolean toggle (NInfer-all fork);
      # emitted only when proposalHead is "lm-head-draft".
      lmHeadDraft ? true,
      # Proposal-head mode. "lm-head-draft" emits the pre-rename
      # --lm-head-draft boolean (NInfer-all fork); "full"/"optimized"
      # emit the unified-schema --proposal-head (stock NInfer since
      # 4126ecf4); null omits both.
      proposalHead ? "lm-head-draft",
      vision ? false,
      noCudaGraph ? false,
      # The Oct 2026 config unification (stock NInfer 4126ecf4) renamed
      # --kv-capacity to --context-capacity and merged the serve/CLI
      # parsers into the field-schema catalog; the NInfer-all fork pins
      # the pre-rename spellings. true switches the launcher to the
      # unified-schema flag spellings.
      unifiedSchemaCli ? false,

      # Extra llama-swap model settings (e.g. the bare "ninfer" alias).
      extraConfig ? { },
    }:
    let
      runtime = pkgs.${containerRuntime};
      runtimeBin = "${runtime}/bin/${containerRuntime}";
      # Pre-computed for the string interpolation below, which does not
      # accept `or` on bare variables.
      modelSha256Str = if modelSha256 == null then "" else modelSha256;
      modelHfRepoStr = if modelHfRepo == null then "" else modelHfRepo;
      ngramTableDownloadDirStr = if ngramTableDownloadDir == null then "" else ngramTableDownloadDir;
      ngramTableHostDirStr = if ngramTableHostDir == null then "" else ngramTableHostDir;
      ngramTableFilenameStr = if ngramTableFilename == null then "" else ngramTableFilename;
      ngramTableSha256Str = if ngramTableSha256 == null then "" else ngramTableSha256;
      ngramTableHfRepoStr = if ngramTableHfRepo == null then "" else ngramTableHfRepo;
      hasNgramTable = ngramTableFilename != null;

      ninferPkg = pkgs.writeShellApplication {
        name = containerName;

        runtimeInputs = [
          pkgs.coreutils
          # First launch may build the image from a clone of the pinned
          # git revision, which requires git.
          pkgs.git
          runtime
          (pkgs.python3.withPackages (ps: [ ps.huggingface-hub ]))
        ];

        # The script body uses the repo shell convention (shfmt -i 4).
        # The closing '' sits on the final line so the string has no
        # trailing newline; writeShellApplication appends exactly one,
        # which keeps the generated script clean under `shfmt -d -s -ci`.
        text = ''
                      set -euo pipefail

                      # First argument is the optional host port; everything else
                      # is passed verbatim to the ninfer-serve CLI.
                      EXTRA_ARGS=()
                      if [ $# -gt 0 ]; then
                          HOST_PORT="$1"
                          shift
                          EXTRA_ARGS=("$@")
                      else
                          HOST_PORT="''${HOST_PORT:-${toString port}}"
                      fi

                      # Model paths: downloads go through the writable directory;
                      # existence checks and the container bind mount use the
                      # read-only serving directory.
                      MODEL_DOWNLOAD_DIR="''${MODEL_DOWNLOAD_DIR:-${modelDownloadDir}}"
                      MODEL_HOST_DIR="''${MODEL_HOST_DIR:-${modelHostDir}}"
                      # Registered artifact inside those directories.
                      MODEL_FILENAME="''${MODEL_FILENAME:-${modelFilename}}"
                      # Public OpenAI-facing model id (ninfer-serve --model-id).
                      MODEL_ID="''${MODEL_ID:-${modelId}}"

                      # Locally built NInfer image; built from pinned GitHub source on
                      # first use (there is no registry distribution).
                      NINFER_IMAGE="''${NINFER_IMAGE:-${ninferImage}}"
                      NINFER_REPO="''${NINFER_REPO:-${ninferRepo}}"
                      NINFER_GIT_REF="''${NINFER_GIT_REF:-${ninferGitRef}}"
                      BUILD_IMAGE="''${BUILD_IMAGE:-1}"

                      # Server tuning. The Nix-side default mirrors the published
                      # Qwen3.8-27B NVFP4 RTX 5090 profile: the NVFP4 weights need a
                      # 252,928-token context to fit the card; the saturated
                      # measurements use INT8 group-64 KV with CUDA Graphs and MTP3
                      # (draft tokens) plus the optimized proposal head. A variant
                      # may override maxContext.
                      MAX_CONTEXT="''${MAX_CONTEXT:-${toString maxContext}}"
                      KV_CAPACITY="''${KV_CAPACITY:-${kvCapacity}}"
                      MAX_CONCURRENCY="''${MAX_CONCURRENCY:-${toString maxConcurrency}}"
                      KV_DTYPE="''${KV_DTYPE:-${kvDtype}}"
                      SWA_KV_DTYPE="''${SWA_KV_DTYPE:-${if swaKvDtype == null then "" else swaKvDtype}}"
                      VISION_MEMORY_BUDGET="''${VISION_MEMORY_BUDGET:-${
                        if visionMemoryBudget == null then "" else visionMemoryBudget
                      }}"
                      PREFILL_CHUNK="''${PREFILL_CHUNK:-${
                        if prefillChunk == null then "" else toString prefillChunk
                      }}"
                      # Speculative decoding backend; set SPEC="" to disable.
                      SPEC="''${SPEC-${spec}}"
                      DRAFT_TOKENS="''${DRAFT_TOKENS:-${toString draftTokens}}"
                      LM_HEAD_DRAFT="''${LM_HEAD_DRAFT:-${if lmHeadDraft then "1" else "0"}}"
                      # Vision is disabled by default (like the text-only vLLM variants);
                      # the artifact supports it, enable with VISION=1.
                      VISION="''${VISION:-${if vision then "1" else "0"}}"
                      NO_CUDA_GRAPH="''${NO_CUDA_GRAPH:-${if noCudaGraph then "1" else "0"}}"
                      REMOVE_EXISTING_CONTAINER="''${REMOVE_EXISTING_CONTAINER:-1}"

                      # Published SHA-256 of the artifact (model card); empty skips.
                      MODEL_SHA256="''${MODEL_SHA256:-${modelSha256Str}}"
                      VERIFY_SHA256="''${VERIFY_SHA256:-1}"

                      MODEL_HF_REPO="''${MODEL_HF_REPO:-${modelHfRepoStr}}"

                      # Optional hashed n-gram table (NInfer-all family artifacts
                      # record it by digest); same writable/read-only split as the
                      # model. Empty NGRAM_TABLE_FILENAME disables the whole block.
                      NGRAM_TABLE_DOWNLOAD_DIR="''${NGRAM_TABLE_DOWNLOAD_DIR:-${ngramTableDownloadDirStr}}"
                      NGRAM_TABLE_HOST_DIR="''${NGRAM_TABLE_HOST_DIR:-${ngramTableHostDirStr}}"
                      NGRAM_TABLE_FILENAME="''${NGRAM_TABLE_FILENAME:-${ngramTableFilenameStr}}"
                      NGRAM_TABLE_SHA256="''${NGRAM_TABLE_SHA256:-${ngramTableSha256Str}}"
                      NGRAM_TABLE_HF_REPO="''${NGRAM_TABLE_HF_REPO:-${ngramTableHfRepoStr}}"

                      if [ -n "$MODEL_HF_REPO" ]; then
                          echo "Ensuring model is present: $MODEL_HF_REPO/$MODEL_FILENAME" >&2
                          # Only the single required artifact, and only through the
                          # writable download directory (never the read-only mount).
                          hf download "$MODEL_HF_REPO" "$MODEL_FILENAME" --local-dir "$MODEL_DOWNLOAD_DIR"
                      fi

                      if [ ! -d "$MODEL_HOST_DIR" ]; then
                          echo "Model directory does not exist: $MODEL_HOST_DIR" >&2
                          exit 1
                      fi

                      if [ ! -f "$MODEL_HOST_DIR/$MODEL_FILENAME" ]; then
                          echo "Model artifact does not exist: $MODEL_HOST_DIR/$MODEL_FILENAME" >&2
                          exit 1
                      fi

                      if [ "$VERIFY_SHA256" = "1" ] && [ -n "$MODEL_SHA256" ]; then
                          echo "Verifying artifact checksum (sha256)..." >&2
                          echo "$MODEL_SHA256  $MODEL_HOST_DIR/$MODEL_FILENAME" | sha256sum --check -
                      fi

                      if [ -n "$NGRAM_TABLE_FILENAME" ]; then
                          if [ -n "$NGRAM_TABLE_HF_REPO" ]; then
                              echo "Ensuring n-gram table is present: $NGRAM_TABLE_HF_REPO/$NGRAM_TABLE_FILENAME" >&2
                              hf download "$NGRAM_TABLE_HF_REPO" "$NGRAM_TABLE_FILENAME" --local-dir "$NGRAM_TABLE_DOWNLOAD_DIR"
                          fi
                          if [ ! -d "$NGRAM_TABLE_HOST_DIR" ]; then
                              echo "N-gram table directory does not exist: $NGRAM_TABLE_HOST_DIR" >&2
                              exit 1
                          fi
                          if [ ! -f "$NGRAM_TABLE_HOST_DIR/$NGRAM_TABLE_FILENAME" ]; then
                              echo "N-gram table artifact does not exist: $NGRAM_TABLE_HOST_DIR/$NGRAM_TABLE_FILENAME" >&2
                              exit 1
                          fi
                          if [ "$VERIFY_SHA256" = "1" ] && [ -n "$NGRAM_TABLE_SHA256" ]; then
                              echo "Verifying n-gram table checksum (sha256)..." >&2
                              echo "$NGRAM_TABLE_SHA256  $NGRAM_TABLE_HOST_DIR/$NGRAM_TABLE_FILENAME" | sha256sum --check -
                          fi
                      fi

                      if ! ${runtimeBin} image exists "$NINFER_IMAGE"; then
                          if [ "$BUILD_IMAGE" != "1" ]; then
                              echo "Image $NINFER_IMAGE not found and BUILD_IMAGE != 1; build it from a local clone:" >&2
                              echo "  git clone $NINFER_REPO && cd ninfer && git checkout ''${NINFER_GIT_REF}" >&2
                              echo "  (podman: additionally point CONTAINERS_REGISTRIES_CONF at a file with 'unqualified-search-registries = [\"docker.io\"]')" >&2
                              echo "  ${runtimeBin} build --pull -t $NINFER_IMAGE ." >&2
                              exit 1
                          fi
                          # No registry distribution exists upstream and neither
                          # podman nor docker accept a git URL as build context; the
                          # README builds from a local clone, so clone the pinned
                          # revision into a temp dir and build from that tree.
                          echo "Building image $NINFER_IMAGE from $NINFER_REPO @ ''${NINFER_GIT_REF} (one-time; pulls the CUDA base images and compiles the engine)..." >&2
                          NINFER_BUILD_DIR="$(mktemp -d)"
                          trap 'rm -rf "$NINFER_BUILD_DIR"' EXIT
                          git clone --quiet "$NINFER_REPO" "$NINFER_BUILD_DIR/ninfer"
                          git -C "$NINFER_BUILD_DIR/ninfer" checkout --quiet "$NINFER_GIT_REF"
                          # Provide Podman a default registry for the unqualified
                          # `FROM` base image (host NixOS ships no registries.conf).
                          printf 'unqualified-search-registries = ["docker.io"]\n' >"$NINFER_BUILD_DIR/registries.conf"
                          CONTAINERS_REGISTRIES_CONF="$NINFER_BUILD_DIR/registries.conf" ${runtimeBin} build --pull --tag "$NINFER_IMAGE" "$NINFER_BUILD_DIR/ninfer"
                          rm -rf "$NINFER_BUILD_DIR"
                          trap - EXIT
                      fi

                      if [ "$REMOVE_EXISTING_CONTAINER" = "1" ]; then
                          if ${runtimeBin} ps -a --format '{{.Names}}' | grep -Fxq "${containerName}"; then
                              ${runtimeBin} rm -f "${containerName}" >/dev/null
                          fi
                      fi

                      args=(
                          ${runtimeBin} run
                          --rm
                          --device nvidia.com/gpu=all
                          --name "${containerName}"
                          --ipc=host
                          -p "$HOST_PORT:8080"
                          -v "$MODEL_HOST_DIR:/models:ro"
            ${lib.optionalString hasNgramTable ''
              -v "$NGRAM_TABLE_HOST_DIR:/ngram-table:ro"
            ''}
                          "$NINFER_IMAGE"
                          ${containerCommand} "/models/$MODEL_FILENAME"
                          --host 0.0.0.0
                          --port 8080
                          --model-id "$MODEL_ID"
                          --max-context "$MAX_CONTEXT"
                          ${
                            if unifiedSchemaCli then ''--context-capacity "$KV_CAPACITY"'' else ''--kv-capacity "$KV_CAPACITY"''
                          }
                          --max-concurrency "$MAX_CONCURRENCY"
                          --kv-dtype "$KV_DTYPE"
                      )

                      if [ -n "$NGRAM_TABLE_FILENAME" ]; then
                          args+=(--ngram-table "/ngram-table/$NGRAM_TABLE_FILENAME")
                      fi

                      # Inkling2 hybrid attention: separate KV dtype for the
                      # sliding-window planes.
                      if [ -n "$SWA_KV_DTYPE" ]; then
                          args+=(--swa-kv-dtype "$SWA_KV_DTYPE")
                      fi

                      # Vision encoder memory budget (paired with --vision).
                      if [ -n "$VISION_MEMORY_BUDGET" ]; then
                          args+=(--vision-memory-budget "$VISION_MEMORY_BUDGET")
                      fi

                      # Prefill chunk size (upstream profiles pin 4096).
                      if [ -n "$PREFILL_CHUNK" ]; then
                          args+=(--prefill-chunk "$PREFILL_CHUNK")
                      fi

                      # Speculative decoding: MTP with draft tokens; the optimized
                      # proposal head requires a selected spec backend.
                      if [ -n "$SPEC" ]; then
                          args+=(--spec "$SPEC" --draft-tokens "$DRAFT_TOKENS")
          ${
            if proposalHead == "lm-head-draft" then
              ''
                if [ "$LM_HEAD_DRAFT" = "1" ]; then
                    args+=(--lm-head-draft)
                fi
              ''
            else
              lib.optionalString (proposalHead != null) ''
                args+=(--proposal-head "${proposalHead}")
              ''
          }
                      fi

                      if [ "$VISION" = "1" ]; then
                          args+=(--vision)
                      fi

                      if [ "$NO_CUDA_GRAPH" = "1" ]; then
                          args+=(--no-cuda-graph)
                      fi

                      # Append any positional arguments beyond the port.
                      if [ ''${#EXTRA_ARGS[@]} -gt 0 ]; then
                          args+=("''${EXTRA_ARGS[@]}")
                      fi

                      if [ -n "''${EXTRA_NINFER_ARGS:-}" ]; then
                          # shellcheck disable=SC2206
                          extra_args=($EXTRA_NINFER_ARGS)
                          args+=("''${extra_args[@]}")
                      fi

                      echo "Starting NInfer container:"
                      echo "  model:              $MODEL_HOST_DIR/$MODEL_FILENAME"
                      echo "  served model id:    $MODEL_ID"
                      echo "  endpoint:           http://localhost:$HOST_PORT/v1"
                      echo "  image:              $NINFER_IMAGE"
                      echo "  max context:        $MAX_CONTEXT (kv: $KV_CAPACITY, $KV_DTYPE)"
                      echo "  concurrency:        $MAX_CONCURRENCY (spec: ''${SPEC:-off})"
                      echo

                      set -x
                      exec "''${args[@]}"'';
      };
    in
    {
      inherit
        ninferPkg
        modelId
        servedModelName
        containerName
        ;
      modelConfig = {
        "ninfer:${servedModelName}" = {
          # ${PORT} is assigned by llama-swap per load; the launcher
          # takes it as $1 (HOST_PORT).
          cmd = "${ninferPkg}/bin/${containerName} \${PORT}";
          proxy = "http://127.0.0.1:\${PORT}";
          name = "NInfer ${servedModelName}";
          # The public model id the container accepts (artifact
          # identity.model_id), not the llama-swap key.
          useModelName = modelId;
          # See the file header: only the artifact-unique alias is
          # claimed here; the bare "ninfer" alias is claimed by the
          # primary variant via extraConfig.aliases.
          # Drop any alias equal to the key itself (when modelId ==
          # servedModelName): llama-swap rejects self-aliases.
          aliases = builtins.filter (a: a != "ninfer:${servedModelName}") (
            [ "ninfer:${modelId}" ] ++ (extraConfig.aliases or [ ])
          );
          contextWindow = maxContext;
          cmdStop = "${runtimeBin} stop ${containerName}";
          ttl = 0;
        };
      };
    };
in
{
  inherit mkNinferDockerized;
}
