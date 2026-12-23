set -euo pipefail

# --- Nix-provided defaults (profile selection and env overrides win) --------
PROFILES_JSON=@@PROFILES_JSON@@
CONTEXT_DIR=@@CONTEXT_DIR@@
DEFS_HASH=@@DEFS_HASH@@
DEFAULT_PROFILE=@@DEFAULT_PROFILE@@

BASE_MODEL_HOST_PATH=@@BASE_MODEL_HOST_PATH@@
BASE_MODEL_HF_REPO=@@BASE_MODEL_HF_REPO@@
BASE_MODEL_REVISION=@@BASE_MODEL_REVISION@@
BASE_ASSISTANT_HOST_PATH=@@BASE_ASSISTANT_HOST_PATH@@
BASE_ASSISTANT_HF_REPO=@@BASE_ASSISTANT_HF_REPO@@
BASE_ASSISTANT_REVISION=@@BASE_ASSISTANT_REVISION@@
BASE_SERVED_MODEL_NAME=@@BASE_SERVED_MODEL_NAME@@
BASE_CONTAINER_NAME=@@BASE_CONTAINER_NAME@@
BASE_PORT=@@BASE_PORT@@
BASE_HOST_BIND_ADDRESS=@@BASE_HOST_BIND_ADDRESS@@
BASE_GPU=@@BASE_GPU@@
BASE_GPU_ARCH=@@BASE_GPU_ARCH@@
BASE_CONTEXT=@@BASE_CONTEXT@@
BASE_KV_CACHE_LIMIT=@@BASE_KV_CACHE_LIMIT@@
BASE_MAX_CONCURRENCY=@@BASE_MAX_CONCURRENCY@@
BASE_KV_CACHE_DTYPE=@@BASE_KV_CACHE_DTYPE@@
BASE_DRAFTER=@@BASE_DRAFTER@@
BASE_DRAFT_TOKENS=@@BASE_DRAFT_TOKENS@@
BASE_GRAPH_BUDGET=@@BASE_GRAPH_BUDGET@@
BASE_ADAPTIVE_VERIFICATION=@@BASE_ADAPTIVE_VERIFICATION@@
BASE_EXPORT_MODE=@@BASE_EXPORT_MODE@@
BASE_QUANTIZATION=@@BASE_QUANTIZATION@@
BASE_RECIPE_REPO=@@BASE_RECIPE_REPO@@
BASE_RECIPE_BRANCH=@@BASE_RECIPE_BRANCH@@
BASE_RECIPE_REVISION=@@BASE_RECIPE_REVISION@@
BASE_RUNTIME_REPO=@@BASE_RUNTIME_REPO@@
BASE_RUNTIME_REVISION=@@BASE_RUNTIME_REVISION@@
BASE_CUDA_DEVEL_IMAGE=@@BASE_CUDA_DEVEL_IMAGE@@
BASE_CUDA_RUNTIME_IMAGE=@@BASE_CUDA_RUNTIME_IMAGE@@
BASE_TORCH_CUDA_ARCH_LIST=@@BASE_TORCH_CUDA_ARCH_LIST@@
BASE_EXPORT_EXTRA_ARGS_JSON=@@BASE_EXPORT_EXTRA_ARGS_JSON@@
BASE_RUNTIME_EXTRA_ARGS_JSON=@@BASE_RUNTIME_EXTRA_ARGS_JSON@@
BASE_SHM_SIZE=@@BASE_SHM_SIZE@@

DRY_RUN="${HYPERFLARE_DRY_RUN:-0}"
SCRIPT_SELF="${0}"
EXPORT_LOCK_DIR=""

log() {
    echo "hyperflare: $*" >&2
}

die() {
    echo "hyperflare: error: $*" >&2
    exit 1
}

usage() {
    cat <<'EOF'
Usage: hyperflare <command> [profile] [options]

Commands:
  build-images [--all|--force] [profile]  Build local export/runtime Podman images
  download [profile]                      Ensure required checkpoints are present
  export [--force] [profile]              Export a Hyperflare runtime core (GPU)
  serve [profile] [port]                  Serve an exported runtime core (GPU)
  run [profile] [port]                    Prepare missing prerequisites, then serve
  status [profile]                        Show images, checkpoints, manifests, cores
  list-profiles                           List available profiles
  show-profile <profile>                  Show effective profile settings
  dry-run [profile]                       Print planned commands without side effects

Inspection flags (no side effects; compatible with benchmark tooling):
  --list-profiles   --show-profile NAME   --dry-run
  --dump-profiles-json   --effective-config-json

Profile selection: HYPERFLARE_PROFILE (see 'hyperflare list-profiles')
Common env overrides: HOST_PORT HOST_BIND_ADDRESS CONTAINER_NAME HYPERFLARE_GPU
  HYPERFLARE_CONTEXT HYPERFLARE_MAX_CONCURRENCY HYPERFLARE_KV_CACHE_DTYPE
  HYPERFLARE_DRAFTER HYPERFLARE_DRAFT_TOKENS HYPERFLARE_GRAPH_BUDGET
  HYPERFLARE_EXPORT_IMAGE HYPERFLARE_RUNTIME_IMAGE HYPERFLARE_STORAGE_DIR
  MODEL_HOST_PATH ASSISTANT_HOST_PATH HYPERFLARE_FORCE_EXPORT
EOF
}

# --- Profile selection -------------------------------------------------------
PROFILE=""
CMD=""
ARG_PROFILE=""
ARG_PORT=""
FORCE_FLAG=0
BUILD_ALL=0

set_profile_and_validate() {
    profile_exists() {
        jq -e --arg p "$1" '.profiles | has($p)' "$PROFILES_JSON" >/dev/null
    }
    if [ -z "$PROFILE" ]; then
        PROFILE="${HYPERFLARE_PROFILE:-$DEFAULT_PROFILE}"
    fi
    [ -n "$PROFILE" ] || die "no profile selected and no default profile configured"
    profile_exists "$PROFILE" || die "unknown profile '$PROFILE' (use 'hyperflare list-profiles')"
    export HYPERFLARE_PROFILE="$PROFILE"
    local key value
    while IFS=$'\t' read -r key value; do
        [ -n "$key" ] || continue
        if [ -z "${!key+x}" ]; then
            # shellcheck disable=SC2163
            export "$key=$value"
        fi
    done < <(jq -r --arg p "$PROFILE" '.profiles[$p].env | to_entries[] | "\(.key)\t\(.value)"' "$PROFILES_JSON")
}

# --- Effective settings (precedence: env > profile > defaults) --------------
resolve_settings() {
    MODEL_HOST_PATH="${MODEL_HOST_PATH-$BASE_MODEL_HOST_PATH}"
    MODEL_HF_REPO="${MODEL_HF_REPO-$BASE_MODEL_HF_REPO}"
    MODEL_REVISION="${HYPERFLARE_MODEL_REVISION-$BASE_MODEL_REVISION}"
    ASSISTANT_HOST_PATH="${ASSISTANT_HOST_PATH-$BASE_ASSISTANT_HOST_PATH}"
    ASSISTANT_HF_REPO="${ASSISTANT_HF_REPO-$BASE_ASSISTANT_HF_REPO}"
    ASSISTANT_REVISION="${HYPERFLARE_ASSISTANT_REVISION-$BASE_ASSISTANT_REVISION}"
    SERVED_MODEL_NAME="${HYPERFLARE_SERVED_MODEL_NAME-$BASE_SERVED_MODEL_NAME}"
    CONTAINER_NAME="${CONTAINER_NAME:-$BASE_CONTAINER_NAME}"
    if [ -n "$ARG_PORT" ]; then
        HOST_PORT="$ARG_PORT"
    else
        HOST_PORT="${HOST_PORT:-$BASE_PORT}"
    fi
    HOST_BIND_ADDRESS="${HOST_BIND_ADDRESS-$BASE_HOST_BIND_ADDRESS}"
    GPU="${HYPERFLARE_GPU-$BASE_GPU}"
    GPU_ARCH="${HYPERFLARE_GPU_ARCH-$BASE_GPU_ARCH}"
    CONTEXT="${HYPERFLARE_CONTEXT-$BASE_CONTEXT}"
    KV_CACHE_LIMIT="${HYPERFLARE_KV_CACHE_LIMIT-$BASE_KV_CACHE_LIMIT}"
    MAX_CONCURRENCY="${HYPERFLARE_MAX_CONCURRENCY-$BASE_MAX_CONCURRENCY}"
    KV_CACHE_DTYPE="${HYPERFLARE_KV_CACHE_DTYPE-$BASE_KV_CACHE_DTYPE}"
    DRAFTER="${HYPERFLARE_DRAFTER-$BASE_DRAFTER}"
    DRAFT_TOKENS="${HYPERFLARE_DRAFT_TOKENS-$BASE_DRAFT_TOKENS}"
    GRAPH_BUDGET="${HYPERFLARE_GRAPH_BUDGET-$BASE_GRAPH_BUDGET}"
    ADAPTIVE_VERIFICATION="${HYPERFLARE_ADAPTIVE_VERIFICATION-$BASE_ADAPTIVE_VERIFICATION}"
    EXPORT_MODE="${HYPERFLARE_EXPORT_MODE-$BASE_EXPORT_MODE}"
    QUANTIZATION="${HYPERFLARE_QUANTIZATION-$BASE_QUANTIZATION}"
    RECIPE_REPO="${HYPERFLARE_RECIPE_REPO-$BASE_RECIPE_REPO}"
    RECIPE_BRANCH="${HYPERFLARE_RECIPE_BRANCH-$BASE_RECIPE_BRANCH}"
    RECIPE_REVISION="${HYPERFLARE_RECIPE_REVISION-$BASE_RECIPE_REVISION}"
    RUNTIME_REPO="${HYPERFLARE_RUNTIME_REPO-$BASE_RUNTIME_REPO}"
    RUNTIME_REVISION="${HYPERFLARE_RUNTIME_REVISION-$BASE_RUNTIME_REVISION}"
    CUDA_DEVEL_IMAGE="${HYPERFLARE_CUDA_DEVEL_IMAGE-$BASE_CUDA_DEVEL_IMAGE}"
    CUDA_RUNTIME_IMAGE="${HYPERFLARE_CUDA_RUNTIME_IMAGE-$BASE_CUDA_RUNTIME_IMAGE}"
    TORCH_CUDA_ARCH_LIST="${HYPERFLARE_TORCH_CUDA_ARCH_LIST-$BASE_TORCH_CUDA_ARCH_LIST}"
    EXPORT_EXTRA_ARGS_JSON="${HYPERFLARE_EXPORT_EXTRA_ARGS_JSON-$BASE_EXPORT_EXTRA_ARGS_JSON}"
    RUNTIME_EXTRA_ARGS_JSON="${HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON-$BASE_RUNTIME_EXTRA_ARGS_JSON}"
    # shellcheck disable=SC2034 # reserved for a future non-host IPC setup
    SHM_SIZE="${HYPERFLARE_SHM_SIZE-$BASE_SHM_SIZE}"
    REMOVE_EXISTING_CONTAINER="${REMOVE_EXISTING_CONTAINER:-1}"
    # The pinned flare CLI does not accept a --context flag; the context is
    # a prepared/runtime property, not a per-request flag. Do not auto-append
    # unsupported flags (use HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON for explicit
    # extra runtime flags supported by the installed flare build).
    SERVE_CONTEXT="${HYPERFLARE_SERVE_CONTEXT:-0}"
    case "$SERVE_CONTEXT" in
        0 | 1) ;;
        *) die "invalid HYPERFLARE_SERVE_CONTEXT: '$SERVE_CONTEXT' (expected 0|1)" ;;
    esac

    [[ "$HOST_PORT" =~ ^[0-9]+$ ]] || die "invalid HOST_PORT: '$HOST_PORT'"
    [[ "$CONTEXT" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_CONTEXT: '$CONTEXT'"
    # Default the shared KV cache capacity to the profile's nominal context;
    # "0" disables the flag. The pinned flare CLI provides --kv-cache-limit.
    if [ -z "$KV_CACHE_LIMIT" ]; then
        KV_CACHE_LIMIT="$CONTEXT"
    fi
    if [ "$KV_CACHE_LIMIT" != "0" ]; then
        [[ "$KV_CACHE_LIMIT" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_KV_CACHE_LIMIT: '$KV_CACHE_LIMIT'"
    fi
    [[ "$MAX_CONCURRENCY" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_MAX_CONCURRENCY: '$MAX_CONCURRENCY'"
    [[ "$GPU" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_GPU: '$GPU'"
    [ -n "$GPU_ARCH" ] || die "GPU architecture must not be empty"
    [ -n "$RECIPE_REVISION" ] || die "recipe revision must not be empty (pin an immutable commit)"
    [ -n "$RUNTIME_REVISION" ] || die "runtime revision must not be empty (pin an immutable commit)"

    printf '%s' "$EXPORT_EXTRA_ARGS_JSON" | jq -e 'type == "array" and all(.[]; type == "string")' >/dev/null \
        || die "HYPERFLARE_EXPORT_EXTRA_ARGS_JSON must be a JSON array of strings"
    printf '%s' "$RUNTIME_EXTRA_ARGS_JSON" | jq -e 'type == "array" and all(.[]; type == "string")' >/dev/null \
        || die "HYPERFLARE_RUNTIME_EXTRA_ARGS_JSON must be a JSON array of strings"

    case "$DRAFTER" in
        none | nvfp4 | online_mxfp8) ;;
        *) die "unsupported HYPERFLARE_DRAFTER: '$DRAFTER' (expected none|nvfp4|online_mxfp8)" ;;
    esac
    case "$EXPORT_MODE" in
        no-mtp | mtp) ;;
        *) die "unsupported HYPERFLARE_EXPORT_MODE: '$EXPORT_MODE' (expected no-mtp|mtp)" ;;
    esac
    if [ "$DRAFTER" = "none" ] && [ "$EXPORT_MODE" != "no-mtp" ]; then
        die "profile inconsistency: drafter=none requires exportMode=no-mtp"
    fi
    if [ "$DRAFTER" != "none" ] && [ "$EXPORT_MODE" != "mtp" ]; then
        die "profile inconsistency: drafter=$DRAFTER requires exportMode=mtp"
    fi
    case "$ADAPTIVE_VERIFICATION" in
        0 | 1) ;;
        *) die "invalid HYPERFLARE_ADAPTIVE_VERIFICATION: '$ADAPTIVE_VERIFICATION' (expected 0|1)" ;;
    esac

    NEEDS_ASSISTANT=0
    if [ "$DRAFTER" != "none" ]; then
        NEEDS_ASSISTANT=1
        [[ "$DRAFT_TOKENS" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_DRAFT_TOKENS: '$DRAFT_TOKENS'"
        [[ "$GRAPH_BUDGET" =~ ^[0-9]+$ ]] || die "invalid HYPERFLARE_GRAPH_BUDGET: '$GRAPH_BUDGET'"
        [ -n "$ASSISTANT_HOST_PATH" ] || die "drafter '$DRAFTER' requires ASSISTANT_HOST_PATH"
    fi

    STORAGE_DIR="${HYPERFLARE_STORAGE_DIR:-${XDG_CACHE_HOME:-${HOME:-/home/mhuber}/.cache}/hyperflare}"
    CORES_DIR="${HYPERFLARE_CORES_DIR:-$STORAGE_DIR/cores}"
    CACHE_DIR="${HYPERFLARE_CACHE_DIR:-$STORAGE_DIR/cache}"
    MANIFESTS_DIR="${HYPERFLARE_MANIFESTS_DIR:-$STORAGE_DIR/manifests}"
    LOGS_DIR="${HYPERFLARE_LOGS_DIR:-$STORAGE_DIR/logs}"
    BENCHMARKS_DIR="${HYPERFLARE_BENCHMARK_DIR:-$STORAGE_DIR/benchmarks}"

    # Image tag covers every build input that can change the images: both
    # pinned revisions, the source repos, the CUDA base images, the compiled
    # GPU arch list and the container-definition hash.
    BUILD_HASH="$(jq -cnS \
        --arg recipeRepo "$RECIPE_REPO" \
        --arg recipeBranch "$RECIPE_BRANCH" \
        --arg recipeRevision "$RECIPE_REVISION" \
        --arg runtimeRepo "$RUNTIME_REPO" \
        --arg runtimeRevision "$RUNTIME_REVISION" \
        --arg cudaDevelImage "$CUDA_DEVEL_IMAGE" \
        --arg cudaRuntimeImage "$CUDA_RUNTIME_IMAGE" \
        --arg torchCudaArchList "$TORCH_CUDA_ARCH_LIST" \
        --arg gpuArch "$GPU_ARCH" \
        --arg defsHash "$DEFS_HASH" \
        '{recipeRepo: $recipeRepo, recipeBranch: $recipeBranch, recipeRevision: $recipeRevision,
          runtimeRepo: $runtimeRepo, runtimeRevision: $runtimeRevision,
          cudaDevelImage: $cudaDevelImage, cudaRuntimeImage: $cudaRuntimeImage,
          torchCudaArchList: $torchCudaArchList, gpuArch: $gpuArch, defsHash: $defsHash}' \
        | sha256sum | cut -c1-8)"
    IMAGE_TAG="r${RECIPE_REVISION}-h${RUNTIME_REVISION}-${GPU_ARCH}-b${BUILD_HASH}"
    IMAGE_TAG="${HYPERFLARE_IMAGE_TAG:-$IMAGE_TAG}"
    IMAGE_TAG="$(printf '%s' "$IMAGE_TAG" | tr -c 'A-Za-z0-9_.-' '_')"
    EXPORT_IMAGE="${HYPERFLARE_EXPORT_IMAGE:-localhost/myconfig-hyperflare-export:${IMAGE_TAG}}"
    RUNTIME_IMAGE="${HYPERFLARE_RUNTIME_IMAGE:-localhost/myconfig-hyperflare-runtime:${IMAGE_TAG}}"
}

profile_meta() {
    jq -r --arg p "$PROFILE" --arg k "$1" '.profiles[$p][$k] // empty' "$PROFILES_JSON"
}

check_profile_guards() {
    local experimental blocked unverified ureason
    experimental="$(profile_meta experimental)"
    blocked="$(profile_meta blockedReason)"
    if [ "$experimental" = "true" ]; then
        echo "hyperflare: profile '$PROFILE' is experimental:" >&2
        echo "  $blocked" >&2
        if [ "$DRY_RUN" != "1" ] && [ "${HYPERFLARE_ALLOW_EXPERIMENTAL:-0}" != "1" ]; then
            echo "hyperflare: refusing to run; supply verified upstream recipe/revision overrides (HYPERFLARE_RECIPE_REPO, HYPERFLARE_RECIPE_BRANCH, HYPERFLARE_RECIPE_REVISION, HYPERFLARE_RUNTIME_REPO, HYPERFLARE_RUNTIME_REVISION) and set HYPERFLARE_ALLOW_EXPERIMENTAL=1." >&2
            exit 3
        fi
    fi
    unverified="$(profile_meta unverifiedDrafter)"
    ureason="$(profile_meta unverifiedReason)"
    if [ "$unverified" = "true" ]; then
        echo "hyperflare: profile '$PROFILE' uses an unverified drafter preparation:" >&2
        echo "  $ureason" >&2
        if [ "$DRY_RUN" != "1" ]; then
            if [ "${HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER:-0}" != "1" ]; then
                echo "hyperflare: refusing to run; verify the upstream drafter preparation and set HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1 with HYPERFLARE_EXPORT_EXTRA_ARGS_JSON containing the verified flags." >&2
                exit 3
            fi
            if [ "$(printf '%s' "$EXPORT_EXTRA_ARGS_JSON" | jq 'length')" -eq 0 ]; then
                echo "hyperflare: HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1 requires non-empty HYPERFLARE_EXPORT_EXTRA_ARGS_JSON describing the verified drafter conversion (refusing to substitute the NVFP4 drafter under '$PROFILE')." >&2
                exit 3
            fi
        fi
    fi
}

# --- Core identity -----------------------------------------------------------
compute_identity() {
    local assistant_used=false adaptive=false
    [ "$NEEDS_ASSISTANT" = "1" ] && assistant_used=true
    [ "$ADAPTIVE_VERIFICATION" = "1" ] && adaptive=true
    IDENTITY_JSON="$(jq -cnS \
        --arg backend hyperflare \
        --arg modelRepo "$MODEL_HF_REPO" \
        --arg modelPath "$MODEL_HOST_PATH" \
        --arg modelRevision "$MODEL_REVISION" \
        --arg assistantRepo "$ASSISTANT_HF_REPO" \
        --arg assistantPath "$ASSISTANT_HOST_PATH" \
        --arg assistantRevision "$ASSISTANT_REVISION" \
        --argjson assistantUsed "$assistant_used" \
        --arg quantization "$QUANTIZATION" \
        --arg drafter "$DRAFTER" \
        --arg draftTokens "$DRAFT_TOKENS" \
        --arg graphBudget "$GRAPH_BUDGET" \
        --argjson adaptiveVerification "$adaptive" \
        --arg exportMode "$EXPORT_MODE" \
        --arg maxConcurrency "$MAX_CONCURRENCY" \
        --arg kvCacheDtype "$KV_CACHE_DTYPE" \
        --argjson exportExtraArgs "$EXPORT_EXTRA_ARGS_JSON" \
        --arg runtimeRepo "$RUNTIME_REPO" \
        --arg runtimeRevision "$RUNTIME_REVISION" \
        --arg recipeRepo "$RECIPE_REPO" \
        --arg recipeBranch "$RECIPE_BRANCH" \
        --arg recipeRevision "$RECIPE_REVISION" \
        --arg exportImage "$EXPORT_IMAGE" \
        --arg gpuArchitecture "$GPU_ARCH" \
        --arg defsHash "$DEFS_HASH" \
        --arg cudaDevelImage "$CUDA_DEVEL_IMAGE" \
        --arg torchCudaArchList "$TORCH_CUDA_ARCH_LIST" \
        --arg buildHash "$BUILD_HASH" \
        '{backend: $backend, modelRepo: $modelRepo, modelPath: $modelPath,
          modelRevision: $modelRevision,
          assistantRepo: (if $assistantUsed then $assistantRepo else "" end),
          assistantPath: (if $assistantUsed then $assistantPath else "" end),
          assistantRevision: (if $assistantUsed then $assistantRevision else "" end),
          assistantUsed: $assistantUsed,
          quantization: $quantization,
          drafter: $drafter,
          draftTokens: (if $drafter == "none" then "0" else $draftTokens end),
          graphBudget: (if $drafter == "none" then "" else $graphBudget end),
          adaptiveVerification: $adaptiveVerification,
          exportMode: $exportMode,
          maxConcurrency: $maxConcurrency, kvCacheDtype: $kvCacheDtype,
          exportExtraArgs: $exportExtraArgs,
          runtimeRepo: $runtimeRepo, runtimeRevision: $runtimeRevision,
          recipeRepo: $recipeRepo, recipeBranch: $recipeBranch, recipeRevision: $recipeRevision,
          exportImage: $exportImage, gpuArchitecture: $gpuArchitecture,
          defsHash: $defsHash, cudaDevelImage: $cudaDevelImage,
          torchCudaArchList: $torchCudaArchList, buildHash: $buildHash}')"
    CORE_KEY="$(printf '%s' "$IDENTITY_JSON" | sha256sum | cut -d' ' -f1)"
    CORE_MANIFEST="$MANIFESTS_DIR/${CORE_KEY}.json"
    PROFILE_MANIFEST="$MANIFESTS_DIR/by-profile/${PROFILE}.json"
}

# --- Export/serve arguments --------------------------------------------------
export_args_json() {
    # The pinned Ignition parser/recipes do not expose a --context flag; the
    # context is recorded in the identity and passed to serving only. A recipe
    # that genuinely accepts a context flag can be given one via
    # HYPERFLARE_EXPORT_EXTRA_ARGS_JSON.
    local -a args=(
        --gpus "$GPU"
        --kv-cache-dtype "$KV_CACHE_DTYPE"
        --max-concurrency "$MAX_CONCURRENCY"
    )
    if [ "$EXPORT_MODE" = "no-mtp" ]; then
        args+=(--no-mtp)
    else
        args+=(
            --mtp-draft-tokens "$DRAFT_TOKENS"
            --speculative-graph-budget "$GRAPH_BUDGET"
        )
        if [ "$ADAPTIVE_VERIFICATION" != "1" ]; then
            args+=(--no-mtp-adaptive-verification)
        fi
    fi
    local a
    while IFS= read -r a; do
        args+=("$a")
    done < <(printf '%s' "$EXPORT_EXTRA_ARGS_JSON" | jq -r '.[]')
    jq -cn --args '$ARGS.positional' -- "${args[@]}"
}

runtime_args_json() {
    printf '%s' "$RUNTIME_EXTRA_ARGS_JSON"
}

# The value `--kv-cache-limit` will actually receive (user-supplied extra
# args win over the profile's derived value; "0" = flag omitted).
effective_kv_cache_limit() {
    local arg next="" has=""
    while IFS= read -r arg; do
        if [ "$arg" = "--kv-cache-limit" ]; then
            has="$arg"
            continue
        fi
        if [ -n "$has" ] && [ -z "$next" ]; then
            next="$arg"
        fi
        case "$arg" in
            --kv-cache-limit=*)
                next="${arg#--kv-cache-limit=}"
                ;;
        esac
    done < <(runtime_args_json | jq -r '.[]')
    if [ -n "$next" ]; then
        printf '%s' "$next"
    elif [ -n "$KV_CACHE_LIMIT" ] && [ "$KV_CACHE_LIMIT" != "0" ]; then
        printf '%s' "$KV_CACHE_LIMIT"
    else
        printf '0'
    fi
}

effective_context_flag() {
    # "1" when --context will actually be passed to flare run, else "0".
    local arg has=""
    if [ "$SERVE_CONTEXT" != "1" ]; then
        while IFS= read -r arg; do
            if [ "$arg" = "--context" ] || [[ "$arg" == --context=* ]]; then
                has="1"
                break
            fi
        done < <(runtime_args_json | jq -r '.[]')
        if [ -n "$has" ]; then
            printf '1'
        else
            printf '0'
        fi
    else
        printf '1'
    fi
}

# --- Checkpoint handling -----------------------------------------------------
model_download_dir() {
    case "$1" in
        /models/*) printf '/home/mhuber/models/%s' "${1#/models/}" ;;
        *) printf '%s' "$1" ;;
    esac
}

checkpoint_present() {
    local dir="$1"
    [ -d "$dir" ] || return 1
    [ -f "$dir/config.json" ] || return 1
    shopt -s nullglob
    local weights=("$dir"/*.safetensors "$dir"/*.bin "$dir"/*.pt "$dir"/*.gguf)
    shopt -u nullglob
    [ "${#weights[@]}" -gt 0 ]
}

checkpoint_stamp_file() {
    local dir="$1"
    local safe
    safe="$(printf '%s' "$dir" | sed 's|^/||; s|/|_|g')"
    printf '%s/checkpoints/%s.json' "$STORAGE_DIR" "$safe"
}

# Resolve the commit hash recorded by huggingface_hub for a local download
# (or by a previous hyperflare download stamp). Prints nothing when unknown.
# huggingface_hub writes `<file>.metadata` as plain line-based `key: value`
# text (e.g. `commit_hash: <sha>`), not JSON.
checkpoint_metadata_commit() {
    local dir="$1" commits meta_file first_line line count
    if [ ! -d "$dir/.cache/huggingface" ]; then
        return 0
    fi
    # huggingface_hub `.metadata` files are line-based: the first line is the
    # bare commit hash (older formats may carry `commit_hash: <sha>`).
    commits="$(
        find "$dir/.cache/huggingface" -type f -name '*.metadata' -print0 2>/dev/null \
            | while IFS= read -r -d '' meta_file; do
                first_line="$(sed -n '1{ s/^[[:space:]]*//; s/[[:space:]]*$//; p; }' "$meta_file" 2>/dev/null || true)"
                if [[ "$first_line" =~ ^[0-9a-fA-F]{7,}$ ]]; then
                    printf '%s\n' "$first_line"
                    continue
                fi
                while IFS= read -r line; do
                    [[ "$line" =~ ^[0-9a-fA-F]{7,}$ ]] && printf '%s\n' "$line"
                done < <(sed -n 's/^commit_hash:[[:space:]]*//p' "$meta_file" 2>/dev/null | tr -d '[:space:]')
            done | sort -u
    )"
    if [ -n "$commits" ]; then
        count="$(printf '%s\n' "$commits" | wc -l)"
        if [ "$count" -gt 1 ]; then
            echo "hyperflare: error: $dir contains mixed checkpoint commits in its Hugging Face metadata ($(printf '%s' "$commits" | tr '\n' ' ')); refusing unverifiable/inconsistent weights" >&2
            return 1
        fi
        printf '%s\n' "$commits"
    fi
}

# Resolve the commit hash recorded by huggingface_hub for a local download
# and/or by a previous hyperflare download stamp. Prints nothing when unknown.
# When both sources have a commit they must agree (otherwise the weights are
# stale/rewritten); the function prints a single commit hash.
checkpoint_known_commit() {
    local dir="$1" stamp stamp_commit meta_commit
    stamp="$(checkpoint_stamp_file "$dir")"
    stamp_commit=""
    meta_commit=""
    if [ -f "$stamp" ]; then
        stamp_commit="$(jq -r '.resolvedCommit // empty' "$stamp" 2>/dev/null || true)"
    fi
    meta_commit="$(checkpoint_metadata_commit "$dir")" || return 1
    if [ -n "$stamp_commit" ] && [ -n "$meta_commit" ]; then
        if [[ "$stamp_commit" != "$meta_commit"* ]] && [[ "$meta_commit" != "$stamp_commit"* ]]; then
            echo "hyperflare: error: $dir download stamp commit (${stamp_commit:0:12}) disagrees with Hugging Face metadata commit (${meta_commit:0:12}); refusing stale/rewritten weights" >&2
            return 1
        fi
    fi
    if [ -n "$meta_commit" ]; then
        printf '%s\n' "$meta_commit"
    elif [ -n "$stamp_commit" ]; then
        printf '%s\n' "$stamp_commit"
    fi
}

write_checkpoint_stamp() {
    local dir="$1" label="$2" target commit safe_dir
    safe_dir="$(printf '%s' "$1" | sed 's|^/||; s|/|_|g')"
    target="$STORAGE_DIR/checkpoints/$safe_dir.json"
    commit=""
    commit="$(checkpoint_metadata_commit "$dir")" || die "checkpoint $dir has inconsistent or unreadable metadata"
    mkdir -p "$STORAGE_DIR/checkpoints"
    jq -n --arg label "$label" --arg path "$dir" --arg repo "$3" --arg revision "$4" \
        --arg resolvedCommit "$commit" \
        '{label: $label, path: $path, repo: $repo, revision: $revision,
          resolvedCommit: (if $resolvedCommit == "" then null else $resolvedCommit end),
          recordedAt: (now | strftime("%Y-%m-%dT%H:%M:%SZ"))}' >"$target"
}

# Verify that an existing checkpoint directory corresponds to the requested
# revision (which is part of the export identity). "main" is unpinned and
# accepted without verification; any pinned revision must be backed by a
# matching commit hash from the HF metadata or a hyperflare download stamp.
verify_checkpoint_revision() {
    local dir="$1" label="$2" repo="$3" revision="$4"
    case "$revision" in
        "" | main | HEAD) return 0 ;;
    esac
    local commit stamp_file
    commit="$(checkpoint_known_commit "$dir")" || die "$label checkpoint at $dir has mixed or unreadable metadata; remove it and re-run 'hyperflare download $PROFILE'"
    stamp_file="$(checkpoint_stamp_file "$dir")"
    if [ -n "$commit" ]; then
        if [[ "$commit" == "$revision"* ]] || [[ "$revision" == "$commit"* ]]; then
            return 0
        fi
        # A pinned tag/branch (not a hex prefix) cannot be compared to the
        # commit by prefix; accept only if a stamp says the revision matched.
        if [ -f "$stamp_file" ] && [ "$(jq -r '.revision // empty' "$stamp_file")" = "$revision" ] \
            && [ "$(jq -r '.resolvedCommit // empty' "$stamp_file")" = "$commit" ]; then
            return 0
        fi
        die "$label checkpoint at $dir is commit ${commit:0:12}, but revision '$revision' is required (re-download it: remove the directory and run 'hyperflare download $PROFILE')"
    fi
    die "$label checkpoint at $dir has no recorded commit for pinned revision '$revision' (unverified weights); remove it and re-run 'hyperflare download $PROFILE'"
}

download_checkpoint() {
    local label="$1" repo="$2" dir="$3" revision="$4" download_dir
    download_dir="$(model_download_dir "$dir")"
    if [ "$DRY_RUN" = "1" ]; then
        printf 'hf download %q --revision %q --local-dir %q\n' "$repo" "$revision" "$download_dir"
        return 0
    fi
    log "downloading $label checkpoint: $repo@$revision -> $download_dir"
    hf download "$repo" --revision "$revision" --local-dir "$download_dir"
    checkpoint_present "$dir" || die "$label checkpoint still incomplete at $dir after download"
    write_checkpoint_stamp "$dir" "$label" "$repo" "$revision"
    verify_checkpoint_revision "$dir" "$label" "$repo" "$revision"
}

ensure_downloads() {
    local missing=0
    if checkpoint_present "$MODEL_HOST_PATH"; then
        log "main checkpoint present: $MODEL_HOST_PATH"
        log "verifying main checkpoint revision: $MODEL_REVISION"
        if [ "$DRY_RUN" != "1" ]; then
            verify_checkpoint_revision "$MODEL_HOST_PATH" main "$MODEL_HF_REPO" "$MODEL_REVISION"
        fi
    else
        missing=1
        [ -n "$MODEL_HF_REPO" ] || die "main checkpoint missing at $MODEL_HOST_PATH and no MODEL_HF_REPO configured"
        download_checkpoint main "$MODEL_HF_REPO" "$MODEL_HOST_PATH" "$MODEL_REVISION"
    fi
    if [ "$NEEDS_ASSISTANT" = "1" ]; then
        if checkpoint_present "$ASSISTANT_HOST_PATH"; then
            log "assistant checkpoint present: $ASSISTANT_HOST_PATH"
            log "verifying assistant checkpoint revision: $ASSISTANT_REVISION"
            if [ "$DRY_RUN" != "1" ]; then
                verify_checkpoint_revision "$ASSISTANT_HOST_PATH" assistant "$ASSISTANT_HF_REPO" "$ASSISTANT_REVISION"
            fi
        else
            missing=1
            [ -n "$ASSISTANT_HF_REPO" ] || die "assistant checkpoint missing at $ASSISTANT_HOST_PATH and no ASSISTANT_HF_REPO configured"
            download_checkpoint assistant "$ASSISTANT_HF_REPO" "$ASSISTANT_HOST_PATH" "$ASSISTANT_REVISION"
        fi
    fi
    [ "$missing" -eq 0 ] || log "checkpoint prerequisites were missing (resolve with 'hyperflare download' or run 'run')"
}

# --- Image building ----------------------------------------------------------
build_image_target() {
    local target="$1" image="$2" force="$3"
    local -a cmd=(
        podman build
        --tag "$image"
        --target "$target"
        --build-arg "CUDA_DEVEL_IMAGE=$CUDA_DEVEL_IMAGE"
        --build-arg "CUDA_RUNTIME_IMAGE=$CUDA_RUNTIME_IMAGE"
        --build-arg "RECIPE_REPO=$RECIPE_REPO"
        --build-arg "RECIPE_BRANCH=$RECIPE_BRANCH"
        --build-arg "RECIPE_REVISION=$RECIPE_REVISION"
        --build-arg "RUNTIME_REPO=$RUNTIME_REPO"
        --build-arg "RUNTIME_REVISION=$RUNTIME_REVISION"
        --build-arg "TORCH_CUDA_ARCH_LIST=$TORCH_CUDA_ARCH_LIST"
        --file "$CONTEXT_DIR/Containerfile"
        "$CONTEXT_DIR"
    )
    if [ "$DRY_RUN" = "1" ]; then
        printf 'DRY RUN ' >&2
        printf '%q ' "${cmd[@]}"
        printf '\n'
        return 0
    fi
    if podman image exists "$image" && [ "$force" != "1" ] && [ "${HYPERFLARE_FORCE_BUILD:-0}" != "1" ]; then
        log "image already exists: $image (use --force or HYPERFLARE_FORCE_BUILD=1 to rebuild)"
        return 0
    fi
    log "building image $image (target $target)"
    "${cmd[@]}"
}

cmd_build_images() {
    local force="$FORCE_FLAG"
    build_image_target hyperflare-export "$EXPORT_IMAGE" "$force"
    build_image_target hyperflare-runtime "$RUNTIME_IMAGE" "$force"
}

build_all_images() {
    local force="$FORCE_FLAG" profile
    local -a child_args=(build-images)
    if [ "$force" = "1" ]; then
        child_args+=(--force)
    fi
    if [ "$DRY_RUN" = "1" ]; then
        child_args+=(--dry-run)
    fi
    while IFS= read -r profile; do
        [ -n "$profile" ] || continue
        env "HYPERFLARE_PROFILE=$profile" "HYPERFLARE_BUILD_CHILD=1" \
            "$SCRIPT_SELF" "${child_args[@]}"
    done < <(jq -r '.profiles | keys[]' "$PROFILES_JSON" | sort)
}

# --- Export ------------------------------------------------------------------
ensure_runtime_dirs() {
    if [ "$DRY_RUN" = "1" ]; then
        printf 'mkdir -p %q %q %q %q %q %q %q %q %q %q %q\n' \
            "$CORES_DIR" "$CORES_DIR/.work" "$CORES_DIR/.locks" \
            "$CACHE_DIR/ignition" "$CACHE_DIR/torch" "$CACHE_DIR/triton" \
            "$CACHE_DIR/flashinfer" "$CACHE_DIR/uv" "$LOGS_DIR" "$MANIFESTS_DIR/by-profile" "$BENCHMARKS_DIR"
        return 0
    fi
    mkdir -p "$CORES_DIR" "$CORES_DIR/.work" "$CORES_DIR/.locks" \
        "$CACHE_DIR/ignition" "$CACHE_DIR/torch" "$CACHE_DIR/triton" "$CACHE_DIR/flashinfer" \
        "$CACHE_DIR/uv" "$MANIFESTS_DIR/by-profile" "$LOGS_DIR" "$BENCHMARKS_DIR"
}

manifest_core_path() {
    local manifest="$1" rel
    rel="$(jq -r '.coreRelative // ""' "$manifest" 2>/dev/null)"
    if [ -n "$rel" ] && [ "$rel" != "null" ]; then
        printf '%s/%s' "$(realpath -m "$CORES_DIR")" "$rel"
    else
        jq -r '.corePath // ""' "$manifest" 2>/dev/null
    fi
}

manifest_is_valid() {
    local manifest="$1"
    [ -f "$manifest" ] || return 1
    [ "$(jq -r '.status // ""' "$manifest" 2>/dev/null)" = "ready" ] || return 1
    [ "$(jq -cS '.identity' "$manifest" 2>/dev/null)" = "$IDENTITY_JSON" ] || return 1
    local core
    core="$(manifest_core_path "$manifest")"
    [ -n "$core" ] && [ -d "$core" ] || return 1
    case "$(realpath -m "$core")" in
        "$(realpath -m "$CORES_DIR")"/*) ;;
        *) return 1 ;;
    esac
    return 0
}

sync_profile_manifest() {
    local manifest="$1"
    mkdir -p "$MANIFESTS_DIR/by-profile"
    local tmp="$MANIFESTS_DIR/by-profile/.${PROFILE}.json.tmp"
    cp "$manifest" "$tmp"
    mv "$tmp" "$PROFILE_MANIFEST"
}

cleanup_export_lock() {
    if [ -n "${EXPORT_LOCK_DIR:-}" ]; then
        rmdir "$EXPORT_LOCK_DIR" 2>/dev/null || true
        EXPORT_LOCK_DIR=""
        trap - EXIT
    fi
}

cmd_export() {
    local force="${1:-0}"
    ensure_runtime_dirs
    compute_identity
    local export_args
    export_args="$(export_args_json)"

    if [ "$force" != "1" ] && manifest_is_valid "$CORE_MANIFEST"; then
        if [ "$DRY_RUN" = "1" ]; then
            log "core already exported (would reuse): $CORE_MANIFEST"
        else
            sync_profile_manifest "$CORE_MANIFEST"
            log "runtime core already exported for profile '$PROFILE': $(manifest_core_path "$CORE_MANIFEST")"
        fi
        return 0
    fi
    if [ "$force" != "1" ] && [ "$DRY_RUN" != "1" ] && manifest_is_valid "$PROFILE_MANIFEST"; then
        log "runtime core already exported for profile '$PROFILE' (found via profile manifest)"
        return 0
    fi

    local work_name work_rel log_file
    work_name="hf-work-$(date +%Y%m%d-%H%M%S)-$$"
    work_rel=".work/${CORE_KEY:0:16}-${work_name}"
    log_file="$LOGS_DIR/export-${PROFILE}-${CORE_KEY:0:12}-$(date +%Y%m%d-%H%M%S).log"
    local -a podman_args=(
        podman run --rm
        --device nvidia.com/gpu=all
        --ipc=host
        # b12x's checkpoint bounce ring registers fixed buffers via
        # io_uring; the OCI default seccomp profile denies io_uring_setup/
        # enter/register (ENOSYS) and the registered buffers need memlock.
        --security-opt seccomp="$CONTEXT_DIR/seccomp-io-uring.json"
        --ulimit memlock=-1:-1
        -v "$MODEL_HOST_PATH:/model:ro"
    )
    if [ "$NEEDS_ASSISTANT" = "1" ]; then
        podman_args+=(-v "$ASSISTANT_HOST_PATH:/assistant:ro")
    fi
    podman_args+=(
        -v "$CORES_DIR:/cores:rw"
        -v "$MANIFESTS_DIR:/manifests:rw"
        -v "$CACHE_DIR:/cache:rw"
        -e "HF_PROFILE=$PROFILE"
        -e "HF_CORE_KEY=$CORE_KEY"
        -e "HF_IDENTITY_JSON=$IDENTITY_JSON"
        -e "HF_EXPORT_ARGS_JSON=$export_args"
        -e "HF_CORES_DIR=/cores"
        -e "HF_MANIFESTS_DIR=/manifests"
        -e "HF_MODEL_DIR=/model"
        -e "HF_ASSISTANT_DIR=/assistant"
        -e "HF_HOME_DIR=/cores/$work_rel/home"
        -e "HF_STAGING_DIR=/tmp/hf-model-view"
        -e "HF_IGNITION_DIR=/opt/hyperflare-recipes"
        -e "HF_EXPORT_IMAGE=$EXPORT_IMAGE"
        -e "HF_CONTEXT=$CONTEXT"
        -e "HOME=/cores/$work_rel/home"
        -e "XDG_CACHE_HOME=/cores/.cache"
        -e "HF_HOME=/cores/.hf"
        -e "UV_CACHE_DIR=/cache/uv"
        -e "TORCHINDUCTOR_CACHE_DIR=/cache/torch"
        -e "TRITON_CACHE_DIR=/cache/triton"
        -e "FLASHINFER_CACHE_DIR=/cache/flashinfer"
        "$EXPORT_IMAGE"
    )

    if [ "$DRY_RUN" = "1" ]; then
        printf 'mkdir -p %q\n' "$CORES_DIR/$work_rel/home"
        printf 'DRY RUN '
        printf '%q ' "${podman_args[@]}"
        printf '> %q 2>&1\n' "$log_file"
        return 0
    fi

    podman image exists "$EXPORT_IMAGE" || die "export image missing: $EXPORT_IMAGE (run 'hyperflare build-images' first)"
    checkpoint_present "$MODEL_HOST_PATH" || die "main checkpoint missing at $MODEL_HOST_PATH (run 'hyperflare download $PROFILE' first)"
    verify_checkpoint_revision "$MODEL_HOST_PATH" main "$MODEL_HF_REPO" "$MODEL_REVISION"
    if [ "$NEEDS_ASSISTANT" = "1" ]; then
        checkpoint_present "$ASSISTANT_HOST_PATH" || die "assistant checkpoint missing at $ASSISTANT_HOST_PATH (run 'hyperflare download $PROFILE' first)"
        verify_checkpoint_revision "$ASSISTANT_HOST_PATH" assistant "$ASSISTANT_HF_REPO" "$ASSISTANT_REVISION"
    fi

    local lock_dir="$CORES_DIR/.locks/${CORE_KEY}.lock"
    if ! mkdir "$lock_dir" 2>/dev/null; then
        die "another export for core ${CORE_KEY:0:12} is already running (lock $lock_dir)"
    fi
    EXPORT_LOCK_DIR="$lock_dir"
    trap cleanup_export_lock EXIT

    mkdir -p "$CORES_DIR/$work_rel/home"
    log "exporting runtime core for profile '$PROFILE' (core ${CORE_KEY:0:12}); log: $log_file"
    local rc
    set +e
    "${podman_args[@]}" 2>&1 | tee "$log_file"
    rc=${PIPESTATUS[0]}
    set -e
    if [ "$rc" -ne 0 ]; then
        die "export failed with exit code $rc (previous manifests/cores preserved); see $log_file"
    fi
    manifest_is_valid "$CORE_MANIFEST" || die "export finished without a valid manifest at $CORE_MANIFEST; see $log_file"
    local exported_core
    exported_core="$(manifest_core_path "$CORE_MANIFEST")"
    case "$exported_core" in
        "$(realpath -m "$CORES_DIR")"/*) ;;
        *) die "refusing core outside CORES_DIR: $exported_core" ;;
    esac
    if [ "$exported_core" = "$(realpath -m "$MODEL_HOST_PATH")" ]; then
        die "refusing to record the original model directory as runtime core"
    fi
    sync_profile_manifest "$CORE_MANIFEST"
    cleanup_export_lock
    log "export complete: $exported_core"
    log "manifest: $CORE_MANIFEST"
}

# --- Serving -----------------------------------------------------------------
resolve_core_for_serve() {
    local explicit="${HYPERFLARE_CORE_DIR:-${HYPERFLARE_CORE_PATH:-}}"
    if [ -n "$explicit" ]; then
        CORE_PATH="$explicit"
        [ -d "$CORE_PATH" ] || die "HYPERFLARE_CORE_DIR does not exist: $CORE_PATH"
    elif [ -f "$PROFILE_MANIFEST" ] \
        && [ "$(jq -r '.status // ""' "$PROFILE_MANIFEST" 2>/dev/null)" = "ready" ] \
        && [ "$(jq -cS '.identity' "$PROFILE_MANIFEST" 2>/dev/null)" = "$IDENTITY_JSON" ] \
        && [ -d "$(manifest_core_path "$PROFILE_MANIFEST")" ]; then
        CORE_PATH="$(manifest_core_path "$PROFILE_MANIFEST")"
        case "$(realpath -m "$CORE_PATH")" in
            "$(realpath -m "$CORES_DIR")"/*) ;;
            *) die "manifest corePath escapes the cores directory: $CORE_PATH" ;;
        esac
    elif [ "$DRY_RUN" = "1" ]; then
        CORE_PATH="<exported core for $PROFILE>"
    elif [ -f "$PROFILE_MANIFEST" ]; then
        die "exported core for '$PROFILE' is stale/incompatible with the current effective settings; re-run 'hyperflare export $PROFILE' (or use a new profile name)"
    else
        die "no exported runtime core for profile '$PROFILE' (run 'hyperflare export $PROFILE')"
    fi
    [ "$(realpath -m "$CORE_PATH")" != "$(realpath -m "$MODEL_HOST_PATH")" ] \
        || die "refusing to serve the original model directory as a runtime core"
}

build_serve_args() {
    SERVE_ARGS=(
        podman run --rm
        --device nvidia.com/gpu=all
        --ipc=host
        # flare's Engram disk reader (embedding tables, prefix-cache
        # offload) submits O_DIRECT reads through io_uring with registered
        # buffers; the OCI default seccomp profile denies those syscalls.
        --security-opt seccomp="$CONTEXT_DIR/seccomp-io-uring.json"
        --ulimit memlock=-1:-1
        --name "$CONTAINER_NAME"
        -p "${HOST_BIND_ADDRESS}:${HOST_PORT}:8000"
    )
    # --shm-size is never passed: the containers run with --ipc=host, where
    # podman rejects it ("cannot set shmsize when running in the {host} IPC
    # Namespace") and /dev/shm is the host's anyway. HYPERFLARE_SHM_SIZE is
    # kept in the profile settings for a future non-host IPC setup.
    SERVE_ARGS+=(
        -v "$CORE_PATH:/core:ro"
    )
    # Development cores are signed with a per-export key; flare refuses them
    # ("core signer is not a configured publisher") unless the matching
    # publisher profile is supplied via --publisher-keys, and unattended
    # first use additionally needs the exact fingerprint (--dangerously-
    # approve-key) and namespace (--dangerously-accept-publisher). The
    # exporter saved all of that beside the core manifest
    # ($MANIFESTS_DIR/<coreKey>.publisher.json); mount it read-only when
    # present. A production-signed core needs none of these flags.
    local publisher_profile="$MANIFESTS_DIR/${CORE_KEY}.publisher.json"
    local publisher_meta="$MANIFESTS_DIR/${CORE_KEY}.publisher.meta.json"
    if [ -f "$publisher_profile" ] && [ -f "$publisher_meta" ]; then
        PUBLISHER_FINGERPRINT="$(jq -r '.fingerprint // ""' "$publisher_meta")"
        PUBLISHER_NAMESPACE="$(jq -r '.namespace // ""' "$publisher_meta")"
        SERVE_ARGS+=(
            -v "$publisher_profile:/publisher/publisher.json:ro"
        )
    else
        PUBLISHER_FINGERPRINT=""
        PUBLISHER_NAMESPACE=""
    fi
    SERVE_ARGS+=(
        "$RUNTIME_IMAGE"
        flare run /core
    )
    if [ -n "$PUBLISHER_FINGERPRINT" ]; then
        SERVE_ARGS+=(
            --publisher-keys /publisher/publisher.json
            --dangerously-approve-key "$PUBLISHER_FINGERPRINT"
            --dangerously-accept-publisher "$PUBLISHER_NAMESPACE"
        )
    fi
    SERVE_ARGS+=(
        --gpus "$GPU"
        --host 0.0.0.0
        --port 8000
    )
    local a
    local runtime_has_context=0
    local runtime_has_kv_limit=0
    local -a runtime_extra=()
    while IFS= read -r a; do
        runtime_extra+=("$a")
        case "$a" in
            --context) runtime_has_context=1 ;;
            --kv-cache-limit) runtime_has_kv_limit=1 ;;
            --kv-cache-limit=*) runtime_has_kv_limit=1 ;;
        esac
    done < <(runtime_args_json | jq -r '.[]')
    # The pinned flare CLI accepts --kv-cache-limit <tokens> (shared KV
    # capacity). Profiles pass their context-derived capacity so the 128K and
    # 256K profiles launch differently; a user-supplied flag wins.
    if [ "$runtime_has_kv_limit" = "0" ] && [ -n "$KV_CACHE_LIMIT" ] && [ "$KV_CACHE_LIMIT" != "0" ]; then
        runtime_extra+=(--kv-cache-limit "$KV_CACHE_LIMIT")
    fi
    # SERVE_CONTEXT defaults to 0: the pinned flare CLI has no --context flag.
    if [ "$SERVE_CONTEXT" = "1" ] && [ "$runtime_has_context" = "0" ]; then
        runtime_extra+=(--context "$CONTEXT")
    fi
    SERVE_ARGS+=("${runtime_extra[@]}")
}

cmd_serve() {
    cleanup_export_lock
    compute_identity
    resolve_core_for_serve
    build_serve_args

    log "serving profile '$PROFILE' from $CORE_PATH"
    log "endpoint: http://${HOST_BIND_ADDRESS}:${HOST_PORT}/v1 (container port 8000)"
    log "runtime image: $RUNTIME_IMAGE"
    if [ "$DRY_RUN" = "1" ]; then
        echo "Hyperflare dry run (profile: $PROFILE)"
        echo "  model:                 $MODEL_HOST_PATH"
        echo "  assistant:             ${ASSISTANT_HOST_PATH:-(none)}"
        echo "  core:                  $CORE_PATH"
        echo "  runtime image:         $RUNTIME_IMAGE"
        echo "  export image:          $EXPORT_IMAGE"
        echo "  context:               $CONTEXT (nominal)"
        echo "  kv cache limit:        $KV_CACHE_LIMIT (shared KV capacity via --kv-cache-limit)"
        echo "  max concurrency:       $MAX_CONCURRENCY"
        echo "  kv cache dtype:        $KV_CACHE_DTYPE"
        echo "  drafter:               $DRAFTER"
        echo "  draft tokens:          $DRAFT_TOKENS"
        echo "  speculative budget:    $GRAPH_BUDGET"
        echo "  adaptive verification: $ADAPTIVE_VERIFICATION"
        echo "  recipe revision:       $RECIPE_REVISION ($RECIPE_REPO @ $RECIPE_BRANCH)"
        echo "  runtime revision:      $RUNTIME_REVISION ($RUNTIME_REPO)"
        echo "  image tag:             $IMAGE_TAG"
        echo "  core key:              $CORE_KEY"
        echo "  storage:               $STORAGE_DIR"
        echo "  port mapping:          -p ${HOST_BIND_ADDRESS}:${HOST_PORT}:8000"
        echo
        echo "Runtime argv:"
        for _a in "${SERVE_ARGS[@]}"; do
            printf '  %q\n' "$_a"
        done
        return 0
    fi

    podman image exists "$RUNTIME_IMAGE" || die "runtime image missing: $RUNTIME_IMAGE (run 'hyperflare build-images' first)"
    if [ "$REMOVE_EXISTING_CONTAINER" = "1" ]; then
        if podman ps -a --format '{{.Names}}' | grep -Fxq "$CONTAINER_NAME"; then
            podman rm -f "$CONTAINER_NAME" >/dev/null
        fi
    fi
    echo "Starting Hyperflare container:"
    echo "  profile:            $PROFILE"
    echo "  model:              $MODEL_HOST_PATH"
    echo "  core:               $CORE_PATH"
    echo "  endpoint:           http://${HOST_BIND_ADDRESS}:${HOST_PORT}/v1"
    echo "  image:              $RUNTIME_IMAGE"
    echo "  context (nominal):  $CONTEXT"
    echo "  kv cache limit:     $KV_CACHE_LIMIT"
    echo "  max concurrency:    $MAX_CONCURRENCY"
    echo "  drafter:            $DRAFTER"
    echo
    set -x
    exec "${SERVE_ARGS[@]}"
}

cmd_run() {
    check_profile_guards
    ensure_downloads
    cmd_build_images
    cmd_export 0
    cmd_serve
}

# --- Status ------------------------------------------------------------------
image_state() {
    if command -v podman >/dev/null 2>&1 && podman image exists "$1" >/dev/null 2>&1; then
        printf 'present'
    elif command -v podman >/dev/null 2>&1; then
        printf 'missing'
    else
        printf 'unknown (podman not on PATH)'
    fi
}

cmd_status() {
    compute_identity
    echo "Hyperflare status"
    echo "  profile:        $PROFILE"
    echo "  storage:        $STORAGE_DIR"
    echo "  export image:   $EXPORT_IMAGE ($(image_state "$EXPORT_IMAGE"))"
    echo "  runtime image:  $RUNTIME_IMAGE ($(image_state "$RUNTIME_IMAGE"))"
    if checkpoint_present "$MODEL_HOST_PATH"; then
        echo "  model:          present ($MODEL_HOST_PATH)"
    else
        echo "  model:          MISSING ($MODEL_HOST_PATH)"
    fi
    if [ "$NEEDS_ASSISTANT" = "1" ]; then
        if checkpoint_present "$ASSISTANT_HOST_PATH"; then
            echo "  assistant:      present ($ASSISTANT_HOST_PATH)"
        else
            echo "  assistant:      MISSING ($ASSISTANT_HOST_PATH)"
        fi
    else
        echo "  assistant:      not required"
    fi
    echo "  core key:       $CORE_KEY"
    if [ -f "$PROFILE_MANIFEST" ]; then
        if [ "$(jq -cS '.identity' "$PROFILE_MANIFEST" 2>/dev/null)" = "$IDENTITY_JSON" ] \
            && [ "$(jq -r '.status // ""' "$PROFILE_MANIFEST")" = "ready" ]; then
            local core size
            core="$(manifest_core_path "$PROFILE_MANIFEST")"
            size="$(du -sh "$core" 2>/dev/null | cut -f1 || true)"
            echo "  core (profile): ready ($core${size:+, size $size})"
        else
            echo "  core (profile): STALE/INCOMPATIBLE (re-export needed)"
        fi
    else
        echo "  core (profile): missing"
    fi
    echo
    echo "Manifests in $MANIFESTS_DIR:"
    local found=0 manifest
    for manifest in "$MANIFESTS_DIR"/*.json; do
        [ -f "$manifest" ] || continue
        # Skip non-manifest sidecars that live beside the manifests
        # (by-profile/<profile>.json pointers, <coreKey>.publisher.json
        # development-signing profiles (a JSON array) and their .meta.json).
        case "$manifest" in
            "$MANIFESTS_DIR"/by-profile/*) continue ;;
            "$MANIFESTS_DIR"/*.publisher.json) continue ;;
            "$MANIFESTS_DIR"/*.publisher.meta.json) continue ;;
        esac
        found=1
        local p status context core exported
        p="$(jq -r '.profile // "?"' "$manifest")"
        status="$(jq -r '.status // "?"' "$manifest")"
        context="$(jq -r '.context // .identity.context // "?"' "$manifest")"
        core="$(manifest_core_path "$manifest")"
        exported="$(jq -r '.exportedAt // "?"' "$manifest")"
        echo "  $p status=$status context=$context exportedAt=$exported core=$core"
    done
    if [ "$found" -eq 0 ]; then
        echo "  (none)"
    fi
}

# --- Introspection -----------------------------------------------------------
cmd_list_profiles() {
    echo "Available Hyperflare profiles:"
    jq -r '.profiles | to_entries | sort_by(.key)[] |
        "  \(.key) [\(.value.group)]\(if .value.experimental then " (experimental)" elif .value.unverifiedDrafter then " (unverified drafter)" else "" end) - \(.value.description)"' "$PROFILES_JSON"
    echo "  default profile: ${DEFAULT_PROFILE:-(none)}"
}

cmd_show_profile() {
    local p="$1"
    jq -e --arg p "$p" '.profiles | has($p)' "$PROFILES_JSON" >/dev/null || die "unknown profile: $p"
    echo "Profile: $p"
    jq -r --arg p "$p" '
        .profiles[$p] as $prof
        | "  parent:        \($prof.parent // "(base defaults)")",
          "  group:         \($prof.group)",
          "  description:   \($prof.description)",
          (if ($prof.purpose // "") != "" then "  purpose:       \($prof.purpose)" else empty end),
          (if $prof.experimental then "  experimental:  true" else empty end),
          (if ($prof.blockedReason // "") != "" then "  blockedReason: \($prof.blockedReason)" else empty end),
          (if $prof.unverifiedDrafter then "  unverifiedDrafter: true" else empty end),
          (if ($prof.unverifiedReason // "") != "" then "  unverifiedReason: \($prof.unverifiedReason)" else empty end),
          "  settings:",
          ($prof.env | to_entries | sort_by(.key)[] | "    \(.key)=\(.value)")
    ' "$PROFILES_JSON"
}

emit_effective_config_json() {
    compute_identity
    local export_args runtime_args
    export_args="$(export_args_json)"
    runtime_args="$(runtime_args_json)"
    local core_ready=0 core_path="" manifest_state="missing"
    if [ -f "$PROFILE_MANIFEST" ]; then
        if [ "$(jq -r '.status // ""' "$PROFILE_MANIFEST" 2>/dev/null)" = "ready" ] \
            && [ "$(jq -cS '.identity' "$PROFILE_MANIFEST" 2>/dev/null)" = "$IDENTITY_JSON" ] \
            && [ -d "$(manifest_core_path "$PROFILE_MANIFEST")" ]; then
            core_ready=1
            core_path="$(manifest_core_path "$PROFILE_MANIFEST")"
            manifest_state="ready"
        else
            manifest_state="stale"
        fi
    fi
    jq -n \
        --arg backend hyperflare \
        --arg profile "$PROFILE" \
        --arg container_name "$CONTAINER_NAME" \
        --arg host_port "$HOST_PORT" \
        --arg host_bind_address "$HOST_BIND_ADDRESS" \
        --arg model_host_path "$MODEL_HOST_PATH" \
        --arg model_hf_repo "$MODEL_HF_REPO" \
        --arg assistant_host_path "$ASSISTANT_HOST_PATH" \
        --arg assistant_hf_repo "$ASSISTANT_HF_REPO" \
        --arg served_model_name "$SERVED_MODEL_NAME" \
        --arg docker_image "$RUNTIME_IMAGE" \
        --arg export_image "$EXPORT_IMAGE" \
        --arg runtime_image "$RUNTIME_IMAGE" \
        --arg image_tag "$IMAGE_TAG" \
        --arg context "$CONTEXT" \
        --arg kv_cache_limit "$(effective_kv_cache_limit)" \
        --arg kv_cache_limit_profile "$KV_CACHE_LIMIT" \
        --arg context_flag_enforced "$(effective_context_flag)" \
        --arg serve_context "$SERVE_CONTEXT" \
        --arg max_num_seqs "$MAX_CONCURRENCY" \
        --arg max_concurrency "$MAX_CONCURRENCY" \
        --arg kv_cache_dtype "$KV_CACHE_DTYPE" \
        --arg drafter "$DRAFTER" \
        --arg drafter_mode "$DRAFTER" \
        --arg draft_tokens "$DRAFT_TOKENS" \
        --arg speculative_graph_budget "$GRAPH_BUDGET" \
        --arg adaptive_verification "$ADAPTIVE_VERIFICATION" \
        --arg export_mode "$EXPORT_MODE" \
        --arg quantization "$QUANTIZATION" \
        --arg gpu "$GPU" \
        --arg gpu_architecture "$GPU_ARCH" \
        --arg recipe_repo "$RECIPE_REPO" \
        --arg recipe_branch "$RECIPE_BRANCH" \
        --arg recipe_revision "$RECIPE_REVISION" \
        --arg runtime_repo "$RUNTIME_REPO" \
        --arg runtime_revision "$RUNTIME_REVISION" \
        --arg cuda_devel_image "$CUDA_DEVEL_IMAGE" \
        --arg cuda_runtime_image "$CUDA_RUNTIME_IMAGE" \
        --arg torch_cuda_arch_list "$TORCH_CUDA_ARCH_LIST" \
        --arg cache_dir_host "$CACHE_DIR" \
        --arg storage_dir "$STORAGE_DIR" \
        --arg cores_dir "$CORES_DIR" \
        --arg manifests_dir "$MANIFESTS_DIR" \
        --arg logs_dir "$LOGS_DIR" \
        --arg core_key "$CORE_KEY" \
        --arg core_path "$core_path" \
        --arg core_ready "$core_ready" \
        --arg manifest_path "$PROFILE_MANIFEST" \
        --arg manifest_state "$manifest_state" \
        --argjson export_args "$export_args" \
        --argjson runtime_args "$runtime_args" \
        '{backend: $backend, profile: $profile, container_name: $container_name,
          host_port: $host_port, host_bind_address: $host_bind_address,
          model_host_path: $model_host_path, model_hf_repo: $model_hf_repo,
          assistant_host_path: $assistant_host_path, assistant_hf_repo: $assistant_hf_repo,
          served_model_name: $served_model_name, docker_image: $docker_image,
          export_image: $export_image, runtime_image: $runtime_image, image_tag: $image_tag,
          max_model_len: null, context: $context,
          context_limit_enforced: "0", context_flag_enforced: $context_flag_enforced,
          kv_cache_limit: $kv_cache_limit,
          kv_cache_limit_profile: $kv_cache_limit_profile,
          kv_cache_limit_enforced: (if $kv_cache_limit == "0" then "0" else "1" end),
          serve_context: $serve_context,
          max_num_seqs: $max_num_seqs, max_concurrency: $max_concurrency,
          kv_cache_dtype: $kv_cache_dtype, drafter: $drafter, drafter_mode: $drafter_mode,
          draft_tokens: $draft_tokens, speculative_graph_budget: $speculative_graph_budget,
          adaptive_verification: $adaptive_verification, export_mode: $export_mode,
          quantization: $quantization, gpu: $gpu, gpu_architecture: $gpu_architecture,
          recipe_repo: $recipe_repo, recipe_branch: $recipe_branch, recipe_revision: $recipe_revision,
          runtime_repo: $runtime_repo, runtime_revision: $runtime_revision,
          cuda_devel_image: $cuda_devel_image, cuda_runtime_image: $cuda_runtime_image,
          torch_cuda_arch_list: $torch_cuda_arch_list,
          enable_cache: "1", cache_dir_host: $cache_dir_host, storage_dir: $storage_dir,
          cores_dir: $cores_dir, manifests_dir: $manifests_dir, logs_dir: $logs_dir,
          core_key: $core_key, core_path: $core_path, core_ready: $core_ready,
          manifest_path: $manifest_path, manifest_state: $manifest_state,
          export_args: $export_args, runtime_args: $runtime_args}'
}

# --- Argument parsing / dispatch ---------------------------------------------
parse_common_args() {
    local -a positionals=()
    while [ $# -gt 0 ]; do
        case "$1" in
            --force)
                FORCE_FLAG=1
                shift
                ;;
            --all)
                BUILD_ALL=1
                shift
                ;;
            --dry-run)
                DRY_RUN=1
                shift
                ;;
            --)
                shift
                while [ $# -gt 0 ]; do
                    positionals+=("$1")
                    shift
                done
                ;;
            -*)
                die "unknown option: $1"
                ;;
            *)
                positionals+=("$1")
                shift
                ;;
        esac
    done
    if [ "${#positionals[@]}" -gt 0 ] && [ -z "$ARG_PROFILE" ]; then
        ARG_PROFILE="${positionals[0]}"
        positionals=("${positionals[@]:1}")
    fi
    if [ "${#positionals[@]}" -gt 0 ]; then
        if [[ "${positionals[0]}" =~ ^[0-9]+$ ]]; then
            ARG_PORT="${positionals[0]}"
            positionals=("${positionals[@]:1}")
        else
            die "unexpected argument: ${positionals[0]}"
        fi
    fi
    if [ "${#positionals[@]}" -gt 0 ]; then
        die "unexpected argument: ${positionals[0]}"
    fi
}

main() {
    if [ $# -gt 0 ]; then
        case "$1" in
            -h | --help | help)
                usage
                exit 0
                ;;
        esac
    fi

    # Flag-style inspection interface (compatible with benchmark tooling).
    if [ $# -gt 0 ]; then
        case "$1" in
            --list-profiles)
                [ $# -eq 1 ] || die "--list-profiles takes no arguments"
                set_profile_and_validate
                resolve_settings
                cmd_list_profiles
                exit 0
                ;;
            --show-profile)
                [ $# -eq 2 ] || die "--show-profile requires a profile name"
                cmd_show_profile "$2"
                exit 0
                ;;
            --dump-profiles-json)
                [ $# -eq 1 ] || die "--dump-profiles-json takes no arguments"
                cat "$PROFILES_JSON"
                exit 0
                ;;
            --effective-config-json)
                [ $# -eq 1 ] || die "--effective-config-json takes no arguments"
                set_profile_and_validate
                resolve_settings
                emit_effective_config_json
                exit 0
                ;;
            --dry-run)
                [ $# -eq 1 ] || die "--dry-run takes no profile argument; use HYPERFLARE_PROFILE"
                DRY_RUN=1
                set_profile_and_validate
                resolve_settings
                check_profile_guards
                cmd_run
                exit 0
                ;;
        esac
    fi

    if [ $# -eq 0 ]; then
        usage >&2
        exit 2
    fi

    CMD="$1"
    shift
    case "$CMD" in
        list-profiles)
            [ $# -eq 0 ] || die "list-profiles takes no arguments"
            cmd_list_profiles
            return 0
            ;;
        show-profile)
            [ $# -eq 1 ] || die "show-profile requires a profile name"
            cmd_show_profile "$1"
            return 0
            ;;
        build-images)
            parse_common_args "$@"
            if [ "${HYPERFLARE_BUILD_CHILD:-0}" != "1" ] \
                && { [ "$BUILD_ALL" = "1" ] || { [ -z "$ARG_PROFILE" ] && [ -z "${HYPERFLARE_PROFILE:-}" ] && [ "$DRY_RUN" != "1" ]; }; }; then
                build_all_images
                return 0
            fi
            PROFILE="${ARG_PROFILE:-${HYPERFLARE_PROFILE:-$DEFAULT_PROFILE}}"
            set_profile_and_validate
            resolve_settings
            ;;
        download | export | serve | run | status | dry-run)
            parse_common_args "$@"
            if [ "$CMD" = "dry-run" ]; then
                DRY_RUN=1
            fi
            PROFILE="${ARG_PROFILE:-${HYPERFLARE_PROFILE:-$DEFAULT_PROFILE}}"
            set_profile_and_validate
            resolve_settings
            ;;
        *)
            die "unknown command: $CMD (see 'hyperflare --help')"
            ;;
    esac

    case "$CMD" in
        build-images)
            cmd_build_images
            ;;
        download)
            ensure_downloads
            ;;
        export)
            check_profile_guards
            if [ "${HYPERFLARE_FORCE_EXPORT:-0}" = "1" ]; then
                FORCE_FLAG=1
            fi
            cmd_export "$FORCE_FLAG"
            ;;
        serve)
            check_profile_guards
            cmd_serve
            ;;
        run | dry-run)
            cmd_run
            ;;
        status)
            cmd_status
            ;;
    esac
}

main "$@"
