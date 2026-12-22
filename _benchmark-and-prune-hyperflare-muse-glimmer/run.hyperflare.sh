#!/usr/bin/env bash
# Hyperflare backend of the runbook for
# doc/TODOs/benchmark-and-prune-hyperflare-muse-glimmer.md: builds the
# hyperflare tooling, runs the preflight (image build, checkpoint
# download, runtime core export) and the hyperflare benchmark sequence.
# The vLLM comparison runs live in run.vllm.sh.
#
# Run on the RTX 5090 host `thing` as mhuber:
#   ./run.hyperflare.sh                    # full pipeline
#   ./run.hyperflare.sh --dry-run           # inspection only
#   ./run.hyperflare.sh --skip-build        # tools already built
#   ./run.hyperflare.sh --only-step 05-build-images
#   ./run.hyperflare.sh --suite standard    # default; also: quick | extended | agentic
#
# Guards: HF2/HF3 (unverified MXFP8 drafter) and HF4/HF5 (experimental
# native NVFP4) are skipped unless the operator exports
# HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1 (+ HYPERFLARE_EXPORT_EXTRA_ARGS_JSON)
# or HYPERFLARE_ALLOW_EXPERIMENTAL=1 respectively; the launcher itself
# enforces this (exit 3), we just record the skip.
#
# Steps:
#   01-host-build         build hyperflare/hyperflare-build-images/
#                         benchmark-hyperflare (+ benchmark-muse for
#                         mixed comparisons) via build-pkg-for-host.sh
#   02-preflight-inspect  list/show profiles, launcher --dry-run
#   03-port-check         production/benchmark ports must be free
#   05-build-images       hyperflare build-images --all
#   06a-download          checkpoints for exl3-plain, exl3-dflash-nvfp4
#   06b-export            runtime core export per profile (+ timing, du)
#   10-benchmarks         benchmark-hyperflare: HF0, HF1, guarded HF2–HF5,
#                         --group hyperflare
#
# Logs:
#   $BENCH_LOG_DIR/run.hyperflare.sh.<timestamp>.log      (combined run log,
#     default ~/benchmarks/muse-glimmer, so the results tree always has
#     its matching run log; plus a run.hyperflare.sh.latest.log symlink;
#     override with BENCH_LOG_DIR)
#   logs/hyperflare-<step>.log                           (per-step log)
#   timings.hyperflare.tsv                               (step, seconds)
set -euo pipefail

RUN_KIND="hyperflare"
# shellcheck source=/dev/null  # SC1091 cannot resolve the dynamic path; run.common.sh is checked standalone
source "$(dirname "$(readlink -f "$0")")/run.common.sh"

usage_argparse "$@"
setup_run_log

# --- hyperflare step bodies ---------------------------------------------------
step_host_build() {
    if [ "${DRY_RUN:-0}" = 1 ]; then
        log "dry-run: would build the per-host packages with ./build-pkg-for-host.sh"
        log "  (hyperflare, hyperflare-build-images, benchmark-hyperflare,"
        log "   benchmark-muse) against the public flake's test-$HOST key —"
        log "   no priv flake, no system rebuild"
        # cheap eval-only sanity check that the host config still evaluates
        (cd "$REPO_ROOT" && nix eval --raw \
            .#nixosConfigurations.test-"$HOST".config.system.build.toplevel.drvPath)
        return 0
    fi
    # Build each tool fresh from the working tree (build-pkg-for-host.sh
    # evaluates home.packages of the public flake's test-$HOST entry and
    # prints the store path). This picks up uncommitted module edits and
    # needs neither the priv flake nor a system switch.
    local out
    out="$(build_pkg hyperflare)"
    export HF_BIN="$out/bin/hyperflare"
    export_step_var HF_BIN "$HF_BIN"
    log "built hyperflare: $HF_BIN"
    out="$(build_pkg benchmark-hyperflare)"
    export BM_BIN="$out/bin/benchmark-hyperflare"
    export_step_var BM_BIN "$BM_BIN"
    log "built benchmark-hyperflare: $BM_BIN"
    out="$(build_pkg hyperflare-build-images)"
    log "built hyperflare-build-images: $out/bin/hyperflare-build-images"
    out="$(build_pkg benchmark-muse)"
    export VLLM_BM_BIN="$out/bin/benchmark-muse"
    export_step_var VLLM_BM_BIN "$VLLM_BM_BIN"
    log "built benchmark-muse: $VLLM_BM_BIN"
    # a profile launcher as a smoke test that the built binary runs
    "$HF_BIN" list-profiles >/dev/null
}

step_preflight_inspect() {
    [ -n "$HF_BIN" ] || die "hyperflare not found; run the build step first"
    "$HF_BIN" list-profiles
    "$HF_BIN" show-profile exl3-plain
    "$HF_BIN" show-profile exl3-dflash-nvfp4
    HYPERFLARE_PROFILE=exl3-plain "$HF_BIN" --dry-run
}

step_build_images() {
    [ -n "$HF_BIN" ] || die "hyperflare not found; run the build step first"
    if [ "${DRY_RUN:-0}" = 1 ]; then
        "$HF_BIN" build-images --all --dry-run
        return 0
    fi
    "$HF_BIN" build-images --all
    # confirm the CUDA base, uv sync and cargo build stages completed
    grep -E "nvidia/cuda:13.2.0-(devel|runtime)" "$RUN_DIR/logs/$RUN_KIND-05-build-images.log" >/dev/null ||
        log "note: no CUDA base pull lines in log (images may predate this run)"
    grep -q "uv sync" "$RUN_DIR/logs/$RUN_KIND-05-build-images.log" 2>/dev/null ||
        log "note: no 'uv sync' in build log (cache hit or prebuilt image)"
    grep -q "cargo build" "$RUN_DIR/logs/$RUN_KIND-05-build-images.log" 2>/dev/null ||
        log "note: no 'cargo build' in build log (cache hit or prebuilt image)"
}

hf_dry_args() {
    [ "${DRY_RUN:-0}" = 1 ] && printf '%s' '--dry-run'
    return 0
}

step_download() {
    [ -n "$HF_BIN" ] || die "hyperflare not found; run the build step first"
    local p
    for p in exl3-plain exl3-dflash-nvfp4; do
        # shellcheck disable=SC2046
        "$HF_BIN" download $(hf_dry_args) "$p"
    done
}

# export one profile and record export wall time + core disk usage separately
# (the runner keeps export time out of server startup; we record it here for
# the TODO's "record export time + du -sh of each core" checkbox)
export_one() {
    local profile="$1"
    [ -n "$HF_BIN" ] || die "hyperflare not found; run the build step first"
    local start_s start_ms end_ms core
    start_s=$(date +%s)
    start_ms=$(date +%s%3N)
    # shellcheck disable=SC2046
    "$HF_BIN" export $(hf_dry_args) "$profile" || return 1
    end_ms=$(date +%s%3N)
    printf 'export-%s\t%d.%03d\n' "$profile" \
        "$((end_ms / 1000 - start_s))" "$(((end_ms - start_ms) % 1000))" >>"$TIMINGS"
    core="$("$HF_BIN" status "$profile" |
        sed -n 's/.*core (profile): ready (\([^,]*\).*/\1/p')"
    if [ -n "$core" ] && [ -d "$core" ]; then
        du -sh "$core" | tee -a "$RUN_DIR/logs/$RUN_KIND-06-export-$profile.du"
    fi
    "$HF_BIN" status "$profile" | grep -E "core \(profile\)" || true
}

step_export() {
    export_one exl3-plain
    export_one exl3-dflash-nvfp4
}

benchmark_one() {
    local runner="$1"
    shift
    local -a dry=()
    [ "${DRY_RUN:-0}" = 1 ] && dry=("--dry-run")
    # A failed candidate is a recorded result (core-not-exported,
    # startup-failed, ...) and the runner still exits 0; only a runner
    # crash (non-zero exit) fails the step.
    # "${dry[@]}" (not ${dry[@]:-}, which injects an empty-string argument
    # when the array is empty and makes argparse fail).
    # --launcher pins the freshly built hyperflare from 01-host-build: the
    # runner would otherwise resolve the system-installed launcher from
    # PATH, whose defsHash/identity may not match the exported cores.
    "$runner" "${dry[@]}" --launcher "$HF_BIN" "$@"
}

step_benchmarks() {
    [ -n "$BM_BIN" ] || die "benchmark-hyperflare not found; run the build step first"
    benchmark_one "$BM_BIN" --profile exl3-plain --suite "$SUITE"
    benchmark_one "$BM_BIN" --profile exl3-dflash-nvfp4 --suite "$SUITE"
    benchmark_one "$BM_BIN" --profile exl3-dflash-mxfp8 --suite "$SUITE" ||
        log "HF2 skipped (guarded): set HYPERFLARE_ALLOW_UNVERIFIED_DRAFTER=1 + HYPERFLARE_EXPORT_EXTRA_ARGS_JSON after verifying the drafter preparation"
    benchmark_one "$BM_BIN" --profile exl3-dflash-mxfp8-256k --suite extended ||
        log "HF3 skipped (guarded, see HF2)"
    benchmark_one "$BM_BIN" --group hyperflare --suite "$SUITE"
    benchmark_one "$BM_BIN" --profile nvfp4-plain --suite "$SUITE" ||
        log "HF4 skipped (experimental): set HYPERFLARE_ALLOW_EXPERIMENTAL=1 with verified recipe/runtime revisions"
    benchmark_one "$BM_BIN" --profile nvfp4-dflash --suite "$SUITE" ||
        log "HF5 skipped (experimental, see HF4)"
}

# --- assemble the step list ---------------------------------------------------
[ -n "$ONLY_STEP" ] && STEPS+=("$ONLY_STEP")
if [ -z "$ONLY_STEP" ]; then
    [ "$SKIP_BUILD" = 1 ] || STEPS+=(01-host-build)
    if [ "$SKIP_PREFLIGHT" = 0 ]; then
        STEPS+=(
            02-preflight-inspect
            03-port-check
            05-build-images
            06a-download
            06b-export
        )
    fi
    [ "$SKIP_BENCHMARKS" = 1 ] || STEPS+=(10-benchmarks)
fi

log "run dir: $RUN_DIR"
log "combined log: $RUN_LOG"
log "steps: ${STEPS[*]:-(none)}"

report_tools

if [ "${#STEPS[@]}" -gt 0 ]; then
    for step in "${STEPS[@]}"; do
        case "$step" in
            01-host-build) run_step "$step" step_host_build ;;
            02-preflight-inspect) run_step "$step" step_preflight_inspect ;;
            03-port-check) run_step "$step" step_port_check ;;
            05-build-images) run_step "$step" step_build_images ;;
            06a-download) run_step "$step" step_download ;;
            06b-export) run_step "$step" step_export ;;
            10-benchmarks) run_step "$step" step_benchmarks ;;
            *) die "unknown step: $step (use one of: 01-host-build 02-preflight-inspect 03-port-check 05-build-images 06a-download 06b-export 10-benchmarks)" ;;
        esac
    done
else
    log "no steps selected (all skipped)"
fi

finish_run
