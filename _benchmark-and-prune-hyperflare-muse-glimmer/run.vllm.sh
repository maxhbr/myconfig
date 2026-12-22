#!/usr/bin/env bash
# vLLM backend of the runbook for
# doc/TODOs/benchmark-and-prune-hyperflare-muse-glimmer.md: builds the
# benchmark-muse runner (plus the Muse-Glimmer launcher it drives), checks
# the ports and runs the vLLM comparison benchmarks (V0 baseline, V1
# dflash-15, V2 dflash-hybrid). The hyperflare pipeline lives in
# run.hyperflare.sh.
#
# Run on the RTX 5090 host `thing` as mhuber:
#   ./run.vllm.sh                     # build + port check + benchmarks
#   ./run.vllm.sh --dry-run           # inspection only
#   ./run.vllm.sh --skip-build        # tools already built
#   ./run.vllm.sh --only-step 10-benchmarks
#   ./run.vllm.sh --suite standard    # default; also: quick | extended | agentic
#
# The vLLM profiles inherit museGlimmerBase with gpuMemoryUtilization=1.0
# (extensible KV cache; bd myconfig-ro2v) — after a host rebuild these
# runs must start successfully again.
#
# Logs:
#   $BENCH_LOG_DIR/run.vllm.sh.<timestamp>.log           (combined run log,
#     default ~/benchmarks/muse-glimmer, so the results tree always has
#     its matching run log; plus a run.vllm.sh.latest.log symlink;
#     override with BENCH_LOG_DIR)
#   logs/vllm-<step>.log                              (per-step log)
#   timings.vllm.tsv                                   (step, seconds)
set -euo pipefail

# shellcheck disable=SC2034  # used inside run.common.sh
RUN_KIND="vllm"
# shellcheck source=/dev/null  # SC1091 cannot resolve the dynamic path; run.common.sh is checked standalone
source "$(dirname "$(readlink -f "$0")")/run.common.sh"

usage_argparse "$@"
setup_run_log

# --- vllm step bodies ---------------------------------------------------------
step_host_build() {
    if [ "${DRY_RUN:-0}" = 1 ]; then
        log "dry-run: would build benchmark-muse and the Muse-Glimmer launcher"
        log "  with ./build-pkg-for-host.sh against the public flake's"
        log "  test-$HOST key"
        # cheap eval-only sanity check that the host config still evaluates
        (cd "$REPO_ROOT" && nix eval --raw \
            .#nixosConfigurations.test-"$HOST".config.system.build.toplevel.drvPath)
        return 0
    fi
    # Build the runner and the launcher fresh from the working tree; this
    # picks up uncommitted module edits (e.g. profile changes in
    # docker.vllm.cuda.nix). The launcher is passed to benchmark-muse via
    # --launcher so the installed (possibly stale) one is not used — a run
    # against the installed launcher silently benchmarks the old config.
    local out
    out="$(build_pkg benchmark-muse)"
    export VLLM_BM_BIN="$out/bin/benchmark-muse"
    export_step_var VLLM_BM_BIN "$VLLM_BM_BIN"
    log "built benchmark-muse: $VLLM_BM_BIN"
    out="$(build_pkg vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4)"
    VLLM_LAUNCHER="$out/bin/vllm-dockerized-Muse-Glimmer-1.5-30B-NVFP4"
    export_step_var VLLM_LAUNCHER "$VLLM_LAUNCHER"
    log "built launcher: $VLLM_LAUNCHER"
    "$VLLM_LAUNCHER" --effective-config-json >/dev/null
}

step_benchmarks() {
    [ -n "${VLLM_BM_BIN:-}" ] || die "benchmark-muse not found; run the build step first"
    local -a dry=()
    [ "${DRY_RUN:-0}" = 1 ] && dry=("--dry-run")
    local -a launcher_args=()
    [ -n "${VLLM_LAUNCHER:-}" ] && launcher_args=("--launcher" "$VLLM_LAUNCHER")
    # V0 baseline (retired reference), V1 dflash-15 (production default),
    # V2 dflash-hybrid, practical profiles (coding, long-context).
    # balanced and the dflash-hybrid-2seq probe were dropped after
    # measuring (2026-12-22, ~/benchmarks/muse-glimmer/vllm/): balanced
    # was identical to baseline (prefix caching is the engine default),
    # the 2seq probe was dominated by dflash-hybrid. A failed candidate
    # is a recorded result (startup-failed, ...); only a runner crash
    # fails the step. "${dry[@]}" (not ${dry[@]:-}, which injects an
    # empty-string argument when the array is empty and makes argparse
    # fail).
    "$VLLM_BM_BIN" "${dry[@]}" "${launcher_args[@]}" \
        --profiles baseline,dflash-15,dflash-hybrid,coding,long-context \
        --suite "$SUITE"
}

# --- assemble the step list ---------------------------------------------------
[ -n "$ONLY_STEP" ] && STEPS+=("$ONLY_STEP")
if [ -z "$ONLY_STEP" ]; then
    [ "$SKIP_BUILD" = 1 ] || STEPS+=(01-host-build)
    STEPS+=(03-port-check)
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
            03-port-check) run_step "$step" step_port_check ;;
            10-benchmarks) run_step "$step" step_benchmarks ;;
            *) die "unknown step: $step (use one of: 01-host-build 03-port-check 10-benchmarks)" ;;
        esac
    done
else
    log "no steps selected (all skipped)"
fi

finish_run
