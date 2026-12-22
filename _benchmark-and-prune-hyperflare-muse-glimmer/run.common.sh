# shellcheck shell=bash
# shellcheck disable=SC2034  # globals are consumed by the sourcing script
# Shared scaffolding for run.hyperflare.sh and run.vllm.sh. Sourced, not
# executed: provides repo/log setup, argument parsing, tool resolution,
# per-step runner with wall-clock timings, and the small step bodies the
# two backends have in common (port check, package build).
#
# The sourcing script must set RUN_KIND (short backend label used in log
# messages and log file names) before sourcing this file, and defines its
# own step bodies + assemble_steps() + main().

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
RUN_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
HOST="thing"
BENCH_LOG_DIR="${BENCH_LOG_DIR:-$HOME/benchmarks/muse-glimmer}"
SUITE="standard"
SKIP_BUILD=0
SKIP_BENCHMARKS=0
SKIP_PREFLIGHT=0
ONLY_STEP=""
STEPS=()

log() { echo "[$RUN_KIND-run] $*"; }
die() {
    echo "[$RUN_KIND-run] error: $*" >&2
    exit 1
}

usage_argparse() {
    while [ $# -gt 0 ]; do
        case "$1" in
            --dry-run) DRY_RUN=1 ;;
            --skip-build) SKIP_BUILD=1 ;;
            --skip-preflight) SKIP_PREFLIGHT=1 ;;
            --skip-benchmarks) SKIP_BENCHMARKS=1 ;;
            --only-step)
                shift
                [ $# -gt 0 ] || die "--only-step requires a step name"
                ONLY_STEP="$1"
                ;;
            --suite)
                shift
                [ $# -gt 0 ] || die "--suite requires a suite name"
                SUITE="$1"
                ;;
            *) die "unknown argument: $1" ;;
        esac
        shift
    done
}

# --- run log under the benchmark results root (one file per run +
# latest symlink), so a results tree always has its matching run log.
# ------------------------------------------------------------------------------
setup_run_log() {
    mkdir -p "$BENCH_LOG_DIR" "$RUN_DIR/logs"
    RUN_TS="$(date +%H%M%S)"
    RUN_LOG="$BENCH_LOG_DIR/run.$RUN_KIND.sh.$(date +%Y%m%d)-$RUN_TS.log"
    ln -sfn "$(basename "$RUN_LOG")" "$BENCH_LOG_DIR/run.$RUN_KIND.sh.latest.log"
    exec > >(tee "$RUN_LOG") 2>&1
    log "run log: $RUN_LOG"
}

# --- resolve the hyperflare / benchmark tools -------------------------------
# Preferred: build the needed package(s) fresh from the working tree with
# ./build-pkg-for-host.sh (public-flake home.packages evaluation, no host
# rebuild needed). Fallbacks: already-installed tools on PATH, then the
# last built system out-link, so --dry-run and --skip-build work too.
HF_BIN=""
BM_BIN=""
VLLM_BM_BIN=""
PKG_BUILDER="$REPO_ROOT/build-pkg-for-host.sh"

build_pkg() {
    local pkg="$1"
    [ -x "$PKG_BUILDER" ] || die "build-pkg-for-host.sh not found: $PKG_BUILDER"
    "$PKG_BUILDER" "$pkg" "$HOST" | tail -n1
}

resolve_tools() {
    local out_link="$REPO_ROOT/../_results/result.$HOST"
    HF_BIN="${HYPERFLARE_BIN:-$(command -v hyperflare || true)}"
    BM_BIN="${BENCHMARK_HYPERFLARE_BIN:-$(command -v benchmark-hyperflare || true)}"
    VLLM_BM_BIN="${BENCHMARK_MUSE_BIN:-$(command -v benchmark-muse || true)}"
    if [ -z "$HF_BIN" ] && [ -x "$out_link/sw/bin/hyperflare" ]; then
        HF_BIN="$out_link/sw/bin/hyperflare"
    fi
    if [ -z "$BM_BIN" ] && [ -x "$out_link/sw/bin/benchmark-hyperflare" ]; then
        BM_BIN="$out_link/sw/bin/benchmark-hyperflare"
    fi
    if [ -z "$VLLM_BM_BIN" ] && [ -x "$out_link/sw/bin/benchmark-muse" ]; then
        VLLM_BM_BIN="$out_link/sw/bin/benchmark-muse"
    fi
    # benchmark-muse locates launchers with shutil.which, so when the tools
    # are not on PATH, put the resolved bin dir on PATH too.
    if [ -n "$VLLM_BM_BIN" ] && ! command -v benchmark-muse >/dev/null 2>&1; then
        local bindir
        bindir="$(dirname "$VLLM_BM_BIN")"
        export PATH="$bindir:$PATH"
    fi
}

# --- per-step runner: log + wall-clock timing --------------------------------
TIMINGS="$RUN_DIR/timings.$RUN_KIND.tsv"
[ -f "$TIMINGS" ] || printf 'step\tseconds\n' >"$TIMINGS"

COMPLETED_STEPS=()

# Steps run in a subshell (for errexit isolation), so exports inside them
# do not reach this shell. Steps hand tool variables back through
# $STEP_ENV instead; run_step sources it after a successful step.
STEP_ENV="$RUN_DIR/.step-env.$RUN_KIND"

# Usage inside a step body: export_step_var NAME value
export_step_var() {
    printf 'export %s=%q\n' "$1" "$2" >>"$STEP_ENV"
}

run_step() {
    local name="$1"
    shift
    local log_file="$RUN_DIR/logs/$RUN_KIND-${name}.log"
    local start_s start_ms end_ms rc
    log "=== step $name ==="
    rm -f "$STEP_ENV"
    start_s=$(date +%s)
    start_ms=$(date +%s%3N)
    set +e
    (
        set -e
        "$@"
    ) 2>&1 | tee "$log_file"
    rc=${PIPESTATUS[0]}
    set -e
    end_ms=$(date +%s%3N)
    printf '%s\t%d.%03d\n' "$name" "$((end_ms / 1000 - start_s))" \
        "$(((end_ms - start_ms) % 1000))" | tee -a "$TIMINGS"
    if [ "$rc" -ne 0 ]; then
        log "step $name FAILED (exit $rc), see $log_file"
        log "per-step logs: $RUN_DIR/logs/"
        log "aborting: later steps depend on this one"
        exit 1
    fi
    # pick up tool variables the step exported via export_step_var
    # shellcheck source=/dev/null
    [ -f "$STEP_ENV" ] && source "$STEP_ENV"
    COMPLETED_STEPS+=("$name")
    rm -f "$STEP_ENV"
    return 0
}

# --- common step bodies ------------------------------------------------------
step_port_check() {
    local port
    for port in 22545 22546 22547 22549 22550; do
        if (echo >/dev/tcp/127.0.0.1/"$port") 2>/dev/null; then
            log "warning: port $port is in use; benchmark-muse refuses to run"
            log "  while production/benchmark ports are occupied — stop the holder first:"
            log "  podman ps --format '{{.Names}}' | grep -E 'vllm-|ninfer-|sglang-|hyperflare-|benchmark-'"
        else
            log "port $port: free"
        fi
    done
}

# Report which of the requested tools resolved. Arguments: tool descriptions
# as "VAR:description" pairs; a missing tool only warns when its build step
# is not part of this run (the step itself dies with a precise message).
report_tools() {
    resolve_tools
    if [ -n "$HF_BIN" ]; then
        log "hyperflare: $HF_BIN"
    else
        log "hyperflare: not found (will fail unless 01-host-build runs first)"
    fi
    if [ -n "$BM_BIN" ]; then
        log "benchmark-hyperflare: $BM_BIN"
    else
        log "benchmark-hyperflare: not found (will fail unless 01-host-build runs first)"
    fi
    if [ -n "${VLLM_BM_BIN:-}" ]; then
        log "benchmark-muse: $VLLM_BM_BIN"
    fi
}

finish_run() {
    log "completed steps: ${COMPLETED_STEPS[*]:-none}"
    log "timings: $TIMINGS"
    log "benchmark results: ~/benchmarks/muse-glimmer/<backend>/<timestamp>/"
    log "run log: $RUN_LOG"
    log "all steps completed"
}
