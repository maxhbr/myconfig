#!/usr/bin/env bash
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
set -euo pipefail
shopt -s inherit_errexit

INTERVAL=0.5
SETTLE=0.3

RELOAD=0
CLEAR=0
POSTPONE=0
SHELLMODE=0

usage() {
    cat >&2 <<'EOF'
usage: git-entr [-rcps] [--] command [args ...]

Watches for HEAD changes (commit, switch, rebase, reset) and runs a command,
like entr(1) but for git history instead of files.

  -r  reload: kill a persistent child on change and restart it
  -c  clear the screen before running the command
  -p  postpone the first run until HEAD changes once
  -s  run the command via sh -c (one string, `_` is replaced by the new HEAD)
  _   in argv mode: each argument `_` is replaced by the new HEAD hash
EOF
    exit 2
}

while getopts ":rcps" opt; do
    case "$opt" in
        r) RELOAD=1 ;;
        c) CLEAR=1 ;;
        p) POSTPONE=1 ;;
        s) SHELLMODE=1 ;;
        *) usage ;;
    esac
done
shift $((OPTIND - 1))
(($#)) || usage
CMD=("$@")

CHILD=

term_child() {
    [[ -n $CHILD ]] || return 0
    kill -TERM -- "-$CHILD" 2>/dev/null || true
    sleep 0.2
    kill -KILL -- "-$CHILD" 2>/dev/null || true
    wait "$CHILD" 2>/dev/null || true
    CHILD=
}

cleanup() {
    term_child
    exit 130
}
trap cleanup INT TERM

git_tree() { git rev-parse 'HEAD^{tree}'; }
git_head() { git rev-parse HEAD; }

in_progress() {
    local gd
    gd=$(git rev-parse --git-dir)
    [[ -d "$gd/rebase-merge" || -d "$gd/rebase-apply" || -f "$gd/MERGE_HEAD" ]]
}

build_cmd() {
    local head=$1 x
    CMD_ARGS=()
    if ((SHELLMODE)); then
        CMD_ARGS=(sh -c "${CMD[0]//_/$head}")
    else
        for x in "${CMD[@]}"; do
            if [[ $x == "_" ]]; then
                CMD_ARGS+=("$head")
            else
                CMD_ARGS+=("$x")
            fi
        done
    fi
}

run() {
    local head=$1
    build_cmd "$head"
    if ((CLEAR)); then
        clear 2>/dev/null || true
    fi
    if ((RELOAD)); then
        term_child
        setsid "${CMD_ARGS[@]}" </dev/null &
        CHILD=$!
    else
        "${CMD_ARGS[@]}" </dev/null || true
    fi
}

prev_tree=$(git_tree 2>/dev/null) || {
    echo "git-entr: not a git repository (or no HEAD): $(pwd)" >&2; exit 1
}
prev_head=$(git_head)

if ((! POSTPONE)); then
    run "$prev_head"
fi

while sleep "$INTERVAL"; do
    cur=$(git_tree 2>/dev/null) || exit 1
    [[ $cur == "$prev_tree" ]] && continue
    sleep "$SETTLE"
    cur=$(git_tree 2>/dev/null) || exit 1
    cur_head=$(git_head)
    [[ $cur != "$prev_tree" ]] || continue
    in_progress && continue
    prev_tree=$cur
    run "$cur_head"
done
