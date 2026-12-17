# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `mysbx-aoe-entry` — the INTERACTIVE payload of a
# `multiplexer = "aoe"` mysbx sandbox (../docs/design/config.md D17,
# ../docs/design/cli.md D11).
#
# Agent of Empires (`aoe`) is a tmux-based terminal session manager for
# AI coding agents; the host installation lives in
# ../../modules/myconfig.ai.dev/programs/programs.agent-of-empires/. Because it drives tmux, the
# `TMUX_TMPDIR` the argv builder exports is what keeps its server on
# the private, in-sandbox socket (D16/D17) — the same mechanism as for
# plain tmux and workmux, and the reason `aoe` needed no per-tool
# isolation work of its own.
#
# `aoe` creates its own state lazily on first run, under the sandbox
# `HOME` (`/mysbx-home`, a tmpfs — D14): per sandbox and per run, unless
# a repository declares a `state-dirs` entry for it (D15).
#
# Worktree placement follows the workmux convention
# (`<repo>__worktrees/<branch>`): `[worktree] path_template` is set to
# an ABSOLUTE path computed from the repo root at start time, written
# into a marked block of `aoe`'s global `config.toml`; a user-owned
# `[worktree]` table (persisted via `state-dirs`) is left alone.
{
  lib,
  writeShellApplication,
  coreutils,
  gnused,
  gnugrep,
  bashInteractive,
  # The interactive payload shell of the sandbox (../default.nix
  # `shell.path`, bd myconfig-l44): the HOST's shell, so a pane
  # lands in the same shell as the host and the payload. `null`
  # keeps this entry's own bash.
  payloadShell ? null,
  tmux,
  # The agent-of-empires package that runs inside the sandbox
  # (`myconfig.ai.dev.mysbx.aoe.package`, normally
  # `myconfig.ai.dev.agent-of-empires.package`).
  aoe,
}:
let
  muxLib = import ./mux-entry-lib.nix { inherit lib; };
in
writeShellApplication {
  name = "mysbx-aoe-entry";
  runtimeInputs = [
    aoe
    tmux
    coreutils
    gnused
    gnugrep
    bashInteractive
  ];
  text = ''
    ${muxLib.requireSocketDir "mysbx-aoe-entry"}
    ${muxLib.pinShell (if payloadShell != null then payloadShell else lib.getExe bashInteractive)}

    ${muxLib.worktreesSibling "mysbx-aoe-entry"}

    config_base="''${XDG_CONFIG_HOME:-}"
    case $config_base in
        /*) ;;
        *) config_base="$HOME/.config" ;;
    esac
    aoe_config="$config_base/agent-of-empires/config.toml"
    begin_marker="# BEGIN mysbx-aoe-entry"
    end_marker="# END mysbx-aoe-entry"
    mkdir -p "$(dirname "$aoe_config")"
    touch "$aoe_config"
    stripped="$(sed "/^$begin_marker\$/,/^$end_marker\$/d" "$aoe_config")"
    case $worktrees in
        *[[:cntrl:]]*)
            echo "mysbx-aoe-entry: repository path contains control characters:" >&2
            echo "mysbx-aoe-entry: $worktrees — aoe keeps its worktree default" >&2
            printf '%s\n' "$stripped" >"$aoe_config"
            ;;
        *)
            if printf '%s\n' "$stripped" | grep -q '^[[:space:]]*\[worktree\]'; then
                echo "mysbx-aoe-entry: $aoe_config has its own [worktree] table; not overriding it" >&2
                printf '%s\n' "$stripped" >"$aoe_config"
            else
                template="$worktrees/{branch}"
                template="''${template//\\/\\\\}"
                template="''${template//\"/\\\"}"
                {
                    [ -n "$stripped" ] && printf '%s\n' "$stripped"
                    printf '%s\n' "$begin_marker"
                    printf '[worktree]\npath_template = "%s"\n' "$template"
                    printf '%s\n' "$end_marker"
                } >"$aoe_config"
            fi
            ;;
    esac

    # Liveness for the gate below (detach.md B7): aoe's `[tmux]`
    # `socket_name` config (and `AOE_TMUX_SOCKET`) can move its server
    # onto a NAMED socket, so probing only tmux's own `default`
    # socket would report a running sandbox dead — quitting the aoe
    # TUI would end it while agents still run. The probe therefore
    # asks EVERY socket under the per-user tmux dir: tmux keeps its
    # default socket there too (`tmux-<uid>/default`), and a socket
    # file whose server died answers `ls` with an error, so only a
    # live server counts. The glob includes dot-prefixed names — a
    # bare `socket_name` may start with a dot (aoe rejects only
    # path separators), and default globbing would skip it — so it
    # runs with `dotglob` (and `nullglob`, an empty dir matches
    # nothing), both scoped to the probe by the subshell.
    aoe_alive() (
        shopt -s dotglob nullglob
        found=0
        for sock in "''${TMUX_TMPDIR:-/tmp}/tmux-$(id -u)"/*; do
            if [ -S "$sock" ] && tmux -S "$sock" ls >/dev/null 2>&1; then
                found=1
            fi
        done
        [ "$found" = 1 ]
    )

    # Teardown of the tmux server(s) THIS entry started (detach.md F1).
    # aoe may run its server on a configured socket name (see
    # aoe_alive), and a pre-existing server must survive. Record which
    # sockets had a LIVE server before the entry started anything (a
    # stale socket file left by a killed server proves nothing), then
    # kill only live servers on socket paths that had none.
    mux_preexisting_sockets=""
    aoe_snapshot_sockets() (
        shopt -s dotglob nullglob
        for sock in "''${TMUX_TMPDIR:-/tmp}/tmux-$(id -u)"/*; do
            [ -S "$sock" ] || continue
            tmux -S "$sock" display-message -p '#{pid}' >/dev/null 2>&1 \
                && printf '%s\n' "$sock"
        done
        :
    )
    aoe_teardown() (
        shopt -s dotglob nullglob
        for sock in "''${TMUX_TMPDIR:-/tmp}/tmux-$(id -u)"/*; do
            [ -S "$sock" ] || continue
            case "$mux_preexisting_sockets" in
                *"$sock"*) continue ;;
            esac
            srv_pid="$(tmux -S "$sock" display-message -p '#{pid}' 2>/dev/null || true)"
            if [ -n "$srv_pid" ] && kill -0 "$srv_pid" 2>/dev/null; then
                stop_mux_pid "$srv_pid"
            else
                tmux -S "$sock" kill-server 2>/dev/null || true
            fi
        done
    )

    # Record whether this entry starts aoe's tmux server for the
    # foreground teardown (detach.md F1): a pre-existing server is
    # never killed.
    ${muxLib.foregroundSignals "aoe_teardown"}
    mux_preexisting_sockets="$(aoe_snapshot_sockets)"
    if ! aoe_alive; then
        mux_server_spawned=1
    fi

    # In a foreground run the gate runs the client as a child, traps
    # TERM/INT/HUP, and when this entry started aoe's tmux server tears
    # it down on exit or signal (detach.md F1). In a detached run
    # (`MYSBX_DETACHABLE=1`, detach.md B7) the gate loops instead, so
    # quitting the aoe TUI does not end the sandbox; aoe is re-run to
    # reattach. That a re-run of aoe reattaches to its server is the
    # bead's manual acceptance (bd myconfig-7ioq.6).
    ${muxLib.detachableLoop {
      attach = ''aoe "$@"'';
      alive = "aoe_alive";
    }}
  '';

  meta = {
    description = "Interactive payload of an agent-of-empires mysbx sandbox";
    mainProgram = "mysbx-aoe-entry";
    platforms = lib.platforms.linux;
  };
}
