# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `mysbx-tmux-entry` — the INTERACTIVE payload of a
# `multiplexer = "tmux"` mysbx sandbox (../docs/design/config.md D17,
# ../docs/design/cli.md D11).
#
# The plain-tmux sibling of ./workmux-entry.nix: same session, same
# private socket, same pinned pane shell — without the workmux sidebar
# and dashboard bootstrap. It is what a repository selects when it
# wants panes and windows but not the agent-worktree workflow.
#
# mysbx execs this script instead of the payload shell (it is pinned
# into the wrapper as `MYSBX_MUX_ENTRY_TMUX`, see ./mysbx.nix).
# Everything it needs is in its own closure — it does not rely on the
# sandbox `PATH` (`MYSBX_TOOLS_PATH`), which a host may narrow.
{
  lib,
  writeShellApplication,
  coreutils,
  bashInteractive,
  # The interactive payload shell of the sandbox (../default.nix
  # `shell.path`, bd myconfig-l44): the HOST's shell, so a pane
  # lands in the same shell as the host and the payload. `null`
  # keeps this entry's own bash.
  payloadShell ? null,
  tmux,
}:
let
  muxLib = import ./mux-entry-lib.nix { inherit lib; };
in
writeShellApplication {
  name = "mysbx-tmux-entry";
  runtimeInputs = [
    tmux
    coreutils
    bashInteractive
  ];
  text = ''
    ${muxLib.requireSocketDir "mysbx-tmux-entry"}
    ${muxLib.sessionName "mysbx"}
    ${muxLib.pinShell (if payloadShell != null then payloadShell else lib.getExe bashInteractive)}

    socket="$socket_dir/socket"

    # Pin the private socket for every tmux call in this script.
    tmux() { command tmux -S "$socket" "$@"; }

    ${muxLib.foregroundSignals ''
      mux_srv_pid="$(tmux display-message -p '#{pid}' 2>/dev/null || true)"
      if [ -n "$mux_srv_pid" ] && kill -0 "$mux_srv_pid" 2>/dev/null; then
          stop_mux_pid "$mux_srv_pid"
      else
          tmux kill-server 2>/dev/null || true
      fi
    ''}

    # Create the session detached if it does not exist yet. This MUST be
    # a single tmux invocation: tmux defaults to `exit-empty on`, so a
    # server started with no sessions exits again immediately, and a
    # `set-option` in a second process would fail with "no server
    # running" — leaving the default-shell unpinned and every pane
    # dead. Same reasoning (and the same fix) as ./workmux-entry.nix.
    #
    # The trailing `:` forces session resolution: tmux splits a target at
    # the first `.` — a repo basename containing one would otherwise be
    # parsed as window.pane, and every `=$session` lookup would fail.
    if ! tmux has-session -t "=$session:" 2>/dev/null; then
      # This entry starts the server itself only when no LIVE server
      # answers on the socket (a stale socket file left by a killed
      # server proves nothing — detach.md F1); a pre-existing live
      # server is never killed.
      if ! tmux display-message -p '#{pid}' >/dev/null 2>&1; then
        mux_server_spawned=1
      fi
      tmux \
        set-option -g default-shell "$shell" \; \
        set-option -g default-command "$shell" \; \
        new-session -d -s "$session"
    fi

    # In a detached run (`MYSBX_DETACHABLE=1`, detach.md B7) the gate
    # loops instead of exec'ing the client, so a `prefix d` inside the
    # session does not end the sandbox. Without the variable the gate
    # runs the client as a child and, when this entry started the
    # server, tears it down on exit or TERM/INT/HUP (detach.md F1).
    # The foreground client spells `tmux -S "$socket"` because the
    # subshell drops the `tmux()` function before exec'ing.
    ${muxLib.detachableLoop {
      attach = ''tmux attach-session -t "=$session:"'';
      foregroundAttach = ''tmux -S "$socket" attach-session -t "=$session:"'';
      attach_fn = "tmux";
      alive = ''tmux has-session -t "=$session:"'';
    }}
  '';

  meta = {
    description = "Interactive payload of a tmux-multiplexer mysbx sandbox";
    mainProgram = "mysbx-tmux-entry";
    platforms = lib.platforms.linux;
  };
}
