# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `mysbx-workmux-entry` — the INTERACTIVE payload of a
# `multiplexer = "workmux"` mysbx sandbox (../docs/design/config.md D16,
# generalized by D17, ../docs/design/cli.md D11).
#
# mysbx execs this script instead of the payload shell (it is pinned into
# the wrapper as `MYSBX_MUX_ENTRY_WORKMUX`, see ./mysbx.nix). It runs
# INSIDE the sandbox and boots the workmux tmux session there:
#
#   * on the socket `$TMUX_TMPDIR/socket`, where `TMUX_TMPDIR` is set by
#     the argv builder to `/mysbx-home/.mysbx-tmux` — a path in the
#     sandbox home tmpfs, so the tmux server is reachable from this one
#     sandbox and from nowhere else (D16). The script never picks the
#     path itself: an unset `TMUX_TMPDIR` is a hard error, because
#     tmux's own default (`/tmp/tmux-<uid>`) would silently be a
#     different, run-local-but-unguarded location.
#   * with a real interactive bash pinned as the pane shell: the sandbox
#     has no `/etc/passwd`, so tmux would fall back to a login shell it
#     cannot resolve and every pane would die immediately ("no server
#     running"). Same pin, and the same one-invocation bootstrap, as
#     ../../modules/myconfig.ai.dev/myconfig.ai.workmux/jail.nix.
#   * with a session name derived from the repo and the optional
#     session name (when `--session NAME` is used), so the mysbx
#     sandboxes of two repositories never look like one session in a
#     shared configuration. Window mode uses
#     `workmux-<repo-basename>`; session mode uses
#     `workmux-<repo-basename>-<session-name>`. (Their sockets are
#     already disjoint; the name keeps `tmux ls` readable.)
#
# Everything this script needs is in its own closure — it does not rely
# on the sandbox `PATH` (`MYSBX_TOOLS_PATH`), which a host may narrow.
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
  # The workmux package that runs inside the sandbox
  # (`myconfig.ai.dev.mysbx.workmux.package`, normally
  # `myconfig.ai.dev.workmux.package`).
  workmux,
}:
let
  # The socket validation, the session name and the pane-shell pin are
  # the same for every multiplexer entry (./mux-entry-lib.nix); only
  # the bootstrap below is workmux's own.
  muxLib = import ./mux-entry-lib.nix { inherit lib; };

  # The vertical split that starts the session's resolved agent
  # below the dashboard — workmux's own `split: vertical` shape, but
  # applied to the session the entry boots (the declarative `panes`
  # layout only affects `workmux add` for NEW worktrees). Gated on
  # its own session option for the same reason as the bootstrap: a
  # half-created session or a second attach must not start a second
  # copy. `-P -F '#{pane_id}'` captures the pane THIS split created,
  # so send-keys can never land in the dashboard pane.
  #
  # AGENT-AGNOSTIC (bd myconfig-fv4h, config.md D32): the command and
  # its arguments arrive as `MYSBX_AGENT_COMMAND`/`ARG1..N` (one
  # variable per argument — quoted reads only, no word splitting, no
  # eval; the indirection is bash's `${!name}` expansion), set by the
  # argv builder whenever THIS run resolved an agent. Without one the
  # block is skipped entirely, keeping the no-agent behavior the
  # checks pin. The argv travels to the pane as ONE literal line
  # (`send-keys -l`): shell-quoted with `printf %q` so an argument
  # with spaces or a leading `--` survives the round trip through the
  # pane's interactive prompt verbatim — `send-keys` without `-l`
  # would treat every word as a KEY NAME and mangle both.
  agentBlock = ''
    if [ -n "''${MYSBX_AGENT_KIND:-}" ] && [ -n "''${MYSBX_AGENT_COMMAND:-}" ]; then
      if [ "$(tmux show-options -t "=$session:" -qv @workmux_agent_started)" != 1 ]; then
        tmux set-option -t "=$session:" @workmux_agent_started 1
        agent_pane="$(tmux split-window -v -P -F '#{pane_id}' -t "=$session:")"
        agent_argv=("$MYSBX_AGENT_COMMAND")
        agent_argc="''${MYSBX_AGENT_ARGC:-0}"
        agent_i=1
        while [ "$agent_argc" -ge "$agent_i" ]; do
          agent_arg_var="MYSBX_AGENT_ARG$agent_i"
          agent_argv+=("''${!agent_arg_var}")
          agent_i=$((agent_i + 1))
        done
        agent_line=""
        for agent_word in "''${agent_argv[@]}"; do
          agent_line+="$(printf '%q ' "$agent_word")"
        done
        tmux send-keys -t "$agent_pane" -l -- "$agent_line"
        tmux send-keys -t "$agent_pane" Enter
      fi
    fi
  '';
in
writeShellApplication {
  name = "mysbx-workmux-entry";
  runtimeInputs = [
    workmux
    tmux
    coreutils
    bashInteractive
  ];
  text = ''
    ${muxLib.requireSocketDir "mysbx-workmux-entry"}
    ${muxLib.sessionName "workmux"}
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
    # dead. Same reasoning (and the same fix) as
    # ../../modules/myconfig.ai.dev/myconfig.ai.workmux/jail.nix.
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

    # Bootstrap the sidebar + dashboard exactly once, tracked in a
    # session option so a half-created session still gets its dashboard
    # on the next attach. The trailing colon in `=$session:` forces
    # session resolution for send-keys and targets its active pane.
    if [ "$(tmux show-options -t "=$session:" -qv @workmux_bootstrapped)" != 1 ]; then
      tmux set-option -t "=$session:" @workmux_bootstrapped 1
      tmux send-keys -t "=$session:" 'workmux sidebar --session; workmux dashboard' Enter
    fi
    ${agentBlock}
    # In a detached run (`MYSBX_DETACHABLE=1`, detach.md B7) the gate
    # loops instead of exec'ing the client, so a `prefix d` inside the
    # session does not end the sandbox. Without the variable the gate
    # runs the client as a child and, when this entry started the
    # server, tears it down on exit or TERM/INT/HUP (detach.md F1).
    # The foreground client spells `tmux -S "$socket"` because the
    # subshell drops the `tmux()` function before exec'ing.
    # The bootstrap above runs once, outside the loop.
    ${muxLib.detachableLoop {
      attach = ''tmux attach-session -t "=$session:"'';
      foregroundAttach = ''tmux -S "$socket" attach-session -t "=$session:"'';
      attach_fn = "tmux";
      alive = ''tmux has-session -t "=$session:"'';
    }}
  '';

  meta = {
    description = "Interactive payload of a workmux-enabled mysbx sandbox";
    mainProgram = "mysbx-workmux-entry";
    platforms = lib.platforms.linux;
  };
}
