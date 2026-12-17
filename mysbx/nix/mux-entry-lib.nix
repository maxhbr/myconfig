# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Shell fragments shared by the multiplexer entry scripts of
# ../docs/design/config.md D17 (`./tmux-entry.nix`,
# `./workmux-entry.nix`, `./herdr-entry.nix`, `./aoe-entry.nix`).
#
# Each of those scripts is the INTERACTIVE payload of a mysbx sandbox
# with `multiplexer = "<its name>"`: it runs inside the sandbox and
# starts its multiplexer there. What all of them have to get right
# lives here once:
#
#   * `requireSocketDir` — the private socket directory is mysbx
#     infrastructure, not a choice of the script: the argv builder
#     exports it as `TMUX_TMPDIR` after `[env]`
#     (`bwrap.rs::MUX_SOCKET_DIR`), so no configuration layer can
#     repoint it. An unset value is a hard error rather than a
#     fallback, because tmux's own default (`/tmp/tmux-<uid>`) would be
#     a different, unguarded location — the very thing D16/D17 keep the
#     socket away from.
#   * `sessionName` — a session name derived from the repo and
#     optionally the session name (when `--session NAME` is used), so
#     the sandboxes of two repositories never look like one session in
#     a shared configuration. Window mode uses
#     `<prefix>-<repo-basename>`; session mode uses
#     `<prefix>-<repo-basename>-<session-name>`. (Their sockets are
#     already disjoint; the name keeps `tmux ls` readable.)
#   * `detachableLoop` — the reattach loop a detached run needs so a
#     multiplexer's own detach does not end the sandbox
#     (../docs/design/detach.md B7).
{ lib }:
{
  # Validates `TMUX_TMPDIR` and creates `$socket_dir`. The socket FILE
  # inside it is named by the tmux-based entries themselves
  # (`$socket_dir/socket`) — herdr keeps its own socket under the
  # tmpfs `HOME` instead, and orca keeps its state under
  # `$HOME/.config/{orca,Orca}` (see ./orca-entry.nix), so this
  # fragment stops at the directory.
  # `self` is the script's own name, for the diagnostics.
  requireSocketDir = self: ''
    # The socket directory is mysbx infrastructure, not a choice of this
    # script (../docs/design/config.md D17): it is set by the argv
    # builder, after [env], so no configuration layer can repoint it.
    if [ -z "''${TMUX_TMPDIR:-}" ]; then
      echo "${self}: TMUX_TMPDIR is not set." >&2
      echo "${self}: this script is the payload of a mysbx sandbox" >&2
      echo "${self}: with \`multiplexer = \"…\"\`; run \`mysbx\` instead." >&2
      exit 1
    fi
    socket_dir="$TMUX_TMPDIR"
    mkdir -p "$socket_dir"
    chmod 0700 "$socket_dir"
  '';

  # Sets `repo_root` and `session`. The naming scheme depends on
  # whether a session name is provided:
  #   * window mode (no session): `${prefix}-<repo-basename>`
  #   * session mode: `${prefix}-<repo-basename>-<session-name>`
  # mysbx `--chdir`s into the repo root, so `$PWD` IS the repo — no
  # `git rev-parse` needed (and none possible in a sandbox whose git
  # metadata a layer did not approve). The session name is passed via
  # `MYSBX_SESSION_NAME` when `--session NAME` is used.
  sessionName = prefix: ''
    repo_root="$PWD"
    repo_basename="$(basename "$repo_root")"
    if [ -n "''${MYSBX_SESSION_NAME:-}" ]; then
      # session mode: `mysbx-<repo>-<session-name>`
      session="${prefix}-''$repo_basename-''${MYSBX_SESSION_NAME}"
    else
      # window mode: `mysbx-<repo>`
      session="${prefix}-''$repo_basename"
    fi
  '';

  # Sets `repo_root` and `worktrees` — the workmux-convention
  # `<repo>__worktrees` sibling — and warns when the sibling is absent.
  # The argv builder binds the sibling rw at its real host path when it
  # exists (`repo.rs::Repo::worktrees`); an interactive run creates it
  # before the argv is built (../docs/design/config.md D13), and a clone
  # run creates the session's OWN directory and binds it at this same
  # path (workspace.md D3). So `-d` is the bind test, and reaching this
  # warning means the run did not create it — a `run -- CMD`, a
  # `--dry-run` (which never reaches the payload), or a backend whose
  # sibling is not bound.
  # `$PWD` is the repo root: mysbx `--chdir`s there.
  worktreesSibling = self: ''
    repo_root="$PWD"
    worktrees="$(dirname "$repo_root")/$(basename "$repo_root")__worktrees"
    if [ ! -d "$worktrees" ]; then
        echo "${self}: no $worktrees — this run did not create it (mysbx config.md D13);" >&2
        echo "${self}: worktrees cannot land there until the sibling exists on the host" >&2
    fi
  '';

  # tmux resolves the pane shell from /etc/passwd, which the mysbx base
  # does not bind at all — every tmux-based multiplexer therefore needs
  # a real interactive shell pinned via `SHELL` (which tmux's
  # `default-shell` falls back to). Without it every pane dies
  # immediately with "no server running". Same pin as
  # ../../modules/myconfig.ai.dev/myconfig.ai.workmux/jail.nix.
  pinShell = shellExe: ''
    shell=${lib.escapeShellArg shellExe}
    export SHELL="$shell"
  '';

  # The foreground signal handling of every entry (detach.md F1).
  # Sourced BEFORE any multiplexer server is started so a
  # TERM/INT/HUP during the entry's pre-start still runs the teardown
  # of a server the entry spawned. The detached run
  # (MYSBX_DETACHABLE=1, B7) leaves the signals at their defaults.
  # `teardown` is the shell snippet stopping the multiplexer server
  # this entry spawned (TERM, bounded grace, KILL); entries set
  # `mux_server_spawned=1` only when they started the server.
  foregroundSignals = teardown: ''
    # mysbx:foreground-signals-begin
    if [ "''${MYSBX_DETACHABLE:-}" != "1" ]; then
        mux_sig=""
        mux_client_pid=""
        # Grace bound before escalating a stubborn child: 30 x 0.1s.
        MUX_GRACE_TENTHS=30
        # TERM, bounded wait, then KILL. `-0` fails once the process
        # is gone; a `disown`ed process can still linger as a zombie,
        # so a /proc state of Z counts as gone too.
        # shellcheck disable=SC2329 # invoked indirectly through stop_mux_server
        stop_mux_pid() {
            local pid="$1" i stat st
            [ -n "$pid" ] || return 0
            kill -TERM "$pid" 2>/dev/null || return 0
            i=0
            while [ "$i" -lt "$MUX_GRACE_TENTHS" ]; do
                if ! kill -0 "$pid" 2>/dev/null; then
                    wait "$pid" 2>/dev/null || true
                    return 0
                fi
                stat="$(cat "/proc/$pid/stat" 2>/dev/null || true)"
                if [ -n "$stat" ]; then
                    st="''${stat##*) }"
                    if [ "''${st%% *}" = Z ]; then
                        wait "$pid" 2>/dev/null || true
                        return 0
                    fi
                fi
                sleep 0.1
                i=$((i + 1))
            done
            kill -KILL "$pid" 2>/dev/null || true
            wait "$pid" 2>/dev/null || true
        }
        # shellcheck disable=SC2329 # called from the gate's foreground branch
        stop_mux_server() {
            if [ "''${mux_server_spawned:-0}" = 1 ]; then
                ${teardown}
            fi
        }
        # Before the gate starts a client (the entry's pre-start), a
        # trapped signal ends the run at once, tearing down a server
        # this entry already spawned. Once the client runs, the signal
        # is forwarded to it and the gate waits out the grace.
        mux_on_signal() {
            mux_sig="$1"
            if [ -z "$mux_client_pid" ]; then
                stop_mux_server
                case "$1" in
                    HUP) exit 129 ;;
                    INT) exit 130 ;;
                    *) exit 143 ;;
                esac
            fi
        }
        trap 'mux_on_signal TERM' TERM
        trap 'mux_on_signal INT' INT
        trap 'mux_on_signal HUP' HUP
    fi
    # mysbx:foreground-signals-end
  '';

  # The reattach loop of a detached run (../docs/design/detach.md
  # B7): with `MYSBX_DETACHABLE=1` the entry loops instead of exec'ing
  # its client, so the multiplexer's own detach does not end the sandbox.
  # Without the variable the entry runs the client as a child behind
  # the `foregroundSignals` traps and tears down a multiplexer server
  # THIS entry spawned (../docs/design/detach.md F1, ../docs/design/cli.md D8).
  #
  # Decisions:
  #   * `attach` runs in the foreground WITHOUT exec — the loop must
  #     regain control when the client detaches — and its nonzero exit
  #     ends the run with that code (cli.md D8 propagation).
  #   * `alive` is the liveness probe: probe false (the server has no
  #     session left) exits 0 — the run is over, not failed.
  #   * The prompt goes to stderr, the entries' diagnostic channel;
  #     dtach forwards it. `^\` is dtach's client-side key, so the
  #     prompt is informational only — no trap.
  #   * The wait POLLS: `read -t 1` times out after 1s, and each
  #     timeout re-runs `alive` (no `sleep`, no `seq` — `read -t` is
  #     the timeout primitive), so a last-pane exit while the prompt
  #     is shown ends the run within ~1s instead of wedging the
  #     registry until someone types (B7 liveness).
  #   * EOF on `read` (the dtach master died) exits 0, like `q`. The
  #     code is captured with `||` — under `if ! read …; then rc=$?`
  #     the `$?` would be the NEGATION's status (always 0) — and a
  #     timed-out `read` (>128) is told apart from EOF (1) by it.
  #   * Any non-`q` answer reattaches.
  #   * No SIGWINCH trap: a trapped WINCH interrupts `read` and would
  #     conflate with EOF (ending the sandbox on mysbx attach).
  #   * Foreground (MYSBX_DETACHABLE unset): the client runs in a
  #     subshell with the default dispositions restored (`&` would
  #     leave SIGINT/SIGQUIT ignored), the trapped signal is forwarded
  #     to the client, which gets the bounded grace before SIGKILL.
  detachableLoop =
    {
      attach,
      # The foreground client as an executable command (not a shell
      # function name): the gate runs it in a subshell after `unset -f
      # attach_fn`. Defaults to `attach` (external-command entries).
      foregroundAttach ? attach,
      # Shell function name the foreground subshell drops before
      # exec'ing (tmux/workmux define a `tmux()` wrapper function).
      attach_fn ? "",
      alive,
    }:
    ''
      if [ "''${MYSBX_DETACHABLE:-}" = "1" ]; then
          while :; do
              ${attach}
              if ! ${alive}; then
                  exit 0
              fi
              printf '%s\n' 'session still running — Enter: reattach, q: end the sandbox, ^\: detach mysbx' >&2
              while :; do
                  rc=0
                  read -r -t 1 mux_reply || rc=$?
                  if [ "$rc" -gt 128 ]; then
                      if ! ${alive}; then
                          exit 0
                      fi
                      continue
                  fi
                  if [ "$rc" -ne 0 ]; then
                      exit 0
                  fi
                  break
              done
              if [ "$mux_reply" = "q" ]; then
                  exit 0
              fi
          done
      else
          : "''${mux_sig:=}"
          # The client runs in a subshell with the default
          # dispositions restored: a background `&` child of a
          # non-interactive shell inherits SIGINT/SIGQUIT ignored, and
          # a disposition survives `exec`. The subshell stays in the
          # entry's process group (the terminal's foreground group),
          # so ^C reaches the client directly too.
          ( trap - INT QUIT TERM HUP; ${
            lib.optionalString (attach_fn != "") "unset -f ${attach_fn};"
          } exec ${foregroundAttach} ) <&0 &
          mux_client_pid=$!
          mux_rc=0
          wait "$mux_client_pid" || mux_rc=$?
          if [ -n "$mux_sig" ]; then
              # Forward the signal the ENTRY caught to the client, then
              # give it the bounded grace before KILL.
              kill -s "$mux_sig" "$mux_client_pid" 2>/dev/null || true
              stop_mux_pid "$mux_client_pid"
              case "$mux_sig" in
                  HUP) mux_rc=129 ;;
                  INT) mux_rc=130 ;;
                  *) mux_rc=143 ;;
              esac
          fi
          stop_mux_server
          exit "$mux_rc"
      fi
    '';
}
