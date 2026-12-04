# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Central mapping from the `myconfig.desktop.guiTerminal` choice to a
# concrete terminal invocation, so every generated `gui-*` wrapper
# (`gui-et-<host>`, `gui-<agent>-tmux`, `gui-aerc`, …) spawns the same
# terminal.
#
# Returns the argument list for "open a window with title / wayland
# app_id `name` running `command` (with optional extra `args`)".
# Callers decide how it is started (`exec`, `gui_launcher_exec`, …) and
# append their own `"$@"` passthrough; combine with
# `lib.escapeShellArgs` when interpolating into a shell script or
# command string.
{
  lib,
  pkgs,
}:

{
  # "alacritty" | "wezterm" — mirrors options.myconfig.desktop.guiTerminal
  terminal,
  # window title and wayland app_id (both terminals derive the app_id
  # from the class, which compositor window rules match on)
  name,
  # command (usually a script path) to run inside the window
  command,
  # extra arguments passed to `command`
  args ? [ ],
}:

if terminal == "wezterm" then
  [
    (lib.getExe pkgs.wezterm)
    "start"
    "--always-new-process"
    "--class"
    name
    "--"
    command
  ]
  ++ args
else if terminal == "alacritty" then
  [
    (lib.getExe pkgs.alacritty)
    # --hold keeps the window open after a clean exit, so the last
    # output (connection errors, exit status) stays readable; wezterm
    # has no CLI equivalent and its default exit_behavior
    # ("CloseOnCleanExit") only keeps *failed* sessions open.
    "--hold"
    "--title"
    name
    "--class"
    name
    "--command"
    command
  ]
  ++ args
else
  throw "lib/gui-terminal.nix: unknown terminal: ${terminal}"
