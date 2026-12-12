# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `mybrain` — launcher entry for the mysbx-brain flake, which lives outside
# this repository and is therefore started via `nix run` instead of a flake
# input. The wrapper exists so the launcher and niri-run-or-raise can spawn a
# plain command name; the window it opens reports `mysbx-brain` as its
# app_id.
{
  config,
  pkgs,
  lib,
  ...
}:
let
  nix = config.nix.package;
  mybrain = pkgs.writeShellScriptBin "mybrain" ''
    exec ${nix}/bin/nix run /home/mhuber/myconfig/mysbx-brain# "$@"
  '';
in
{
  home-manager.sharedModules = [
    {
      home.packages = [ mybrain ];
    }
  ];

  myconfig.desktop.wayland.launcherCommands = [ "mybrain" ];
  myconfig.desktop.wayland.launcherRunOrRaise = [
    {
      appId = "mysbx-brain";
      command = "mybrain";
    }
  ];
}
