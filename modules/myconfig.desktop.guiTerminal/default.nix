# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Helper library for `options.myconfig.desktop.guiTerminal` (defined in
# modules/myconfig.desktop.nix): registers the shared helper functions as
# the `myconfigGui` module argument, available to NixOS modules (via
# `_module.args`) and home-manager modules (via
# `home-manager.extraSpecialArgs`) alike.
#
#   myconfigGui.guiTerminal { terminal, name, command, args ? [] }
#       -> argument list opening `command` in the chosen terminal
#   myconfigGui.detachedGuiLauncher { name }
#       -> shell prelude providing `gui_launcher_exec` for detaching
#          GUI terminals from the calling shell
{
  lib,
  pkgs,
  ...
}:
let
  myconfigGui = {
    guiTerminal = import ./lib/gui-terminal.nix { inherit lib pkgs; };
    detachedGuiLauncher = import ./lib/detached-gui-launcher.nix { inherit lib pkgs; };
  };
in
{
  config = {
    _module.args.myconfigGui = myconfigGui;
    home-manager.extraSpecialArgs.myconfigGui = myconfigGui;
  };
}
