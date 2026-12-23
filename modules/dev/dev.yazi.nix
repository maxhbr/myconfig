# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  pkgs,
  config,
  lib,
  ...
}:
let
  cfg = config.myconfig.dev;
in
{
  config = lib.mkIf cfg.enable {
    myconfig.ai.dev.sandboxTools.extraPackages = [ pkgs.yazi ];
    home-manager.sharedModules = [
      {
        programs.yazi.enable = true;
        programs.lazygit.settings.customCommands = [
          {
            key = "<c-y>";
            context = "global";
            description = "Browse repository files";
            command = "${pkgs.yazi}/bin/yazi .";
            output = "terminal";
          }
        ];
      }
    ];
  };
}
