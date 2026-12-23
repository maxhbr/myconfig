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
    myconfig.ai.dev.sandboxTools.extraPackages = [ pkgs.lazygit ];
    home-manager.sharedModules = [
      {
        programs.lazygit = {
          enable = true;
          settings = {
            gui = {
              showFileTree = true;
              showCommandLog = false;
              sidePanelWidth = 0.30;
            };
            git = {
              autoFetch = true;
              autoRefresh = true;
              autoDetectExternalChanges = true;
              autoForwardBranches = "none";
            };
            refresher = {
              refreshInterval = 2;
              fetchInterval = 60;
              externalChangeCheckInterval = 2;
            };
          };
        };
      }
    ];
  };
}
