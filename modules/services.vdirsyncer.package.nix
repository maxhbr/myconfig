# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `services.vdirsyncer` is enabled by whichever feature has something to sync
# (`myconfig.calendar`, `myconfig.contacts`). Its `package` option is merged
# with `mergeOneOption`, so it accepts a single definition only — two features
# defining it would collide even when they name the same derivation. The
# invariant "the timer runs the binary that wrote the config" therefore lives
# here, once, and is `mkDefault` so an explicit setting still wins.
{ config, lib, ... }:
{
  config.home-manager.sharedModules = [
    (
      { config, ... }:
      {
        config = lib.mkIf config.services.vdirsyncer.enable {
          services.vdirsyncer.package = lib.mkDefault config.programs.vdirsyncer.package;
        };
      }
    )
  ];
}
