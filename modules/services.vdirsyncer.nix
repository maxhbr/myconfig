# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Two gaps in home-manager's `services.vdirsyncer` are closed here:
#
# * Its `package` option is merged with `mergeOneOption`, so it accepts a single
#   definition only. `myconfig.calendar` and `myconfig.contacts` both enable the
#   service; the invariant "the timer runs the binary that wrote the config"
#   lives here, once, and only as a default, so an explicit setting wins.
# * Its unit runs `metasync` and `sync` but never `discover`, so a pair that has
#   not been discovered yet fails the whole run with "Please run `vdirsyncer
#   discover` before synchronization". Discover is non-interactive for the
#   configs generated here (`collections` is always set, possibly to `null`) and
#   it picks up collections added on the server later, so it runs first on every
#   tick.
{ config, lib, ... }:
{
  config.home-manager.sharedModules = [
    (
      { config, ... }:
      let
        cfg = config.services.vdirsyncer;
        verbosity = lib.optionalString (cfg.verbosity != null) "--verbosity ${cfg.verbosity}";
      in
      {
        config = lib.mkIf cfg.enable {
          services.vdirsyncer.package = lib.mkDefault config.programs.vdirsyncer.package;

          systemd.user.services.vdirsyncer.Service.ExecStart = lib.mkBefore [
            "${cfg.package}/bin/vdirsyncer ${verbosity} discover"
          ];
        };
      }
    )
  ];
}
