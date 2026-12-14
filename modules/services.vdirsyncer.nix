# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Closes three gaps in home-manager's `services.vdirsyncer`:
#
# * Its `package` option is merged with `mergeOneOption`, so it accepts a single
#   definition only. `myconfig.calendar` and `myconfig.contacts` both enable the
#   service; the invariant "the timer runs the binary that wrote the config"
#   lives here, once, and only as a default, so an explicit setting wins.
# * Its unit runs `metasync` and `sync` but never `discover`, so a pair that has
#   not been discovered yet fails with "Please run `vdirsyncer discover` before
#   synchronization".
# * `vdirsyncer` aborts the whole run at the first pair that fails, so one
#   unreachable or misconfigured remote keeps every other calendar and address
#   book from syncing. The unit therefore drives `discover`, `metasync` and
#   `sync` per pair, and reports all failing steps at the end.
{ ... }:
{
  config.home-manager.sharedModules = [
    (
      {
        config,
        lib,
        pkgs,
        ...
      }:
      let
        cfg = config.services.vdirsyncer;

        configFile =
          if cfg.configFile != null then cfg.configFile else "${config.xdg.configHome}/vdirsyncer/config";

        verbosity = lib.optionalString (cfg.verbosity != null) "--verbosity ${cfg.verbosity}";

        # Discover is non-interactive for the configs generated here
        # (`collections` is always written, either as `null` or as a list), and
        # running it every tick also picks up collections that appear on the
        # server later.
        syncAll = pkgs.writeShellApplication {
          name = "vdirsyncer-sync-all";
          runtimeInputs = [
            cfg.package
            pkgs.gnused
          ];
          text = ''
            set -uo pipefail

            config=${lib.escapeShellArg (toString configFile)}
            failed=()

            mapfile -t pairs < <(sed -n 's/^\[pair "\?\([^"]*\)"\?\]$/\1/p' "$config")

            if (( ''${#pairs[@]} == 0 )); then
              echo "no [pair ...] sections in $config" >&2
              exit 1
            fi

            for pair in "''${pairs[@]}"; do
              for subcommand in discover metasync sync; do
                # A failing step must not keep the remaining pairs from
                # syncing, so collect instead of exiting.
                if ! vdirsyncer ${verbosity} --config "$config" "$subcommand" "$pair"; then
                  failed+=("$pair: $subcommand")
                fi
              done
            done

            if (( ''${#failed[@]} > 0 )); then
              echo "failing pairs:" >&2
              printf '  %s\n' "''${failed[@]}" >&2
              exit 1
            fi
          '';
        };
      in
      {
        config = lib.mkIf cfg.enable {
          services.vdirsyncer.package = lib.mkDefault config.programs.vdirsyncer.package;

          # Replaces the two-command ExecStart of home-manager's unit.
          systemd.user.services.vdirsyncer.Service.ExecStart = lib.mkForce [
            "${syncAll}/bin/vdirsyncer-sync-all"
          ];
        };
      }
    )
  ];
}
