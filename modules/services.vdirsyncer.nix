# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Closes four gaps in home-manager's `services.vdirsyncer`:
#
# * Its `package` option is merged with `mergeOneOption`, so it accepts a single
#   definition only. `myconfig.calendar` and `myconfig.contacts` both enable the
#   service; the invariant "the timer runs the binary that wrote the config"
#   lives here, once, and only as a default, so an explicit setting wins.
# * Its unit runs `metasync` and `sync` but never `discover`, so a pair that has
#   not been discovered yet fails with "Please run `vdirsyncer discover` before
#   synchronization".
# * `discover` prompts ("Should vdirsyncer attempt to create it? [y/N]") for
#   every collection that exists on one side only, and without a tty that answer
#   is `N`, so the first run on any machine with an empty local directory fails.
#   vdirsyncer's own answer is the pair option `implicit = "create"`, which
#   home-manager does not expose yet, so the script injects it into its copy of
#   the config for every pair that does not set it itself
#   (doc/TODOs/drop-vdirsyncer-implicit-create-injection.md).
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

        verbosity = lib.optionalString (cfg.verbosity != null) "--verbosity ${cfg.verbosity}";

        baseConfig =
          if cfg.configFile != null then cfg.configFile else "${config.xdg.configHome}/vdirsyncer/config";

        syncAll = pkgs.writeShellApplication {
          name = "vdirsyncer-sync-all";
          runtimeInputs = [
            cfg.package
            pkgs.gawk
            pkgs.gnused
          ];
          text = ''
            set -uo pipefail

            source=${lib.escapeShellArg (toString baseConfig)}
            workdir=$(mktemp -d)
            trap 'rm -rf "$workdir"' EXIT
            config="$workdir/config"

            # `discover` asks "Should vdirsyncer attempt to create it?" for every
            # collection that only exists on one side, and without a tty that
            # answer is "no". Give every pair vdirsyncer's non-interactive
            # answer, leaving pairs that already carry the option alone.
            awk '
              function flush(   i, has) {
                if (n == 0) return
                has = 0
                for (i = 1; i <= n; i++) if (lines[i] ~ /^implicit[[:space:]]*=/) has = 1
                for (i = 1; i <= n; i++) {
                  print lines[i]
                  if (!has && inpair && lines[i] ~ /^b[[:space:]]*=/) print "implicit = \"create\""
                }
                n = 0
              }
              /^\[pair / { flush(); inpair = 1; lines[++n] = $0; next }
              /^\[/ { flush(); inpair = 0; lines[++n] = $0; next }
              { lines[++n] = $0 }
              END { flush() }
            ' "$source" > "$config"

            if ! grep -q '^implicit = "create"' "$config"; then
              echo "no [pair ...] section in $source to enable implicit-create for" >&2
              exit 1
            fi

            mapfile -t pairs < <(sed -n 's/^\[pair "\?\([^"]*\)"\?\]$/\1/p' "$config")

            failed=()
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
