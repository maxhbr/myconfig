# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Read-only CO2 relay for the ESP32-C6 display board
# (/home/mhuber/MINE/embedded-with-agent-test; see
# TODO_implement_grafana_relay.md in the repo root for the full task
# record).
#
# The board sits on the plain LAN and can reach neither Grafana
# (127.0.0.1:3000), VictoriaMetrics (wg0-only) nor the loopback CO2
# exporter on each sensor host. This module runs a small stdlib-only
# Python HTTP service on the observability host that polls the *local*
# VictoriaMetrics instant-query API and re-serves the latest
# `air_co2{room=...}` values as plain, unauthenticated JSON:
#
#   GET /co2?room=Arbeitszimmer      -> ppm, level, hint, staleness
#   GET /co2.txt?room=Arbeitszimmer  -> "<ppm>\n" (firmware-side minimal parser)
#   GET /rooms                       -> known rooms
#   GET /healthz                     -> 200/503 by staleness
#
# Deliberately plain HTTP, read-only, no auth on the relay itself: the
# payload is a room CO2 hint, the port is firewalled to the LAN and the
# wg0 mesh, and TLS on the ESP32 would cost flash and a CA bundle
# (trade-off recorded in the TODO file). The VictoriaMetrics basic-auth
# password is consumed via `LoadCredential` — the same systemd-credential
# hop the home-assistant bearer token uses — so no secret lands in the
# store, the repo or the unit file.
#
# The relay polls rather than queries on demand so a source outage is
# survived: the last value is served with "stale": true and /healthz
# flips to 503 only after `staleSeconds` without a successful poll.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig.observability;
  relayCfg = cfg.host.co2Relay;

  # The Python logic lives in scripts/co2-relay.py (no Nix
  # interpolations — configuration arrives via environment variables,
  # matching the llama-server exporter pattern).
  #
  # VictoriaMetrics binds the wg0 address (host.nix: `listenAddress =
  # "<wgIp>:8428"`), not the loopback, so the relay targets
  # `services.victoriametrics.listenAddress` verbatim — the same
  # source the local vmagent scrape job uses. The connection stays on
  # the host itself.
  vmUrl = "http://${config.services.victoriametrics.listenAddress}";

  relayWrapper = pkgs.writeShellApplication {
    name = "co2-relay";
    runtimeInputs = [ pkgs.python3 ];
    text = ''
      export CO2_RELAY_BIND="${relayCfg.bindAddress}"
      export CO2_RELAY_PORT="${toString relayCfg.port}"
      export CO2_RELAY_VM_URL="${vmUrl}"
      export CO2_RELAY_VM_USER="${cfg.basicAuthUsername}"
      export CO2_RELAY_POLL_SECONDS="${toString relayCfg.pollIntervalSeconds}"
      export CO2_RELAY_STALE_SECONDS="${toString relayCfg.staleSeconds}"
      # systemd materialises the LoadCredential file under
      # $CREDENTIALS_DIRECTORY; the password never appears in the unit
      # file, the store or this wrapper.
      CO2_RELAY_VM_PASSWORD="$(<"$CREDENTIALS_DIRECTORY/vm_password")"
      export CO2_RELAY_VM_PASSWORD
      exec ${pkgs.python3}/bin/python3 -u \
        ${./scripts/co2-relay.py}
    '';
  };
in
{
  options.myconfig.observability.host.co2Relay = with lib; {
    enable = mkEnableOption ''
      A LAN-reachable read-only CO2 relay that polls the local
      VictoriaMetrics for the latest `air_co2{room=...}` samples and
      re-serves them as plain HTTP JSON (plus a minimal .txt variant)
      for the ESP32-C6 display board.
    '';

    port = mkOption {
      type = types.port;
      default = 8466;
      description = ''
        Port the CO2 relay listens on, opened in the firewall on the
        LAN interface and wg0 only.
      '';
    };

    bindAddress = mkOption {
      type = types.str;
      default = "0.0.0.0";
      description = ''
        Address the CO2 relay binds. The default listens on every
        interface; exposure is limited by the firewall rules below, not
        by the bind.
      '';
    };

    pollIntervalSeconds = mkOption {
      type = types.int;
      default = 20;
      description = ''
        How often the relay polls VictoriaMetrics for the latest
        `air_co2` samples.
      '';
    };

    staleSeconds = mkOption {
      type = types.int;
      default = 120;
      description = ''
        Age of the last successful poll above which served values are
        marked `"stale": true` and /healthz answers 503.
      '';
    };

    lanInterface = mkOption {
      type = types.str;
      default = "enp0s20u2";
      description = ''
        LAN interface whose firewall zone the relay port is opened in.
      '';
    };

    openOnWg = mkOption {
      type = types.bool;
      default = true;
      description = "Also open the relay port on the wg0 interface (for testing from mesh hosts).";
    };
  };

  config = lib.mkIf (cfg.host.enable && relayCfg.enable) {
    systemd.services.co2-relay = {
      description = "Read-only CO2 relay for the ESP32-C6 display";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      serviceConfig = {
        ExecStart = "${relayWrapper}/bin/co2-relay";
        # VictoriaMetrics accepts vmagent's basic auth; pass the
        # password through the systemd credential store so it never
        # appears in the unit file or the store (same hop the
        # home-assistant bearer token uses for vmagent).
        LoadCredential = [
          "vm_password:${toString cfg.basicAuthPasswordFile}"
        ];

        DynamicUser = true;
        Restart = "on-failure";
        RestartSec = "10s";

        # Hardening: the relay needs one listening TCP socket and the
        # loopback connection to VictoriaMetrics, nothing else.
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
        RestrictNamespaces = true;
        LockPersonality = true;
        MemoryDenyWriteExecute = true;
        SystemCallArchitectures = "native";
      };
    };

    # Open the relay port only where the board and the operator can
    # reach it: the LAN interface (the ESP32-C6 is on this segment) and
    # optionally wg0 for testing from mesh hosts. Nothing wider — the
    # port carries unauthenticated data by design.
    networking.firewall.interfaces."${relayCfg.lanInterface}".allowedTCPPorts = [
      relayCfg.port
    ];
    networking.firewall.interfaces."wg0".allowedTCPPorts = lib.mkIf relayCfg.openOnWg [
      relayCfg.port
    ];
  };
}
