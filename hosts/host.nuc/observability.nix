# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{ config, lib, ... }:
{
  myconfig.observability = {
    host.enable = true;
    host.uptime.enable = true;
    host.grafana.allowAnonymous = true;
    client.enable = true;

    # TFA Dostmann AirCO2NTROL Mini (31.5006.02) is plugged into USB
    # on this host (VID:PID 04d9:a052). Exposes `air_co2` (ppm) and
    # `air_temp` (°C); the central Grafana dashboard is provisioned
    # via host.co2.nix.
    client.co2Exporter = {
      enable = true;
      room = "Arbeitszimmer";
    };

    # Read-only LAN relay serving the latest air_co2 values for the
    # ESP32-C6 display board (TODO_implement_grafana_relay.md).
    host.co2Relay.enable = true;

    # BLE ambient-census board (Raytac AN7002Q-DB-5340, Zephyr) plugged
    # into this host over USB: scraped on its CDC ECM link
    # (board 192.0.2.1, host side 192.0.2.2/24). Dashboard provisioned
    # via host.ble-census.nix (uid `myconfig-ble-census`).
    client.bleCensus = {
      enable = true;
      # The kernel names a CDC ECM interface after the USB product
      # string (truncated to 15 chars), so the board appears as
      # something like "zephyrusbn" — NOT "usb0". Verify after
      # plugging it in with:
      #   ip -br link | grep -v -E '^(lo|enp|wlp)'
      # The unit also matches the USB product string, so a rename is
      # tolerated once the name below is at least approximately right.
      interfaceName = "zephyrusbn";
    };

    # Outdoor weather metrics for Augsburg, fetched from Open-Meteo
    # every 10 minutes and emitted via the node_exporter textfile
    # collector. Central Grafana dashboard provisioned via
    # host.weather.nix (uid `myconfig-weather`).
    client.weatherExporter = {
      enable = true;
      latitude = "48.3705";
      longitude = "10.8978";
      locationLabel = "Augsburg";
    };

    host.unifi = {
      enable = true;
      user = "unpoller";
      passwordFile = lib.mkIf (config.age.secrets ? unifi-unpoller-password) (
        config.age.secrets.unifi-unpoller-password.path
      );
    };
  };

  # The decrypted file must be readable by the unpoller exporter,
  # which the upstream `services.prometheus.exporters.unpoller`
  # module runs as the static system user `unpoller-exporter`
  # (DynamicUser = false in nixpkgs). Without these owner/group
  # overrides the unit fails with:
  #   open /run/agenix/unifi-unpoller-password: permission denied
  myconfig.secrets."unifi-unpoller-password" = {
    owner = "unpoller-exporter";
    group = "unpoller-exporter";
  };
}
