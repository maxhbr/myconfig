# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Scrape a BLE ambient-census board (the `embedded-with-agent-test2`
# Zephyr firmware for the Raytac AN7002Q-DB-5340) over its USB CDC ECM
# link.
#
# The board serves the Prometheus text format on `:80/metrics` over the
# USB network interface it enumerates as a CDC ECM device. The host side
# gets `192.0.2.2/24` on that interface (the board is statically
# `192.0.2.1`, see the firmware's board .conf), so no DHCP or routing is
# involved.
#
# Metrics produced by the board (all `ble_census_*`):
#   * ble_census_devices                          gauge   tracked devices
#   * ble_census_scan_hits_total                  counter adverts seen
#   * ble_census_table_overflow_total             counter dropped devices
#   * ble_census_uptime_seconds                   gauge   board uptime
#   * ble_census_devices_by_company{company}      gauge   bounded buckets
#   * ble_census_devices_by_type{type}            gauge   bounded buckets
#   * ble_census_device_hits{addr}                counter per device
#   * ble_census_device_rssi_dbm{addr}            gauge   per device
#   * ble_census_device_age_seconds{addr}         gauge   per device
#   * ble_census_identify_{runs,ok,refused}_total counter identify engine
#   * ble_census_per_adv_syncs_active             gauge   syncs held
#   * ble_census_per_adv_synced_total             counter syncs made
#
# `up{job="ble-census"}` doubles as a liveness probe for the board.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig.observability;
  clientCfg = cfg.client;
  censusCfg = clientCfg.bleCensus;
in
{
  options.myconfig.observability.client.bleCensus = with lib; {
    enable = mkEnableOption ''
      Scraping a BLE ambient-census board (Zephyr firmware, Raytac
      AN7002Q-DB-5340) that is connected over USB and serves
      Prometheus metrics on its CDC ECM network link.
    '';

    address = mkOption {
      type = types.str;
      default = "192.0.2.1";
      description = ''
        Address of the board's HTTP server. The default is the static
        IPv4 the firmware assigns to its USB CDC ECM interface; the
        host's matching interface needs `192.0.2.2/24` (see
        `interfaceName`).
      '';
    };

    port = mkOption {
      type = types.port;
      default = 80;
      description = "Port the board's HTTP server listens on.";
    };

    interfaceName = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "zephyrusbn";
      description = ''
        Name of the host interface created by the board's CDC ECM
        link. When set, a systemd-networkd unit is generated that
        assigns the host side of the link a static address
        (`192.0.2.2/24`) so the board is reachable without a manual
        `ip addr add`.

        **Do not guess this.** The kernel names a CDC ECM interface
        after the USB product string, truncated to 15 characters, so
        this board (product "Zephyr USB network") shows up as
        something like `zephyrusbn` — not `usb0`. Find the real name
        after plugging the board in:

            ip -br link | grep -v -E '^(lo|enp|wlp)'

        or watch `dmesg` for the `cdc_ether` line as it enumerates.

        When null, the interface is expected to be configured by other
        means (NetworkManager, a manual `ip addr add`, …).
      '';
    };

    alsoMatchProduct = mkOption {
      type = types.bool;
      default = true;
      description = ''
        Match the USB link by its device product string as well as by
        name, so the unit keeps working if the kernel picks a
        different interface name. systemd-networkd matches on
        `ID_USB_PRODUCT` (from udev's hardware database) for this
        board's "Zephyr USB network" product.

        Only effective together with `interfaceName` (which is still
        needed as the primary match).
      '';
    };

    scrapeInterval = mkOption {
      type = types.str;
      default = "30s";
      description = ''
        Scrape interval for the board. The firmware refreshes its
        per-device table every 5 s and ages devices out after 60 s, so
        anything between 15 s and 1 m is sensible; 30 s keeps the
        series count and load on the nRF5340 low.
      '';
    };

    extraTargets = mkOption {
      type = types.listOf types.str;
      default = [ ];
      example = [ "192.0.2.1:80" ];
      description = ''
        Additional `host:port` targets serving the same metric names
        (e.g. a second census board on another USB port). Their series
        are distinguished by the `instance` label.
      '';
    };
  };

  config = lib.mkIf (clientCfg.enable && censusCfg.enable) {
    # Host side of the USB CDC ECM link.
    #
    # Written as a plain .network file rather than through
    # `systemd.network.networks`: in this nixpkgs every structured
    # network unit evaluates its matchConfig/networkConfig
    # submodules, whose option sets still contain the removed
    # `dhcpConfig` entry, and merely reading it throws. A raw file
    # sidesteps the whole deprecation and is what networkd parses
    # anyway.
    #
    # The board is statically 192.0.2.1/24 (TEST-NET-1, so it cannot
    # collide with a real LAN); .2 makes the pair a plain
    # point-to-point /24 with no gateway, no DNS and no DHCP.
    environment.etc =
      lib.mkIf (censusCfg.interfaceName != null)
        {
          "systemd/network/60-ble-census-usb.network".text = ''
            # Generated by myconfig.observability.client.bleCensus.
            [Match]
            Name=${censusCfg.interfaceName}
            ${lib.optionalString censusCfg.alsoMatchProduct ''
              Property=ID_USB_PRODUCT=Zephyr USB network
            ''}

            [Network]
            Address=192.0.2.2/24
            DHCP=no
            IPv6AcceptRA=no
            LinkLocalAddressing=no

            [Link]
            RequiredForOnline=no
          '';
        };

    # Scrape job for the central vmagent. The board speaks the plain
    # Prometheus text format, so no exporter or metrics_path override
    # is needed beyond the default /metrics.
    services.vmagent.prometheusConfig.scrape_configs = [
      {
        job_name = "ble-census";
        scrape_interval = censusCfg.scrapeInterval;
        static_configs = [
          {
            targets = [ "${censusCfg.address}:${toString censusCfg.port}" ] ++ censusCfg.extraTargets;
            labels = {
              # Distinguish the board from host-level series in
              # dashboards that join on `instance`/`job`.
              device = "raytac-an7002q-db-5340";
            };
          }
        ];
      }
    ];
  };
}
