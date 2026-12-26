# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Grafana dashboard "BLE ambient census": the RF neighbourhood seen by a
# BLE observer board (Zephyr firmware on a Raytac AN7002Q-DB-5340,
# nRF5340 + nRF7002), scraped over its USB CDC ECM link.
#
# Data source: the `ble-census` scrape job added by
# client.ble-census.nix. All series are `ble_census_*`:
#
#   ble_census_devices                     live device count
#   ble_census_scan_hits_total             adverts seen (counter)
#   ble_census_table_overflow_total        devices dropped (table full)
#   ble_census_uptime_seconds              board uptime
#   ble_census_devices_by_company{company} devices per SIG company
#   ble_census_devices_by_type{type}       devices per resolved type
#   ble_census_device_hits{addr}           adverts per device
#   ble_census_device_rssi_dbm{addr}       strongest RSSI per device
#   ble_census_device_age_seconds{addr}    staleness per device
#   ble_census_identify_runs_total         identify engine starts
#   ble_census_identify_ok_total           DIS strings read
#   ble_census_identify_refused_total      identify refusals
#   ble_census_per_adv_syncs_active        periodic syncs held
#   ble_census_per_adv_synced_total        periodic syncs made
#
# `up{job="ble-census"}` is the board liveness signal: the board drops
# off the bus whenever it reboots or the USB cable is pulled.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig.observability;
  hostCfg = cfg.host;
  censusCfg = hostCfg.bleCensus;

  job = "ble-census";

  # Shared datasource + grid helpers so the panel definitions below
  # stay readable.
  ds = "VictoriaMetrics";

  statPanel =
    {
      id,
      title,
      description,
      expr,
      x,
      y,
      unit ? "short",
      decimals ? 0,
      colorMode ? "value",
      thresholds ? null,
    }:
    {
      inherit
        id
        title
        description
        ;
      type = "stat";
      datasource = ds;
      gridPos = {
        h = 5;
        w = 6;
        inherit x y;
      };
      options = {
        reduceOptions = {
          calcs = [ "lastNotNull" ];
          fields = "";
          values = false;
        };
        inherit colorMode;
        graphMode = "area";
        textMode = "auto";
        orientation = "auto";
      };
      fieldConfig.defaults = {
        inherit unit decimals;
        inherit thresholds;
      };
      targets = [
        {
          inherit expr;
          refId = "A";
          instant = true;
        }
      ];
    };

  # Bounded-cardinality breakdown (company / type buckets).
  bucketPanel =
    {
      id,
      title,
      description,
      by,
      x,
      y,
      w,
      h,
    }:
    {
      inherit
        id
        title
        description
        ;
      type = "timeseries";
      datasource = ds;
      gridPos = {
        inherit
          x
          y
          w
          h
          ;
      };
      fieldConfig.defaults = {
        unit = "short";
        custom = {
          drawStyle = "line";
          fillOpacity = 20;
          stacking = {
            mode = "normal";
            group = "A";
          };
        };
      };
      options.legend = {
        displayMode = "table";
        placement = "right";
        calcs = [
          "lastNotNull"
          "max"
        ];
      };
      targets = [
        {
          expr = "sum by (${by}) (ble_census_devices_by_${by}{job=\"${job}\"})";
          legendFormat = "{{${by}}}";
          refId = "A";
        }
      ];
    };

  overviewPanels = [
    (statPanel {
      id = 100;
      title = "Board reachable";
      description = ''
        `up{job="ble-census"}` — 1 while the board answers the scrape.
        Drops to 0 when the board reboots, the USB cable is pulled, or
        the firmware wedges — the first thing to check before
        believing any other panel.
      '';
      expr = ''up{job="${job}"}'';
      x = 0;
      y = 1;
      colorMode = "background";
      thresholds = {
        mode = "absolute";
        steps = [
          {
            color = "red";
            value = null;
          }
          {
            color = "green";
            value = 1;
          }
        ];
      };
    })
    (statPanel {
      id = 101;
      title = "Devices tracked";
      description = ''
        `ble_census_devices` — devices currently in the board's table.
        The firmware ages a device out 60 s after its last
        advertisement, so this is "devices heard in the last minute",
        not "devices ever seen".
      '';
      expr = ''ble_census_devices{job="${job}"}'';
      x = 6;
      y = 1;
    })
    (statPanel {
      id = 102;
      title = "Adverts seen";
      description = ''
        `ble_census_scan_hits_total` — every advertisement the
        controller reported since boot, after its duplicate filter.
        The rate of this counter is the RF activity level of the
        neighbourhood.
      '';
      expr = ''ble_census_scan_hits_total{job="${job}"}'';
      x = 12;
      y = 1;
    })
    (statPanel {
      id = 103;
      title = "Board uptime";
      description = ''
        `ble_census_uptime_seconds` — seconds since the firmware
        booted. Resets are visible here even when USB stays up (e.g. a
        crash-and-reboot loop).
      '';
      expr = ''ble_census_uptime_seconds{job="${job}"}'';
      x = 18;
      y = 1;
      unit = "s";
    })
  ];

  activityPanels = [
    {
      id = 200;
      type = "timeseries";
      title = "Devices seen over time";
      description = ''
        `ble_census_devices` over the selected range. The sawtooth
        shape is normal: devices age out after 60 s of silence, so the
        count reflects what is on air *right now*, and typifies how
        long a neighbourhood's devices keep advertising.
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 0;
        y = 7;
      };
      fieldConfig.defaults = {
        unit = "short";
        min = 0;
        custom = {
          drawStyle = "line";
          fillOpacity = 10;
        };
      };
      options.legend = {
        displayMode = "list";
        placement = "bottom";
        calcs = [
          "lastNotNull"
          "max"
        ];
      };
      targets = [
        {
          expr = ''ble_census_devices{job="${job}"}'';
          legendFormat = "devices";
          refId = "A";
        }
      ];
    }
    {
      id = 201;
      type = "timeseries";
      title = "Advertisement rate";
      description = ''
        `rate(ble_census_scan_hits_total[5m])` — advertisements per
        second. A quiet room sits in the single digits; a busy office
        or a passing crowd pushes much higher. Sudden spikes are worth
        correlating with the company breakdown below.
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 12;
        y = 7;
      };
      fieldConfig.defaults = {
        unit = "ops";
        min = 0;
        custom = {
          drawStyle = "line";
          fillOpacity = 10;
        };
      };
      options.legend = {
        displayMode = "list";
        placement = "bottom";
        calcs = [
          "lastNotNull"
          "mean"
        ];
      };
      targets = [
        {
          expr = ''rate(ble_census_scan_hits_total{job="${job}"}[5m])'';
          legendFormat = "adverts/s";
          refId = "A";
        }
      ];
    }
    {
      id = 202;
      type = "stat";
      title = "Table overflow";
      description = ''
        `ble_census_table_overflow_total` — devices the firmware could
        not track because its 24-slot table was full. Any non-zero
        value means the neighbourhood is busier than the table, and
        the census is under-reporting.
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 0;
        y = 15;
      };
      options = {
        reduceOptions = {
          calcs = [ "lastNotNull" ];
          fields = "";
          values = false;
        };
        colorMode = "background";
        graphMode = "none";
        textMode = "auto";
        orientation = "auto";
      };
      fieldConfig.defaults = {
        unit = "short";
        decimals = 0;
        thresholds = {
          mode = "absolute";
          steps = [
            {
              color = "green";
              value = null;
            }
            {
              color = "orange";
              value = 1;
            }
            {
              color = "red";
              value = 100;
            }
          ];
        };
      };
      targets = [
        {
          expr = ''ble_census_table_overflow_total{job="${job}"}'';
          refId = "A";
          instant = true;
        }
      ];
    }
    (bucketPanel {
      id = 203;
      title = "Companies in range";
      description = ''
        `ble_census_devices_by_company` — live devices grouped by SIG
        company ID. The board exports bounded buckets (one per
        distinct company present), not per-device series, so this
        stays cheap to store while still answering "whose devices are
        around me".
      '';
      by = "company";
      x = 12;
      y = 15;
      w = 12;
      h = 8;
    })
    (bucketPanel {
      id = 204;
      title = "Device types in range";
      description = ''
        `ble_census_devices_by_type` — live devices grouped by the
        type the firmware resolved (appearance, service UUID or
        proprietary-service fallback).
      '';
      by = "type";
      x = 0;
      y = 23;
      w = 12;
      h = 8;
    })
    {
      id = 205;
      type = "timeseries";
      title = "Strongest signals (last value per device)";
      description = ''
        `ble_census_device_rssi_dbm` for every tracked address. This
        is the one high-cardinality panel: random BLE addresses
        rotate, so the legend grows and shrinks. Useful to see which
        devices are physically close; for anything longer-term use the
        host-side SQLite history instead.
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 12;
        y = 23;
      };
      fieldConfig.defaults = {
        unit = "dBm";
        custom = {
          drawStyle = "points";
          pointSize = 4;
        };
      };
      options.legend = {
        displayMode = "list";
        placement = "bottom";
        calcs = [ "lastNotNull" ];
      };
      targets = [
        {
          expr = ''ble_census_device_rssi_dbm{job="${job}"}'';
          legendFormat = "{{addr}}";
          refId = "A";
        }
      ];
    }
  ];

  optInPanels = [
    {
      id = 300;
      type = "timeseries";
      title = "Identify engine activity";
      description = ''
        The on-demand GATT identification (Tier 3) is opt-in: every
        click on the board's web UI starts it. `runs - ok` is the
        honest failure count (device without a Device Information
        Service, peer disconnect, watchdog); `refused` separates "the
        engine was asked" from "the engine declined" (busy or rate
        limited).
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 0;
        y = 32;
      };
      fieldConfig.defaults = {
        unit = "short";
        min = 0;
        custom = {
          drawStyle = "line";
          fillOpacity = 10;
        };
      };
      options.legend = {
        displayMode = "list";
        placement = "bottom";
        calcs = [
          "lastNotNull"
          "max"
        ];
      };
      targets = [
        {
          expr = ''ble_census_identify_runs_total{job="${job}"}'';
          legendFormat = "runs";
          refId = "A";
        }
        {
          expr = ''ble_census_identify_ok_total{job="${job}"}'';
          legendFormat = "succeeded";
          refId = "B";
        }
        {
          expr = ''ble_census_identify_refused_total{job="${job}"}'';
          legendFormat = "refused";
          refId = "C";
        }
      ];
    }
    {
      id = 301;
      type = "timeseries";
      title = "Periodic advertising syncs";
      description = ''
        Tier 2: the board follows non-connectable periodic
        advertisement trains (e.g. Find My-style beacons) to read
        payloads a passive scan cannot see. `active` is how many syncs
        are held right now (4 slots); `made` counts syncs established
        since boot. A flat zero is normal in environments with no
        periodic advertisers.
      '';
      datasource = ds;
      gridPos = {
        h = 8;
        w = 12;
        x = 12;
        y = 32;
      };
      fieldConfig.defaults = {
        unit = "short";
        min = 0;
        custom = {
          drawStyle = "line";
          fillOpacity = 10;
        };
      };
      options.legend = {
        displayMode = "list";
        placement = "bottom";
        calcs = [
          "lastNotNull"
          "max"
        ];
      };
      targets = [
        {
          expr = ''ble_census_per_adv_syncs_active{job="${job}"}'';
          legendFormat = "active syncs";
          refId = "A";
        }
        {
          expr = ''ble_census_per_adv_synced_total{job="${job}"}'';
          legendFormat = "syncs made (total)";
          refId = "B";
        }
      ];
    }
  ];

  overviewRow = {
    id = 1;
    type = "row";
    title = "Overview";
    collapsed = false;
    gridPos = {
      h = 1;
      w = 24;
      x = 0;
      y = 0;
    };
    panels = [ ];
  };

  activityRow = {
    id = 2;
    type = "row";
    title = "RF neighbourhood";
    collapsed = false;
    gridPos = {
      h = 1;
      w = 24;
      x = 0;
      y = 6;
    };
    panels = [ ];
  };

  optInRow = {
    id = 3;
    type = "row";
    title = "Opt-in activity (identify, periodic sync)";
    collapsed = false;
    gridPos = {
      h = 1;
      w = 24;
      x = 0;
      y = 31;
    };
    panels = [ ];
  };

  censusDashboard = {
    uid = "myconfig-ble-census";
    title = "BLE ambient census";
    tags = [
      "myconfig"
      "observability"
      "bluetooth"
      "rf"
    ];
    schemaVersion = 39;
    version = 1;
    timezone = "browser";
    refresh = "1m";
    time = {
      from = "now-6h";
      to = "now";
    };
    templating.list = [ ];
    annotations.list = [ ];
    panels = [
      overviewRow
    ]
    ++ overviewPanels
    ++ [ activityRow ]
    ++ activityPanels
    ++ [ optInRow ]
    ++ optInPanels;
  };

  censusDashboardFile = pkgs.writeText "ble-census-dashboard.json" (builtins.toJSON censusDashboard);
in
{
  options.myconfig.observability.host.bleCensus = with lib; {
    provisionDashboard = mkOption {
      type = types.bool;
      default = true;
      description = ''
        Provision the "BLE ambient census" Grafana dashboard, which
        tracks the RF neighbourhood reported by a BLE observer board:
        live device count, advertisement rate, company/type breakdown,
        per-device RSSI, and the opt-in identify / periodic-sync
        activity.

        The dashboard depends on a vmagent scrape job named
        `ble-census`, added by
        `myconfig.observability.client.bleCensus.enable` on the host
        the board is plugged into.
      '';
    };
  };

  config = lib.mkIf (hostCfg.enable && censusCfg.provisionDashboard) {
    services.grafana.provision.dashboards.settings = {
      apiVersion = lib.mkDefault 1;
      providers = [
        {
          name = "myconfig-ble-census";
          type = "file";
          disableDeletion = true;
          updateIntervalSeconds = 60;
          # No folder, matching the other sensor dashboards (co2,
          # weather, temperature-humidity), which Grafana lists at the
          # top level.
          options.path = pkgs.runCommand "ble-census-dashboards" { } ''
            mkdir -p $out
            cp ${censusDashboardFile} $out/ble-census.json
          '';
        }
      ];
    };
  };
}
