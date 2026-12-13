# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  config,
  lib,
  ...
}:
let
  cfg = config.myconfig.calendar;
in
{
  options.myconfig = with lib; {
    calendar = {
      enable = mkEnableOption "myconfig.calendar";

      clients = mkOption {
        type = types.listOf (types.enum [ "khal" ]);
        default = [ "khal" ];
        description = "CLI calendar clients to enable.";
      };

      syncer = mkOption {
        type = types.enum [ "vdirsyncer" ];
        default = "vdirsyncer";
        description = "Backend that keeps the local calendars in sync.";
      };

      frequency = mkOption {
        type = types.str;
        default = "*:0/15";
        description = ''
          How often the syncer runs, as a systemd `OnCalendar` expression.
        '';
      };

      basePath = mkOption {
        type = types.str;
        default = "calendars";
        description = ''
          Directory holding the local calendars. A relative path is relative to
          the home directory.
        '';
      };
    };
  };

  config = lib.mkIf cfg.enable {
    home-manager.sharedModules = [
      (
        {
          config,
          lib,
          myconfig,
          ...
        }:
        let
          khalEnabled = builtins.elem "khal" cfg.clients;

          calendarAccounts = lib.filterAttrs (_: a: a.calendar != null) config.myconfig.accounts;

          toHomeManagerAccount =
            _name: account:
            let
              calendar = account.calendar;
              email = if account.email == null then { } else account.email;

              defaulted = own: fallback: if own != null then own else fallback;

              remote =
                if calendar.remote == null then
                  null
                else
                  {
                    inherit (calendar.remote) type url;
                    userName = defaulted calendar.remote.userName (email.userName or null);
                    passwordCommand = defaulted calendar.remote.passwordCommand (email.passwordCommand or null);
                  };
            in
            {
              primary = calendar.primary;
              inherit remote;
              vdirsyncer = {
                enable = cfg.syncer == "vdirsyncer" && remote != null && remote.url != null;
                inherit (calendar) collections;
                localReadOnly = calendar.readOnly;
                metadata = [
                  "color"
                  "displayname"
                ];
              };
              khal = {
                enable = khalEnabled;
                inherit (calendar) color readOnly;
                addresses = defaulted calendar.addresses ([ account.address ] ++ account.aliases);
              };
            };

          homeManagerAccounts = lib.mapAttrs toHomeManagerAccount calendarAccounts;

          haveAccounts = calendarAccounts != { };

          syncEnabled =
            cfg.syncer == "vdirsyncer" && lib.any (a: a.vdirsyncer.enable) (lib.attrValues homeManagerAccounts);
        in
        {
          config = lib.mkIf (config.home.username == myconfig.user) {
            accounts.calendar = {
              basePath = cfg.basePath;
              accounts = homeManagerAccounts;
            };

            programs.khal.enable = khalEnabled && haveAccounts;

            programs.vdirsyncer.enable = syncEnabled;
            services.vdirsyncer = lib.mkIf syncEnabled {
              enable = true;
              inherit (config.programs.vdirsyncer) package;
              inherit (cfg) frequency;
            };

            myconfig.persistence.directories =
              lib.map (name: "${config.accounts.calendar.basePath}/${name}") (lib.attrNames homeManagerAccounts)
              ++ lib.optionals syncEnabled [ "${config.xdg.dataHome}/vdirsyncer" ];
          };
        }
      )
    ];
  };
}
