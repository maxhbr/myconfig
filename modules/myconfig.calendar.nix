# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  config,
  lib,
  ...
}:
let
  osCfg = config.myconfig.calendar;
in
{
  options.myconfig = with lib; {
    calendar = {
      enable = mkEnableOption "myconfig.calendar";

      clients = mkOption {
        type = types.listOf (types.enum [ "khal" ]);
        default = [ "khal" ];
        description = ''
          CLI calendar clients to enable. Client settings themselves
          (`programs.khal.locale`, `programs.khal.settings`) stay plain
          home-manager options and are not wrapped here.
        '';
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
          How often the syncer runs, as a systemd `OnCalendar` expression. The
          timer is shared with `myconfig.contacts`.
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

  config = {
    home-manager.sharedModules = [
      (
        {
          config,
          lib,
          myconfig,
          ...
        }:
        let
          # Mirrored so a pure home-manager module can switch the feature on;
          # the NixOS side provides the defaults.
          cfg = config.myconfig.calendar;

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
                  calendar.remote
                  // {
                    userName = defaulted calendar.remote.userName (email.userName or null);
                    passwordCommand = defaulted calendar.remote.passwordCommand (email.passwordCommand or null);
                  };
            in
            lib.recursiveUpdate {
              primary = calendar.primary;
              inherit (calendar) primaryCollection;
              inherit remote;
              vdirsyncer = {
                # `localReadOnly` stays at vdirsyncer's default (writable): a
                # read-only calendar in khal still gets server-side changes.
                enable = cfg.syncer == "vdirsyncer" && remote != null && remote.url != null;
                inherit (calendar) collections conflictResolution metadata;
              };
              khal = {
                enable = khalEnabled;
                # vdirsyncer stores collections in subdirectories of the account
                # path, which khal can only find through discovery.
                type = if calendar.collections == null then "calendar" else "discover";
                inherit (calendar) color readOnly;
                addresses = defaulted calendar.addresses ([ account.address ] ++ account.aliases);
              };
            } calendar.homeManagerOverwrites;

          homeManagerAccounts = lib.mapAttrs toHomeManagerAccount calendarAccounts;

          haveAccounts = calendarAccounts != { };

          syncEnabled =
            cfg.syncer == "vdirsyncer" && lib.any (a: a.vdirsyncer.enable) (lib.attrValues homeManagerAccounts);

          persistedPaths =
            tree:
            lib.map (name: config.accounts.calendar.accounts.${name}.local.path) (
              lib.attrNames (lib.filterAttrs (_: a: a.calendar.persistence == tree) calendarAccounts)
            );
        in
        {
          options.myconfig.calendar = {
            enable = lib.mkOption {
              type = lib.types.bool;
              default = osCfg.enable;
              description = "Defaults to the NixOS-level `myconfig.calendar.enable`.";
            };
            clients = lib.mkOption {
              type = lib.types.listOf (lib.types.enum [ "khal" ]);
              default = osCfg.clients;
              description = "Defaults to the NixOS-level `myconfig.calendar.clients`.";
            };
            syncer = lib.mkOption {
              type = lib.types.enum [ "vdirsyncer" ];
              default = osCfg.syncer;
              description = "Defaults to the NixOS-level `myconfig.calendar.syncer`.";
            };
            frequency = lib.mkOption {
              type = lib.types.str;
              default = osCfg.frequency;
              description = "Defaults to the NixOS-level `myconfig.calendar.frequency`.";
            };
            basePath = lib.mkOption {
              type = lib.types.str;
              default = osCfg.basePath;
              description = "Defaults to the NixOS-level `myconfig.calendar.basePath`.";
            };
          };

          config = lib.mkIf (cfg.enable && config.home.username == myconfig.user) {
            accounts.calendar = {
              basePath = cfg.basePath;
              accounts = homeManagerAccounts;
            };

            programs.khal.enable = khalEnabled && haveAccounts;

            programs.vdirsyncer.enable = syncEnabled;
            services.vdirsyncer = lib.mkIf syncEnabled {
              enable = true;
              inherit (config.programs.vdirsyncer) package;
              # mkDefault so an explicit `myconfig.contacts.frequency` wins over
              # this module's default for the shared timer.
              frequency = lib.mkDefault cfg.frequency;
            };

            myconfig.persistence.directories =
              persistedPaths "priv" ++ lib.optionals syncEnabled [ "${config.xdg.dataHome}/vdirsyncer" ];
            myconfig.persistence.work-directories = persistedPaths "work";
            myconfig.persistence.other-directories = persistedPaths "other";
            myconfig.persistence.cache-directories = persistedPaths "cache";
          };
        }
      )
    ];
  };
}
