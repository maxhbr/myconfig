# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  config,
  lib,
  ...
}:
let
  osCfg = config.myconfig.contacts;
in
{
  options.myconfig = with lib; {
    contacts = {
      enable = mkEnableOption "myconfig.contacts";

      syncer = mkOption {
        type = types.enum [ "vdirsyncer" ];
        default = "vdirsyncer";
        description = "Backend that keeps the local address books in sync.";
      };

      frequency = mkOption {
        type = types.nullOr types.str;
        default = null;
        example = "*:0/15";
        description = ''
          How often the syncer runs, as a systemd `OnCalendar` expression. The
          timer is shared with `myconfig.calendar`, which owns the default; leave
          this `null` when calendars are enabled as well.
        '';
      };

      basePath = mkOption {
        type = types.str;
        default = ".contacts";
        description = ''
          Directory holding the local address books. A relative path is relative
          to the home directory.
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
          cfg = config.myconfig.contacts;

          contactAccounts = lib.filterAttrs (_: a: a.contact != null) config.myconfig.accounts;

          toHomeManagerAccount =
            _name: account:
            let
              contact = account.contact;
              email = if account.email == null then { } else account.email;

              defaulted = own: fallback: if own != null then own else fallback;

              remote =
                if contact.remote == null then
                  null
                else
                  contact.remote
                  // {
                    userName = defaulted contact.remote.userName (email.userName or null);
                    passwordCommand = defaulted contact.remote.passwordCommand (email.passwordCommand or null);
                  };
            in
            lib.recursiveUpdate {
              inherit remote;
              vdirsyncer = {
                enable = cfg.syncer == "vdirsyncer" && remote != null && remote.url != null;
                inherit (contact) collections conflictResolution;
              };
            } contact.homeManagerOverwrites;

          homeManagerAccounts = lib.mapAttrs toHomeManagerAccount contactAccounts;

          haveAccounts = contactAccounts != { };

          syncEnabled =
            cfg.syncer == "vdirsyncer" && lib.any (a: a.vdirsyncer.enable) (lib.attrValues homeManagerAccounts);

          persistedPaths =
            tree:
            lib.map (name: config.accounts.contact.accounts.${name}.local.path) (
              lib.attrNames (lib.filterAttrs (_: a: a.contact.persistence == tree) contactAccounts)
            );
        in
        {
          options.myconfig.contacts = {
            enable = lib.mkOption {
              type = lib.types.bool;
              default = osCfg.enable;
              description = "Defaults to the NixOS-level `myconfig.contacts.enable`.";
            };
            syncer = lib.mkOption {
              type = lib.types.enum [ "vdirsyncer" ];
              default = osCfg.syncer;
              description = "Defaults to the NixOS-level `myconfig.contacts.syncer`.";
            };
            frequency = lib.mkOption {
              type = lib.types.nullOr lib.types.str;
              default = osCfg.frequency;
              description = "Defaults to the NixOS-level `myconfig.contacts.frequency`.";
            };
            basePath = lib.mkOption {
              type = lib.types.str;
              default = osCfg.basePath;
              description = "Defaults to the NixOS-level `myconfig.contacts.basePath`.";
            };
          };

          config = lib.mkIf (cfg.enable && haveAccounts && config.home.username == myconfig.user) {
            accounts.contact.basePath = cfg.basePath;
            accounts.contact.accounts = homeManagerAccounts;

            programs.vdirsyncer.enable = syncEnabled;
            services.vdirsyncer = lib.mkMerge [
              (lib.mkIf syncEnabled {
                enable = true;
                inherit (config.programs.vdirsyncer) package;
              })
              (lib.mkIf (syncEnabled && cfg.frequency != null) {
                frequency = cfg.frequency;
              })
            ];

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
