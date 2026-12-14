# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  config,
  lib,
  ...
}:
let
  osCfg = config.myconfig.calendar;

  calendarAccountModule = ./myconfig.accounts/calendar-account.nix;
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

      calendars = mkOption {
        type = types.attrsOf (types.submodule calendarAccountModule);
        default = { };
        description = ''
          Calendars that belong to no account: public `.ics` feeds, subscribed
          calendars, or standalone CalDAV accounts. They take the same options
          as `myconfig.accounts.<name>.calendar`, but inherit neither an address
          nor email credentials, so a public feed needs nothing but a
          `remote.url`.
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

          # Calendars declared on an account and calendars declared on their own
          # differ only in where their defaults come from (email identity and
          # credential fallbacks vs. no account at all).
          allCalendars =
            lib.mapAttrs (_: account: {
              inherit account;
              calendar = account.calendar;
            }) calendarAccounts
            // lib.mapAttrs (_: calendar: {
              account = { };
              inherit calendar;
            }) cfg.calendars;

          toHomeManagerAccount =
            _name: entry:
            let
              inherit (entry) account calendar;
              email = if account.email or null == null then { } else account.email;

              defaulted = own: fallback: if own != null then own else fallback;

              accountAddresses =
                lib.optional (account.address or null != null) account.address ++ (account.aliases or [ ]);

              # `google_calendar` has a fixed endpoint and OAuth instead of
              # url/credentials: HM forbids `url`, `userName` and
              # `passwordCommand` for that type (the remote storage carries
              # only `type`; `tokenFile` etc. land in the `vdirsyncer`
              # storage via the pair).
              remote =
                if calendar.remote == null then
                  null
                else if calendar.remote.type == "google_calendar" then
                  { inherit (calendar.remote) type; }
                else
                  {
                    inherit (calendar.remote) type url;
                    userName = defaulted calendar.remote.userName (email.userName or null);
                    passwordCommand = defaulted calendar.remote.passwordCommand (email.passwordCommand or null);
                  };

              isGoogle = calendar.remote != null && calendar.remote.type == "google_calendar";
            in
            lib.recursiveUpdate {
              primary = calendar.primary;
              inherit (calendar) primaryCollection;
              inherit remote;
              vdirsyncer = {
                # `localReadOnly` stays at vdirsyncer's default (writable): a
                # read-only calendar in khal still gets server-side changes.
                enable = cfg.syncer == "vdirsyncer" && remote != null && (isGoogle || remote.url != null);
                inherit (calendar) collections conflictResolution;
                metadata =
                  if calendar.metadata != null then
                    calendar.metadata
                  else if remote == null || remote.type == "http" then
                    [ ]
                  else
                    [
                      "color"
                      "displayname"
                    ];
              }
              // lib.optionalAttrs isGoogle {
                inherit (calendar.remote) tokenFile clientIdCommand clientSecretCommand;
              };
              khal = {
                enable = khalEnabled;
                # vdirsyncer stores collections in subdirectories of the account
                # path, which khal can only find through discovery.
                type = if calendar.collections == null then "calendar" else "discover";
                inherit (calendar) color readOnly;
                addresses = defaulted calendar.addresses accountAddresses;
              };
            } calendar.homeManagerOverwrites;

          homeManagerAccounts = lib.mapAttrs toHomeManagerAccount allCalendars;

          haveAccounts = allCalendars != { };

          syncEnabled =
            cfg.syncer == "vdirsyncer" && lib.any (a: a.vdirsyncer.enable) (lib.attrValues homeManagerAccounts);

          persistedPaths =
            tree:
            lib.map (name: config.accounts.calendar.accounts.${name}.local.path) (
              lib.attrNames (lib.filterAttrs (_: entry: entry.calendar.persistence == tree) allCalendars)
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
            calendars = lib.mkOption {
              type = lib.types.attrsOf (lib.types.submodule calendarAccountModule);
              default = osCfg.calendars;
              description = "Defaults to the NixOS-level `myconfig.calendar.calendars`.";
            };
          };

          config =
            let
              # khal refuses any read-only `default_calendar` at startup
              # (`critical: default_calendar may not be read_only!`), even for
              # `list`, which never writes. home-manager derives that default
              # from the primary calendar account (its `primaryCollection`,
              # else its name) whenever one exists, and a discovery-mode
              # primary fails the same way regardless of the discovered
              # collection's name (each inherits `readonly` from its section).
              # So the assertable condition is `primary && readOnly` on the
              # final merged account — `homeManagerOverwrites` included — and
              # khal being enabled at all. Explicit `khal.readOnly = false`
              # overrides make the account writable and pass this check.
              readOnlyDefaultCalendarAssertions =
                let
                  primaries = lib.filterAttrs (_: a: a.primary) homeManagerAccounts;
                in
                lib.optionals (khalEnabled && haveAccounts) (
                  lib.mapAttrsToList (name: a: {
                    assertion = !a.khal.readOnly;
                    message = "myconfig.calendar: primary calendar \"${name}\" is read-only, but home-manager derives khal's `default_calendar` from the primary account and khal refuses a read-only default at startup. Drop `primary` on it (and set `programs.khal.settings.default.highlight_event_days = true` to keep highlighting) or make it writable.";
                  }) primaries
                );

              # vdirsyncer's `google_calendar` storage refuses to run without a
              # collection (unlike caldav, which can discover a single one), and
              # its OAuth token file must survive reboots to avoid re-consent.
              assertions = lib.flatten (
                lib.mapAttrsToList (
                  name: entry:
                  let
                    remote = entry.calendar.remote;
                    isGoogle = remote != null && remote.type == "google_calendar";
                    msg =
                      what: "myconfig.calendar: calendar \"${name}\" has a `google_calendar` remote and needs ${what}.";
                  in
                  lib.optionals isGoogle (
                    lib.optional (entry.calendar.collections == null) {
                      assertion = false;
                      message = msg "`collections` (vdirsyncer refuses a collection-less Google storage)";
                    }
                    ++ lib.optional (remote.tokenFile == null) {
                      assertion = false;
                      message = msg "`remote.tokenFile` (vdirsyncer stores the OAuth token there)";
                    }
                    ++ lib.optional (remote.clientIdCommand == null || remote.clientSecretCommand == null) {
                      assertion = false;
                      message = msg "`remote.clientIdCommand` and `remote.clientSecretCommand`";
                    }
                  )
                ) allCalendars
              );
            in
            lib.mkIf (cfg.enable && config.home.username == myconfig.user) {
              assertions = assertions ++ readOnlyDefaultCalendarAssertions;

              accounts.calendar = {
                basePath = cfg.basePath;
                accounts = homeManagerAccounts;
              };

              programs.khal.enable = khalEnabled && haveAccounts;

              programs.vdirsyncer.enable = syncEnabled;
              services.vdirsyncer = lib.mkIf syncEnabled {
                enable = true;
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
