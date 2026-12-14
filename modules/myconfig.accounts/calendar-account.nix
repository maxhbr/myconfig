# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# One calendar, declared either on an account
# (`myconfig.accounts.<name>.calendar`) or on its own
# (`myconfig.calendar.calendars.<name>`). Both call sites use this option
# module, so the two spellings cannot drift apart.
{ lib, ... }:
let
  inherit (lib) mkOption types;

  conflictResolutionType = types.either (types.enum [
    "remote wins"
    "local wins"
  ]) (types.listOf types.str);

  collectionsType = types.listOf (types.either types.str (types.listOf types.str));
in
{
  options = {
    primary = mkOption {
      type = types.bool;
      default = false;
      description = ''
        Whether this is the primary calendar. Only one account may be set as
        primary. home-manager derives khal's `default_calendar` from it, and
        khal refuses a read-only default even for `list`, so a primary must
        be writable (`readOnly = false`, the default). No primary means no
        default — listing works without one, but `khal new` needs the
        calendar named explicitly.
      '';
    };

    remote = mkOption {
      type = types.nullOr (
        types.submodule (
          { ... }:
          {
            options = {
              type = mkOption {
                type = types.enum [
                  "caldav"
                  "google_calendar"
                  "http"
                ];
                default = "caldav";
                description = ''
                  The type of the remote storage. `google_calendar` is
                  Google's CalDAV API via OAuth: it takes `tokenFile`,
                  `clientIdCommand` and `clientSecretCommand` instead of
                  `url`, `userName` and `passwordCommand`, and always
                  synchronizes a `collections` list.
                '';
              };

              url = mkOption {
                type = types.nullOr types.str;
                default = null;
                example = "https://cloud.example.org/remote.php/dav/calendars/jane/";
                description = ''
                  The URL of the remote storage. For `caldav` this has to be the
                  collection home or a single collection: discovery PROPFINDs it
                  first and, if it does not list collections, falls back to the
                  `calendar-home-set`/`addressbook-home-set` of the server's
                  principal, which not every server advertises (the symptom is
                  `Couldn't find home-set.`). The bare server root works for
                  `http` feeds only. Not set for `google_calendar`, which has a
                  fixed API endpoint.
                '';
              };

              tokenFile = mkOption {
                type = types.nullOr types.str;
                default = null;
                description = ''
                  File vdirsyncer persists the Google OAuth token in, required
                  for `google_calendar`. The file is created on first sync, so it
                  must live in a persistent tree.
                '';
              };

              clientIdCommand = mkOption {
                type = types.nullOr (types.listOf types.str);
                default = null;
                example = [
                  "pass"
                  "google/client_id"
                ];
                description = ''
                  Command that prints the Google OAuth client id, required for
                  `google_calendar`.
                '';
              };

              clientSecretCommand = mkOption {
                type = types.nullOr (types.listOf types.str);
                default = null;
                example = [
                  "pass"
                  "google/client_secret"
                ];
                description = ''
                  Command that prints the Google OAuth client secret, required
                  for `google_calendar`.
                '';
              };

              userName = mkOption {
                type = types.nullOr types.str;
                default = null;
                description = ''
                  The user name for the remote storage. Defaults to the
                  account's email user name.
                '';
              };

              passwordCommand = mkOption {
                type = types.nullOr (types.either types.str (types.listOf types.str));
                default = null;
                apply = p: if lib.isString p then lib.splitString " " p else p;
                example = "pass show caldav";
                description = ''
                  A command, which when run writes the remote password on
                  standard output. Defaults to the account's email password
                  command.
                '';
              };
            };
          }
        )
      );
      default = null;
      description = ''
        CalDAV server to synchronize this calendar with. Without a remote, the
        calendar stays local-only.
      '';
    };

    collections = mkOption {
      type = types.nullOr collectionsType;
      default = null;
      example = [
        "personal"
        [
          "work"
          "work-team"
          "Work"
        ]
      ];
      description = ''
        Collections to synchronize. A plain string uses the same name locally and
        remotely; a three-element list is `[ name remoteName localName ]`. With
        collections, each one lives in a subdirectory and khal reads the
        calendar in discovery mode. Required for `google_calendar`, whose
        storage refuses to run without one.
      '';
    };

    conflictResolution = mkOption {
      type = types.nullOr conflictResolutionType;
      default = null;
      example = "remote wins";
      description = ''
        What to do when both sides changed an item. A list is run as a command.
      '';
    };

    metadata = mkOption {
      type = types.nullOr (types.listOf types.str);
      default = null;
      description = ''
        Metadata keys `vdirsyncer metasync` synchronizes. Defaults to
        `[ "color" "displayname" ]`, or to `[ ]` for a remote of type `http`,
        which has no metadata to synchronize.
      '';
    };

    primaryCollection = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "Work";
      description = ''
        Local name of the collection khal opens by default. Required when the
        calendar has several collections.
      '';
    };

    readOnly = mkOption {
      type = types.bool;
      default = false;
      description = "Keep khal from modifying this calendar.";
    };

    color = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "light green";
      description = "Color used by khal to display events of this calendar.";
    };

    addresses = mkOption {
      type = types.nullOr (types.listOf types.str);
      default = null;
      description = ''
        Email addresses associated with this calendar, used by khal to look up
        the participation status. Defaults to the address and aliases of the
        account, and to `[ ]` when the calendar is not declared on an account.
      '';
    };

    persistence = mkOption {
      type = types.enum [
        "priv"
        "work"
        "other"
        "cache"
      ];
      default = "priv";
      description = ''
        Persistence tree the local copy lives in: `priv` (default), `work`,
        `other` or `cache`. The trees differ in which subvolume they are mounted
        from and whether they are backed up, see `myconfig.persistence`.
      '';
    };

    homeManagerOverwrites = mkOption {
      type = types.attrs;
      default = { };
      description = ''
        Attributes merged recursively onto the derived home-manager calendar
        account, for everything this option module does not expose itself.
      '';
    };
  };
}
