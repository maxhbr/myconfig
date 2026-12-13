{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.myconfig;
in
{
  config = {
    home-manager.sharedModules = [
      (
        { config, lib, ... }:
        let
          inherit (lib)
            mkOption
            types
            ;
          myconfigEmailAccountsModule =
            { name, config, ... }:
            {
              options = {
                userName = mkOption {
                  type = types.nullOr types.str;
                  default = null;
                  description = ''
                    The server username of this account. This will be used as
                    the SMTP, IMAP, and JMAP user name.
                  '';
                };

                passwordCommand = mkOption {
                  type = types.nullOr (types.either types.str (types.listOf types.str));
                  default = null;
                  apply = p: if lib.isString p then lib.splitString " " p else p;
                  example = "secret-tool lookup email me@example.org";
                  description = ''
                    A command, which when run writes the account password on
                    standard output.
                  '';
                };
                signature = mkOption {
                  type = types.str;
                };
                flavor = mkOption {
                  type = types.enum [
                    "plain"
                    "gmail.com"
                  ];
                  default = "plain";
                };

                homeManagerEmailAccountOverwrites = mkOption {
                  type = types.attrs;
                  default = { };
                };
              };
            };
          myconfigCalendarRemoteModule =
            { ... }:
            {
              options = {
                type = mkOption {
                  type = types.enum [
                    "caldav"
                    "http"
                  ];
                  default = "caldav";
                  description = ''
                    The type of the remote storage. Only those that
                    authenticate with a URL and a password are supported.
                  '';
                };

                url = mkOption {
                  type = types.nullOr types.str;
                  default = null;
                  example = "https://cloud.example.org/remote.php/dav";
                  description = "The URL of the remote storage.";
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
                    A command, which when run writes the calendar password on
                    standard output. Defaults to the account's email password
                    command.
                  '';
                };
              };
            };
          myconfigCalendarAccountModule =
            { ... }:
            {
              options = {
                primary = mkOption {
                  type = types.bool;
                  default = false;
                  description = ''
                    Whether this is the primary calendar. Only one account may
                    be set as primary.
                  '';
                };

                remote = mkOption {
                  type = types.nullOr (types.submodule myconfigCalendarRemoteModule);
                  default = null;
                  description = ''
                    CalDAV server to synchronize this calendar with. Without a
                    remote, the calendar stays local-only.
                  '';
                };

                collections = mkOption {
                  type = types.nullOr (types.listOf (types.either types.str (types.listOf types.str)));
                  default = null;
                  example = [
                    "personal"
                    [
                      "work"
                      "Work"
                    ]
                  ];
                  description = ''
                    Collections to synchronize. A plain string uses the same
                    name locally and remotely; a two-element list maps a remote
                    name to a local one.
                  '';
                };

                readOnly = mkOption {
                  type = types.bool;
                  default = false;
                  description = "Keep the sync and the client from modifying this calendar.";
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
                    Email addresses associated with this calendar, used by khal
                    to look up the participation status. Defaults to the
                    account's address and aliases.
                  '';
                };
              };
            };
          myconfigAccountsModule =
            { name, config, ... }:
            {
              options = {
                primary = mkOption {
                  type = types.bool;
                  default = false;
                  description = ''
                    Whether this is the primary account. Only one account may be
                    set as primary.
                  '';
                };

                address = mkOption {
                  type = types.strMatching ".*@.*";
                  example = "jane.doe@example.org";
                  description = "The email address of this account.";
                };

                aliases = mkOption {
                  type = types.listOf types.str; # TODO: this is actually more complex
                  default = [ ];
                };

                realName = mkOption {
                  type = types.str;
                  example = "Jane Doe";
                  description = "Name displayed when sending mails.";
                };

                pgp-key-id = mkOption {
                  type = types.nullOr types.str;
                  default = null;
                };

                email = mkOption {
                  type = types.nullOr (types.submodule myconfigEmailAccountsModule);
                  default = null;
                };

                calendar = mkOption {
                  type = types.nullOr (types.submodule myconfigCalendarAccountModule);
                  default = null;
                  description = "Calendar of this account.";
                };
              };
            };
        in
        {
          options = {
            myconfig = {
              # NOTE: account *values* are consumed only for the main user
              # (`myconfig.user`, hardcoded `"mhuber"` in `flake.lib.nix`);
              # enforcement lives in `modules/myconfig.email/*` via
              # `config.home.username == myconfig.user` guards (same idiom as
              # `modules/programs.pass/default.nix`; `impermanence.nix` uses
              # the same check via a let-bound `user = myconfig.user` alias).
              accounts = lib.mkOption {
                type = types.attrsOf (types.submodule myconfigAccountsModule);
                default = { };
                description = "List of accounts.";
              };
            };
          };
        }
      )
    ];
  };
}
