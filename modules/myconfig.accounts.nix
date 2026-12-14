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
          # Remote storage as understood by vdirsyncer. Only the storage types
          # that authenticate with a URL and a password are reachable.
          mkAccountRemoteModule =
            allowedTypes:
            { ... }:
            {
              options = {
                type = mkOption {
                  type = types.enum allowedTypes;
                  default = builtins.head allowedTypes;
                  description = "The type of the remote storage.";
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
                    A command, which when run writes the remote password on
                    standard output. Defaults to the account's email password
                    command.
                  '';
                };
              };
            };
          conflictResolutionType = types.either (types.enum [
            "remote wins"
            "local wins"
          ]) (types.listOf types.str);
          mkPersistenceOption = mkOption {
            type = types.enum [
              "priv"
              "work"
              "other"
              "cache"
            ];
            default = "priv";
            description = ''
              Persistence tree the local copy lives in: `priv` (default),
              `work`, `other` or `cache`. The trees differ in which
              subvolume they are mounted from and whether they are backed
              up, see `myconfig.persistence`.
            '';
          };
          collectionsType = types.listOf (types.either types.str (types.listOf types.str));
          mkHomeManagerOverwritesOption =
            what:
            mkOption {
              type = types.attrs;
              default = { };
              description = ''
                Attributes merged recursively onto the derived home-manager
                ${what} account, for everything this module does not expose
                itself.
              '';
            };
          myconfigContactAccountModule =
            { ... }:
            {
              options = {
                remote = mkOption {
                  type = types.nullOr (
                    types.submodule (mkAccountRemoteModule [
                      "carddav"
                      "http"
                    ])
                  );
                  default = null;
                  description = "CardDAV server to synchronize this address book with.";
                };

                collections = mkOption {
                  type = types.nullOr collectionsType;
                  default = null;
                  example = [
                    "private"
                    [
                      "work"
                      "work-team"
                      "Work"
                    ]
                  ];
                  description = ''
                    Collections to synchronize. A plain string uses the same name
                    locally and remotely; a three-element list is
                    `[ name remoteName localName ]`.
                  '';
                };

                conflictResolution = mkOption {
                  type = types.nullOr conflictResolutionType;
                  default = null;
                  example = "remote wins";
                  description = ''
                    What to do when both sides changed an item. A list is run as
                    a command.
                  '';
                };

                persistence = mkPersistenceOption;

                homeManagerOverwrites = mkHomeManagerOverwritesOption "contact";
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
                  type = types.nullOr (types.submodule ../lib/myconfig-calendar-account.nix);
                  default = null;
                  description = ''
                    Calendar of this account. An account is not needed for a
                    calendar that belongs to nobody in particular, see
                    `myconfig.calendar.calendars`.
                  '';
                };

                contact = mkOption {
                  type = types.nullOr (types.submodule myconfigContactAccountModule);
                  default = null;
                  description = "Address book of this account.";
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
