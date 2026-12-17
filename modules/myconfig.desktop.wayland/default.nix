# Copyright 2022 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
{
  pkgs,
  config,
  lib,
  myconfig,
  myconfigGui,
  ...
}:
let
  cfg = config.myconfig;
  nixosConfig = config;
  # Central gui-terminal mapping (registered by
  # modules/myconfig.desktop.guiTerminal, see
  # options.myconfig.desktop.guiTerminal).
  inherit (myconfigGui) guiTerminal;
in
{
  options.myconfig = with lib; {
    desktop.wayland = {
      wallpaper = mkOption {
        type = types.path;
        default = "${pkgs.my-wallpapers}/share/romben3.png";
      };
      launcherCommands = mkOption {
        type = types.listOf types.str;
        default = [ ];
        example = literalExpression ''
          [
            "firefox"
            "foot"
          ]
        '';
        description = lib.mdDoc ''
          List of commands to be shown in the launcher.
        '';
      };
      launcherRunOrRaise = mkOption {
        type = types.listOf (
          types.submodule {
            options = {
              appId = mkOption {
                # `null` (the default) derives the app-id from the first
                # command token — the common case where cli command and
                # app-id match (`thunderbird`, `firefox`).
                type = types.nullOr types.str;
                default = null;
                example = "signal";
                description = lib.mdDoc ''
                  The niri/sway window `app_id` to focus. `null` derives it
                  from the first token of `command`.
                '';
              };
              command = mkOption {
                type = types.str;
                example = "signal-desktop";
                description = lib.mdDoc ''
                  The full launcher command line, as it also appears in
                  `launcherCommands`.
                '';
              };
            };
          }
        );
        default = [ ];
        example = literalExpression ''
          [
            { command = "firefox"; }
            { appId = "signal"; command = "signal-desktop"; }
          ]
        '';
        description = lib.mdDoc ''
          Commands from `launcherCommands` that should be run-or-raised: when
          picked in the launcher, an already running window of that
          application is focused instead of a second instance being started.

          Each entry pairs the window `app_id` with the cli command; set
          `appId` whenever the two differ (Electron apps often report an
          app_id with a `-desktop` suffix stripped).

          Entries whose `command` is not in `launcherCommands` are ignored;
          an entry with extra arguments (e.g. `"thunderbird --profile work"`)
          only matches the launcher entry with exactly the same command line.
        '';
      };
      launcherRunOrRaiseCommand = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = lib.mdDoc ''
          Helper the launcher uses for `launcherRunOrRaise` entries, invoked as
          `<command> <app-id> <command...>`: focus a running instance of the
          app or spawn it. Set by the session module (niri provides
          `niri-run-or-raise`); when null, `launcherRunOrRaise` has no effect.
        '';
      };
      wlsunset = {
        latitude = mkOption {
          type = types.str;
          default = "48.3705";
          description = lib.mdDoc ''
            Latitude (decimal degrees) passed to wlsunset for the sun
            curve. Without coordinates wlsunset falls into static
            polar-night/midnight-sun states and never re-runs its
            gamma setup. Default: Augsburg, Germany.
          '';
        };
        longitude = mkOption {
          type = types.str;
          default = "10.8978";
          description = lib.mdDoc ''
            Longitude (decimal degrees) passed to wlsunset.
          '';
        };
        startupDelay = mkOption {
          type = types.int;
          default = 2;
          description = lib.mdDoc ''
            Seconds the wlsunset user service waits before the first
            bind, so kanshi can finish the login-time output
            reconfiguration.
          '';
        };
      };
      autostartCommands = mkOption {
        type = types.lines;
        default = ''
          # myswayidle 3600 &
          ${pkgs.playerctl}/bin/playerctld daemon &
          ${pkgs.swaybg}/bin/swaybg \
              -c '#556677' \
              -i '${cfg.desktop.wayland.wallpaper}' \
              >/dev/null 2>&1 &

          ${pkgs.foot}/bin/foot --server &
          # the terminal's --class sets the wayland app_id, which the niri/river
          # fullscreen window rules match on (`host-tmux-session`)
          ${
            lib.escapeShellArgs (guiTerminal {
              terminal = cfg.desktop.guiTerminal;
              name = "host-tmux-session";
              command = "host-tmux-session";
            })
          } \
              >/dev/null 2>&1 &

          ${pkgs.dbus}/bin/dbus-update-activation-environment --systemd --all
        '';
        # ${pkgs.dex}/bin/dex --autostart
      };

      selectedSessions = mkOption {
        type = types.listOf types.str;
        default = [ ];
        description = lib.mdDoc ''
          List of greet desktop environments, fist will be default
        '';
      };
      selectedGreeter = mkOption {
        type = types.enum [
          "tuigreet"
          "gtkgreet"
        ];
        default = "tuigreet";
        description = lib.mdDoc ''
          Choose the greeter to use
        '';
      };
      directLoginFirstSession = mkOption {
        type = types.bool;
        default = false;
      };
      sessions =
        let
          settingsFormat = pkgs.formats.toml { };
        in
        mkOption {
          type = settingsFormat.type;
          example = literalExpression ''
            {
              sway = {
                command = "''${pkgs.greetd.greetd}/bin/agreety --cmd sway";
              };
            }
          '';
          description = lib.mdDoc ''
            greetd configuration ([documentation](https://man.sr.ht/~kennylevinsen/greetd/))
            as a Nix attribute set.
          '';
        };
      notificationCenter = mkOption {
        type = types.enum [
          "swaync"
          "mako"
          "dunst"
        ];
        default = "mako";
        description = lib.mdDoc ''
          Notification center to use.
        '';
      };
    };
  };

  imports = [
    ./swaylock.nix
    ./services.greetd.nix
    ./programs.uwsm.nix
    # ./sharescreen.nix # wf-recorder does not build
    ./programs.waybar
    ./services.clipboard-sync.nix
    {
      home-manager.sharedModules = [
        {
          options.myconfig = with lib; {
            desktop.wayland = {
              enable = mkEnableOption "wayland";
            };
          };
        }
        (
          { config, lib, ... }:
          let
            launcherCommands = config.myconfig.desktop.wayland.launcherCommands;
            runOrRaise = config.myconfig.desktop.wayland.launcherRunOrRaise;
            runOrRaiseCommand = config.myconfig.desktop.wayland.launcherRunOrRaiseCommand;

            # Launcher entries that should focus an existing window instead of
            # spawning a second instance. Ignored while no session provides a
            # run-or-raise helper.
            runOrRaiseBranches =
              let
                entries =
                  if runOrRaiseCommand == null then
                    [ ]
                  else
                    lib.filter (entry: builtins.elem entry.command launcherCommands) runOrRaise;
                # The app-id to focus: the entry's explicit `appId`, else the
                # first command token (cli command and window id usually
                # coincide).
                appIdOf =
                  entry:
                  if entry.appId != null then entry.appId else builtins.head (lib.splitString " " entry.command);
              in
              lib.concatMapStrings (entry: ''
                ${lib.escapeShellArg entry.command})
                  ${runOrRaiseCommand} ${lib.escapeShellArg (appIdOf entry)} ${lib.escapeShellArgs (lib.splitString " " entry.command)} &> /dev/null &
                  ;;
              '') entries;
            myWofi = pkgs.writeShellScriptBin "my-wofi" ''
              choice="$(printf '%s\n' "${lib.escapeShellArgs launcherCommands}" |
                        tr ' ' '\n' |
                        sort |
                        ${pkgs.wofi}/bin/wofi --dmenu \
                             --prompt="Run:" \
                             --cache-file /dev/null)"

              [ -z "$choice" ] && exit 0
              case "$choice" in
                ${runOrRaiseBranches}
                *) ${pkgs.util-linux}/bin/setsid $choice >/dev/null 2>&1 & ;;
              esac
            '';
          in
          {
            options.myconfig = with lib; {
              desktop.wayland = {
                launcherCommands = mkOption {
                  type = types.listOf types.str;
                  default = [ ];
                  example = literalExpression ''
                    [
                      "firefox"
                      "foot"
                    ]
                  '';
                  description = lib.mdDoc ''
                    List of commands to be shown in the launcher.
                  '';
                };
                launcherRunOrRaise = mkOption {
                  type =
                    with types;
                    listOf (submodule {
                      options = {
                        appId = mkOption {
                          type = types.nullOr types.str;
                          default = null;
                          description = lib.mdDoc ''
                            The window `app_id` to focus; `null` derives it from
                            the first token of `command`.
                          '';
                        };
                        command = mkOption {
                          type = types.str;
                          description = lib.mdDoc ''
                            The full launcher command line, as it also appears
                            in `launcherCommands`.
                          '';
                        };
                      };
                    });
                  default = [ ];
                  description = lib.mdDoc ''
                    `launcherCommands` entries that run-or-raise instead of
                    spawning a second instance.
                  '';
                };
                launcherRunOrRaiseCommand = mkOption {
                  type = types.nullOr types.str;
                  default = null;
                  description = lib.mdDoc ''
                    Run-or-raise helper provided by the session module.
                  '';
                };
              };
            };
            config = {
              myconfig.desktop.wayland.launcherCommands = nixosConfig.myconfig.desktop.wayland.launcherCommands;
              myconfig.desktop.wayland.launcherRunOrRaise =
                nixosConfig.myconfig.desktop.wayland.launcherRunOrRaise;
              myconfig.desktop.wayland.launcherRunOrRaiseCommand =
                nixosConfig.myconfig.desktop.wayland.launcherRunOrRaiseCommand;
              home.packages = [ myWofi ];
            };
          }
        )
      ];
    }
  ];

  config = (
    lib.mkIf cfg.desktop.wayland.enable {
      services.greetd.enable = true;
      services.clipboard-sync.enable = false; # TODO: currently fails and creates a lot of log in systemctl
      environment.sessionVariables = {
        "NIXOS_OZONE_WL" = "1";
        "XDG_SESSION_TYPE" = "wayland";
        "SDL_VIDEODRIVER" = "wayland";
        # needs qt5.qtwayland in systemPackages
        "QT_QPA_PLATFORM" = "wayland";
        "QT_WAYLAND_DISABLE_WINDOWDECORATION" = "1";
        "ELECTRON_OZONE_PLATFORM_HINT" = "auto";
        # Fix for some Java AWT applications (e.g. Android Studio),
        # use this if they aren't displayed properly:
        "_JAVA_AWT_WM_NONREPARENTING" = "1";
      };

      # services.xserver.displayManager.sddm.wayland = true;
      # services.xserver.displayManager.gdm.wayland = true;
      services.libinput.enable = true;

      nixpkgs = {
        overlays = [
          # Disable some things that don’t cross compile
          # from https://github.com/matthewbauer/nixiosk/blob/7e6d1e1875ec5ae810e99fe5a1c814abdf56fecb/configuration.nix#L104
          (
            self: super:
            lib.optionalAttrs (super.stdenv.hostPlatform != super.stdenv.buildPlatform) {
              gtk3 = super.gtk3.override { cupsSupport = false; };
              mesa = super.mesa.override { eglPlatforms = [ "wayland" ]; };
            }
          )
        ];
      };

      home-manager.sharedModules = [
        { myconfig.desktop.wayland.enable = true; }
        ./home-manager.kanshi.nix
        ./home-manager.swaync.nix
        ./home-manager.mako.nix
        ./home-manager.foot.nix
        ./home-manager.ghostty.nix
        ./home-manager.wayvnc.nix
        ./home-manager.wprs.nix
        ./home-manager.wlogout.nix
        ./home-manager.services.voxtype.nix
        {
          home.packages =
            with pkgs;
            [
              xwininfo # to find out if somenthing runs under xwayland
              wlopm
              way-displays
              wdisplays
              wlr-randr
              cage
              wofi
              bemenu
              wayshot
              # wf-recorder
              slurp
              grim
              (writeShellScriptBin "grim-region" ''
                output_dir="$HOME/_screenshots"
                old_dir="$output_dir/_old"
                mkdir -p "$output_dir"
                mkdir -p "$old_dir"

                echo "## clean up old screenshots ..."
                find "$output_dir" -maxdepth 1 -mtime +10 -type f -print -exec mv {} "$old_dir" \;

                out="$output_dir/$(date +%Y-%m-%d_%H-%M-%S).png"
                echo "## take screenshot: $out ..."
                GRIM_DEFAULT_DIR="$output_dir" ${grim}/bin/grim \
                  -g "$(${slurp}/bin/slurp)" \
                  "$out"
              '')
              (writeShellScriptBin "x_to_w" ''
                set -euo pipefail
                x_to_w_inner() {
                  local x_arg="''${1:-}"
                  local wl_arg="''${2:-}"
                  x11_clip=$(${xclip}/bin/xclip -selection "$x_arg" -o 2>/dev/null)
                  if [ $? -eq 0 ] && [ -n "$x11_clip" ]; then
                      # TODO: Handle types
                      echo -n "$x11_clip" | ${wl-clipboard}/bin/wl-copy "$wl_arg" 
                  fi
                }
                x_to_w_inner "clipboard" ""
                x_to_w_inner "primary" "--primary"
              '')
              (writeShellScriptBin "w_to_x" ''
                set -euo pipefail
                w_to_x_inner() {
                  local wl_arg="''${1:-}"
                  local x_arg="''${2:-}"
                  wayland_clip="$(${wl-clipboard}/bin/wl-paste $wl_arg 2>/dev/null)"
                  if [ $? -eq 0 ] && [ -n "$wayland_clip" ]; then
                      wayland_type="$(wl-paste -l | head -1 | tr -d '\n')"
                      if [ -n "$wayland_type" ]; then
                          echo -n "$wayland_clip" | ${xclip}/bin/xclip -i -t "$wayland_type" -selection $x_arg
                      else
                          echo -n "$wayland_clip" | ${xclip}/bin/xclip -i -selection $x_arg
                      fi
                  fi
                  
                }
                w_to_x_inner "" "clipboard"
                w_to_x_inner "--primary" "primary"
              '')
              wl-clipboard
              lswt # list Wayland toplevels
              # xdg-desktop-portal-wlr
              nomacs
              pcmanfm
              wev # Wayland event viewer
              qt5.qtwayland
            ]
            ++ [
              # wayvnc
              # waypipe
            ];
          xdg.configFile = {
            "way-displays/cfg.yaml".source = ./way-displays/cfg.yaml;
            "electron-flags.conf".text = ''
              --enable-features=UseOzonePlatform
              --ozone-platform=wayland
              --ozone-platform-hint=auto
              --enable-features=WaylandWindowDecorations
            '';
          };
          programs.waybar.enable = true;
          # mkDefault: a host opts in with a plain `services.kanshi.enable = true`
          # plus per-host profiles in hosts/host.<host>/kanshi/.
          services.kanshi.enable = lib.mkDefault false;
          # wlsunset runs as a systemd user service bound to
          # graphical-session.target (not as an autostart child): its
          # stderr lands in the journal, `systemctl --user restart
          # wlsunset` is the manual remedy, and the ExecStartPre sleep
          # de-races kanshi's login-time output reconfiguration — a
          # gamma request answered with `failed` is never retried by
          # wlsunset 0.4.0 unless the temperature changes, which the
          # coordinates-based sun curve now provides.
          services.wlsunset = {
            enable = true;
            inherit (cfg.desktop.wayland.wlsunset) latitude longitude;
          };
          systemd.user.services.wlsunset = {
            Service = {
              ExecStartPre = "${pkgs.coreutils}/bin/sleep ${toString cfg.desktop.wayland.wlsunset.startupDelay}";
              Restart = "on-failure";
              RestartSec = "5s";
            };
          };
          services.swaync.enable = cfg.desktop.wayland.notificationCenter == "swaync";
          services.mako.enable = cfg.desktop.wayland.notificationCenter == "mako";
          services.dunst.enable = cfg.desktop.wayland.notificationCenter == "dunst";
          services.random-background.enable = lib.mkForce false;
          services.screen-locker.enable = lib.mkForce false;
          programs.foot.enable = true;
        }
        {
          programs.wofi = {
            enable = true;
            settings = {
              mode = "run";
              location = "bottom-right";
              allow_markup = true;
              width = 250;
            };
          };
        }
      ];
      services.physlock.enable = lib.mkForce false;

      myconfig.desktop.wayland.launcherCommands = [
        "wdisplays"
        "pcmanfm"
      ];
      # app_id is `network.cycles.wdisplays`, matched as substring.
      myconfig.desktop.wayland.launcherRunOrRaise = [ { command = "wdisplays"; } ];
    }
  );
}
