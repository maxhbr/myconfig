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
  options.myconfig = with lib; {
    desktop = {
      enable = mkEnableOption "myconfig.desktop";
      wayland.enable = mkEnableOption "myconfig.desktop.wayland";
      xserver.enable = mkEnableOption "myconfig.desktop.xserver == !myconfig.desktop.wayland";
      guiTerminal = mkOption {
        type = types.enum [
          "alacritty"
          "wezterm"
        ];
        default = "wezterm";
        description = ''
          The single terminal every generated `gui-*` wrapper
          (`gui-et-<host>`, `gui-<agent>-tmux`, `gui-aerc`, …) spawns.
          The chosen terminal is installed; the other variant's
          wrappers are not built at all.
        '';
      };
    };
  };
  config = lib.mkIf cfg.desktop.enable {
    myconfig.desktop.xserver.enable = !cfg.desktop.wayland.enable;
    services.xserver.enable = !cfg.desktop.wayland.enable;

    home-manager.sharedModules = [
      {
        programs.firefox.enable = lib.mkDefault true;
        home.packages =
          with pkgs;
          [
            libnotify
            xarchiver
            sxiv
            # kitty
            # the gui-terminal chosen via myconfig.desktop.guiTerminal is
            # added below; the other is not installed
            mupdf
            evince
            foliate
            xarchiver
            feh
            imagemagick
            # mplayer # unsuported on aarch
            playerctl # mpris media player command-line controller
            xdg-utils
          ]
          ++ (lib.optionals (cfg.desktop.guiTerminal == "alacritty") [ alacritty ]);
        xdg.mimeApps = {
          enable = true;
          defaultApplications."image/jpeg" = [ "sxiv.desktop" ];
          defaultApplications."image/png" = [ "sxiv.desktop" ];
          defaultApplications."x-scheme-handler/slack" = [ "slack.desktop" ];
        };
      }
    ];
    environment = {
      shellAliases = {
        file-roller = "${pkgs.xarchiver}/bin/xarchiver";
      };
    };
  };
}
