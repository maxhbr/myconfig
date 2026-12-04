{
  pkgs,
  lib,
  config,
  ...
}:
{
  config = (
    lib.mkIf (config.myconfig.desktop.enable && config.myconfig.desktop.guiTerminal == "wezterm") {
      home-manager.sharedModules = [
        {
          programs.wezterm = {
            enable = true;
            extraConfig = ''
              local wezterm = require 'wezterm'
              return {
                keys = {
                  -- free Alt+Enter for TUI applications (pi-coding-agent)
                  { key = "Enter", mods = "ALT", action = wezterm.action.DisableDefaultAssignment },
                },
                -- slow down touchpad scrolling: one line per wheel event
                mouse_bindings = {
                  {
                    event = { Down = { streak = 1, button = { WheelUp = 1 } } },
                    mods = "NONE",
                    action = wezterm.action.ScrollByLine(-1),
                  },
                  {
                    event = { Down = { streak = 1, button = { WheelDown = 1 } } },
                    mods = "NONE",
                    action = wezterm.action.ScrollByLine(1),
                  },
                },
              }
            '';
          };
        }
      ];
    }
  );
}
