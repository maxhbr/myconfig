{
  config,
  pkgs,
  lib,
  myconfig,
  inputs,
  ...
}:
{
  imports = [
    (
      {
        lib,
        config,
        pkgs,
        ...
      }:
      {
        config = lib.mkIf (config.specialisation != { }) {
          # Config that should only apply to the default system, not the specialised ones
        };
      }
    )
  ];
  config = {
    # One `specialise-load-<name>` helper per declared specialisation,
    # so every host's own entries are loadable without hand-typing the
    # store path. Generated from `config.specialisation` so hosts that
    # add specialisations (host.thing's `ninfer`) get their script for
    # free.
    environment.systemPackages = [
      (pkgs.writeShellScriptBin "specialise-unload" "sudo /nix/var/nix/profiles/system/bin/switch-to-configuration test")
    ]
    ++ (map (
      name:
      pkgs.writeShellScriptBin "specialise-load-${name}" "sudo /nix/var/nix/profiles/system/specialisation/${name}/bin/switch-to-configuration test"
    ) (builtins.attrNames config.specialisation));
    specialisation = {
      experimental = {
        inheritParentConfig = true;
        configuration = {
        };
      };
    };
  };
}
