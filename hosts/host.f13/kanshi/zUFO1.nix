# zUFO1 layout on f13, captured with `niri msg --json outputs`.
#
# Ordering constraint: this profile matches ANY U3824DW, so the
# serial-specific home profile (`desk`, FNGQZR3) must come first in
# services.kanshi.settings — kanshi picks the first matching profile in
# config order. The kanshi module (home-manager.kanshi.nix) imports
# hosts/host.f13/kanshi/*.nix so that alphabetical file order == profile
# priority order; keep this wildcard profile in a file that sorts AFTER
# any serial-specific U3824DW profile (the `z` prefix does that).
{ ... }:
{
  services.kanshi.settings = [
    {
      profile.name = "zUFO1";
      profile.outputs = [
        {
          criteria = "BOE NE135A1M-NY1 Unknown";
          mode = "2880x1920@120Hz";
          position = "0,0";
          scale = 1.3;
        }
        {
          criteria = "Dell Inc. DELL U3824DW *";
          mode = "3840x1600@60Hz";
          position = "2216,0";
          scale = 1.0;
        }
      ];
      # the U3824DW is silent; keep the Radeon HDMI audio card off so it
      # never grabs the default sink, and the internal speakers off
      profile.exec = [
        "kanshi-audio-card alsa_card.pci-0000_c1_00.1 off"
        "kanshi-audio-card alsa_card.pci-0000_c1_00.6 off"
        "powerprofilesctl set performance"
      ];
    }
  ];
}
