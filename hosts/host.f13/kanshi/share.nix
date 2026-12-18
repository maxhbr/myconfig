# share layout on f13, captured with `niri msg --json outputs`
{ ... }:
{
  services.kanshi.settings = [
    {
      profile.name = "share";
      profile.outputs = [
        {
          criteria = "BOE NE135A1M-NY1 Unknown";
          mode = "2880x1920@120Hz";
          position = "0,1080";
          scale = 1.3;
        }
        {
          criteria = "Dell Inc. DELL U2715H GH85D89D01PS";
          mode = "1920x1080@60Hz";
          position = "175,0";
          scale = 1.0;
        }
      ];
      # presentation setup: keep the screen on while this profile is
      # active
      profile.exec = [ "set-idle-inhibitor on" ];
    }
  ];
}
