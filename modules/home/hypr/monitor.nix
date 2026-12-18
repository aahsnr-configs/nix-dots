# Hyprland monitor layout configuration.
# Plain-English summary:
# - On `aevora`, pins HDMI-A-5 to 4K 60Hz at 2x HiDPI scaling.
# - On `zephyrus`, pins eDP-1 to 1440p with auto scaling.
# - Any other monitor automatically uses its preferred resolution and auto scaling.
{
  lib,
  osConfig ? null,
  ...
}: let
  hostName =
    if osConfig != null
    then osConfig.networking.hostName or ""
    else "";
  isAevora = hostName == "aevora";
  isZephyrus = hostName == "zephyrus";
in {
  wayland.windowManager.hyprland.settings = {
    monitor =
      lib.optionals isAevora [
        {
          output = "HDMI-A-5";
          mode = "3840x2160@60";
          position = "0x0";
          scale = 2.0;
        }
      ]
      ++ lib.optionals isZephyrus [
        {
          output = "eDP-1";
          mode = "2560x1440";
          position = "0x0";
          scale = "auto";
        }
      ]
      ++ [
        {
          output = "";
          mode = "preferred";
          position = "auto";
          scale = "auto";
        }
      ];
  };
}
