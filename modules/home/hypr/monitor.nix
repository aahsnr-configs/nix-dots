# Hyprland monitor layout configuration.
# Plain-English summary:
# - On the `aevora` desktop, pins HDMI-A-5 to 4K 60Hz at 2x HiDPI scaling.
# - Any other monitor (including `zephyrus`'s built-in laptop panel and plugged-in displays)
#   automatically uses its preferred resolution and auto scaling.
{
  lib,
  osConfig ? null,
  ...
}: let
  isAevora = osConfig != null && (osConfig.networking.hostName or "") == "aevora";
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
