# Bluetooth stack (BlueZ experimental) configuration.
# Plain-English summary:
# - Kept powered OFF at boot (`powerOnBoot = false`) to save battery and shrink wireless attack surface;
#   toggle it on demand from Noctalia (`Super+M` -> `B`).
# - Enables experimental battery reporting and fast headset/controller reconnection.
{pkgs, ...}: {
  hardware.bluetooth = {
    enable = true;
    powerOnBoot = false;
    package = pkgs.bluez-experimental;
    settings = {
      General = {
        Experimental = true;
        FastConnectable = true;
      };
    };
  };
}
