# Udiskie removable-drive automounter and Wayland tray icon.
# Plain-English summary:
# - Automatically mounts plugged-in USB drives under /run/media/$USER/.
# - Uses StatusNotifierItem (SNI) so its tray icon renders cleanly inside Noctalia on Wayland.
{...}: {
  xsession.preferStatusNotifierItems = true;

  services.udiskie = {
    enable = true;
    tray = "always";
    settings = {
      program_options = {
        udisks_version = 2;
        tray = true;
      };
    };
  };
}
