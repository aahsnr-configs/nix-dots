# Hyprland session startup environment wiring and cursor initialization.
# Plain-English summary:
# - Exports all Hyprland session environment variables (`HYPRLAND_INSTANCE_SIGNATURE`, Wayland, cursor, Qt vars)
#   to `systemd --user` before `hyprland-session.target` starts `pyprland`, Noctalia, udiskie, and portals.
# - Applies Stylix cursor theme/size on startup because `greetd` + `noctalia-greeter` starts Hyprland directly.
{
  config,
  lib,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua;
  setCursorCmd = "hyprctl setcursor ${config.stylix.cursor.name} ${toString config.stylix.cursor.size}";
in {
  wayland.windowManager.hyprland = {
    systemd.variables = ["--all"];
    settings.on = [
      {
        _args = [
          "hyprland.start"
          (inline ''
            function()
              hl.exec_cmd(${lua setCursorCmd})
            end
          '')
        ];
      }
    ];
  };
}
