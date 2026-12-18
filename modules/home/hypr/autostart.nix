# Commands launched automatically when Hyprland starts.
# Plain-English summary:
# - Starts `pypr` (Pyprland daemon for drop-down scratchpads, zoom, and expose).
# - Noctalia, udiskie, and portals are started as systemd user services instead of here.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua;
  inherit (pkgs) pyprland;
  commands = [
    "hyprctl setcursor ${config.stylix.cursor.name} ${toString config.stylix.cursor.size}"
    (lib.getExe' pyprland "pypr")
  ];
in {
  # Home Manager handles D-Bus, the session target, Noctalia, and udiskie.
  wayland.windowManager.hyprland = {
    systemd.variables = ["--all"];
    settings.on = [
      {
        _args = [
          "hyprland.start"
          (inline ''
            function()
              ${lib.concatMapStringsSep "\n  " (command: "hl.exec_cmd(${lua command})") commands}
            end
          '')
        ];
      }
    ];
  };
}
