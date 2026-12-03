{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua;
  pyprland = inputs.pyprland.packages.${pkgs.stdenv.hostPlatform.system}.pyprland;
  commands = [
    "noctalia"
    (lib.getExe' pyprland "pypr")
    "thunar --daemon"
    "${lib.getExe pkgs.xhost} +si:localuser:${config.home.username}"
  ];
in {
  # Home Manager handles D-Bus, the session target, udiskie and cliphist.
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
