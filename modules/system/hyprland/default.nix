# System-level Hyprland Wayland compositor and matching XDG desktop portal.
# Uses the pinned `hyprland` flake input so the compositor and portal always stay version-matched.
{
  inputs,
  pkgs,
  ...
}: let
  hyprland = inputs.hyprland.packages.${pkgs.stdenv.hostPlatform.system};
in {
  programs.hyprland = {
    enable = true;
    package = hyprland.hyprland;
    portalPackage = hyprland.xdg-desktop-portal-hyprland;
  };
}
