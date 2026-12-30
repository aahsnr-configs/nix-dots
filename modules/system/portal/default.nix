# XDG Desktop Portals: lets sandboxed apps (NixPak/Flatpak) safely open file pickers,
# share screens, open links, and fetch encrypted secrets without full host access.
{
  inputs,
  pkgs,
  ...
}: let
  lucioleSlim = import ../../home/noctalia/luciole-package.nix {inherit inputs pkgs;};
in {
  xdg.portal = {
    enable = true;
    xdgOpenUsePortal = true;
    extraPortals = [
      lucioleSlim
      pkgs.xdg-desktop-portal-gtk
    ];
    config.common = {
      # Use Hyprland portal for screen share/shortcuts, falling back to GTK.
      default = ["hyprland" "gtk"];
      # Route system-wide Open/Save/Folder dialogs to Luciole (Stylix-themed with
      # Papirus-Dark icons, search, previews, and GVfs mounts), falling back to GTK.
      "org.freedesktop.impl.portal.FileChooser" = ["luciole" "gtk"];
      # Route Secret portal requests (used by Brave/Electron for v12 cookie encryption)
      # explicitly to GNOME Keyring, because neither Hyprland nor GTK implements Secret.
      "org.freedesktop.impl.portal.Secret" = ["gnome-keyring"];
    };
  };
}
