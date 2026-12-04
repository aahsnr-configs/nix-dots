# XDG Desktop Portals: lets sandboxed apps (NixPak/Flatpak) safely open file pickers,
# share screens, open links, and fetch encrypted secrets without full host access.
{...}: {
  xdg.portal = {
    enable = true;
    xdgOpenUsePortal = true;
    config.common = {
      # Use Hyprland portal first (screen share, etc.), falling back to GTK (file picker).
      default = ["hyprland" "gtk"];
      # Route Secret portal requests (used by Brave/Electron for v12 cookie encryption)
      # explicitly to GNOME Keyring, because neither Hyprland nor GTK implements Secret.
      "org.freedesktop.impl.portal.Secret" = ["gnome-keyring"];
    };
  };
}
