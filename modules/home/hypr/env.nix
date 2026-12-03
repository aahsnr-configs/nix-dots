{config, ...}: let
  env = name: value: {_args = [name value];};
  cursorName = config.stylix.cursor.name;
  cursorSize = toString config.stylix.cursor.size;
in {
  wayland.windowManager.hyprland.settings = {
    env = [
      (env "GDK_BACKEND" "wayland,x11,*")
      (env "QT_QPA_PLATFORM" "wayland;xcb")
      (env "SDL_VIDEODRIVER" "wayland")
      (env "CLUTTER_BACKEND" "wayland")
      (env "XDG_SESSION_TYPE" "wayland")
      (env "XDG_SESSION_DESKTOP" "Hyprland")
      (env "XDG_CURRENT_DESKTOP" "Hyprland")
      (env "XDG_CURRENT_SESSION" "Hyprland")
      (env "QT_AUTO_SCREEN_SCALE_FACTOR" "1")
      (env "QT_WAYLAND_DISABLE_WINDOWDECORATION" "1")
      (env "GBM_BACKEND" "nvidia-drm")
      (env "__GLX_VENDOR_LIBRARY_NAME" "nvidia")
      (env "__GL_VRR_ALLOWED" "1")
      (env "LIBVA_DRIVER_NAME" "nvidia")
      (env "ELECTRON_OZONE_PLATFORM_HINT" "auto")
      (env "HYPRCURSOR_THEME" cursorName)
      (env "HYPRCURSOR_SIZE" cursorSize)
      (env "XCURSOR_THEME" cursorName)
      (env "XCURSOR_SIZE" cursorSize)
    ];
  };
}
