# Hyprland session environment variables (Wayland toolkit defaults, Stylix cursor, Qt theme, GPU vars).
# Plain-English summary:
# - Forces GTK, Qt, SDL, Clutter, and Electron apps onto native Wayland when available.
# - Sets Stylix cursor and Qt platform theme explicitly because `greetd` + `noctalia-greeter` launches
#   `start-hyprland` directly without a login shell (so `hm-session-vars.sh` is not pre-sourced).
# - Sets NVIDIA primary-GPU Wayland env vars ONLY on desktop (`aevora`), skipping laptop PRIME (`zephyrus`).
{
  config,
  lib,
  osConfig ? null,
  ...
}: let
  env = name: value: {_args = [name value];};
  cursorName = config.stylix.cursor.name;
  cursorSize = toString config.stylix.cursor.size;
  isNvidiaPrimary =
    osConfig
    != null
    && builtins.elem "nvidia" (osConfig.services.xserver.videoDrivers or [])
    && !(osConfig.hardware.nvidia.powerManagement.finegrained or false);
  isHybridOptimus =
    osConfig
    != null
    && (osConfig.hardware.nvidia.prime.offload.enable or false);
in {
  wayland.windowManager.hyprland.settings = {
    env =
      [
        (env "GDK_BACKEND" "wayland,x11,*")
        (env "QT_QPA_PLATFORM" "wayland;xcb")
        (env "SDL_VIDEODRIVER" "wayland,x11")
        (env "CLUTTER_BACKEND" "wayland")
        (env "XDG_SESSION_TYPE" "wayland")
        (env "XDG_SESSION_DESKTOP" "Hyprland")
        (env "XDG_CURRENT_DESKTOP" "Hyprland")
        (env "QT_QPA_PLATFORMTHEME" "qt5ct")
        (env "QT_WAYLAND_DISABLE_WINDOWDECORATION" "1")
        (env "ELECTRON_OZONE_PLATFORM_HINT" "auto")
        (env "XCURSOR_PATH" "${config.home.homeDirectory}/.icons:${config.home.homeDirectory}/.local/share/icons:/etc/profiles/per-user/${config.home.username}/share/icons:/run/current-system/sw/share/icons")
        (env "HYPRCURSOR_THEME" cursorName)
        (env "HYPRCURSOR_SIZE" cursorSize)
        (env "XCURSOR_THEME" cursorName)
        (env "XCURSOR_SIZE" cursorSize)
      ]
      ++ lib.optionals isNvidiaPrimary [
        (env "__GLX_VENDOR_LIBRARY_NAME" "nvidia")
        (env "LIBVA_DRIVER_NAME" "nvidia")
      ]
      ++ lib.optionals isHybridOptimus [
        (env "AQ_DRM_DEVICES" "/dev/dri/amd-igpu:/dev/dri/nvidia-dgpu")
      ];
  };
}
