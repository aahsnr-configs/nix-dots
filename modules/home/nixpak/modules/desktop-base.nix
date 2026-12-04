# Shared hardened desktop runtime for NixPak GUI applications on nix-dots.
# Plain-English summary:
# - Runs each GUI app inside its own Bubblewrap sandbox with an empty environment,
#   strict D-Bus filtering, isolated /tmp and /dev/shm, and no network by default.
# - Exposes Wayland, GPU (NVIDIA + DRI), audio, icons/cursors, and only the app's
#   own portal-granted documents directory (never other apps' portal files or /etc/machine-id).
{
  config,
  lib,
  pkgs,
  sloth,
  ...
}: {
  imports = [
    ./portal-groups.nix
    ./desktop-integration.nix
    ./xdg-storage.nix
  ];

  gpu = {
    enable = lib.mkDefault true;
    provider = "nixos";
  };

  locale.enable = true;
  timeZone.enable = true;

  dbus = {
    policies = {
      "${config.flatpak.appId}" = "own";
      "${config.flatpak.appId}.*" = "own";
    };
    rules.call."org.freedesktop.portal.Desktop" = [
      "org.freedesktop.DBus.Properties.Get@/org/freedesktop/portal/desktop"
      "org.freedesktop.DBus.Properties.GetAll@/org/freedesktop/portal/desktop"
      "org.freedesktop.portal.Settings.Read@/org/freedesktop/portal/desktop"
      "org.freedesktop.portal.Settings.ReadOne@/org/freedesktop/portal/desktop"
      "org.freedesktop.portal.Settings.ReadAll@/org/freedesktop/portal/desktop"
      "org.freedesktop.portal.Request.Close@/org/freedesktop/portal/desktop/request/*"
      "org.freedesktop.portal.Session.Close@/org/freedesktop/portal/desktop/session/*"
    ];
    rules.broadcast."org.freedesktop.portal.Desktop" = [
      "org.freedesktop.portal.Settings.SettingChanged@/org/freedesktop/portal/desktop"
      "@/org/freedesktop/portal/desktop/*"
    ];
  };

  bubblewrap = {
    network = lib.mkDefault false;
    newSession = true;
    dieWithParent = true;
    clearEnv = true;

    sockets = {
      wayland = true;
      x11 = lib.mkDefault false;
      pulse = lib.mkDefault true;
      pipewire = lib.mkDefault false;
    };

    bind = {
      rw = with sloth;
        [
          # Share per-app /tmp across launches of the same app for single-instance IPC.
          [
            (mkdir (concat' runtimeDir "/nixpak-${config.flatpak.appId}-tmp"))
            "/tmp"
          ]
        ]
        # Mount ONLY this app's per-app document portal view so it cannot see files
        # granted to other sandboxed apps, and so xdg-document-portal resolves paths cleanly.
        ++ lib.optional config.portalGroups.fileChooser [
          (concat' runtimeDir "/doc/by-app/${config.flatpak.appId}")
          (concat' runtimeDir "/doc")
        ];

      ro =
        [
          [
            "/etc/static/fonts"
            "/etc/fonts"
          ]
          "/etc/passwd"
          "/etc/group"
          "/etc/nsswitch.conf"
          "/etc/localtime"
          "/etc/zoneinfo"
          "/sys/devices/platform"
        ]
        ++ lib.optionals config.gpu.enable [
          "/etc/egl"
          "/etc/static/egl"
          "/sys/class/drm"
        ];

      # Both aevora (RTX 2080 Ti) and zephyrus (NVIDIA Optimus) require NVIDIA
      # device nodes alongside NixPak's /dev/dri mapping. Missing nodes are skipped.
      dev = lib.optionals config.gpu.enable [
        "/dev/nvidia0"
        "/dev/nvidiactl"
        "/dev/nvidia-modeset"
        "/dev/nvidia-uvm"
        "/dev/nvidia-uvm-tools"
        "/dev/nvidia-caps"
      ];
    };

    tmpfs = [
      "/dev/shm"
    ];

    env = {
      HOME = sloth.homeDir;
      USER = sloth.env "USER";
      LANG = sloth.envOr "LANG" "en_US.UTF-8";
      TZDIR = "/etc/zoneinfo";
      XDG_RUNTIME_DIR = sloth.runtimeDir;
      XDG_CACHE_HOME = sloth.xdgCacheHome;
      XDG_CONFIG_HOME = sloth.xdgConfigHome;
      XDG_DATA_HOME = sloth.xdgDataHome;
      XDG_STATE_HOME = sloth.xdgStateHome;
      XDG_DATA_DIRS = lib.makeSearchPath "share" [
        pkgs.shared-mime-info
        pkgs.adwaita-icon-theme
        pkgs.hicolor-icon-theme
        pkgs.bibata-cursors
      ];
      XCURSOR_PATH = "${pkgs.bibata-cursors}/share/icons:${pkgs.adwaita-icon-theme}/share/icons";
      XCURSOR_THEME = sloth.envOr "XCURSOR_THEME" "Bibata-Modern-Ice";
      XCURSOR_SIZE = sloth.envOr "XCURSOR_SIZE" "14";
      XDG_SESSION_TYPE = "wayland";
      XDG_CURRENT_DESKTOP = sloth.envOr "XDG_CURRENT_DESKTOP" "Hyprland";
      WAYLAND_DISPLAY = sloth.envOr "WAYLAND_DISPLAY" "wayland-0";
      NIXOS_OZONE_WL = "1";
      NIXOS_XDG_OPEN_USE_PORTAL = "1";
      GTK_USE_PORTAL = "1";
      QT_QPA_PLATFORM = "wayland;xcb";
      QT_QPA_PLATFORMTHEME = sloth.envOr "QT_QPA_PLATFORMTHEME" "qt6ct";
      QT_STYLE_OVERRIDE = sloth.envOr "QT_STYLE_OVERRIDE" "";
    };
  };
}
