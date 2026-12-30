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
}: let
  # On hybrid Optimus laptops (zephyrus), forward PRIME offload env vars only when set
  # and bind /dev/nvidia* on demand so idle apps never wake the D3cold-suspended dGPU.
  primeEnvBwrap =
    pkgs.writers.writePython3Bin "bwrap"
    {
      flakeIgnore = ["E501"];
    }
    ''
      import os
      import sys

      REAL_BWRAP = "${pkgs.bubblewrap}/bin/bwrap"
      GPU_ENV_KEYS = (
          "__NV_PRIME_RENDER_OFFLOAD",
          "__NV_PRIME_RENDER_OFFLOAD_PROVIDER",
          "__GLX_VENDOR_LIBRARY_NAME",
          "__VK_LAYER_NV_optimus",
          "DRI_PRIME",
          "VK_ICD_FILENAMES",
          "VK_DRIVER_FILES",
          "VK_LOADER_DRIVERS_SELECT",
          "LIBVA_DRIVER_NAME",
      )
      NVIDIA_DEVS = (
          "/dev/nvidia0",
          "/dev/nvidiactl",
          "/dev/nvidia-modeset",
          "/dev/nvidia-uvm",
          "/dev/nvidia-uvm-tools",
          "/dev/nvidia-caps",
      )

      args = sys.argv[1:]
      if "--" in args:
          extra = []
          for key in GPU_ENV_KEYS:
              val = os.environ.get(key)
              if val:
                  extra += ["--setenv", key, val]
          sep = args.index("--")
          pre_sep = args[:sep]
          wants_nvidia = any((
              os.environ.get("__NV_PRIME_RENDER_OFFLOAD"),
              os.environ.get("__VK_LAYER_NV_optimus"),
              os.environ.get("__GLX_VENDOR_LIBRARY_NAME") == "nvidia",
          ))
          if wants_nvidia:
              for dev in NVIDIA_DEVS:
                  if dev not in pre_sep:
                      extra += ["--dev-bind-try", dev, dev]
          if extra:
              args[sep:sep] = extra

      os.execv(REAL_BWRAP, [REAL_BWRAP, *args])
    '';

  bindNvidiaStatically =
    config.gpu.enable
    && (!config.nixDots.hybridOptimus || config.nixDots.alwaysBindNvidia);
in {
  imports = [
    ./portal-groups.nix
    ./desktop-integration.nix
    ./xdg-storage.nix
  ];

  options.nixDots = {
    hybridOptimus = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Whether the host uses hybrid iGPU + NVIDIA PRIME offload with RTD3 D3cold.";
    };

    alwaysBindNvidia = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Always bind /dev/nvidia* on hybrid Optimus hosts (e.g. Blender CUDA/OptiX).";
    };

    cursor = {
      package = lib.mkOption {
        type = lib.types.package;
        default = pkgs.bibata-cursors;
        description = "Cursor theme package exposed inside NixPak sandboxes.";
      };
      name = lib.mkOption {
        type = lib.types.str;
        default = "Bibata-Modern-Ice";
        description = "Cursor theme name exposed inside NixPak sandboxes.";
      };
      size = lib.mkOption {
        type = lib.types.str;
        default = "24";
        description = "Cursor size exposed inside NixPak sandboxes.";
      };
    };

    icons.package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.papirus-icon-theme;
      description = "Icon theme package exposed inside NixPak sandboxes.";
    };
  };

  options.nixDots.primeEnvBwrap = lib.mkOption {
    type = lib.types.package;
    readOnly = true;
    internal = true;
    default = primeEnvBwrap;
    description = "Internal PRIME offload bwrap wrapper for hybrid Optimus hosts so app-specific bwrap wrappers can compose on top of it.";
  };

  config = {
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
      package = lib.mkIf (config.nixDots.hybridOptimus && config.gpu.enable) (lib.mkDefault primeEnvBwrap);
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

        # On NVIDIA-primary desktops (aevora) and CUDA-capable apps (Blender), bind
        # /dev/nvidia* statically. On hybrid Optimus (zephyrus), primeEnvBwrap binds
        # them on demand only when launched via `nvidia-offload` to preserve D3cold.
        dev = lib.optionals bindNvidiaStatically [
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
          config.nixDots.icons.package
          pkgs.adw-gtk3
          config.nixDots.cursor.package
        ];
        XCURSOR_PATH = "${config.nixDots.cursor.package}/share/icons:${pkgs.adwaita-icon-theme}/share/icons";
        XCURSOR_THEME = sloth.envOr "XCURSOR_THEME" config.nixDots.cursor.name;
        XCURSOR_SIZE = sloth.envOr "XCURSOR_SIZE" config.nixDots.cursor.size;
        HYPRCURSOR_THEME = sloth.envOr "HYPRCURSOR_THEME" config.nixDots.cursor.name;
        HYPRCURSOR_SIZE = sloth.envOr "HYPRCURSOR_SIZE" config.nixDots.cursor.size;
        XDG_SESSION_TYPE = "wayland";
        XDG_CURRENT_DESKTOP = sloth.envOr "XDG_CURRENT_DESKTOP" "Hyprland";
        WAYLAND_DISPLAY = sloth.envOr "WAYLAND_DISPLAY" "wayland-0";
        NIXOS_OZONE_WL = "1";
        NIXOS_XDG_OPEN_USE_PORTAL = "1";
        GTK_USE_PORTAL = "1";
        QT_QPA_PLATFORM = "wayland;xcb";
        QT_QPA_PLATFORMTHEME = sloth.envOr "QT_QPA_PLATFORMTHEME" "qt5ct";
        QT_STYLE_OVERRIDE = sloth.envOr "QT_STYLE_OVERRIDE" "";
      };
    };
  };
}
