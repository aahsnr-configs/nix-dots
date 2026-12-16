# Hardened NixPak wrapper for Zoom Workplace.
# Drops ~/Git read-only access from the legacy zoom module, isolates loopback
# via pasta, passes /.flatpak-info into the inner FHS bwrap, and exposes
# /sys/class/drm ro so portal screen sharing does not crash.
{
  lib,
  pkgs,
  mkNixPak,
}: let
  appId = "us.zoom.Zoom";

  zoomPkg = pkgs.zoom-us.override {
    targetPkgs = p: [
      p.xdg-desktop-portal
      p.xdg-desktop-portal-hyprland
    ];
    buildFHSEnv = args:
      pkgs.buildFHSEnv (
        args
        // {
          extraBwrapArgs =
            (args.extraBwrapArgs or [])
            ++ [
              "--ro-bind /.flatpak-info /.flatpak-info"
            ];
        }
      );
  };

  wrapped = mkNixPak {
    config = {sloth, ...}: {
      imports = [
        ../modules/desktop-base.nix
        ../modules/network.nix
      ];

      app = {
        package = zoomPkg;
        binPath = "bin/zoom";
      };

      flatpak = {inherit appId;};
      pasta.mode = "isolate";

      desktopIntegration = {
        notifications = true;
        tray = true;
      };

      portalGroups = {
        fileChooser = true;
        openUri = true;
        notifications = true;
        screenCast = true;
        camera = true;
        inhibit = true;
        inputMethod = true;
      };

      bubblewrap = {
        sockets = {
          x11 = true;
          pulse = true;
        };
        env = {
          DISPLAY = sloth.envOr "DISPLAY" "";
          XAUTHORITY = sloth.envOr "XAUTHORITY" (sloth.concat' sloth.homeDir "/.Xauthority");
        };
        bind = {
          dev = [
            "/dev/video0"
            "/dev/video1"
            "/dev/video2"
            "/dev/video3"
          ];
          # zoomus.conf and zoom.conf live inside Zoom's private XDG_CONFIG_HOME
          # (~/.var/app/us.zoom.Zoom/config, already rw-bound by xdg-storage.nix)
          # so first-run creation and QSaveFile atomic renames succeed without EBUSY.
          rw = [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.zoom"))
            (sloth.mkdir (sloth.concat' sloth.xdgDocumentsDir "/Zoom"))
            sloth.xdgDownloadDir
          ];
        };
      };
    };
  };

  exe = lib.getExe wrapped.config.script;

  assets = pkgs.runCommandLocal "zoom-desktop-assets" {} ''
    mkdir -p $out/share
    for directory in icons pixmaps; do
      if [ -d ${zoomPkg}/share/$directory ]; then
        ln -s ${zoomPkg}/share/$directory $out/share/$directory
      fi
    done
  '';
in
  pkgs.buildEnv {
    inherit (wrapped.config.script) name passthru;
    meta =
      wrapped.config.script.meta
      // {
        mainProgram = "zoom";
      };
    paths = [
      wrapped.config.script
      assets
      (pkgs.makeDesktopItem {
        name = "Zoom";
        desktopName = "Zoom Workplace";
        comment = "Zoom Video Conference";
        exec = "${exe} %U";
        icon = "Zoom";
        terminal = false;
        startupWMClass = "zoom";
        categories = [
          "Network"
          "AudioVideo"
        ];
        mimeTypes = [
          "x-scheme-handler/zoommtg"
          "x-scheme-handler/zoomus"
          "application/x-zoom"
        ];
        extraConfig.X-Flatpak = appId;
      })
    ];
  }
