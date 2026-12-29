# NixPak wrappers for high-risk media, 3D, and P2P apps:
# Blender, mpv (with HM scripts bundled), imv (offline), and Transmission GTK.
{
  lib,
  pkgs,
  mkNixPak,
}: let
  blender = let
    appId = "org.blender.Blender";
    wrapped = mkNixPak {
      config = {sloth, ...}: {
        imports = [
          ../modules/desktop-base.nix
          ../modules/network.nix
        ];

        app = {
          package = pkgs.blender;
          binPath = "bin/blender";
        };

        flatpak = {inherit appId;};
        nixDots.alwaysBindNvidia = true;
        pasta.mode = "isolate";

        portalGroups = {
          fileChooser = true;
          openUri = true;
          notifications = true;
          inputMethod = true;
        };

        desktopIntegration = {
          notifications = true;
          accessibility = true;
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
          bind.rw = [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/blender"))
            sloth.xdgDocumentsDir
            sloth.xdgDownloadDir
            sloth.xdgPicturesDir
            sloth.xdgVideosDir
          ];
        };
      };
    };

    exe = lib.getExe wrapped.config.script;
    assets = pkgs.runCommandLocal "blender-desktop-assets" {} ''
      mkdir -p $out/share
      for directory in icons pixmaps; do
        if [ -d ${pkgs.blender}/share/$directory ]; then
          ln -s ${pkgs.blender}/share/$directory $out/share/$directory
        fi
      done
    '';
  in
    pkgs.buildEnv {
      inherit (wrapped.config.script) name passthru;
      meta =
        wrapped.config.script.meta
        // {
          mainProgram = "blender";
        };
      paths = [
        wrapped.config.script
        assets
        (pkgs.makeDesktopItem {
          name = "blender";
          desktopName = "Blender";
          genericName = "3D Creation Suite";
          comment = "3D modeling, animation, and rendering";
          exec = "${exe} %f";
          icon = "blender";
          terminal = false;
          startupNotify = true;
          startupWMClass = "Blender";
          categories = [
            "Graphics"
            "3DGraphics"
          ];
          mimeTypes = ["application/x-blender"];
          extraConfig.X-Flatpak = appId;
        })
      ];
    };

  mpvWithScripts = pkgs.mpv.override {
    scripts = with pkgs.mpvScripts; [
      mpris
      thumbnail
      sponsorblock
    ];
  };

  mpv = let
    appId = "io.mpv.Mpv";
    wrapped = mkNixPak {
      config = {sloth, ...}: {
        imports = [
          ../modules/desktop-base.nix
          ../modules/network.nix
        ];

        app = {
          package = mpvWithScripts;
          binPath = "bin/mpv";
        };

        flatpak = {inherit appId;};
        pasta.mode = "isolate";

        portalGroups = {
          fileChooser = true;
          openUri = true;
        };

        desktopIntegration.mpris = true;

        bubblewrap = {
          sockets.pulse = true;
          bind = {
            rw = [
              (sloth.mkdir (sloth.concat' sloth.xdgConfigHome "/mpv"))
              (sloth.mkdir (sloth.concat' sloth.xdgCacheHome "/mpv"))
              (sloth.mkdir (sloth.concat' sloth.xdgStateHome "/mpv"))
            ];
            ro = [
              sloth.xdgDesktopDir
              sloth.xdgDocumentsDir
              sloth.xdgDownloadDir
              sloth.xdgMusicDir
              sloth.xdgPicturesDir
              sloth.xdgVideosDir
              (sloth.concat' sloth.homeDir "/Tmp")
              "/run/media"
              (sloth.concat' sloth.xdgConfigHome "/yt-dlp")
            ];
          };
        };
      };
    };

    exe = lib.getExe wrapped.config.script;
    assets = pkgs.runCommandLocal "mpv-desktop-assets" {} ''
      mkdir -p $out/share
      for directory in icons pixmaps; do
        if [ -d ${mpvWithScripts}/share/$directory ]; then
          ln -s ${mpvWithScripts}/share/$directory $out/share/$directory
        fi
      done
    '';
  in
    pkgs.buildEnv {
      inherit (wrapped.config.script) name passthru;
      meta =
        wrapped.config.script.meta
        // {
          mainProgram = "mpv";
        };
      paths = [
        wrapped.config.script
        assets
        (pkgs.makeDesktopItem {
          name = "mpv";
          desktopName = "mpv Media Player";
          genericName = "Media Player";
          comment = "Play audio and video files";
          exec = "${exe} --player-operation-mode=pseudo-gui -- %U";
          icon = "mpv";
          terminal = false;
          startupNotify = true;
          startupWMClass = "mpv";
          categories = [
            "AudioVideo"
            "Audio"
            "Video"
            "Player"
          ];
          mimeTypes = [
            "application/ogg"
            "application/x-matroska"
            "audio/flac"
            "audio/mpeg"
            "audio/ogg"
            "audio/wav"
            "video/mp4"
            "video/quicktime"
            "video/webm"
            "video/x-matroska"
            "video/x-msvideo"
          ];
          extraConfig.X-Flatpak = appId;
        })
      ];
    };

  imv = let
    appId = "com.github.exec64.imv";
    wrapped = mkNixPak {
      config = {sloth, ...}: {
        imports = [../modules/desktop-base.nix];

        app = {
          package = pkgs.imv;
          binPath = "bin/imv";
        };

        flatpak = {inherit appId;};

        portalGroups = {
          fileChooser = true;
          openUri = true;
        };

        bubblewrap = {
          network = false;
          sockets.pulse = false;
          bind.ro = [
            (sloth.concat' sloth.xdgConfigHome "/imv")
            sloth.xdgDesktopDir
            sloth.xdgPicturesDir
            sloth.xdgDownloadDir
            sloth.xdgDocumentsDir
            sloth.xdgVideosDir
            (sloth.concat' sloth.homeDir "/Tmp")
            "/run/media"
          ];
        };
      };
    };

    exe = lib.getExe wrapped.config.script;

    imvDir = pkgs.writeShellScriptBin "imv-dir" ''
      if [ "$#" -ne 1 ]; then
        exec ${exe} "$@"
      fi
      exec ${exe} -n "$1" "$(${pkgs.coreutils}/bin/dirname "$1")"
    '';

    desktopItem = name: desktopName: exec:
      pkgs.makeDesktopItem {
        inherit name desktopName exec;
        genericName = "Image Viewer";
        comment = "View images offline";
        icon = "multimedia-photo-viewer";
        terminal = false;
        startupNotify = true;
        startupWMClass = "imv";
        categories = [
          "Graphics"
          "2DGraphics"
          "Viewer"
        ];
        mimeTypes = [
          "image/avif"
          "image/bmp"
          "image/gif"
          "image/heif"
          "image/jpeg"
          "image/jxl"
          "image/png"
          "image/svg+xml"
          "image/tiff"
          "image/webp"
        ];
        extraConfig.X-Flatpak = appId;
      };
  in
    pkgs.buildEnv {
      inherit (wrapped.config.script) name passthru;
      meta =
        wrapped.config.script.meta
        // {
          mainProgram = "imv";
        };
      paths = [
        wrapped.config.script
        imvDir
        (desktopItem "imv" "imv" "${exe} %F")
        (desktopItem "imv-dir" "imv-dir" "${lib.getExe imvDir} %F")
      ];
    };

  transmission = let
    appId = "com.transmissionbt.Transmission";
    wrapped = mkNixPak {
      config = {sloth, ...}: {
        imports = [
          ../modules/desktop-base.nix
          ../modules/network.nix
        ];

        app = {
          package = pkgs.transmission_4-gtk;
          binPath = "bin/transmission-gtk";
        };

        flatpak = {inherit appId;};
        pasta.mode = "isolate";

        portalGroups = {
          fileChooser = true;
          openUri = true;
          notifications = true;
          inputMethod = true;
        };

        desktopIntegration = {
          notifications = true;
          tray = true;
        };

        bubblewrap = {
          sockets.pulse = false;
          bind.rw = [
            (sloth.mkdir (sloth.concat' sloth.xdgConfigHome "/transmission"))
            sloth.xdgDownloadDir
          ];
        };
      };
    };

    exe = lib.getExe wrapped.config.script;
    assets = pkgs.runCommandLocal "transmission-desktop-assets" {} ''
      mkdir -p $out/share
      for directory in icons pixmaps; do
        if [ -d ${pkgs.transmission_4-gtk}/share/$directory ]; then
          ln -s ${pkgs.transmission_4-gtk}/share/$directory $out/share/$directory
        fi
      done
    '';
  in
    pkgs.buildEnv {
      inherit (wrapped.config.script) name passthru;
      meta =
        wrapped.config.script.meta
        // {
          mainProgram = "transmission-gtk";
        };
      paths = [
        wrapped.config.script
        assets
        (pkgs.makeDesktopItem {
          name = "transmission-gtk";
          desktopName = "Transmission";
          genericName = "BitTorrent Client";
          comment = "Download and share files over BitTorrent";
          exec = "${exe} %U";
          icon = "transmission";
          terminal = false;
          startupNotify = true;
          categories = [
            "Network"
            "FileTransfer"
            "P2P"
            "GTK"
          ];
          mimeTypes = [
            "application/x-bittorrent"
            "x-scheme-handler/magnet"
          ];
          actions = {
            Pause = {
              name = "Start Transmission with All Torrents Paused";
              exec = "${exe} --paused";
            };
            Minimize = {
              name = "Start Transmission Minimized";
              exec = "${exe} --minimized";
            };
          };
          extraConfig.X-Flatpak = appId;
        })
      ];
    };
in {
  inherit
    blender
    mpv
    mpvWithScripts
    imv
    transmission
    ;
}
