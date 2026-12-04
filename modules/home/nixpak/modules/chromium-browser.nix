# Reusable Chromium-family NixPak builder (Brave, Brave Origin).
{
  lib,
  mkNixPak,
  buildEnv,
  makeDesktopItem,
  runCommandLocal,
  makeWrapper,
}: {
  package,
  appId,
  profile,
  command,
  desktopName,
  desktopFile ? command,
  icon ? desktopFile,
  startupWMClass ? desktopFile,
  media ? false,
  secretPortal ? true,
  hostLoopback ? false,
  privateWindowFlag ? "--incognito",
}: let
  enabledFeatures = lib.concatStringsSep "," (
    [
      "AcceleratedVideoDecodeLinuxGL"
      "AcceleratedVideoEncoder"
      "WaylandWindowDecorations"
    ]
    ++ lib.optional media "WebRtcPipeWireCamera"
    ++ lib.optional secretPortal "SecretPortalKeyProviderUseForEncryption"
  );

  flaggedPackage =
    runCommandLocal "${package.name}-nixpak-flags"
    {
      nativeBuildInputs = [makeWrapper];
    }
    ''
      mkdir -p $out/bin
      makeWrapper ${package}/bin/${command} $out/bin/${command} \
        --add-flags "--enable-features=${enabledFeatures}"
    '';

  wrapped = mkNixPak {
    config = {sloth, ...}: {
      imports = [
        ./desktop-base.nix
        ./network.nix
      ];

      app = {
        package = flaggedPackage;
        binPath = "bin/${command}";
      };

      flatpak = {inherit appId;};

      pasta = {
        enable = !hostLoopback;
        mode = "isolate";
      };

      portalGroups = {
        fileChooser = true;
        openUri = true;
        notifications = true;
        screenCast = media;
        camera = media;
        print = true;
        inhibit = media;
        inputMethod = true;
        secret = secretPortal;
      };

      desktopIntegration = {
        notifications = true;
        mpris = media;
        # Chromium/Brave register MPRIS under org.mpris.MediaPlayer2.chromium.instance*.
        extraMprisNames = [command "chromium"];
        accessibility = true;
      };

      bubblewrap = {
        sockets.pulse = media;
        bind = {
          rw = [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/${profile}"))
            sloth.xdgDownloadDir
          ];
          ro = [
            (sloth.concat' sloth.homeDir "/.config/mimeapps.list")
            (sloth.concat' sloth.homeDir "/.config/user-dirs.dirs")
            (sloth.concat' sloth.homeDir "/.pki/nssdb")
          ];
        };
      };
    };
  };

  exe = "${wrapped.config.script}/bin/${command}";

  assets = runCommandLocal "${command}-desktop-assets" {} ''
    mkdir -p $out/share
    for directory in icons pixmaps; do
      if [ -d ${package}/share/$directory ]; then
        ln -s ${package}/share/$directory $out/share/$directory
      fi
    done
  '';
in
  buildEnv {
    inherit (wrapped.config.script) name passthru;
    meta =
      wrapped.config.script.meta
      // {
        mainProgram = command;
      };
    paths = [
      wrapped.config.script
      assets
      (makeDesktopItem {
        name = desktopFile;
        inherit desktopName icon startupWMClass;
        genericName = "Web Browser";
        exec = "${exe} %U";
        terminal = false;
        startupNotify = true;
        categories = [
          "Network"
          "WebBrowser"
        ];
        mimeTypes = [
          "text/html"
          "application/xhtml+xml"
          "x-scheme-handler/http"
          "x-scheme-handler/https"
          "application/pdf"
        ];
        actions = {
          new-window = {
            name = "New Window";
            exec = "${exe} --new-window %U";
          };
          new-private-window = {
            name = "New Private Window";
            exec = "${exe} ${privateWindowFlag} %U";
          };
        };
        extraConfig.X-Flatpak = appId;
      })
    ];
  }
