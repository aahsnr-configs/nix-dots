# Reusable Electron GUI NixPak builder (Ferdium, TickTick, Obsidian, etc.).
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
  command,
  desktopName,
  desktopFile ? command,
  icon ? desktopFile,
  genericName ? desktopName,
  comment ? "",
  startupWMClass ? desktopFile,
  categories ? ["Utility"],
  mimeTypes ? [],
  extraFlags ? [
    "--ozone-platform-hint=auto"
    "--enable-features=WaylandWindowDecorations"
  ],
  extraModules ? [],
  network ? true,
  hostLoopback ? false,
  tray ? false,
  pulse ? false,
  binName ? command,
  includeAssets ? true,
}: let
  flaggedPackage =
    runCommandLocal "${package.name}-${binName}-nixpak-flags"
    {
      nativeBuildInputs = [makeWrapper];
    }
    ''
      mkdir -p $out/bin
      makeWrapper ${package}/bin/${command} $out/bin/${binName} \
        ${lib.concatMapStringsSep " " (flag: "--add-flags ${lib.escapeShellArg flag}") extraFlags}
    '';

  wrapped = mkNixPak {
    config = {...}: {
      imports =
        [./desktop-base.nix]
        ++ lib.optional network ./network.nix
        ++ extraModules;

      app = {
        package = flaggedPackage;
        binPath = "bin/${binName}";
      };

      flatpak = {inherit appId;};

      pasta = lib.mkIf network {
        enable = !hostLoopback;
        mode = "isolate";
      };

      portalGroups = {
        fileChooser = true;
        openUri = true;
        notifications = true;
        inputMethod = true;
      };

      desktopIntegration = {
        notifications = true;
        inherit tray;
      };

      bubblewrap.sockets.pulse = pulse;
    };
  };

  exe = "${wrapped.config.script}/bin/${binName}";

  assets = runCommandLocal "${binName}-desktop-assets" {} ''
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
        mainProgram = binName;
      };
    paths =
      [
        wrapped.config.script
        (makeDesktopItem {
          name = desktopFile;
          inherit desktopName genericName comment icon startupWMClass categories mimeTypes;
          exec = "${exe} %U";
          terminal = false;
          startupNotify = true;
          extraConfig.X-Flatpak = appId;
        })
      ]
      ++ lib.optional includeAssets assets;
  }
