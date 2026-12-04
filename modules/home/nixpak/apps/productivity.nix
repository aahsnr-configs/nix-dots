# NixPak wrappers for productivity & office apps: AppFlowy, ONLYOFFICE.
{
  lib,
  pkgs,
  mkNixPak,
  onlyofficeNetwork ? false,
}: let
  mkDesktopApp = {
    package,
    appId,
    command,
    desktopName,
    desktopFile ? command,
    icon ? desktopFile,
    genericName ? desktopName,
    comment ? "",
    startupWMClass ? desktopFile,
    categories ? ["Office"],
    mimeTypes ? [],
    extraModules ? [],
    network ? true,
    hostLoopback ? false,
  }: let
    wrapped = mkNixPak {
      config = {...}: {
        imports =
          [../modules/desktop-base.nix]
          ++ lib.optional network ../modules/network.nix
          ++ extraModules;

        app = {
          inherit package;
          binPath = "bin/${command}";
        };

        flatpak = {inherit appId;};

        pasta = lib.mkIf network {
          enable = !hostLoopback;
          mode = "isolate";
        };
      };
    };

    exe = "${wrapped.config.script}/bin/${command}";

    assets = pkgs.runCommandLocal "${command}-desktop-assets" {} ''
      mkdir -p $out/share
      for directory in icons pixmaps; do
        if [ -d ${package}/share/$directory ]; then
          ln -s ${package}/share/$directory $out/share/$directory
        fi
      done
    '';
  in
    pkgs.buildEnv {
      inherit (wrapped.config.script) name passthru;
      meta =
        wrapped.config.script.meta
        // {
          mainProgram = command;
        };
      paths = [
        wrapped.config.script
        assets
        (pkgs.makeDesktopItem {
          name = desktopFile;
          inherit desktopName genericName comment icon startupWMClass categories mimeTypes;
          exec = "${exe} %U";
          terminal = false;
          startupNotify = true;
          extraConfig.X-Flatpak = appId;
        })
      ];
    };
in {
  appflowy = mkDesktopApp {
    package = pkgs.appflowy;
    appId = "io.appflowy.AppFlowy";
    command = "appflowy";
    desktopName = "AppFlowy";
    desktopFile = "appflowy";
    icon = "appflowy";
    genericName = "Workspace & Notes";
    comment = "Open-source workspace for notes and tasks";
    startupWMClass = "appflowy";
    categories = ["Office"];
    mimeTypes = ["x-scheme-handler/appflowy-flutter"];
    network = true;
    extraModules = [
      ({sloth, ...}: {
        portalGroups = {
          fileChooser = true;
          openUri = true;
          notifications = true;
          inputMethod = true;
        };
        desktopIntegration.notifications = true;
        bubblewrap = {
          sockets.pulse = false;
          bind.rw = [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.local/share/AppFlowy"))
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/appflowy"))
            sloth.xdgDocumentsDir
          ];
        };
      })
    ];
  };

  onlyoffice-desktopeditors = let
    # Pass NixPak's /.flatpak-info into ONLYOFFICE's inner buildFHSEnv bwrap so
    # xdg-desktop-portal recognizes the sandboxed app ID cleanly.
    onlyofficePkg = pkgs.onlyoffice-desktopeditors.override {
      buildFHSEnv = args:
        pkgs.buildFHSEnv (
          args
          // {
            extraBwrapArgs =
              (args.extraBwrapArgs or [])
              ++ ["--ro-bind /.flatpak-info /.flatpak-info"];
          }
        );
    };
  in
    mkDesktopApp {
      package = onlyofficePkg;
      appId = "org.onlyoffice.desktopeditors";
      command = "onlyoffice-desktopeditors";
      desktopName = "ONLYOFFICE Desktop Editors";
      desktopFile = "onlyoffice-desktopeditors";
      icon = "onlyoffice-desktopeditors";
      genericName = "Office Suite";
      comment = "Create, view, and edit documents offline";
      startupWMClass = "DesktopEditors";
      categories = ["Office"];
      mimeTypes = [
        "application/msword"
        "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
        "application/vnd.ms-excel"
        "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
        "application/vnd.ms-powerpoint"
        "application/vnd.openxmlformats-officedocument.presentationml.presentation"
        "application/vnd.oasis.opendocument.text"
        "application/vnd.oasis.opendocument.spreadsheet"
        "application/vnd.oasis.opendocument.presentation"
      ];
      network = onlyofficeNetwork;
      extraModules = [
        ({sloth, ...}: {
          portalGroups = {
            fileChooser = true;
            openUri = true;
            print = true;
            inputMethod = true;
          };
          bubblewrap = {
            sockets = {
              x11 = true;
              pulse = false;
            };
            env = {
              DISPLAY = sloth.envOr "DISPLAY" "";
              XAUTHORITY = sloth.envOr "XAUTHORITY" (sloth.concat' sloth.homeDir "/.Xauthority");
            };
            bind.rw = [
              (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/onlyoffice"))
              (sloth.mkdir (sloth.concat' sloth.homeDir "/.local/share/onlyoffice"))
              sloth.xdgDocumentsDir
              sloth.xdgDownloadDir
            ];
          };
        })
      ];
    };
}
