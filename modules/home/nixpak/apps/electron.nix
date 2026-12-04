# NixPak wrappers for Electron messaging and task apps: Ferdium and TickTick.
{
  pkgs,
  mkNixPak,
}: let
  mkElectron = pkgs.callPackage ../modules/electron-app.nix {inherit mkNixPak;};
in {
  ferdium = mkElectron {
    package = pkgs.ferdium;
    appId = "org.ferdium.Ferdium";
    command = "ferdium";
    desktopName = "Ferdium";
    desktopFile = "ferdium";
    icon = "ferdium";
    genericName = "Messaging Aggregator";
    comment = "All your messaging services in one place";
    startupWMClass = "Ferdium";
    categories = [
      "Network"
      "InstantMessaging"
    ];
    tray = true;
    pulse = true;
    extraFlags = [
      "--ozone-platform-hint=auto"
      "--enable-features=WaylandWindowDecorations,WebRtcPipeWireCamera,SecretPortalKeyProviderUseForEncryption"
    ];
    extraModules = [
      ({sloth, ...}: {
        portalGroups = {
          screenCast = true;
          camera = true;
          inhibit = true;
          secret = true;
        };
        bubblewrap.bind.rw = [
          (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/Ferdium"))
          sloth.xdgDownloadDir
        ];
      })
    ];
  };

  ticktick = mkElectron {
    package = pkgs.ticktick;
    appId = "com.ticktick.TickTick";
    command = "ticktick";
    desktopName = "TickTick";
    desktopFile = "ticktick";
    icon = "ticktick";
    genericName = "Task Manager";
    comment = "To-do and task management";
    startupWMClass = "ticktick";
    categories = [
      "Office"
      "Calendar"
    ];
    tray = true;
    pulse = true;
    extraModules = [
      ({sloth, ...}: {
        bubblewrap.bind.rw = [
          (sloth.mkdir (sloth.concat' sloth.homeDir "/.config/ticktick"))
          sloth.xdgDownloadDir
        ];
      })
    ];
  };
}
