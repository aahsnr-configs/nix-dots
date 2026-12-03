{
  inputs,
  lib,
  pkgs,
  ...
}: let
  mkNixPak = inputs.nixpak.lib.nixpak {
    inherit lib pkgs;
  };

  zoomPkg = pkgs.zoom-us.override {
    hyprlandXdgDesktopPortalSupport = true;
  };

  sandboxedZoom = mkNixPak {
    config = {sloth, ...}: {
      app = {
        package = zoomPkg;
        binPath = "bin/zoom";
      };

      flatpak.appId = "us.zoom.Zoom";

      dbus.policies = {
        "org.freedesktop.portal.Desktop" = "talk";
        "org.freedesktop.portal.Documents" = "talk";
        "org.freedesktop.Notifications" = "talk";
        "org.freedesktop.ScreenSaver" = "talk";
        "org.kde.StatusNotifierWatcher" = "talk";
      };

      etc.sslCertificates.enable = true;
      gpu.enable = true;
      fonts.enable = true;
      locale.enable = true;
      timeZone.enable = true;

      bubblewrap = {
        network = true;
        newSession = true;
        dieWithParent = true;
        tmpfs = ["/tmp"];
        sockets = {
          wayland = true;
          pipewire = true;
          pulse = true;
        };
        # Isolate Zoom's $HOME away from ~/.ssh, ~/.gnupg, and personal files.
        env.HOME = sloth.concat' sloth.homeDir "/.local/share/nixpak/zoom";
        bind = {
          rw = [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/.local/share/nixpak/zoom"))
            (sloth.mkdir (sloth.concat' sloth.xdgCacheHome "/zoom"))
            [
              (sloth.concat' sloth.runtimeDir "/doc/by-app/us.zoom.Zoom")
              (sloth.concat' sloth.runtimeDir "/doc")
            ]
          ];
          ro = [
            (sloth.concat' sloth.homeDir "/Documents")
            (sloth.concat' sloth.homeDir "/Git")
            (sloth.concat' sloth.homeDir "/Downloads")
          ];
          dev = [
            "/dev/video0"
            "/dev/video1"
          ];
        };
      };
    };
  };
in {
  home.packages = [
    sandboxedZoom.config.env
  ];
}
