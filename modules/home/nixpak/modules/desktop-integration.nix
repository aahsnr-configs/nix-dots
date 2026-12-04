# Opt-in non-portal desktop D-Bus services (notifications, SNI tray, MPRIS, AT-SPI).
{
  config,
  lib,
  sloth,
  ...
}: let
  cfg = config.desktopIntegration;
  inherit (config.flatpak) appId;
  shortName = lib.last (lib.splitString "." appId);
in {
  options.desktopIntegration = {
    notifications = lib.mkEnableOption "native desktop notifications";
    tray = lib.mkEnableOption "StatusNotifier tray integration";
    mpris = lib.mkEnableOption "MPRIS media controls for this application";
    extraMprisNames = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [];
      description = "Additional MPRIS bus name suffixes (e.g. chromium for Chromium/Brave browsers).";
    };
    accessibility = lib.mkEnableOption "the accessibility bus and AT-SPI socket";
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.notifications {
      dbus.policies."org.freedesktop.Notifications" = "talk";
    })
    (lib.mkIf cfg.tray {
      dbus.policies =
        {
          "org.freedesktop.DBus" = "talk";
          "org.kde.StatusNotifierWatcher" = "talk";
        }
        // builtins.listToAttrs (
          lib.concatMap (
            id:
              map (
                instance:
                  lib.nameValuePair "org.kde.StatusNotifierItem-${toString id}-${toString instance}" "own"
              ) (lib.range 1 10)
          ) (lib.range 2 30)
        );
    })
    (lib.mkIf cfg.mpris {
      dbus.policies = builtins.listToAttrs (
        lib.concatMap (name: [
          (lib.nameValuePair "org.mpris.MediaPlayer2.${name}" "own")
          (lib.nameValuePair "org.mpris.MediaPlayer2.${name}.*" "own")
        ]) (lib.unique (
          [
            appId
            shortName
            (lib.toLower shortName)
          ]
          ++ cfg.extraMprisNames
        ))
      );
    })
    (lib.mkIf cfg.accessibility {
      dbus.policies."org.a11y.Bus" = "see";
      dbus.rules.call."org.a11y.Bus" = [
        "org.a11y.Bus.GetAddress@/org/a11y/bus"
        "org.freedesktop.DBus.Properties.Get@/org/a11y/bus"
      ];
      bubblewrap.bind.ro = [(sloth.concat' sloth.runtimeDir "/at-spi/bus")];
    })
  ];
}
