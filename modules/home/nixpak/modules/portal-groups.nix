# Granular opt-in xdg-desktop-portal capabilities via xdg-dbus-proxy method rules.
{
  config,
  lib,
  ...
}: let
  groups = {
    fileChooser = [
      "FileChooser.OpenFile"
      "FileChooser.SaveFile"
      "FileChooser.SaveFiles"
    ];
    openUri = [
      "OpenURI.OpenURI"
      "OpenURI.OpenFile"
      "OpenURI.OpenDirectory"
    ];
    notifications = [
      "Notification.AddNotification"
      "Notification.RemoveNotification"
    ];
    webkit = [
      "NetworkMonitor.GetStatus"
      "ProxyResolver.Lookup"
    ];
    screenCast = [
      "ScreenCast.CreateSession"
      "ScreenCast.SelectSources"
      "ScreenCast.Start"
      "ScreenCast.OpenPipeWireRemote"
    ];
    camera = [
      "Camera.AccessCamera"
      "Camera.OpenPipeWireRemote"
    ];
    print = [
      "Print.PreparePrint"
      "Print.Print"
    ];
    secret = ["Secret.RetrieveSecret"];
    inhibit = [
      "Inhibit.Inhibit"
      "Inhibit.CreateMonitor"
      "Inhibit.QueryEndResponse"
    ];
  };
in {
  options.portalGroups =
    lib.mapAttrs (name: _: lib.mkEnableOption "the ${name} desktop portal methods") groups
    // {
      inputMethod = lib.mkEnableOption "Fcitx and IBus input method portals";
    };

  config = {
    dbus.rules.call = {
      "org.freedesktop.portal.Desktop" = lib.concatLists (
        lib.mapAttrsToList (
          name: methods:
            lib.optionals config.portalGroups.${name} (
              map (method: "org.freedesktop.portal.${method}@/org/freedesktop/portal/desktop") methods
            )
        )
        groups
      );
      # Needed by GTK/Qt/Chromium file dialogs to ask xdg-document-portal where /doc is mounted.
      "org.freedesktop.portal.Documents" = lib.mkIf config.portalGroups.fileChooser [
        "org.freedesktop.portal.Documents.GetMountPoint@/org/freedesktop/portal/documents"
      ];
    };

    dbus.policies = lib.mkIf config.portalGroups.inputMethod {
      "org.freedesktop.portal.Fcitx" = "talk";
      "org.freedesktop.portal.IBus" = "talk";
    };
  };
}
