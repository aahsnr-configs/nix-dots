# NetworkManager tray applet (GUI for the PIA WireGuard/OpenVPN profiles).
# Plain-English summary:
# - Shows every NetworkManager VPN profile (`PIA WG <region>`, `PIA OVPN <region>`) in the Noctalia tray.
# - Uses StatusNotifierItem (`--indicator`) like udiskie; `nm-connection-editor` is installed for edits.
# - Only enabled on hosts where the system module `nixDots.vpn.pia` is on.
{
  lib,
  osConfig ? null,
  pkgs,
  ...
}: {
  config = lib.mkIf (osConfig != null && (osConfig.nixDots.vpn.pia.enable or false)) {
    xsession.preferStatusNotifierItems = true;
    services.network-manager-applet.enable = true;
    home.packages = [pkgs.networkmanagerapplet];
  };
}
