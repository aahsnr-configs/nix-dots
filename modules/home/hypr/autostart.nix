# Hyprland session startup environment wiring and cursor initialization.
# Plain-English summary:
# - Exports all Hyprland session environment variables (`HYPRLAND_INSTANCE_SIGNATURE`, Wayland, cursor, Qt vars)
#   to `systemd --user` before `hyprland-session.target` starts `pyprland`, Noctalia, udiskie, and portals.
# - Applies Stylix cursor theme/size on startup because `greetd` + `noctalia-greeter` starts Hyprland directly.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua;
  setCursorCmd = "hyprctl setcursor ${config.stylix.cursor.name} ${toString config.stylix.cursor.size}";
  syncSessionEnv = pkgs.writeShellApplication {
    name = "hypr-sync-session-env";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.dbus
      pkgs.gnused
      pkgs.systemd
    ];
    text = ''
      his="''${HYPRLAND_INSTANCE_SIGNATURE:-}"
      [[ -n "$his" ]] || exit 0
      dbus-update-activation-environment --systemd HYPRLAND_INSTANCE_SIGNATURE WAYLAND_DISPLAY XDG_CURRENT_DESKTOP >/dev/null 2>&1 || true

      # If Hyprland respawned via watchdog, restart any IPC/Wayland client stuck on a stale
      # HYPRLAND_INSTANCE_SIGNATURE (or failed on Broken pipe) without touching a fresh boot.
      for unit in hyprswhkd.service pyprland.service noctalia.service udiskie.service network-manager-applet.service xdg-desktop-portal-hyprland.service emacs.service; do
        state=$(systemctl --user is-active "$unit" 2>/dev/null || true)
        if [[ "$state" == "failed" ]]; then
          systemctl --user restart --no-block "$unit" || true
          continue
        fi
        if [[ "$unit" == "hyprswhkd.service" && "$state" == "inactive" ]]; then
          if systemctl --user is-enabled "$unit" >/dev/null 2>&1; then
            systemctl --user start --no-block "$unit" || true
          fi
          continue
        fi
        pid=$(systemctl --user show -p MainPID --value "$unit" 2>/dev/null || true)
        if [[ -n "$pid" && "$pid" != "0" && -r "/proc/$pid/environ" ]]; then
          unit_his=$(tr '\0' '\n' < "/proc/$pid/environ" | sed -n 's/^HYPRLAND_INSTANCE_SIGNATURE=//p' | head -n 1 || true)
          if [[ -n "$unit_his" && "$unit_his" != "$his" ]]; then
            systemctl --user restart --no-block "$unit" || true
          fi
        fi
      done
    '';
  };
in {
  wayland.windowManager.hyprland = {
    systemd.variables = ["--all"];
    settings.on = [
      {
        _args = [
          "hyprland.start"
          (inline ''
            function()
              hl.exec_cmd(${lua setCursorCmd})
              hl.exec_cmd(${lua (lib.getExe syncSessionEnv)})
            end
          '')
        ];
      }
    ];
  };
}
