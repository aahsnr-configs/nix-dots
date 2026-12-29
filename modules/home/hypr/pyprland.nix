# Pyprland plugin config (drop-down scratchpads and fallback window expose) and systemd user service.
# Plain-English summary:
# - `Super+P` -> `T` / `N` / `Y` toggles drop-down Kitty, Luciole, or Yazi overlays that auto-hide on unfocus.
# - `Super+Ctrl+B` triggers window expose (`hyprswhkdrc.nix`); cursor zoom uses Hyprland 0.57's native `cursor:zoom_factor` (`binds.nix`).
# - Scratchpads launch via `exec runapp --scope --slice=app.slice --` so they detach from `pyprland.service`'s
#   cgroup (surviving restarts) while preserving the exact spawned PID for Pyprland's `process_tracking`.
{
  lib,
  pkgs,
  ...
}: let
  runappBin = lib.getExe pkgs.runapp;
  runappScope = cmd: "exec ${runappBin} --scope --slice=app.slice -- ${cmd}";
  config = {
    pyprland.plugins = [
      "expose"
      "scratchpads"
    ];

    expose.include_special = false;

    scratchpads = {
      term = {
        command = runappScope "kitty --class kitty-dropterm";
        class = "kitty-dropterm";
        size = "70% 70%";
        margin = 50;
        animation = "fromTop";
        unfocus = "hide";
      };
      tuifm = {
        command = runappScope "luciole";
        # Omit `class` and track by spawned PID (`process_tracking = true`, default) with `lazy = true`
        # so Pyprland does not inject a global `dev.noctalia.luciole` windowrule hijacking regular windows.
        lazy = true;
        size = "65% 65%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
      };
      yazi = {
        command = runappScope "kitty --class pypr-yazi -e yazi";
        class = "pypr-yazi";
        size = "80% 80%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
      };
    };
  };
  cleanupStaleSock = pkgs.writeShellApplication {
    name = "pypr-cleanup-stale-sock";
    runtimeInputs = [pkgs.coreutils];
    text = ''
      his="''${HYPRLAND_INSTANCE_SIGNATURE:-}"
      rt="''${XDG_RUNTIME_DIR:-}"
      if [[ -n "$his" && -n "$rt" ]]; then
        rm -f "$rt/hypr/$his/.pyprland.sock"
      fi
    '';
  };
in {
  xdg.configFile."pypr/config.toml".source = (pkgs.formats.toml {}).generate "pypr-config.toml" config;

  systemd.user.services.pyprland = {
    Unit = {
      Description = "Pyprland Hyprland plugin daemon";
      PartOf = ["hyprland-session.target"];
      After = ["hyprland-session.target"];
      ConditionEnvironment = "HYPRLAND_INSTANCE_SIGNATURE";
    };
    Service = {
      ExecStartPre = lib.getExe cleanupStaleSock;
      ExecStart = lib.getExe' pkgs.pyprland "pypr";
      Restart = "on-failure";
      RestartSec = 2;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
