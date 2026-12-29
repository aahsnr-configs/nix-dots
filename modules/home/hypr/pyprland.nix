# Pyprland plugin config (drop-down scratchpads, window expose, zoom magnify) and systemd user service.
# Plain-English summary:
# - `Super+P` -> `T` / `N` / `Y` toggles drop-down Kitty, Luciole, or Yazi overlays that auto-hide on unfocus.
# - `Super+Ctrl+B` triggers window expose; `Super+Z` zooms the screen.
# - Managed as a restartable systemd user service bound to `hyprland-session.target`.
{
  lib,
  pkgs,
  ...
}: let
  config = {
    pyprland.plugins = [
      "expose"
      "scratchpads"
      "magnify"
    ];

    expose.include_special = false;

    scratchpads = {
      term = {
        command = "kitty --class kitty-dropterm";
        class = "kitty-dropterm";
        size = "70% 70%";
        margin = 50;
        animation = "fromTop";
        unfocus = "hide";
      };
      tuifm = {
        command = "luciole";
        # Omit `class` and track by spawned PID (`process_tracking = true`, default) with `lazy = true`
        # so Pyprland does not inject a global `dev.noctalia.luciole` windowrule hijacking regular windows.
        lazy = true;
        size = "65% 65%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
      };
      yazi = {
        command = "kitty --class pypr-yazi -e yazi";
        class = "pypr-yazi";
        size = "80% 80%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
      };
    };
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
      ExecStart = lib.getExe' pkgs.pyprland "pypr";
      Restart = "on-failure";
      RestartSec = 2;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
