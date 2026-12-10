# Pyprland plugin config (drop-down scratchpads, window expose, zoom magnify).
# Plain-English summary:
# - `Super+P` -> `T` / `N` / `Y` toggles drop-down Kitty, Luciole, or Yazi overlays that auto-hide on unfocus.
# - `Super+Ctrl+B` triggers window expose; `Super+Z` zooms the screen.
{pkgs, ...}: let
  config = {
    pyprland.plugins = [
      "expose"
      "scratchpads"
      "magnify"
      "layout_center"
      "toggle_special"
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

    layout_center = {
      margin = 60;
      offset = [0 30];
      next = "movefocus r";
      prev = "movefocus l";
      next2 = "movefocus d";
      prev2 = "movefocus u";
    };
  };
in {
  xdg.configFile."pypr/config.toml".source = (pkgs.formats.toml {}).generate "pypr-config.toml" config;
}
