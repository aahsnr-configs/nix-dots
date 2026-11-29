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
        command = "nautilus";
        class = "org.gnome.Nautilus";
        size = "65% 65%";
        margin = 50;
        animation = "fromBottom";
        unfocus = "hide";
      };
      "pi-code" = {
        command = "kitty --class pypr-pi -e pi";
        class = "pypr-pi";
        size = "92% 92%";
        margin = 50;
        animation = "fromRight";
        unfocus = "hide";
      };
      "codex-code" = {
        command = "kitty --class pypr-codex -e codex";
        class = "pypr-codex";
        size = "92% 92%";
        margin = 50;
        animation = "fromRight";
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
