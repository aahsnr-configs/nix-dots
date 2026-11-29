{config, ...}: {
  programs.fastfetch = {
    enable = true;
    settings = {
      "$schema" = "https://github.com/fastfetch-cli/fastfetch/raw/dev/doc/json_schema.json";
      logo = {
        type = "file";
        source = "${config.xdg.configHome}/fastfetch/art.txt";
        padding.right = 4;
        color = {
          "1" = "#c763e3";
          "2" = "#c863d3";
        };
      };
      display = {
        separator = "  ";
        color = {
          keys = "#c7c3e3";
          output = "#c0caf5";
          separator = "#414868";
          title = "#c8c4d3";
        };
        percent.color = {
          green = "#e4bbd0";
          yellow = "#c7c3e3";
          red = "#ffb4ab";
        };
      };
      modules = [
        {
          type = "title";
          keyColor = "#bb9af7";
          outputColor = "#bb9af7";
        }
        {
          type = "custom";
          format = "{##414868}────────────────────────";
        }
        "os"
        "kernel"
        "uptime"
        "packages"
        "shell"
        "wm"
        "terminal"
        "cpu"
        "gpu"
        "memory"
        "disk"
        "localip"
        {
          type = "custom";
          format = "{##7aa2f7}●  {##7dcfff}●  {##9ece6a}●  {##e0af68}●  {##f7768e}●  {##bb9af7}●  {##414868}●";
        }
      ];
    };
  };

  xdg.configFile = {
    "fastfetch/art.txt".source = ./art.txt;
    "fastfetch/themes/noctalia.jsonc".text = builtins.toJSON {
      logo.color = {
        "1" = "#c7c3e3";
        "2" = "#c8c4d3";
      };
      display.color = {
        keys = "#c7c3e3";
        title = "#c8c4d3";
      };
      display.percent.color = {
        green = "#e4bbd0";
        yellow = "#c7c3e3";
        red = "#ffb4ab";
      };
    };
  };
}
