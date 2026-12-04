# Fastfetch system information banner styled with custom ASCII art and Stylix Flamingo Haze colors.
{config, ...}: let
  c = config.lib.stylix.colors.withHashtag;
in {
  programs.fastfetch = {
    enable = true;
    settings = {
      "$schema" = "https://github.com/fastfetch-cli/fastfetch/raw/dev/doc/json_schema.json";
      logo = {
        type = "file";
        source = "${config.xdg.configHome}/fastfetch/art.txt";
        padding.right = 4;
        color = {
          "1" = c.base0D;
          "2" = c.base0E;
        };
      };
      display = {
        separator = "  ";
        color = {
          keys = c.base0D;
          output = c.base05;
          separator = c.base03;
          title = c.base0E;
        };
        percent.color = {
          green = c.base0B;
          yellow = c.base0A;
          red = c.base08;
        };
      };
      modules = [
        {
          type = "title";
          keyColor = c.base0D;
          outputColor = c.base0E;
        }
        {
          type = "custom";
          format = "{#${c.base03}}────────────────────────";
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
          format = "{#${c.base0D}}●  {#${c.base0E}}●  {#${c.base09}}●  {#${c.base0B}}●  {#${c.base0C}}●  {#${c.base0A}}●  {#${c.base08}}●";
        }
      ];
    };
  };

  xdg.configFile = {
    "fastfetch/art.txt".source = ./art.txt;
    "fastfetch/themes/flamingo-haze.jsonc".text = builtins.toJSON {
      logo.color = {
        "1" = c.base0D;
        "2" = c.base0E;
      };
      display.color = {
        keys = c.base0D;
        title = c.base0E;
      };
      display.percent.color = {
        green = c.base0B;
        yellow = c.base0A;
        red = c.base08;
      };
    };
  };
}
