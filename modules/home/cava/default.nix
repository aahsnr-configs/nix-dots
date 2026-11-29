{lib, ...}: {
  programs.cava = {
    enable = true;
    settings.color.theme = "'noctalia'";
  };

  xdg.configFile."cava/themes/noctalia".text = lib.generators.toINI {} {
    color = {
      foreground = "'#c7c3e3'";
      gradient = 1;
      gradient_color_1 = "'#3a3852'";
      gradient_color_2 = "'#c7c3e3'";
      gradient_color_3 = "'#a5a2c1'";
      horizontal_gradient = 0;
      horizontal_gradient_color_1 = "'#3a3852'";
      horizontal_gradient_color_2 = "'#c7c3e3'";
      horizontal_gradient_color_3 = "'#a5a2c1'";
      horizontal_gradient_color_4 = "'#c7c3e3'";
      horizontal_gradient_color_5 = "'#3a3852'";
    };
  };
}
