# Cava terminal audio spectrum visualizer styled with the Flamingo Haze gradient from Stylix.
{
  config,
  lib,
  ...
}: let
  c = config.lib.stylix.colors.withHashtag;
in {
  programs.cava = {
    enable = true;
    settings.color.theme = "'flamingo-haze'";
  };

  xdg.configFile."cava/themes/flamingo-haze".text = lib.generators.toINI {} {
    color = {
      foreground = "'${c.base0D}'";
      gradient = 1;
      gradient_color_1 = "'${c.base02}'";
      gradient_color_2 = "'${c.base0E}'";
      gradient_color_3 = "'${c.base0D}'";
      gradient_color_4 = "'${c.base09}'";
      horizontal_gradient = 0;
      horizontal_gradient_color_1 = "'${c.base02}'";
      horizontal_gradient_color_2 = "'${c.base0E}'";
      horizontal_gradient_color_3 = "'${c.base0D}'";
      horizontal_gradient_color_4 = "'${c.base0E}'";
      horizontal_gradient_color_5 = "'${c.base02}'";
    };
  };
}
