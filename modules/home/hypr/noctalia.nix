_: let
  primary = "rgb(c7c3e3)";
  surface = "rgb(141315)";
  secondary = "rgb(c8c4d3)";
  error = "rgb(ffb4ab)";
  onSecondary = "rgb(302f3a)";
  onSurface = "rgb(e5e1e4)";
  onError = "rgb(690005)";
in {
  wayland.windowManager.hyprland.settings = {
    config = {
      general.col = {
        active_border = primary;
        inactive_border = surface;
      };
      group = {
        col = {
          border_active = secondary;
          border_inactive = surface;
          border_locked_active = error;
          border_locked_inactive = surface;
        };
        groupbar = {
          col = {
            active = secondary;
            inactive = surface;
            locked_active = error;
            locked_inactive = surface;
          };
          text_color = onSecondary;
          text_color_inactive = onSurface;
          text_color_locked_active = onError;
          text_color_locked_inactive = onSurface;
        };
      };
    };
  };
}
