{
  lib,
  pkgs,
  ...
}: {
  programs.kitty = {
    enable = true;
    shellIntegration.mode = null;
    settings = {
      shell = lib.getExe pkgs.zsh;
      editor = "nvim";
      shell_integration = "enabled";
      repaint_delay = 10;
      input_delay = 3;
      sync_to_monitor = true;
      allow_remote_control = "socket-only";
      listen_on = "unix:/tmp/kitty";
      font_family = "JetBrainsMono Nerd Font";
      bold_font = "auto";
      italic_font = "auto";
      bold_italic_font = "auto";
      font_size = 13.0;
      disable_ligatures = "never";
      enabled_layouts = "splits,stack,tall,fat,grid,horizontal,vertical";
      window_resize_step_cells = 2;
      window_resize_step_lines = 2;
      window_border_width = "1pt";
      window_margin_width = 2.0;
      single_window_margin_width = -1;
      window_padding_width = 1;
      adjust_column_width = 1;
      adjust_line_height = 1;
      draw_minimal_borders = true;
      hide_window_decorations = true;
      confirm_os_window_close = 0;
      inactive_text_alpha = 0.7;
      background_opacity = 0.95;
      cursor_trail = 3;
      cursor_trail_decay = "0.1 0.4";
      tab_bar_edge = "top";
      tab_bar_style = "powerline";
      tab_powerline_style = "slanted";
      tab_bar_align = "left";
      tab_activity_symbol = "\" ● \"";
      tab_title_template = "{fmt.fg.red}{bell_symbol}{activity_symbol}{fmt.fg.tab}{title[:30]}{title[30:] and '…'} [{index}]";
      active_tab_title_template = "{fmt.fg.red}{bell_symbol}{activity_symbol}{fmt.fg.tab}{title[:30]}{title[30:] and '…'} [{index}]";

      color0 = "#47464d";
      color1 = "#ffb4ab";
      color2 = "#c7c3e3";
      color3 = "#dfdaea";
      color4 = "#e4bbd0";
      color5 = "#b1cade";
      color6 = "#b2aebd";
      color7 = "#c9c5ce";
      color8 = "#928f97";
      color9 = "#ffcbc5";
      color10 = "#d7d3ff";
      color11 = "#f0ebff";
      color12 = "#ffc7e5";
      color13 = "#b6dcf9";
      color14 = "#c2bed3";
      color15 = "#e5e1e4";
      cursor = "#e5e1e4";
      cursor_text_color = "#141315";
      background = "#141315";
      foreground = "#e5e1e4";
      selection_foreground = "#c9c5ce";
      selection_background = "#47464d";
      active_border_color = "#c7c3e3";
      inactive_border_color = "#47464d";
      url_color = "#c7c3e3";
      active_tab_foreground = "#2f2e47";
      active_tab_background = "#c7c3e3";
      inactive_tab_foreground = "#c9c5ce";
      inactive_tab_background = "#47464d";
      cursor_trail_color = "#c9c5ce";
    };
    actionAliases.kitty_scrollback_nvim = "kitten ${pkgs.vimPlugins.kitty-scrollback-nvim}/python/kitty_scrollback_nvim.py";
    keybindings = {
      "alt+enter" = "new_window_with_cwd";
      "alt+w" = "close_window";
      "alt+v" = "launch --cwd=current --location=vsplit";
      "alt+s" = "launch --cwd=current --location=hsplit";
      "alt+z" = "toggle_layout stack";
      "alt+left" = "neighboring_window left";
      "alt+right" = "neighboring_window right";
      "alt+up" = "neighboring_window up";
      "alt+down" = "neighboring_window down";
      "ctrl+shift+alt+left" = "move_window left";
      "ctrl+shift+alt+right" = "move_window right";
      "ctrl+shift+alt+up" = "move_window up";
      "ctrl+shift+alt+down" = "move_window down";
      "alt+shift+left" = "resize_window wider 2";
      "alt+shift+right" = "resize_window narrower 2";
      "alt+shift+up" = "resize_window taller 2";
      "alt+shift+down" = "resize_window shorter 2";
      "alt+t" = "new_tab_with_cwd";
      "ctrl+shift+t" = "new_tab_with_cwd";
      "alt+n" = "set_tab_title";
      "alt+." = "next_tab";
      "alt+," = "previous_tab";
      "alt+1" = "goto_tab 1";
      "alt+2" = "goto_tab 2";
      "alt+3" = "goto_tab 3";
      "alt+q" = "close_tab";
      "ctrl+shift+h" = "kitty_scrollback_nvim";
      "ctrl+shift+g" = "kitty_scrollback_nvim --config ksb_builtin_last_cmd_output";
      "ctrl+shift+u" = "launch --type=background --cwd=current ${lib.getExe pkgs.vscodium} .";
      "ctrl+shift+y" = "launch --type=overlay-main --cwd=current yazi";
      "ctrl+alt+r" = "load_config_file";
    };
  };

  home.packages = [pkgs.vscodium];
  xdg.configFile = {
    "kitty/neighboring_window.py".source = ./neighboring_window.py;
    "kitty/relative_resize.py".source = ./relative_resize.py;
    "kitty/split_window.py".source = ./split_window.py;
  };
}
