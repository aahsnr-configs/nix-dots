{
  config,
  lib,
  pkgs,
  ...
}: let
  c = config.lib.stylix.colors.withHashtag;
  lucioleBin =
    if config.programs ? luciole && config.programs.luciole.package != null
    then lib.getExe config.programs.luciole.package
    else "luciole";
  vscodeBin =
    if config.programs ? vscode && config.programs.vscode.package != null
    then lib.getExe config.programs.vscode.package
    else "code";
  kittyScrollbackInit = pkgs.writeText "kitty-scrollback-init.lua" ''
    vim.opt.runtimepath:append("${pkgs.vimPlugins.kitty-scrollback-nvim}")
    require("kitty-scrollback").setup()
  '';
in {
  programs.kitty = {
    enable = true;
    settings = {
      shell = lib.getExe pkgs.zsh;
      editor = "nvim";
      repaint_delay = 10;
      input_delay = 3;
      sync_to_monitor = true;
      allow_remote_control = "socket-only";
      # Keep the remote-control socket inside user-private $XDG_RUNTIME_DIR instead of shared /tmp.
      listen_on = "unix:\${XDG_RUNTIME_DIR}/kitty";
      bold_font = "auto";
      italic_font = "auto";
      bold_italic_font = "auto";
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
      background_opacity = lib.mkForce 0.75;
      inactive_text_alpha = 0.7;
      cursor_trail = 3;
      cursor_trail_decay = "0.1 0.4";
      tab_bar_edge = "top";
      tab_bar_style = "powerline";
      tab_powerline_style = "slanted";
      tab_bar_align = "left";
      tab_activity_symbol = "\" ● \"";
      tab_title_template = "{fmt.fg.red}{bell_symbol}{activity_symbol}{fmt.fg.tab}{title[:30]}{title[30:] and '…'} [{index}]";
      active_tab_title_template = "{fmt.fg.red}{bell_symbol}{activity_symbol}{fmt.fg.tab}{title[:30]}{title[30:] and '…'} [{index}]";
    };
    # Append after Stylix's `include ...-base16-untitled.conf` so overrides take effect.
    extraConfig = lib.mkAfter ''
      # Distinctive Flamingo Haze terminal accents
      cursor ${c.base0D}
      cursor_text_color #3b2729
      cursor_trail_color ${c.base0E}
      active_border_color ${c.base0D}
      url_color ${c.base0E}
      active_tab_background ${c.base0D}
      active_tab_foreground #3b2729
      # Keep ANSI blue true to Flamingo-Haze.json terminal palette while base0D drives UI accents
      color4 #a3b2d2
      color12 #b6c2e0
    '';
    actionAliases.kitty_scrollback_nvim = "kitten ${pkgs.vimPlugins.kitty-scrollback-nvim}/python/kitty_scrollback_nvim.py --nvim-args --clean --noplugin -n -u ${kittyScrollbackInit}";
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
      "ctrl+shift+f" = "launch --type=background --cwd=current ${lucioleBin} .";
      "ctrl+shift+u" = "launch --type=background --cwd=current ${vscodeBin} .";
      "ctrl+shift+y" = "launch --type=overlay-main --cwd=current ${lib.getExe pkgs.yazi}";
      "ctrl+alt+r" = "load_config_file";
    };
  };
}
