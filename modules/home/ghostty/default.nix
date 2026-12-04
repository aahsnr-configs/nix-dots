{
  config,
  lib,
  pkgs,
  ...
}: let
  c = config.lib.stylix.colors.withHashtag;
in {
  programs.ghostty = {
    enable = true;
    enableZshIntegration = true;

    # Keep Stylix's Flamingo Haze base theme while matching Kitty's cursor and
    # true Flamingo-Haze.json ANSI blue overrides (base0D drives UI accents).
    themes.stylix = {
      cursor-color = lib.mkForce c.base0D;
      cursor-text = "#3b2729";
      palette = lib.mkForce [
        "0=${c.base00}"
        "1=${c.base08}"
        "2=${c.base0B}"
        "3=${c.base0A}"
        "4=#a3b2d2"
        "5=${c.base0E}"
        "6=${c.base0C}"
        "7=${c.base05}"
        "8=${c.base03}"
        "9=${c.base08}"
        "10=${c.base0B}"
        "11=${c.base0A}"
        "12=#b6c2e0"
        "13=${c.base0E}"
        "14=${c.base0C}"
        "15=${c.base07}"
      ];
    };

    settings = {
      command = lib.getExe pkgs.zsh;
      shell-integration = "zsh";

      # Cell spacing & appearance (mirrors modules/home/kitty)
      adjust-cell-width = 1;
      adjust-cell-height = 1;
      window-decoration = "none";
      window-padding-x = 2;
      window-padding-y = 2;
      window-padding-balance = true;
      confirm-close-surface = false;
      unfocused-split-opacity = 0.7;
      split-divider-color = c.base0D;

      # Cursor & tabs
      cursor-style = "block";
      cursor-style-blink = false;
      gtk-tabs-location = "top";
      gtk-titlebar = false;

      # Clipboard & links
      copy-on-select = true;
      clipboard-read = "allow";
      clipboard-write = "allow";
      clipboard-trim-trailing-spaces = true;
      link-url = true;

      # Mnemonic Alt-based multiplexer keybindings (mirrors modules/home/kitty)
      keybind = [
        # Window / split management
        "alt+enter=new_window"
        "alt+w=close_surface"
        "alt+v=new_split:right"
        "alt+s=new_split:down"
        "alt+z=toggle_split_zoom"

        # Split navigation
        "alt+arrow_left=goto_split:left"
        "alt+arrow_right=goto_split:right"
        "alt+arrow_up=goto_split:up"
        "alt+arrow_down=goto_split:down"

        # Split resizing (20px ~= 2 cells)
        "alt+shift+arrow_left=resize_split:left,20"
        "alt+shift+arrow_right=resize_split:right,20"
        "alt+shift+arrow_up=resize_split:up,20"
        "alt+shift+arrow_down=resize_split:down,20"

        # Tab management
        "alt+t=new_tab"
        "ctrl+shift+t=new_tab"
        "alt+n=prompt_surface_title"
        "alt+.=next_tab"
        "alt+,=previous_tab"
        "alt+1=goto_tab:1"
        "alt+2=goto_tab:2"
        "alt+3=goto_tab:3"
        "alt+q=close_tab"

        # Utilities & reload
        "ctrl+shift+h=write_scrollback_file:open"
        "ctrl+alt+r=reload_config"
      ];
    };
  };
}
