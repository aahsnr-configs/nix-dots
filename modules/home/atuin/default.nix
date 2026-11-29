_: {
  programs.atuin = {
    enable = true;
    enableZshIntegration = true;
    settings = {
      auto_sync = true;
      update_check = true;
      sync_frequency = "10m";
      search_mode = "fuzzy";
      style = "auto";
      inline_height = 10;
      enter_accept = false;
      keymap_mode = "vim-insert";
      sync.records = true;
      theme.name = "catppuccin-macchiato-lavender";
    };
    themes.catppuccin-macchiato-lavender = {
      theme.name = "catppuccin-macchiato-lavender";
      colors = {
        AlertInfo = "#a6da95";
        AlertWarn = "#f5a97f";
        AlertError = "#ed8796";
        Annotation = "#b7bdf8";
        Base = "#cad3f5";
        Guidance = "#939ab7";
        Important = "#ed8796";
        Title = "#b7bdf8";
      };
    };
  };
}
