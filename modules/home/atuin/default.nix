# Atuin encrypted shell history search & sync.
# Plain-English summary:
# - Stores searchable command history with fuzzy matching and vim-insert keys.
# - Disables self-update checks because NixOS/Home Manager manages the package version.
{config, ...}: let
  c = config.lib.stylix.colors.withHashtag;
in {
  programs.atuin = {
    enable = true;
    enableZshIntegration = true;
    settings = {
      auto_sync = true;
      update_check = false;
      sync_frequency = "10m";
      search_mode = "fuzzy";
      style = "auto";
      inline_height = 10;
      enter_accept = false;
      keymap_mode = "vim-insert";
      sync.records = true;
      theme.name = "flamingo-haze";
    };
    themes.flamingo-haze = {
      theme.name = "flamingo-haze";
      colors = {
        AlertInfo = c.base0B;
        AlertWarn = c.base09;
        AlertError = c.base08;
        Annotation = c.base0E;
        Base = c.base05;
        Guidance = c.base04;
        Important = c.base0F;
        Title = c.base0D;
      };
    };
  };
}
