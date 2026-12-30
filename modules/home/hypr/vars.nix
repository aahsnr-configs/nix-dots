# Shared Hyprland variables, workspace layouts, and Lua helper constructors imported across `modules/home/hypr/`.
{lib}: {
  inline = lib.generators.mkLuaInline;
  lua = lib.generators.toLua {};
  bind = key: action: {_args = [key action];};
  mainMod = "SUPER";
  terminal = "kitty";
  browser = "brave";
  guiFileManager = "luciole";
  editor = "emacsclient -c -a 'emacs'";
  ipc = "noctalia msg";
  pypr = "pypr";
  zephyrusEdpMode = "highrr";
  workspaceLayouts = {
    "1" = "papyrus";
    "2" = "papyrus";
    "3" = "papyrus";
    "4" = "papyrus";
    "5" = "papyrus";
    "6" = "papyrus";
  };
  # Abstract Material Design Nerd Font glyphs for workspaces 1-6 (non-app-specific).
  workspaceIcons = {
    "1" = "󰫢"; # nf-md-star_four_points
    "2" = "󰋘"; # nf-md-hexagon
    "3" = "󰜋"; # nf-md-rhombus
    "4" = "󰺻"; # nf-md-circle_double
    "5" = "󰔶"; # nf-md-triangle
    "6" = "󰝫"; # nf-md-decagram
  };
}
