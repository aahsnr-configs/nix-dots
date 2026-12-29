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
    "4" = "papyrus-tree";
    "5" = "papyrus-tree";
    "6" = "papyrus-tree";
    "7" = "master";
    "8" = "master";
    "9" = "monocle";
    "10" = "leftscroll";
  };
}
