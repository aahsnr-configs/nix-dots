# Shared Hyprland variables and Lua helper constructors imported by `binds.nix`, `autostart.nix`, and `workspaces.nix`.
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
}
