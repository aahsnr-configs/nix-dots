{lib}: {
  inline = lib.generators.mkLuaInline;
  lua = lib.generators.toLua {};
  bind = key: action: {_args = [key action];};
  mainMod = "SUPER";
  terminal = "kitty";
  browser = "brave";
  guiFileManager = "nautilus";
  editor = "emacsclient -c -a 'emacs'";
  ipc = "noctalia msg";
  pypr = "pypr";
}
