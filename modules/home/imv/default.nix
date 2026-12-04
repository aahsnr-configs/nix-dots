# imv offline Wayland image viewer (sandboxed via NixPak in modules/home/nixpak/apps/media.nix).
# Plain-English summary:
# - Replaces default keys with vim-style bindings (h/l prev/next, j/k pan, i/o zoom, r rotate, q quit).
{...}: {
  programs.imv = {
    enable = true;
    settings = {
      options.suppress_default_binds = true;
      aliases = {
        q = "quit";
        qa = "quit";
        w = "next";
        wq = "next";
        x = "next";
        first = "goto 1";
        last = "goto -1";
      };
      binds = {
        h = "prev";
        l = "next";
        j = "pan 0 50";
        k = "pan 0 -50";
        "<Shift+H>" = "pan -50 0";
        "<Shift+L>" = "pan 50 0";
        "<Shift+J>" = "pan 0 50";
        "<Shift+K>" = "pan 0 -50";
        g = "goto 1";
        "<Shift+G>" = "goto -1";
        "<plus>" = "zoom 1";
        "<minus>" = "zoom -1";
        "<Equals>" = "reset";
        "<Shift+W>" = "scaling full";
        "<Shift+E>" = "scaling full";
        i = "zoom 1";
        o = "zoom -1";
        r = "rotate by 90";
        "<Shift+R>" = "rotate by -90";
        f = "flip horizontal";
        "<Shift+F>" = "flip vertical";
        "<Ctrl+f>" = "fullscreen";
        "<Ctrl+v>" = "overlay";
        v = "overlay";
        "<Space>" = "overlay";
        "<colon>" = "command";
        t = "slideshow +1";
        "<Shift+T>" = "slideshow -1";
        "<Ctrl+w>" = "close";
        q = "quit";
        "<Shift+Z><Shift+Z>" = "quit";
        n = "next";
        "<Shift+N>" = "prev";
        p = "prev";
        "<Ctrl+d>" = "pan 0 200";
        "<Ctrl+u>" = "pan 0 -200";
        "<Home>" = "center";
        "<End>" = "center";
        "<PageUp>" = "prev";
        "<PageDown>" = "next";
        "<F11>" = "fullscreen";
        "<F1>" = "overlay";
        "1" = "goto 1";
        "2" = "goto 2";
        "3" = "goto 3";
        "4" = "goto 4";
        "5" = "goto 5";
        "6" = "goto 6";
        "7" = "goto 7";
        "8" = "goto 8";
        "9" = "goto 9";
        "0" = "goto -1";
      };
    };
  };
}
