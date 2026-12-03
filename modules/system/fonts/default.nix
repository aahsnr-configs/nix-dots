{pkgs, ...}: {
  fonts = {
    enableGhostscriptFonts = true;
    enableDefaultPackages = true;
    fontconfig = {
      enable = true;
      defaultFonts = {
        emoji = ["Noto Color Emoji"];
        monospace = ["JetBrains Mono"];
        sansSerif = ["Inter"];
        serif = [
          "Noto Serif"
          "Noto Color Emoji"
        ];
      };
      hinting = {
        enable = true;
        autohint = true;
        style = "full";
      };
      subpixel.rgba = "rgb";
      antialias = true;
    };

    packages = with pkgs; [
      corefonts
      (google-fonts.override {fonts = ["Inter"];})
      jetbrains-mono
      nerd-fonts.jetbrains-mono
      nerd-fonts.sauce-code-pro
      nerd-fonts.symbols-only
      noto-fonts
    ];
  };
}
