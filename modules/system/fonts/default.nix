# System font rendering settings and extra font families.
# Core UI fonts (Inter, JetBrainsMono Nerd Font, Noto Serif, Noto Color Emoji) and
# fontconfig.defaultFonts are already configured by Stylix in modules/system/stylix/.
{pkgs, ...}: {
  fonts = {
    enableGhostscriptFonts = true;
    enableDefaultPackages = true;
    fontconfig = {
      enable = true;
      # Crisp text rendering on LCD monitors.
      hinting = {
        enable = true;
        autohint = true;
        style = "full";
      };
      subpixel.rgba = "rgb";
      antialias = true;
    };

    # Extra fonts beyond what Stylix installs (Microsoft web fonts, coding fonts, Nerd icons).
    packages = with pkgs; [
      corefonts
      jetbrains-mono
      nerd-fonts.ubuntu
      nerd-fonts.ubuntu-mono
      nerd-fonts.jetbrains-mono
      nerd-fonts.sauce-code-pro
      nerd-fonts.symbols-only
    ];
  };
}
