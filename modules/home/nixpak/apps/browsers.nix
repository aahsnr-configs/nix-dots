# NixPak wrappers for Chromium-family browsers: Brave and Brave Origin.
{
  pkgs,
  mkNixPak,
  braveHostLoopback ? true,
}: let
  mkChromium = pkgs.callPackage ../modules/chromium-browser.nix {inherit mkNixPak;};
in {
  brave = mkChromium {
    package = pkgs.brave;
    appId = "com.brave.Browser";
    profile = "BraveSoftware/Brave-Browser";
    command = "brave";
    desktopName = "Brave Web Browser";
    desktopFile = "brave";
    icon = "brave-browser";
    startupWMClass = "brave-browser";
    media = true;
    secretPortal = true;
    hostLoopback = braveHostLoopback;
  };

  brave-origin = mkChromium {
    package = pkgs.brave-origin;
    appId = "com.brave.Origin";
    profile = "BraveSoftware/Brave-Origin";
    command = "brave-origin";
    desktopName = "Brave Origin";
    desktopFile = "brave-origin";
    icon = "brave-origin";
    startupWMClass = "brave-origin";
    media = false;
    secretPortal = true;
    hostLoopback = false;
  };
}
