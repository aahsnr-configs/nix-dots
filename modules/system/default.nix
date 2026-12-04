# Master list of active shared NixOS system modules imported by BOTH `aevora` and `zephyrus`.
# Commented lines (like `#./asus` and `#./thunar`) are intentionally disabled.
{...}: {
  imports = [
    #./asus
    ./bluetooth
    ./fonts
    ./gaming
    ./hardware
    ./hyprland
    ./kernel
    ./logind
    ./misc
    ./network
    ./nix
    ./openssh
    ./pkgs
    ./portal
    ./printing
    ./secrets
    ./security
    ./sound
    ./stylix
    #./thunar
    ./users
    ./virtualization
    ./zram
    ../home/noctalia/greeter.nix
  ];
}
