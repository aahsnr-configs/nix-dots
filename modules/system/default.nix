{...}: {
  imports = [
    #./asus
    ./bluetooth
    ./fonts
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
    ./security
    ./sound
    ./stylix
    ./thunar
    ./users
    ./virtualization
    ./zram
    ../home/noctalia/greeter.nix
  ];
}
