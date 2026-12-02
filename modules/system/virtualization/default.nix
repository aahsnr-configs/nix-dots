{...}: {
  imports = [
    ./podman.nix
    ./qemu.nix
    ./virtualbox.nix
    ./vm-guest-services.nix
  ];
}
