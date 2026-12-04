# Virtualization & container subsystem index (Podman/Distrobox, QEMU/KVM, VirtualBox, guest tools).
{...}: {
  imports = [
    ./podman.nix
    ./qemu.nix
    ./virtualbox.nix
    ./vm-guest-services.nix
  ];
}
