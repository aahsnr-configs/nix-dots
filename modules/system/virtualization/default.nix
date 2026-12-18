# Virtualization & container subsystem index (Podman/Distrobox, QEMU/KVM, VirtualBox, guest tools).
{...}: {
  imports = [
    ./podman.nix
    ./qemu.nix
    # Disabled by default to avoid local Cyberus VirtualBox-KVM C++/Qt compilation
    # (QEMU/KVM + libvirt + virt-manager is already configured and cached in ./qemu.nix).
    # ./virtualbox.nix
    ./vm-guest-services.nix
  ];
}
