# VirtualBox host setup using the KVM backend (Cyberus VirtualBox-KVM).
# - Avoids out-of-tree vboxdrv kernel module breakage on the CachyOS LTO kernel.
# - Allows QEMU/KVM and VirtualBox VMs to run simultaneously.
# - Note: Cyberus VirtualBox-KVM marks AMD hosts experimental (no nested virt); use QEMU/KVM on zephyrus for nested VMs.
# - Do NOT add `pkgs.virtualbox` to `environment.systemPackages` (breaks VM launch).
# - Do NOT enable `virtualisation.virtualbox.guest` on bare-metal hosts.
{...}: {
  virtualisation.virtualbox.host = {
    enable = true;
    enableExtensionPack = false;
    enableKvm = true;
    # Required by VirtualBox KVM backend (uses NAT networking).
    addNetworkInterface = false;
  };

  users.extraGroups.vboxusers.members = ["ahsan"];
}
