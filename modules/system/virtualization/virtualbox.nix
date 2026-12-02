# VirtualBox host setup using the KVM backend (Cyberus VirtualBox-KVM).
# - Avoids out-of-tree vboxdrv kernel module breakage on linuxPackages_xanmod_latest.
# - Allows QEMU/KVM and VirtualBox VMs to run simultaneously.
# - Do NOT add `pkgs.virtualbox` to `environment.systemPackages` (breaks VM launch).
# - Do NOT enable `virtualisation.virtualbox.guest` on bare-metal hosts.
{...}: {
  virtualisation.virtualbox.host = {
    enable = true;
    # Requires nixpkgs.config.allowUnfree = true (set in modules/system/nix/default.nix).
    enableExtensionPack = true;
    enableHardening = true;
    enableKvm = true;
    # Required by VirtualBox KVM backend (uses NAT networking).
    addNetworkInterface = false;
  };

  users.extraGroups.vboxusers.members = ["ahsan"];
}
