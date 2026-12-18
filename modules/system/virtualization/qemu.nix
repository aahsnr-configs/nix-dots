# QEMU/KVM + libvirt host virtualization stack (nixos-unstable).
# Note: OVMF/UEFI + Secure Boot firmware images are wired automatically by libvirtd
# in nixos-unstable under /run/libvirt/nix-ovmf/.
{pkgs, ...}: {
  virtualisation = {
    libvirtd = {
      enable = true;
      # Do not auto-boot previously running VMs unless explicitly marked autostart.
      onBoot = "ignore";
      # Gracefully shut down guests via ACPI on host shutdown instead of suspending RAM.
      onShutdown = "shutdown";

      # Resolve VM hostnames and libvirt guest names via NSS (e.g. `ssh my-vm`).
      nss = {
        enable = true;
        enableGuest = true;
      };

      qemu = {
        package = pkgs.qemu_kvm;
        runAsRoot = false;
        # Emulated TPM 2.0 (required for Windows 11 and Secure Boot guests).
        swtpm.enable = true;
        # High-performance host-to-guest folder sharing via virtiofs.
        vhostUserPackages = [pkgs.virtiofsd];
      };
    };

    # Allow USB device passthrough into SPICE guests.
    spiceUSBRedirection.enable = true;
  };

  # Installs virt-manager and enables dconf automatically.
  programs.virt-manager.enable = true;

  # Least-privilege libvirt NAT bridge firewall rules: guests get DHCP + DNS only
  # (never full `trustedInterfaces` access to host SSH/services) plus explicit NAT egress.
  networking.firewall = {
    interfaces."virbr0" = {
      allowedUDPPorts = [
        53
        67
        547
      ];
      allowedTCPPorts = [53];
    };
    extraForwardRules = ''
      iifname "virbr0" oifname "podman*" drop comment "isolate libvirt guests from Podman bridges"
      iifname "virbr0" oifname "virbr*" oifname != "virbr0" drop comment "isolate libvirt default bridge from extra bridges"
      iifname "virbr*" iifname != "virbr0" oifname "virbr0" drop comment "isolate extra libvirt bridges from default bridge"
      iifname "virbr0" accept comment "allow libvirt NAT guest egress"
    '';
  };

  # Grant user access to KVM hardware acceleration and libvirtd.
  users.users.ahsan.extraGroups = [
    "kvm"
    "libvirtd"
  ];

  # Popular QEMU, SPICE, and Windows guest driver packages.
  # (`guestfs-tools` is omitted to avoid uncached libguestfs-with-appliance builds; run via `nix shell nixpkgs#guestfs-tools` when needed.)
  environment.systemPackages = with pkgs; [
    qemu_kvm
    spice
    spice-gtk
    spice-protocol
    swtpm
    virt-viewer
    virtio-win
    virtiofsd
    win-spice
  ];
}
