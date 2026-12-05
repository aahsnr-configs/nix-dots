# Composable NixOS host and synthetic verification-variant factory for nix-dots.
# Keeps `aevora`, `zephyrus`, `aevora-usb`, and all verification variants derived from
# one authoritative module graph with zero duplication.
{
  inputs,
  self,
}: let
  inherit (inputs) nixpkgs nixos-hardware;

  sharedHomeManager = {
    useUserPackages = true;
    useGlobalPkgs = true;
    backupFileExtension = "hm-bak";
    extraSpecialArgs = {
      inherit inputs self;
    };
    users.ahsan = {
      imports = [
        (import ../../modules/home)
      ];
    };
  };

  sharedBaseModules = [
    ../../modules/system
    inputs.determinate.nixosModules.default
    inputs.home-manager.nixosModules.home-manager
    inputs.stylix.nixosModules.stylix
    {home-manager = sharedHomeManager;}
    # Private Internet Access (WireGuard default + OpenVPN fallback) via NetworkManager.
    {nixDots.vpn.pia.enable = true;}
  ];

  # Hardware & desktop role modules shared between real `aevora`, `aevora-usb`,
  # and synthetic `aevora-*` verification profiles (excluding Disko layout).
  aevoraCommonModules = [
    ../../hosts/aevora/hardware-configuration.nix
    inputs.disko.nixosModules.disko
    ../../hosts/aevora/storage.nix
    ../../hosts/aevora/preservation.nix
    {
      # Intel 13th gen (Raptor Lake) + RTX 2080 Ti (Turing) desktop optimizations.
      services = {
        thermald.enable = true;
        tuned.ppdSettings.main.battery_detection = false;
        # Enforce strict authenticated DNS-over-TLS on the stationary desktop host.
        resolved.settings.Resolve.DNSOverTLS = "true";
      };
      nixDots.firewall.egressDnsGuard.enable = true;
      boot = {
        extraModprobeConfig = ''
          options kvm_intel nested=1
        '';
        initrd.kernelModules = [
          "nvidia"
          "nvidia_modeset"
          "nvidia_uvm"
          "nvidia_drm"
        ];
        loader.systemd-boot.configurationLimit = 30;
      };
      # Bazzite-inspired desktop gaming stack (aevora only).
      nixDots.gaming = {
        enable = true;
        scx.enable = true;
        lact.enable = true;
        inputRemapper.enable = true;
        peripherals.openRgb = true;
      };
      # Btrfs bees handles block-level deduplication across /nix on aevora.
      nix.settings.auto-optimise-store = false;
    }
  ];

  aevoraModules = aevoraCommonModules ++ [../../hosts/aevora/disko.nix];

  zephyrusModules = [
    ../../hosts/zephyrus/hardware-configuration.nix
    nixos-hardware.nixosModules.asus-zephyrus-ga401
    {
      boot = {
        initrd.luks.devices."luks-f3d8460b-b00c-4eba-ac46-e1b8478a46c8".device = "/dev/disk/by-uuid/f3d8460b-b00c-4eba-ac46-e1b8478a46c8";
        resumeDevice = "/dev/mapper/luks-f3d8460b-b00c-4eba-ac46-e1b8478a46c8";
        extraModprobeConfig = ''
          options kvm_amd nested=1
        '';
      };
      hardware.nvidia.powerManagement.finegrained = true;
      networking.networkmanager = {
        # Per-SSID stable randomized Wi-Fi MAC prevents cross-network tracking
        # while keeping per-network DHCP leases and captive portals working.
        wifi.macAddress = "stable";
        settings.connection = {
          "ipv4.dhcp-send-hostname" = 0;
          "ipv6.dhcp-send-hostname" = 0;
        };
      };
    }
  ];

  mkHost = {
    hostName,
    extraModules ? [],
  }:
    nixpkgs.lib.nixosSystem {
      specialArgs = {
        inherit inputs self;
      };
      modules =
        [{networking.hostName = hostName;}]
        ++ sharedBaseModules
        ++ extraModules;
    };

  mkAevoraUsb = {usbDevice}:
    mkHost {
      hostName = "aevora-usb";
      extraModules =
        aevoraCommonModules
        ++ [
          (import ./aevora-usb-disko.nix {
            inherit (nixpkgs) lib;
            inherit usbDevice;
          })
          ({lib, ...}: {
            boot.initrd.availableKernelModules = ["xhci_pci" "usb_storage" "uas"];
            boot.loader.efi.canTouchEfiVariables = lib.mkForce false;
          })
        ];
    };
in {
  inherit
    sharedHomeManager
    sharedBaseModules
    aevoraCommonModules
    aevoraModules
    zephyrusModules
    mkHost
    mkAevoraUsb
    ;
}
