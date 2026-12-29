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
    {
      nixDots.vpn.pia = {
        enable = true;
        autoConnect = {
          enable = true;
          region = "singapore";
          protocol = "wireguard";
        };
      };
    }
  ];

  # Hardware & desktop role modules shared between real `aevora`, `aevora-usb`,
  # and synthetic `aevora-*` verification profiles (excluding Disko layout).
  aevoraCommonModules = [
    ../../hosts/aevora/hardware-configuration.nix
    inputs.disko.nixosModules.disko
    ../../hosts/aevora/storage.nix
    ../../hosts/aevora/preservation.nix
    ../../hosts/aevora/configuration.nix
  ];

  aevoraModules = aevoraCommonModules ++ [../../hosts/aevora/disko.nix];

  zephyrusCommonModules = [
    ../../hosts/zephyrus/hardware-configuration.nix
    inputs.disko.nixosModules.disko
    nixos-hardware.nixosModules.asus-zephyrus-ga401
    ../../hosts/zephyrus/storage.nix
    ../../hosts/zephyrus/preservation.nix
    ../../hosts/zephyrus/configuration.nix
  ];

  zephyrusModules = zephyrusCommonModules ++ [../../hosts/zephyrus/disko.nix];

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
            system.autoUpgrade.enable = lib.mkForce false;
            nixDots.weeklyUpdate.enable = lib.mkForce false;
          })
        ];
    };
in {
  inherit
    sharedHomeManager
    sharedBaseModules
    aevoraCommonModules
    aevoraModules
    zephyrusCommonModules
    zephyrusModules
    mkHost
    mkAevoraUsb
    ;
}
