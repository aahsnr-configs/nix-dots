# Authoritative NixOS host definitions for this flake (`aevora` desktop and `zephyrus` laptop).
# Plain-English summary:
# - Both machines share the same base system (`modules/system`) and user config (`modules/home`).
# - Each host block adds only its own hardware, storage layout, and machine-specific toggles.
{
  nixpkgs,
  self,
  nixos-hardware,
  ...
}: let
  inherit (self) inputs;
  system = ../modules/system;
  laptop = nixos-hardware.nixosModules.asus-zephyrus-ga401;
  hmModule = inputs.home-manager.nixosModules.home-manager;
  determinateModule = inputs.determinate.nixosModules.default;
  stylixModule = inputs.stylix.nixosModules.stylix;

  # Shared Home Manager setup for user `ahsan`.
  # backupFileExtension prevents activation from failing if an old unmanaged dotfile exists.
  home-manager = {
    useUserPackages = true;
    useGlobalPkgs = true;
    backupFileExtension = "hm-bak";
    extraSpecialArgs = {
      inherit inputs;
      inherit self;
    };
    users.ahsan = {
      imports = [
        (import ../modules/home)
      ];
    };
  };
in {
  #aevora
  aevora = nixpkgs.lib.nixosSystem {
    modules = [
      {networking.hostName = "aevora";}
      ./aevora/hardware-configuration.nix
      inputs.disko.nixosModules.disko
      ./aevora/disko.nix
      ./aevora/storage.nix
      ./aevora/preservation.nix
      system
      {
        # Intel 13th gen (Raptor Lake) + RTX 2080 Ti (Turing) desktop optimizations.
        services = {
          thermald.enable = true;
          tuned.ppdSettings.main.battery_detection = false;
        };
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
      determinateModule
      hmModule
      stylixModule
      {inherit home-manager;}
    ];
    specialArgs = {inherit inputs self;};
  };

  #zephyrus
  zephyrus = nixpkgs.lib.nixosSystem {
    modules = [
      {networking.hostName = "zephyrus";}
      ./zephyrus/hardware-configuration.nix
      system
      {
        boot = {
          initrd.luks.devices."luks-f3d8460b-b00c-4eba-ac46-e1b8478a46c8".device = "/dev/disk/by-uuid/f3d8460b-b00c-4eba-ac46-e1b8478a46c8";
          resumeDevice = "/dev/mapper/luks-f3d8460b-b00c-4eba-ac46-e1b8478a46c8";
          extraModprobeConfig = ''
            options kvm_amd nested=1
          '';
        };
        hardware.nvidia.powerManagement.finegrained = true;
      }
      hmModule
      determinateModule
      stylixModule
      laptop
      {inherit home-manager;}
    ];
    specialArgs = {inherit inputs self;};
  };
}
