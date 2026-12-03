{
  nixpkgs,
  self,
  chaotic,
  nixos-hardware,
  ...
}: let
  inputs = self.inputs;
  system = ../modules/system;
  laptop = nixos-hardware.nixosModules.asus-zephyrus-ga401;
  chaotic_nix = chaotic.homeManagerModules.default;
  hmModule = inputs.home-manager.nixosModules.home-manager;
  determinateModule = inputs.determinate.nixosModules.default;
  stylixModule = inputs.stylix.nixosModules.stylix;

  home-manager = {
    useUserPackages = true;
    useGlobalPkgs = true;
    extraSpecialArgs = {
      inherit inputs;
      inherit self;
      inherit chaotic_nix;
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
        # Btrfs bees handles block-level deduplication across /nix on aevora.
        nix.settings.auto-optimise-store = false;
      }
      determinateModule
      hmModule
      stylixModule
      chaotic_nix
      {inherit home-manager;}
    ];
    specialArgs = {inherit inputs;};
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
      chaotic_nix
      laptop
      {inherit home-manager;}
    ];
    specialArgs = {inherit inputs;};
  };
}
