{
  nixpkgs,
  self,
  catppuccin,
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
  caTppuccin = catppuccin.nixosModules.catppuccin;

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
        catppuccin.homeModules.catppuccin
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
      determinateModule
      hmModule
      caTppuccin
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
        boot.initrd.luks.devices."luks-f3d8460b-b00c-4eba-ac46-e1b8478a46c8".device = "/dev/disk/by-uuid/f3d8460b-b00c-4eba-ac46-e1b8478a46c8";
      }
      hmModule
      determinateModule
      caTppuccin
      chaotic_nix
      laptop
      {inherit home-manager;}
    ];
    specialArgs = {inherit inputs;};
  };
}
