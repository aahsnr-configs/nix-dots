{
  config,
  pkgs,
  ...
}: {
  boot = {
    blacklistedKernelModules = ["nouveau"];
  };

  services.xserver.videoDrivers = ["nvidia"];

  environment = {
    systemPackages = with pkgs; [
      libva-utils
      nvidia-vaapi-driver
      vulkan-loader
      vulkan-tools
      vulkan-validation-layers
      xwayland
    ];
  };

  hardware = {
    brillo.enable = false;
    graphics = {
      enable = true;
      enable32Bit = true;
      extraPackages = with pkgs; [
        egl-wayland
        libva-vdpau-driver
        libvdpau-va-gl
        nvidia-vaapi-driver
      ];
    };
    nvidia = {
      package = config.boot.kernelPackages.nvidiaPackages.latest;
      open = true;
      modesetting.enable = true;
      powerManagement.enable = true;
      dynamicBoost.enable = true;
      nvidiaSettings = true;
    };
  };
}
