# GPU drivers and 3D/video acceleration (NVIDIA open kernel modules for Turing+ GPUs).
{
  config,
  pkgs,
  ...
}: {
  boot = {
    # Block the open-source Nouveau driver so it never fights the NVIDIA driver.
    blacklistedKernelModules = ["nouveau"];
  };

  services.xserver.videoDrivers = ["nvidia"];

  environment = {
    # Helpful GPU/video inspection tools (`vainfo`, `vulkaninfo`).
    systemPackages = with pkgs; [
      libva-utils
      vulkan-tools
      vulkan-validation-layers
    ];
  };

  hardware = {
    graphics = {
      enable = true;
      # 32-bit OpenGL/Vulkan libraries needed by Steam, Wine, and Proton games.
      enable32Bit = true;
      # Note: hardware.nvidia.videoAcceleration defaults to true, automatically
      # installing nvidia-vaapi-driver and nvidia-egl-external-platforms (egl-wayland).
    };
    nvidia = {
      package = config.boot.kernelPackages.nvidiaPackages.latest;
      # Open-source NVIDIA kernel module (supported on RTX 2080 Ti Turing & newer).
      open = true;
      modesetting.enable = true; # Required for Wayland compositors (Hyprland)
      powerManagement.enable = true; # Saves GPU memory cleanly across suspend/resume
      nvidiaSettings = true;
    };
  };
}
