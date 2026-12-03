{
  lib,
  pkgs,
  ...
}: {
  boot = {
    consoleLogLevel = 3;

    kernelPackages = pkgs.cachyosKernels.linuxPackages-cachyos-latest-lto-x86_64-v3;

    kernelParams = [
      "nowatchdog"
    ];

    loader = {
      efi = {
        canTouchEfiVariables = true;
        efiSysMountPoint = "/boot";
      };

      systemd-boot = {
        enable = true;
        editor = false;
        configurationLimit = lib.mkDefault 15;
      };

      timeout = 5;
    };

    plymouth = {
      enable = true;
      theme = "square_hud";
      themePackages = with pkgs; [
        # By default we would install all themes
        (adi1090x-plymouth-themes.override {
          selected_themes = ["square_hud"];
        })
      ];
    };

    tmp = {
      cleanOnBoot = true;
      useTmpfs = false;
    };
  };
}
