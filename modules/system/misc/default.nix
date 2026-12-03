{pkgs, ...}: {
  console = {
    earlySetup = true;
    font = "${pkgs.terminus_font}/share/consolefonts/ter-v32n.psf.gz";
    keyMap = "us";
  };

  i18n = {
    defaultLocale = "en_US.UTF-8";
    extraLocales = [
      "C.UTF-8/UTF-8"
      "en_US.UTF-8/UTF-8"
    ];
    extraLocaleSettings = {
      LC_ADDRESS = "en_US.UTF-8";
      LC_IDENTIFICATION = "en_US.UTF-8";
      LC_MEASUREMENT = "en_US.UTF-8";
      LC_MONETARY = "en_US.UTF-8";
      LC_NAME = "en_US.UTF-8";
      LC_NUMERIC = "en_US.UTF-8";
      LC_PAPER = "en_US.UTF-8";
      LC_TELEPHONE = "en_US.UTF-8";
      LC_TIME = "en_US.UTF-8";
    };
  };

  environment = {
    homeBinInPath = true;
    localBinInPath = true;
    variables = {
      EDITOR = "nvim";
      BROWSER = "brave";
      TERMINAL = "kitty";
    };
  };

  programs = {
    dconf.enable = true;
    fuse.userAllowOther = true;
    xwayland.enable = true;
  };

  services = {
    dbus = {
      enable = true;
      implementation = "broker";
      brokerPackage = pkgs.dbus-broker;
      dbusPackage = pkgs.dbus;
    };
    flatpak.enable = true;
    sysprof.enable = true;
    udisks2.enable = true;
    upower.enable = true;
  };

  time = {
    timeZone = "Asia/Dhaka";
  };

  systemd.services.flatpak-repo = {
    description = "Ensure Flathub remote is configured for Flatpak";
    wantedBy = ["multi-user.target"];
    after = ["network-online.target"];
    wants = ["network-online.target"];
    path = [
      pkgs.flatpak
      pkgs.gnugrep
    ];
    unitConfig = {
      StartLimitBurst = 5;
      StartLimitIntervalSec = 120;
    };
    serviceConfig = {
      Type = "exec";
      Restart = "on-failure";
      RestartSec = "15s";
    };
    script = ''
      if flatpak remotes --system --columns=name | grep -qx flathub; then
        exit 0
      fi
      flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
    '';
  };
}
