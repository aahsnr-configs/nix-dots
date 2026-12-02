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
    shells = [pkgs.zsh];
    # pathsToLink = [ "/share/zsh" ];
    variables = {
      EDITOR = "nvim";
      BROWSER = "brave-browser";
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
    power-profiles-daemon.enable = true;
    flatpak.enable = true;
    sysprof.enable = true;
    udisks2.enable = true;
    acpid.enable = true;
    upower.enable = true;
  };

  time = {
    timeZone = "Asia/Dhaka";
    hardwareClockInLocalTime = true;
  };

  systemd = {
    services = {
      flatpak-repo = {
        description = "Ensure Flathub remote is configured for Flatpak";
        wantedBy = ["multi-user.target"];
        after = ["network-online.target"];
        wants = ["network-online.target"];
        path = [pkgs.flatpak];
        serviceConfig.Type = "oneshot";
        script = ''
          flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
        '';
      };

      flatpak-update = {
        description = "Update system Flatpak applications and runtimes";
        after = ["network-online.target" "flatpak-repo.service"];
        wants = ["network-online.target"];
        path = [pkgs.flatpak];
        serviceConfig.Type = "oneshot";
        script = ''
          flatpak update --system -y --noninteractive
          flatpak uninstall --system --unused -y --noninteractive
        '';
      };
    };

    timers.flatpak-update = {
      description = "Weekly system Flatpak update timer";
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = "weekly";
        Persistent = true;
        RandomizedDelaySec = "30min";
      };
    };

    user = {
      services.flatpak-update-user = {
        description = "Update user Flatpak applications and runtimes";
        after = ["network-online.target"];
        wants = ["network-online.target"];
        path = [pkgs.flatpak];
        serviceConfig.Type = "oneshot";
        script = ''
          flatpak remote-add --user --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
          flatpak update --user -y --noninteractive
          flatpak uninstall --user --unused -y --noninteractive
        '';
      };

      timers.flatpak-update-user = {
        description = "Weekly user Flatpak update timer";
        wantedBy = ["timers.target"];
        timerConfig = {
          OnCalendar = "weekly";
          Persistent = true;
          RandomizedDelaySec = "30min";
        };
      };
    };
  };
}
