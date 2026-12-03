{pkgs, ...}: {
  hardware.ledger.enable = true;

  systemd.coredump.enable = false;

  services = {
    clamav.updater = {
      enable = true;
      interval = "daily";
      frequency = 1;
    };
    jitterentropy-rngd.enable = true;
    sysstat.enable = true;
    gnome.gnome-keyring.enable = true;
  };

  security = {
    protectKernelImage = false;
    lockKernelModules = false;
    allowSimultaneousMultithreading = true;
    polkit = {
      enable = true;
      extraConfig = ''
          polkit.addRule(function(action, subject) {
          if (
            subject.isInGroup("users")
              && (
                action.id == "org.freedesktop.login1.reboot" ||
                action.id == "org.freedesktop.login1.reboot-multiple-sessions" ||
                action.id == "org.freedesktop.login1.power-off" ||
                action.id == "org.freedesktop.login1.power-off-multiple-sessions"
              )
            )
          {
            return polkit.Result.YES;
          }
        })
      '';
    };
    rtkit.enable = true;
    sudo.package = pkgs.sudo.override {withInsults = true;};
    apparmor = {
      enable = true;
      enableCache = true;
      killUnconfinedConfinables = false;
    };
    pam = {
      loginLimits = [
        {
          domain = "*";
          item = "core";
          type = "hard";
          value = "0";
        }
      ];
    };
  };
}
