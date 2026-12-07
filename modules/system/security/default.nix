{pkgs, ...}: {
  imports = [
    ./apparmor
    ./auditd.nix
    ./systemd-hardening.nix
  ];

  hardware.ledger.enable = true;

  # Capture zero-payload crash metadata in journald without ever writing core dumps
  # (which can leak decrypted secrets/keys) to disk or working directories.
  systemd = {
    coredump = {
      enable = true;
      settings.Coredump = {
        Storage = "none";
        ProcessSizeMax = 0;
      };
    };
    settings.Manager.DefaultLimitCORE = "0";
    user.settings.Manager.DefaultLimitCORE = "0";
  };

  services = {
    clamav.updater = {
      enable = true;
      interval = "daily";
      frequency = 1;
    };
    fwupd.enable = true;
    jitterentropy-rngd.enable = true;
    sysstat.enable = true;
    gnome.gnome-keyring.enable = true;
  };

  security = {
    allowUserNamespaces = true;
    protectKernelImage = false;
    lockKernelModules = false;
    allowSimultaneousMultithreading = true;
    polkit = {
      enable = true;
      extraConfig = ''
        polkit.addRule(function(action, subject) {
          if (
            subject.local
              && subject.active
              && subject.isInGroup("users")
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
        });
      '';
    };
    # Auto-unlock GNOME Keyring on graphical logins via noctalia-greeter (greetd).
    pam.services.greetd.enableGnomeKeyring = true;
    rtkit.enable = true;
    sudo = {
      execWheelOnly = true;
      package = pkgs.sudo.override {withInsults = true;};
      extraConfig = ''
        Defaults use_pty
        Defaults timestamp_timeout=5
        Defaults passwd_tries=3
      '';
    };
    pam = {
      loginLimits = [
        {
          domain = "*";
          item = "core";
          type = "hard";
          value = "0";
        }
        {
          domain = "*";
          item = "core";
          type = "soft";
          value = "0";
        }
      ];
    };
  };
}
