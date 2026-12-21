# Core system defaults: TTY font/keymap, locale, timezone, D-Bus broker,
# Flatpak, USB/power daemons, and nix-ld (so prebuilt Linux binaries work on NixOS).
{pkgs, ...}: {
  # Larger readable font for the text console (Ctrl+Alt+F1..F6) on high-DPI screens.
  console = {
    earlySetup = true;
    font = "${pkgs.terminus_font}/share/consolefonts/ter-v32n.psf.gz";
    keyMap = "us";
  };

  # System language and regional formats (US English UTF-8).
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
    # Put ~/bin and ~/.local/bin on PATH; Home Manager sets EDITOR/VISUAL/BROWSER/TERMINAL.
    homeBinInPath = true;
    localBinInPath = true;
  };

  programs = {
    # GTK/GNOME settings store, FUSE mounts for users (rclone/AppImages), and X11-on-Wayland.
    dconf.enable = true;
    fuse.userAllowOther = true;
    xwayland = {
      enable = true;
      # Keep defaultFontPath empty so xwayland substitutes from cache.nixos.org instead of rebuilding.
      defaultFontPath = "";
    };

    # Dynamic linker shim so prebuilt Linux binaries installed by pixi, asdf, and uv
    # (manylinux wheels) run cleanly on NixOS without "No such file or directory" errors.
    nix-ld = {
      enable = true;
      libraries = with pkgs; [
        stdenv.cc.cc.lib
        zlib
        openssl
        icu
      ];
    };
  };

  services = {
    # Faster, safer D-Bus daemon used by modern desktop services.
    dbus = {
      enable = true;
      implementation = "broker";
      brokerPackage = pkgs.dbus-broker;
      dbusPackage = pkgs.dbus;
    };
    flatpak.enable = true; # Optional sandboxed GUI apps from Flathub
    gvfs.enable = true; # Trash (`trash:///`) and remote mounts (`sftp://`, `smb://`) for Luciole
    udisks2.enable = true; # Auto-mount USB drives
    upower.enable = true; # Battery status and power alerts
  };

  time = {
    timeZone = "Asia/Dhaka";
  };

  # Automatically register the Flathub repository on first online boot.
  systemd.services.flatpak-repo = {
    description = "Ensure Flathub remote is configured for Flatpak";
    wantedBy = ["multi-user.target"];
    after = ["network-online.target"];
    wants = ["network-online.target"];
    path = [
      pkgs.flatpak
      pkgs.gnugrep
      pkgs.iproute2
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
    };
    script = ''
      if flatpak remotes --system --columns=name | grep -qx flathub; then
        exit 0
      fi
      # Skip cleanly on offline boots instead of marking the unit failed; retries on next online boot.
      if ! ip route show default | grep -q .; then
        echo "flatpak-repo: no default route (offline); skipping Flathub registration until next online boot"
        exit 0
      fi
      flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
    '';
  };
}
