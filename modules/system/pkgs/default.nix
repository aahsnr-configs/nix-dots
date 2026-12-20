# Shared system-wide CLI packages, mouse daemon (`ratbagd`), and monitor I2C brightness (`ddcutil`).
# Note: security tools (`bubblewrap`, `passt`) and media/archive parsers (`ffmpeg`, `imagemagick`,
# `poppler-utils`, `resvg`, `unzip`, `file`) here are paired with enforce-only AppArmor profiles.
{
  config,
  pkgs,
  ...
}: {
  # Required for piper (gaming mouse configuration) and non-root ddcutil (monitor brightness).
  services.ratbagd.enable = true;
  hardware.i2c.enable = true;

  environment.systemPackages = with pkgs; [
    bleachbit
    btop
    bubblewrap
    cached-nix-shell
    cachix
    exfatprogs
    ffmpeg
    gnumake
    imagemagick
    go
    jq
    file
    killall
    mu
    nodejs_24
    openssl
    passt
    piper
    poppler-utils
    resvg
    gcc
    tree
    typescript
    (config.nixDots.apparmor.applications.unzip.package or pkgs.unzip)
    wget
    wl-clipboard
    aubio
    brightnessctl
    ddcutil
    lm_sensors
    libqalculate
    lynis
  ];
}
