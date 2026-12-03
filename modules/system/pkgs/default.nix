{pkgs, ...}: {
  # Required for piper (gaming mouse configuration) and non-root ddcutil (monitor brightness).
  services.ratbagd.enable = true;
  hardware.i2c.enable = true;

  environment.systemPackages = with pkgs; [
    bleachbit
    btop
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
    piper
    poppler-utils
    resvg
    python313
    gcc
    tree
    transmission_4-qt
    typescript
    unzip
    wget
    wl-clipboard
    aubio
    brightnessctl
    ddcutil
    lm_sensors
    libqalculate
  ];
}
