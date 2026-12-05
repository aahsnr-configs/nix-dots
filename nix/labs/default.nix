# Pillar 3: Packages the 5 Zero-VM Behavioral Linux Labs as `apps.x86_64-linux.lab-*`.
{pkgs}: let
  mkLab = {
    name,
    description,
    script,
    runtimeInputs,
  }: let
    drv = pkgs.writeShellApplication {
      inherit name runtimeInputs;
      text = builtins.readFile script;
    };
  in {
    type = "app";
    program = "${drv}/bin/${name}";
    meta.description = description;
  };
in {
  lab-hm-activation = mkLab {
    name = "lab-hm-activation";
    description = "Run Home Manager activation idempotency lab in an isolated fake HOME";
    script = ./hm-activation.sh;
    runtimeInputs = with pkgs; [
      coreutils
      dbus
      findutils
      git
      jq
      nix
      nodejs_24
    ];
  };

  lab-sandboxes = mkLab {
    name = "lab-sandboxes";
    description = "Verify bwrap-run, CLI bubblewrap wrappers, and NixPak confinement";
    script = ./sandboxes.sh;
    runtimeInputs = with pkgs; [
      bubblewrap
      coreutils
      file
      git
      gnugrep
      nix
      passt
      python3
    ];
  };

  lab-netns-sshd = mkLab {
    name = "lab-netns-sshd";
    description = "Run isolated network-namespace OpenSSH (:47) and ssh-audit behavioral lab";
    script = ./netns-sshd.sh;
    runtimeInputs = with pkgs; [
      coreutils
      git
      gnugrep
      iproute2
      jq
      nix
      openssh
      python3
      ssh-audit
      util-linux
    ];
  };

  lab-disko-loopback = mkLab {
    name = "lab-disko-loopback";
    description = "Execute full aevora Disko dual-LUKS2/LVM/Btrfs + tmpfiles lab on loopback images";
    script = ./disko-loopback.sh;
    runtimeInputs = with pkgs; [
      btrfs-progs
      coreutils
      cryptsetup
      dosfstools
      e2fsprogs
      gawk
      git
      gnugrep
      gptfdisk
      jq
      lvm2
      nix
      parted
      systemd
      util-linux
    ];
  };

  lab-desktop-smoke = mkLab {
    name = "lab-desktop-smoke";
    description = "Smoke-test Hyprland, plugins (hy3/scrolloverview), and Noctalia without a VM";
    script = ./desktop-smoke.sh;
    runtimeInputs = with pkgs; [
      coreutils
      findutils
      git
      glibc.bin
      gnugrep
      grim
      jq
      nix
      python3
    ];
  };
}
