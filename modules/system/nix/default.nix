# Core Nix daemon settings, binary caches, automatic garbage collection, and overlays.
# Plain-English summary:
# - Cleans out Nix packages older than 14 days automatically and keeps builds low-priority
#   so your desktop stays snappy while compiling.
# - Uses trusted public binary caches so most software downloads pre-built instead of compiling.
# - Runs a nightly `nixos-rebuild boot` check (at 04:00) without rebooting you automatically.
{
  pkgs,
  lib,
  inputs,
  self,
  ...
}: {
  imports = [
    ./cache-server.nix
  ];

  environment = {
    systemPackages = [pkgs.git];
    defaultPackages = [];
  };

  nix = {
    gc = {
      automatic = true;
      dates = "daily";
      options = "--delete-older-than 14d";
    };

    # Make builds run with low priority so my system stays responsive
    daemonCPUSchedPolicy = "idle";
    daemonIOSchedClass = "idle";

    # pin the registry to avoid downloading and evaling a new nixpkgs version every time
    registry = lib.mapAttrs (_: v: {flake = v;}) (lib.filterAttrs (_: v: v ? outputs) inputs);

    # Free up to 5GiB whenever there is less than 1GiB left.
    extraOptions = ''
      keep-outputs = false
      warn-dirty = true
      keep-derivations = false
      min-free = ${toString (1024 * 1024 * 1024)}
      max-free = ${toString (5 * 1024 * 1024 * 1024)}
      !include /persist/etc/nix/access-tokens.conf
    '';
    settings = {
      flake-registry = "/etc/nix/registry.json";
      auto-optimise-store = lib.mkDefault true;
      builders-use-substitutes = true;
      allowed-users = ["@wheel"];
      # NixOS already includes "root" in nix.settings.trusted-users by default.
      trusted-users = ["@wheel"];
      sandbox = true;
      max-jobs = "auto";
      cores = 0;
      keep-going = true;
      download-buffer-size = 524288000;
      log-lines = 50;
      system-features = [
        "benchmark"
        "big-parallel"
        "kvm"
        "nixos-test"
      ];
      require-sigs = true;
      # NixOS already includes "https://cache.nixos.org" and its public key by default.
      substituters = [
        "https://install.determinate.systems"
        "https://nix-community.cachix.org"
        "https://nixpkgs-unfree.cachix.org"
        "https://cache.numtide.com"
        "https://cache.lantian.pub/lantian"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs="
        "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
        "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
        "lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="
      ];
      extra-experimental-features = [
        "flakes"
        "nix-command"
        "ca-derivations"
      ];
    };
  };

  nixpkgs = {
    config = {
      allowUnfree = true;
    };

    # Custom package overlays:
    # - self.overlays.default: local custom packages in pkgs/ (Brave, Brave Origin, etc.)
    # - emacs-overlay.overlays.package: 8-hourly upstream MELPA / GNU ELPA / NonGNU ELPA package sets
    #   (Emacs itself comes from inputs.emacs-overlay.packages.<system>.emacs-igc-pgtk so it hits Cachix)
    # - nix-cachyos-kernel: pinned CachyOS BORE/sched_ext desktop kernel
    # (nixpkgs-wayland overlay intentionally omitted so grim/slurp/imv/wl-clipboard stay cached from nixpkgs)
    overlays = with inputs; [
      self.overlays.default
      emacs-overlay.overlays.package
      nix-cachyos-kernel.overlays.pinned
      # Work around upstream nixpkgs gtksourceview4 checkPhase failing in sandbox without XDG_RUNTIME_DIR.
      (_final: prev: {
        gtksourceview4 = prev.gtksourceview4.overrideAttrs (_: {
          doCheck = false;
        });
      })
    ];

    # hostPlatform = {
    #   system = "x86_64-linux";
    #   gcc.arch = "znver3";
    #   gcc.tune = "znver3";
    # };
  };

  documentation = {
    enable = true;
    doc.enable = true;
    man.enable = true;
    dev.enable = true;
  };

  system = {
    autoUpgrade = {
      enable = true;
      flake = "github:aahsnr-configs/nix-dots";
      upgrade = false;
      operation = "boot";
      allowReboot = false;
      dates = "04:00";
      randomizedDelaySec = "45min";
      fixedRandomDelay = true;
      persistent = true;
      flags = [
        "--print-build-logs"
      ];
    };
    stateVersion = "27.05";
  };
}
