# Core Nix daemon settings, binary caches, automatic garbage collection, and overlays.
# Plain-English summary:
# - Cleans out Nix packages older than 14 days automatically and keeps builds low-priority
#   so your desktop stays snappy while compiling.
# - Uses trusted public binary caches so most software downloads pre-built instead of compiling.
# - Runs a nightly `nixos-rebuild boot` check (at 04:00) without rebooting you automatically.
{
  lib,
  inputs,
  self,
  ...
}: {
  imports = [
    ./cache-server.nix
    ./weekly-update.nix
  ];

  environment.defaultPackages = [];

  # Enable git system-wide and trust the local nix-dots checkout so `sudo nixos-rebuild`
  # (running as root) never hits Git's `dubious ownership` check on `ahsan`'s repo.
  programs.git = {
    enable = true;
    config.safe.directory = [
      "/home/ahsan/Git/configs/nix-dots"
      "/home/ahsan/Git/configs/nix-dots/.git"
      "/home/ahsan/nix-dots"
      "/home/ahsan/nix-dots/.git"
    ];
  };

  # Link /etc/nixos/flake.nix to the local nix-dots checkout so `nixos-rebuild switch --sudo`
  # works from any directory on any host without `--flake` (keeping eval/fetch/build on
  # `nix-daemon` at idle CPU/IO priority and elevating via sudo only for activation).
  # Points via `~/nix-dots`, which exists both on fresh installs and after `post-install-setup`.
  systemd.tmpfiles.rules = [
    "d /etc/nixos 0755 root root -"
    "L+ /etc/nixos/flake.nix - - - - /home/ahsan/nix-dots/flake.nix"
  ];

  nix = {
    gc = {
      automatic = true;
      dates = "daily";
      options = "--delete-older-than 14d";
    };

    # Make builds run with low priority so my system stays responsive
    daemonCPUSchedPolicy = "idle";
    daemonIOSchedClass = "idle";

    # Pin flake inputs in the system registry and register `nix-dots` -> local checkout.
    # Note: Nix treats indirect registry refs (`flake:nix-dots`) as non-writable for `flake.lock`
    # (`topRef.input.getSourcePath()` is empty), so `--flake nix-dots#<host>` requires
    # `--no-write-lock-file` whenever `flake.lock` is missing or modified. Prefer
    # `nixos-rebuild switch --sudo` (via `/etc/nixos/flake.nix`) or
    # `nixos-rebuild switch --sudo --flake ~/nix-dots#<host>` so builds run via `nix-daemon`
    # at idle CPU/IO priority and `flake.lock` can be created/updated from any directory.
    registry =
      lib.mapAttrs (_: v: {flake = v;}) (lib.filterAttrs (_: v: v ? outputs) inputs)
      // {
        nix-dots.to = {
          type = "git";
          url = "file:///home/ahsan/nix-dots";
        };
      };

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
      # Cap local build parallelism so any unavoidable source build stays cool and responsive.
      max-jobs = lib.mkDefault 2;
      cores = lib.mkDefault 4;
      keep-going = true;
      download-buffer-size = 524288000;
      log-lines = 50;
      connect-timeout = 5;
      stalled-download-timeout = 60;
      filetransfer-retry-attempts = 3;
      fallback = true;
      # Avoid stale 30-day positive .narinfo entries against GC'd caches (e.g. niks3 / cache.numtide.com).
      narinfo-cache-positive-ttl = 3600;
      system-features = [
        "benchmark"
        "big-parallel"
        "kvm"
        "nixos-test"
      ];
      require-sigs = true;
      # Priority order: cache.nixos.org (35) -> Determinate Nix's /etc/nix/nix.conf
      # `extra-substituters = https://install.determinate.systems/` (39) -> Cachix (41)
      # -> cache.numtide.com (50) -> self-hosted Attic/nginx cache.lantian.pub (60).
      # NixOS still supplies `cache.nixos.org-1:...` in trusted-public-keys, and
      # Determinate Nix supplies `cache.flakehub.com-3..12` in extra-trusted-public-keys.
      substituters = lib.mkForce [
        "https://cache.nixos.org?priority=35"
        "https://nix-community.cachix.org"
        "https://nixpkgs-unfree.cachix.org"
        "https://hyprland.cachix.org"
        "https://noctalia.cachix.org"
        # Demote below cache.nixos.org and Cachix because cache.numtide.com
        # advertises Priority 30 and runs niks3 GC that can evict mirrored nixpkgs NARs.
        "https://cache.numtide.com?priority=50"
        # Demote single self-hosted Attic/nginx host (CachyOS kernel only) last.
        "https://cache.lantian.pub/lantian?priority=60"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs="
        "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
        "lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="
        "hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc="
        "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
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
    # - antigravity-flake.overlays.{antigravity,antigravity-cli}: exposes `pkgs.antigravity`
    #   (Desktop Hub) and `pkgs.antigravity-cli` (`agy`) cleanly on `nix flake update`
    #   (intentionally omitting `antigravity-sdk` so global `python3` stays cached from nixpkgs)
    # (nixpkgs-wayland overlay intentionally omitted so grim/slurp/imv/wl-clipboard stay cached from nixpkgs)
    overlays = with inputs; [
      self.overlays.default
      emacs-overlay.overlays.package
      nix-cachyos-kernel.overlays.pinned
      antigravity-flake.overlays.antigravity
      antigravity-flake.overlays.antigravity-cli
    ];

    # hostPlatform = {
    #   system = "x86_64-linux";
    #   gcc.arch = "znver3";
    #   gcc.tune = "znver3";
    # };
  };

  documentation = {
    enable = true;
    # Disable uncached HTML/devdoc generation (determinate-nix API docs, python3-doc, nixvim-lib-docs).
    doc.enable = false;
    man.enable = true;
    dev.enable = false;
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
        "--no-write-lock-file"
        "--print-build-logs"
      ];
    };
    stateVersion = "27.05";
  };
}
