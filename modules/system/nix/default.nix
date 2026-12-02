{
  pkgs,
  lib,
  inputs,
  ...
}: {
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
    registry = lib.mapAttrs (_: v: {flake = v;}) inputs;

    # Free up to 1GiB whenever there is less than 100MiB left.
    extraOptions = ''
      keep-outputs = false
      warn-dirty = true
      keep-derivations = false
      min-free = ${toString (100 * 1024 * 1024)}
      max-free = ${toString (1024 * 1024 * 1024)}
    '';
    settings = {
      flake-registry = "/etc/nix/registry.json";
      auto-optimise-store = true;
      builders-use-substitutes = true;
      allowed-users = ["@wheel"];
      trusted-users = ["@wheel"];
      sandbox = true;
      max-jobs = "auto";
      cores = 8;
      keep-going = true;
      download-buffer-size = 524288000;
      log-lines = 50;
      system-features = [
        "benchmark"
        "big-parallel"
        "kvm"
        "nixos-test"
        "gccarch-znver3"
      ];
      require-sigs = true;
      substituters = [
        "https://cache.nixos.org"
        "https://install.determinate.systems"
        #"https://nix-community.cachix.org"
        "https://nixpkgs-unfree.cachix.org"
        "https://cuda-maintainers.cachix.org"
        "https://yazi.cachix.org"
        "https://cache.numtide.com"
        "https://cache.lantian.pub/lantian"
        # TODO: Replace with your Cachix cache name once created (Option A Step 4)
        #"https://YOUR_CACHE_NAME.cachix.org"
      ];
      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        #"nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs="
        "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
        "cuda-maintainers.cachix.org-1:0dq3bujKpuEPMCX6U4WylrUDZ9JyUG0VpVZa7CNfq5E="
        "yazi.cachix.org-1:Dcdz63NZKfvUCbDGngQDAZq6kOroIrFoyO064uvLh8k="
        "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
        "lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="
        # TODO: Replace with your Cachix cache name and public key once created (Option A Step 4)
        #"YOUR_CACHE_NAME.cachix.org-1:YOUR_PUBLIC_KEY"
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
      allowBroken = true;
      permittedInsecurePackages = [
        "openssl-1.1.1u"
        "electron-25.9.0"
      ];
    };

    overlays = with inputs; [
      #yazi.overlays.default
      emacs-overlay.overlay
      nixpkgs-wayland.overlay
      nix-cachyos-kernel.overlays.pinned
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
    man.enable = false;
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
    stateVersion = "26.11";
  };
}
