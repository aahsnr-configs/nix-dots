# Top-level Nix flake entrypoint for nix-dots (`aevora` desktop + `zephyrus` laptop).
# Plain-English summary:
# - `inputs` pins every external repository (nixpkgs, Home Manager, Stylix, Hyprland, Noctalia,
#   CachyOS kernel, NixPak, agenix, etc.) to exact commit hashes recorded in `flake.lock`.
# - `outputs` builds the two NixOS systems, local package overrides (`pkgs/`), Disko disk layout,
#   and helper updater apps (`nix run .#update-*`).
{
  description = "NixOS configuration of Ahsanur Rahman";

  nixConfig = {
    extra-substituters = [
      "https://install.determinate.systems"
      "https://nix-community.cachix.org"
      "https://nixpkgs-unfree.cachix.org"
      "https://cache.numtide.com?priority=50"
      "https://cache.lantian.pub/lantian"
      "https://hyprland.cachix.org"
      "https://noctalia.cachix.org"
    ];
    extra-trusted-public-keys = [
      "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs="
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
      "lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="
      "hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc="
      "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
    ];
  };

  inputs = {
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    addyosmani-agent-skills = {
      url = "github:addyosmani/agent-skills/57d90c8b288b6d87787e6451f24af6e095ef4488";
      flake = false;
    };

    agent-skills = {
      url = "github:Kyure-A/agent-skills-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    antigravity-nix = {
      url = "github:jacopone/antigravity-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Do not override nixpkgs on determinate to preserve FlakeHub Cache hits.
    determinate.url = "https://flakehub.com/f/DeterminateSystems/determinate/3";

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agy-fast = {
      url = "github:INK-Q/agy-fast";
      flake = false;
    };

    agy-memory = {
      url = "github:maxLWS/agy-memory";
      flake = false;
    };

    context-mode = {
      url = "https://registry.npmjs.org/context-mode/-/context-mode-2.2.7.tgz";
      flake = false;
    };

    keenable = {
      url = "github:keenableai/keenable-antigravity";
      flake = false;
    };

    keenable-select = {
      url = "github:keenableai/keenable-select-antigravity";
      flake = false;
    };

    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      # Keep emacs-overlay's own locked nixpkgs so emacs-overlay.packages.*
      # (emacs-igc-pgtk) hits https://nix-community.cachix.org without local
      # C/native-comp rebuilds.
    };

    # Upstream GitHub pins for the 9 Emacs packages absent from our pinned MELPA / GNU ELPA / NonGNU ELPA sets.
    emacs-denote-merge = {
      url = "github:protesilaos/denote-merge";
      flake = false;
    };
    emacs-doom-dashboard = {
      url = "github:emacs-dashboard/doom-dashboard";
      flake = false;
    };
    emacs-doom-snippets = {
      url = "github:doomemacs/snippets";
      flake = false;
    };
    emacs-emjupy = {
      url = "github:mathren/emjupy";
      flake = false;
    };
    emacs-evil-quick-diff = {
      url = "github:rgrinberg/evil-quick-diff";
      flake = false;
    };
    emacs-evil-ts-obj = {
      url = "github:dvzubarev/evil-ts-obj";
      flake = false;
    };
    emacs-gptel-quick = {
      url = "github:karthink/gptel-quick";
      flake = false;
    };
    emacs-ob-gptel = {
      url = "github:jwiegley/ob-gptel";
      flake = false;
    };
    emacs-qml-ts-mode = {
      url = "github:xhcoding/qml-ts-mode";
      flake = false;
    };

    # Keep Hyprland's own locked nixpkgs so hyprland/aquamarine/portal hit https://hyprland.cachix.org.
    hyprland = {
      url = "github:hyprwm/Hyprland";
    };

    hy3 = {
      url = "github:outfoxxed/hy3";
      inputs.hyprland.follows = "hyprland";
    };

    hyprland-scroll-overview = {
      url = "github:yayuuu/hyprland-scroll-overview";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.hyprland.follows = "hyprland";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    llm-agents-nix.url = "github:numtide/llm-agents.nix";

    # Track official /cachix branches without nixpkgs.follows so builds hit https://noctalia.cachix.org.
    luciole = {
      url = "github:noctalia-dev/luciole/cachix";
    };

    # Do not override nixpkgs on nix-cachyos-kernel so patches and binary cache match upstream.
    nix-cachyos-kernel.url = "github:xddxdd/nix-cachyos-kernel/release";

    noctalia = {
      url = "github:noctalia-dev/noctalia/cachix";
    };

    noctalia-greeter = {
      url = "github:noctalia-dev/noctalia-greeter/cachix";
    };

    noctalia-plugins = {
      url = "github:noctalia-dev/official-plugins";
      flake = false;
    };

    # Keep Paseo's own locked nixpkgs so buildNpmPackage's npmDepsHash matches upstream.
    paseo.url = "github:getpaseo/paseo";

    preservation.url = "github:nix-community/preservation";

    nix-skills = {
      url = "github:olafkfreund/nix-skills/f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
      flake = false;
    };

    trailofbits-skills = {
      url = "github:trailofbits/skills/149d7b21f4067765b82e67029730b42d228ef4b4";
      flake = false;
    };

    nixpak = {
      url = "github:nixpak/nixpak";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixos-hardware.url = "github:nixos/nixos-hardware";

    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    nix-vscode-extensions = {
      url = "github:nix-community/nix-vscode-extensions";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixvim = {
      url = "github:nix-community/nixvim";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    schizofox = {
      url = "github:schizofox/schizofox";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    stylix = {
      url = "github:nix-community/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    zen-browser = {
      url = "github:0xc000022070/zen-browser-flake/beta";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs @ {self, ...}: let
    nixosConfigurations = import ./hosts inputs;
    system = "x86_64-linux";
    pkgs = inputs.nixpkgs.legacyPackages.${system};
    pkgsUnfree = import inputs.nixpkgs {
      inherit system;
      config.allowUnfree = true;
    };
    hostLib = import ./nix/lib/mkHost.nix {inherit inputs self;};
    upstreamLib = import ./pkgs/lib.nix;
    upstreamManifest = import ./pkgs/manifest.nix;
    upstreamLock = builtins.fromJSON (builtins.readFile ./pkgs/lock.json);
    upstreamPackages = upstreamLib.mkPackages {
      pkgs = pkgsUnfree;
      manifest = upstreamManifest;
      lock = upstreamLock;
    };
    upstreamMeta = upstreamLib.inspectPackages {
      pkgs = pkgsUnfree;
      manifest = upstreamManifest;
      lock = upstreamLock;
    };
    upstreamIntrospect = upstreamLib.introspectManifest {
      pkgs = pkgsUnfree;
      manifest = upstreamManifest;
      lock = upstreamLock;
    };
    cacheApps = import ./nix/cache {pkgs = pkgsUnfree;};
    updateTexlivePackages = pkgs.writeShellApplication {
      name = "update-texlive-packages";
      runtimeInputs = with pkgs; [
        git
        gnupg
        nix
        python3
      ];
      text = ''
        exec python3 ${./modules/home/texlive/upstream/update.py} "$@"
      '';
    };
    updateUpstreamPackages = pkgs.writeShellApplication {
      name = "update-upstream-packages";
      runtimeInputs = with pkgs; [
        git
        nix
        python3
      ];
      text = ''
        exec python3 ${./pkgs/update.py} "$@"
      '';
    };
  in {
    inherit nixosConfigurations;
    lib = {
      inherit (hostLib) mkHost mkAevoraUsb;
      upstream = upstreamLib;
      upstreamMeta.${system} = upstreamMeta;
      upstreamIntrospect.${system} = upstreamIntrospect;
    };
    overlays.default = import ./overlays;
    packages.${system} = upstreamPackages;
    diskoConfigurations = {
      aevora = import ./hosts/aevora/disko.nix;
      zephyrus = import ./hosts/zephyrus/disko.nix;
    };
    checks.${system} = import ./nix/checks {
      inherit inputs self;
      pkgs = pkgsUnfree;
    };
    devShells.${system}.default = pkgs.mkShell {
      name = "nix-dots-verify";
      packages = with pkgs; [
        alejandra
        deadnix
        fish
        flake-checker
        jq
        lua
        nix-diff
        nix-fast-build
        nix-tree
        nvd
        python3
        shellcheck
        statix
      ];
    };
    apps.${system} =
      cacheApps
      // {
        disko = {
          type = "app";
          program = pkgs.lib.getExe inputs.disko.packages.${system}.disko;
          meta.description = "Run the flake-pinned Disko CLI without extra GitHub API calls";
        };
        update-texlive-packages = {
          type = "app";
          program = "${updateTexlivePackages}/bin/update-texlive-packages";
          meta.description = "Update upstream CTAN TeX Live package pins in modules/home/texlive/upstream/lock.json";
        };
        update-upstream-packages = {
          type = "app";
          program = "${updateUpstreamPackages}/bin/update-upstream-packages";
          meta.description = "Update pkgs/lock.json automatically from the single-list pkgs/manifest.nix";
        };
      };
  };
}
