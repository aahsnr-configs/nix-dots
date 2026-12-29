# Top-level Nix flake entrypoint for nix-dots (`aevora` desktop + `zephyrus` laptop).
# Plain-English summary:
# - `inputs` pins every external repository (nixpkgs, Home Manager, Stylix, Hyprland, Noctalia,
#   CachyOS kernel, NixPak, agenix, etc.) to exact commit hashes recorded in `flake.lock`.
# - `outputs` builds the two NixOS systems, local package overrides (`pkgs/`), Disko disk layout,
#   and helper updater apps (`nix run .#update-*`).
{
  description = "NixOS configuration of Ahsanur Rahman";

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

    antigravity-flake = {
      url = "github:Hy4ri/antigravity-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };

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

    keenable = {
      url = "github:keenableai/keenable-antigravity";
      flake = false;
    };

    keenable-select = {
      url = "github:keenableai/keenable-select-antigravity";
      flake = false;
    };

    emacs-overlay.url = "github:nix-community/emacs-overlay";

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

    # Pinned to the current upstream stable release tag (not `main`);
    # intentionally omits `inputs.nixpkgs.follows` to preserve `hyprland.cachix.org` cache hits.
    # Auto-bumped by `modules/system/nix/weekly-update.nix` and `nix run .#update-hyprland`.
    hyprland.url = "github:hyprwm/Hyprland/v0.57.2";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    llm-agents-nix.url = "github:numtide/llm-agents.nix";

    luciole.url = "github:noctalia-dev/luciole/cachix";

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
    updateHyprlandRelease = pkgs.writeShellApplication {
      name = "update-hyprland";
      runtimeInputs = with pkgs; [
        nix
        python3
      ];
      text = ''
        exec python3 ${./modules/system/hyprland/update-release.py} "$@"
      '';
    };
    hyprlandPkg = inputs.hyprland.packages.${system}.hyprland;
    hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
    papyrusPkg = hyprlandPkgs.callPackage ./modules/home/hypr/papyrus {
      hyprland = hyprlandPkg;
    };
    hyprswhkdPkg = hyprlandPkgs.callPackage ./modules/home/hypr/hyprswhkd {
      hyprland = hyprlandPkg;
    };
    papyrusVisualTestsDir = ./modules/home/hypr/papyrus/tests;
    hyprswhkdTestsDir = ./modules/home/hypr/hyprswhkd/tests;
    testPapyrusVisual = pkgs.writeShellApplication {
      name = "test-papyrus-visual";
      runtimeInputs = [
        hyprlandPkgs.gcc
        pkgs.grim
        pkgs.imagemagick
        hyprlandPkgs.pkg-config
        pkgs.python3
        hyprlandPkgs.wayland-scanner
      ];
      text = ''
        export PAPYRUS_SO="${papyrusPkg}/lib/libpapyrus.so"
        export PAPYRUS_HYPRLAND_BIN="${hyprlandPkg}/bin/Hyprland"
        export PAPYRUS_HYPRCTL_BIN="${hyprlandPkg}/bin/hyprctl"
        export PAPYRUS_WAYLAND_PROTOCOLS_DIR="${hyprlandPkgs.wayland-protocols}/share/wayland-protocols"
        export PAPYRUS_WAYLAND_SCANNER_BIN="${hyprlandPkgs.wayland-scanner}/bin/wayland-scanner"
        export PAPYRUS_GCC_BIN="${hyprlandPkgs.gcc}/bin/gcc"
        export PAPYRUS_PKG_CONFIG_BIN="${hyprlandPkgs.pkg-config}/bin/pkg-config"
        export PAPYRUS_GRIM_BIN="${pkgs.grim}/bin/grim"
        export PAPYRUS_MAGICK_BIN="${pkgs.imagemagick}/bin/magick"
        export PKG_CONFIG_PATH="${hyprlandPkgs.wayland.dev}/lib/pkgconfig:${hyprlandPkgs.libdrm.dev}/lib/pkgconfig''${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
        exec python3 "${papyrusVisualTestsDir}/run_headless_visual_tests.py" "$@"
      '';
    };
    testHyprswhkdRuntime = pkgs.writeShellApplication {
      name = "test-hyprswhkd-runtime";
      runtimeInputs = [
        hyprlandPkgs.gcc
        hyprlandPkgs.pkg-config
        pkgs.python3
        hyprlandPkgs.wayland-scanner
      ];
      text = ''
        export HYPRSWHKD_SO="${hyprswhkdPkg}/lib/libhyprswhkd.so"
        export HYPRSWHKD_BIN="${hyprswhkdPkg}/bin/hyprswhkd"
        export PAPYRUS_SO="${papyrusPkg}/lib/libpapyrus.so"
        export HYPRSWHKD_HYPRLAND_BIN="${hyprlandPkg}/bin/Hyprland"
        export HYPRSWHKD_HYPRCTL_BIN="${hyprlandPkg}/bin/hyprctl"
        export HYPRSWHKD_WAYLAND_PROTOCOLS_DIR="${hyprlandPkgs.wayland-protocols}/share/wayland-protocols"
        export HYPRSWHKD_WAYLAND_SCANNER_BIN="${hyprlandPkgs.wayland-scanner}/bin/wayland-scanner"
        export HYPRSWHKD_GCC_BIN="${hyprlandPkgs.gcc}/bin/gcc"
        export HYPRSWHKD_PKG_CONFIG_BIN="${hyprlandPkgs.pkg-config}/bin/pkg-config"
        export XKB_CONFIG_ROOT="${hyprlandPkgs.xkeyboard_config}/share/X11/xkb"
        export PKG_CONFIG_PATH="${hyprlandPkgs.wayland.dev}/lib/pkgconfig:${hyprlandPkgs.libdrm.dev}/lib/pkgconfig:${hyprlandPkgs.libxkbcommon.dev}/lib/pkgconfig''${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
        exec python3 "${hyprswhkdTestsDir}/run_headless_runtime_tests.py" "$@"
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
        update-hyprland = {
          type = "app";
          program = "${updateHyprlandRelease}/bin/update-hyprland";
          meta.description = "Update inputs.hyprland.url in flake.nix and flake.lock to the latest upstream Hyprland release tag";
        };
        test-papyrus-visual = {
          type = "app";
          program = "${testPapyrusVisual}/bin/test-papyrus-visual";
          meta.description = "Run the DRM-backed headless Wayland visual and runtime test suite for the Papyrus Hyprland plugin";
        };
        test-hyprswhkd-runtime = {
          type = "app";
          program = "${testHyprswhkdRuntime}/bin/test-hyprswhkd-runtime";
          meta.description = "Run the isolated headless Wayland end-to-end runtime test suite for hyprswhkd and companion hyprswhkd CLI";
        };
      };
  };
}
