# Unified Pillar 1 + Pillar 2 `checks.x86_64-linux` aggregator for nix-dots.
# Every attribute here is 100% pure (zero `--impure`), zero-VM, and runs identically
# locally offline on Halcyon/NixOS and in CI via `nix flake check` or `nix-fast-build`.
{
  inputs,
  self,
  pkgs,
}: let
  aevoraCfg = self.nixosConfigurations.aevora.config;
  zephyrusCfg = self.nixosConfigurations.zephyrus.config;
  aevoraHm = aevoraCfg.home-manager.users.ahsan;
  zephyrusHm = zephyrusCfg.home-manager.users.ahsan;
  system = pkgs.stdenv.hostPlatform.system;
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  upstreamHyprland = inputs.hyprland.packages.${system}.hyprland;

  variants = import ../lib/variants.nix {inherit inputs self pkgs;};

  # Pure imports of existing focused test suites (zero duplication).
  agentHomeTests = import ./contracts/agent-home-eval.nix {flake = self;};
  emacsHomeTests = import ./contracts/emacs-home-eval.nix {flake = self;};
  skillsHomeTests = import ./contracts/skills-home-eval.nix {flake = self;};
  vscodeHomeTests = import ./contracts/vscode-home-eval.nix {flake = self;};
  apparmorTests = import ../../tests/apparmor-profiles.nix {flake = self;};
  securityTests = import ../../tests/security-hardening.nix {flake = self;};
  gamingTests = import ../../tests/gaming.nix {flake = self;};

  mkEvalDrv = name: expr:
    assert expr;
      pkgs.runCommandLocal "check-${name}" {} ''
        echo "${name}: PASS" > "$out"
      '';

  configsAndPolicies = import ./artifacts/configs-and-policies.nix {
    inherit pkgs aevoraCfg zephyrusCfg;
  };

  toolchains = import ./artifacts/toolchains.nix {
    inherit self pkgs aevoraHm;
    inherit (emacsHomeTests) emacsHm;
  };
in {
  # --- Pillar 1: Formal Nix Graph & Contract Provers ---
  contract-preservation = import ./contracts/preservation.nix {inherit pkgs aevoraCfg zephyrusCfg;};
  contract-phase2-agenix = import ./contracts/phase2-agenix.nix {inherit pkgs variants;};
  contract-system-invariants = import ./contracts/system-invariants.nix {inherit inputs self pkgs variants;};
  contract-upstream-packages = import ./contracts/upstream-packages.nix {inherit self pkgs;};

  # Pure wrappers around the focused invariant suites
  eval-agent-home = mkEvalDrv "eval-agent-home" (agentHomeTests == true);
  eval-emacs-home = emacsHomeTests.evalCheck;
  emacs-nix-lint = emacsHomeTests.lintCheck;
  eval-skills-home = mkEvalDrv "eval-skills-home" (skillsHomeTests == true);
  eval-vscode-home = vscodeHomeTests;
  eval-apparmor = mkEvalDrv "eval-apparmor" apparmorTests.evalChecks;
  eval-security-hardening = mkEvalDrv "eval-security-hardening" securityTests.evalChecks;
  eval-gaming = mkEvalDrv "eval-gaming" gamingTests.evalChecks;

  # --- Pillar 2: Fast Sandboxed Artifact & Policy Compilers ---
  apparmor-fast-parser = apparmorTests.fastParserCheck;
  hyprland-lua-runtime = import ./artifacts/hyprland-lua-runtime.nix {inherit inputs pkgs aevoraHm zephyrusHm;};
  hyprland-hyprswhkdrc-verify = import ./artifacts/hyprland-hyprswhkdrc-verify.nix {
    inherit inputs pkgs aevoraHm zephyrusHm;
  };
  noctalia-keybinds-plugin = import ./artifacts/noctalia-keybinds-plugin.nix {
    inherit pkgs aevoraHm zephyrusHm;
  };
  hyprland-papyrus = hyprlandPkgs.callPackage ../../modules/home/hypr/papyrus {
    hyprland = upstreamHyprland;
  };
  hyprland-papyrus-sanitizers = hyprlandPkgs.callPackage ../../modules/home/hypr/papyrus {
    hyprland = upstreamHyprland;
    buildPlugin = false;
    enableSanitizers = true;
  };
  hyprland-hyprswhkd = hyprlandPkgs.callPackage ../../modules/home/hypr/hyprswhkd {
    hyprland = upstreamHyprland;
  };
  hyprland-hyprswhkd-sanitizers = hyprlandPkgs.callPackage ../../modules/home/hypr/hyprswhkd {
    hyprland = upstreamHyprland;
    buildPlugin = false;
    buildProxy = true;
    enableSanitizers = true;
  };
  systemd-hardening-scores = import ./artifacts/systemd-graph.nix {inherit pkgs aevoraCfg zephyrusCfg;};
  inherit
    (configsAndPolicies)
    openssh-config
    chrony-config
    topgrade-config
    nftables-aevora
    nftables-zephyrus
    udev-verify
    disko-script-audit
    desktop-and-json-integrity
    ;
  inherit
    (toolchains)
    shell-scripts
    nix-lint
    ;

  # --- Pillar 2: Heavy Headless Toolchain Compilation & Smoke Checks ---
  # (Built cleanly by `nix-fast-build` in CI and runnable individually locally)
  inherit
    (toolchains)
    emacs-batch-load
    nixvim-headless
    texlive-compile
    ;
}
