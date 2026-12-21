# Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
# Standalone evaluation and lint checks for the Emacs Home Manager module.
# Evaluates `modules/home/emacs` in isolation via `homeManagerConfiguration`
# without pulling in NixOS host configs, Stylix, Determinate, or other modules.
{flake}: let
  inherit (flake.inputs) emacs-overlay home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
    overlays = [emacs-overlay.overlays.package];
  };

  stylixStubColors = builtins.listToAttrs (map (slot: {
      name = slot;
      value = "#000000";
    }) [
      "base00"
      "base01"
      "base02"
      "base03"
      "base04"
      "base05"
      "base06"
      "base07"
      "base08"
      "base09"
      "base0A"
      "base0B"
      "base0C"
      "base0D"
      "base0E"
      "base0F"
      "base10"
      "base11"
      "base12"
      "base13"
      "base14"
      "base15"
      "base16"
      "base17"
    ]);

  evalEmacsHm = home-manager.lib.homeManagerConfiguration {
    inherit pkgs;
    extraSpecialArgs = {
      inherit (flake) inputs;
      self = flake;
    };
    modules = [
      ../../../modules/home/emacs
      {
        options.stylix.targets.emacs = lib.mkOption {
          type = lib.types.attrsOf lib.types.anything;
          default = {};
        };
        config = {
          home = {
            username = "ahsan";
            homeDirectory = "/home/ahsan";
            stateVersion = "27.05";
          };
          lib.stylix.colors.withHashtag = stylixStubColors;
        };
      }
    ];
  };

  emacsHm = evalEmacsHm.config;

  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  ep = pkgs.emacsPackagesFor emacsHm.programs.emacs.package;
  installed = emacsHm.programs.emacs.finalPackage.deps.explicitRequires;
  installedNames = map (x: x.pname or x.name or "") installed;
  homePkgNames = map (x: x.pname or x.name or "") emacsHm.home.packages;
  findPkg = name: builtins.head (builtins.filter (x: (x.pname or "") == name) installed);

  removedPackages = [
    "ace-window"
    "adaptive-wrap"
    "bash-completion"
    "blamer"
    "buffer-terminator"
    "buttercup"
    "conda"
    "consult-lsp"
    "doom-themes"
    "edit-indirect"
    "ein"
    "elisp-def"
    "eros"
    "evil-markdown"
    "flymake-popon"
    "gcmh"
    "highlight-quoted"
    "ibuffer-projectile"
    "json-mode"
    "json-snatcher"
    "let-completion"
    "lsp-mode"
    "lsp-treemacs"
    "lsp-ui"
    "macrostep"
    "markdown-mode"
    "markdown-toc"
    "nixos-options"
    "ob-async"
    "org-pdftools"
    "overseer"
    "package-lint-flymake"
    "pdf-tools"
    "persp-mode"
    "pipenv"
    "popon"
    "posframe"
    "projectile"
    "pyvenv"
    "saveplace-pdf-view"
    "sudo-edit"
    "super-save"
    "treemacs-persp"
    "treemacs-projectile"
    "treesit-fold"
    "web-mode"
    "wgrep"
    "yaml-mode"
  ];

  evalCheck =
    assert failedAssertions emacsHm == [];
    assert emacsHm.programs.emacs.enable;
    assert emacsHm.services.emacs.enable;
    assert emacsHm.services.emacs.defaultEditor;
    assert !(emacsHm.home.sessionVariables ? LSP_USE_PLISTS);
    assert emacsHm.xdg.configFile ? "emacs/nix-env.el";
    assert emacsHm.xdg.configFile ? "emacs/early-init.el";
    assert emacsHm.xdg.configFile ? "emacs/init.el";
    assert builtins.elem "ar-emacs-config" installedNames;
    assert builtins.elem "bufferlo" installedNames;
    assert builtins.elem "code-cells" installedNames;
    assert builtins.elem "consult-eglot" installedNames;
    assert builtins.elem "emjupy" installedNames;
    assert (findPkg "bufferlo").drvPath == ep.elpaPackages.bufferlo.drvPath;
    assert (findPkg "code-cells").drvPath == ep.melpaPackages.code-cells.drvPath;
    assert (findPkg "consult-eglot").drvPath == ep.melpaPackages.consult-eglot.drvPath;
    assert builtins.elem "jupyter-html-viewer" homePkgNames;
    assert builtins.elem "jupytext" homePkgNames;
    assert builtins.elem "rsync" homePkgNames;
    assert builtins.elem "vips" homePkgNames;
    assert builtins.all (name: !(builtins.elem name installedNames)) removedPackages;
      pkgs.runCommandLocal "eval-emacs-home" {} ''
        echo "EMACS_HOME_EVAL_OK" > "$out"
      '';

  lintCheck =
    pkgs.runCommandLocal "check-emacs-nix-lint" {
      nativeBuildInputs = [pkgs.alejandra pkgs.deadnix pkgs.statix];
    } ''
      set -euo pipefail
      files=(
        "${flake}/flake.nix"
        "${flake}/modules/home/emacs"
        "${flake}/nix/checks/default.nix"
        "${flake}/nix/checks/contracts/emacs-home-eval.nix"
        "${flake}/nix/checks/artifacts/toolchains.nix"
      )
      alejandra --check "''${files[@]}"
      deadnix --fail --no-lambda-arg --no-underscore "''${files[@]}"
      printf 'disabled = ["empty_pattern"]\n' > "$TMPDIR/statix.toml"
      for target in "''${files[@]}"; do
        statix check -c "$TMPDIR/statix.toml" "$target"
      done
      echo "EMACS_NIX_LINT_OK" > "$out"
    '';
in {
  inherit emacsHm evalCheck lintCheck;
}
