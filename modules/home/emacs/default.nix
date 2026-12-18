{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  emacsPackagesLib = import ./packages.nix {inherit inputs lib pkgs;};
  emacsOverrides = import ./overrides.nix {inherit pkgs;};

  # Single Nix-generated Elisp environment module exporting Stylix colors and
  # XDG/home paths so all config/*.el files remain pure native Emacs Lisp.
  stylixColorDefs =
    lib.concatStringsSep "\n"
    (lib.mapAttrsToList
      (name: hex: ''(defconst ar/color-${name} ${builtins.toJSON hex} "Stylix palette color `${name}'.")'')
      (lib.filterAttrs (name: val: builtins.isString val && builtins.match "base[0-9A-Fa-f]{2}" name != null)
        config.lib.stylix.colors.withHashtag));

  nixEnvEl = ''
    ;;; ar-nix-env.el --- Nix-generated Stylix palette and XDG paths -*- lexical-binding: t; -*-

    ;;; Commentary:

    ;; Generated declaratively by Home Manager (modules/home/emacs/default.nix).
    ;; Consumed by early-init.el and the native config/*.el modules so all Emacs
    ;; configuration stays plain Emacs Lisp without Nix string interpolation.

    ;;; Code:

    (defconst ar/nix-emacs-repo-dir
      ${builtins.toJSON "${config.home.homeDirectory}/Git/configs/nix-dots/modules/home/emacs/"}
      "Editable nix-dots Emacs module directory.")

    (defconst ar/nix-xdg-config-dir
      ${builtins.toJSON "${config.xdg.configHome}/emacs/"}
      "Fallback XDG Emacs configuration directory.")

    (defconst ar/nix-etc-dir
      ${builtins.toJSON "${config.xdg.dataHome}/emacs/etc/"}
      "Fallback writable Emacs etc directory.")

    (defconst ar/nix-var-dir
      ${builtins.toJSON "${config.xdg.stateHome}/emacs/"}
      "Fallback writable Emacs runtime state directory.")

    (defconst ar/nix-eln-cache-dir
      ${builtins.toJSON "${config.xdg.cacheHome}/emacs/eln-cache/"}
      "Fallback Emacs native-compilation cache directory.")

    (defconst ar/nix-snippets-dir
      ${builtins.toJSON "${config.xdg.dataHome}/emacs/snippets/"}
      "Fallback personal yasnippet directory.")

    ${stylixColorDefs}

    (provide 'ar-nix-env)
    ;;; ar-nix-env.el ends here
  '';

  configModuleFiles = [
    "ar-macros.el"
    "core-config.el"
    "editor-config.el"
    "ui-config.el"
    "completion-config.el"
    "org-config.el"
    "dev-config.el"
    "tools-config.el"
    "lang-config.el"
    "vc-projects-config.el"
    "llm-config.el"
    "keybinds-config.el"
  ];

  configSrc = pkgs.runCommandLocal "ar-emacs-config-src" {} ''
    mkdir -p "$out"
    cp ${pkgs.writeText "ar-nix-env.el" nixEnvEl} "$out/ar-nix-env.el"
    ${lib.concatStringsSep "\n" (map (file: ''
        cp ${./config + "/${file}"} "$out/${file}"
      '')
      configModuleFiles)}
  '';
in {
  home.sessionVariables = {
    LSP_USE_PLISTS = "true";
  };

  # Emacs-specific runtime tools not already provided by dev/python/ripgrep/fd-find/texlive.
  home.packages = with pkgs; [
    enchant
    ffmpegthumbnailer
    imagemagick
    mediainfo
    nixd
    poppler-utils
    texlab
    wl-clipboard
    zstd
  ];

  programs.emacs = {
    enable = true;
    # Emacs IGC (MPS incremental GC) + Pure GTK (native Wayland), pulled directly
    # from emacs-overlay's own package output so it hits nix-community.cachix.org.
    package = inputs.emacs-overlay.packages.${pkgs.stdenv.hostPlatform.system}.emacs-igc-pgtk;

    overrides = final: prev:
      (emacsPackagesLib.mkCustomPackages final prev)
      // (emacsOverrides final prev)
      // {
        ar-emacs-config = final.trivialBuild {
          pname = "ar-emacs-config";
          version = "1.0.0";
          src = configSrc;
          env.LSP_USE_PLISTS = "true";
          packageRequires = emacsPackagesLib.select final;
        };
      };

    extraPackages = epkgs: (emacsPackagesLib.select epkgs) ++ [epkgs.ar-emacs-config];
  };

  services.emacs = {
    enable = true;
    startWithUserSession = "graphical";
    client.enable = true;
    # Generates a clean, space-free emacsclient wrapper and exports it as $EDITOR.
    defaultEditor = true;
  };

  stylix.targets.emacs = {
    enable = true;
    # Keep ar/setup-fonts (JetBrains Mono + Symbols Nerd Font Mono + Noto Sans symbol fallbacks)
    fonts.enable = false;
  };

  xdg.configFile = {
    "emacs/ar-nix-env.el".text = nixEnvEl;
    "emacs/early-init.el".source = ./config/early-init.el;
    "emacs/init.el".source = ./config/init.el;
  };
}
