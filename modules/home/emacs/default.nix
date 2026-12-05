{
  config,
  lib,
  pkgs,
  ...
}: let
  moduleArgs = {inherit config lib pkgs;};

  earlyInitEl = import ./config/early-init.nix moduleArgs;
  initEl = import ./config/init.nix moduleArgs;

  configModules = {
    ar-macros = import ./config/macros.nix moduleArgs;
    core-config = import ./config/core.nix moduleArgs;
    editor-config = import ./config/editor.nix moduleArgs;
    ui-config = import ./config/ui.nix moduleArgs;
    completion-config = import ./config/completion.nix moduleArgs;
    org-config = import ./config/org.nix moduleArgs;
    dev-config = import ./config/dev.nix moduleArgs;
    tools-config = import ./config/tools.nix moduleArgs;
    lang-config = import ./config/lang.nix moduleArgs;
    vc-projects-config = import ./config/vc-projects.nix moduleArgs;
    llm-config = import ./config/llm.nix moduleArgs;
    keybinds-config = import ./config/keybinds.nix moduleArgs;
  };

  configSrc = pkgs.runCommandLocal "ar-emacs-config-src" {} ''
    mkdir -p "$out"
    ${lib.concatStringsSep "\n" (lib.mapAttrsToList (name: content: ''
        cp ${pkgs.writeText "${name}.el" content} "$out/${name}.el"
      '')
      configModules)}
  '';

  mkUpstream = epkgs:
    import ./upstream/builder.nix {
      inherit lib pkgs epkgs;
    };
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
    # Stable Emacs 31.1 with Pure GTK (native Wayland) from emacs-overlay / nixpkgs.
    package = pkgs.emacs-pgtk;

    overrides = _final: prev: let
      upstream = mkUpstream prev;
    in
      upstream.packages
      // {
        ar-emacs-config = prev.trivialBuild {
          pname = "ar-emacs-config";
          version = "1.0.0";
          src = configSrc;
          env.LSP_USE_PLISTS = "true";
          packageRequires = upstream.selected;
        };

        ar-upstream-selected = upstream.selected;
      };

    extraPackages = epkgs: epkgs.ar-upstream-selected ++ [epkgs.ar-emacs-config];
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
    # Keep ar/setup-fonts (JetBrainsMono Nerd Font + Noto Sans symbol fallbacks)
    fonts.enable = false;
  };

  xdg.configFile = {
    "emacs/early-init.el".text = earlyInitEl;
    "emacs/init.el".text = initEl;
  };
}
