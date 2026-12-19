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
    ;;; nix-env.el --- Nix-generated Stylix palette and XDG paths -*- lexical-binding: t; -*-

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

    (provide 'nix-env)
    ;;; nix-env.el ends here
  '';

  configModuleFiles = [
    "macros-config.el"
    "eldoc-popup.el"
    "jupyter-html.el"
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
    cp ${pkgs.writeText "nix-env.el" nixEnvEl} "$out/nix-env.el"
    ${lib.concatStringsSep "\n" (map (file: ''
        cp ${./config + "/${file}"} "$out/${file}"
      '')
      configModuleFiles)}
  '';

  jupyterHtmlViewerPython = pkgs.python3.withPackages (ps: [ps.pygobject3]);

  # Native Wayland GTK3 + WebKitGTK2 + WebGL standalone viewer shared by
  # `emjupy-figure-window-command' and `jupyter-html.el' interactive Org outputs.
  jupyterHtmlViewerScript = pkgs.writeText "jupyter-html-viewer.py" ''
    #!${jupyterHtmlViewerPython}/bin/python3
    # Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
    """Standalone Wayland WebKitGTK2 + WebGL viewer for Emacs Jupyter outputs."""
    import sys

    import gi

    gi.require_version("GLib", "2.0")
    gi.require_version("Gtk", "3.0")
    for version in ("4.1", "4.0"):
        try:
            gi.require_version("WebKit2", version)
            break
        except ValueError:
            continue

    from gi.repository import GLib, Gtk, WebKit2  # noqa: E402


    def main() -> None:
        if len(sys.argv) < 2:
            sys.exit("Usage: jupyter-html-viewer URL [TITLE]")
        url = sys.argv[1]
        title = sys.argv[2] if len(sys.argv) > 2 else "Jupyter Interactive Output"
        GLib.set_prgname("jupyter-html-viewer")
        GLib.set_application_name("Jupyter Interactive Output")
        window = Gtk.Window(title=title)
        window.set_default_size(960, 720)
        view = WebKit2.WebView()
        settings = view.get_settings()
        settings.set_enable_webgl(True)
        settings.set_allow_file_access_from_file_urls(True)
        view.connect(
            "notify::title",
            lambda v, _: v.get_title() and window.set_title(v.get_title()),
        )
        view.load_uri(url)
        window.add(view)
        window.connect("destroy", Gtk.main_quit)
        window.show_all()
        Gtk.main()


    if __name__ == "__main__":
        main()
  '';

  jupyterHtmlViewer = pkgs.stdenvNoCC.mkDerivation {
    pname = "jupyter-html-viewer";
    version = "1.0.0";
    dontUnpack = true;
    dontBuild = true;
    nativeBuildInputs = [
      pkgs.gobject-introspection
      pkgs.wrapGAppsHook3
    ];
    buildInputs = [
      pkgs.glib-networking
      pkgs.gtk3
      pkgs.libsoup_3
      pkgs.webkitgtk_4_1
    ];
    installPhase = ''
      runHook preInstall
      install -Dm755 ${jupyterHtmlViewerScript} "$out/bin/jupyter-html-viewer"
      runHook postInstall
    '';
  };
in {
  # Emacs-specific runtime tools not already provided by dev/python/ripgrep/fd-find/texlive.
  home.packages =
    [jupyterHtmlViewer]
    ++ (with pkgs; [
      enchant
      ffmpegthumbnailer
      imagemagick
      mediainfo
      nixd
      poppler-utils
      python3Packages.jupytext
      texlab
      wl-clipboard
      zstd
    ]);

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
    "emacs/nix-env.el".text = nixEnvEl;
    "emacs/early-init.el".source = ./config/early-init.el;
    "emacs/init.el".source = ./config/init.el;
  };
}
