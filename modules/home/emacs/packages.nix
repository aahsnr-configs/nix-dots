# Declarative Emacs package selection & upstream custom GitHub builds.
#
# - `archivePackageNames`: pure-Elisp packages resolved from `emacs-overlay`'s
#   8-hourly upstream MELPA / GNU ELPA / NonGNU ELPA package sets (`epkgs`).
# - `nativePackageNames`: C/C++/Zig Emacs modules built by Nix/emacs-overlay so
#   shared libraries (enchant-2, zeromq, libghostty-vt) link cleanly.
# - `mkCustomPackages`: builds the 9 upstream GitHub packages absent from
#   our pinned MELPA / GNU ELPA / NonGNU ELPA sets via `epkgs.melpaBuild`, pinned in `flake.lock`.
{
  inputs,
  lib,
  pkgs,
}: let
  archivePackageNames = [
    # Core (gcmh intentionally omitted on emacs-igc-pgtk)
    "compat"
    "nerd-icons"
    "posframe"
    "general"

    # Editor: Evil stack, AST/multi-cursor, editing aids
    "evil"
    "evil-collection"
    "evil-escape"
    "evil-args"
    "evil-exchange"
    "evil-indent-plus"
    "evil-lion"
    "evil-nerd-commenter"
    "evil-numbers"
    "evil-snipe"
    "evil-surround"
    "evil-embrace"
    "evil-textobj-anyblock"
    "evil-traces"
    "evil-visualstar"
    "evil-goggles"
    "exato"
    "evil-easymotion"
    "evil-multiedit"
    "iedit"
    "expreg"
    "evil-textobj-tree-sitter"
    "undo-fu"
    "undo-fu-session"
    "visual-fill-column"
    "git-timemachine"
    "shift-number"
    "avy"
    "link-hint"
    "ws-butler"
    "helpful"
    "vundo"
    "yasnippet"
    "yasnippet-capf"
    "auto-yasnippet"
    "vimish-fold"
    "evil-vimish-fold"
    "apheleia"
    "anzu"
    "evil-anzu"

    # UI: theme, modeline, icons, gutter, workspaces, sidebar, dashboard
    "solaire-mode"
    "hl-todo"
    "indent-bars"
    "doom-modeline"
    "diff-hl"
    "dashboard"
    "bufferlo"
    "treemacs"
    "treemacs-nerd-icons"
    "treemacs-evil"
    "treemacs-magit"
    "colorful-mode"
    "rainbow-delimiters"

    # Completion (Vertico/Consult/Embark + Corfu/Cape)
    "vertico"
    "orderless"
    "marginalia"
    "consult"
    "consult-dir"
    "embark"
    "embark-consult"
    "corfu"
    "cape"
    "nerd-icons-completion"
    "nerd-icons-corfu"
    "consult-yasnippet"

    # Org + Denote second brain
    "org-contrib"
    "org-modern"
    "org-appear"
    "toc-org"
    "htmlize"
    "ox-clip"
    "org-cliplink"
    "websocket"
    "simple-httpd"
    "jupyter"
    "evil-org"
    "org-timegrid"
    "denote"
    "denote-silo"
    "denote-sequence"
    "denote-org"
    "denote-journal"
    "denote-journal-capture"
    "denote-menu"
    "denote-review"
    "denote-regexp"
    "denote-solo"
    "denote-explore"
    "denote-wordcloud"
    "consult-denote"

    # Development: LSP (Eglot), debugging, direnv
    "consult-eglot"
    "dape"
    "envrc"

    # Version control, Dired/Dirvish, Ibuffer
    "magit"
    "forge"
    "orgit"
    "orgit-forge"
    "git-link"
    "git-modes"
    "magit-todos"
    "dirvish"
    "diredfl"
    "ibuffer-vc"

    # LLM: Gemini via agent-shell (ACP) + gptel
    "shell-maker"
    "acp"
    "agent-shell"
    "gptel"
    "gptel-magit"

    # Tools: notebooks, evaluation, lookup
    "code-cells"
    "quickrun"
    "dumb-jump"
    "request"

    # Languages: data, LaTeX, Nix, Python, Qt/QML, Web
    "csv-mode"
    "auctex"
    "auctex-cont-latexmk"
    "evil-tex"
    "cdlatex"
    "nix-mode"
    "nix-update"
    "nixos-options"
    "nix-ts-mode"
    "pip-requirements"
    "python-pytest"
    "qml-mode"
    "qt-pro-mode"
    "emmet-mode"
    "haml-mode"
    "pug-mode"
    "slim-mode"
    "sass-mode"
    "stylus-mode"
    "sws-mode"
    "rainbow-mode"

    # Terminal (pure Elisp companion to native ghostel)
    "evil-ghostel"
  ];

  nativePackageNames = [
    "ghostel"
    "jinx"
    "zmq"
  ];

  customSpecs = {
    denote-merge = {
      repo = "protesilaos/denote-merge";
      requires = ["denote"];
    };
    doom-dashboard = {
      repo = "emacs-dashboard/doom-dashboard";
      requires = ["dashboard" "nerd-icons"];
      files = ''(:defaults "banners")'';
    };
    doom-snippets = {
      repo = "doomemacs/snippets";
      requires = ["yasnippet"];
      files = ''("doom-snippets*.el" "*-mode")'';
      # Prevent mk-wrapper-subdirs.el from adding 100+ snippet dirs to load-path
      # (otherwise latex-mode/python and c-mode/compile shadow built-in libraries).
      postInstall = ''
        marked=0
        for dir in "$out"/share/emacs/site-lisp/elpa/doom-snippets-*/*; do
          if [ -d "$dir" ]; then
            touch "$dir/.nosearch"
            marked=$((marked + 1))
          fi
        done
        if [ "$marked" -eq 0 ]; then
          echo "ERROR: doom-snippets postInstall found no snippet directories to mark .nosearch" >&2
          exit 1
        fi
      '';
    };
    emjupy = {
      repo = "mathren/emjupy";
      requires = ["websocket"];
      files = ''("src/*.el" "src/*.py" (:exclude "src/quicktry.el" "src/emjupy-pkg.el"))'';
    };
    evil-quick-diff = {
      repo = "rgrinberg/evil-quick-diff";
      requires = ["evil"];
    };
    evil-ts-obj = {
      repo = "dvzubarev/evil-ts-obj";
      requires = ["avy" "evil"];
      files = ''("lisp/*.el" "README.org")'';
    };
    gptel-quick = {
      repo = "karthink/gptel-quick";
      requires = ["compat" "gptel"];
    };
    ob-gptel = {
      repo = "jwiegley/ob-gptel";
      requires = ["gptel"];
      files = ''("ob-gptel.el")'';
    };
    qml-ts-mode = {
      repo = "xhcoding/qml-ts-mode";
      requires = [];
    };
  };

  customPackageNames = builtins.attrNames customSpecs;

  mkCustomPackages = final: _prev:
    lib.mapAttrs (name: spec: let
      src = inputs."emacs-${name}";
      datePrefix = builtins.substring 0 8 (src.lastModifiedDate or "19700101");
      filesPart =
        if spec ? files
        then " :files ${spec.files}"
        else "";
    in
      final.melpaBuild ({
          pname = name;
          version = "${datePrefix}.0";
          inherit src;
          commit = src.rev;
          recipe = pkgs.writeText "${name}-recipe" ''
            (${name} :fetcher github :repo "${spec.repo}"${filesPart})
          '';
          packageRequires = map (dep: final.${dep}) spec.requires;
        }
        // lib.optionalAttrs (spec ? postInstall) {
          inherit (spec) postInstall;
        }))
    customSpecs;

  select = epkgs:
    (map (name: epkgs.${name}) (archivePackageNames ++ customPackageNames ++ nativePackageNames))
    ++ [epkgs.treesit-grammars.with-all-grammars];
in {
  inherit
    archivePackageNames
    customPackageNames
    nativePackageNames
    mkCustomPackages
    select
    ;
}
