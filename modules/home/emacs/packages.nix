# Declarative Emacs package selection & upstream custom GitHub builds.
#
# - `archivePackageNames`: pure-Elisp packages resolved from `emacs-overlay`'s
#   8-hourly upstream MELPA / GNU ELPA / NonGNU ELPA package sets (`epkgs`).
# - `nativePackageNames`: C/C++/Zig Emacs modules built by Nix/emacs-overlay so
#   shared libraries (enchant-2, poppler, zeromq, libghostty-vt) link cleanly.
# - `mkCustomPackages`: builds the 9 upstream GitHub packages absent from
#   MELPA / GNU ELPA / NonGNU ELPA via `epkgs.melpaBuild`, pinned in `flake.lock`.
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
    "projectile"
    "buffer-terminator"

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
    "popon"
    "shift-number"
    "avy"
    "link-hint"
    "super-save"
    "sudo-edit"
    "ws-butler"
    "helpful"
    "vundo"
    "yasnippet"
    "yasnippet-capf"
    "auto-yasnippet"
    "vimish-fold"
    "evil-vimish-fold"
    "treesit-fold"
    "apheleia"
    "adaptive-wrap"
    "anzu"
    "evil-anzu"

    # UI: theme, modeline, icons, gutter, workspaces, sidebar, dashboard
    "doom-themes"
    "solaire-mode"
    "hl-todo"
    "indent-bars"
    "doom-modeline"
    "diff-hl"
    "dashboard"
    "persp-mode"
    "treemacs"
    "treemacs-nerd-icons"
    "treemacs-evil"
    "treemacs-projectile"
    "treemacs-magit"
    "treemacs-persp"
    "lsp-treemacs"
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
    "wgrep"
    "corfu"
    "cape"
    "nerd-icons-completion"
    "nerd-icons-corfu"
    "consult-yasnippet"

    # Org + Denote second brain + Markdown
    "org-contrib"
    "org-modern"
    "org-appear"
    "toc-org"
    "htmlize"
    "ox-clip"
    "org-cliplink"
    "ob-async"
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
    "markdown-mode"
    "markdown-toc"
    "edit-indirect"

    # Development: LSP, diagnostics, debugging, direnv
    "lsp-mode"
    "lsp-ui"
    "consult-lsp"
    "flymake-popon"
    "dape"
    "envrc"

    # Version control, Dired/Dirvish, Ibuffer
    "magit"
    "forge"
    "orgit"
    "orgit-forge"
    "git-link"
    "git-modes"
    "blamer"
    "magit-todos"
    "dirvish"
    "diredfl"
    "ibuffer-projectile"
    "ibuffer-vc"

    # LLM: Gemini via agent-shell (ACP) + gptel
    "shell-maker"
    "acp"
    "agent-shell"
    "gptel"
    "gptel-magit"

    # Tools: notebooks, evaluation, lookup, PDF helpers
    "ein"
    "quickrun"
    "eros"
    "dumb-jump"
    "request"
    "saveplace-pdf-view"
    "org-pdftools"

    # Languages: data, Elisp, JSON, LaTeX, Nix, Python, Qt/QML, Shell, Web, YAML
    "csv-mode"
    "json-mode"
    "json-snatcher"
    "highlight-quoted"
    "macrostep"
    "overseer"
    "elisp-def"
    "let-completion"
    "package-lint-flymake"
    "buttercup"
    "auctex"
    "auctex-cont-latexmk"
    "evil-tex"
    "cdlatex"
    "nix-mode"
    "nix-update"
    "nixos-options"
    "nix-ts-mode"
    "pip-requirements"
    "pipenv"
    "pyvenv"
    "conda"
    "python-pytest"
    "qml-mode"
    "qt-pro-mode"
    "bash-completion"
    "emmet-mode"
    "haml-mode"
    "pug-mode"
    "slim-mode"
    "web-mode"
    "sass-mode"
    "stylus-mode"
    "sws-mode"
    "rainbow-mode"
    "yaml-mode"

    # Terminal (pure Elisp companion to native ghostel)
    "evil-ghostel"

    # Windows
    "ace-window"
  ];

  nativePackageNames = [
    "ghostel"
    "jinx"
    "pdf-tools"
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
    evil-markdown = {
      repo = "Somelauw/evil-markdown";
      requires = ["evil" "markdown-mode"];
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
