# Declarative upstream Emacs package manifest for Emacs 31.1 (emacs-pgtk).
#
# - `packages`: direct pure-Elisp packages built as /nix/store derivations from
#   their upstream Git repositories (see `builder.nix` and `lock.json`).
# - `customRecipes`: upstream Git recipes for packages absent from MELPA / GNU
#   ELPA / NonGNU ELPA or requiring custom file specs.
# - `builtinPackages`: Emacs 31.1 built-ins intentionally skipped during
#   dependency resolution so Nix never shadows them.
# - `nixNativePackages`: native C/C++/Zig modules built by Nix so shared
#   libraries (enchant-2, poppler, zeromq, libghostty-vt) link cleanly on NixOS.
{
  builtinPackages = [
    "cl-lib"
    "eldoc"
    "emacs"
    "external-completion"
    "flymake"
    "jsonrpc"
    "let-alist"
    "markdown-ts-mode"
    "nadvice"
    "org"
    "project"
    "seq"
    "subr-x"
    "transient"
    "use-package"
    "which-key"
    "xref"
  ];

  nixNativePackages = [
    "ghostel"
    "evil-ghostel"
    "jinx"
    "pdf-tools"
    "zmq"
  ];

  customRecipes = {
    denote-merge = {
      fetcher = "github";
      owner = "protesilaos";
      repo = "denote-merge";
    };

    doom-dashboard = {
      fetcher = "github";
      owner = "emacs-dashboard";
      repo = "doom-dashboard";
      files = ''(:defaults "banners")'';
    };

    doom-snippets = {
      fetcher = "github";
      owner = "doomemacs";
      repo = "snippets";
      files = ''("doom-snippets*.el" "*-mode")'';
    };

    evil-markdown = {
      fetcher = "github";
      owner = "Somelauw";
      repo = "evil-markdown";
    };

    evil-quick-diff = {
      fetcher = "github";
      owner = "rgrinberg";
      repo = "evil-quick-diff";
    };

    evil-ts-obj = {
      fetcher = "github";
      owner = "dvzubarev";
      repo = "evil-ts-obj";
      files = ''("lisp/*.el" "README.org")'';
    };

    gptel-quick = {
      fetcher = "github";
      owner = "karthink";
      repo = "gptel-quick";
    };

    ob-gptel = {
      fetcher = "github";
      owner = "jwiegley";
      repo = "ob-gptel";
      files = ''("ob-gptel.el")'';
    };

    qml-ts-mode = {
      fetcher = "github";
      owner = "xhcoding";
      repo = "qml-ts-mode";
    };
  };

  # Packages whose upstream source omits Package-Requires headers.
  extraRequires = {
    evil-markdown = ["evil" "markdown-mode"];
    stylus-mode = ["sws-mode"];
    conda = ["projectile"];
  };

  # Explicit MELPA :files specs for archive-branch packages whose layout
  # includes non-Elisp data directories required at runtime.
  extraFiles = {
    auctex = ''("*.el" "doc/*.texi" "etc" "images" "latex" "style" (:exclude "lpath.el"))'';
  };

  packages = [
    # Core
    "gcmh"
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
    "evil-ts-obj"
    "evil-markdown"
    "evil-quick-diff"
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
    "doom-snippets"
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
    "doom-dashboard"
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
    "denote-merge"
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
    "code-review"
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
    "gptel-quick"
    "gptel-magit"
    "ob-gptel"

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
    "qml-ts-mode"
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

    # Windows
    "ace-window"
  ];
}
