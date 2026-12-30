# Pillar 2: Sandboxed Editor & Toolchain Execution Checks.
# - `shell-scripts`: Builds custom Bash scripts (`git-setup`, syntax + `shellcheck` via `writeShellApplication`).
# - `emacs-batch-load`: Compiles upstream Elisp + `ar-emacs-config` and runs `emacs --batch`.
# - `nixvim-headless`: Boots built Nixvim headlessly and checks clean Lua startup.
# - `texlive-compile`: Compiles a real fixture `.tex` file with custom CTAN TeX Live.
# - `nix-lint`: Validates Nix formatting (`alejandra`) and dead code (`deadnix`) across tracked flake modules.
{
  self,
  pkgs,
  aevoraHm,
  emacsHm,
}: let
  inherit (pkgs) lib;

  shellScriptPkgs =
    (import ../../../modules/home/scripts {inherit pkgs;}).home.packages;

  # Pull the exact custom TeX Live env from Home Manager's `programs.texlive`.
  customTex = aevoraHm.programs.texlive.package;

  sampleBib = pkgs.writeText "nixdots-smoke.bib" ''
    @article{euler1748,
      author  = {Leonhard Euler},
      title   = {Introductio in analysin infinitorum},
      year    = {1748},
      journal = {M. M. Bousquet}
    }
  '';

  sampleTex = pkgs.writeText "nixdots-smoke.tex" ''
    \documentclass{article}
    \usepackage{amsmath}
    \usepackage{array}
    \usepackage{mathtools}
    \usepackage{siunitx}
    \usepackage{tcolorbox}
    \usepackage[backend=biber]{biblatex}
    \usepackage{glossaries}
    \usepackage{hyperref}
    \addbibresource{refs.bib}
    \makeglossaries
    \newglossaryentry{nix}{name={Nix},description={Purely functional package manager}}
    \begin{document}
    \section{nix-dots TeX Live Smoke Test}
    Inline math: $e^{i\pi} + 1 = 0$, quantity \qty{42}{\meter}, glossary \gls{nix}, cite \cite{euler1748}.
    \begin{tabular}{>{\bfseries}l r}
    Key & Value \\
    \end{tabular}
    \begin{tcolorbox}Box OK\end{tcolorbox}
    \printglossary
    \printbibliography
    \end{document}
  '';

  sampleUnicodeTex = pkgs.writeText "nixdots-unicode.tex" ''
    \documentclass{article}
    \usepackage{fontspec}
    \usepackage{unicode-math}
    \begin{document}
    Unicode math: $\alpha + \beta = \gamma$.
    \end{document}
  '';

  emacsBatchSmokeEl = pkgs.writeText "emacs-batch-smoke.el" ''
    ;;; emacs-batch-smoke.el --- Headless verification assertions -*- lexical-binding: t; -*-

    (unless (featurep 'mps)
      (error "Expected MPS/IGC-enabled Emacs"))

    ;; Cold-boot autoload checks (before requiring deferred packages).
    (dolist (fn '(denote-explore-random-signature
                  diff-hl-next-hunk
                  diff-hl-previous-hunk
                  diff-hl-stage-current-hunk
                  diff-hl-revert-hunk))
      (unless (fboundp fn)
        (error "Missing cold-boot autoload: %s" fn)))

    (dolist (feat '(org
                    igc
                    elisp-mode
                    visual-wrap
                    eglot
                    refactor
                    consult-eglot
                    bufferlo
                    code-cells
                    emjupy
                    jupyter-html
                    json-ts-mode
                    yaml-ts-mode
                    markdown-ts-mode
                    markdown-ts-mode-x
                    mhtml-ts-mode
                    midnight
                    hideshow
                    grep
                    xref
                    flymake
                    eldoc-popup
                    indent-bars
                    treemacs-scope))
      (require feat))

    (unless (assq 'Frames treemacs-scope-types)
      (error "Expected treemacs 'Frames scope type"))

    (dolist (fn '(ar/flymake-toggle-inline-diagnostic
                  ar/eldoc-hover
                  ar/eldoc-popup-hide
                  ar/eldoc-popup-scroll-up
                  ar/eldoc-popup-scroll-down
                  ar/eldoc-popup--display
                  set-frame-size-and-position-pixelwise
                  flymake--update-current-eol-overlay
                  ar/consult-buffer-all
                  tab-bar-history-back
                  tab-bar-history-forward
                  igc-start-idle-timer
                  igc-stats
                  igc-describe-arena
                  refactor
                  refactor-rename
                  refactor-organize-imports
                  consult-eglot-symbols
                  mode-line-invisible-mode
                  hs-indentation-mode
                  grep-edit-mode
                  xref-edit-mode
                  json-ts-jq-path-at-point
                  markdown-ts-toc-generate
                  markdown-ts-at-code-block-p
                  bufferlo-mode
                  bufferlo-anywhere-mode
                  bufferlo-local-buffer-p
                  bufferlo-non-local-buffer-p
                  bufferlo-switch-to-buffer
                  bufferlo-ibuffer
                  bufferlo-bm-frame-save
                  bufferlo-bm-frame-load
                  bufferlo-bm-load
                  code-cells-mode
                  code-cells-eval
                  ar/code-cells-mode-maybe
                  ar/code-cells-guess-mode
                  emjupy-login
                  emjupy-open-this-notebook
                  emjupy-server-dashboard
                  ar/emjupy-open-ipynb
                  ar/jupyter-html-open-file
                  ar/jupyter-html-open-at-point
                  ar/jupyter-html-toggle-auto-open
                  ar/jupyter-html-stop-server
                  ar/jupyter-html-clean-cache
                  httpd/jupyter-html
                  magit-refresh
                  project-forget-zombie-projects
                  dape-disconnect-quit
                  python-pytest-run-def-or-class-at-point))
      (unless (fboundp fn)
        (error "Missing expected function: %s" fn)))

    (unless (eq (lookup-key evilem-map (kbd "SPC")) #'ar/evil-avy-goto-char-timer)
      (error "Expected `evilem-map' SPC to bind `ar/evil-avy-goto-char-timer'"))
    (unless (bound-and-true-p indent-bars-treesit-support)
      (error "Expected `indent-bars-treesit-support' to be enabled"))
    (unless (plist-get (cdr (ar/popup--rule-for "*Org Time Grid*")) :ignore)
      (error "Expected `*Org Time Grid*' popup rule to be :ignore t"))
    (ignore (ar/popup--match-p "*nonexistent-popup-probe*"))
    (unless (memq 'hs-minor-mode yaml-ts-mode-hook)
      (error "Expected `hs-minor-mode' on `yaml-ts-mode-hook'"))
    (unless (and (memq 'ar/eglot-ensure-maybe LaTeX-mode-hook)
                 (memq 'ar/eglot-ensure-maybe markdown-ts-mode-hook))
      (error "Expected `ar/eglot-ensure-maybe' on `LaTeX-mode-hook' and `markdown-ts-mode-hook'"))

    (dolist (sym '(flymake-inline-diagnostics
                   eglot-documentation-renderer
                   elisp-fontify-semantically
                   midnight-mode))
      (unless (boundp sym)
        (error "Missing expected variable: %s" sym)))

    (dolist (lang '(markdown markdown-inline json yaml html))
      (unless (treesit-language-available-p lang)
        (error "Missing tree-sitter grammar: %s" lang)))

    ;; Major-mode activation matrix: zero hook crashes, zero warnings, scoped evil-ts-obj.
    (dolist (spec '((python-ts-mode . t)
                    (nix-ts-mode . t)
                    (yaml-ts-mode . t)
                    (bash-ts-mode . t)
                    (c-ts-mode . t)
                    (c++-ts-mode . t)
                    (rust-ts-mode . t)
                    (org-mode . nil)
                    (markdown-ts-mode . nil)
                    (json-ts-mode . nil)
                    (LaTeX-mode . nil)
                    (mhtml-ts-mode . nil)
                    (css-ts-mode . nil)
                    (qml-ts-mode . nil)
                    (go-ts-mode . nil)
                    (js-ts-mode . nil)
                    (typescript-ts-mode . nil)
                    (emacs-lisp-mode . nil)))
      (let ((mode (car spec))
            (want-ts-obj (cdr spec)))
        (with-temp-buffer
          (let ((before-warn (if (get-buffer "*Warnings*")
                                 (with-current-buffer "*Warnings*" (point-max))
                               0)))
            (funcall mode)
            (let ((after-warn (if (get-buffer "*Warnings*")
                                  (with-current-buffer "*Warnings*" (point-max))
                                0)))
              (when (> after-warn before-warn)
                (error "Mode %s emitted warnings: %s"
                       mode
                       (with-current-buffer "*Warnings*"
                         (buffer-substring-no-properties before-warn after-warn)))))
            (let ((got-ts-obj (and (boundp 'evil-ts-obj-mode)
                                   (not (null evil-ts-obj-mode)))))
              (unless (eq got-ts-obj want-ts-obj)
                (error "Mode %s: expected evil-ts-obj-mode=%S, got %S"
                       mode want-ts-obj got-ts-obj)))))))

    ;; Popup routing: interactive full-window/drawer/GUD modes must be ignored.
    (dolist (feat '(agent-shell ielm dape ghostel org-timegrid))
      (require feat))
    (dolist (spec '(("Gemini Agent @ smoke" . agent-shell-mode)
                    ("Antigravity Agent @ smoke" . agent-shell-mode)
                    ("*ielm*" . inferior-emacs-lisp-mode)
                    ("*dape-repl*" . dape-repl-mode)
                    ("*ghostel*" . ghostel-mode)
                    ("*Org Time Grid*" . org-timegrid-mode)))
      (let ((buf (get-buffer-create (car spec))))
        (unwind-protect
            (with-current-buffer buf
              (ignore-errors (funcall (cdr spec)))
              (when (ar/popup--match-p buf)
                (error "Expected popup manager to ignore %s (%s)"
                       (car spec) major-mode)))
          (kill-buffer buf))))

    (message "EMACS_BATCH_OK (Emacs %s, Org %s)" emacs-version (org-version))
  '';

  sampleEps = pkgs.writeText "nixdots-smoke.eps" ''
    %!PS-Adobe-3.0 EPSF-3.0
    %%BoundingBox: 0 0 10 10
    newpath 0 0 moveto 10 10 lineto stroke showpage
    %%EOF
  '';
in {
  shell-scripts =
    pkgs.runCommandLocal "check-shell-scripts" {
      nativeBuildInputs = [pkgs.gnugrep];
    } ''
      set -euo pipefail
      count=0
      declare -A bins
      for drv in ${lib.concatStringsSep " " (map (p: "${p}") shellScriptPkgs)}; do
        for bin in "$drv"/bin/*; do
          test -x "$bin"
          bins["$(basename "$bin")"]="$bin"
          count=$((count + 1))
        done
      done

      require_in_wrapper() {
        local script_name="$1"
        shift
        local path="''${bins[$script_name]:-}"
        test -n "$path" || { echo "ERROR: Missing packaged shell script: $script_name" >&2; exit 1; }
        for dep in "$@"; do
          grep -qE "export PATH=.*$dep" "$path" || {
            echo "ERROR: Shell script '$script_name' wrapper missing expected runtimeInput '$dep'" >&2
            exit 1
          }
        done
      }

      require_in_wrapper git-setup git openssh gawk diffutils coreutils gnugrep gh
      "''${bins[git-setup]}" --version | grep -q "^git-setup "
      "''${bins[git-setup]}" --help | grep -q "Usage: git-setup"

      require_in_wrapper post-install-setup age openssh git gh mkpasswd gawk gnused gnugrep coreutils diffutils findutils
      "''${bins[post-install-setup]}" --version | grep -q "^post-install-setup "
      "''${bins[post-install-setup]}" --help | grep -q "Usage: post-install-setup"

      for py_cmd in fconf fe ff fkill fp fssh rmi rmtmp screenshot se; do
        test -n "''${bins[$py_cmd]:-}" || { echo "ERROR: Missing packaged Python script: $py_cmd" >&2; exit 1; }
        "''${bins[$py_cmd]}" --help >/dev/null
      done
      test -n "''${bins[fetch-image]:-}" || { echo "ERROR: Missing packaged Python script: fetch-image" >&2; exit 1; }
      "''${bins[fetch-image]}" >/dev/null

      echo "SHELL_SCRIPTS_OK ($count script(s) syntax/shellcheck/runtimeInputs/CLI verified)" > "$out"
    '';

  emacs-batch-load =
    pkgs.runCommand "check-emacs-batch-load" {
      nativeBuildInputs = [emacsHm.programs.emacs.finalPackage];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_CONFIG_HOME="$HOME/.config"
      export XDG_CACHE_HOME="$HOME/.cache"
      export XDG_DATA_HOME="$HOME/.local/share"
      export XDG_STATE_HOME="$HOME/.local/state"
      mkdir -p "$XDG_CONFIG_HOME/emacs" "$XDG_CACHE_HOME" "$XDG_DATA_HOME" "$XDG_STATE_HOME"
      cp "${emacsHm.xdg.configFile."emacs/nix-env.el".source}" "$XDG_CONFIG_HOME/emacs/nix-env.el"
      cp "${emacsHm.xdg.configFile."emacs/early-init.el".source}" "$XDG_CONFIG_HOME/emacs/early-init.el"
      cp "${emacsHm.xdg.configFile."emacs/init.el".source}" "$XDG_CONFIG_HOME/emacs/init.el"
      emacs --batch \
        -l "$XDG_CONFIG_HOME/emacs/early-init.el" \
        -l "$XDG_CONFIG_HOME/emacs/init.el" \
        -l "${emacsBatchSmokeEl}" 2>&1 | tee "$out"
      if grep -q "Error (use-package):" "$out"; then
        echo "ERROR: One or more use-package blocks raised startup errors!" >&2
        exit 1
      fi
      grep -q "EMACS_BATCH_OK" "$out"
    '';

  nixvim-headless = let
    checkLua = pkgs.writeText "check-nixvim-nvchad.lua" ''
      assert(vim.g.base46_cache ~= nil, "vim.g.base46_cache missing")
      assert(vim.uv.fs_stat(vim.g.base46_cache .. "defaults") ~= nil, "base46 defaults cache missing")
      assert(vim.uv.fs_stat(vim.g.base46_cache .. "statusline") ~= nil, "base46 statusline cache missing")
      for _, cache_name in ipairs({
        "dap",
        "diffview",
        "flash",
        "grug_far",
        "neotest",
        "nvshades",
        "render-markdown",
        "todo",
        "trouble",
        "rainbowdelimiters",
        "snacks",
        "tiny-inline-diagnostic",
        "vim-illuminate",
      }) do
        assert(vim.uv.fs_stat(vim.g.base46_cache .. cache_name) ~= nil, "base46 cache missing: " .. cache_name)
      end
      assert(require("nvconfig").base46.theme == "stylix", "expected nvconfig.base46.theme == 'stylix'")

      local themes = require("nvchad.utils").list_themes()
      assert(vim.tbl_contains(themes, "stylix"), "expected 'stylix' in nvchad.utils.list_themes()")

      local modules = {
        "base46",
        "nvchad",
        "nvchad.tabufline",
        "nvchad.term",
        "nvchad.nvdash",
        "nvchad.blink",
        "nvim-tree",
        "telescope",
        "blink.cmp",
        "luasnip",
        "conform",
        "gitsigns",
        "ibl",
        "which-key",
        "nvim-autopairs",
        "dap",
        "neotest",
        "trouble",
        "aerial",
        "todo-comments",
        "grug-far",
        "diffview",
        "flash",
        "treesitter-context",
        "mini.ai",
        "mini.surround",
        "ts-comments",
        "nvim-ts-autotag",
        "refactoring",
        "overseer",
        "dropbar",
        "persistence",
        "harpoon",
        "fidget",
        "snacks",
        "illuminate",
        "rainbow-delimiters",
        "tiny-inline-diagnostic",
        "treesj",
        "yanky",
        "guess-indent",
        "cloak",
        "dial.map",
        "zen-mode",
        "smart-splits",
        "mini.move",
        "venv-selector",
        "neogen",
        "iron.core",
        "luasnip-latex-snippets",
        "nabla",
        "blink-cmp-latex",
        "render-markdown",
        "img-clip",
        "otter",
        "twilight",
        "blink-cmp-spell",
        "blink-emoji",
      }
      for _, mod in ipairs(modules) do
        local ok, err = pcall(require, mod)
        assert(ok, "failed to load module '" .. mod .. "': " .. tostring(err))
      end

      assert(vim.o.fillchars:find("eob: ", 1, true) ~= nil, "expected fillchars to contain 'eob: '")
      assert(vim.g.mapleader == " ", "expected mapleader == ' '")
      assert(vim.g.vimtex_view_method == "zathura_simple", "expected vimtex_view_method == 'zathura_simple'")
      assert(vim.g.vimtex_view_zathura_check_libsynctex == 0, "expected vimtex_view_zathura_check_libsynctex == 0")

      vim.cmd("enew")
      vim.bo.filetype = "tex"
      local tex_buf = vim.api.nvim_get_current_buf()
      assert(vim.wo.conceallevel == 2, "expected tex conceallevel == 2")
      assert(vim.wo.wrap == true, "expected tex wrap == true")
      assert(vim.wo.spell == true, "expected tex spell == true")
      assert(vim.treesitter.highlighter.active[tex_buf] == nil, "expected treesitter highlighter inactive on tex buffer")

      assert(vim.g.bullets_set_mappings == 0, "expected bullets_set_mappings == 0")
      vim.cmd("enew")
      vim.bo.filetype = "markdown"
      assert(vim.wo.wrap == true, "expected markdown wrap == true")
      assert(vim.wo.linebreak == true, "expected markdown linebreak == true")
      assert(vim.wo.conceallevel == 2, "expected markdown conceallevel == 2")
      assert(vim.wo.spell == true, "expected markdown spell == true")

      assert(require("telescope").extensions.manix ~= nil, "expected telescope manix extension loaded")
      local nixd_cfg = vim.lsp.config.nixd
      assert(
        nixd_cfg ~= nil
          and nixd_cfg.settings ~= nil
          and nixd_cfg.settings.nixd ~= nil
          and nixd_cfg.settings.nixd.options ~= nil
          and nixd_cfg.settings.nixd.options.nixos.expr:find("aevora", 1, true) ~= nil,
        "expected nixd nixos options expr configured for aevora"
      )
      print("NIXVIM_HEADLESS_OK")
    '';
  in
    pkgs.runCommand "check-nixvim-headless" {
      nativeBuildInputs = [aevoraHm.programs.nixvim.build.package pkgs.gnugrep];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_CONFIG_HOME="$HOME/.config"
      export XDG_DATA_HOME="$HOME/.local/share"
      export XDG_STATE_HOME="$HOME/.local/state"
      export XDG_CACHE_HOME="$HOME/.cache"
      mkdir -p "$XDG_CONFIG_HOME/nvim/lua/themes" "$XDG_CONFIG_HOME/nvim/queries/nix" \
        "$XDG_DATA_HOME" "$XDG_STATE_HOME" "$XDG_CACHE_HOME"
      ln -s "${aevoraHm.xdg.configFile."nvim/init.lua".source}" "$XDG_CONFIG_HOME/nvim/init.lua"
      ln -s "${aevoraHm.xdg.configFile."nvim/lua/chadrc.lua".source}" "$XDG_CONFIG_HOME/nvim/lua/chadrc.lua"
      ln -s "${aevoraHm.xdg.configFile."nvim/lua/themes/stylix.lua".source}" "$XDG_CONFIG_HOME/nvim/lua/themes/stylix.lua"
      ln -s "${aevoraHm.xdg.configFile."nvim/queries/nix/injections.scm".source}" "$XDG_CONFIG_HOME/nvim/queries/nix/injections.scm"
      nvim --headless +"luafile ${checkLua}" +qall 2>&1 | tee "$out"
      if grep -qE "Error detected while processing|^E[0-9]+:" "$out"; then
        echo "ERROR: Neovim reported startup errors during headless check!" >&2
        exit 1
      fi
      grep -q "NIXVIM_HEADLESS_OK" "$out"
    '';

  texlive-compile =
    pkgs.runCommand "check-texlive-compile" {
      nativeBuildInputs = [customTex];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_CACHE_HOME="$TMPDIR/cache"
      export TEXMFHOME="$TMPDIR/texmf-home"
      export TEXMFVAR="$TMPDIR/texmf-var"
      export TEXMFCACHE="$TMPDIR/texmf-var"
      export OSFONTDIR="${customTex.fonts}"
      export FONTCONFIG_FILE="${customTex.fontconfigFile}"
      mkdir -p "$HOME" "$XDG_CACHE_HOME" "$TEXMFHOME" "$TEXMFVAR" work "$out"
      cp "${sampleTex}" work/smoke.tex
      cp "${sampleBib}" work/refs.bib
      cp "${sampleUnicodeTex}" work/unicode.tex
      cp "${sampleEps}" work/smoke.eps
      cd work

      check_log_compat() {
        local log_file="$1"
        if grep -qE "You have requested release|Mismatched LaTeX support files" "$log_file"; then
          echo "ERROR: LaTeX2e/expl3 format mismatch detected in $log_file" >&2
          grep -n -C 1 -E "You have requested release|Mismatched LaTeX support files" "$log_file" >&2
          exit 1
        fi
      }

      pdflatex -interaction=nonstopmode -halt-on-error smoke.tex
      check_log_compat smoke.log
      biber smoke
      test -s smoke.bbl
      makeglossaries smoke
      test -s smoke.gls
      rm -f smoke.gls
      makeglossaries-lite smoke
      test -s smoke.gls
      pdflatex -interaction=nonstopmode -halt-on-error smoke.tex
      pdflatex -interaction=nonstopmode -halt-on-error smoke.tex
      test -s smoke.pdf

      latexmk -pdf -interaction=nonstopmode -halt-on-error -outdir=mk smoke.tex
      test -s mk/smoke.pdf

      epstopdf --outfile=eps1.pdf smoke.eps
      repstopdf --outfile=eps2.pdf smoke.eps
      test -s eps1.pdf
      test -s eps2.pdf

      xelatex -interaction=nonstopmode -halt-on-error -jobname=unicode-xe unicode.tex
      check_log_compat unicode-xe.log
      lualatex -interaction=nonstopmode -halt-on-error -jobname=unicode-lua unicode.tex
      check_log_compat unicode-lua.log
      test -s unicode-xe.pdf
      test -s unicode-lua.pdf

      cp smoke.pdf "$out/smoke.pdf"
    '';

  nix-lint =
    pkgs.runCommandLocal "check-nix-lint" {
      nativeBuildInputs = [pkgs.alejandra pkgs.deadnix pkgs.statix];
    } ''
            set -euo pipefail
            alejandra --check "${self}"
            # `secrets.nix` intentionally retains the Phase-1 `zephyrus` placeholder key until bootstrapped.
            deadnix --fail --no-lambda-arg --no-underscore --exclude "${self}/secrets.nix" "${self}"
            cat > "$TMPDIR/statix.toml" <<'EOF'
      # `repeated_keys` disabled because `post-install-setup` manages a standalone `nixDots.secrets = { ... };` block in `hosts/*/configuration.nix`.
      disabled = ["empty_pattern", "repeated_keys"]
      EOF
            statix check -c "$TMPDIR/statix.toml" -i '*hardware-configuration.nix' "${self}"
            echo "NIX_LINT_OK" > "$out"
    '';
}
