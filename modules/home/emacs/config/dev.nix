{...}: ''
  ;;; dev-config.el --- IDE tooling: treesit, lsp-mode + lsp-ui, flymake, dape, apheleia -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; IDE module for NixOS Emacs 31.1:
  ;; - Tree-sitter grammars are provisioned declaratively via
  ;;   `epkgs.treesit-grammars.with-all-grammars' (on `treesit-extra-load-path'
  ;;   via NixOS site-start.el); runtime grammar compilation is disabled.
  ;; - `lsp-mode' + `lsp-ui' + `consult-lsp' + `lsp-treemacs' are built with
  ;;   compile-time `LSP_USE_PLISTS="true"'.
  ;; - `flymake' + `flymake-popon', `apheleia', `dape', and `envrc'.

  ;;; Code:

  (require 'ar-macros)

  (declare-function ar/lsp-sync-workspaces "dev-config")
  (declare-function lsp-workspace-folders-add "lsp-mode")
  (declare-function lsp-session "lsp-mode")
  (declare-function lsp--session-workspaces "lsp-mode")
  (declare-function lsp-execute-code-action-by-kind "lsp-mode")
  (declare-function consult-lsp-symbols "consult-lsp")

  (defvar lsp-ui-mode-map)
  (defvar lsp-mode-map)
  (defvar lsp-python-ty-clients-server-command)
  (defvar lsp-enabled-clients)
  (defvar lsp-use-plists)

  ;; Tree-sitter: use Nix-bundled grammars without overwriting `treesit-extra-load-path'.
  (use-package treesit
    :if (treesit-available-p)
    :custom
    (treesit-auto-install-grammar nil)
    (treesit-enabled-modes t)
    (treesit-font-lock-level 4))

  ;; Language servers: lsp-mode.
  (defcustom ar/lsp-excluded-modes
    '(emacs-lisp-mode lisp-interaction-mode lisp-mode
                      makefile-mode makefile-ts-mode snippet-mode ron-mode)
    "Major modes in which lsp auto-start is never attempted."
    :type '(repeat symbol)
    :group 'ar)

  (defun ar/lsp-ensure-maybe ()
    "Start lsp for the current buffer unless its mode is excluded.
  Interactive sessions defer through `lsp-deferred'.  Batch runs import
  the buffer directory as a workspace folder and call `lsp' directly."
    (unless (apply #'derived-mode-p ar/lsp-excluded-modes)
      ;; Python uses Astral's ty (types/navigation) + ruff (lint/fixes/imports).
      (when (derived-mode-p 'python-base-mode)
        (setq-local lsp-enabled-clients '(ty-ls ruff)))
      (if noninteractive
          (progn
            (require 'lsp-mode)
            (lsp-workspace-folders-add default-directory)
            (lsp))
        (lsp-deferred))))

  (use-package lsp-mode
    :defer t
    :commands (lsp lsp-deferred
                   lsp-execute-code-action
                   lsp-organize-imports
                   lsp-rename
                   lsp-find-declaration
                   lsp-find-type-definition
                   lsp-find-implementation
                   lsp-inlay-hints-mode
                   lsp-semantic-tokens-mode)
    :hook ((prog-mode . ar/lsp-ensure-maybe)
           (lsp-completion-mode . ar/lsp-completion-orderless))
    :preface
    (defun ar/lsp-completion-orderless ()
      "Use orderless for the `lsp-capf' completion category."
      (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
            '(orderless)))
    :custom
    (lsp-log-io nil)
    (lsp-idle-delay 0.500)
    (lsp-file-watch-threshold 2000)
    (lsp-completion-provider :none)
    (lsp-diagnostics-provider :flymake)
    (lsp-semantic-tokens-enable t)
    (lsp-eldoc-render-all t)
    :config
    ;; Plist-consistency tripwire: verify compile-time and runtime match.
    (with-eval-after-load 'lsp-completion
      (when (and (boundp 'lsp-completion-plist-value-when-compiled)
                 (not (equal lsp-use-plists
                             lsp-completion-plist-value-when-compiled)))
        (warn "LSP_USE_PLISTS mismatch: lsp-mode compiled with lsp-use-plists=%s but runs with %s"
              lsp-completion-plist-value-when-compiled lsp-use-plists)))

    (defvar lsp--workspaces nil
      "Live mirror of the lsp session's real workspaces.")
    (defun ar/lsp-sync-workspaces (&rest _)
      "Refresh the `lsp--workspaces' mirror from the live lsp session."
      (setq lsp--workspaces (lsp--session-workspaces (lsp-session))))
    (add-hook 'lsp-after-initialize-hook #'ar/lsp-sync-workspaces)
    (add-hook 'lsp-after-open-hook #'ar/lsp-sync-workspaces)
    (add-hook 'lsp-after-uninitialized-functions #'ar/lsp-sync-workspaces))

  (use-package lsp-python-ty
    :after lsp-mode
    :custom
    (lsp-python-ty-clients-server-command '("ty" "server")))

  (ar/define-large-file-guard lsp-inlay-hints-mode)

  ;; lsp-ui: sideline diagnostics, hover doc popup, peek definitions.
  (use-package lsp-ui
    :after lsp-mode
    :commands (lsp-ui-doc-show lsp-ui-doc-glance lsp-ui-sideline-mode lsp-ui-peek-mode)
    :hook (lsp-mode . lsp-ui-mode)
    :custom
    (lsp-ui-doc-enable t)
    (lsp-ui-doc-position 'at-point)
    (lsp-ui-doc-use-childframe t)
    (lsp-ui-sideline-enable t)
    (lsp-ui-sideline-show-hover nil)
    (lsp-ui-sideline-show-diagnostics nil)
    (lsp-ui-peek-enable t)
    (lsp-ui-peek-list-width 60)
    (lsp-ui-imenu-buffer-position 'right)
    :bind (:map lsp-ui-mode-map
                ("C-c l d" . lsp-ui-doc-glance)
                ("C-c l p" . lsp-ui-peek-find-references)))

  ;; Workspace symbol search through consult.
  (use-package consult-lsp
    :after (consult lsp-mode)
    :config
    (define-key lsp-mode-map [remap xref-find-apropos] #'consult-lsp-symbols))

  ;; Treemacs views over LSP data.
  (use-package lsp-treemacs
    :defer t
    :commands (lsp-treemacs-errors-list lsp-treemacs-symbols))

  ;; Diagnostics: built-in flymake + flymake-popon at point.
  (use-package flymake
    :defer t
    :commands (flymake-goto-next-error
               flymake-goto-prev-error
               flymake-show-buffer-diagnostics
               flymake-show-project-diagnostics
               flymake-start)
    :hook (prog-mode . flymake-mode)
    :custom
    (flymake-show-diagnostics-at-end-of-line nil))

  (use-package flymake-popon
    :after flymake
    :commands (flymake-popon-mode)
    :hook (flymake-mode . flymake-popon-mode))

  ;; Python: interpreter and indentation.
  (use-package python
    :defer t
    :custom
    (python-shell-completion-native-enable nil)
    (python-indent-guess-indent-offset-verbose nil)
    (python-indent-offset 4)
    :config
    (when (executable-find "ipython")
      (setq python-shell-interpreter "ipython"
            python-shell-interpreter-args "-i --simple-prompt --no-color-info")))

  ;; Asynchronous formatting on save via apheleia.
  (use-package apheleia
    :hook (prog-mode . apheleia-mode)
    :custom
    (apheleia-hide-log-buffers t)
    :config
    (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff))
    (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)))

  (defun ar/python-ruff-fix-all ()
    "Apply ruff's fix-all code action (safe autofixes) to the buffer."
    (interactive)
    (lsp-execute-code-action-by-kind "source.fixAll"))

  ;; Debugger: dape (DAP).
  (use-package dape
    :defer t
    :commands (dape dape-breakpoint-toggle dape-breakpoint-log dape-breakpoint-expression
                    dape-continue dape-next dape-step-in dape-step-out dape-restart dape-kill
                    dape-pause dape-disconnect dape-evaluate-expression dape-repl dape-info
                    dape-quit)
    :custom
    (dape-buffer-window-arrangement 'gud)
    (dape-cwd-function #'dape--default-cwd))

  ;; Direnv: per-directory environment isolation.
  (use-package envrc
    :hook (after-init . envrc-global-mode))

  ;; Code leader tree (SPC c).
  (ar/global-leader
    "c"     '(:ignore t :wk "code")
    "c a"   '(lsp-execute-code-action :wk "Code actions (lightbulb)")
    "c i"   '(lsp-organize-imports :wk "Organize imports")
    "c r"   '(lsp-rename :wk "Rename symbol")
    "c f"   '(apheleia-format-buffer :wk "Format buffer (async)")
    "c e"   '(consult-flymake :wk "Diagnostics (consult)")
    "c E"   '(flymake-show-project-diagnostics :wk "Project diagnostics")
    "c B"   '(flymake-show-buffer-diagnostics :wk "Buffer diagnostics")
    "c !"   '(flymake-start :wk "Force diagnostics run")
    "c H"   '(lsp-inlay-hints-mode :wk "Toggle inlay hints")
    "c T"   '(lsp-semantic-tokens-mode :wk "Toggle semantic tokens")
    "c D"   '(xref-find-references :wk "Find references")
    "c A"   '(consult-lsp-symbols :wk "Workspace symbols")
    "c x"   '(lsp-treemacs-errors-list :wk "Problems panel (treemacs)")
    "c y"   '(lsp-treemacs-symbols :wk "Symbols view (treemacs)")
    "c d"   '(:ignore t :wk "debug")
    "c d d" '(dape :wk "Start debugger (dape)")
    "c d b" '(dape-breakpoint-toggle :wk "Toggle breakpoint")
    "c d c" '(dape-continue :wk "Continue")
    "c d n" '(dape-next :wk "Next step")
    "c d s" '(dape-step-in :wk "Step in")
    "c d o" '(dape-step-out :wk "Step out")
    "c d r" '(dape-restart :wk "Restart")
    "c d q" '(dape-quit :wk "Quit / Kill")
    "c d i" '(dape-info :wk "Info / UI")
    "c d R" '(dape-repl :wk "REPL")
    "c g"   '(:ignore t :wk "goto")
    "c g d" '(xref-find-definitions :wk "Definition")
    "c g D" '(lsp-find-declaration :wk "Declaration")
    "c g t" '(lsp-find-type-definition :wk "Type definition")
    "c g i" '(lsp-find-implementation :wk "Implementation"))

  (general-define-key
   :states 'motion
   "] e" #'flymake-goto-next-error
   "[ e" #'flymake-goto-prev-error)

  (general-define-key
   :states 'normal
   "K" #'eldoc
   "<f2>" #'lsp-rename)

  (provide 'dev-config)
  ;;; dev-config.el ends here
''
