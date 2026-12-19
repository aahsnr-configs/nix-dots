;;; dev-config.el --- IDE tooling: treesit, eglot, refactor, flymake, dape, apheleia -*- lexical-binding: t; -*-

;;; Commentary:

;; IDE module for NixOS Emacs 32+ (`emacs-igc-pgtk'):
;; - Tree-sitter grammars are provisioned declaratively via
;;   `epkgs.treesit-grammars.with-all-grammars' (on `treesit-extra-load-path'
;;   via NixOS site-start.el); runtime grammar compilation is disabled.
;; - Built-in `eglot' + `refactor' + `consult-eglot' for language servers.
;; - Built-in `flymake' (manual-only inline diagnostics), `apheleia', `dape',
;;   and `envrc'.

;;; Code:

(require 'macros-config)

(declare-function ar/eldoc-hover "eldoc-popup")
(declare-function ar/eldoc-popup--display "eldoc-popup")
(declare-function eglot-ensure "eglot")
(declare-function consult-eglot-symbols "consult-eglot")
(declare-function flymake--update-current-eol-overlay "flymake")

(defvar eglot-mode-map)
(defvar eglot-server-programs)
(defvar eldoc-display-functions)
(defvar flymake--eol-current-overlay)

;; Tree-sitter: use Nix-bundled grammars without overwriting `treesit-extra-load-path'.
(use-package treesit
  :if (treesit-available-p)
  :custom
  (treesit-auto-install-grammar nil)
  (treesit-enabled-modes t)
  (treesit-font-lock-level 4))

;; Language servers: built-in Eglot + refactor + consult-eglot.
(defcustom ar/eglot-excluded-modes
  '(emacs-lisp-mode lisp-interaction-mode lisp-mode
                    makefile-mode makefile-ts-mode snippet-mode ron-mode)
  "Major modes in which Eglot auto-start is never attempted."
  :type '(repeat symbol)
  :group 'ar)

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/eglot-ensure-maybe ()
  "Start Eglot for the current buffer unless its mode is excluded."
  (unless (or noninteractive
              (and buffer-file-name
                   (string-prefix-p ".emjupy_"
                                    (file-name-nondirectory buffer-file-name)))
              (apply #'derived-mode-p ar/eglot-excluded-modes))
    (eglot-ensure)))

(use-package eglot
  :defer t
  :commands (eglot eglot-ensure
                   eglot-code-actions
                   eglot-find-declaration
                   eglot-find-typeDefinition
                   eglot-find-implementation
                   eglot-inlay-hints-mode
                   eglot-semantic-tokens-mode)
  :hook ((prog-mode . ar/eglot-ensure-maybe)
         (eglot-managed-mode . ar/eglot-completion-orderless))
  :preface
  ;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
  (defun ar/eglot-completion-orderless ()
    "Use orderless for the `eglot-capf' completion category."
    (setf (alist-get 'styles (alist-get 'eglot-capf completion-category-defaults))
          '(orderless)))
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format full))
  (eglot-documentation-renderer 'markdown-ts-view-mode)
  :config
  (add-to-list 'eglot-server-programs '((nix-mode nix-ts-mode) . ("nixd")))
  (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) . ("ty" "server"))))

(ar/define-large-file-guard eglot-inlay-hints-mode)

;; Built-in Emacs 32 unified refactoring frontend (backed by Eglot).
(use-package refactor
  :defer t
  :commands (refactor refactor-rename refactor-organize-imports))

;; Workspace symbol search through consult.
(use-package consult-eglot
  :after (consult eglot)
  :commands (consult-eglot-symbols)
  :config
  (define-key eglot-mode-map [remap xref-find-apropos] #'consult-eglot-symbols))

;; Built-in ElDoc: keep echo area single-line while typing; PGTK child-frame on `K'.
(autoload 'ar/eldoc-hover "eldoc-popup" nil t)

(use-package eldoc
  :defer t
  :custom
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-echo-area-prefer-doc-buffer t)
  :config
  (require 'eldoc-popup)
  (setq eldoc-display-functions
        '(eldoc-display-in-echo-area ar/eldoc-popup--display)))

;; Diagnostics: built-in flymake with manual-only Emacs 32 inline diagnostics.
(defvar ar/flymake--manual-inline-request nil
  "Non-nil only while manually displaying inline Flymake diagnostics.")

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(define-advice flymake--update-current-eol-overlay (:before-while (&rest _) manual-only)
  "Suppress automatic inline display; dismiss an open overlay after leaving its line."
  (if ar/flymake--manual-inline-request
      t
    (when (and (bound-and-true-p flymake--eol-current-overlay)
               (overlay-buffer flymake--eol-current-overlay)
               (not (<= (line-beginning-position)
                        (overlay-start flymake--eol-current-overlay)
                        (line-end-position))))
      (overlay-put flymake--eol-current-overlay 'display nil)
      (setq flymake--eol-current-overlay nil))
    nil))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/flymake-toggle-inline-diagnostic ()
  "Manually show or hide the fancy inline Flymake diagnostic on the current line."
  (interactive)
  (require 'flymake)
  (if (and (bound-and-true-p flymake--eol-current-overlay)
           (overlay-buffer flymake--eol-current-overlay)
           (<= (line-beginning-position)
               (overlay-start flymake--eol-current-overlay)
               (line-end-position)))
      (progn
        (overlay-put flymake--eol-current-overlay 'display nil)
        (setq flymake--eol-current-overlay nil))
    (let ((ar/flymake--manual-inline-request t))
      (flymake--update-current-eol-overlay)
      (unless (bound-and-true-p flymake--eol-current-overlay)
        (message "No Flymake diagnostics on current line")))))

(use-package flymake
  :defer t
  :commands (flymake-goto-next-error
             flymake-goto-prev-error
             flymake-show-buffer-diagnostics
             flymake-show-project-diagnostics
             flymake-start)
  :hook (prog-mode . flymake-mode)
  :custom
  (flymake-show-diagnostics-at-end-of-line nil)
  (flymake-inline-diagnostics '((current-line . fancy) (t . nil))))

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
  (setf (alist-get 'alejandra apheleia-formatters) '("alejandra" "--quiet"))
  (setf (alist-get 'nix-mode apheleia-mode-alist) 'alejandra)
  (setf (alist-get 'nix-ts-mode apheleia-mode-alist) 'alejandra)
  (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-isort ruff))
  (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-isort ruff)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/python-ruff-fix-all ()
  "Apply ruff safe autofixes to the current file and revert the buffer."
  (interactive)
  (unless buffer-file-name
    (user-error "Buffer is not visiting a file"))
  (unless (executable-find "ruff")
    (user-error "ruff executable not found on PATH"))
  (when (buffer-modified-p)
    (save-buffer))
  (with-current-buffer (get-buffer-create "*ruff-fix*")
    (erase-buffer))
  (let ((exit-code (call-process "ruff" nil "*ruff-fix*" nil
                                 "check" "--fix" buffer-file-name)))
    (revert-buffer t t t)
    (if (zerop exit-code)
        (message "Ruff autofixes applied cleanly")
      (message "Ruff finished with exit code %d (see *ruff-fix*)" exit-code))))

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
  "c a"   '(refactor :wk "Code actions (refactor)")
  "c i"   '(refactor-organize-imports :wk "Organize imports")
  "c r"   '(refactor-rename :wk "Rename symbol")
  "c f"   '(apheleia-format-buffer :wk "Format buffer (async)")
  "c e"   '(consult-flymake :wk "Diagnostics (consult)")
  "c E"   '(flymake-show-project-diagnostics :wk "Project diagnostics")
  "c B"   '(flymake-show-buffer-diagnostics :wk "Buffer diagnostics")
  "c I"   '(ar/flymake-toggle-inline-diagnostic :wk "Toggle inline diagnostic")
  "c K"   '(eldoc-doc-buffer :wk "ElDoc buffer")
  "c !"   '(flymake-start :wk "Force diagnostics run")
  "c H"   '(eglot-inlay-hints-mode :wk "Toggle inlay hints")
  "c T"   '(eglot-semantic-tokens-mode :wk "Toggle semantic tokens")
  "c D"   '(xref-find-references :wk "Find references")
  "c A"   '(consult-eglot-symbols :wk "Workspace symbols")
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
  "c g D" '(eglot-find-declaration :wk "Declaration")
  "c g t" '(eglot-find-typeDefinition :wk "Type definition")
  "c g i" '(eglot-find-implementation :wk "Implementation"))

(general-define-key
 :states 'motion
 "]e" #'flymake-goto-next-error
 "[e" #'flymake-goto-prev-error)

(general-define-key
 :states 'normal
 "K" #'ar/eldoc-hover
 "<f2>" #'refactor-rename)

(provide 'dev-config)
;;; dev-config.el ends here
