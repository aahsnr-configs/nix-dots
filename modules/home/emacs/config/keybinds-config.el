;;; keybinds-config.el --- Leader trees, transient menus, windows, misc bindings -*- lexical-binding: t; -*-

;;; Commentary:

;; Unified escape/minibuffer plumbing, global/local leader trees, Gemini AI
;; leader bindings (`SPC o a'), transient, which-key, and window management.

;;; Code:

(require 'nix-env)
(require 'macros-config)

(defvar ar/config-dir)

(declare-function ar/escape-key "core-config")
(declare-function ar/global-zoom-in "ui-config")
(declare-function ar/global-zoom-out "ui-config")
(declare-function ar/global-zoom-reset "ui-config")
(declare-function emjupy-next-cell "emjupy")
(declare-function emjupy-previous-cell "emjupy")
(declare-function emjupy-execute-cell-at-point "emjupy")
(declare-function emjupy-list-open "emjupy")
(declare-function emjupy-list-up "emjupy")
(declare-function emjupy-list-refresh "emjupy")
(declare-function emjupy-list-kill-kernel "emjupy")
(declare-function emjupy-list-kill-all-kernels "emjupy")
(declare-function emjupy-list-dired "emjupy")
(declare-function emjupy-create-new-notebook "emjupy")

;; Unified escape and minibuffer history binding.
(defvar ar/minibuffer-escape-maps
  '(minibuffer-local-map
    minibuffer-local-ns-map
    minibuffer-local-completion-map
    minibuffer-local-must-match-map
    minibuffer-local-isearch-map
    read-expression-map
    evil-ex-completion-map
    evil-ex-search-keymap)
  "Minibuffer and Ex keymaps receiving the escape and history bindings.")

(dolist (map-sym ar/minibuffer-escape-maps)
  (when (boundp map-sym)
    (define-key (symbol-value map-sym) (kbd "<escape>") #'ar/escape-key)
    (unless (eq map-sym 'minibuffer-local-isearch-map)
      (define-key (symbol-value map-sym) (kbd "C-s") #'consult-history))))

(general-define-key
 :states '(normal visual motion)
 "<escape>" #'ar/escape-key)

(defun ar/open-config-dir ()
  "Open the NixOS Emacs configuration directory."
  (interactive)
  (find-file ar/config-dir))

(defun ar/open-init-file ()
  "Open editable `init.el' from `ar/config-dir', falling back to `user-init-file'."
  (interactive)
  (let ((repo-init (expand-file-name "config/init.el" ar/config-dir)))
    (find-file (if (file-exists-p repo-init) repo-init user-init-file))))

(ar/global-leader
  ;; File operations (SPC f).
  "f"     '(:ignore t :wk "file")
  "f f"   '(find-file :wk "Find file")
  "f r"   '(consult-recent-file :wk "Recent files")
  "f s"   '(save-buffer :wk "Save file")
  "f S"   '(write-file :wk "Save as")
  "f l"   '(reload-init-file :wk "Reload config")
  "f e"   '(:ignore t :wk "emacs")
  "f e d" '(ar/open-config-dir :wk "Open config root")
  "f e i" '(ar/open-init-file :wk "Open init.el")
  "f P"   '(ar/dashboard-open-config :wk "Open config root")
  "f d"   '(consult-dir :wk "Change directory")
  "f j"   '(consult-dir-jump-file :wk "Jump to file in dir")
  ;; Help (SPC h).
  "h"     '(:ignore t :wk "help")
  "h d h" '(info-emacs-manual :wk "Emacs manual")
  ;; Search operations (SPC s).
  "s"     '(:ignore t :wk "search")
  "s c"   '(evil-ex-nohighlight :wk "Clear highlights")
  "s s"   '(consult-line :wk "Search buffer")
  "s S"   '(consult-line-multi :wk "Search buffers")
  "s p"   '(consult-ripgrep :wk "Search project")
  "s d"   '(consult-dir :wk "Search directory")
  "s i"   '(consult-imenu :wk "Imenu")
  "s I"   '(consult-imenu-multi :wk "Imenu multi")
  "s o"   '(consult-outline :wk "Outline")
  "s b"   '(consult-line :wk "Search buffer")
  "s m"   '(consult-mark :wk "Mark ring")
  "s e"   '(consult-isearch-history :wk "Search history")
  "s r"   '(vertico-repeat :wk "Repeat last search")
  ;; Session management (SPC q).
  "q"     '(:ignore t :wk "quit/session")
  "q q"   '(save-buffers-kill-terminal :wk "Quit Emacs")
  "q Q"   '(kill-emacs :wk "Quit (no save)")
  "q f"   '(delete-frame :wk "Delete frame")
  "q s"   '(bufferlo-bm-frame-save :wk "Save frame bookmark")
  "q l"   '(bufferlo-bm-frame-load :wk "Load frame bookmark")
  "q L"   '(bufferlo-bm-load :wk "Load workspace bookmark")
  "RET"   '(bookmark-jump :wk "Jump to bookmark")
  ;; Open / applications (SPC o) additions.
  "o b"   '(browse-url-of-file :wk "Browser")
  "o f"   '(make-frame :wk "New frame")
  "o F"   '(select-frame-by-name :wk "Select frame")
  "o i"   '(ielm :wk "REPL (Elisp)"))

;; Gemini AI assistants (SPC o a): agent-shell (Gemini CLI / Antigravity ACP) + gptel (Gemini API).
(ar/global-leader
  "o a"   '(:ignore t :wk "Gemini AI")
  "o a i" '(ar/llm-gemini-agent :wk "Gemini CLI (agent-shell)")
  "o a A" '(ar/llm-antigravity-agent :wk "Antigravity (agy acp)")
  "o a p" '(agent-shell :wk "Pick ACP agent")
  "o a g" '(gptel :wk "Gemini chat (gptel)")
  "o a s" '(gptel-send :wk "Send prompt/selection")
  "o a q" '(gptel-quick :wk "Quick explain at point")
  "o a m" '(ar/llm-gptel-menu :wk "Gemini gptel menu")
  "o a r" '(ar/llm-gptel-rewrite :wk "Rewrite with Gemini")
  "o a a" '(ar/llm-gptel-add :wk "Add Gemini context")
  "o a ?" '(ar/llm-check-prerequisites :wk "Check Gemini tools"))

;; Jupyter REPLs, code-cells, emjupy notebooks, and HTML viewer.
(ar/global-leader
  "o j"   '(:ignore t :wk "Jupyter")
  "o j r" '(jupyter-run-repl :wk "Run kernel REPL")
  "o j c" '(jupyter-connect-repl :wk "Connect to kernel")
  "o j s" '(jupyter-server-list-kernels :wk "Manage server kernels")
  "o j a" '(jupyter-repl-associate-buffer :wk "Associate buffer with REPL")
  "o j o" '(ar/emjupy-open-ipynb :wk "Open .ipynb in emjupy")
  "o j l" '(emjupy-login :wk "Login to Jupyter server")
  "o j d" '(emjupy-server-dashboard :wk "Server dashboard (emjupy)")
  "o j b" '(emjupy-switch-notebook :wk "Switch emjupy notebook")
  "o j n" '(emjupy-create-new-notebook :wk "New emjupy notebook")
  "o j S" '(emjupy-status :wk "emjupy status")
  "o j h" '(ar/jupyter-html-clean-cache :wk "Clean HTML output cache"))

;; Python evaluation, code-cells, and REPL controls under SPC m.
(with-eval-after-load 'python
  (general-define-key
   :states '(normal insert visual emacs)
   :keymaps 'python-base-mode-map
   :prefix "SPC m"
   :global-prefix "C-SPC m"
   "f" '(ar/python-ruff-fix-all :wk "Ruff fix all")
   "i" '(refactor-organize-imports :wk "Organize imports")
   "r" '(jupyter-run-repl :wk "Run Jupyter REPL")
   "c" '(jupyter-connect-repl :wk "Connect to kernel")
   "a" '(jupyter-repl-associate-buffer :wk "Associate with REPL")
   "z" '(jupyter-repl-pop-to-buffer :wk "Go to REPL")
   "s" '(jupyter-repl-scratch-buffer :wk "REPL scratch buffer")
   "e" '(jupyter-eval-line-or-region :wk "Eval line/region")
   "E" '(jupyter-eval-string-command :wk "Eval expression")
   "d" '(jupyter-eval-defun :wk "Eval defun")
   "b" '(jupyter-eval-buffer :wk "Eval buffer")
   "h" '(jupyter-inspect-at-point :wk "Inspect at point")
   "o" '(jupyter-eval-remove-overlays :wk "Clear result overlays")
   "k" '(jupyter-repl-restart-kernel :wk "Restart kernel")
   "x" '(jupyter-repl-interrupt-kernel :wk "Interrupt kernel")
   "m" '(code-cells-mode :wk "Toggle code-cells mode")
   "n" '(code-cells-forward-cell :wk "Next cell")
   "p" '(code-cells-backward-cell :wk "Previous cell")
   "N" '(code-cells-move-cell-down :wk "Move cell down")
   "P" '(code-cells-move-cell-up :wk "Move cell up")
   "RET" '(code-cells-eval-and-step :wk "Eval cell & step")
   "v" '(code-cells-eval :wk "Eval cell/region")
   "A" '(code-cells-eval-above :wk "Eval cells above")
   "B" '(code-cells-eval-below :wk "Eval cells below")
   "J" '(ar/emjupy-open-ipynb :wk "Open .ipynb in emjupy")))

(with-eval-after-load 'code-cells
  (general-define-key
   :states '(normal visual motion)
   :keymaps 'code-cells-mode-map
   "]j" #'code-cells-forward-cell
   "[j" #'code-cells-backward-cell))

;; Jupyter Org Babel and loopback HTML viewer controls.
(with-eval-after-load 'org
  (general-define-key
   :states '(normal insert visual emacs)
   :keymaps 'org-mode-map
   :prefix "SPC m"
   :global-prefix "C-SPC m"
   "j" '(:ignore t :wk "Jupyter")
   "j s" '(org-babel-jupyter-scratch-buffer :wk "Jupyter scratch buffer")
   "j q" '(jupyter-org-toggle-request-queuing :wk "Toggle request queue")
   "j v" '(ar/jupyter-html-open-at-point :wk "Open HTML output at point")
   "j V" '(ar/jupyter-html-toggle-auto-open :wk "Toggle HTML auto-open")
   "j x" '(ar/jupyter-html-stop-server :wk "Stop HTML viewer server")))

;; emjupy notebook and server dashboard Evil bindings.
(with-eval-after-load 'emjupy-mode
  (general-define-key
   :states '(normal insert visual emacs)
   :keymaps 'emjupy-mode-map
   :prefix "SPC m"
   :global-prefix "C-SPC m"
   "RET" '(emjupy-execute-cell-and-goto-next :wk "Run cell & next")
   "e" '(emjupy-execute-cell-and-goto-next :wk "Run cell & next")
   "E" '(emjupy-execute-cell-at-point :wk "Run cell (stay)")
   "n" '(emjupy-next-cell :wk "Next cell")
   "p" '(emjupy-previous-cell :wk "Previous cell")
   "a" '(emjupy-insert-cell-above :wk "Insert cell above")
   "b" '(emjupy-insert-cell-below :wk "Insert cell below")
   "d" '(emjupy-delete-cell :wk "Delete cell")
   "t" '(emjupy-cycle-cell-type :wk "Cycle cell type")
   "s" '(emjupy-split-cell :wk "Split cell")
   "j" '(emjupy-join-cell-above :wk "Join cell above")
   "N" '(emjupy-move-cell-down :wk "Move cell down")
   "P" '(emjupy-move-cell-up :wk "Move cell up")
   "'" '(emjupy-edit-cell-externally :wk "Edit code in shadow/Eglot")
   "f" '(emjupy-open-output :wk "Open figure/widget window")
   "o" '(emjupy-toggle-cell-output :wk "Toggle cell output")
   "i" '(emjupy-toggle-cell-code :wk "Toggle cell code")
   "l" '(emjupy-clear-cell-output :wk "Clear cell output")
   "L" '(emjupy-clear-all-outputs :wk "Clear all outputs")
   "q" '(emjupy-toc :wk "Toggle outline TOC")
   "w" '(emjupy-save-notebook :wk "Save notebook")
   "k" '(emjupy-restart-kernel :wk "Restart kernel")
   "x" '(emjupy-interrupt-kernel :wk "Interrupt kernel")
   "r" '(emjupy-reconnect-kernel :wk "Reconnect kernel")
   "K" '(emjupy-connect-kernel-interactive :wk "Select/switch kernel")
   "S" '(emjupy-status :wk "Notebook status")
   "?" '(emjupy-menu :wk "emjupy menu")
   "X" '(emjupy-export-py :wk "Export to percent .py")
   "T" '(emjupy-trust-notebook :wk "Trust notebook")
   "D" '(emjupy-lsp-diagnose :wk "Diagnose LSP"))
  (general-define-key
   :states '(normal visual motion)
   :keymaps 'emjupy-mode-map
   "]j" #'emjupy-next-cell
   "[j" #'emjupy-previous-cell
   "S-<return>" #'emjupy-execute-cell-at-point))

(with-eval-after-load 'emjupy-dashboard
  (general-define-key
   :states 'normal
   :keymaps 'emjupy-list-mode-map
   "RET" #'emjupy-list-open
   "^" #'emjupy-list-up
   "r" #'emjupy-list-refresh
   "gr" #'emjupy-list-refresh
   "x" #'emjupy-list-kill-kernel
   "X" #'emjupy-list-kill-all-kernels
   "d" #'emjupy-list-dired
   "n" #'emjupy-create-new-notebook
   "q" #'quit-window))

;; Global zoom bindings (ui-config).
(general-define-key
 "C-=" #'ar/global-zoom-in
 "C--" #'ar/global-zoom-out
 "C-0" #'ar/global-zoom-reset
 "C-<wheel-up>" #'ar/global-zoom-in
 "C-<wheel-down>" #'ar/global-zoom-out)

(use-package transient
  :demand t
  :custom
  (transient-align-variable-pitch t))

(use-package which-key
  :custom
  (which-key-idle-delay 1.0)
  (which-key-idle-secondary-delay 0.05)
  (which-key-popup-type 'minibuffer)
  (which-key-separator " → ")
  (which-key-sort-order 'which-key-key-order-alpha)
  (which-key-sort-uppercase-first nil)
  (which-key-add-column-padding 1)
  (which-key-max-description-length 30)
  (which-key-allow-multiple-replacements t)
  (which-key-show-operator-state-maps t)
  :config
  (which-key-mode 1))

(setopt windmove-wrap-around t)

(ar/global-leader
  "w"           '(:ignore t :wk "window")
  "w w"         '(other-window :wk "Other window")
  "w d"         '(delete-window :wk "Delete window")
  "w m"         '(delete-other-windows :wk "Maximize")
  "w x"         '(window-swap-states :wk "Swap window")
  "w s"         '(split-window-below :wk "Split below")
  "w v"         '(split-window-right :wk "Split right")
  "w <left>"    '(evil-window-left :wk "Window left")
  "w <down>"    '(evil-window-down :wk "Window down")
  "w <up>"      '(evil-window-up :wk "Window up")
  "w <right>"   '(evil-window-right :wk "Window right")
  "w S-<left>"  '(evil-window-move-far-left :wk "Move far left")
  "w S-<down>"  '(evil-window-move-very-bottom :wk "Move bottom")
  "w S-<up>"    '(evil-window-move-very-top :wk "Move top")
  "w S-<right>" '(evil-window-move-far-right :wk "Move far right")
  "w ="         '(balance-windows :wk "Balance windows")
  "w u"         '(tab-bar-history-back :wk "Window history undo")
  "w r"         '(tab-bar-history-forward :wk "Window history redo")
  "w t"         '(ar/window-toggle-split-direction :wk "Toggle split"))

(provide 'keybinds-config)
;;; keybinds-config.el ends here
