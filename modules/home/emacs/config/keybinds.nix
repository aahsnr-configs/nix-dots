{config, ...}: let
  c = config.lib.stylix.colors.withHashtag;
in ''
  ;;; keybinds-config.el --- Leader trees, transient menus, windows, misc bindings -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Unified escape/minibuffer plumbing, global/local leader trees, Gemini AI
  ;; leader bindings (`SPC o a'), transient, which-key, ace-window, and winner.

  ;;; Code:

  (require 'ar-macros)

  (defvar ar/config-dir)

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
      (define-key (symbol-value map-sym) (kbd "C-s") #'consult-history)))

  (general-define-key
   :states '(normal visual motion)
   "<escape>" #'ar/escape-key)

  (defun ar/open-config-dir ()
    "Open the NixOS Emacs configuration directory."
    (interactive)
    (find-file ar/config-dir))

  (defun ar/open-init-file ()
    "Open user init.el."
    (interactive)
    (find-file user-init-file))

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
    "q s"   '(persp-save-to-file-by-names :wk "Save session")
    "q l"   '(persp-load-from-file-by-names :wk "Load session")
    "q L"   '(ar/dashboard-load-session :wk "Reload last session")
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

  ;; Jupyter REPLs, kernel servers, and EIN notebooks.
  (ar/global-leader
    "o j"   '(:ignore t :wk "Jupyter")
    "o j r" '(jupyter-run-repl :wk "Run kernel REPL")
    "o j c" '(jupyter-connect-repl :wk "Connect to kernel")
    "o j s" '(jupyter-server-list-kernels :wk "Manage server kernels")
    "o j a" '(jupyter-repl-associate-buffer :wk "Associate buffer with REPL")
    "o j n" '(ein:run :wk "Start local notebook server")
    "o j l" '(ein:login :wk "Connect to notebook server")
    "o j R" '(ein:run-remote :wk "Connect to remote notebook server")
    "o j b" '(ein:notebooklist-open :wk "Open notebook list")
    "o j x" '(ein:stop :wk "Stop notebook server"))

  ;; Python evaluation and REPL controls under SPC m.
  (with-eval-after-load 'python
    (general-define-key
     :states '(normal insert visual emacs)
     :keymaps 'python-base-mode-map
     :prefix "SPC m"
     :global-prefix "C-SPC m"
     "f" '(ar/python-ruff-fix-all :wk "Ruff fix all")
     "i" '(lsp-organize-imports :wk "Organize imports")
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
     "x" '(jupyter-repl-interrupt-kernel :wk "Interrupt kernel")))

  ;; Jupyter Org Babel controls.
  (with-eval-after-load 'org
    (general-define-key
     :states '(normal insert visual emacs)
     :keymaps 'org-mode-map
     :prefix "SPC m"
     :global-prefix "C-SPC m"
     "j" '(:ignore t :wk "Jupyter")
     "j s" '(org-babel-jupyter-scratch-buffer :wk "Jupyter scratch buffer")
     "j q" '(jupyter-org-toggle-request-queuing :wk "Toggle request queue")))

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

  (use-package ace-window
    :commands (ace-window
               ace-swap-window
               ace-delete-window
               ace-delete-other-windows)
    :custom
    (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
    (aw-scope 'frame)
    (aw-background nil)
    (aw-dispatch-always t)
    (aw-ignored-buffers '("*Calc Trail*" " *LV*"
                          treemacs-mode
                          dirvish-mode
                          dirvish-directory-view-mode
                          "*which-key*"))
    :custom-face
    (aw-leading-char-face ((t (:foreground "${c.base00}" :background "${c.base0D}" :weight bold :height 2.5))))
    :config
    (ace-window-display-mode 1))

  (use-package winner
    :custom
    (winner-boring-buffers '("*Completions*"
                             "*Compile-Log*"
                             "*Apropos*"
                             "*Help*"
                             "*Buffer List*"
                             "*Ibuffer*"
                             "*Messages*"
                             "*Warnings*"))
    :config
    (winner-mode 1))

  (setopt windmove-wrap-around t)

  (ar/global-leader
    "w"           '(:ignore t :wk "window")
    "w w"         '(ace-window :wk "Ace window")
    "w d"         '(ace-delete-window :wk "Ace delete window")
    "w m"         '(ace-delete-other-windows :wk "Maximize")
    "w x"         '(ace-swap-window :wk "Ace swap window")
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
    "w u"         '(winner-undo :wk "Winner undo")
    "w r"         '(winner-redo :wk "Winner redo")
    "w t"         '(ar/window-toggle-split-direction :wk "Toggle split"))

  (provide 'keybinds-config)
  ;;; keybinds-config.el ends here
''
