{config, ...}: let
  c = config.lib.stylix.colors.withHashtag;
in ''
  ;;; core-config.el --- Core behavior, performance tuning and shared helpers -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Core editor defaults, gcmh GC management, Wayland PGTK tuning, and shared
  ;; helpers/macros (`ar/icons-displayable-p', `with-eval-after-load-all',
  ;; `too-long-file-p', `ar/define-large-file-guard', ...) used by later modules.

  ;;; Code:

  (declare-function windmove-find-other-window "windmove")
  (declare-function pgtk-use-im-context "pgtk")
  (declare-function org-in-src-block-p "org")

  (defvar global-hl-line-overlay)
  (defvar evil-visual-state-entry-hook)
  (defvar evil-visual-state-exit-hook)
  (defvar ar-modules)
  (defvar ar/config-dir)
  (defvar ar/var-dir)
  (defvar ar/etc-dir)

  ;; Customization group for the `ar/' namespace.
  (defgroup ar nil
    "Customization group for this configuration's `ar/' options."
    :group 'convenience)

  (defun ar/icons-displayable-p ()
    "Return non-nil if the `nerd-icons' icon font is displayable."
    (or (featurep 'nerd-icons)
        (require 'nerd-icons nil t)))

  ;; Size thresholds that suspend expensive minor modes in huge buffers.
  (defun too-long-file-p ()
    "Return non-nil if the current buffer exceeds size thresholds."
    (or (> (buffer-size) 500000)
        (and (fboundp 'buffer-line-statistics)
             (> (car (buffer-line-statistics)) 10000))))

  (defmacro ar/define-large-file-guard (mode)
    "Advise minor-mode command MODE to refuse activation in huge buffers.
  A negative or zero prefix argument bypasses the guard so the mode can
  still be toggled deliberately."
    `(define-advice ,mode (:before-while (&optional arg) guard-large-files)
       (or (and arg (< (prefix-numeric-value arg) 1))
           (not (too-long-file-p)))))

  (defmacro with-eval-after-load-all (features &rest body)
    "Run BODY once every feature in FEATURES has loaded.
  FEATURES is a single feature or an unquoted list of features.  BODY
  runs exactly once, the moment the LAST of FEATURES to load actually
  finishes loading.  BODY is automatically wrapped in `with-no-warnings'.

  \(fn FEATURES BODY...)"
    (declare (indent 1) (debug (form body)))
    (when (eq (car-safe features) 'quote)
      (setq features (cadr features)))
    (unless (listp features)
      (setq features (list features)))
    (setq features (delete-dups (copy-sequence features)))
    (unless features
      (error "FEATURES must not be empty for `with-eval-after-load-all'"))
    (dolist (f features)
      (unless (or (symbolp f) (stringp f))
        (error "Invalid feature %S for `with-eval-after-load-all' (must be a symbol or string)" f)))
    (let ((form `(with-no-warnings ,(macroexp-progn body))))
      (dolist (f (reverse features))
        (setq form `(with-eval-after-load ,(if (stringp f) f `',f) ,form)))
      form))

  ;; Unified escape: clear search highlights, then abort the minibuffer or quit.
  (defun ar/escape-key ()
    "Clear search highlights, abort recursive edits, or quit pending commands."
    (interactive)
    (when (fboundp 'evil-ex-nohighlight)
      (evil-ex-nohighlight))
    (if (minibufferp)
        (abort-recursive-edit)
      (keyboard-quit)))

  ;; Swap a horizontal split to vertical or vice versa.
  (defun ar/window-toggle-split-direction ()
    "Switch window split from horizontal to vertical, or vice versa."
    (interactive)
    (require 'windmove)
    (let ((done))
      (dolist (dirs '((right . down) (down . right)))
        (unless done
          (let* ((win (selected-window))
                 (nextdir (car dirs))
                 (neighbor-dir (cdr dirs))
                 (next-win (windmove-find-other-window nextdir win))
                 (neighbor1 (windmove-find-other-window neighbor-dir win))
                 (neighbor2 (if next-win (with-selected-window next-win
                                            (windmove-find-other-window neighbor-dir next-win)))))
            (setq done (and next-win
                            (window-live-p next-win)
                            (not (window-minibuffer-p next-win))
                            (eq neighbor1 neighbor2)
                            (not (window-minibuffer-p neighbor2))))
            (when done
              (let* ((other-buf (window-buffer next-win)))
                (delete-window next-win)
                (if (eq nextdir 'right)
                    (split-window-below)
                  (split-window-right))
                (set-window-buffer (next-window) other-buf))))))))

  ;; Reload entry point for Nix-compiled modules and custom-file.
  (defun reload-init-file ()
    "Re-load `custom-file' and every feature in `ar-modules' from `load-path'.
  After rebuilding NixOS/Home Manager generations, restart the Emacs daemon to
  pick up updated store derivations."
    (interactive)
    (let ((start-time (current-time)))
      (load custom-file 'noerror 'nomessage)
      (dolist (mod ar-modules)
        (if-let* ((lib (locate-library (symbol-name mod))))
            (load lib nil 'nomessage)
          (user-error "Reload: %s not found on `load-path'" mod)))
      (message "Reload finished in %.2fs -- restart Emacs after Nix rebuilds."
               (float-time (time-subtract (current-time) start-time)))))

  ;; Steady-state GC via gcmh (64 MiB high threshold, auto idle delay x10).
  (defvar gcmh-high-cons-threshold)
  (setq gcmh-high-cons-threshold (* 64 1024 1024))

  (use-package gcmh
    :defer t
    :custom
    (gcmh-idle-delay 'auto)
    (gcmh-auto-idle-delay-factor 10))

  (defun ar/gcmh-activate-after-startup ()
    "Hand steady-state GC to gcmh once startup completes."
    (unless (bound-and-true-p gcmh-mode)
      (when (require 'gcmh nil t)
        (gcmh-mode 1))))

  (unless noninteractive
    (add-hook 'emacs-startup-hook #'ar/gcmh-activate-after-startup 102))

  ;; Long-line optimizations (Emacs 29+).
  (setq-default long-line-threshold 1000
                large-hscroll-threshold 1000
                syntax-wholeline-max 1000)

  ;; Predictable LTR redisplay.
  (setq-default bidi-paragraph-direction 'left-to-right
                bidi-inhibit-bpa t)

  ;; Expanded undo limits for large refactoring operations.
  (setopt undo-limit 800000
          undo-strong-limit 1200000
          undo-outer-limit 120000000)

  ;; Scrolling and redisplay tuning.
  (setopt highlight-nonselected-windows nil
          window-resize-pixelwise nil
          jit-lock-defer-time 0.05
          auto-mode-case-fold nil)
  (setq auto-window-vscroll nil)

  ;; Disable GTK input-method context per frame under Wayland PGTK.
  (defun ar/pgtk-disable-im-context (frame)
    "Turn off the GTK input-method context on FRAME."
    (with-selected-frame frame
      (pgtk-use-im-context nil)))
  (when (fboundp 'pgtk-use-im-context)
    (add-hook 'after-make-frame-functions #'ar/pgtk-disable-im-context)
    (when (eq window-system 'pgtk)
      (pgtk-use-im-context nil)))

  ;; Internal tooltips, quiet active-region selection, minibuffer dialogs, GPG loopback.
  (setopt x-gtk-use-system-tooltips nil
          select-active-regions nil
          use-dialog-box nil
          use-file-dialog nil
          epg-pinentry-mode 'loopback)

  (unless (member '(comp) warning-suppress-types)
    (push '(comp) warning-suppress-types))

  (when (daemonp)
    (require 'server))

  ;; UTF-8 on every I/O boundary.
  (set-language-environment "UTF-8")
  (set-default-coding-systems 'utf-8)
  (set-terminal-coding-system 'utf-8)
  (set-keyboard-coding-system 'utf-8)
  (setq locale-coding-system 'utf-8)
  (unless (eq system-type 'windows-nt)
    (set-selection-coding-system 'utf-8))
  (prefer-coding-system 'utf-8)

  ;; Identity.
  (setq user-full-name "Ahsanur Rahman"
        user-mail-address "ahsanur041@proton.me")

  ;; Frame and icon titles.
  (setq frame-title-format '("Emacs - %b")
        icon-title-format frame-title-format)

  ;; VCS scope and process/filesystem defaults.
  (setopt vc-handled-backends '(Git)
          vc-follow-symlinks t
          confirm-kill-processes nil
          compilation-ask-about-save nil
          ad-redefinition-action 'accept
          echo-keystrokes 0.1
          create-lockfiles nil
          make-backup-files nil
          auto-save-default nil
          delete-by-moving-to-trash t
          window-sides-vertical t
          save-interprogram-paste-before-kill t)
  (setq compilation-always-kill t
        compilation-scroll-output t)
  (setq-default require-final-newline t)

  (put 'erase-buffer 'disabled nil)
  (delete-selection-mode 1)

  (use-package tabulated-list
    :defer t
    :config
    (keymap-set tabulated-list-mode-map "q" #'quit-window))

  (dolist (pair '(("\\.in\\'" . text-mode)
                  ("\\.out\\'" . text-mode)
                  ("\\.args\\'" . text-mode)
                  ("\\.bb\\'" . shell-script-mode)
                  ("\\.bbclass\\'" . shell-script-mode)
                  ("\\.Rmd\\'" . markdown-mode)))
    (add-to-list 'auto-mode-alist pair))

  (defun ar/show-trailing-whitespace ()
    "Show trailing whitespace in code and config buffers."
    (setq-local show-trailing-whitespace t))

  (use-package simple
    :hook (text-mode . visual-line-mode)
    :init
    (column-number-mode 1)
    (setopt kill-whole-line t
            line-move-visual nil
            track-eol t
            set-mark-command-repeat-pop t
            use-short-answers t
            visible-bell nil
            ring-bell-function #'ignore
            uniquify-buffer-name-style 'forward)
    (add-hook 'prog-mode-hook #'ar/show-trailing-whitespace)
    (add-hook 'conf-mode-hook #'ar/show-trailing-whitespace)
    (setq-default major-mode 'text-mode
                  fill-column 80
                  tab-width 4
                  indent-tabs-mode nil)
    (setq command-error-function
          (lambda (data context caller)
            (unless (memq (car data) '(beginning-of-buffer end-of-buffer))
              (command-error-default-function data context caller))))
    :config
    (setopt adaptive-fill-regexp
            "[ \t]*\\(>[ \t]*\\|[-–—]\\|[•‣*]\\|[0-9]+[.)]\\)[ \t]*"
            adaptive-fill-first-line-regexp "^* *$"
            sentence-end
            "\\([。！？]\\|……\\|[.?!][]\"')}]*\\($\\|[ \t]\\)\\)[ \t\n]*"
            sentence-end-double-space nil
            word-wrap-by-category t)
    (setq-default fringe-indicator-alist
                  (delq (assq 'continuation fringe-indicator-alist)
                        fringe-indicator-alist)))

  (defvar ar/recentf-flush-timer nil
    "Periodic `recentf-save-list' timer (daemon hygiene).")

  (use-package saveplace
    :custom
    (save-place-forget-unreadable-files t)
    :config
    (save-place-mode 1))

  (use-package recentf
    :init
    (setopt recentf-max-saved-items 300
            recentf-exclude
            '("/\\.?cache/" "/\\.cask/" "/url/" "COMMIT_EDITMSG\\'" "/bookmarks\\'"
              "\\.\\(?:gz\\|gif\\|svg\\|png\\|jpe?g\\|bmp\\|xpm\\)$"
              "\\.?ido\\.last$" "\\.revive$" "/G?TAGS$" "/.elfeed/"
              "^/tmp/" "^/var/folders/.+$" "^/nix/store/" "/persp-confs/"))
    :config
    (recentf-mode 1)
    (add-to-list 'recentf-exclude
                 (recentf-expand-file-name recentf-save-file))
    (add-to-list 'recentf-exclude
                 (recentf-expand-file-name ar/var-dir))
    (add-to-list 'recentf-exclude
                 (recentf-expand-file-name ar/etc-dir))
    (add-to-list 'recentf-exclude #'file-remote-p)
    (setq recentf-filename-handlers '(abbreviate-file-name))
    (unless (or noninteractive (timerp ar/recentf-flush-timer))
      (setq ar/recentf-flush-timer
            (run-at-time 300 300 #'recentf-save-list))))

  (use-package savehist
    :init
    (setopt enable-recursive-minibuffers t
            history-length 1000
            savehist-additional-variables '(global-mark-ring
                                            search-ring
                                            regexp-search-ring
                                            extended-command-history)
            savehist-autosave-interval 300)
    :config
    (savehist-mode 1))

  (use-package autorevert
    :custom
    (auto-revert-verbose nil)
    (auto-revert-avoid-polling t)
    :config
    (global-auto-revert-mode 1))

  (use-package subword
    :config
    (global-subword-mode 1))

  ;; Viewport stability and pixel-precision scrolling for PGTK/Wayland.
  (setopt hscroll-step 1
          hscroll-margin 2
          scroll-step 1
          scroll-margin 0
          scroll-conservatively 100000
          scroll-preserve-screen-position t
          mouse-wheel-scroll-amount-horizontal 1
          mouse-wheel-progressive-speed nil)

  (use-package pixel-scroll
    :custom
    (pixel-scroll-precision-use-momentum nil)
    (pixel-scroll-precision-interpolate-page t)
    :config
    (pixel-scroll-precision-mode 1))

  ;; O(1) multi-character emphasis pairs in prose.
  (defun ar/elec-pair-multi-char-prose ()
    "Insert a matching emphasis pair after doubled punctuation in prose."
    (when (and (derived-mode-p 'text-mode 'org-mode 'markdown-mode)
               (not (and (derived-mode-p 'org-mode) (org-in-src-block-p)))
               (not (and (derived-mode-p 'markdown-mode)
                         (or (and (fboundp 'markdown-code-block-at-point-p)
                                  (markdown-code-block-at-point-p))
                             (and (fboundp 'markdown-inline-code-at-point-p)
                                  (markdown-inline-code-at-point-p))))))
      (let* ((c1 (char-before))
             (c2 (char-before (1- (point))))
             (before-pair (char-before (- (point) 2)))
             (after-pair (char-after)))
        (when (and c1 c2 (eq c1 c2)
                   (memq c1 '(?* ?= ?_ ?~))
                   (not (eq before-pair c1))
                   (not (eq after-pair c1))
                   (or (null before-pair)
                       (not (memq (char-syntax before-pair) '(?w ?_)))))
          (insert (string c1 c1))
          (backward-char 2)))))

  (use-package elec-pair
    :config
    (setq electric-pair-inhibit-predicate #'electric-pair-conservative-inhibit
          electric-pair-skip-whitespace t
          electric-pair-delete-adjacent-pairs t)
    (electric-pair-mode 1)
    (add-hook 'post-self-insert-hook #'ar/elec-pair-multi-char-prose))

  ;; Electric words re-indentation in prog modes.
  (defcustom ar/electric-indent-words
    '("else" "elif" "elseif" "catch" "finally" "except")
    "Words that trigger immediate re-indentation when typed at EOL."
    :type '(repeat string)
    :group 'ar)

  (defun ar/electric-indent-words-fn (_char)
    "Force re-indentation when an electric word is completed at EOL."
    (when (and (derived-mode-p 'prog-mode)
               (eolp)
               ar/electric-indent-words)
      (save-excursion
        (backward-word)
        (looking-at-p (concat "\\<" (regexp-opt ar/electric-indent-words)
                              "\\>")))))

  (add-hook 'electric-indent-functions #'ar/electric-indent-words-fn)

  (use-package electric
    :init
    (setq-default electric-indent-chars (append '(?\n ?\^?)
                                                electric-indent-chars)))

  (use-package paren
    :custom
    (show-paren-delay 0.05)
    (show-paren-highlight-openparen t)
    (show-paren-when-point-inside-paren t)
    (show-paren-when-point-in-periphery t)
    (show-paren-style 'parenthesis)
    (show-paren-context-when-offscreen 'overlay)
    :config
    (show-paren-mode 1)
    (setopt show-paren-not-in-comments-or-strings 'all))

  (setopt blink-matching-paren t
          blink-matching-paren-distance nil
          blink-matching-delay 0.1
          blink-matching-paren-highlight-offscreen t)

  (use-package whitespace
    :defer t
    :hook ((prog-mode conf-mode) . whitespace-mode)
    :custom
    (whitespace-style '(space-before-tab space-after-tab indentation)))

  (ar/define-large-file-guard whitespace-mode)

  (use-package display-line-numbers
    :defer t
    :hook ((prog-mode conf-mode yaml-mode LaTeX-mode tex-mode)
           . display-line-numbers-mode)
    :custom
    (display-line-numbers-width-start t)
    (display-line-numbers-grow-only t)
    (display-line-numbers-type 'absolute)
    :custom-face
    (line-number ((t (:inherit shadow :foreground "${c.base03}"))))
    (line-number-current-line
     ((t (:inherit default :foreground "${c.base0D}" :weight bold)))))

  (ar/define-large-file-guard display-line-numbers-mode)

  (use-package frame
    :custom
    (window-divider-default-places 'right-only)
    (window-divider-default-right-width 1)
    (window-divider-default-bottom-width 1)
    :custom-face
    (window-divider ((t (:foreground "${c.base02}"))))
    :config
    (window-divider-mode 1))

  (use-package hl-line
    :custom
    (hl-line-sticky-flag nil)
    (hl-line-overlay-priority -1)
    :config
    (define-advice global-hl-line-highlight (:around (fn) guard-excluded-modes)
      (if (derived-mode-p 'dired-mode
                          'magit-mode
                          'compilation-mode
                          'special-mode
                          'eshell-mode
                          'shell-mode
                          'term-mode
                          'ghostel-mode
                          'ghostel-compile-view-mode
                          'treemacs-mode)
          (when global-hl-line-overlay
            (delete-overlay global-hl-line-overlay))
        (funcall fn)))
    (add-hook 'evil-visual-state-entry-hook #'global-hl-line-unhighlight)
    (add-hook 'evil-visual-state-exit-hook #'global-hl-line-highlight)
    (global-hl-line-mode 1))

  (use-package buffer-terminator
    :defer 60
    :custom
    (buffer-terminator-verbose nil)
    (buffer-terminator-inactivity-timeout (* 30 60))
    (buffer-terminator-interval (* 10 60))
    :config
    (buffer-terminator-mode 1))

  (provide 'core-config)
  ;;; core-config.el ends here
''
