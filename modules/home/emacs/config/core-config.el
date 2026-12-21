;;; core-config.el --- Core behavior, performance tuning and shared helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Core editor defaults, Wayland PGTK tuning, and shared
;; helpers/macros (`ar/icons-displayable-p', `with-eval-after-load-all',
;; `too-long-file-p', `ar/define-large-file-guard', ...) used by later modules.
;; Memory collection is handled natively by Emacs IGC (MPS incremental GC).

;;; Code:

(require 'nix-env)
(require 'macros-config)

(declare-function windmove-find-other-window "windmove")
(declare-function pgtk-use-im-context "pgtk")
(declare-function org-in-src-block-p "org")
(declare-function markdown-ts-at-code-block-p "markdown-ts-mode")
(declare-function treesit-node-at "treesit")
(declare-function recentf-expand-file-name "recentf")
(declare-function recentf-save-list "recentf")
(declare-function electric-pair-conservative-inhibit "elec-pair")
(declare-function global-hl-line-highlight "hl-line")
(declare-function global-hl-line-unhighlight "hl-line")
(declare-function igc-start-idle-timer "igc")

(defvar compilation-always-kill)
(defvar compilation-scroll-output)
(defvar global-hl-line-mode)
(defvar global-hl-line-overlay)
(defvar evil-visual-state-entry-hook)
(defvar evil-visual-state-exit-hook)
(defvar ar-modules)
(defvar ar/config-dir)
(defvar ar/var-dir)
(defvar ar/etc-dir)
(defvar clean-buffer-list-kill-never-buffer-names)
(defvar midnight-period)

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
            (let* ((other-buf (window-buffer next-win))
                   (new-win (progn
                              (delete-window next-win)
                              (if (eq nextdir 'right)
                                  (split-window-below)
                                (split-window-right)))))
              (set-window-buffer new-win other-buf))))))))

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

;; Memory management: Emacs IGC (MPS incremental/generational GC) manages
;; collection automatically; `gcmh' is intentionally not installed because
;; `gc-cons-threshold'/`gc-cons-percentage' are no-ops under MPS and forced
;; full `garbage-collect' cycles fight incremental pacing.
;; Enable built-in opportunistic idle stepping (`mps_arena_step' in 10ms
;; slices via `igc.el', yielding immediately on input/process output).
;; Inspect live MPS stats with `M-x igc-stats' or `M-x igc-describe-arena'.
(when (and (featurep 'mps) (not noninteractive))
  (igc-start-idle-timer))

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
        window-resize-pixelwise t
        jit-lock-defer-time 0.05
        auto-mode-case-fold nil)
(setq auto-window-vscroll nil)

;; Disable GTK input-method context per frame under Wayland PGTK.
(defun ar/pgtk-disable-im-context (frame)
  "Turn off the GTK input-method context on PGTK FRAME."
  (when (eq (framep frame) 'pgtk)
    (with-selected-frame frame
      (pgtk-use-im-context nil))))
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
                ("\\.Rmd\\'" . markdown-ts-mode)))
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

(defun ar/recentf-save-silently ()
  "Persist `recentf-list' without echoing or logging into `*Messages*'."
  (let ((inhibit-message t)
        (message-log-max nil))
    (recentf-save-list)))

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
            "^/tmp/" "^/var/folders/.+$" "^/nix/store/"))
  :config
  (setq recentf-filename-handlers '(abbreviate-file-name))
  (add-to-list 'recentf-exclude
               (concat "\\`" (regexp-quote (recentf-expand-file-name recentf-save-file)) "\\'"))
  (add-to-list 'recentf-exclude
               (concat "\\`" (regexp-quote (recentf-expand-file-name ar/var-dir))))
  (add-to-list 'recentf-exclude
               (concat "\\`" (regexp-quote (recentf-expand-file-name ar/etc-dir))))
  (add-to-list 'recentf-exclude #'file-remote-p)
  (recentf-mode 1)
  (unless (or noninteractive (timerp ar/recentf-flush-timer))
    (setq ar/recentf-flush-timer
          (run-with-idle-timer 300 t #'ar/recentf-save-silently))))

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
  (when (and (derived-mode-p 'text-mode 'org-mode 'markdown-ts-mode)
             (not (and (derived-mode-p 'org-mode) (org-in-src-block-p)))
             (not (and (derived-mode-p 'markdown-ts-mode)
                       (or (and (fboundp 'markdown-ts-at-code-block-p)
                                (markdown-ts-at-code-block-p))
                           (and (fboundp 'treesit-parser-list)
                                (treesit-parser-list)
                                (when-let* ((node (treesit-node-at (point))))
                                  (equal (treesit-node-type node) "code_span")))))))
    (let* ((c1 (char-before))
           (c2 (char-before (1- (point))))
           (before-pair (char-before (- (point) 2)))
           (after-pair (char-after)))
      (when (and c1 c2 (eq c1 c2)
                 (memq c1 '(?* ?= ?_ ?~))
                 (not (and (derived-mode-p 'org-mode)
                           (eq c1 ?*)
                           (or (null before-pair) (eq before-pair ?\n))))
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
(defvar ar/electric-indent-words-regexp nil
  "Cached regexp compiled from `ar/electric-indent-words'.")

(defcustom ar/electric-indent-words
  '("else" "elif" "elseif" "catch" "finally" "except")
  "Words that trigger immediate re-indentation when typed at EOL."
  :type '(repeat string)
  :set (lambda (sym val)
         (set-default sym val)
         (setq ar/electric-indent-words-regexp
               (when val
                 (concat "\\<" (regexp-opt val) "\\>[[:space:]]*$"))))
  :group 'ar)

(defun ar/electric-indent-words-fn (_char)
  "Force re-indentation when an electric word is completed at EOL."
  (when (and (derived-mode-p 'prog-mode)
             (eolp)
             ar/electric-indent-words-regexp
             (not (nth 8 (syntax-ppss))))
    (save-excursion
      (skip-syntax-backward "w_")
      (looking-at-p ar/electric-indent-words-regexp))))

(add-hook 'electric-indent-functions #'ar/electric-indent-words-fn)

(use-package electric
  :init
  (dolist (ch '(?\n ?\^?))
    (unless (memq ch (default-value 'electric-indent-chars))
      (setq-default electric-indent-chars
                    (cons ch (default-value 'electric-indent-chars))))))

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
  (whitespace-style '(face space-before-tab space-after-tab indentation)))

(ar/define-large-file-guard whitespace-mode)

(use-package display-line-numbers
  :defer t
  :hook ((prog-mode conf-mode yaml-ts-mode LaTeX-mode tex-mode)
         . display-line-numbers-mode)
  :custom
  (display-line-numbers-width-start t)
  (display-line-numbers-grow-only t)
  (display-line-numbers-type 'absolute)
  :config
  (set-face-attribute 'line-number nil
                      :inherit 'shadow
                      :foreground ar/color-base03)
  (set-face-attribute 'line-number-current-line nil
                      :inherit 'default
                      :foreground ar/color-base0D
                      :weight 'bold))

(ar/define-large-file-guard display-line-numbers-mode)

(use-package frame
  :custom
  (window-divider-default-places 'right-only)
  (window-divider-default-right-width 1)
  (window-divider-default-bottom-width 1)
  :config
  (set-face-attribute 'window-divider nil :foreground ar/color-base02)
  (window-divider-mode 1))

(defun ar/hl-line-visual-exit-h ()
  "Restore `global-hl-line-mode' highlight after leaving visual state."
  (when global-hl-line-mode
    (global-hl-line-highlight)))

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

(use-package hl-line
  :custom
  (hl-line-sticky-flag nil)
  (hl-line-overlay-priority -1)
  :config
  (add-hook 'evil-visual-state-entry-hook #'global-hl-line-unhighlight)
  (add-hook 'evil-visual-state-exit-hook #'ar/hl-line-visual-exit-h)
  (global-hl-line-mode 1))

(define-advice clean-buffer-list (:around (fn &rest args) silence-log)
  "Suppress hourly `clean-buffer-list' spam in `*Messages*' and daemon logs."
  (let ((inhibit-message t)
        (message-log-max nil))
    (apply fn args)))

(use-package midnight
  :custom
  (clean-buffer-list-delay-general 1)
  (clean-buffer-list-delay-special (* 30 60))
  (midnight-delay "1 hour")
  :config
  (setq midnight-period (* 60 60))
  (add-to-list 'clean-buffer-list-kill-never-buffer-names "*ahsan*")
  (add-to-list 'clean-buffer-list-kill-never-regexps "\\` ")
  (unless noninteractive
    (midnight-mode 1)))

(provide 'core-config)
;;; core-config.el ends here
