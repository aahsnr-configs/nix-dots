;;; ui-config.el --- Visual shell: theme, modeline, popup manager, dashboard -*- lexical-binding: t; -*-

;;; Commentary:

;; Theme, modeline, fonts, nerd-icons, unified folding dispatcher, Doom popup
;; window manager port, `*ahsan*' dashboard, and VC gutter.

;;; Code:

(require 'nix-env)
(require 'macros-config)

(declare-function too-long-file-p "core-config")
(declare-function set-fontset-font "fontset")
(declare-function ar/var-file "early-init")
(declare-function widget-create "wid-edit")
(declare-function nerd-icons-octicon "nerd-icons")
(declare-function nerd-icons-sucicon "nerd-icons")
(declare-function dashboard-open "dashboard")
(declare-function dashboard-setup-startup-hook "dashboard")
(declare-function dashboard-insert-startupify-lists "dashboard")
(declare-function bufferlo-bm-load "bufferlo")
(declare-function outline-cycle "outline")
(declare-function outline-show-subtree "outline")
(declare-function outline-hide-subtree "outline")
(declare-function outline-show-all "outline")
(declare-function outline-hide-body "outline")

(defvar base16-theme-256-color-source)
(defvar ar/config-dir)
(defvar ar-modules)
(defvar dashboard-mode-map)
(defvar dashboard-buffer-name)
(defvar dashboard-before-initialize-hook)
(defvar dashboard-after-initialize-hook)
(defvar dashboard-display-icons-p)
(defvar dashboard-items)
(defvar dashboard-item-generators)
(defvar doom-dashboard-set-widget-binding)
(defvar server-after-make-frame-hook)
(defvar bookmark-default-file)

(ar/define-large-file-guard colorful-mode)
(ar/define-large-file-guard rainbow-delimiters-mode)
(ar/define-large-file-guard hs-minor-mode)
(ar/define-large-file-guard hs-indentation-mode)
(ar/define-large-file-guard vimish-fold-mode)

;; Theme (load Stylix Base24 palette early, falling back to built-in `modus-vivendi').
(defvar base16-theme-256-color-source)
(setq base16-theme-256-color-source 'colors)
(if (require 'base16-stylix-theme nil t)
    (load-theme 'base16-stylix t)
  (load-theme 'modus-vivendi t))

(use-package solaire-mode
  :demand t
  :hook ((ghostel-mode ghostel-compile-view-mode after-revert
          ediff-prepare-buffer org-capture-mode)
         . turn-on-solaire-mode)
  :config
  (set-face-attribute 'solaire-default-face nil
                      :inherit 'default
                      :background ar/color-base01)
  (set-face-attribute 'solaire-hl-line-face nil
                      :inherit 'hl-line
                      :background ar/color-base02)
  (add-to-list 'solaire-mode-remap-alist '(ghostel-default . solaire-default-face))
  (solaire-global-mode +1))

(use-package nerd-icons
  :demand t
  :custom
  (nerd-icons-font-family "Symbols Nerd Font Mono")
  (nerd-icons-color-icons t))

;; Global typography (base faces set once so `global-text-scale-adjust' survives
;; new daemon frames; fontset fallbacks applied per top-level GUI frame).
(defvar ar/fonts-initialized-p nil
  "Non-nil once baseline typography faces have been applied.")

(defun ar/setup-fonts (&optional frame)
  "Apply typography, baseline faces, and fontset fallbacks on GUI frames."
  (let ((target (or frame (selected-frame))))
    (when (and (display-graphic-p target)
               (not (frame-parent target)))
      (with-selected-frame target
        (unless ar/fonts-initialized-p
          (set-face-attribute 'default nil :font "JetBrainsMono Nerd Font" :height 125 :weight 'medium)
          (set-face-attribute 'fixed-pitch nil :font "JetBrainsMono Nerd Font" :height 125 :weight 'medium)
          (set-face-attribute 'variable-pitch nil :font "JetBrainsMono Nerd Font" :height 125 :weight 'medium)
          (setq ar/fonts-initialized-p t))
        (set-fontset-font t '(#x25A0 . #x25FF) "Noto Sans" target)
        (set-fontset-font t '(#x2600 . #x26FF) "Noto Sans" target)
        (set-fontset-font t '(#x2700 . #x27BF) "Noto Sans" target)))))

(when (display-graphic-p)
  (ar/setup-fonts))

(add-hook 'after-make-frame-functions #'ar/setup-fonts)

(setq font-lock-maximum-decoration t)

(use-package doom-modeline
  :demand t
  :init
  (size-indication-mode -1)
  (setq-default mode-line-percent-position nil)
  :custom
  (doom-modeline-height 25)
  (doom-modeline-bar-width 3)
  (doom-modeline-window-width-limit 90)
  (doom-modeline-project-detection 'auto)
  (doom-modeline-buffer-file-name-style 'auto)
  (doom-modeline-buffer-encoding nil)
  (doom-modeline-percent-position nil)
  (doom-modeline-modal t)
  (doom-modeline-modal-icon t)
  (doom-modeline-major-mode-icon t)
  (doom-modeline-lsp t)
  (doom-modeline-env-version t)
  (doom-modeline-vcs-icon t)
  (doom-modeline-vcs-max-length 0)
  (doom-modeline-persp-name nil)
  (doom-modeline-persp-icon nil)
  (doom-modeline-github nil)
  (doom-modeline-mu4e nil)
  (doom-modeline-minor-modes nil)
  :config
  (doom-modeline-mode 1))

(defun ar/enable-hide-modeline ()
  "Safely enable built-in `mode-line-invisible-mode' without toggling."
  (mode-line-invisible-mode 1))

(dolist (mode '(eshell-mode
                shell-mode
                term-mode
                embark-collect-mode
                ghostel-mode
                ghostel-compile-view-mode
                org-agenda-mode
                org-agenda-finalize))
  (add-hook (intern (format "%s-hook" mode)) #'ar/enable-hide-modeline))

(with-eval-after-load 'face-remap
  (setq global-text-scale-adjust-resizes-frames nil
        text-scale-mode-step 1.1))

(defun ar/global-zoom-in ()
  "Increase global text scale across all frames."
  (interactive)
  (global-text-scale-adjust 1))

(defun ar/global-zoom-out ()
  "Decrease global text scale across all frames."
  (interactive)
  (global-text-scale-adjust -1))

(defun ar/global-zoom-reset ()
  "Reset global text scale to default."
  (interactive)
  (global-text-scale-adjust 0))

(blink-cursor-mode -1)

(add-hook 'prog-mode-hook #'display-fill-column-indicator-mode)
(add-hook 'conf-mode-hook #'display-fill-column-indicator-mode)

(use-package colorful-mode
  :defer t
  :custom
  (colorful-only-strings 'only-prog)
  (css-fontify-colors nil)
  :hook ((css-mode css-ts-mode scss-mode less-css-mode
          html-mode html-ts-mode mhtml-ts-mode
          org-mode markdown-ts-mode prog-mode)
         . colorful-mode))

(use-package rainbow-delimiters
  :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package indent-bars
  :defer t
  :hook (prog-mode . indent-bars-mode)
  :custom
  (indent-bars-treesit-support t)
  (indent-bars-treesit-scope '((python function_definition class_definition))))

;; Skip `indent-bars-mode' in batch and low-color TTY frames where ANSI names
;; like "brightgreen" have no RGB value for `indent-bars--blend-colors'.
;; Assisted-by: Antigravity:gemini-4-argon (2026-12-08)
(define-advice indent-bars-mode (:before-while (&optional arg) guard-display)
  (or (and arg (< (prefix-numeric-value arg) 1))
      (and (not noninteractive)
           (or (display-graphic-p)
               (and (daemonp) (not (frame-parameter nil 'client)))
               (and (display-color-p) (>= (display-color-cells) 89))))))
(ar/define-large-file-guard indent-bars-mode)

(setq truncate-string-ellipsis " ↴ ")

;; Unified folding dispatcher.
(defun ar/vimish-fold-at-point-p ()
  "Return non-nil when point is on a `vimish-fold' overlay."
  (cl-some (lambda (ov)
             (memq (overlay-get ov 'type)
                   '(vimish-fold--folded vimish-fold--unfolded)))
           (overlays-in (line-beginning-position)
                        (min (point-max) (1+ (line-end-position))))))

(defun ar/fold-toggle ()
  "Toggle code fold at point using the best available folding engine."
  (interactive)
  (cond ((and (fboundp 'vimish-fold-toggle) (ar/vimish-fold-at-point-p))
         (vimish-fold-toggle))
        ((bound-and-true-p outline-minor-mode) (outline-cycle))
        ((bound-and-true-p hs-minor-mode)
         (if (fboundp 'hs-cycle) (hs-cycle) (hs-toggle-hiding)))
        ((fboundp 'vimish-fold-toggle)
         (condition-case nil (vimish-fold-toggle)
           (error (user-error "No foldable region at point"))))
        (t (user-error "No foldable region at point"))))

(defun ar/fold-open ()
  "Open code fold at point."
  (interactive)
  (cond ((and (fboundp 'vimish-fold-unfold) (ar/vimish-fold-at-point-p))
         (vimish-fold-unfold))
        ((bound-and-true-p outline-minor-mode) (outline-show-subtree))
        ((bound-and-true-p hs-minor-mode) (hs-show-block))
        ((fboundp 'vimish-fold-unfold) (vimish-fold-unfold))
        (t (user-error "No foldable region at point"))))

(defun ar/fold-close ()
  "Close code fold at point."
  (interactive)
  (cond ((and (fboundp 'vimish-fold-refold) (ar/vimish-fold-at-point-p))
         (vimish-fold-refold))
        ((bound-and-true-p outline-minor-mode) (outline-hide-subtree))
        ((bound-and-true-p hs-minor-mode) (hs-hide-block))
        ((fboundp 'vimish-fold-refold) (vimish-fold-refold))
        (t (user-error "No foldable region at point"))))

(defun ar/fold-open-all ()
  "Open all code folds in the current buffer."
  (interactive)
  (cond ((bound-and-true-p outline-minor-mode) (outline-show-all))
        ((bound-and-true-p hs-minor-mode) (hs-show-all))
        ((fboundp 'vimish-fold-unfold-all) (vimish-fold-unfold-all)))
  (message "All folds opened"))

(defun ar/fold-close-all ()
  "Close all code folds in the current buffer."
  (interactive)
  (cond ((bound-and-true-p outline-minor-mode) (outline-hide-body))
        ((bound-and-true-p hs-minor-mode) (hs-hide-all))
        ((fboundp 'vimish-fold-refold-all) (vimish-fold-refold-all)))
  (message "All folds closed"))

(use-package hideshow
  :defer t
  :hook (((prog-mode yaml-ts-mode) . hs-minor-mode)
         ((python-base-mode yaml-ts-mode) . hs-indentation-mode))
  :commands (hs-minor-mode
             hs-indentation-mode
             hs-toggle-hiding
             hs-hide-block
             hs-show-block
             hs-hide-all
             hs-show-all
             hs-hide-level
             hs-cycle
             hs-toggle-all)
  :custom
  (hs-hide-comments-when-hiding-all nil)
  (hs-display-lines-hidden t)
  (hs-show-indicators t)
  (hs-indicator-type 'fringe))

(defvar evil-vimish-fold-mode-lighter)
(defvar evil-vimish-fold-target-modes)
(setq evil-vimish-fold-mode-lighter " ↴"
      evil-vimish-fold-target-modes '(prog-mode conf-mode text-mode))

(use-package vimish-fold
  :defer t
  :commands (vimish-fold-toggle
             vimish-fold-unfold
             vimish-fold-unfold-all
             vimish-fold-refold
             vimish-fold-refold-all
             vimish-fold-delete
             vimish-fold-delete-all)
  :custom
  (vimish-fold-dir (ar/var-file "vimish-fold/"))
  (vimish-fold-indication-mode 'right-fringe)
  :config
  (vimish-fold-global-mode 1))

(use-package evil-vimish-fold
  :after vimish-fold
  :commands (evil-vimish-fold/create evil-vimish-fold/create-line)
  :config
  (global-evil-vimish-fold-mode 1))

(autoload 'evil-vimish-fold/create "evil-vimish-fold" nil t)
(autoload 'evil-vimish-fold/create-line "evil-vimish-fold" nil t)

(general-define-key
 :states 'motion
 "za" #'ar/fold-toggle
 "zo" #'ar/fold-open
 "zc" #'ar/fold-close
 "zR" #'ar/fold-open-all
 "zM" #'ar/fold-close-all
 "zf" #'evil-vimish-fold/create
 "zF" #'evil-vimish-fold/create-line
 "zd" #'vimish-fold-delete
 "zE" #'vimish-fold-delete-all)

(use-package hl-todo
  :demand t
  :bind (:map hl-todo-mode-map
              ("C-c n" . hl-todo-next)
              ("C-c p" . hl-todo-previous)
              ("C-c i" . hl-todo-insert))
  :custom-face
  (hl-todo ((t (:inherit font-lock-keyword-face :weight bold))))
  :custom
  (hl-todo-require-punctuation nil)
  (hl-todo-highlight-punctuation ":!")
  (hl-todo-keyword-faces
   `(("TODO"       . ,ar/color-base0A)
     ("COMMENT"    . ,ar/color-base0A)
     ("FIXME"      . ,ar/color-base08)
     ("BUG"        . ,ar/color-base08)
     ("ISSUE"      . ,ar/color-base08)
     ("PROG"       . ,ar/color-base0D)
     ("TRICK"      . ,ar/color-base09)
     ("WORKAROUND" . ,ar/color-base09)
     ("BENCHMARK"  . ,ar/color-base0B)
     ("REVIEW"     . ,ar/color-base0C)
     ("NOTE"       . ,ar/color-base0E)
     ("DEPRECATED" . ,ar/color-base0C)
     ("HACK"       . ,ar/color-base12)
     ("DEBUG"      . ,ar/color-base0A)
     ("STUB"       . ,ar/color-base0A)))
  :config
  (global-hl-todo-mode 1)
  (with-eval-after-load 'consult
    (when (boundp 'consult-preview-allowed-hooks)
      (add-to-list 'consult-preview-allowed-hooks 'hl-todo-mode)
      (add-to-list 'consult-preview-allowed-hooks 'global-hl-todo-mode)))
  (defun ar/hl-todo-rg-project ()
    "Search for TODO keywords across the current project using ripgrep."
    (interactive)
    (let ((regexp (concat "\\b(" (string-join (mapcar #'car hl-todo-keyword-faces) "|") ")\\b")))
      (if (fboundp 'consult-ripgrep)
          (consult-ripgrep nil regexp)
        (user-error "consult-ripgrep is not available")))))

(use-package diff-hl
  :commands (diff-hl-next-hunk
             diff-hl-previous-hunk
             diff-hl-stage-current-hunk
             diff-hl-revert-hunk
             diff-hl-show-hunk)
  :hook ((after-init . global-diff-hl-mode)
         (dired-mode . diff-hl-dired-mode)
         (magit-post-refresh . diff-hl-magit-post-refresh))
  :init
  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'ar-diff-hl-bmp-insert [224] nil nil '(center repeated))
    (define-fringe-bitmap 'ar-diff-hl-bmp-modify [224] nil nil '(center repeated))
    (define-fringe-bitmap 'ar-diff-hl-bmp-delete [128 192 224 240] nil nil 'bottom))
  :custom
  (diff-hl-draw-borders nil)
  :config
  (diff-hl-flydiff-mode 1)
  (setq diff-hl-fringe-bmp-function
        (lambda (type _pos)
          (cond
           ((eq type 'delete) 'ar-diff-hl-bmp-delete)
           ((eq type 'insert) 'ar-diff-hl-bmp-insert)
           ((eq type 'change) 'ar-diff-hl-bmp-modify)
           (t 'ar-diff-hl-bmp-insert))))
  (unless noninteractive
    (set-face-attribute 'diff-hl-insert nil :foreground ar/color-base0B :background 'unspecified)
    (set-face-attribute 'diff-hl-change nil :foreground ar/color-base0A :background 'unspecified)
    (set-face-attribute 'diff-hl-delete nil :foreground ar/color-base08 :background 'unspecified)))

;;; Rule-based popup window manager (Doom :ui popup port).

(defgroup ar/popup nil
  "The rule-based popup window manager."
  :group 'ar)

(defcustom ar/popup--rules
  '(("^\\*Warnings\\*$"        :size 0.15 :select nil :quit t)
    ("^\\*Backtrace\\*$"       :size 0.30 :select t   :quit t)
    ("^\\*Compile-Log\\*$"     :size 0.15 :select nil :quit t)
    ("^\\*Messages\\*$"        :size 0.35 :select t   :quit t)
    ("^\\*Native-compile-Log\\*$" :size 0.15 :select nil :quit t)
    ("^\\*Completions\\*$"     :size 0.20 :select nil :quit t)
    ("^\\*Async Shell Command\\*$" :size 0.25 :select nil :quit t)
    ("^\\*Shell Command Output\\*$" :size 0.25 :select nil :quit t)
    ("^\\*Pp .*Output\\*$"     :size 0.30 :select t :quit t)
    ("^\\*envrc"               :size 0.20 :select nil :quit t)
    ("^\\*Local variables\\*$" :size 0.20 :select nil :quit t)
    (help-mode                 :size 0.40 :select t   :quit t)
    (helpful-mode              :size 0.40 :select t   :quit t)
    (Info-mode                 :size 0.45 :select t   :quit t)
    (Custom-mode               :size 0.40 :select t   :quit t)
    (woman-mode                :size 0.45 :select t   :quit t)
    (Man-mode                  :size 0.45 :select t   :quit t)
    (bookmark-bmenu-mode       :size 0.35 :select t   :quit t)
    ("^\\*xref\\*$"            :size 0.35 :select t   :quit t)
    ("^\\*Occur\\*$"           :size 0.35 :select t   :quit t)
    (grep-mode                 :size 0.35 :select t   :quit t)
    (occur-mode                :size 0.35 :select t   :quit t)
    (flymake-diagnostics-buffer-mode :size 0.35 :select t :quit t)
    (flymake-project-diagnostics-mode :size 0.35 :select t :quit t)
    ("^\\*Embark \\(Collect\\|Live\\|Export\\)[: ].*\\*$" :size 0.35 :select t :quit t)
    ("^\\*Org Select\\*$"      :size 0.30 :select t :quit t)
    ("^\\*Org-Babel Error Output\\*$" :size 0.30 :select nil :quit t)
    ("^\\*Org Export Dispatcher\\*$"  :size 0.30 :select t :quit t)
    ("^\\*Org Note\\*$"        :size 0.30 :select t :quit t)
    ("^\\*Capture"             :ignore t)
    ("^\\*Org Agenda"          :ignore t)
    ("^\\*Org Time Grid\\*$"   :ignore t)
    ("^\\*Src "                :ignore t)
    ("^\\*Org Example"         :ignore t)
    ("^\\*doom\\*\\'"          :ignore t)
    ("^\\*scratch\\*\\'"       :ignore t)
    ("^\\*Ibuffer\\*$"         :ignore t)
    ("^\\*ahsan\\*\\'"         :ignore t)
    ("^\\*Gemini"              :ignore t)
    ("^\\*agent-shell"         :ignore t)
    (agent-shell-mode          :ignore t)
    ("^\\*ielm\\*$"            :ignore t)
    (inferior-emacs-lisp-mode  :ignore t)
    ("^\\*emjupy traceback\\*$" :size 0.35 :select t :quit t)
    ("^\\*emjupy status\\*$"    :size 0.35 :select t :quit t)
    ("^\\*emjupy variables\\*$" :size 0.35 :select nil :quit t)
    ("^\\*emjupy"              :ignore t)
    ("^\\*dape-"               :ignore t)
    (dape-repl-mode            :ignore t)
    (ghostel-mode              :ignore t)
    (ghostel-compile-view-mode :ignore t)
    ("^\\*jupyter-repl"        :size 0.35 :select t :quit nil)
    (comint-mode               :size 0.30 :select t :quit nil)
    (inferior-python-mode      :size 0.30 :select t :quit nil)
    ("^\\*Python\\*$"          :size 0.30 :select t :quit nil)
    ("^\\*.*eshell.*\\*$"      :size 0.30 :select t :quit nil)
    ("^\\*.*shell.*\\*$"       :size 0.30 :select t :quit nil)
    ("^\\*.*terminal.*\\*$"    :size 0.30 :select t :quit nil)
    ("^\\*eldoc\\(?: for .*\\)?\\*$" :size 0.30 :select nil :quit t)
    ("^\\*ruff-fix\\*$"        :size 0.30 :select nil :quit t)
    ("^\\*vc-.*\\*$"           :size 0.40 :select t :quit t)
    ("^\\*diff-hl\\*$"         :size 0.30 :select t :quit t)
    (profiler-report-mode      :size 0.40 :select t :quit t)
    ("^\\*"                    :size 0.30 :select nil :quit t))
  "Ordered popup rules: (MATCHER . PLIST)."
  :type '(repeat sexp)
  :group 'ar/popup)

(defvar ar/popup--last-popup-buffer nil
  "The buffer of the most recently opened popup.")

(defun ar/popup--rule-for (buffer)
  "Return the first popup rule matching BUFFER, or nil."
  (let* ((buffer (if (stringp buffer) (or (get-buffer buffer) buffer) buffer))
         (name (if (bufferp buffer) (buffer-name buffer) buffer))
         (hit nil))
    (dolist (rule ar/popup--rules)
      (let ((matcher (car rule))
            (matched nil))
        (cond ((stringp matcher)
               (setq matched (string-match-p matcher name)))
              ((and (bufferp buffer)
                    (symbolp matcher)
                    (fboundp matcher)
                    (with-current-buffer buffer
                      (derived-mode-p matcher)))
               (setq matched t)))
        (when (and matched (not hit))
          (setq hit rule))))
    hit))

(defun ar/popup--display (buffer _alist)
  "Display BUFFER as a popup according to its rule; return the window."
  (let* ((rule (ar/popup--rule-for buffer))
         (props (cdr rule))
         (side (or (plist-get props :side) 'bottom))
         (size (or (plist-get props :size) 0.30))
         (select (plist-get props :select))
         (prev-win (selected-window))
         (window
          (display-buffer-in-side-window
           buffer `((side . ,side) (window-height . ,size)))))
    (when (window-live-p window)
      (set-window-parameter window 'popup t)
      (set-window-parameter window 'popup-quit (plist-get props :quit))
      (set-window-dedicated-p window t)
      (with-current-buffer buffer
        (ar/popup-buffer-mode 1))
      (setq ar/popup--last-popup-buffer buffer)
      (if select
          (select-window window)
        (select-window prev-win)))
    window))

(defun ar/popup-p (&optional window)
  "Return non-nil if WINDOW (default: selected) is a popup window."
  (and (window-live-p (or window (selected-window)))
       (window-parameter (or window (selected-window)) 'popup)))

(defvar-local ar/popup--hide-modeline-was-active nil
  "Non-nil when modeline hiding was active before popup mode.")

(defun ar/popup--read-only-filter (command)
  "Return COMMAND only in read-only buffers."
  (and buffer-read-only command))

(define-minor-mode ar/popup-buffer-mode
  "Minor mode for buffers displayed in popup windows."
  :init-value nil
  :lighter nil
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-g") #'ar/popup-quit)
            (define-key map (kbd "q")
                        '(menu-item "" ar/popup-quit
                                    :filter ar/popup--read-only-filter))
            map)
  (if ar/popup-buffer-mode
      (progn
        (setq-local ar/popup--hide-modeline-was-active
                    (bound-and-true-p mode-line-invisible-mode))
        (mode-line-invisible-mode 1))
    (when (local-variable-p 'ar/popup--hide-modeline-was-active)
      (unless ar/popup--hide-modeline-was-active
        (mode-line-invisible-mode -1))
      (kill-local-variable 'ar/popup--hide-modeline-was-active))))

(defun ar/popup--dismiss-window (window)
  "Disable `ar/popup-buffer-mode' in WINDOW's buffer and bury WINDOW."
  (when (window-live-p window)
    (let ((buf (window-buffer window)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (bound-and-true-p ar/popup-buffer-mode)
            (ar/popup-buffer-mode -1)))))
    (quit-restore-window window 'bury)))

(defun ar/popup-quit ()
  "Quit the current popup window and restore the previous window."
  (interactive)
  (if (and (ar/popup-p) (window-parameter (selected-window) 'popup-quit))
      (ar/popup--dismiss-window (selected-window))
    (call-interactively #'keyboard-quit)))

(defun ar/popup-toggle ()
  "Toggle the last popup: open, focus, or dismiss it."
  (interactive)
  (cond
   ((ar/popup-p)
    (ar/popup--dismiss-window (selected-window)))
   ((catch 'found
      (dolist (win (window-list))
        (when (ar/popup-p win)
          (select-window win)
          (throw 'found t)))))
   ((buffer-live-p ar/popup--last-popup-buffer)
    (display-buffer ar/popup--last-popup-buffer))
   (t
    (display-buffer "*Messages*"))))

(defun ar/popup-close-all ()
  "Close all open popup windows."
  (interactive)
  (dolist (win (window-list))
    (when (ar/popup-p win)
      (ar/popup--dismiss-window win))))

(defun ar/popup-close-on-quit (&rest _)
  "Close the topmost popup window on `C-g'."
  (unless (region-active-p)
    (let ((win (catch 'top
                 (dolist (w (window-list))
                   (when (ar/popup-p w)
                     (throw 'top w))))))
      (when (and (window-live-p win)
                 (not (eq win (selected-window)))
                 (window-parameter win 'popup-quit))
        (ar/popup--dismiss-window win)))))

(defvar ar/popup--alist-entry nil
  "The display-buffer-alist entry installed by `ar/popup-global-mode'.")

(define-minor-mode ar/popup-global-mode
  "Globally enable the rule-based popup window manager."
  :global t
  :init-value nil
  :lighter ""
  (if ar/popup-global-mode
      (progn
        (setq ar/popup--alist-entry
              '(ar/popup--match-p
                (ar/popup--display)
                (reusable-frames . visible)))
        (add-to-list 'display-buffer-alist ar/popup--alist-entry)
        (advice-add #'keyboard-quit :before #'ar/popup-close-on-quit)
        (global-set-key (kbd "C-`") #'ar/popup-toggle))
    (progn
      (when ar/popup--alist-entry
        (setq display-buffer-alist (delete ar/popup--alist-entry
                                           display-buffer-alist)))
      (advice-remove #'keyboard-quit #'ar/popup-close-on-quit))))

(defun ar/popup--match-p (buffer &optional _alist)
  "Display-buffer condition: non-nil when BUFFER has a popup rule."
  (when (stringp buffer)
    (setq buffer (or (get-buffer buffer) buffer)))
  (let ((rule (ar/popup--rule-for buffer)))
    (and rule
         (not (plist-get (cdr rule) :ignore))
         (not (and (bufferp buffer) (minibufferp buffer)))
         (not (bound-and-true-p vertico--input)))))

(unless noninteractive
  (ar/popup-global-mode 1))

(ar/global-leader
  "w p" '(ar/popup-toggle :wk "Toggle popup")
  "w P" '(ar/popup-close-all :wk "Close all popups"))

;;; `*ahsan*' dashboard.

(require 'cl-lib)

(defgroup ar/dashboard nil
  "Configuration for the Doom-styled dashboard."
  :group 'ar)

(defun ar/dashboard-init-info ()
  "Return the startup summary shown by the dashboard."
  (format "NixOS Emacs %s loaded %d modules in %.3fs"
          emacs-version
          (length ar-modules)
          (float-time
           (time-subtract (or after-init-time before-init-time)
                          before-init-time))))

(defun ar/dashboard--insert-shortmenu (label command icon)
  "Insert a dashboard button for LABEL, COMMAND, and Nerd ICON."
  (when dashboard-display-icons-p
    (insert (nerd-icons-octicon icon :face 'dashboard-heading))
    (insert (propertize "  " 'face 'default)))
  (widget-create
   'item
   :tag (format "%-30s" label)
   :action (lambda (&rest _) (call-interactively command))
   :mouse-face 'highlight
   :button-face 'dashboard-heading
   :button-prefix ""
   :button-suffix ""
   :format "%[%t%]")
  (when doom-dashboard-set-widget-binding
    (insert
     (propertize
      (substitute-command-keys (format "\\[%s]" command))
      'face 'doom-dashboard-bindings-face))))

(defun ar/dashboard-insert-session-shortmenu (&optional _)
  "Insert the Load saved workspace button when bookmarks exist."
  (when (file-exists-p bookmark-default-file)
    (ar/dashboard--insert-shortmenu
     "Load saved workspace" #'ar/dashboard-load-session "nf-oct-history")))

(defun ar/dashboard-insert-agenda-shortmenu (&optional _)
  "Insert the Open org-agenda dashboard button."
  (ar/dashboard--insert-shortmenu
   "Open org-agenda" #'org-agenda "nf-oct-calendar"))

(defun ar/dashboard-insert-recents-shortmenu (&optional _)
  "Insert the Recently opened files dashboard button."
  (ar/dashboard--insert-shortmenu
   "Recently opened files" #'consult-recent-file "nf-oct-file"))

(defun ar/dashboard-insert-project-shortmenu (&optional _)
  "Insert the Open project dashboard button."
  (ar/dashboard--insert-shortmenu
   "Open project" #'project-switch-project "nf-oct-briefcase"))

(defun ar/dashboard-insert-bookmark-shortmenu (&optional _)
  "Insert the Jump to bookmark dashboard button."
  (ar/dashboard--insert-shortmenu
   "Jump to bookmark" #'bookmark-jump "nf-oct-bookmark"))

(defun ar/dashboard-insert-config-shortmenu (&optional _)
  "Insert the Open private configuration button."
  (ar/dashboard--insert-shortmenu
   "Open private configuration" #'ar/dashboard-open-config "nf-oct-tools"))

(defun ar/dashboard-insert-manual-shortmenu (&optional _)
  "Insert the Open documentation button."
  (ar/dashboard--insert-shortmenu
   "Open documentation" #'info-emacs-manual "nf-oct-book"))

(defun ar/dashboard-refresh-items ()
  "Refresh the dashboard items, including saved workspace availability."
  (setq dashboard-items
        (append (when (file-exists-p bookmark-default-file)
                  '((session . 1)))
                '((agenda . 1)
                  (recents . 1)
                  (projects . 1)
                  (bookmarks . 1)
                  (config . 1)
                  (manual . 1)))))

(defun ar/dashboard-center-visible (&rest args)
  "Refresh the visible dashboard on the affected frame after a real resize."
  (unless (active-minibuffer-window)
    (let ((frame (or (car args) (selected-frame))))
      (when (frame-live-p frame)
        (let ((window (get-buffer-window dashboard-buffer-name frame)))
          (when (window-live-p window)
            (let ((size (cons (window-width window) (window-height window))))
              (unless (equal size (window-parameter window 'ar/dashboard-last-size))
                (set-window-parameter window 'ar/dashboard-last-size size)
                (with-selected-window window
                  (dashboard-insert-startupify-lists t))))))))))

(defconst ar/dashboard-banner
  (mapconcat
   #'identity
   '("███████╗███╗   ███╗ █████╗  ██████╗███████╗"
     "██╔════╝████╗ ████║██╔══██╗██╔════╝██╔════╝"
     "█████╗  ██╔████╔██║███████║██║     ███████╗"
     "██╔══╝  ██║╚██╔╝██║██╔══██║██║     ╚════██║"
     "███████╗██║ ╚═╝ ██║██║  ██║╚██████╗███████║"
     "╚══════╝╚═╝     ╚═╝╚═╝  ╚═╝ ╚═════╝╚══════╝")
   "\n")
  "The dashboard banner: \"EMACS\" in block letters.")

(use-package dashboard
  :demand t
  :custom
  (dashboard-buffer-name "*ahsan*")
  (dashboard-startup-banner 'ascii)
  (dashboard-banner-ascii ar/dashboard-banner)
  (dashboard-banner-logo-title nil)
  (dashboard-center-content t)
  (dashboard-vertically-center-content t)
  (dashboard-projects-backend 'project-el)
  (dashboard-items '((agenda . 1)
                     (recents . 1)
                     (projects . 1)
                     (bookmarks . 1)
                     (config . 1)
                     (manual . 1)))
  (dashboard-init-info #'ar/dashboard-init-info)
  (dashboard-display-icons-p t)
  (dashboard-icon-type 'nerd-icons)
  (dashboard-set-heading-icons t)
  (dashboard-page-separator "\n")
  (dashboard-footer-icon
   (or (ignore-errors
         (nerd-icons-sucicon "nf-custom-emacs"
                             :face 'dashboard-footer-face))
       "Emacs"))
  (dashboard-startupify-list
   '(dashboard-insert-banner
     dashboard-insert-newline
     dashboard-insert-items
     dashboard-insert-newline
     dashboard-insert-init-info
     dashboard-insert-newline
     doom-dashboard-insert-homepage-footer))
  :config
  (set-face-attribute 'dashboard-text-banner nil
                      :foreground ar/color-base0D :weight 'bold))

(use-package doom-dashboard
  :after dashboard
  :demand t
  :bind
  (:map dashboard-mode-map
        ("<remap> <dashboard-previous-line>" . widget-backward)
        ("<remap> <dashboard-next-line>" . widget-forward)
        ("<remap> <previous-line>" . widget-backward)
        ("<remap> <next-line>" . widget-forward)
        ("<remap> <right-char>" . widget-forward)
        ("<remap> <left-char>" . widget-backward))
  :custom
  (doom-dashboard-homepage-footer-url "https://www.gnu.org/software/emacs/")
  (doom-dashboard-set-widget-binding t)
  :config
  (setq dashboard-item-generators
        '((session . ar/dashboard-insert-session-shortmenu)
          (agenda . ar/dashboard-insert-agenda-shortmenu)
          (recents . ar/dashboard-insert-recents-shortmenu)
          (projects . ar/dashboard-insert-project-shortmenu)
          (bookmarks . ar/dashboard-insert-bookmark-shortmenu)
          (config . ar/dashboard-insert-config-shortmenu)
          (manual . ar/dashboard-insert-manual-shortmenu)))
  (add-hook 'dashboard-before-initialize-hook #'ar/dashboard-refresh-items)
  (unless noninteractive
    (dashboard-setup-startup-hook)
    (add-hook 'dashboard-after-initialize-hook
              #'ar/dashboard-center-visible)
    (add-hook 'window-size-change-functions
              #'ar/dashboard-center-visible t)
    (when (daemonp)
      (setq initial-buffer-choice #'dashboard-open))))

(defun ar/dashboard-load-session ()
  "Load a saved `bufferlo' workspace bookmark."
  (interactive)
  (call-interactively #'bufferlo-bm-load))

(defun ar/dashboard-open-config ()
  "Open the configuration root in Dired."
  (interactive)
  (dired ar/config-dir))

(provide 'ui-config)
;;; ui-config.el ends here
