;;; editor-config.el --- Evil stack, general.el leader definers, core editing aids -*- lexical-binding: t; -*-

;;; Commentary:

;; Evil stack, general.el global/local leader definers (`ar/global-leader',
;; `ar/local-leader'), AST/tree-sitter text objects and refactoring transient,
;; avy/easymotion/snipe/link-hint, multi-cursor, jinx, helpful, and yasnippet.

;;; Code:

(require 'nix-env)
(require 'macros-config)
(eval-when-compile (require 'transient))

(defvar which-key-replacement-alist)

(declare-function evil-select-search-module "evil-vars")
(declare-function evil-set-initial-state "evil-core")
(declare-function evil-open-below "evil-commands")
(declare-function evil-open-above "evil-commands")
(declare-function evil-insert-state "evil-states")
(declare-function evil-define-key* "evil-core")
(declare-function evil-set-command-properties "evil-common")
(declare-function embrace-add-pair "embrace")
(declare-function treesit-ready-p "treesit")
(declare-function treesit-thing-next "treesit")
(declare-function treesit-thing-prev "treesit")
(declare-function yas-reload-all "yasnippet")
(declare-function ar/undo-fu-session-hash-path "editor-config")
(declare-function ar/embrace-markdown-setup "editor-config")
(declare-function ar/ts-register-goto "editor-config")
(declare-function ar/jinx-mode-maybe "editor-config")
(declare-function ar/jinx-personal-words-h "editor-config")
(declare-function ar/yas-reload-snippets-on-save "editor-config")
(declare-function evil-ex-define-cmd "evil-ex")
(declare-function ar/evil-avy-goto-char-2 "editor-config")
(declare-function ar/evil-avy-goto-line "editor-config")
(declare-function ar/evil-avy-goto-char-timer "editor-config")
(declare-function ar/ast-refactor-transient "editor-config")
(declare-function ar/var-file "early-init")

;; Evil core engine.
(use-package evil
  :demand t
  :init
  (setq evil-want-integration t
        evil-want-keybinding nil
        evil-want-minibuffer nil
        evil-mode-line-format nil
        evil-kbd-macro-suppress-motion-error t
        evil-symbol-word-search t
        evil-undo-system 'undo-fu
        evil-kill-on-visual-paste nil)
  (setq evil-want-C-g-bindings t
        evil-want-C-i-jump nil
        evil-want-C-u-scroll t
        evil-want-C-u-delete t
        evil-want-C-w-delete t
        evil-want-Y-yank-to-eol t
        evil-want-abbrev-expand-on-insert-exit nil
        evil-respect-visual-line-mode nil)
  (setq evil-normal-state-cursor '(box)
        evil-insert-state-cursor '(bar)
        evil-visual-state-cursor '(hollow)
        evil-replace-state-cursor '(underline))
  :custom
  (evil-ex-visual-char-range t)
  (evil-ex-search-vim-style-regexp t)
  (evil-split-window-below t)
  (evil-vsplit-window-right t)
  (evil-echo-state nil)
  (evil-move-cursor-back nil)
  (evil-want-fine-undo t)
  (evil-move-beyond-eol nil)
  (evil-search-wrap t)
  (select-enable-clipboard t)
  (evil-visual-update-x-selection-p nil)
  (evil-ex-search-case 'smart)
  (evil-ex-search-incremental t)
  (evil-ex-search-highlight-all t)
  :config
  (evil-mode 1)
  (evil-select-search-module 'evil-search-module 'evil-search)
  (define-key evil-motion-state-map (kbd "SPC") nil)
  (setq-default evil-shift-width tab-width)
  (dolist (keymap (list evil-ex-completion-map
                        evil-ex-search-keymap))
    (define-key keymap (kbd "<up>") #'previous-history-element)
    (define-key keymap (kbd "<down>") #'next-history-element)
    (define-key keymap (kbd "C-p") #'previous-history-element)
    (define-key keymap (kbd "C-n") #'next-history-element))
  (evil-set-initial-state 'messages-buffer-mode 'normal))

(use-package evil-collection
  :after evil
  :init
  (setq evil-collection-want-unimpaired-p t)
  :config
  (evil-collection-init)
  ;; Keep custom Flymake/navigation bindings on [e/]e/[l/]l from being shadowed
  ;; by evil-collection-unimpaired's minor-mode keymap.
  (with-eval-after-load 'evil-collection-unimpaired
    (when (boundp 'evil-collection-unimpaired-mode-map)
      (evil-define-key '(normal motion visual) evil-collection-unimpaired-mode-map
        "[e" nil
        "]e" nil
        "[l" nil
        "]l" nil))))

(use-package evil-escape
  :after evil
  :custom
  (evil-escape-key-sequence "jk")
  (evil-escape-delay 0.15)
  (evil-escape-excluded-states '(normal visual multiedit emacs motion))
  (evil-escape-excluded-major-modes '(magit-status-mode magit-diff-mode))
  :config
  (when (fboundp 'evil-escape-mode)
    (evil-escape-mode 1)))

(use-package undo-fu
  :defer t)

(use-package undo-fu-session
  :demand t
  :custom
  (undo-fu-session-directory (ar/var-file "undo-fu-session/"))
  (undo-fu-session-linear t)
  (undo-fu-session-file-limit 500)
  (undo-fu-session-incompatible-files
   '("/COMMIT_EDITMSG\\'" "/git-rebase-todo\\'"))
  (undo-fu-session-incompatible-major-modes
   '(magit-status-mode magit-log-mode magit-diff-mode magit-revision-mode
                       git-commit-mode dired-mode dirvish-mode treemacs-mode eshell-mode
                       term-mode ghostel-mode compilation-mode grep-mode occur-mode
                       org-agenda-mode help-mode helpful-mode Info-mode special-mode))
  :config
  (setq undo-fu-session-compression
        (cond ((executable-find "zstd") 'zst)
              ((executable-find "gzip") 'gz)
              (t nil)))
  ;; Assisted-by: Antigravity:gemini-4-argon (2026-12-08)
  (defun ar/undo-fu-session-hash-path (file ext)
    "Hash FILE and truncate its basename to fit 255 UTF-8 bytes with EXT."
    (let* ((base (file-name-nondirectory file))
           (hash (substring (secure-hash 'sha1 file) 0 16))
           (prefix (concat hash "-"))
           (budget (max 0 (- 255
                             (string-bytes prefix)
                             (string-bytes ext)))))
      (while (> (string-bytes base) budget)
        (setq base (substring base 0 (1- (length base)))))
      (expand-file-name (concat prefix base ext) undo-fu-session-directory)))
  (setq undo-fu-session-make-file-name-function #'ar/undo-fu-session-hash-path)
  (undo-fu-session-global-mode 1))

(use-package vundo
  :defer t
  :commands (vundo)
  :custom
  (vundo-glyph-alist vundo-unicode-symbols))

;; Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
;; Bind gc/M-; explicitly instead of calling `evilnc-default-hotkeys', which
;; would claim `,` prefixes (colliding with `evil-snipe-override-mode') and
;; `C-c {l,c,p}` (colliding with `hl-todo' and mode-local `C-c' bindings).
(use-package evil-nerd-commenter
  :after evil
  :commands (evilnc-comment-operator
             evilnc-comment-or-uncomment-lines
             evilnc-comment-or-uncomment-paragraphs)
  :init
  (general-define-key
   :states '(normal visual)
   "gc" #'evilnc-comment-operator)
  (general-define-key
   "M-;" #'evilnc-comment-or-uncomment-lines))

(use-package evil-args
  :after evil
  :bind (:map evil-inner-text-objects-map
              ("," . evil-inner-arg)
         :map evil-outer-text-objects-map
              ("," . evil-outer-arg)))

(use-package evil-numbers
  :defer t
  :commands (evil-numbers/inc-at-pt evil-numbers/dec-at-pt))

(use-package evil-exchange
  :after evil
  :config
  (evil-exchange-install))

(use-package evil-indent-plus
  :after evil
  :demand t
  :config
  (evil-indent-plus-default-bindings))

(use-package evil-goggles
  :after evil
  :custom
  (evil-goggles-duration 0.1)
  :custom-face
  (evil-goggles-default-face ((t (:inherit highlight))))
  :config
  (evil-goggles-mode 1))

(use-package evil-lion
  :after evil
  :config
  (evil-lion-mode 1))

(use-package evil-surround
  :after evil
  :config
  (global-evil-surround-mode 1))

(use-package evil-embrace
  :after evil-surround
  :config
  (evil-embrace-enable-evil-surround-integration)
  (add-hook 'org-mode-hook #'embrace-org-mode-hook)
  (add-hook 'LaTeX-mode-hook #'embrace-LaTeX-mode-hook)
  (defun ar/embrace-markdown-setup ()
    "Inject markdown emphasis and code pairs into embrace."
    (embrace-add-pair ?* "*" "*")
    (embrace-add-pair ?_ "_" "_")
    (embrace-add-pair ?` "`" "`"))
  (add-hook 'markdown-ts-mode-hook #'ar/embrace-markdown-setup))

(use-package evil-textobj-anyblock
  :after evil
  :bind (:map evil-inner-text-objects-map
              ("b" . evil-textobj-anyblock-inner-block)
         :map evil-outer-text-objects-map
              ("b" . evil-textobj-anyblock-a-block)))

(use-package evil-traces
  :after evil
  :config
  (when (fboundp 'evil-traces-mode)
    (evil-traces-mode 1)))

(use-package evil-visualstar
  :after evil
  :bind (:map evil-visual-state-map
              ("*" . evil-visualstar/begin-search-forward)
              ("#" . evil-visualstar/begin-search-backward)))

(use-package exato
  :after evil
  :demand t)

(defun ar/evil-quick-diff-install-maybe ()
  "Install `evil-quick-diff' operator keys once a git buffer is opened."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (eq (vc-backend buffer-file-name) 'Git))
    (evil-quick-diff-install)
    (remove-hook 'prog-mode-hook #'ar/evil-quick-diff-install-maybe)))

(use-package evil-quick-diff
  :after evil
  :commands (evil-quick-diff-install evil-quick-diff evil-quick-diff-cancel)
  :hook (prog-mode . ar/evil-quick-diff-install-maybe))

;; general.el leader definers are declared in `macros-config' for byte-compilation.
(use-package general
  :demand t
  :after evil
  :config
  (general-auto-unbind-keys))

(ar/global-leader
  "SPC" '(execute-extended-command :wk "M-x")
  ":"   '(eval-expression :wk "Eval")
  "u"   '(universal-argument :wk "Universal arg")
  "!"   '(shell-command :wk "Shell cmd")
  "X"   '(org-capture :wk "Org capture"))

;; Smart o/O comment continuation.
(defcustom ar/evil-want-o/O-to-continue-comments t
  "If non-nil, o/O keys will continue comment lines."
  :type 'boolean
  :group 'ar)

(defun ar/evil-comment-line-p ()
  "Return non-nil when the current line starts with a comment."
  (and comment-start-skip
       (save-excursion
         (beginning-of-line)
         (looking-at-p (concat "\\s-*" comment-start-skip)))))

(defun ar/evil-open-below-smart ()
  "Open line below, continuing comments if the current line is a comment line."
  (interactive)
  (if (and ar/evil-want-o/O-to-continue-comments
           (ar/evil-comment-line-p))
      (progn
        (end-of-line)
        (comment-indent-new-line)
        (evil-insert-state))
    (evil-open-below (prefix-numeric-value current-prefix-arg))))

(defun ar/evil-open-above-smart ()
  "Open line above, continuing comments if the current line is a comment line."
  (interactive)
  (if (and ar/evil-want-o/O-to-continue-comments
           (ar/evil-comment-line-p))
      (progn
        (beginning-of-line)
        (re-search-forward comment-start-skip (line-end-position) t)
        (comment-indent-new-line)
        (forward-line -1)
        (indent-according-to-mode)
        (re-search-forward comment-start-skip (line-end-position) t)
        (evil-insert-state))
    (evil-open-above (prefix-numeric-value current-prefix-arg))))

(general-define-key
 :states 'normal
 "o" #'ar/evil-open-below-smart
 "O" #'ar/evil-open-above-smart)

;; Auto-save modified local file-visiting buffers when idle or switching focus/windows.
;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/auto-save-local-buffer-p ()
  "Return non-nil when the current buffer is a writable existing local file."
  (and buffer-file-name
       (not buffer-read-only)
       (not (file-remote-p buffer-file-name))
       (file-exists-p buffer-file-name)
       (file-writable-p buffer-file-name)
       (verify-visited-file-modtime (current-buffer))))

(defvar ar/save-buffers-timer nil
  "Idle timer deferring auto-save outside redisplay.")

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/save-modified-local-buffers (&optional frame)
  "Silently save modified local file buffers, skipping popups and child-frames."
  (setq ar/save-buffers-timer nil)
  (let ((target (or frame (selected-frame))))
    (when (frame-live-p target)
      (unless (or noninteractive
                  (active-minibuffer-window)
                  (frame-parent target)
                  (and (fboundp 'evil-insert-state-p)
                       (evil-insert-state-p))
                  (and (fboundp 'ar/popup-p)
                       (ar/popup-p (frame-selected-window target))))
        (dolist (buf (buffer-list))
          (with-current-buffer buf
            (when (and (buffer-modified-p)
                       (ar/auto-save-local-buffer-p))
              (let ((inhibit-message t)
                    (message-log-max nil)
                    (save-silently t))
                (save-buffer)))))))))

(defun ar/schedule-save-modified-local-buffers (&optional frame)
  "Schedule `ar/save-modified-local-buffers' outside redisplay."
  (unless noninteractive
    (when (timerp ar/save-buffers-timer)
      (cancel-timer ar/save-buffers-timer))
    (setq ar/save-buffers-timer
          (run-with-idle-timer 0 nil #'ar/save-modified-local-buffers frame))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/save-on-focus-out ()
  "Save modified local buffers when Emacs loses frame focus."
  (unless (frame-focus-state)
    (ar/save-modified-local-buffers)))

(setopt auto-save-visited-interval 10
        auto-save-visited-predicate #'ar/auto-save-local-buffer-p)
(unless noninteractive
  (auto-save-visited-mode 1))
(add-hook 'window-selection-change-functions #'ar/schedule-save-modified-local-buffers)
(add-function :after after-focus-change-function #'ar/save-on-focus-out)

(setq delete-pair-blink-delay 0.1
      delete-pair-push-mark t)

(defun ar/delete-pair-dwim ()
  "Intelligently delete the pair surrounding or preceding the cursor."
  (interactive)
  (unless (derived-mode-p 'prog-mode)
    (user-error "Delete Pair DWIM restricted to prog-mode; use `ds' in prose"))
  (let ((prev (char-before))
        (next (char-after))
        (ppss (syntax-ppss)))
    (cond
     ((and prev (memq (char-syntax prev) '(?\) ?\" ?\|)))
      (delete-pair -1))
     ((and next (memq (char-syntax next) '(?\( ?\" ?\|)))
      (delete-pair 1))
     ((nth 3 ppss)
      (let ((start (nth 8 ppss)))
        (goto-char start)
        (unless (and (char-after)
                     (memq (char-syntax (char-after)) '(?\" ?\|)))
          (forward-char 1))
        (delete-pair 1)))
     (t
      (condition-case nil
          (progn
            (backward-up-list)
            (delete-pair 1))
        (scan-error (user-error "Not inside a deletable pair")))))))

(ar/global-leader
  "c p" '(ar/delete-pair-dwim :wk "Delete pair"))

;; Tree-sitter text objects and goto motions.
(use-package evil-textobj-tree-sitter
  :demand t
  :after evil
  :config
  (with-no-warnings
    (define-key evil-inner-text-objects-map "f" (evil-textobj-tree-sitter-get-textobj "function.inner"))
    (define-key evil-outer-text-objects-map "f" (evil-textobj-tree-sitter-get-textobj "function.outer"))
    (define-key evil-inner-text-objects-map "F" (evil-textobj-tree-sitter-get-textobj "call.inner"))
    (define-key evil-outer-text-objects-map "F" (evil-textobj-tree-sitter-get-textobj "call.outer"))
    (define-key evil-inner-text-objects-map "C" (evil-textobj-tree-sitter-get-textobj "class.inner"))
    (define-key evil-outer-text-objects-map "C" (evil-textobj-tree-sitter-get-textobj "class.outer"))
    (define-key evil-outer-text-objects-map "c" (evil-textobj-tree-sitter-get-textobj "comment.outer"))
    (define-key evil-inner-text-objects-map "v" (evil-textobj-tree-sitter-get-textobj "conditional.inner"))
    (define-key evil-outer-text-objects-map "v" (evil-textobj-tree-sitter-get-textobj "conditional.outer"))
    (define-key evil-inner-text-objects-map "l" (evil-textobj-tree-sitter-get-textobj "loop.inner"))
    (define-key evil-outer-text-objects-map "l" (evil-textobj-tree-sitter-get-textobj "loop.outer"))
    (let ((ts-param-inner (evil-textobj-tree-sitter-get-textobj ("parameter.inner" "call.inner")))
          (ts-param-outer (evil-textobj-tree-sitter-get-textobj ("parameter.outer" "call.outer"))))
      (evil-define-text-object ar/evil-inner-arg-dwim (count &optional beg end type)
        "Select inner parameter via tree-sitter, falling back to `evil-inner-arg'."
        (if (and (fboundp 'treesit-parser-list) (treesit-parser-list))
            (or (ignore-errors (funcall ts-param-inner count beg end type))
                (evil-inner-arg count beg end type))
          (evil-inner-arg count beg end type)))
      (evil-define-text-object ar/evil-outer-arg-dwim (count &optional beg end type)
        "Select outer parameter via tree-sitter, falling back to `evil-outer-arg'."
        (if (and (fboundp 'treesit-parser-list) (treesit-parser-list))
            (or (ignore-errors (funcall ts-param-outer count beg end type))
                (evil-outer-arg count beg end type))
          (evil-outer-arg count beg end type)))
      (define-key evil-inner-text-objects-map "a" #'ar/evil-inner-arg-dwim)
      (define-key evil-outer-text-objects-map "a" #'ar/evil-outer-arg-dwim)))

  (defun ar/ts-register-goto (key node &optional previous)
    "Bind KEY to a goto command for tree-sitter NODE; PREVIOUS inverts it."
    (let* ((suffix (if previous "prev" "next"))
           (cmd-name (intern (format "ar/ts-goto-%s-%s"
                                     (string-replace "." "-" node)
                                     suffix)))
           (doc (format "Jump to %s %s node." (if previous "previous" "next") node)))
      (defalias cmd-name
        (lambda ()
          (interactive)
          (evil-textobj-tree-sitter-goto-textobj node previous))
        doc)
      (general-define-key
       :states '(normal visual motion)
       key cmd-name)))

  (ar/ts-register-goto "]f" "function.outer")
  (ar/ts-register-goto "[f" "function.outer" t)
  (ar/ts-register-goto "]F" "call.outer")
  (ar/ts-register-goto "[F" "call.outer" t)
  (ar/ts-register-goto "]C" "class.outer")
  (ar/ts-register-goto "[C" "class.outer" t)
  (ar/ts-register-goto "]c" "comment.outer")
  (ar/ts-register-goto "[c" "comment.outer" t)
  (ar/ts-register-goto "]v" "conditional.outer")
  (ar/ts-register-goto "[v" "conditional.outer" t)
  (ar/ts-register-goto "]l" "loop.outer")
  (ar/ts-register-goto "[l" "loop.outer" t)
  (ar/ts-register-goto "]a" "parameter.outer")
  (ar/ts-register-goto "[a" "parameter.outer" t)

  (with-eval-after-load 'which-key
    (add-to-list 'which-key-replacement-alist
                 '(("" . "\\`+?evil-textobj-tree-sitter-function--\\(.*\\)\\(?:\\.inner\\|\\.outer\\)") . (nil . "\\1")))))

(defconst ar/evil-ts-obj-mode-lang-alist
  '((python-mode . python)
    (python-ts-mode . python)
    (sh-mode . bash)
    (bash-ts-mode . bash)
    (c-mode . c)
    (c-ts-mode . c)
    (c++-mode . cpp)
    (c++-ts-mode . cpp)
    (rust-mode . rust)
    (rust-ts-mode . rust)
    (nix-mode . nix)
    (nix-ts-mode . nix)
    (yaml-mode . yaml)
    (yaml-ts-mode . yaml))
  "Major modes supported by `evil-ts-obj' mapped to their tree-sitter grammar.")

(defun ar/evil-ts-obj-maybe-enable ()
  "Enable `evil-ts-obj-mode' only for modes supported by `evil-ts-obj'."
  (when-let* (((treesit-available-p))
              (lang (cdr (assq major-mode ar/evil-ts-obj-mode-lang-alist)))
              ((treesit-ready-p lang t)))
    (evil-ts-obj-mode 1)))

(use-package evil-ts-obj
  :defer t
  :after evil
  :commands (evil-ts-obj-mode
             evil-ts-obj-drag-down
             evil-ts-obj-drag-up
             evil-ts-obj-swap-dwim-down
             evil-ts-obj-swap-dwim-up
             evil-ts-obj-extract-down-dwim
             evil-ts-obj-extract-up-dwim
             evil-ts-obj-inject-down-dwim
             evil-ts-obj-inject-up-dwim
             evil-ts-obj-raise-dwim
             evil-ts-obj-clone-after-dwim
             evil-ts-obj-clone-before-dwim
             evil-ts-obj-slurp
             evil-ts-obj-barf)
  :hook (((python-base-mode sh-mode bash-ts-mode
           c-mode c-ts-mode c++-mode c++-ts-mode
           rust-mode rust-ts-mode nix-mode nix-ts-mode
           yaml-mode yaml-ts-mode)
          . ar/evil-ts-obj-maybe-enable)))

(ar/define-large-file-guard evil-ts-obj-mode)

(with-eval-after-load 'transient
  (with-no-warnings
    (defun ar/ast-refactor-title ()
      "Return the titled heading for the AST refactor transient."
      (concat
       (if (fboundp 'nerd-icons-codicon)
           (nerd-icons-codicon "nf-cod-symbol_structure" :face 'transient-heading :v-adjust 0.02)
         "")
       (propertize " AST Refactor" 'face 'transient-heading)))

    (transient-define-prefix ar/ast-refactor-transient ()
      "AST Structural Refactoring"
      [:description ar/ast-refactor-title
                    ["Drag & Swap"
                     ("j" "Drag Down" evil-ts-obj-drag-down :transient t)
                     ("k" "Drag Up" evil-ts-obj-drag-up :transient t)
                     ("J" "Swap Down" evil-ts-obj-swap-dwim-down :transient t)
                     ("K" "Swap Up" evil-ts-obj-swap-dwim-up :transient t)]
                    ["Extract & Inject"
                     ("l" "Extract Out" evil-ts-obj-extract-down-dwim :transient t)
                     ("h" "Extract In" evil-ts-obj-extract-up-dwim :transient t)
                     ("s" "Inject Down" evil-ts-obj-inject-down-dwim :transient t)
                     ("S" "Inject Up" evil-ts-obj-inject-up-dwim :transient t)]
                    ["Mutate"
                     ("r" "Raise" evil-ts-obj-raise-dwim :transient t)
                     ("c" "Clone After" evil-ts-obj-clone-after-dwim :transient t)
                     ("C" "Clone Before" evil-ts-obj-clone-before-dwim :transient t)
                     (">" "Slurp" evil-ts-obj-slurp :transient t)
                     ("<" "Barf" evil-ts-obj-barf :transient t)
                     ("<escape>" "" transient-quit-one :format " ")]])

    (ar/global-leader
      "c s" '(ar/ast-refactor-transient :wk "Structure refactor"))))

(defun ar/treesit-goto-next-thing (thing)
  "Jump to the start of the next tree-sitter THING after point."
  (require 'treesit)
  (when (treesit-parser-list)
    (when-let* ((node (treesit-thing-next (min (point-max) (1+ (point))) thing)))
      (goto-char (treesit-node-start node)))))

(defun ar/treesit-goto-prev-thing (thing)
  "Jump to the start of the previous tree-sitter THING before point."
  (require 'treesit)
  (when (treesit-parser-list)
    (when-let* ((node (treesit-thing-prev (max (point-min) (1- (point))) thing)))
      (goto-char (treesit-node-start node)))))

(general-define-key
 :states '(normal visual motion)
 "]s" (lambda () (interactive) (ar/treesit-goto-next-thing 'sentence))
 "[s" (lambda () (interactive) (ar/treesit-goto-prev-thing 'sentence))
 "]x" (lambda () (interactive) (ar/treesit-goto-next-thing 'sexp))
 "[x" (lambda () (interactive) (ar/treesit-goto-prev-thing 'sexp)))

(use-package expreg
  :if (treesit-available-p)
  :defer t
  :commands (expreg-expand expreg-contract)
  :config
  (setq expreg-restore-point-on-quit t)
  (defvar-keymap expreg-repeat-map
    :doc "Keymap for repeating expreg commands."
    "+" #'expreg-expand
    "=" #'expreg-expand
    "-" #'expreg-contract
    "_" #'expreg-contract)
  (put 'expreg-expand 'repeat-map 'expreg-repeat-map)
  (put 'expreg-contract 'repeat-map 'expreg-repeat-map))

(general-define-key :states 'visual "v" #'expreg-expand)

(general-define-key
 :states '(normal visual motion)
 "M-=" #'expreg-expand
 "C-M-+" #'expreg-expand
 "C-M--" #'expreg-contract)

(use-package ws-butler
  :defer t
  :hook (prog-mode . ws-butler-mode))

(use-package avy
  :defer t
  :commands (avy-goto-char-2
             avy-goto-line
             avy-goto-word-1
             avy-goto-symbol-1
             avy-goto-char-timer
             avy-isearch
             avy-move-line
             avy-copy-line
             avy-kill-region
             avy-transpose-lines-in-region
             avy-move-region
             avy-copy-region
             avy-kill-ring-save-region
             avy-pop-mark)
  :bind (:map isearch-mode-map
              ("M-j" . avy-isearch))
  :custom
  (avy-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (avy-style 'at-full)
  (avy-background t)
  (avy-all-windows nil)
  (avy-all-windows-alt t)
  (avy-single-candidate-jump nil)
  (avy-orders-alist '((avy-goto-char . avy-order-closest)
                      (avy-goto-word-0 . avy-order-closest)
                      (avy-goto-word-1 . avy-order-closest)))
  (avy-timeout-seconds 0.3)
  :config
  (set-face-attribute 'avy-lead-face-0 nil
                      :background ar/color-base0D :foreground ar/color-base00 :weight 'bold)
  (set-face-attribute 'avy-lead-face-1 nil
                      :background ar/color-base09 :foreground ar/color-base00 :weight 'bold)
  (set-face-attribute 'avy-lead-face-2 nil
                      :background ar/color-base0B :foreground ar/color-base00 :weight 'bold)
  (set-face-attribute 'avy-lead-face nil
                      :background ar/color-base0E :foreground ar/color-base00 :weight 'bold))

(use-package evil-easymotion
  :after evil
  :demand t
  :config
  (evil-define-motion ar/evil-avy-goto-char-2 ()
    "Jump to 2-char target."
    :type exclusive :jump t
    (call-interactively #'avy-goto-char-2))
  (evil-define-motion ar/evil-avy-goto-line ()
    "Jump to visible line."
    :type line :jump t
    (call-interactively #'avy-goto-line))
  (evil-define-motion ar/evil-avy-goto-char-timer ()
    "Jump to string target via timer."
    :type exclusive :jump t
    (call-interactively #'avy-goto-char-timer))
  (evilem-default-keybindings "gs")
  (define-key evilem-map "s" #'ar/evil-avy-goto-char-2)
  (define-key evilem-map "l" #'ar/evil-avy-goto-line)
  (define-key evilem-map (kbd "SPC") #'ar/evil-avy-goto-char-timer))

(use-package evil-snipe
  :after evil
  :custom
  (evil-snipe-enable-highlight t)
  (evil-snipe-enable-incremental-highlight t)
  (evil-snipe-scope 'whole-visible)
  (evil-snipe-smart-case t)
  (evil-snipe-show-prompt nil)
  (evil-snipe-auto-scroll t)
  (evil-snipe-spillover-scope 'whole-buffer)
  (evil-snipe-tab-increment t)
  :config
  (set-face-attribute 'evil-snipe-first-match-face nil
                      :foreground ar/color-base0D :underline t)
  (set-face-attribute 'evil-snipe-matches-face nil
                      :foreground ar/color-base0E :underline t)
  (dolist (mode '(dirvish-directory-view-mode
                  dirvish-mode
                  git-timemachine-mode
                  eshell-mode
                  ghostel-mode
                  term-mode
                  compilation-mode
                  grep-mode
                  occur-mode
                  flymake-diagnostics-buffer-mode
                  xref--xref-buffer-mode
                  embark-collect-mode
                  help-mode
                  helpful-mode
                  Info-mode
                  woman-mode
                  eww-mode
                  Custom-mode
                  ediff-mode
                  profiler-report-mode
                  messages-buffer-mode
                  backtrace-mode))
    (add-to-list 'evil-snipe-disabled-modes mode))
  (push '(?\[ "[[{(<]") evil-snipe-aliases)
  (push '(?\] "[]})>]") evil-snipe-aliases)
  (push '(?\" "[\"'`´]") evil-snipe-aliases)
  (evil-snipe-mode 1)
  (evil-snipe-override-mode 1)
  (with-eval-after-load 'evil-easymotion
    (define-key evil-snipe-parent-transient-map "g" evilem-map)))

(use-package link-hint
  :commands (link-hint-open-link
             link-hint-copy-link
             link-hint-open-multiple-links
             link-hint-copy-all-links
             link-hint-open-link-at-point
             link-hint-copy-link-at-point)
  :custom
  (link-hint-action-fallback-commands
   (list :open (lambda ()
                 (condition-case _
                     (progn (embark-dwim) t)
                   (error nil))))))

(use-package anzu
  :demand t
  :bind (([remap query-replace] . anzu-query-replace)
         ([remap query-replace-regexp] . anzu-query-replace-regexp)
         :map isearch-mode-map
         ([remap isearch-query-replace] . anzu-isearch-query-replace)
         ([remap isearch-query-replace-regexp] . anzu-isearch-query-replace-regexp))
  :custom
  (anzu-mode-lighter "")
  (anzu-deactivate-region t)
  (anzu-search-threshold 1000)
  (anzu-replace-threshold 50)
  (anzu-replace-to-string-separator " → ")
  (anzu-cons-mode-line-p nil)
  :config
  (global-anzu-mode 1))

(use-package evil-anzu
  :after (evil anzu))

(use-package iedit
  :commands (iedit-mode
             iedit-rectangle-mode)
  :custom
  (iedit-toggle-key-default nil)
  (iedit-auto-narrow nil)
  (iedit-occurrence-context-lines 1))

(use-package evil-multiedit
  :after evil
  :defer t
  :commands (evil-multiedit-match-symbol-and-next
             evil-multiedit-match-symbol-and-prev
             evil-multiedit-match-all
             evil-multiedit-abort
             evil-multiedit-toggle-or-restrict-region)
  :config
  (set-face-attribute 'iedit-occurrence nil
                      :background ar/color-base0E :foreground ar/color-base00)
  (evil-ex-define-cmd "ie[dit]" #'evil-multiedit-ex-match))

(general-define-key
 :states '(normal visual)
 "M-d" #'evil-multiedit-match-symbol-and-next
 "M-D" #'evil-multiedit-match-all)

(general-define-key
 :states 'visual
 "C-S-<down>" #'evil-multiedit-match-symbol-and-next
 "C-S-<up>"   #'evil-multiedit-match-symbol-and-prev)

(ar/global-leader
  "c v"   '(:ignore t :wk "multi-cursor")
  "c v v" '(evil-multiedit-match-symbol-and-next :wk "Make cursor here")
  "c v a" '(evil-multiedit-match-all :wk "Make all cursors")
  "c v q" '(evil-multiedit-abort :wk "Undo all cursors")
  "c v r" '(evil-multiedit-toggle-or-restrict-region :wk "Restrict region")
  "c v I" '(evil-multiedit-match-symbol-and-prev :wk "Match prev symbol")
  "c v A" '(evil-multiedit-match-symbol-and-next :wk "Match next symbol"))

;; Enchant-based JIT spell checking (jinx-mod.so prebuilt by Nix).
(use-package jinx
  :defer t
  :init
  (defvar ar/jinx-disabled-modes
    '(prog-mode
      conf-mode
      emacs-lisp-mode
      dired-mode
      ibuffer-mode
      treemacs-mode
      magit-status-mode
      magit-log-mode
      magit-diff-mode
      magit-branch-mode
      org-agenda-mode
      org-src-mode
      which-key-mode
      help-mode
      Info-mode
      embark-collect-mode
      ghostel-mode
      term-mode)
    "Modes in which Jinx should not activate.")
  (defvar ar/jinx-personal-words
    "emacs elisp use-package org-mode prog-mode conf-mode text-mode
lsp flymake minibuffer config corfu vertico orderless consult embark
denote treemacs dirvish magit evil avy anzu jinx persp nixos nixpkgs
tokyo night jetbrainsmono nerd font pgtk wayland ui
tramp ssh json yaml toml dap ast"
    "Personal vocabulary injected as `jinx-local-words' in prose buffers.")
  (defvar ar/jinx-module-ok 'unknown
    "Whether jinx's native module loaded successfully.")
  (defun ar/jinx-mode-maybe ()
    "Enable `jinx-mode' once its native module works and the mode is allowed."
    (unless (apply #'derived-mode-p ar/jinx-disabled-modes)
      (cond
       ((eq ar/jinx-module-ok 'unknown)
        (setq ar/jinx-module-ok
              (condition-case nil
                  (progn (jinx-mode 1) t)
                (error nil))))
       ((eq ar/jinx-module-ok t)
        (jinx-mode 1)))))
  (add-hook 'text-mode-hook #'ar/jinx-mode-maybe)
  (defvar jinx-dir-local-words)
  (defun ar/jinx-personal-words-h ()
    "Merge personal vocabulary into `jinx-dir-local-words'."
    (setq-local jinx-dir-local-words
                (if (and (boundp 'jinx-dir-local-words)
                         (stringp jinx-dir-local-words)
                         (not (string-empty-p jinx-dir-local-words)))
                    (concat jinx-dir-local-words " " ar/jinx-personal-words)
                  ar/jinx-personal-words)))
  (add-hook 'text-mode-hook #'ar/jinx-personal-words-h)
  :custom
  (jinx-languages "en_US")
  :config
  (setq jinx-exclude-regexps
        `((emacs-lisp-mode "Package-Requires:.*$")
          (org-mode ,(rx "\\" (+ alpha)))
          (LaTeX-mode ,(rx "\\" (+ alpha)))
          (t "[A-Z]+\\>"
             "-+\\>"
             "\\w*?[0-9]\\w*\\>"
             "[a-z]+://\\S-+"
             "<?[-+_.~a-zA-Z][-+_.~:a-zA-Z0-9]*@[-.a-zA-Z0-9]+>?"
             "\\(?:Local Variables\\|End\\):\\s-*$"
             "jinx-\\(?:languages\\|local-words\\):\\s-+.*$"
             "[/~][a-zA-Z0-9._/-]+")))
  (setf (alist-get 'org-mode jinx-exclude-faces)
        (append (alist-get 'org-mode jinx-exclude-faces)
                '(org-level-1 org-level-2 org-level-3 org-level-4
                              org-level-5 org-level-6 org-level-7 org-level-8
                              org-document-title org-document-info org-priority))))

(ar/define-large-file-guard jinx-mode)

(use-package helpful
  :commands (helpful-callable
             helpful-variable
             helpful-key
             helpful-command
             helpful-at-point
             helpful-function
             helpful-symbol)
  :bind
  ([remap describe-command] . helpful-command)
  ([remap describe-function] . helpful-callable)
  ([remap describe-key] . helpful-key)
  ([remap describe-symbol] . helpful-symbol)
  ([remap describe-variable] . helpful-variable)
  :custom
  (helpful-max-buffers 7)
  (apropos-do-all t))

;; Personal snippets live in writable XDG data home; doom-snippets is Nix-managed.
(defvar ar/snippets-directory
  (file-name-as-directory
   (let ((xdg-data (getenv "XDG_DATA_HOME")))
     (if (and xdg-data (not (string-empty-p xdg-data)))
         (expand-file-name "emacs/snippets/" xdg-data)
       ar/nix-snippets-dir)))
  "Directory for writable personal yasnippet snippets.")

(unless (file-directory-p ar/snippets-directory)
  (make-directory ar/snippets-directory t))

(use-package yasnippet
  :defer t
  :hook ((prog-mode text-mode conf-mode comint-mode) . yas-minor-mode)
  :custom
  (yas-also-auto-indent-first-line t)
  (yas-also-indent-empty-lines t)
  (yas-snippet-revival nil)
  (yas-wrap-around-region nil)
  :config
  (add-to-list 'yas-snippet-dirs ar/snippets-directory)
  (defun ar/yas-reload-snippets-on-save ()
    "Reload all snippets if a snippet file is being saved."
    (when-let* ((file (buffer-file-name)))
      (when (string-prefix-p ar/snippets-directory file)
        (yas-reload-all)
        (message "Yasnippet collection reloaded."))))
  (add-hook 'after-save-hook #'ar/yas-reload-snippets-on-save))

(with-eval-after-load 'yasnippet
  (when (locate-library "doom-snippets")
    (require 'doom-snippets nil t))
  (yas-reload-all))

(use-package auto-yasnippet
  :defer t
  :commands (aya-create aya-expand aya-open-line))

(use-package visual-wrap
  :defer t
  :hook (visual-line-mode . visual-wrap-prefix-mode))

(use-package visual-fill-column
  :defer t
  :hook (visual-line-mode . visual-fill-column-mode)
  :custom
  (visual-fill-column-width 100)
  (visual-fill-column-center-text t))

(provide 'editor-config)
;;; editor-config.el ends here
