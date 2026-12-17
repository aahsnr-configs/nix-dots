;;; tools-config.el --- Jupyter, evaluation, lookup, gptel companions -*- lexical-binding: t; -*-

;;; Commentary:

;; Notebooks (`code-cells' + `jupytext', `emacs-jupyter' with Nix-prebuilt zmq,
;; loopback `jupyter-html' Org viewer, and `emjupy'), code evaluation
;; (`quickrun'), jump-to-definition fallback (`dumb-jump'), and gptel companion
;; extensions (`gptel-quick', `gptel-magit', `ob-gptel').

;;; Code:

(require 'macros-config)

(declare-function ar/var-file "early-init" (name))
(declare-function code-cells--guess-mode "code-cells")
(declare-function code-cells-mode-maybe "code-cells")
(declare-function emjupy-open-this-notebook "emjupy-tramp-open" (&optional choose no-wait))
(declare-function jupyter-run-repl "jupyter-repl"
                  (kernel-name &optional repl-name associate-buffer client-class display))
(declare-function jupyter-connect-repl "jupyter-repl"
                  (file &optional repl-name associate-buffer client-class display))
(declare-function jupyter-server-list-kernels "jupyter-server" (server))
(declare-function jupyter-repl-associate-buffer "jupyter-repl" (client))
(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function gptel-magit-install "gptel-magit")
(defvar savehist-additional-variables)

;; code-cells: cell-oriented editing and Jupytext `.ipynb' conversion.
;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/code-cells-mode-maybe ()
  "Enable `code-cells-mode' if cell markers exist, skipping `emjupy' shadows."
  (unless (and buffer-file-name
               (string-prefix-p ".emjupy_"
                                (file-name-nondirectory buffer-file-name)))
    (code-cells-mode-maybe)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/code-cells-guess-mode ()
  "Guess `.ipynb' major mode, honoring Emacs 30+ `major-mode-remap'."
  (let ((mode (code-cells--guess-mode)))
    (if (fboundp 'major-mode-remap)
        (major-mode-remap mode)
      mode)))

(use-package code-cells
  :defer t
  :commands (code-cells-mode
             code-cells-write-ipynb
             code-cells-eval
             code-cells-eval-and-step
             code-cells-eval-above
             code-cells-eval-below
             code-cells-eval-whole-buffer
             code-cells-forward-cell
             code-cells-backward-cell
             code-cells-move-cell-up
             code-cells-move-cell-down
             code-cells-mark-cell
             code-cells-duplicate
             code-cells-comment-or-uncomment)
  :hook (python-base-mode . ar/code-cells-mode-maybe)
  :custom
  (code-cells-convert-ipynb-style
   '(("jupytext" "--to" "ipynb")
     ("jupytext" "--to" "auto:percent")
     ar/code-cells-guess-mode
     code-cells-convert-ipynb-hook)))

;; emjupy: single-buffer `.ipynb' client over Jupyter Server HTTP + WebSockets.
;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/emjupy-open-ipynb (&optional file choose)
  "Open FILE (or the current `.ipynb' buffer) in `emjupy' without `jupytext'.
With prefix argument CHOOSE, prompt for the Python environment."
  (interactive
   (list (unless (and buffer-file-name
                      (string-suffix-p ".ipynb" buffer-file-name t))
           (read-file-name
            "Open .ipynb in emjupy: " nil nil t nil
            (lambda (f)
              (or (file-directory-p f)
                  (string-suffix-p ".ipynb" f t)))))
         current-prefix-arg))
  (let* ((use-current (and (null file)
                           buffer-file-name
                           (string-suffix-p ".ipynb" buffer-file-name t)))
         (target (if use-current buffer-file-name (expand-file-name file))))
    (unless (and (stringp target)
                 (string-suffix-p ".ipynb" target t)
                 (not (file-directory-p target)))
      (user-error "Not an .ipynb file: %s" target))
    (require 'emjupy)
    (let* ((prev-buf (current-buffer))
           (existing (if use-current prev-buf (find-buffer-visiting target)))
           (created-new (null existing))
           (buf (or existing
                    (let ((auto-mode-alist nil))
                      (find-file-noselect target))))
           (discarded-code-cells nil)
           (succeeded nil))
      (unwind-protect
          (progn
            (when (and (not created-new)
                       (with-current-buffer buf
                         (and (buffer-modified-p)
                              (memq #'code-cells-write-ipynb write-file-functions))))
              (unless (y-or-n-p
                       "Unsaved code-cells edits (saving via jupytext strips outputs). Discard and open raw .ipynb in emjupy? ")
                (user-error "Aborted opening in emjupy"))
              (setq discarded-code-cells t))
            (unless (eq (current-buffer) buf)
              (switch-to-buffer buf))
            (when discarded-code-cells
              (set-buffer-modified-p nil))
            (emjupy-open-this-notebook choose t)
            (setq succeeded t))
        (unless succeeded
          (when (and discarded-code-cells (buffer-live-p buf))
            (with-current-buffer buf
              (set-buffer-modified-p t)))
          (when (and created-new (buffer-live-p buf))
            (when (and (buffer-live-p prev-buf) (not (eq prev-buf buf)))
              (switch-to-buffer prev-buf))
            (kill-buffer buf)))))))

(use-package emjupy
  :defer t
  :commands (emjupy-login
             emjupy-list-notebooks
             emjupy-open-this-notebook
             emjupy-server-dashboard
             emjupy-notebook-list
             emjupy-create-new-notebook
             emjupy-switch-notebook
             emjupy-status
             emjupy-version
             emjupy-lsp-diagnose
             emjupy-menu)
  :custom
  (emjupy-recovery-directory (ar/var-file "emjupy/recovery/"))
  (emjupy-environments-file (ar/var-file "emjupy/environments.eld"))
  (emjupy-figure-viewer 'window)
  (emjupy-figure-window-command '("jupyter-html-viewer" "%s"))
  (emjupy-figure-window-browsers
   '(("brave" "--app=%s")
     ("firefox" "--new-window" "%s")
     ("chromium" "--app=%s"))))

;; emacs-jupyter: kernel REPLs, evaluation, and Org Babel (Nix prebuilds emacs-zmq).
(use-package jupyter
  :defer t
  :commands (jupyter-run-repl
             jupyter-connect-repl
             jupyter-server-list-kernels
             jupyter-repl-associate-buffer
             jupyter-repl-pop-to-buffer
             jupyter-repl-scratch-buffer
             jupyter-repl-restart-kernel
             jupyter-repl-interrupt-kernel
             jupyter-eval-line-or-region
             jupyter-eval-string-command
             jupyter-eval-defun
             jupyter-eval-buffer
             jupyter-eval-remove-overlays
             jupyter-inspect-at-point)
  :custom
  (jupyter-eval-use-overlays t)
  (jupyter-repl-history-maximum-length 1000))

(autoload 'org-babel-jupyter-scratch-buffer "ob-jupyter" nil t)
(autoload 'jupyter-org-toggle-request-queuing "jupyter-org-client" nil t)
(autoload 'ar/jupyter-html-open-file "jupyter-html" nil t)
(autoload 'ar/jupyter-html-open-at-point "jupyter-html" nil t)
(autoload 'ar/jupyter-html-toggle-auto-open "jupyter-html" nil t)
(autoload 'ar/jupyter-html-stop-server "jupyter-html" nil t)
(autoload 'ar/jupyter-html-clean-cache "jupyter-html" nil t)
(autoload 'ar/jupyter-html-export-link "jupyter-html")

(with-eval-after-load 'org
  (org-link-set-parameters "jupyter-html"
                           :follow #'ar/jupyter-html-open-file
                           :export #'ar/jupyter-html-export-link))

(with-eval-after-load 'jupyter-org-client
  (require 'jupyter-html))

(with-eval-after-load 'jupyter-server
  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables
                 'jupyter-server-kernel-names)))

;; eval: quickrun.
(use-package quickrun
  :defer t
  :commands (quickrun quickrun-region quickrun-replace-region
                      quickrun-compile-only quickrun-shell)
  :custom
  (quickrun-focus-p nil))

(ar/global-leader
  "o r" '(quickrun :wk "Run code (quickrun)")
  "o R" '(quickrun-region :wk "Run region"))

;; lookup: dumb-jump ripgrep fallback for xref.
(use-package dumb-jump
  :defer t
  :commands (dumb-jump-xref-activate)
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  :custom
  (dumb-jump-prefer-searcher 'rg)
  (dumb-jump-force-searcher 'rg))

(use-package request
  :defer t)

(ar/global-leader
  "c g x" '(xref-find-definitions-other-window :wk "Definition (other window)"))

;; gptel companions (use the Gemini backend configured in llm-config).
(use-package gptel-quick
  :after gptel
  :commands (gptel-quick)
  :custom
  (gptel-quick-word-count 60))

;; Load gptel-magit immediately once both gptel and magit are active so its transient
;; menu bindings are installed without needing a manual autoload call first.
(use-package gptel-magit
  :after (gptel magit)
  :config
  (gptel-magit-install))

(use-package ob-gptel
  :after (gptel org)
  :commands (org-babel-execute:gptel))

(provide 'tools-config)
;;; tools-config.el ends here
