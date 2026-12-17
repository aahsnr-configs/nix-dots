;;; tools-config.el --- Jupyter, evaluation, lookup, gptel companions -*- lexical-binding: t; -*-

;;; Commentary:

;; Notebooks (ein + emacs-jupyter with Nix-prebuilt zmq), code evaluation
;; (quickrun), jump-to-definition fallback (dumb-jump), and gptel companion
;; extensions (gptel-quick, gptel-magit, ob-gptel).

;;; Code:

(require 'macros-config)

(declare-function jupyter-run-repl "jupyter-repl"
                  (kernel-name &optional repl-name associate-buffer client-class display))
(declare-function jupyter-connect-repl "jupyter-repl"
                  (file &optional repl-name associate-buffer client-class display))
(declare-function jupyter-server-list-kernels "jupyter-server" (server))
(declare-function jupyter-repl-associate-buffer "jupyter-repl" (client))
(declare-function gptel-magit-install "gptel-magit")
(defvar savehist-additional-variables)

;; ein: Jupyter notebooks inside Emacs.
(use-package ein
  :defer t
  :commands (ein:run ein:login ein:run-remote ein:stop
             ein:notebooklist-open)
  :custom
  (ein:output-area-inlined-images t))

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
