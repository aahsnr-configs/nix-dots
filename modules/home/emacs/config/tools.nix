{...}: ''
  ;;; tools-config.el --- Jupyter, evaluation, lookup, gptel companions, pdf tooling -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Notebooks (ein + emacs-jupyter with Nix-prebuilt zmq), code evaluation
  ;; (quickrun + eros), jump-to-definition fallback (dumb-jump), gptel
  ;; companion extensions (gptel-quick, gptel-magit, ob-gptel), and PDF
  ;; viewing (Nix-prebuilt pdf-tools + epdfinfo).

  ;;; Code:

  (require 'ar-macros)
  (eval-when-compile (require 'evil))

  (declare-function pdf-view-next-line-or-next-page "pdf-view")
  (declare-function pdf-view-previous-line-or-previous-page "pdf-view")
  (declare-function pdf-view-next-page "pdf-view")
  (declare-function pdf-view-previous-page "pdf-view")
  (declare-function pdf-view-scroll-up-or-next-page "pdf-view")
  (declare-function pdf-view-scroll-down-or-previous-page "pdf-view")
  (declare-function jupyter-run-repl "jupyter-repl"
                    (kernel-name &optional repl-name associate-buffer client-class display))
  (declare-function jupyter-connect-repl "jupyter-repl"
                    (file &optional repl-name associate-buffer client-class display))
  (declare-function jupyter-server-list-kernels "jupyter-server" (server))
  (declare-function jupyter-repl-associate-buffer "jupyter-repl" (client))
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

  (autoload #'org-babel-jupyter-scratch-buffer "ob-jupyter" nil t)
  (autoload #'jupyter-org-toggle-request-queuing "jupyter-org-client" nil t)

  (with-eval-after-load 'jupyter-server
    (with-eval-after-load 'savehist
      (add-to-list 'savehist-additional-variables
                   'jupyter-server-kernel-names)))

  ;; eval: quickrun + eros inline overlays.
  (use-package quickrun
    :defer t
    :commands (quickrun quickrun-region quickrun-replace-region
                        quickrun-compile-only quickrun-shell)
    :custom
    (quickrun-focus-p nil))

  (use-package eros
    :hook (emacs-lisp-mode . eros-mode)
    :custom
    (eros-eval-result-prefix "⟹ "))

  (ar/global-leader
    "o r" '(quickrun :wk "Run code (quickrun)")
    "o R" '(quickrun-region :wk "Run region"))

  ;; lookup: dumb-jump ripgrep fallback for xref.
  (use-package dumb-jump
    :defer t
    :commands (dumb-jump-xref-activate
               dumb-jump-go-prefer-external)
    :init
    (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
    :custom
    (dumb-jump-prefer-searcher 'rg)
    (dumb-jump-force-searcher 'rg))

  (use-package request
    :defer t)

  (ar/global-leader
    "c g x" '(dumb-jump-go-prefer-external :wk "Definition (external)"))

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

  ;; pdf-tools: epdfinfo is prebuilt by Nix (never compile at runtime).
  (use-package pdf-tools
    :defer t
    :commands (pdf-tools-install pdf-tools-install-noverify))

  (use-package pdf-view
    :defer t
    :mode ("\\.pdf\\'" . pdf-view-mode)
    :magic ("%PDF" . pdf-view-mode)
    :custom
    (pdf-view-display-size 'fit-page)
    (pdf-view-use-scaling t)
    (pdf-view-use-imagemagick nil)
    (pdf-annot-activate-created-annotations t)
    :config
    (require 'pdf-info)
    (when (and (boundp 'pdf-info-epdfinfo-program)
               (file-exists-p pdf-info-epdfinfo-program))
      (pdf-tools-install-noverify))
    (evil-define-key 'normal pdf-view-mode-map
      "j" #'pdf-view-next-line-or-next-page
      "k" #'pdf-view-previous-line-or-previous-page
      "l" #'pdf-view-next-page
      "h" #'pdf-view-previous-page
      "/" #'isearch-forward
      "d" #'pdf-view-scroll-up-or-next-page
      "u" #'pdf-view-scroll-down-or-previous-page))

  (use-package saveplace-pdf-view
    :after pdf-view)

  (use-package org-pdftools
    :after org
    :commands (org-pdftools-get-link org-pdftools-open))

  (provide 'tools-config)
  ;;; tools-config.el ends here
''
