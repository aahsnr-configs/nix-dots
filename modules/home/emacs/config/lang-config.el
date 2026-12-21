;;; lang-config.el --- Language stacks: data, elisp, json, latex, markdown, nix, python, qt, sh, web, yaml -*- lexical-binding: t; -*-

;;; Commentary:

;; Per-language major modes and tooling.  Tree-sitter remapping is owned by
;; dev-config (`treesit-enabled-modes t') and LSP auto-start by `eglot'.

;;; Code:

(defvar json-ts-mode-map)
(defvar python-shell-virtualenv-root)
(declare-function LaTeX-math-mode "latex")
(declare-function TeX-fold-mode "tex-fold")

;; data
(use-package csv-mode
  :defer t
  :mode ("\\.[Cc][Ss][Vv]\\'" . csv-mode)
  :custom
  (csv-separators '("," ";" "\t")))

;; emacs-lisp
(use-package elisp-mode
  :defer t
  :bind (:map emacs-lisp-mode-map
         ("C-c e" . pp-macroexpand-last-sexp))
  :custom
  (lisp-indent-offset nil)
  (elisp-fontify-semantically t))

;; json
(use-package json-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode ("\\.json\\'" . json-ts-mode)
  :bind (:map json-ts-mode-map
         ("C-c C-p" . json-ts-jq-path-at-point))
  :custom
  (json-ts-indent-offset 2))

;; latex (AUCTeX registers `.tex' -> `LaTeX-mode' via `tex-site')
(use-package tex
  :defer t
  :init
  (require 'tex-site nil t)
  :custom
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-save-query nil)
  (TeX-source-correlate-mode t)
  (TeX-source-correlate-start-server nil)
  (TeX-PDF-mode t)
  (TeX-view-program-list
   '(("Zathura"
      ("zathura %o"
       (mode-io-correlate
        " --synctex-forward %n:0:\"%b\" -x \"emacsclient --no-wait +%{line} '%{input}'\""))
      "zathura")))
  (TeX-view-program-selection '((output-pdf "Zathura")))
  (reftex-plug-into-AUCTeX t)
  :config
  (add-hook 'LaTeX-mode-hook #'LaTeX-math-mode)
  (add-hook 'LaTeX-mode-hook #'reftex-mode)
  (add-hook 'LaTeX-mode-hook #'TeX-fold-mode))

(use-package auctex-cont-latexmk
  :after tex
  :commands (auctex-cont-latexmk-mode)
  :hook (LaTeX-mode . auctex-cont-latexmk-mode))

(use-package cdlatex
  :defer t
  :commands (cdlatex-mode turn-on-cdlatex)
  :hook (LaTeX-mode . turn-on-cdlatex))

(use-package evil-tex
  :after (evil tex)
  :commands (evil-tex-mode)
  :hook (LaTeX-mode . evil-tex-mode))

;; markdown (built-in Emacs 32 `markdown-ts-mode' + `markdown-ts-mode-x')
(use-package markdown-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode (("\\.markdown\\'" . markdown-ts-mode)
         ("\\.md\\'" . markdown-ts-mode))
  :custom
  (markdown-ts-fontify-code-blocks-natively t))

(use-package markdown-ts-mode-x
  :if (treesit-available-p)
  :after markdown-ts-mode
  :commands (markdown-ts-toc-generate))

;; nix (matches nix-dots's alejandra formatter; `nixd' provides NixOS options via Eglot)
(use-package nix-mode
  :defer t)

(use-package nix-format
  :defer t
  :custom
  (nix-nixfmt-bin "alejandra")
  (nix-nixfmt-args '("--quiet" "-")))

(use-package nix-update
  :defer t
  :commands (nix-update-fetch))

(use-package nix-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode ("\\.nix\\'" . nix-ts-mode))

;; python
(use-package pip-requirements
  :defer t
  :mode ("/requirements\\(\\.\\(in\\|txt\\)\\)?\\'" . pip-requirements-mode))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/python-detect-project-venv ()
  "Configure buffer-local virtualenv paths for a local `.venv' without `.envrc'."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (not (locate-dominating-file buffer-file-name ".envrc")))
    (when-let* ((root (locate-dominating-file buffer-file-name ".venv"))
                (venv (expand-file-name ".venv" root))
                (bin-dir (expand-file-name "bin" venv)))
      (when (file-directory-p bin-dir)
        (setq-local python-shell-virtualenv-root venv)
        (unless (member bin-dir exec-path)
          (setq-local exec-path (cons bin-dir exec-path))
          (setq-local process-environment
                      (cons (concat "VIRTUAL_ENV=" venv)
                            (cons (concat "PATH=" bin-dir path-separator (getenv "PATH"))
                                  (seq-remove (lambda (e)
                                                (string-prefix-p "VIRTUAL_ENV=" e))
                                              process-environment)))))))))

(add-hook 'python-base-mode-hook #'ar/python-detect-project-venv)

(use-package python-pytest
  :defer t
  :commands (python-pytest
             python-pytest-file
             python-pytest-run-def-or-class-at-point)
  :custom
  (python-pytest-executable "pytest"))

;; qt / qml
(use-package qml-mode
  :defer t)

(use-package qt-pro-mode
  :defer t
  :mode ("\\.pro\\'" . qt-pro-mode)
  :mode ("\\.pri\\'" . qt-pro-mode))

(use-package qml-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode ("\\.qml\\'" . qml-ts-mode))

;; web
(use-package mhtml-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode ("\\.html?\\'" . mhtml-ts-mode)
  :custom
  (html-ts-indent-offset 2)
  (mhtml-ts-js-css-indent-offset 2))

(use-package emmet-mode
  :defer t
  :hook ((mhtml-ts-mode html-ts-mode html-mode css-ts-mode css-mode) . emmet-mode)
  :custom
  (emmet-move-cursor-between-quotes t))

(dolist (pair '(("\\.haml\\'" . haml-mode)
                ("\\.pug\\'" . pug-mode)
                ("\\.jade\\'" . pug-mode)
                ("\\.slim\\'" . slim-mode)
                ("\\.sass\\'" . sass-mode)
                ("\\.scss\\'" . scss-mode)
                ("\\.styl\\'" . stylus-mode)))
  (add-to-list 'auto-mode-alist pair))

(use-package haml-mode
  :defer t)

(use-package pug-mode
  :defer t)

(use-package slim-mode
  :defer t)

(use-package sass-mode
  :defer t)

(use-package stylus-mode
  :defer t)

(use-package sws-mode
  :defer t)

;; Kept lazy for manual use; `colorful-mode' handles automatic colorization.
(use-package rainbow-mode
  :defer t
  :commands (rainbow-mode))

;; yaml
(use-package yaml-ts-mode
  :if (treesit-available-p)
  :defer t
  :mode ("\\.ya?ml\\'" . yaml-ts-mode))

(provide 'lang-config)
;;; lang-config.el ends here
