{...}: ''
  ;;; lang-config.el --- Language stacks: data, elisp, json, latex, markdown, nix, python, qt, sh, web, yaml -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Per-language major modes and tooling.  Tree-sitter remapping is owned by
  ;; dev-config (`treesit-enabled-modes t') and LSP auto-start by `lsp-mode'.

  ;;; Code:

  (defvar json-mode-map)
  (declare-function LaTeX-math-mode "latex")
  (declare-function bash-completion-capf-nonexclusive "bash-completion")
  (declare-function pyvenv-activate "pyvenv")

  ;; data
  (use-package csv-mode
    :defer t
    :mode ("\\.[Cc][Ss][Vv]\\'" . csv-mode)
    :custom
    (csv-separators '("," ";" "\t")))

  ;; emacs-lisp
  (use-package elisp-mode
    :defer t
    :custom
    (lisp-indent-offset nil)
    :config
    (add-hook 'emacs-lisp-mode-hook #'highlight-quoted-mode))

  (use-package highlight-quoted
    :defer t)

  (use-package macrostep
    :defer t
    :commands (macrostep-expand macrostep-mode)
    :bind (:map emacs-lisp-mode-map
           ("C-c e" . macrostep-expand)))

  (use-package overseer
    :defer t
    :commands (overseer-test
               overseer-test-run-test
               overseer-test-this-buffer
               overseer-test-file
               overseer-help))

  (use-package elisp-def
    :defer t
    :hook ((emacs-lisp-mode ielm-mode) . elisp-def-mode))

  (use-package let-completion
    :defer t
    :hook ((emacs-lisp-mode lisp-interaction-mode) . let-completion-mode))

  (use-package package-lint-flymake
    :defer t
    :after flymake
    :hook (emacs-lisp-mode . package-lint-flymake-setup))

  (use-package buttercup
    :defer t
    :commands (buttercup-run-discover buttercup-run-at-point))

  ;; json
  (use-package json-mode
    :defer t
    :mode ("\\.json\\'" . json-mode)
    :custom
    (js-indent-level 2))

  (use-package json-snatcher
    :defer t
    :after json-mode
    :commands (jsons-print-path)
    :bind (:map json-mode-map
           ("C-c C-p" . jsons-print-path)))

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
    (TeX-view-program-selection '((output-pdf "PDF Tools")))
    (TeX-view-program-list '(("PDF Tools" TeX-pdf-tools-sync-view)))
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

  ;; markdown (`markdown-ts-mode' is built into Emacs 31.1)
  (use-package markdown-mode
    :defer t
    :mode (("\\.markdown\\'" . markdown-mode)
           ("\\.md\\'" . markdown-mode)
           ("README\\.md\\'" . gfm-mode))
    :custom
    (markdown-fontify-code-blocks-natively t)
    (markdown-header-scaling t)
    (markdown-enable-math t))

  (use-package markdown-toc
    :defer t
    :commands (markdown-toc-generate-toc markdown-toc-generate-or-refresh-toc))

  (use-package edit-indirect
    :defer t
    :after markdown-mode)

  (use-package evil-markdown
    :after (evil markdown-mode)
    :commands (evil-markdown-mode)
    :hook (markdown-mode . evil-markdown-mode))

  ;; nix (matches nix-dots's alejandra formatter)
  (use-package nix-mode
    :defer t
    :custom
    (nix-nixfmt-bin "alejandra"))

  (use-package nix-update
    :defer t
    :commands (nix-update-fetch))

  (use-package nixos-options
    :defer t
    :commands (nixos-options-get-documentation-for-option
               nixos-options-get-option-by-name))

  (use-package nix-ts-mode
    :if (treesit-available-p)
    :defer t
    :mode ("\\.nix\\'" . nix-ts-mode))

  ;; python
  (use-package pip-requirements
    :defer t
    :mode ("/requirements\\(\\.\\(in\\|txt\\)\\)?\\'" . pip-requirements-mode))

  (use-package pipenv
    :defer t
    :commands (pipenv-activate pipenv-deactivate pipenv-shell)
    :custom
    (pipenv-executable "pipenv"))

  (defun ar/pyvenv-activate-project-venv ()
    "Activate a project-local .venv when present."
    (when-let* ((root (when buffer-file-name (locate-dominating-file buffer-file-name ".venv")))
                (venv (expand-file-name ".venv" root)))
      (when (file-directory-p venv)
        (pyvenv-activate venv))))

  (use-package pyvenv
    :defer t
    :commands (pyvenv-activate pyvenv-deactivate pyvenv-workon)
    :hook (python-base-mode . ar/pyvenv-activate-project-venv))

  (use-package conda
    :defer t
    :commands (conda-env-activate conda-env-deactivate conda-env-list)
    :custom
    (conda-anaconda-home (expand-file-name "~/miniconda3")))

  (use-package python-pytest
    :defer t
    :commands (python-pytest python-pytest-file python-pytest-function)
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

  ;; sh
  (defun ar/sh-bash-completion-setup ()
    "Add the bash completion CAPF buffer-locally in shell buffers."
    (add-hook 'completion-at-point-functions
              #'bash-completion-capf-nonexclusive nil t))

  (use-package bash-completion
    :defer t
    :after sh-script
    :config
    (add-hook 'bash-ts-mode-hook #'ar/sh-bash-completion-setup)
    (add-hook 'sh-mode-hook #'ar/sh-bash-completion-setup))

  ;; web
  (use-package web-mode
    :defer t
    :mode ("\\.phtml\\'" "\\.tpl\\.php\\'" "\\.[gj]sp\\'" "\\.as[cp]x\\'"
           "\\.erb\\'" "\\.mustache\\'" "\\.handlebars\\'" "\\.hbs\\'"
           "\\.vue\\'" "\\.html?\\'")
    :custom
    (web-mode-markup-indent-offset 2)
    (web-mode-css-indent-offset 2)
    (web-mode-code-indent-offset 2)
    (web-mode-enable-auto-closing t)
    (web-mode-enable-auto-quoting t)
    (web-mode-enable-current-element-highlight t))

  (use-package emmet-mode
    :defer t
    :hook ((web-mode css-mode html-mode) . emmet-mode)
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

  (use-package rainbow-mode
    :defer t
    :hook ((css-mode scss-mode less-css-mode css-ts-mode html-mode web-mode)
           . rainbow-mode))

  ;; yaml
  (use-package yaml-mode
    :defer t
    :mode ("\\.ya?ml\\'" . yaml-mode))

  (provide 'lang-config)
  ;;; lang-config.el ends here
''
