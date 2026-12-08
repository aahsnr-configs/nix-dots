;;; init.el --- Declarative module loader for NixOS Emacs IGC -*- lexical-binding: t; -*-

;;; Commentary:

;; Managed declaratively by Home Manager (modules/home/emacs/config/init.el).
;; All third-party packages and compiled config modules (`ar-emacs-config') are
;; provisioned on `load-path' by Nix via site-start.el.

;;; Code:

;; Suppress the initial echo-area message (must be a literal username in init.el).
(unless noninteractive
  (setq inhibit-startup-echo-area-message "ahsan"))

;; Load writable user customizations immediately (including in batch runs).
(load custom-file 'noerror 'nomessage)

;; Activate Nix-provisioned ELPA package autoloads from `package-directory-list'
;; (purely local, zero network access; works in both interactive and `--batch' runs).
(require 'package)
(setq package-archives nil)
(package-activate-all)

;; Keep built-in `use-package' purely declarative: Nix owns installation.
(require 'use-package)
(setopt use-package-always-ensure nil
        use-package-expand-minimally t
        use-package-enable-imenu-support t)

;; Module load order is load-bearing:
;; core-config -> editor-config (leaders) -> ui/completion/org/dev/tools/lang/vc -> llm -> keybinds.
(defvar ar-modules
  '(core-config
    editor-config
    ui-config
    completion-config
    org-config
    dev-config
    tools-config
    lang-config
    vc-projects-config
    llm-config
    keybinds-config)
  "Ordered config features loaded from Nix-compiled `ar-emacs-config'.")

(dolist (mod ar-modules)
  (require mod))

(provide 'init)
;;; init.el ends here
