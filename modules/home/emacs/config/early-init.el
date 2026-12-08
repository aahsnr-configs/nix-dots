;;; early-init.el --- Pre-startup GC, process-I/O, XDG state and frame tuning -*- lexical-binding: t; -*-

;;; Commentary:

;; Managed declaratively by Home Manager (modules/home/emacs/config/early-init.el).
;; Loaded by Emacs before init.el and before the first frame.
;; NixOS site-start.el is deliberately preserved so Nix-managed packages and
;; tree-sitter grammars remain on `load-path' and `treesit-extra-load-path'.

;;; Code:

;; Load Nix-generated Stylix palette and XDG fallback paths (`ar-nix-env.el').
;; Loaded relative to this file because `site-start.el' has not added Nix
;; site-lisp packages to `load-path' yet during early-init.
(defvar ar/nix-emacs-repo-dir)
(defvar ar/nix-xdg-config-dir)
(defvar ar/nix-etc-dir)
(defvar ar/nix-var-dir)
(defvar ar/nix-eln-cache-dir)

(let ((env-file (and (or load-file-name buffer-file-name)
                     (expand-file-name "ar-nix-env"
                                       (file-name-directory
                                        (or load-file-name buffer-file-name))))))
  (if (and env-file (file-readable-p (concat env-file ".el")))
      (load env-file nil 'nomessage)
    (require 'ar-nix-env)))

;; GC deferral: on Emacs IGC (MPS incremental/generational GC, `(featurep 'mps)`),
;; `gc-cons-threshold' and `gc-cons-percentage' have no effect and `gcmh' is not used.
;; Keep startup deferral only as a fallback when running a non-IGC Emacs build.
(unless (featurep 'mps)
  (setopt gc-cons-threshold (if noninteractive (* 256 1024 1024) most-positive-fixnum)
          gc-cons-percentage 1.0))

;; Process I/O and load discipline: 4 MiB keeps JSON-RPC/ripgrep off the main thread.
(setopt read-process-output-max (* 4 1024 1024)
        load-prefer-newer t)

;; Nix manages all packages declaratively; skip package.el and site default.el startup activation.
(defvar native-comp-async-report-warnings-errors)
(setq package-enable-at-startup nil
      inhibit-default-init t
      native-comp-async-report-warnings-errors 'silent)

;; Match the compile-time LSP_USE_PLISTS="true" set in programs.emacs.overrides.
(setenv "LSP_USE_PLISTS" "true")

;; XDG-compliant directory split (immutable Nix store config vs. writable state):
;; - `ar/config-dir': editable NixOS module directory (fallback: XDG emacs config dir)
;; - `ar/etc-dir':    writable user data (custom.el, abbrev_defs)
;; - `ar/var-dir':    writable runtime state (histories, caches, org-persist, persp)
;; - `eln-cache':     XDG cache dir via `startup-redirect-eln-cache'
(defvar ar/config-dir
  (file-name-as-directory
   (cond
    ((file-directory-p ar/nix-emacs-repo-dir) ar/nix-emacs-repo-dir)
    ((let ((xdg-cfg (getenv "XDG_CONFIG_HOME")))
       (and xdg-cfg (not (string-empty-p xdg-cfg))))
     (expand-file-name "emacs/" (getenv "XDG_CONFIG_HOME")))
    (t ar/nix-xdg-config-dir)))
  "Configuration root opened by config-jump commands.")

(defvar ar/etc-dir
  (file-name-as-directory
   (let ((xdg-data (getenv "XDG_DATA_HOME")))
     (if (and xdg-data (not (string-empty-p xdg-data)))
         (expand-file-name "emacs/etc/" xdg-data)
       ar/nix-etc-dir)))
  "Directory for writable user-edited Emacs configuration files.")

(defvar ar/var-dir
  (file-name-as-directory
   (let ((xdg-state (getenv "XDG_STATE_HOME")))
     (if (and xdg-state (not (string-empty-p xdg-state)))
         (expand-file-name "emacs/" xdg-state)
       ar/nix-var-dir)))
  "Directory for writable machine-generated Emacs runtime state.")

(defvar ar/eln-cache-dir
  (file-name-as-directory
   (let ((xdg-cache (getenv "XDG_CACHE_HOME")))
     (if (and xdg-cache (not (string-empty-p xdg-cache)))
         (expand-file-name "emacs/eln-cache/" xdg-cache)
       ar/nix-eln-cache-dir)))
  "Directory for Emacs native-compilation cache.")

(setq user-emacs-directory ar/var-dir)

(defun ar/etc-file (name)
  "Expand NAME relative to `ar/etc-dir'."
  (expand-file-name name ar/etc-dir))

(defun ar/var-file (name)
  "Expand NAME relative to `ar/var-dir'."
  (expand-file-name name ar/var-dir))

;; Forward declarations so byte-compilation stays free of free-variable warnings.
(defvar tramp-backup-directory-alist)
(defvar tramp-auto-save-directory)
(defvar recentf-save-file)
(defvar savehist-file)
(defvar save-place-file)
(defvar bookmark-default-file)
(defvar tramp-persistency-file-name)
(defvar url-configuration-directory)
(defvar transient-history-file)
(defvar transient-values-file)
(defvar transient-levels-file)
(defvar nsm-settings-file)
(defvar eshell-directory-name)
(defvar abbrev-file-name)

(dolist (dir (list ar/etc-dir
                   ar/var-dir
                   (ar/var-file "backup/")
                   (ar/var-file "autosave/")
                   (ar/var-file "tramp-autosave/")
                   (ar/var-file "url/")
                   (ar/var-file "transient/")
                   (ar/var-file "eshell/")
                   (ar/var-file "org/")
                   (ar/var-file "persp/")
                   ar/eln-cache-dir))
  (make-directory dir t))

;; Redirect native-comp cache into XDG cache home (never into read-only ~/.config/emacs).
(when (and (fboundp 'startup-redirect-eln-cache) (native-comp-available-p))
  (startup-redirect-eln-cache
   (convert-standard-filename ar/eln-cache-dir)))

;; Writable custom-file in XDG data home.
(setopt custom-file (ar/etc-file "custom.el"))

;; Route all built-in state files into XDG state/data directories.
(setq backup-directory-alist `(("." . ,(ar/var-file "backup")))
      tramp-backup-directory-alist backup-directory-alist
      auto-save-list-file-prefix (ar/var-file "autosave/")
      tramp-auto-save-directory (ar/var-file "tramp-autosave/")
      recentf-save-file (ar/var-file "recentf-save.el")
      savehist-file (ar/var-file "savehist.el")
      save-place-file (ar/var-file "places")
      bookmark-default-file (ar/var-file "bookmarks")
      tramp-persistency-file-name (ar/var-file "tramp")
      url-configuration-directory (ar/var-file "url/")
      transient-history-file (ar/var-file "transient/history.el")
      transient-values-file (ar/var-file "transient/values.el")
      transient-levels-file (ar/var-file "transient/levels.el")
      nsm-settings-file (ar/var-file "network-security.data")
      eshell-directory-name (ar/var-file "eshell/")
      abbrev-file-name (ar/etc-file "abbrev_defs"))

;; Quiet noisy non-actionable warnings; preserve NixOS `site-run-file'.
(setq warning-suppress-types '((org-element) (comp)))

;; Defer file-name handlers (Tramp, epa, jka-compr) during interactive startup.
(defvar ar/startup-file-name-handler-alist file-name-handler-alist
  "Original `file-name-handler-alist', captured before startup deferral.")

(defun ar/startup-restore-file-name-handlers ()
  "Restore `file-name-handler-alist' (and legacy GC thresholds if non-IGC)."
  (setq file-name-handler-alist
        (delete-dups (append file-name-handler-alist
                             ar/startup-file-name-handler-alist)))
  (unless (featurep 'mps)
    (setq gc-cons-threshold (* 64 1024 1024)
          gc-cons-percentage 0.1)))

(unless noninteractive
  (setq file-name-handler-alist nil)
  (add-hook 'emacs-startup-hook #'ar/startup-restore-file-name-handlers 101))

;; Display-only startup tuning and frame chrome removal before first frame.
(unless noninteractive
  (setq redisplay-skip-fontification-on-input t
        fast-but-imprecise-scrolling t
        inhibit-compacting-font-caches t
        frame-inhibit-implied-resize t
        frame-resize-pixelwise t
        inhibit-startup-screen t
        inhibit-startup-buffer-menu t
        initial-scratch-message nil)
  (push '(menu-bar-lines . 0) default-frame-alist)
  (push '(tool-bar-lines . 0) default-frame-alist)
  (push '(vertical-scroll-bars . nil) default-frame-alist)
  (push '(internal-border-width . 1) default-frame-alist))

(provide 'early-init)
;;; early-init.el ends here
