;;; macros-config.el --- Shared compile-time macros and leader definers -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure, side-effect-free macros shared across all byte-compiled `ar-emacs-config'
;; modules (`ar/define-large-file-guard', `with-eval-after-load-all',
;; `ar/global-leader', and `ar/local-leader').

;;; Code:

(require 'general)

(defmacro ar/define-large-file-guard (mode)
  "Advise minor-mode command MODE to refuse activation in huge buffers.
A negative or zero prefix argument bypasses the guard so the mode can
still be toggled deliberately."
  `(progn
     (declare-function too-long-file-p "core-config")
     (define-advice ,mode (:before-while (&optional arg) guard-large-files)
       (or (and arg (< (prefix-numeric-value arg) 1))
           (not (too-long-file-p))))))

(defmacro with-eval-after-load-all (features &rest body)
  "Run BODY once every feature in FEATURES has loaded.
FEATURES is a single feature or an unquoted list of features.  BODY
runs exactly once, the moment the LAST of FEATURES to load actually
finishes loading.  BODY is automatically wrapped in `with-no-warnings'.

\(fn FEATURES BODY...)"
  (declare (indent 1) (debug (form body)))
  (when (eq (car-safe features) 'quote)
    (setq features (cadr features)))
  (unless (listp features)
    (setq features (list features)))
  (setq features (delete-dups (copy-sequence features)))
  (unless features
    (error "FEATURES must not be empty for `with-eval-after-load-all'"))
  (dolist (f features)
    (unless (or (symbolp f) (stringp f))
      (error "Invalid feature %S for `with-eval-after-load-all' (must be a symbol or string)" f)))
  (let ((form `(with-no-warnings ,(macroexp-progn body))))
    (dolist (f (reverse features))
      (setq form `(with-eval-after-load ,(if (stringp f) f `',f) ,form)))
    form))

(with-no-warnings
  (general-create-definer ar/global-leader
    :states '(normal insert visual motion emacs)
    :keymaps 'override
    :prefix "SPC"
    :global-prefix "C-SPC")

  (general-create-definer ar/local-leader
    :states '(normal insert visual motion emacs)
    :prefix "SPC m"
    :global-prefix "C-SPC m"))

(provide 'macros-config)
;;; macros-config.el ends here
