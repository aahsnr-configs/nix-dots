;;; macros-config.el --- Shared compile-time macros and leader definers -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure, side-effect-free macros shared across all byte-compiled `ar-emacs-config'
;; modules (`ar/define-large-file-guard' and `ar/global-leader').

;;; Code:

(require 'general)

(defmacro ar/define-large-file-guard (mode)
  "Advise minor-mode command MODE to refuse activation in huge buffers.
Always allows disabling an already-active mode or bypassing via a non-positive
prefix argument."
  `(progn
     (declare-function too-long-file-p "core-config")
     (define-advice ,mode (:before-while (&optional arg) guard-large-files)
       (or (bound-and-true-p ,mode)
           (and arg (< (prefix-numeric-value arg) 1))
           (not (too-long-file-p))))))

(with-no-warnings
  (general-create-definer ar/global-leader
    :states '(normal insert visual motion emacs)
    :keymaps 'override
    :prefix "SPC"
    :global-prefix "C-SPC"))

(provide 'macros-config)
;;; macros-config.el ends here
