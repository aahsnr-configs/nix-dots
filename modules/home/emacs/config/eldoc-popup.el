;;; eldoc-popup.el --- Emacs 32 PGTK-native ElDoc child-frame popup -*- lexical-binding: t; -*-

;;; Commentary:

;; Zero-dependency, Emacs 32+ (`emacs-igc-pgtk') native floating documentation
;; child-frame triggered on demand via `ar/eldoc-hover' (`K') or `M-x eldoc'.
;;
;; Design constraints grounded in Emacs 32.0.50 PGTK / Wayland / IGC:
;; - Uses only the public `eldoc-display-functions' contract and public
;;   `eldoc-display-in-buffer' / `eldoc-doc-buffer' / `eldoc-print-current-symbol-info'.
;; - Renders into a dedicated hidden buffer (` *ar-eldoc-popup*') without
;;   `visual-line-mode' (avoiding `visual-fill-column-mode' hook contamination),
;;   with `buffer-invisibility-spec' set to t (hiding `markdown-ts--markup' from
;;   Eglot's `markdown-ts-view-mode') and `char-property-alias-alist' mapping
;;   `font-lock-face' to `face'.
;; - Stores one child-frame per parent frame (never reparenting across Wayland
;;   `emacsclient' surfaces) and positions/resizes via the Emacs 31+ C primitive
;;   `set-frame-size-and-position-pixelwise'.
;; - Omits X11-only `inhibit-double-buffering' and removed `x-gtk-resize-child-frames'.
;; - Zero polling timers (fully idle-friendly for `igc-start-idle-timer').

;;; Code:

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)

(require 'subr-x)
(require 'nix-env nil t)

(declare-function corfu-quit "corfu")
(declare-function eldoc-display-in-buffer "eldoc")
(declare-function eldoc-doc-buffer "eldoc")
(declare-function eldoc-print-current-symbol-info "eldoc")
(declare-function set-frame-size-and-position-pixelwise "frame.c")

(defvar ar/color-base01)
(defvar ar/color-base02)
(defvar corfu--frame)
(defvar evil-insert-state-entry-hook)

(defgroup ar/eldoc-popup nil
  "Emacs 32 PGTK-native floating ElDoc child-frame."
  :group 'ar
  :prefix "ar/eldoc-popup-")

(defcustom ar/eldoc-popup-max-width 80
  "Maximum popup text width in columns."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-min-width 20
  "Minimum popup text width in columns."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-max-height 20
  "Maximum popup text height in lines."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-border-width 1
  "Border width in pixels for the ElDoc child-frame."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-margin-width 1
  "Left and right inner text margin in columns."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-gap 4
  "Vertical gap in pixels between the cursor line and the popup."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-scroll-lines 6
  "Number of lines scrolled by `ar/eldoc-popup-scroll-up' and `-down'."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defcustom ar/eldoc-popup-small-scroll-lines 3
  "Number of lines scrolled by `ar/eldoc-popup-scroll-up-small' and `-down-small'."
  :type 'natnum
  :group 'ar/eldoc-popup)

(defface ar/eldoc-popup-default
  `((t :inherit default
       ,@(when (boundp 'ar/color-base01)
           (list :background ar/color-base01))))
  "Default face for the ElDoc child-frame contents."
  :group 'ar/eldoc-popup)

(defface ar/eldoc-popup-border
  `((t :background ,(if (boundp 'ar/color-base02)
                        ar/color-base02
                      "gray50")))
  "Border face for the ElDoc child-frame (`:background' sets border color)."
  :group 'ar/eldoc-popup)

(defconst ar/eldoc-popup--buffer-name " *ar-eldoc-popup*"
  "Hidden buffer backing the ElDoc child-frame.")

(defconst ar/eldoc-popup--keep-commands
  '(ar/eldoc-hover
    eldoc
    eldoc-print-current-symbol-info
    ar/eldoc-popup-scroll-up
    ar/eldoc-popup-scroll-down
    ar/eldoc-popup-scroll-up-small
    ar/eldoc-popup-scroll-down-small
    mwheel-scroll
    pixel-scroll-precision)
  "Commands that keep an open ElDoc child-frame visible.")

(defvar ar/eldoc-popup--anchor nil
  "Request/display anchor `(PARENT-FRAME WINDOW BUFFER POINT)', or nil.")

(defvar ar/eldoc-popup--transient-exit nil
  "Exit function returned by `set-transient-map' while popup is open.")

(defvar ar/eldoc-popup--mouse-ignore-map
  (let ((map (make-sparse-keymap)))
    (dolist (ev '([mouse-1] [down-mouse-1] [drag-mouse-1]
                  [double-mouse-1] [triple-mouse-1]
                  [mouse-2] [down-mouse-2] [drag-mouse-2]
                  [mouse-3] [down-mouse-3] [drag-mouse-3]))
      (define-key map ev #'ignore))
    map)
  "Keymap ignoring mouse clicks in the child-frame while keeping wheel scroll.")

(defvar ar/eldoc-popup--transient-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-d") #'ar/eldoc-popup-scroll-up)
    (define-key map (kbd "C-u") #'ar/eldoc-popup-scroll-down)
    (define-key map (kbd "M-j") #'ar/eldoc-popup-scroll-up-small)
    (define-key map (kbd "M-k") #'ar/eldoc-popup-scroll-down-small)
    (define-key map [remap scroll-other-window] #'ar/eldoc-popup-scroll-up)
    (define-key map [remap scroll-other-window-down] #'ar/eldoc-popup-scroll-down)
    (define-key map (kbd "<escape>") #'ar/eldoc-popup-hide)
    (define-key map (kbd "C-g") #'ar/eldoc-popup-hide)
    map)
  "Transient keymap active only while the ElDoc child-frame is visible.")

(defun ar/eldoc-popup--frame (&optional parent)
  "Return the live child-frame owned by PARENT (default: selected frame), or nil."
  (let* ((parent (or parent (selected-frame)))
         (frame (and (frame-live-p parent)
                     (frame-parameter parent 'ar/eldoc-popup-frame))))
    (and (frame-live-p frame)
         (eq (frame-parent frame) parent)
         frame)))

(defun ar/eldoc-popup--visible-p (&optional parent)
  "Return non-nil when PARENT's ElDoc child-frame is live and visible."
  (when-let* ((frame (ar/eldoc-popup--frame parent)))
    (frame-visible-p frame)))

(defun ar/eldoc-popup--redirect-focus ()
  "Redirect input focus from a child-frame back to its parent frame on Wayland."
  (when-let* ((parent (frame-parent (selected-frame))))
    (redirect-frame-focus (selected-frame) parent)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/eldoc-popup--buffer ()
  "Return the configured hidden buffer for ElDoc child-frame rendering."
  (let ((buf (get-buffer-create ar/eldoc-popup--buffer-name)))
    (with-current-buffer buf
      (unless (local-variable-p 'ar/eldoc-popup--buffer-initialized)
        (setq-local ar/eldoc-popup--buffer-initialized t
                    mode-line-format nil
                    header-line-format nil
                    tab-line-format nil
                    tab-bar-format nil
                    cursor-type nil
                    cursor-in-non-selected-windows nil
                    show-trailing-whitespace nil
                    display-line-numbers nil
                    indicate-empty-lines nil
                    indicate-buffer-boundaries nil
                    nobreak-char-display nil
                    truncate-lines nil
                    truncate-partial-width-windows nil
                    word-wrap t
                    buffer-invisibility-spec t
                    char-property-alias-alist '((face font-lock-face))
                    left-margin-width ar/eldoc-popup-margin-width
                    right-margin-width ar/eldoc-popup-margin-width
                    face-remapping-alist '((default ar/eldoc-popup-default))
                    buffer-read-only t)
        (use-local-map ar/eldoc-popup--mouse-ignore-map)
        (add-hook 'pre-command-hook #'ar/eldoc-popup--redirect-focus nil t)))
    buf))

(defun ar/eldoc-popup--sync-frame-colors (frame)
  "Apply `ar/eldoc-popup-default' and `ar/eldoc-popup-border' colors to FRAME."
  (let ((bg (face-attribute 'ar/eldoc-popup-default :background nil t))
        (border (face-attribute 'ar/eldoc-popup-border :background nil t)))
    (when (and (stringp bg)
               (not (equal (frame-parameter frame 'background-color) bg)))
      (set-frame-parameter frame 'background-color bg))
    (when (stringp border)
      (dolist (face '(internal-border child-frame-border))
        (unless (equal (face-attribute face :background frame) border)
          (set-face-background face border frame))))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/eldoc-popup--ensure-frame (parent buf)
  "Return PARENT's live ElDoc child-frame displaying BUF, creating if needed."
  (let ((frame (ar/eldoc-popup--frame parent))
        (border ar/eldoc-popup-border-width)
        (created nil))
    (unless frame
      (let ((before-make-frame-hook nil)
            (after-make-frame-functions nil)
            (window-min-height 1)
            (window-min-width 1)
            (frame-resize-pixelwise t))
        (setq frame
              (make-frame
               `((parent-frame . ,parent)
                 (minibuffer . ,(minibuffer-window parent))
                 (font . ,(frame-parameter parent 'font))
                 (no-accept-focus . t)
                 (no-focus-on-map . t)
                 (no-other-frame . t)
                 (unsplittable . t)
                 (undecorated . t)
                 (visibility . nil)
                 (cursor-type . nil)
                 (no-special-glyphs . t)
                 (vertical-scroll-bars . nil)
                 (horizontal-scroll-bars . nil)
                 (left-fringe . 0)
                 (right-fringe . 0)
                 (menu-bar-lines . 0)
                 (tool-bar-lines . 0)
                 (tab-bar-lines . 0)
                 (tab-bar-lines-keep-state . t)
                 (child-frame-border-width . ,border)
                 (internal-border-width . ,border)
                 (desktop-dont-save . t)
                 (skip-taskbar . t)))
              created t))
      (set-frame-parameter parent 'ar/eldoc-popup-frame frame))
    (let ((parent-font (frame-parameter parent 'font)))
      (when (and parent-font (not (equal (frame-parameter frame 'font) parent-font)))
        (set-frame-parameter frame 'font parent-font)))
    (ar/eldoc-popup--sync-frame-colors frame)
    (let ((win (frame-root-window frame)))
      (when (or created (not (eq (window-buffer win) buf)))
        (set-window-dedicated-p win nil)
        (set-window-buffer win buf)
        (set-window-parameter win 'no-other-window t)
        (set-window-parameter win 'no-delete-other-windows t)
        (set-window-dedicated-p win t))
      ;; Re-apply buffer on first creation so `left-margin-width' takes effect.
      (when created
        (set-window-dedicated-p win nil)
        (set-window-buffer win buf)
        (set-window-dedicated-p win t)))
    frame))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/eldoc-popup--format-docs (buf docs)
  "Render ElDoc DOCS list into BUF without running `visual-line-mode-hook'."
  (with-current-buffer buf
    (let ((inhibit-read-only t)
          (first t))
      (erase-buffer)
      (dolist (entry docs)
        (let* ((this-doc (car entry))
               (plist (cdr entry))
               (thing (plist-get plist :thing))
               (face (plist-get plist :face)))
          (when (and (stringp this-doc) (not (string-blank-p this-doc)))
            (unless first
              (insert "\n"
                      (propertize "\n" 'face '(:inherit separator-line :extend t))
                      "\n"))
            (setq first nil)
            (when thing
              (insert (propertize (format "%s" thing) 'face face) ": "))
            (insert (string-trim-right this-doc)))))
      (goto-char (point-min))
      (> (buffer-size) 0))))

(defun ar/eldoc-popup--uninstall-hooks ()
  "Remove temporary event-driven dismissal hooks and transient map."
  (remove-hook 'post-command-hook #'ar/eldoc-popup--post-command)
  (remove-hook 'window-selection-change-functions #'ar/eldoc-popup--on-window-change)
  (remove-hook 'evil-insert-state-entry-hook #'ar/eldoc-popup-hide)
  (when (functionp ar/eldoc-popup--transient-exit)
    (let ((exit-fn ar/eldoc-popup--transient-exit))
      (setq ar/eldoc-popup--transient-exit nil)
      (funcall exit-fn))))

(defun ar/eldoc-popup--install-hooks ()
  "Install event-driven dismissal hooks and transient scroll keymap."
  (ar/eldoc-popup--uninstall-hooks)
  (add-hook 'post-command-hook #'ar/eldoc-popup--post-command)
  (add-hook 'window-selection-change-functions #'ar/eldoc-popup--on-window-change)
  (add-hook 'evil-insert-state-entry-hook #'ar/eldoc-popup-hide)
  (setq ar/eldoc-popup--transient-exit
        (set-transient-map
         ar/eldoc-popup--transient-map
         (lambda ()
           (and (ar/eldoc-popup--visible-p (selected-frame))
                (memq this-command ar/eldoc-popup--keep-commands))))))

(defun ar/eldoc-popup--post-command ()
  "Dismiss the ElDoc child-frame after any non-scroll command or cursor move."
  (unless (and (memq this-command ar/eldoc-popup--keep-commands)
               (equal ar/eldoc-popup--anchor
                      (list (selected-frame) (selected-window)
                            (current-buffer) (point))))
    (ar/eldoc-popup-hide)))

(defun ar/eldoc-popup--on-window-change (&optional frame)
  "Dismiss the ElDoc child-frame when selection leaves the anchor frame/window."
  (when (and ar/eldoc-popup--anchor
             (not (and frame (frame-parent frame)))
             (not (and (eq (selected-frame) (nth 0 ar/eldoc-popup--anchor))
                       (eq (selected-window) (nth 1 ar/eldoc-popup--anchor)))))
    (ar/eldoc-popup-hide)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/eldoc-popup--show (parent docs)
  "Display DOCS in PARENT's PGTK child-frame clamped strictly inside PARENT."
  (let ((buf (ar/eldoc-popup--buffer)))
    (if (not (ar/eldoc-popup--format-docs buf docs))
        (ar/eldoc-popup-hide parent)
      (let* ((frame (ar/eldoc-popup--ensure-frame parent buf))
             (win (frame-root-window frame))
             (cw (frame-char-width parent))
             (lh (frame-char-height parent))
             (border ar/eldoc-popup-border-width)
             (margin-px (* 2 ar/eldoc-popup-margin-width cw))
             (parent-w (frame-native-width parent))
             (minibuf (minibuffer-window parent))
             (minibuf-h (if (window-live-p minibuf) (window-pixel-height minibuf) 0))
             (parent-h (max lh (- (frame-native-height parent) minibuf-h)))
             (max-text-w (max (* cw ar/eldoc-popup-min-width)
                              (min (* cw ar/eldoc-popup-max-width)
                                   (- parent-w margin-px (* 2 border) (* 2 cw)))))
             (max-text-h (max lh
                              (min (* lh ar/eldoc-popup-max-height)
                                   (floor (* 0.45 parent-h)))))
             (frame-resize-pixelwise t)
             (window-min-height 1)
             (window-min-width 1))
        (set-window-start win 1)
        ;; Measure wrapped text pixel bounds while frame is invisible to avoid
        ;; GTK redraw flicker and ensure wrapping uses `max-text-w'.
        (when (frame-visible-p frame)
          (make-frame-invisible frame))
        (set-frame-size frame (+ max-text-w margin-px) max-text-h t)
        (pcase-let* ((`(,raw-w . ,raw-h)
                      (window-text-pixel-size win nil nil
                                              max-text-w max-text-h))
                     (content-w (max (* cw ar/eldoc-popup-min-width)
                                     (min max-text-w (+ raw-w cw))))
                     (text-w (+ content-w margin-px))
                     (text-h (max lh (min max-text-h (+ raw-h 2))))
                     (outer-w (+ text-w (* 2 border)))
                     (outer-h (+ text-h (* 2 border)))
                     (`(,win-x ,win-y ,_win-r ,_win-b) (window-inside-pixel-edges))
                     (pos (posn-at-point (point)))
                     (`(,px . ,py) (or (posn-x-y pos) '(0 . 0)))
                     (row-h (or (cdr (posn-object-width-height pos)) lh))
                     (pt-x (+ win-x px))
                     (pt-y (+ win-y py))
                     (gap ar/eldoc-popup-gap)
                     (space-below (- parent-h (+ pt-y row-h gap)))
                     (space-above (- pt-y gap))
                     (place-below (or (>= space-below outer-h)
                                      (>= space-below space-above)))
                     (avail-h (max lh (- (if place-below space-below space-above)
                                         (* 2 border))))
                     (final-h (min text-h avail-h))
                     (final-outer-h (+ final-h (* 2 border)))
                     (y (if place-below
                            (+ pt-y row-h gap)
                          (max 0 (- pt-y final-outer-h gap))))
                     (x (max 0 (min pt-x (- parent-w outer-w)))))
          (set-frame-size-and-position-pixelwise frame text-w final-h x y)
          (make-frame-visible frame)
          (redirect-frame-focus frame parent)
          (ar/eldoc-popup--install-hooks))))))

;;;###autoload
(defun ar/eldoc-popup-hide (&optional parent)
  "Hide PARENT's ElDoc child-frame (default: anchor or selected frame)."
  (interactive)
  (let ((target (or parent
                    (car ar/eldoc-popup--anchor)
                    (selected-frame))))
    (when-let* ((frame (ar/eldoc-popup--frame target)))
      (when (frame-visible-p frame)
        (make-frame-invisible frame))))
  (setq ar/eldoc-popup--anchor nil)
  (ar/eldoc-popup--uninstall-hooks))

(defun ar/eldoc-popup--scroll (lines)
  "Scroll the visible ElDoc child-frame by LINES (+ down in buffer, - up)."
  (when-let* ((frame (ar/eldoc-popup--frame (selected-frame))))
    (when (frame-visible-p frame)
      (with-selected-frame frame
        (with-selected-window (frame-root-window frame)
          (if (>= lines 0)
              (condition-case nil
                  (scroll-up lines)
                (end-of-buffer nil))
            (condition-case nil
                (scroll-down (- lines))
              (beginning-of-buffer nil))))))))

;;;###autoload
(defun ar/eldoc-popup-scroll-up (&optional lines)
  "Scroll the visible ElDoc child-frame downward by LINES."
  (interactive "P")
  (ar/eldoc-popup--scroll
   (if lines (prefix-numeric-value lines) ar/eldoc-popup-scroll-lines)))

;;;###autoload
(defun ar/eldoc-popup-scroll-down (&optional lines)
  "Scroll the visible ElDoc child-frame upward by LINES."
  (interactive "P")
  (ar/eldoc-popup--scroll
   (- (if lines (prefix-numeric-value lines) ar/eldoc-popup-scroll-lines))))

;;;###autoload
(defun ar/eldoc-popup-scroll-up-small ()
  "Scroll the visible ElDoc child-frame downward by a few lines."
  (interactive)
  (ar/eldoc-popup--scroll ar/eldoc-popup-small-scroll-lines))

;;;###autoload
(defun ar/eldoc-popup-scroll-down-small ()
  "Scroll the visible ElDoc child-frame upward by a few lines."
  (interactive)
  (ar/eldoc-popup--scroll (- ar/eldoc-popup-small-scroll-lines)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/eldoc-popup--display (docs interactive)
  "Member of `eldoc-display-functions' replacing `eldoc-display-in-buffer'.
Always refreshes `eldoc-doc-buffer' silently.  When INTERACTIVE is non-nil,
displays DOCS in a PGTK child-frame on graphic frames or `*eldoc*' on TTY."
  (eldoc-display-in-buffer docs nil)
  (when interactive
    (cond
     ((not (display-graphic-p))
      (setq ar/eldoc-popup--anchor nil)
      (if docs
          (eldoc-doc-buffer t)
        (message "No documentation at point")))
     ((null docs)
      (if (ar/eldoc-popup--visible-p (selected-frame))
          (ar/eldoc-popup-hide (selected-frame))
        (setq ar/eldoc-popup--anchor nil)
        (ar/eldoc-popup--uninstall-hooks))
      (message "No documentation at point"))
     (t
      (let* ((parent (selected-frame))
             (win (selected-window))
             (buf (current-buffer))
             (pt (point))
             (here (list parent win buf pt))
             (direct-eldoc (or (memq this-command '(eldoc eldoc-print-current-symbol-info))
                               (memq last-command '(eldoc eldoc-print-current-symbol-info)))))
        (when (and (not (minibufferp buf))
                   (eq buf (window-buffer win))
                   (or (equal ar/eldoc-popup--anchor here)
                       (and (null ar/eldoc-popup--anchor) direct-eldoc)))
          (setq ar/eldoc-popup--anchor here)
          (ar/eldoc-popup--show parent docs)))))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/eldoc-hover ()
  "Show ElDoc documentation at point in a floating child-frame.
Pressing again while the child-frame is visible at the same point promotes
the documentation into the full `*eldoc*' popup buffer and selects it.
Falls back to `*eldoc*' on non-graphic (TTY) frames."
  (interactive)
  (require 'eldoc)
  (let* ((parent (selected-frame))
         (here (list parent (selected-window) (current-buffer) (point))))
    (if (and (display-graphic-p parent)
             (ar/eldoc-popup--visible-p parent)
             (equal ar/eldoc-popup--anchor here))
        (progn
          (ar/eldoc-popup-hide parent)
          (let ((win (eldoc-doc-buffer t)))
            (when (window-live-p win)
              (select-window win))))
      (when (and (bound-and-true-p corfu--frame)
                 (frame-live-p corfu--frame)
                 (frame-visible-p corfu--frame)
                 (fboundp 'corfu-quit))
        (corfu-quit))
      (setq ar/eldoc-popup--anchor here)
      (add-hook 'post-command-hook #'ar/eldoc-popup--post-command)
      (eldoc-print-current-symbol-info t))))

(provide 'eldoc-popup)
;;; eldoc-popup.el ends here
