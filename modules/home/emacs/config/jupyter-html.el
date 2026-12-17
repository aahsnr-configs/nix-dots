;;; jupyter-html.el --- Loopback interactive HTML viewer for Org Jupyter -*- lexical-binding: t; -*-

;;; Commentary:

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;; Serves interactive `:text/html' outputs from `emacs-jupyter' Org Babel blocks
;; (Plotly, Bokeh, Vega/Altair, widgets) over a loopback-only `simple-httpd'
;; servlet (`/jupyter-html/<hash>.html') and opens them in the Nix-wrapped
;; native Wayland WebKitGTK2+WebGL viewer (`jupyter-html-viewer') or Brave app
;; mode.  Uses a persistent `jupyter-html:' Org link type so saved Org results
;; stay openable across Emacs restarts without hardcoded ephemeral ports.

;;; Code:

(require 'cl-lib)
(require 'cl-generic)
(require 'subr-x)

(declare-function ar/var-file "early-init" (name))
(declare-function httpd-running-p "simple-httpd")
(declare-function httpd-start "simple-httpd")
(declare-function httpd-stop "simple-httpd")
(declare-function httpd-send-file "simple-httpd" (proc path &optional req))
(declare-function httpd-error "simple-httpd" (proc status &optional info))
(declare-function org-babel-where-is-src-block-result "ob-core" (&optional insert info hash))
(declare-function org-babel-result-end "ob-core")
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-create "org-element" (type &optional props &rest children))
(declare-function org-element-lineage "org-element" (datum &optional types with-self))
(declare-function org-element-property "org-element" (property element))
(declare-function org-element-type "org-element" (element))
(declare-function org-link-set-parameters "ol" (type &rest parameters))

(defvar httpd-host)
(defvar httpd-ip-family)
(defvar httpd-port)
(defvar httpd-listings)
(defvar httpd-serve-files)
(defvar httpd-servlets)
(defvar httpd--server)

(defcustom ar/jupyter-html-viewer 'window
  "Viewer backend used to open interactive Org Jupyter HTML outputs.
`window' launches `ar/jupyter-html-window-command' (native Wayland WebKitGTK2
with WebGL).  `brave-app' launches `ar/jupyter-html-brave-command' (loopback
app window).  `browser' delegates to `browse-url'."
  :type '(choice (const :tag "Native WebKitGTK window" window)
                 (const :tag "Brave app window" brave-app)
                 (const :tag "Default browser" browser))
  :group 'ar)

(defcustom ar/jupyter-html-auto-open nil
  "When non-nil, open interactive Org `:text/html' outputs automatically.
When nil (default), insert a persistent `jupyter-html:' Org link and open on
demand with RET, mouse click, or `ar/jupyter-html-open-at-point'."
  :type 'boolean
  :group 'ar)

(defcustom ar/jupyter-html-intercept-all nil
  "When non-nil, intercept all Org `:text/html' outputs, not only scripted ones.
When nil (default), plain static HTML (such as Pandas DataFrame tables without
scripts, canvases, or iframes) falls through to standard Org Babel rendering."
  :type 'boolean
  :group 'ar)

(defcustom ar/jupyter-html-window-command '("jupyter-html-viewer" "%s")
  "Command template for `ar/jupyter-html-viewer' when set to `window'.
Each occurrence of \"%s\" is replaced with the loopback URL."
  :type '(repeat string)
  :group 'ar)

(defcustom ar/jupyter-html-brave-command '("brave" "--app=%s")
  "Command template for `ar/jupyter-html-viewer' when set to `brave-app'.
Each occurrence of \"%s\" is replaced with the loopback URL."
  :type '(repeat string)
  :group 'ar)

(defvar ar/jupyter-html--owned-server nil
  "Non-nil when `simple-httpd' was started by `jupyter-html'.")

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--dir ()
  "Return the private directory storing cached interactive HTML outputs."
  (let ((dir (file-name-as-directory
              (if (fboundp 'ar/var-file)
                  (ar/var-file "jupyter-html/")
                (expand-file-name "jupyter-html/" user-emacs-directory)))))
    (unless (file-directory-p dir)
      (with-file-modes #o700
        (make-directory dir t)))
    dir))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--valid-filename-p (name)
  "Return non-nil if NAME is a safe content-hashed HTML cache filename."
  (and (stringp name)
       (string-match-p "\\`[0-9a-f]+\\.html\\'" name)
       t))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--interactive-kind (html)
  "Return a short kind label if HTML is interactive, or nil for static HTML."
  (when (stringp html)
    (let ((case-fold-search t))
      (when (or ar/jupyter-html-intercept-all
                (string-match-p "<\\(?:script\\|canvas\\|iframe\\)\\b" html))
        (cond
         ((string-match-p "plotly" html) "plotly")
         ((string-match-p "bokeh" html) "bokeh")
         ((string-match-p "vega" html) "vega")
         ((string-match-p "altair" html) "altair")
         ((string-match-p "ipywidgets\\|jupyter-widgets" html) "widget")
         (t "html"))))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--wrap-document (html label)
  "Ensure HTML is a complete UTF-8 HTML5 document titled with LABEL."
  (let ((case-fold-search t))
    (if (string-match-p "\\`[ \t\n\r]*<\\(?:!doctype\\|html\\)\\b" html)
        html
      (concat "<!DOCTYPE html>\n"
              "<html><head><meta charset=\"utf-8\">"
              "<title>Jupyter Output (" label ")</title>"
              "<style>html,body{margin:0;padding:8px;box-sizing:border-box;width:100%;height:100%;}</style>"
              "</head><body>\n"
              html
              "\n</body></html>\n"))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--write (html label)
  "Write interactive HTML labeled LABEL into the cache and return its filename."
  (let* ((doc (ar/jupyter-html--wrap-document html label))
         (hash (substring (secure-hash 'sha256 doc) 0 16))
         (filename (concat hash ".html"))
         (dir (ar/jupyter-html--dir))
         (path (expand-file-name filename dir)))
    (unless (file-exists-p path)
      (let ((tmp (with-file-modes #o600
                   (make-temp-file (expand-file-name ".tmp-" dir))))
            (coding-system-for-write 'utf-8-unix))
        (unwind-protect
            (progn
              (write-region doc nil tmp nil 'quiet)
              (rename-file tmp path t))
          (when (file-exists-p tmp)
            (delete-file tmp)))))
    filename))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--escape-html (str)
  "Escape HTML special characters in STR."
  (replace-regexp-in-string
   "[&<>\"]"
   (lambda (ch)
     (pcase ch
       ("&" "&amp;")
       ("<" "&lt;")
       (">" "&gt;")
       ("\"" "&quot;")))
   str t t))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--format-host (host)
  "Format `process-contact' :host value HOST for an HTTP URL authority."
  (cond
   ((or (null host) (eq host 'local) (equal host "0.0.0.0"))
    "127.0.0.1")
   ((vectorp host)
    (if (= (length host) 4)
        (if (equal host [0 0 0 0])
            "127.0.0.1"
          (mapconcat #'number-to-string host "."))
      "[::1]"))
   ((and (stringp host) (string-match-p ":" host))
    (if (string-prefix-p "[" host) host (concat "[" host "]")))
   ((stringp host) host)
   (t "127.0.0.1")))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--ensure-server ()
  "Ensure loopback `simple-httpd' is listening and return (HOST . PORT)."
  (require 'simple-httpd)
  (if (httpd-running-p)
      (unless httpd-servlets
        (setq httpd-servlets t))
    (setq httpd-host "127.0.0.1"
          httpd-ip-family 'ipv4
          httpd-port 0
          httpd-listings nil
          httpd-serve-files nil
          httpd-servlets t)
    (httpd-start)
    (setq ar/jupyter-html--owned-server t))
  (unless (and (boundp 'httpd--server) (process-live-p httpd--server))
    (error "Jupyter HTML viewer server failed to start"))
  (let ((port (process-contact httpd--server :service))
        (host (ar/jupyter-html--format-host
               (process-contact httpd--server :host))))
    (unless (and (integerp port) (> port 0))
      (error "Jupyter HTML viewer server has no valid TCP port: %S" port))
    (cons host port)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun httpd/jupyter-html (proc uri-path _query request)
  "Serve cached interactive Jupyter HTML files under `/jupyter-html/<hash>.html'."
  (let ((name (and (string-prefix-p "/jupyter-html/" uri-path)
                   (string-remove-prefix "/jupyter-html/" uri-path))))
    (cond
     ((not (ar/jupyter-html--valid-filename-p name))
      (httpd-error proc 403 "Invalid Jupyter HTML output name"))
     (t
      (let ((file (expand-file-name name (ar/jupyter-html--dir))))
        (if (file-readable-p file)
            (httpd-send-file proc file request)
          (httpd-error proc 404 "Jupyter HTML output not found")))))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--run-template (name template url)
  "Spawn process NAME from command TEMPLATE substituting \"%s\" with URL."
  (let* ((prog (car template))
         (exe (and (stringp prog) (executable-find prog))))
    (unless exe
      (user-error "Jupyter HTML viewer executable not found: %s" prog))
    (apply #'start-process name nil exe
           (mapcar (lambda (arg) (string-replace "%s" url arg))
                   (cdr template)))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--launch (url)
  "Open loopback URL using `ar/jupyter-html-viewer'."
  (pcase ar/jupyter-html-viewer
    ('window
     (ar/jupyter-html--run-template "jupyter-html-viewer"
                                    ar/jupyter-html-window-command url))
    ('brave-app
     (ar/jupyter-html--run-template "jupyter-html-brave"
                                    ar/jupyter-html-brave-command url))
    ('browser
     (browse-url url))
    (other
     (user-error "Unsupported `ar/jupyter-html-viewer': %S" other))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/jupyter-html-open-file (filename &optional _arg)
  "Serve cached FILENAME on loopback `simple-httpd' and open it in the viewer.
Optional _ARG satisfies Org 9.4+'s 2-argument `:follow' link protocol."
  (interactive
   (let* ((dir (ar/jupyter-html--dir))
          (files (directory-files dir nil "\\`[0-9a-f]+\\.html\\'")))
     (unless files
       (user-error "No cached Jupyter HTML outputs in %s" dir))
     (list (completing-read "Jupyter HTML output: " files nil t))))
  (unless (ar/jupyter-html--valid-filename-p filename)
    (user-error "Invalid Jupyter HTML output name: %s" filename))
  (let ((file (expand-file-name filename (ar/jupyter-html--dir))))
    (unless (file-readable-p file)
      (user-error "Cached Jupyter HTML output missing (re-run block): %s" filename))
    (pcase-let* ((`(,host . ,port) (ar/jupyter-html--ensure-server))
                 (url (format "http://%s:%d/jupyter-html/%s" host port filename)))
      (ar/jupyter-html--launch url)
      (message "Opened Jupyter HTML output at %s" url))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html--search-link (beg end)
  "Return the first `jupyter-html:' cache filename between BEG and END, or nil."
  (when (and beg end (< beg end))
    (save-excursion
      (goto-char beg)
      (when (re-search-forward
             "\\[\\[jupyter-html:\\([0-9a-f]+\\.html\\)\\]"
             end t)
        (match-string-no-properties 1)))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/jupyter-html-open-at-point ()
  "Open the `jupyter-html:' output link at point or in the current Org result."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (let* ((ctx (org-element-context))
         (filename
          (or
           ;; 1. Point directly on a `jupyter-html:' link.
           (and (eq (org-element-type ctx) 'link)
                (equal (org-element-property :type ctx) "jupyter-html")
                (org-element-property :path ctx))
           ;; 2. Point inside a `:RESULTS:' drawer.
           (when-let* ((drawer (org-element-lineage ctx '(drawer) t)))
             (ar/jupyter-html--search-link
              (org-element-property :begin drawer)
              (org-element-property :end drawer)))
           ;; 3. Point inside a source block: locate its `#+RESULTS:' block.
           (when-let* ((res-pos (org-babel-where-is-src-block-result)))
             (save-excursion
               (goto-char res-pos)
               (forward-line 1)
               (let ((beg (point))
                     (end (max (line-end-position) (org-babel-result-end))))
                 (ar/jupyter-html--search-link beg end))))
           ;; 4. Point on a `#+RESULTS:' affiliated keyword line above a result.
           (when (save-excursion
                   (beginning-of-line)
                   (let ((case-fold-search t))
                     (looking-at-p "^[ \t]*#\\+RESULTS\\(?:\\[[^]]*\\]\\)?:")))
             (ar/jupyter-html--search-link
              (org-element-property :begin ctx)
              (org-element-property :end ctx))))))
    (if filename
        (ar/jupyter-html-open-file filename)
      (user-error "No `jupyter-html:' output link at point or in current result"))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/jupyter-html-toggle-auto-open ()
  "Toggle automatic opening of interactive Org `:text/html' outputs."
  (interactive)
  (setq ar/jupyter-html-auto-open (not ar/jupyter-html-auto-open))
  (message "Jupyter HTML auto-open %s"
           (if ar/jupyter-html-auto-open "enabled" "disabled")))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/jupyter-html-stop-server ()
  "Stop the loopback `simple-httpd' server if started by `jupyter-html'."
  (interactive)
  (cond
   ((not (and (featurep 'simple-httpd) (httpd-running-p)))
    (setq ar/jupyter-html--owned-server nil)
    (message "Jupyter HTML loopback server is not running"))
   ((not ar/jupyter-html--owned-server)
    (message "simple-httpd was not started by jupyter-html; use M-x httpd-stop to stop it"))
   (t
    (httpd-stop)
    (setq ar/jupyter-html--owned-server nil)
    (message "Stopped Jupyter HTML loopback server"))))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
;;;###autoload
(defun ar/jupyter-html-clean-cache ()
  "Delete all cached interactive HTML files from `ar/jupyter-html--dir'."
  (interactive)
  (let* ((dir (ar/jupyter-html--dir))
         (files (directory-files dir t "\\`[0-9a-f]+\\.html\\'"))
         (count 0))
    (dolist (f files)
      (delete-file f)
      (setq count (1+ count)))
    (message "Removed %d cached Jupyter HTML file(s) from %s" count dir)))

;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
(defun ar/jupyter-html-export-link (path desc backend _info)
  "Export a `jupyter-html:' link for PATH with DESC to BACKEND."
  (let ((label (or desc path)))
    (pcase backend
      ('html
       (let ((file (and (ar/jupyter-html--valid-filename-p path)
                        (expand-file-name path (ar/jupyter-html--dir)))))
         (if (and file (file-readable-p file))
             (format "<a href=\"file://%s\">%s</a>"
                     (ar/jupyter-html--escape-html file)
                     (ar/jupyter-html--escape-html label))
           (ar/jupyter-html--escape-html label))))
      (_ label))))

(with-eval-after-load 'org
  (org-link-set-parameters "jupyter-html"
                           :follow #'ar/jupyter-html-open-file
                           :export #'ar/jupyter-html-export-link))

(with-eval-after-load 'jupyter-org-client
  ;; Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
  (cl-defmethod jupyter-org-result :around ((_mime (eql :text/html)) content params)
    "Serve interactive `:text/html' outputs over loopback HTTP as Org links."
    (let* ((data (plist-get content :data))
           (result-params (alist-get :result-params params))
           (raw-or-pandoc (or (alist-get :pandoc params)
                              (member "raw" result-params)))
           (kind (and (not raw-or-pandoc)
                      (ar/jupyter-html--interactive-kind data))))
      (if (not kind)
          (cl-call-next-method)
        (let ((filename (ar/jupyter-html--write data kind)))
          (when (and ar/jupyter-html-auto-open (not noninteractive))
            (ar/jupyter-html-open-file filename))
          (org-element-create 'link
                              (list :type "jupyter-html"
                                    :path filename
                                    :type-explicit-p t)
                              (format "Interactive HTML (%s)" kind)))))))

(provide 'jupyter-html)
;;; jupyter-html.el ends here
