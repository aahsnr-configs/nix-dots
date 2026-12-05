{config, ...}: let
  c = config.lib.stylix.colors.withHashtag;
in ''
  ;;; org-config.el --- Org mode and the Denote second brain -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Org 9.8+ GTD workflow, Babel lazy-loading (+ Jupyter), org-modern/org-appear,
  ;; org-timegrid, and the complete Denote ecosystem (silos, sequences, journaling,
  ;; exploration, merge, review, wordcloud, consult-denote).

  ;;; Code:

  (declare-function denote-directories "denote")
  (declare-function evil-org-agenda-set-keys "evil-org-agenda")
  (declare-function ar/denote-insert-atomic-note-template "org-config")
  (declare-function ar/var-file "early-init")
  (declare-function ar/icons-displayable-p "core-config")
  (defvar org-babel-default-header-args:jupyter-python)
  (defvar denote-last-path nil)
  (defvar org-capture-templates)

  (require 'ar-macros)
  (require 'cl-lib)
  (require 'subr-x)

  (defun ar/org--icon (fn icon &rest props)
    "Return the nerd-icons glyph for ICON, or the empty string."
    (if (and (fboundp fn) (display-graphic-p) (ar/icons-displayable-p))
        (apply fn icon props)
      ""))

  ;; Route Org cache directories into XDG state tree before org loads.
  (setopt org-persist-directory (ar/var-file "org/persist/")
          org-preview-latex-image-directory (ar/var-file "org/ltximg/")
          org-publish-timestamp-directory (ar/var-file "org/timestamps/")
          org-id-locations-file (ar/var-file "org/id-locations"))

  (with-eval-after-load 'org-persist
    (setq org-persist-directory (ar/var-file "org/persist/")))

  ;; Base directory for Org and Denote files, respecting XDG.
  (defvar ar/org-directory
    (let ((xdg-docs (getenv "XDG_DOCUMENTS_DIR")))
      (if (and xdg-docs (file-directory-p xdg-docs))
          (expand-file-name "org/" xdg-docs)
        (expand-file-name "~/org/")))
    "Base directory for all Org and Denote files.")

  (unless (file-directory-p ar/org-directory)
    (make-directory ar/org-directory t))

  (setq ar/org-directory (file-truename ar/org-directory))

  (defun ar/ensure-org-dir (subdir)
    "Ensure SUBDIR exists under `ar/org-directory', creating parents if needed."
    (let ((dir (expand-file-name subdir ar/org-directory)))
      (unless (file-directory-p dir)
        (make-directory dir t))
      dir))

  (defun ar/ensure-org-file (filepath &optional template)
    "Ensure FILEPATH exists, seeding it with TEMPLATE if newly created."
    (let ((full-path (expand-file-name filepath ar/org-directory)))
      (unless (file-exists-p full-path)
        (with-temp-file full-path
          (when template (insert template))))
      full-path))

  (defun ar/ensure-denote-silo (silo-dir)
    "Isolate SILO-DIR via a native `.dir-locals.el' file."
    (setq silo-dir (file-name-as-directory silo-dir))
    (let ((dir-locals (expand-file-name ".dir-locals.el" silo-dir)))
      (unless (file-exists-p dir-locals)
        (with-temp-file dir-locals
          (insert ";;; Directory Local Variables.  For more information evaluate:\n")
          (insert ";;;     (info \"(emacs) Directory Variables\")\n")
          (let ((front-matter (concat "#+title: %s\n"
                                      "#+date: %s\n"
                                      "#+filetags: %s\n"
                                      "#+identifier: %s\n"
                                      "#+signature: %s\n"
                                      "#+bind: denote-directory \""
                                      silo-dir "\"\n")))
            (pp `((nil . ((denote-directory . ,silo-dir)
                          (denote-org-front-matter . ,front-matter))))
                (current-buffer)))))
      silo-dir))

  (defun ar/create-denote-project-silo (project-name)
    "Create a new isolated Denote silo for PROJECT-NAME under `projects/'."
    (interactive "sProject Name: ")
    (unless (and (stringp project-name)
                 (not (string-empty-p project-name))
                 (not (file-name-absolute-p project-name))
                 (not (member project-name '("." "..")))
                 (equal project-name (file-name-nondirectory project-name)))
      (user-error "Project name must be a single path component"))
    (let ((silo-dir (ar/ensure-org-dir (concat "projects/" project-name))))
      (ar/ensure-denote-silo silo-dir)
      (message "Created Denote Silo: %s" silo-dir)
      silo-dir))

  (defvar ar/denote-zettelkasten-dir (ar/ensure-org-dir "zettelkasten/")
    "Global, evergreen concepts.  Serves as the fallback `denote-directory'.")
  (ar/ensure-denote-silo ar/denote-zettelkasten-dir)

  (ar/ensure-org-dir "journal/")
  (ar/ensure-org-dir "attachments/")
  (ar/ensure-org-dir "downloads/")

  (setopt org-directory ar/org-directory
          org-attach-id-dir (expand-file-name "attachments/" ar/org-directory)
          org-attach-use-inheritance t)

  (use-package org
    :defer t
    :custom
    (org-return-follows-link t)
    (org-pretty-entities t)
    (org-hide-leading-stars t)
    (org-hide-emphasis-markers t)
    (org-fontify-whole-heading-line t)
    (org-adapt-indentation nil)
    (org-confirm-babel-evaluate nil)
    (org-fontify-done-headline t)
    (org-fontify-quote-and-verse-blocks t)
    (org-src-fontify-natively t)
    (org-src-preserve-indentation t)
    (org-src-tab-acts-natively t)
    (org-src-content-indentation 0)
    (org-element-use-cache t)
    (org-element-cache-persistent nil)
    (org-highlight-latex-and-related '(latex script entities))
    (org-startup-folded 'fold)
    (org-startup-with-inline-images nil)
    (org-startup-with-latex-preview nil)
    (org-cycle-separator-lines 2)
    (org-modules '(org-habit)))

  (defun ar/org-setup-yas-parents ()
    "Set YASnippet parent tables for Org buffers."
    (setq-local yas-parents '(latex-mode)))

  (with-eval-after-load 'org
    (setopt org-list-allow-alphabetical t)
    (add-hook 'org-mode-hook #'visual-line-mode)
    (add-hook 'org-mode-hook #'ar/org-setup-yas-parents)
    (defun ar/org-babel-refresh-images ()
      "Refresh inline images or link previews after Babel execution."
      (cond ((fboundp 'org-link-preview-refresh) (org-link-preview-refresh))
            ((fboundp 'org-redisplay-inline-images) (org-redisplay-inline-images))))
    (add-hook 'org-babel-after-execute-hook #'ar/org-babel-refresh-images))

  (use-package org-contrib
    :defer t
    :after org)

  (use-package org-habit
    :defer t
    :after org
    :custom
    (org-habit-graph-column 60)
    (org-habit-show-habits-only-for-today t)
    (org-habit-preceding-days 21)
    (org-habit-following-days 7))

  ;; GTD task flow: inbox, tasks, archive, agenda, capture, clocking.
  (defvar ar/org-inbox-file (ar/ensure-org-file "inbox.org" "#+title: Inbox\n")
    "Capture target: everything lands here first, then gets refiled.")
  (defvar ar/org-tasks-file (ar/ensure-org-file "tasks.org" "#+title: Tasks\n")
    "Main task list; also a refile target.")
  (ar/ensure-org-dir "archive/")

  (setopt org-agenda-files
          (append (list ar/org-inbox-file ar/org-tasks-file)
                  (let ((projects (expand-file-name "projects/" ar/org-directory)))
                    (when (file-directory-p projects)
                      (directory-files-recursively projects "\\.org\\'"))))
          org-archive-location (concat ar/org-directory "archive/%s_archive::")
          org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)

  (setopt org-todo-keywords
          '((sequence "TODO(t)" "NEXT(n)" "WAIT(w@/!)" "|" "DONE(d!)" "CANCEL(c@)"))
          org-todo-keyword-faces
          '(("NEXT"   . (:foreground "${c.base0D}" :weight bold))
            ("WAIT"   . (:foreground "${c.base0E}" :weight bold))
            ("CANCEL" . (:foreground "${c.base03}" :weight bold)))
          org-log-done 'time
          org-log-reschedule 'time
          org-log-redeadline 'time
          org-log-into-drawer t
          org-enforce-todo-dependencies t
          org-todo-repeat-to-state "NEXT")

  (setopt org-refile-targets '((org-agenda-files :maxlevel . 3))
          org-refile-use-outline-path 'file
          org-outline-path-complete-in-steps nil
          org-refile-allow-creating-parent-nodes 'confirm)

  (setopt org-agenda-window-setup 'current-window
          org-agenda-restore-windows-after-quit t
          org-agenda-span 'day
          org-agenda-skip-scheduled-if-done t
          org-agenda-skip-deadline-if-done t
          org-agenda-skip-deadline-prewarning-if-scheduled t
          org-agenda-todo-ignore-scheduled 'future
          org-agenda-compact-blocks t
          org-agenda-block-separator ?─
          org-deadline-warning-days 7
          org-agenda-custom-commands
          '(("d" "Dashboard"
             ((agenda "")
              (todo "NEXT" ((org-agenda-overriding-header "Next actions")))
              (todo "WAIT" ((org-agenda-overriding-header "Waiting")))
              (tags "LEVEL=1"
                    ((org-agenda-files (list ar/org-inbox-file))
                     (org-agenda-overriding-header "Inbox")))))
            ("n" "Next actions" todo "NEXT")
            ("w" "Waiting" todo "WAIT")
            ("r" "Weekly review" agenda ""
             ((org-agenda-span 8)
              (org-agenda-start-day "-7d")
              (org-agenda-start-with-log-mode t)))))

  (defun ar/org-journal-capture-target ()
    "Return today's Denote journal file, loading the capture helper first."
    (require 'denote-journal-capture)
    (denote-journal-capture-entry-today))

  (with-eval-after-load 'org-capture
    (setq org-capture-templates
          '(("t" "Task" entry (file ar/org-inbox-file)
             "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%i"
             :empty-lines 1)
            ("T" "Task with link" entry (file ar/org-inbox-file)
             "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n%a\n%i"
             :empty-lines 1)
            ("n" "Denote note" plain (file denote-last-path)
             #'denote-org-capture
             :no-save t :immediate-finish nil :kill-buffer t :jump-to-captured t)
            ("j" "Journal entry" entry (file ar/org-journal-capture-target)
             "* %<%H:%M> %?"
             :empty-lines 1))))

  (with-eval-after-load 'org-clock
    (setopt org-clock-persist t
            org-clock-persist-file (ar/var-file "org/org-clock-save.el")
            org-clock-in-resume t
            org-clock-out-remove-zero-time-clocks t
            org-clock-history-length 20
            org-clock-mode-line-total 'today)
    (org-clock-persistence-insinuate))

  ;; Denote second brain.
  (use-package denote
    :defer t
    :hook (dired-mode . denote-dired-mode)
    :custom
    (denote-directory ar/denote-zettelkasten-dir)
    (denote-file-type 'org)
    (denote-known-keywords
     '("emacs" "philosophy" "reading" "project" "journal"
       "meeting" "idea" "physics" "zettelkasten" "gtd"
       "workflow" "architecture" "literature" "reference"
       "area" "archive"))
    (denote-org-capture-specifiers "%i\n%?\n")
    :config
    (setopt org-export-allow-bind-keywords t)
    (put 'denote-org-front-matter 'safe-local-variable #'stringp)

    (setopt denote-save-buffers nil
            denote-infer-keywords t
            denote-sort-keywords t
            denote-prompts '(title keywords)
            denote-excluded-directories-regexp "\\.git"
            denote-keywords-to-not-infer-regexp nil
            denote-rename-confirmations '(rewrite-front-matter modify-file-name)
            denote-date-prompt-use-org-read-date t)
    (denote-rename-buffer-mode 1)
    (defun ar/denote-insert-atomic-note-template ()
      "Insert a minimal atomic note skeleton after note creation."
      (when (and (derived-mode-p 'org-mode)
                 buffer-file-name
                 (member (file-name-directory buffer-file-name)
                         (denote-directories)))
        (goto-char (point-max))
        (insert "\n* Summary\n")
        (save-excursion
          (insert "\n* Connections\n-\n* Sources\n- "))))
    (add-hook 'denote-after-new-note-hook
              #'ar/denote-insert-atomic-note-template))

  (use-package denote-silo
    :defer t
    :after denote
    :commands (denote-silo-create-note
               denote-silo-open-or-create
               denote-silo-select-silo-then-command
               denote-silo-dired
               denote-silo-cd)
    :custom
    (denote-silo-directories
     (delete-dups
      (cons (file-name-as-directory ar/denote-zettelkasten-dir)
            (cl-loop for parent in '("projects" "areas" "resources" "journal")
                     for dir = (expand-file-name parent ar/org-directory)
                     if (file-directory-p dir)
                     nconc (cl-loop for sub in (directory-files dir t directory-files-no-dot-files-regexp)
                                    if (and (file-directory-p sub)
                                            (file-exists-p (expand-file-name ".dir-locals.el" sub)))
                                    collect (file-name-as-directory sub)))))))

  (use-package denote-sequence
    :defer t
    :after denote
    :commands (denote-sequence
               denote-sequence-new-parent
               denote-sequence-new-child
               denote-sequence-new-child-of-current
               denote-sequence-new-sibling
               denote-sequence-new-sibling-of-current
               denote-sequence-rename-as-parent
               denote-sequence-reparent
               denote-sequence-reparent-recursive
               denote-sequence-find
               denote-sequence-find-dired
               denote-sequence-find-next-sibling
               denote-sequence-find-previous-sibling
               denote-sequence-link
               denote-sequence-dired
               denote-sequence-convert
               denote-sequence-view-hierarchy)
    :custom
    (denote-sequence-scheme 'alphanumeric-delimited)
    (denote-sequence-hierarchy-indentation 2)
    (denote-sequence-hierarchy-move-and-open t))

  (use-package denote-org
    :defer t
    :after (denote org)
    :commands (denote-org-link-to-heading
               denote-org-backlinks-for-heading
               denote-org-extract-org-subtree
               denote-org-convert-links-to-file-type
               denote-org-convert-links-to-denote-type
               denote-org-dblock-insert-files
               denote-org-dblock-insert-links
               denote-org-dblock-insert-backlinks
               denote-org-dblock-insert-missing-links
               denote-org-dblock-insert-files-as-headings))

  (use-package denote-journal
    :defer t
    :after denote
    :commands (denote-journal-new-entry
               denote-journal-new-or-existing-entry
               denote-journal-link-or-create-entry)
    :custom
    (denote-journal-directory (expand-file-name "journal" ar/org-directory))
    (denote-journal-title-format 'day-date-month-year))

  (use-package denote-journal-capture
    :defer t
    :after denote-journal
    :commands (denote-journal-capture-entry-for-date
               denote-journal-capture-entry-today
               denote-journal-capture-timestamp
               denote-journal-capture-insert-date))

  (use-package denote-regexp
    :defer t
    :after denote)

  (use-package denote-menu
    :defer t
    :after denote
    :commands (list-denotes
               denote-menu-filter
               denote-menu-filter-by-keyword
               denote-menu-filter-out-keyword
               denote-menu-clear-filters
               denote-menu-export-to-dired)
    :custom
    (denote-menu-show-file-signature t)
    (denote-menu-show-file-type t)
    :config
    (define-key denote-menu-mode-map (kbd "c") #'denote-menu-clear-filters)
    (define-key denote-menu-mode-map (kbd "/ r") #'denote-menu-filter)
    (define-key denote-menu-mode-map (kbd "/ k") #'denote-menu-filter-by-keyword)
    (define-key denote-menu-mode-map (kbd "/ o") #'denote-menu-filter-out-keyword)
    (define-key denote-menu-mode-map (kbd "e") #'denote-menu-export-to-dired))

  (use-package denote-merge
    :defer t
    :after denote
    :commands (denote-merge-file
               denote-merge-region
               denote-merge-region-plain
               denote-merge-region-plain-indented
               denote-merge-region-org-src
               denote-merge-region-org-quote
               denote-merge-region-org-example
               denote-merge-region-markdown-quote
               denote-merge-region-markdown-fenced-block)
    :custom
    (denote-merge-save-buffers nil)
    (denote-merge-kill-buffers nil))

  (use-package denote-solo
    :after denote
    :custom
    (denote-solo-directories
     `(("Zettelkasten" . ,ar/denote-zettelkasten-dir)
       ("Journal"      . ,(expand-file-name "journal" ar/org-directory))))
    :config
    (setq denote-solo-modeline-function
          (lambda (name)
            (concat " "
                    (propertize (concat (ar/org--icon #'nerd-icons-faicon "nf-fa-book" :v-adjust 0.02)
                                        " " name)
                                'face 'font-lock-string-face)
                    " ")))
    (denote-solo-mode 1))

  (use-package denote-review
    :defer t
    :after denote
    :commands (denote-review-set-date
               denote-review-display-list
               denote-review-set-date-dired-marked-files))

  (use-package denote-explore
    :defer t
    :after (denote denote-regexp)
    :commands (denote-explore-count-notes
               denote-explore-count-keywords
               denote-explore-list-keywords
               denote-explore-barchart-timeline
               denote-explore-barchart-keywords
               denote-explore-barchart-filetypes
               denote-explore-random-note
               denote-explore-random-regex
               denote-explore-random-link
               denote-explore-random-keyword
               denote-explore-random-signature
               denote-explore-duplicate-notes
               denote-explore-duplicate-notes-dired
               denote-explore-missing-links
               denote-explore-zero-keywords
               denote-explore-single-keywords
               denote-explore-rename-keyword
               denote-explore-sync-metadata
               denote-explore-isolated-files
               denote-explore-network
               denote-explore-network-regenerate
               denote-explore-barchart-degree
               denote-explore-barchart-backlinks)
    :custom
    (denote-explore-network-directory
     (ar/var-file "denote-explore/")))

  (use-package denote-wordcloud
    :defer t
    :after denote
    :commands (denote-wordcloud
               denote-wordcloud-list
               denote-wordcloud-list-by-frequency)
    :custom-face
    (denote-wordcloud-face-0 ((t (:foreground "${c.base0D}"))))
    (denote-wordcloud-face-1 ((t (:foreground "${c.base0A}"))))
    (denote-wordcloud-face-2 ((t (:foreground "${c.base0B}"))))
    (denote-wordcloud-face-3 ((t (:foreground "${c.base0C}"))))
    (denote-wordcloud-face-4 ((t (:foreground "${c.base0E}"))))
    (denote-wordcloud-face-5 ((t (:foreground "${c.base0F}"))))
    (denote-wordcloud-face-6 ((t (:foreground "${c.base09}"))))
    (denote-wordcloud-face-7 ((t (:foreground "${c.base08}"))))
    (denote-wordcloud-face-8 ((t (:foreground "${c.base16}"))))
    (denote-wordcloud-face-9 ((t (:foreground "${c.base12}")))))

  (use-package consult-denote
    :after (consult denote)
    :custom
    (consult-denote-grep-command #'consult-ripgrep)
    :config
    (consult-denote-mode 1))

  (use-package org-modern
    :hook (org-mode . org-modern-mode)
    :custom
    (org-modern-star 'replace)
    (org-modern-replace-stars '("◉" "○" "✸" "✿" "✤" "✜" "◇" "▷"))
    (org-modern-hide-stars nil)
    (org-modern-checkbox '((?X . "☑") (?- . "◧") (?\s . "☐")))
    (org-modern-tag t)
    (org-modern-priority t)
    (org-modern-keyword t)
    (org-modern-horizontal-rule t)
    (org-modern-block-name
     '(("src"        "»" "«")
       ("example"    "¶" "¶")
       ("quote"      "❝" "❞")
       ("verse"      "❝" "❞")
       ("center"     "≡" "≡")
       ("comment"    "⊘" "⊘")
       ("export"     "⇥" "⇤")
       ("latex"      "∫" "∫")
       ("theorem"    "∴" "∎")
       ("proof"      "∵" "∎")
       ("definition" "≝" "≝")
       ("warning"    "⚠" "⚠")
       ("note"       "✎" "✎")))
    (org-modern-list '((43 . "▸") (45 . "–") (42 . "•")))
    (org-modern-table t)
    (org-modern-table-vertical 1)
    (org-modern-table-horizontal nil)
    (org-modern-timestamp nil)
    (org-modern-progress nil))

  (ar/define-large-file-guard org-modern-mode)

  (use-package org-appear
    :defer t
    :hook (org-mode . org-appear-mode)
    :custom
    (org-appear-autoemphasis t)
    (org-appear-autolinks nil)
    (org-appear-autosubmarkers t))

  (with-eval-after-load 'org
    (add-hook 'org-mode-hook #'toc-org-mode))

  (use-package ox-clip
    :defer t
    :commands (ox-clip-formatted-copy))

  (use-package org-cliplink
    :defer t
    :commands (org-cliplink))

  (use-package ob-async
    :defer t
    :after org)

  (with-eval-after-load 'ob-async
    (add-to-list 'ob-async-no-async-languages-alist "jupyter-python"))

  (use-package evil-org
    :after org
    :hook (org-mode . evil-org-mode)
    :config
    (require 'evil-org-agenda)
    (evil-org-agenda-set-keys))

  ;; Structure templates and Babel lazy-loading.
  (with-eval-after-load 'org
    (require 'org-tempo)
    (dolist (pair '(("sh" . "src shell")
                    ("el" . "src emacs-lisp")
                    ("py" . "src python")
                    ("jp" . "src jupyter-python")
                    ("dot" . "src dot")
                    ("plantuml" . "src plantuml")
                    ("tex" . "src latex")
                    ("yml" . "src yaml")
                    ("kbd" . "src kbd")
                    ("kdl" . "src kdl")))
      (add-to-list 'org-structure-template-alist pair))

    (defvar ar/org-babel-mode-alist
      '((c . C) (cpp . C) (C++ . C) (D . C)
        (elisp . emacs-lisp) (sh . shell) (bash . shell)
        (matlab . octave) (rust . rustic-babel) (amm . ammonite))
      "Alist mapping divergent block headers to their `ob-*' package names.")

    (setq org-babel-default-header-args:jupyter-python
          '((:async . "yes")
            (:session . "py")))

    (defun ar/org--babel-lazy-load (lang)
      "Lazy load the babel package for LANG and register it."
      (cl-check-type lang (or symbol null))
      (when lang
        (let* ((babel-lang
                (if (string-prefix-p "jupyter-" (symbol-name lang))
                    'jupyter
                  lang))
               (already-enabled
                (cdr (assq babel-lang org-babel-load-languages)))
               (loaded
                (if (eq babel-lang 'jupyter)
                    (require 'ob-jupyter nil t)
                  (unless already-enabled
                    (or (require (intern (format "ob-%s" babel-lang)) nil t)
                        (require babel-lang nil t))))))
          (when loaded
            (if (eq babel-lang 'jupyter)
                (setq org-babel-load-languages
                      (append (assq-delete-all 'jupyter
                                               org-babel-load-languages)
                              '((jupyter . t))))
              (unless already-enabled
                (add-to-list 'org-babel-load-languages
                             (cons babel-lang t) t)))
            (when (and (eq babel-lang 'jupyter)
                       (fboundp 'org-babel-jupyter-make-local-aliases))
              (org-babel-jupyter-make-local-aliases)))
          loaded)))

    (define-advice org-babel-exp-src-block (:before (&optional element) lazy-load-export)
      "Lazy load a babel package when a block is processed during exporting."
      (let* ((info (org-babel-get-src-block-info nil element))
             (lang (nth 0 info))
             (lang (cond ((symbolp lang) lang) ((stringp lang) (intern lang))))
             (lang (or (cdr (assq lang ar/org-babel-mode-alist)) lang)))
        (ar/org--babel-lazy-load lang)))

    (defvar ar/org--lazy-load-attempted (make-hash-table :test 'equal)
      "Languages `org-src-get-lang-mode' has already tried to lazy load.")

    (define-advice org-src-get-lang-mode (:before (lang) lazy-load-syntax)
      "Lazy load a babel package to ensure syntax highlighting in edit buffers."
      (let ((lang-str (if (stringp lang) lang (symbol-name lang))))
        (unless (or (cdr (assoc-string lang-str org-src-lang-modes))
                    (gethash lang-str ar/org--lazy-load-attempted))
          (puthash lang-str t ar/org--lazy-load-attempted)
          (ar/org--babel-lazy-load (intern lang-str)))))

    (define-advice org-babel-confirm-evaluate (:after-while (info) lazy-load-execute)
      "Load babel libraries lazily when babel blocks are executed."
      (let* ((lang (nth 0 info))
             (lang (cond ((symbolp lang) lang) ((stringp lang) (intern lang))))
             (lang (or (cdr (assq lang ar/org-babel-mode-alist)) lang)))
        (ar/org--babel-lazy-load lang)
        t))

    (advice-add #'org-babel-do-load-languages :override #'ignore))

  (defun ar/org-src-simplify-buffer-name (_org-buffer-name lang)
    "Simplify Org source edit buffer names to `*Src LANG*'."
    (if (and (boundp 'org-src--source-type)
             (eq org-src--source-type 'example))
        "*Org Example*"
      (format "*Src %s*" (or lang "text"))))

  (with-eval-after-load 'org-src
    (advice-add #'org-src--construct-edit-buffer-name
                :override #'ar/org-src-simplify-buffer-name))

  (autoload #'denote-org-capture "denote" nil t)
  (autoload #'denote-rename-file-keywords "denote" nil t)
  (autoload #'denote-dired "denote" nil t)
  (autoload #'denote-sequence-reparent "denote-sequence" nil t)
  (autoload #'list-denotes "denote-menu" nil t)

  ;; Denote notes leader tree (SPC n).
  (ar/global-leader
    "n"     '(:ignore t :wk "notes")
    "n n"   '(denote :wk "New note")
    "n N"   '(denote-subdirectory :wk "New note in subdir")
    "n t"   '(denote-type :wk "New note (choose type)")
    "n r"   '(denote-rename-file :wk "Rename file")
    "n R"   '(denote-rename-file-using-front-matter :wk "Rename from front matter")
    "n k"   '(denote-rename-file-keywords :wk "Edit keywords")
    "n d"   '(denote-dired :wk "Denote dired")
    "n f"   '(consult-denote-find :wk "Find note")
    "n s"   '(consult-denote-grep :wk "Search contents")
    "n l"   '(denote-link :wk "Insert link")
    "n i"   '(denote-link-or-create :wk "Insert link or create")
    "n b"   '(denote-backlinks :wk "Backlinks")
    "n j"   '(denote-journal-new-or-existing-entry :wk "Journal (today)")
    "n J"   '(denote-journal-new-entry :wk "New journal entry")
    "n q"   '(:ignore t :wk "sequence")
    "n q n" '(denote-sequence :wk "New sequence")
    "n q p" '(denote-sequence-new-parent :wk "New parent")
    "n q c" '(denote-sequence-new-child-of-current :wk "New child (current)")
    "n q b" '(denote-sequence-new-sibling-of-current :wk "New sibling (current)")
    "n q f" '(denote-sequence-find :wk "Find relative")
    "n q l" '(denote-sequence-link :wk "Link to sequence")
    "n q r" '(denote-sequence-reparent :wk "Reparent file")
    "n q v" '(denote-sequence-view-hierarchy :wk "View hierarchy")
    "n S"   '(:ignore t :wk "silo")
    "n S s" '(denote-silo-select-silo-then-command :wk "Silo dispatch")
    "n S o" '(denote-silo-open-or-create :wk "Open/create silo")
    "n S n" '(denote-silo-create-note :wk "New note in silo")
    "n S d" '(denote-silo-dired :wk "Silo dired")
    "n S l" '(denote-solo-switch :wk "Switch solo context")
    "n e"   '(:ignore t :wk "explore")
    "n e c" '(denote-explore-count-notes :wk "Count notes")
    "n e k" '(denote-explore-count-keywords :wk "Count keywords")
    "n e L" '(denote-explore-list-keywords :wk "List keywords")
    "n e f" '(denote-explore-barchart-filetypes :wk "Filetypes barchart")
    "n e w" '(denote-explore-barchart-keywords :wk "Keywords barchart")
    "n e t" '(denote-explore-barchart-timeline :wk "Timeline barchart")
    "n e r" '(denote-explore-random-note :wk "Random note")
    "n e x" '(denote-explore-random-regex :wk "Random regex")
    "n e l" '(denote-explore-random-link :wk "Random link")
    "n e K" '(denote-explore-random-keyword :wk "Random keyword")
    "n e S" '(denote-explore-random-signature :wk "Random signature")
    "n e d" '(denote-explore-duplicate-notes :wk "Duplicate notes")
    "n e m" '(denote-explore-missing-links :wk "Missing links")
    "n e z" '(denote-explore-zero-keywords :wk "Zero keywords")
    "n e s" '(denote-explore-single-keywords :wk "Single keywords")
    "n e R" '(denote-explore-rename-keyword :wk "Rename keyword")
    "n e y" '(denote-explore-sync-metadata :wk "Sync metadata")
    "n e i" '(denote-explore-isolated-files :wk "Isolated files")
    "n e n" '(denote-explore-network :wk "Generate network")
    "n e g" '(denote-explore-network-regenerate :wk "Regenerate network")
    "n e G" '(denote-explore-barchart-degree :wk "Degree barchart")
    "n e b" '(denote-explore-barchart-backlinks :wk "Backlinks barchart")
    "n e W" '(denote-wordcloud :wk "Wordcloud")
    "n e F" '(denote-wordcloud-list-by-frequency :wk "Wordcloud (frequency)")
    "n m"   '(:ignore t :wk "manage")
    "n m m" '(list-denotes :wk "Tabulated menu")
    "n m f" '(denote-merge-file :wk "Merge file")
    "n m r" '(denote-merge-region :wk "Merge region")
    "n m q" '(denote-merge-region-org-quote :wk "Merge region (quote)")
    "n m v" '(denote-review-display-list :wk "Review list")
    "n m u" '(denote-review-set-date :wk "Update review date"))

  (defun ar/org-agenda-dashboard ()
    "Open the `d' dashboard custom agenda."
    (interactive)
    (org-agenda nil "d"))

  (defun ar/org-open-inbox ()
    "Visit the capture inbox."
    (interactive)
    (find-file ar/org-inbox-file))

  (defun ar/org-open-tasks ()
    "Visit the main task list."
    (interactive)
    (find-file ar/org-tasks-file))

  (ar/global-leader
    "o"     '(:ignore t :wk "open")
    "o c"   '(org-capture :wk "Capture")
    "o L"   '(org-store-link :wk "Store link")
    "o g"   '(:ignore t :wk "agenda")
    "o g a" '(org-agenda :wk "Agenda dispatcher")
    "o g d" '(ar/org-agenda-dashboard :wk "Dashboard")
    "o A"   '(ar/org-agenda-dashboard :wk "Dashboard")
    "o g m" '(org-tags-view :wk "Tags search")
    "o g t" '(org-todo-list :wk "Global TODO list")
    "o g v" '(consult-org-heading :wk "Fuzzy heading jump")
    "o g h" '(consult-org-agenda :wk "Fuzzy agenda heading")
    "o g i" '(ar/org-open-inbox :wk "Open inbox")
    "o g T" '(ar/org-open-tasks :wk "Open tasks")
    "o k"   '(:ignore t :wk "clock")
    "o k i" '(org-clock-in :wk "Clock in")
    "o k l" '(org-clock-in-last :wk "Clock in last")
    "o k o" '(org-clock-out :wk "Clock out")
    "o k g" '(org-clock-goto :wk "Go to clock")
    "o k x" '(org-clock-cancel :wk "Cancel clock"))

  (with-eval-after-load 'org
    (general-define-key
     :states '(normal insert visual emacs)
     :keymaps 'org-mode-map
     :prefix "SPC m"
     :global-prefix "C-SPC m"
     "t"   '(org-todo :wk "Todo state")
     "s"   '(org-schedule :wk "Schedule")
     "d"   '(org-deadline :wk "Deadline")
     "."   '(org-time-stamp :wk "Timestamp")
     "p"   '(org-priority :wk "Priority")
     "T"   '(org-set-tags-command :wk "Tags")
     "r"   '(org-refile :wk "Refile")
     "a"   '(org-archive-subtree-default :wk "Archive")
     "i"   '(org-id-get-create :wk "Create ID")
     "l"   '(org-insert-link :wk "Insert link")
     "e"   '(org-export-dispatch :wk "Export")
     "c"   '(:ignore t :wk "clock")
     "c i" '(org-clock-in :wk "Clock in")
     "c o" '(org-clock-out :wk "Clock out")
     "c r" '(org-clock-report :wk "Clock report")))

  (when (locate-library "org-src-context")
    (with-eval-after-load 'org
      (require 'org-src-context)))

  (use-package org-timegrid
    :bind ("C-c a c" . org-timegrid-week)
    :init
    (setq org-timegrid-org-capture-file (expand-file-name "calendar.org" ar/org-directory)
          org-timegrid-org-tag-color-alist
          '(("work" . indigo) ("personal" . green)))
    :config
    (require 'org-timegrid-org))

  (use-package org-timegrid-agenda
    :after org-agenda
    :config
    (org-timegrid-agenda-mode 1))

  (provide 'org-config)
  ;;; org-config.el ends here
''
