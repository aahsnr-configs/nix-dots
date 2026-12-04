{...}: ''
  ;;; llm-config.el --- Google Gemini integrations (agent-shell ACP + gptel) -*- lexical-binding: t; -*-

  ;;; Commentary:

  ;; Explicitly invoked Google Gemini clients (never started automatically on boot):
  ;; - `agent-shell': Gemini CLI via ACP (`gemini --experimental-acp') and
  ;;   Antigravity CLI via ACP (`agy acp').
  ;; - `gptel': direct Gemini API backend (`gptel-make-gemini'), supporting
  ;;   streaming, multimodal links, `gptel-quick', `gptel-magit', and `ob-gptel'.
  ;;
  ;; Leader keybindings live in keybinds-config under `SPC o a'.
  ;; Credentials are never stored in this repository:
  ;; - Gemini CLI: authenticate via Google OAuth (`gemini') or `GEMINI_API_KEY'.
  ;; - Antigravity: authenticate via `agy' Google login.
  ;; - gptel: reads `GEMINI_API_KEY' or `auth-source'
  ;;   (`machine generativelanguage.googleapis.com login apikey password ...').

  ;;; Code:

  (declare-function agent-shell-google-start-gemini "agent-shell-google")
  (declare-function agent-shell-google-make-gemini-config "agent-shell-google")
  (declare-function agent-shell-google-make-authentication "agent-shell-google")
  (declare-function agent-shell-antigravity-start-agent "agent-shell-antigravity")
  (declare-function agent-shell-antigravity-make-agent-config "agent-shell-antigravity")
  (declare-function agent-shell-antigravity-make-authentication "agent-shell-antigravity")
  (declare-function gptel-make-gemini "gptel-gemini")
  (declare-function gptel-api-key-from-auth-source "gptel")
  (declare-function gptel-menu "gptel-transient")
  (declare-function gptel-rewrite "gptel-rewrite")
  (declare-function gptel-add "gptel-context")

  (defvar agent-shell-agent-configs)
  (defvar agent-shell-preferred-agent-config)
  (defvar agent-shell-google-authentication)
  (defvar agent-shell-antigravity-authentication)
  (defvar gptel-backend)

  (defun ar/llm-read-secret-file (path)
    "Return trimmed contents of secret file PATH if readable and non-empty, else nil."
    (when (file-readable-p path)
      (let ((value (string-trim
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string)))))
        (unless (string-empty-p value)
          value))))

  (defun ar/llm-check-prerequisites ()
    "Report external program availability for the configured Gemini LLM clients.
  Does not inspect login state, credentials, or network availability."
    (interactive)
    (with-help-window "*LLM prerequisites*"
      (princ "Gemini LLM integration: external executable checks\n\n")
      (dolist (program '("gemini" "agy" "curl" "git"))
        (princ (format "%-13s %s\n" program
                       (or (executable-find program) "NOT FOUND"))))
      (princ (format "\n%-13s %s\n" "GEMINI_API_KEY"
                     (cond
                      ((let ((k (getenv "GEMINI_API_KEY"))) (and k (not (string-empty-p k))))
                       "SET (env)")
                      ((file-readable-p "/run/agenix/gemini-api-key")
                       "SET (/run/agenix/gemini-api-key)")
                      (t "unset (auth-source/OAuth)"))))
      (princ "\nGemini CLI (ACP): run `gemini' once to authenticate with Google OAuth.\n")
      (princ "Antigravity (ACP): authenticate via `agy'.\n")
      (princ "gptel (Gemini API): set GEMINI_API_KEY, enable nixDots.secrets.geminiApiKey, or use ~/.authinfo.gpg.\n")))

  (defun ar/llm-gemini-key ()
    "Resolve Gemini API key from GEMINI_API_KEY, agenix secret file, or `auth-source'."
    (or (let ((env-key (getenv "GEMINI_API_KEY")))
          (and env-key (not (string-empty-p env-key)) env-key))
        (ar/llm-read-secret-file "/run/agenix/gemini-api-key")
        (gptel-api-key-from-auth-source "generativelanguage.googleapis.com" "apikey")))

  (defun ar/llm-gemini-agent ()
    "Start an interactive Gemini CLI ACP session in `agent-shell'."
    (interactive)
    (require 'agent-shell)
    (call-interactively #'agent-shell-google-start-gemini))

  (defun ar/llm-antigravity-agent ()
    "Start an interactive Antigravity (`agy acp') session in `agent-shell'."
    (interactive)
    (require 'agent-shell)
    (call-interactively #'agent-shell-antigravity-start-agent))

  ;; agent-shell (ACP): restricted to Google Gemini CLI + Antigravity CLI.
  (use-package agent-shell
    :commands (agent-shell
               agent-shell-google-start-gemini
               agent-shell-antigravity-start-agent)
    :config
    (setq agent-shell-google-authentication
          (if (or (let ((k (getenv "GEMINI_API_KEY"))) (and k (not (string-empty-p k))))
                  (ar/llm-read-secret-file "/run/agenix/gemini-api-key"))
              (agent-shell-google-make-authentication :api-key #'ar/llm-gemini-key)
            (agent-shell-google-make-authentication :login t))
          agent-shell-antigravity-authentication
          (agent-shell-antigravity-make-authentication :login t)
          agent-shell-agent-configs
          (list #'agent-shell-google-make-gemini-config
                #'agent-shell-antigravity-make-agent-config)
          agent-shell-preferred-agent-config
          '(preselect . gemini-cli)))

  ;; gptel on-demand helpers.
  (defun ar/llm-gptel-menu ()
    "Open gptel's transient menu on demand."
    (interactive)
    (require 'gptel)
    (require 'gptel-transient)
    (call-interactively #'gptel-menu))

  (defun ar/llm-gptel-rewrite ()
    "Rewrite a selected region through gptel on demand."
    (interactive)
    (require 'gptel)
    (require 'gptel-rewrite)
    (call-interactively #'gptel-rewrite))

  (defun ar/llm-gptel-add ()
    "Add a buffer, region, or selected Dired files to gptel context."
    (interactive)
    (require 'gptel)
    (require 'gptel-context)
    (call-interactively #'gptel-add))

  ;; gptel: native Google Gemini backend (`gptel-make-gemini').
  (use-package gptel
    :commands (gptel gptel-send gptel-add gptel-add-file gptel-menu)
    :custom
    (gptel-default-mode 'org-mode)
    (gptel-use-header-line t)
    (gptel-confirm-tool-calls t)
    (gptel-track-media t)
    (gptel-model 'gemini-pro-latest)
    (gptel-directives
     '((default . "You are a large language model living in Emacs and a helpful assistant. Respond concisely.")
       (programming . "You are an experienced software engineer. Reply with code only, no explanations unless asked.")
       (writing . "You are a professional writing assistant. Improve clarity, flow and correctness.")))
    :config
    (require 'gptel-gemini)
    (setq gptel-backend
          (gptel-make-gemini "Gemini"
            :key #'ar/llm-gemini-key
            :stream t)))

  (provide 'llm-config)
  ;;; llm-config.el ends here
''
