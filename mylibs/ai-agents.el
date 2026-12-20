;;; ai-agents.el --- Coding agents and LLM backends in Emacs -*- lexical-binding: t; -*-

;; Three ways in, one key prefix (C-c i):
;;
;;   claude-code-ide (manzaltu) : Claude Code in an eat terminal, plus an MCP
;;       bridge that hands it Emacs' own view of the project (xref, imenu,
;;       project files, flymake/eglot diagnostics) and shows its edits in
;;       ediff.  Lives next to claude-code.el (stevemolitor, `C-x p C',
;;       claude-code-multi.el); the two do not share buffers.
;;   agent-shell (xenodium) : any agent that speaks ACP (Agent Client
;;       Protocol) in a native Emacs buffer.  Only the agents whose adapter is
;;       installed are offered (claude-agent-acp, codex-acp, pi-acp, opencode,
;;       vibe-acp, kimi); the adapters come from nix-config, home/modules/
;;       llm-agents.nix (`programs.llm-agents.acp.enable').
;;   gptel : API backends beside the Claude one from emacs.org — Mistral,
;;       DeepSeek, Z.ai (GLM Coding Plan), Moonshot (Kimi), OpenRouter.
;;       Model lists are fetched from each provider: `rb-ai-gptel-refresh-models'.
;;
;; Packages come from nix-config (home/modules/emacs.nix): agent-shell from
;; nixpkgs, claude-code-ide through nvfetcher.  Hence `:ensure nil'.
;;
;; Keys never live here: auth-source (emacs.org, « Authentication »), in
;; practice one line per API host in ~/.authinfo.gpg, like the Anthropic key:
;;   machine api.mistral.ai password KEY
;;   api.anthropic.com  api.mistral.ai  api.deepseek.com  api.z.ai
;;   api.moonshot.ai    openrouter.ai
;; Claude Code and Codex use their own subscription login (Claude Max,
;; ChatGPT), not an API key.

;;; Code:

(require 'auth-source)
(require 'map)
(require 'seq)
(require 'url) ; `url-request-extra-headers' must be special here
;; Loaded up front so that `setf' on gptel's struct accessors expands right
;; when this file is loaded from source.
(require 'gptel)

(declare-function gptel-make-openai "gptel-openai")
(declare-function gptel-get-backend "gptel")
(declare-function gptel-backend-models "gptel")
(declare-function gptel-backend-host "gptel")
(declare-function gptel-backend-endpoint "gptel")
(declare-function gptel-backend-protocol "gptel")
(declare-function gptel-backend-name "gptel")
(declare-function agent-shell-mistral-make-authentication
                  "agent-shell-mistral")
(declare-function claude-code-ide-emacs-tools-setup
                  "claude-code-ide-emacs-tools")
(declare-function agent-shell-anthropic-make-authentication
                  "agent-shell-anthropic")
(declare-function agent-shell-openai-make-authentication
                  "agent-shell-openai")
(declare-function agent-shell--make-default-agent-configs
                  "agent-shell")
(defvar agent-shell-agent-configs)
(defvar agent-shell-anthropic-authentication)
(defvar agent-shell-openai-authentication)
(defvar agent-shell-mistral-authentication)

;;;; Secrets

(defun rb-ai-secret (host)
  "API key for HOST from auth-source, or nil when there is none."
  (auth-source-pick-first-password :host host))

(defun rb-ai--key-fn (host)
  "A function returning the key for HOST, failing with a clear message."
  (lambda ()
    (or (rb-ai-secret host)
        (user-error
         "No API key for %s in auth-source (~/.authinfo.gpg)"
         host))))

;;;; Prefix map

(defvar rb-ai-map (make-sparse-keymap)
  "Coding agents: claude-code-ide, agent-shell.")
(global-set-key (kbd "C-c i") rb-ai-map)

;; Bound here rather than with use-package's `:bind :map', which would wait
;; for the package to load; `:commands' below autoloads them.
(define-key rb-ai-map (kbd "c") #'claude-code-ide-menu)
(define-key rb-ai-map (kbd "C") #'claude-code-ide)
(define-key rb-ai-map (kbd "i") #'agent-shell)
(define-key
 rb-ai-map (kbd "a") #'agent-shell-anthropic-start-claude-code)
(define-key rb-ai-map (kbd "o") #'agent-shell-openai-start-codex)

;;;; claude-code-ide

;; `--ide' because llm-agents.nix sets CLAUDE_CODE_AUTO_CONNECT_IDE=false
;; (so plain `claude' in a terminal stays out of Emacs): this package
;; starts its own MCP server and the CLI must still attach to it.
(use-package
 claude-code-ide
 :ensure nil
 :commands
 (claude-code-ide
  claude-code-ide-menu
  claude-code-ide-continue
  claude-code-ide-resume
  claude-code-ide-list-sessions)
 :custom
 (claude-code-ide-terminal-backend 'eat)
 (claude-code-ide-cli-extra-flags "--ide")
 (claude-code-ide-use-side-window t)
 (claude-code-ide-window-side 'right)
 (claude-code-ide-window-width 100)
 :config
 ;; xref, imenu, project and diagnostics tools exposed to Claude over MCP.
 (claude-code-ide-emacs-tools-setup))

;;;; agent-shell

(defconst rb-ai--acp-command-vars
  '((claude-code . agent-shell-anthropic-claude-acp-command)
    (codex . agent-shell-openai-codex-acp-command)
    (opencode . agent-shell-opencode-acp-command)
    (pi . agent-shell-pi-acp-command)
    (mistral-vibe . agent-shell-mistral-acp-command)
    (kimi . agent-shell-kimi-acp-command))
  "Agent identifier → variable holding its ACP command.")

(defun rb-ai--agent-installed-p (config)
  "Non-nil when the ACP command of agent CONFIG is on `exec-path'."
  (let ((var
         (alist-get
          (map-elt config :identifier) rb-ai--acp-command-vars)))
    (and var
         (boundp var)
         (executable-find (car (symbol-value var))))))

(defun rb-ai-agent-configs ()
  "Configs of the installed agents only.
Works with both shapes of `agent-shell-agent-configs': the list of
alists of older releases, and the makers (functions) of newer ones."
  (seq-filter
   #'rb-ai--agent-installed-p
   (mapcar
    (lambda (c)
      (if (functionp c)
          (funcall c)
        c))
    (if (fboundp 'agent-shell-default-agent-config-makers)
        (agent-shell-default-agent-config-makers)
      (agent-shell--make-default-agent-configs)))))

(use-package
 agent-shell
 :ensure nil
 :commands
 (agent-shell
  agent-shell-anthropic-start-claude-code
  agent-shell-openai-start-codex)
 :config
 ;; Subscription logins (Claude Max, ChatGPT): the package defaults, kept
 ;; explicit so an API key never gets billed by accident.
 (setq
  agent-shell-anthropic-authentication (agent-shell-anthropic-make-authentication :login t)
  agent-shell-openai-authentication (agent-shell-openai-make-authentication :login t))
 (with-eval-after-load 'agent-shell-mistral
   (setq agent-shell-mistral-authentication
         (agent-shell-mistral-make-authentication
          :api-key (rb-ai--key-fn "api.mistral.ai"))))
 ;; Computed once, at load: after installing an adapter, M-x
 ;; rb-ai-agent-shell-rescan.
 (setq agent-shell-agent-configs (rb-ai-agent-configs)))

(defun rb-ai-agent-shell-rescan ()
  "Recompute the agents offered by `agent-shell' from the installed adapters."
  (interactive)
  (setq agent-shell-agent-configs (rb-ai-agent-configs))
  (message "agent-shell: %s"
           (mapconcat (lambda (c)
                        (symbol-name (map-elt c :identifier)))
                      agent-shell-agent-configs
                      " ")))

;;;; gptel backends

(defconst rb-ai-gptel-providers
  ;; name        host               chat endpoint                          models (until refreshed)
  '(("Mistral"
     "api.mistral.ai"
     "/v1/chat/completions"
     (mistral-large-latest codestral-latest))
    ("DeepSeek"
     "api.deepseek.com"
     "/chat/completions"
     (deepseek-chat))
    ("Z.ai"
     "api.z.ai"
     "/api/coding/paas/v4/chat/completions"
     (glm-4.6))
    ("Kimi" "api.moonshot.ai" "/v1/chat/completions" (kimi-latest))
    ("OpenRouter"
     "openrouter.ai"
     "/api/v1/chat/completions"
     (deepseek/deepseek-chat)))
  "OpenAI-compatible gptel backends: name, host, endpoint, starter models.
The starter models only make the backend selectable; run
`rb-ai-gptel-refresh-models' for the provider's current list.")

(with-eval-after-load 'gptel
  (pcase-dolist (`(,name ,host ,endpoint ,models)
                 rb-ai-gptel-providers)
    (gptel-make-openai
     name
     :host host
     :endpoint endpoint
     :stream t
     :key (rb-ai--key-fn host)
     :models models)))

(defun rb-ai--add-claude-models ()
  "Offer the current Claude models in the Claude backend of emacs.org."
  (when-let* ((claude
               (alist-get "Claude" gptel--known-backends
                          nil
                          nil
                          #'equal)))
    (setf (gptel-backend-models claude)
          (seq-uniq
           (append
            '(claude-opus-5-5
              claude-sonnet-5-5 claude-haiku-5-5)
            (gptel-backend-models claude))))))

;; The Claude backend is created by emacs.org, possibly after this file.
(if after-init-time
    (rb-ai--add-claude-models)
  (add-hook 'after-init-hook #'rb-ai--add-claude-models))

(defun rb-ai--models-url (backend)
  "The /models URL next to BACKEND's chat endpoint."
  (format "%s://%s%s"
          (gptel-backend-protocol backend)
          (gptel-backend-host backend)
          (replace-regexp-in-string
           "chat/completions\\'"
           "models"
           (gptel-backend-endpoint backend))))

(defun rb-ai-gptel-refresh-models (name)
  "Replace the models of gptel backend NAME with the provider's own list."
  (interactive (list
                (completing-read "Backend: "
                                 (mapcar #'car rb-ai-gptel-providers)
                                 nil t)))
  (require 'gptel)
  (let* ((backend (gptel-get-backend name))
         (key (funcall (rb-ai--key-fn (gptel-backend-host backend))))
         (url-request-extra-headers
          `(("Authorization" . ,(concat "Bearer " key))))
         (buf
          (url-retrieve-synchronously
           (rb-ai--models-url backend) t t 30)))
    (unless buf
      (user-error "%s: no answer from %s"
                  name
                  (rb-ai--models-url backend)))
    (let* ((json
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "^$")
              (prog1 (json-parse-buffer
                      :object-type 'alist
                      :array-type 'list)
                (kill-buffer))))
           (ids
            (sort (mapcar
                   (lambda (m) (intern (alist-get 'id m)))
                   (alist-get 'data json))
                  #'string<)))
      (unless ids
        (user-error "%s: empty model list" name))
      (setf (gptel-backend-models backend) ids)
      (message "%s: %d models" name (length ids)))))

(define-key rb-ai-map (kbd "m") #'rb-ai-gptel-refresh-models)
(define-key rb-ai-map (kbd "r") #'rb-ai-agent-shell-rescan)

(provide 'ai-agents)
;;; ai-agents.el ends here
