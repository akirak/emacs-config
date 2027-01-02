;;; akirak-omp.el --- Integration with Oh My Pi coding agent -*- lexical-binding: t -*-

;; Copyright (C) 2026 Akira Komamura

;; Author: Akira Komamura <akira.komamura@gmail.com>
;; Version: 0.1
;; URL: https://github.com/akirak/emacs-config
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Assisted-by: pi:deepseek-v4.1-flash

;; This file is not part of GNU Emacs.

;;; License:

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Integration with the omp (Oh My Pi) coding agent, a fork of Pi.
;; `akirak-omp-transient' mirrors `akirak-pi-transient', so omp sessions can be
;; started in a project directory from `akirak-shell-transient'.

;;; Code:

(require 'akirak-agent)
(require 'akirak-transient)
(require 'akirak-shell)
(require 'akirak-ai-model)

(defconst akirak-omp-slash-commands
  '("/add-dir"
    "/advisor"
    "/agents"
    "/branch"
    "/browser"
    "/btw"
    "/changelog"
    "/cleanse"
    "/clear"
    "/collab"
    "/commit"
    "/compact"
    "/computer"
    "/context"
    "/copy"
    "/debug"
    "/delete"
    "/dirs"
    "/dump"
    "/effort"
    "/exit"
    "/export"
    "/extended-context"
    "/extensions"
    "/fast"
    "/force"
    "/forget-approvals"
    "/fork"
    "/fresh"
    "/git"
    "/goal"
    "/guided-goal"
    "/handoff"
    "/hotkeys"
    "/hub"
    "/jobs"
    "/join"
    "/leave"
    "/live"
    "/local"
    "/login"
    "/logout"
    "/loop"
    "/marketplace"
    "/mcp"
    "/memory"
    "/model"
    "/modelpreset"
    "/move"
    "/new"
    "/omfg"
    "/open"
    "/pause"
    "/pin"
    "/plan"
    "/plan-review"
    "/plugins"
    "/prewalk"
    "/queue"
    "/quit"
    "/ratchet"
    "/record"
    "/reload-plugins"
    "/remove-dir"
    "/rename"
    "/restart"
    "/resume"
    "/retry"
    "/security"
    "/session"
    "/settings"
    "/setup"
    "/shake"
    "/share"
    "/skillful"
    "/skills"
    "/slow"
    "/ssh"
    "/stats"
    "/switch"
    "/tan"
    "/todo"
    "/tools"
    "/trace"
    "/tree"
    "/unpin"
    "/usage"
    "/vibe"
    "/wt"))

(defcustom akirak-omp-executable "omp"
  "Path to the omp executable."
  :type 'file)

(defcustom akirak-omp-default-args nil
  "Extra arguments passed to omp before the arguments set by the transient."
  :type '(repeat string))

(defcustom akirak-omp-environment
  ;; Suppress flickering.
  '("PI_MAX_FPS=10"
    "PI_MOTION=none")
  "The `process-environment' value for omp."
  :type '(repeat string))

(defvar akirak-omp-directory nil
  "Directory in which the next omp session is started.")

(defconst akirak-omp-provider-list
  '(;; Core providers
    "anthropic"
    "openai"
    "openai-codex"
    "google"
    "google-vertex"
    "groq"
    "openrouter"
    "mistral"
    "xai"
    "xai-oauth"
    "github-copilot"
    "cursor"
    "azure"
    "amazon-bedrock"
    ;; Additional hosted providers
    "abliteration"
    "arkanecloud"
    "aiand"
    "cerebras"
    "alibaba-token-plan"
    "baseten"
    "bedrock-mantle"
    "chutes"
    "commandcode"
    "coralbricks"
    "deepinfra"
    "deepseek"
    "siliconflow"
    "siliconflow-cn"
    "fireworks"
    "together"
    "modular"
    "typesafe"
    "coreweave"
    "nvidia"
    "devin"
    "gmi-cloud"
    "huggingface"
    "inception"
    "kiro"
    "moonshot"
    "stepfun"
    "helmcode"
    "meta"
    "nanogpt"
    "novita"
    "venice"
    "vercel-ai-gateway"
    "cloudflare-ai-gateway"
    "cloudflare-workers-ai"
    "liquid"
    "nace"
    "snowflake"
    "litellm"
    "bifrost"
    "modal"
    "kilo"
    "zai"
    "zenmux"
    "zhipu-coding-plan"
    "umans"
    "qianfan"
    "qwen-portal"
    "refuseless"
    "synthetic"
    "minimax-code"
    "minimax-code-cn"
    "minimax"
    "alibaba-coding-plan"
    "sakana"
    "sambanova"
    "scaleway"
    "otari"
    "verda"
    "aimlapi"
    "gitlab-duo"
    "gitlab-duo-agent"
    "opencode-zen"
    "opencode-go"
    "cline-pass"
    "factory-droid"
    "firepass"
    "wafer-serverless"
    "xiaomi"
    "xiaomi-token-plan-ams"
    "xiaomi-token-plan-cn"
    "xiaomi-token-plan-sgp"
    "ollama-cloud"
    "yolo-auto"
    "charm-hyper"
    "singularityapi-dev"
    "singularityapi-tech"
    "kimi-code"
    "kimi-code-global"
    "muse-code"
    ;; Built-in local engines
    "ollama"
    "lm-studio"
    "llama.cpp"
    "vllm"
    "apple")
  "Model providers supported by omp.

The list is based on the provider tables in the omp documentation:
https://github.com/can1357/oh-my-pi/blob/main/docs/providers.md")

(defcustom akirak-omp-provider nil
  "Provider used for the model selector passed to omp.

The value is normally one of `akirak-omp-provider-list', but a custom
provider defined in omp's own configuration can also be used.  omp
selects a provider as part of the \"PROVIDER/MODEL\" selector passed via
\"--model\", so this variable only takes effect together with
`akirak-omp-model'.

When this is nil, the selector has no provider and omp infers one from the
model, or uses the provider from its own configuration."
  :type '(choice (const :tag "Default" nil)
                 string))

(transient-define-infix akirak-omp-set-provider ()
  :class 'akirak-transient-choice-variable
  :variable 'akirak-omp-provider
  :description "Provider"
  :prompt "Select a provider: "
  :choices (lambda () akirak-omp-provider-list))

(defcustom akirak-omp-model nil
  "Model passed to omp via \"--model\".

The model is combined with `akirak-omp-provider' into the
\"PROVIDER/MODEL\" selector that omp expects.  A value that already
contains a slash is used as-is.

When this is nil, omp uses the model from its own configuration."
  :type '(choice (const :tag "Default" nil)
                 string))

(defvar akirak-omp--model-cache nil
  "Cache of the (PROVIDER . MODEL) entries reported by `omp models'.

The value is nil until the list has been retrieved from omp.  Entries are
only cached when omp reports at least one model, so the list is retrieved
again after logging in to a provider.")

(defun akirak-omp--fetch-model-entries ()
  "Return a list of (PROVIDER . MODEL-ID) entries reported by omp.

Return nil if omp reports no available models or the output cannot be
parsed."
  (when (executable-find akirak-omp-executable)
    (with-temp-buffer
      (when (eq 0 (ignore-errors
                    (process-file akirak-omp-executable nil t nil
                                  "models" "--json")))
        (goto-char (point-min))
        (condition-case nil
            (let ((models (gethash "models" (json-parse-buffer
                                             :object-type 'hash-table
                                             :array-type 'list))))
              (delq nil
                    (mapcar (lambda (model)
                              (when (equal (gethash "kind" model) "chat")
                                (cons (gethash "provider" model)
                                      (gethash "id" model))))
                            models)))
          (error nil))))))

(defun akirak-omp-model-list (&optional provider refresh)
  "Return the models omp reports for PROVIDER.

When PROVIDER is nil, return the models as \"PROVIDER/MODEL\" selectors.
The result is cached in `akirak-omp--model-cache'; REFRESH forces a new
query to omp."
  (when (or refresh (null akirak-omp--model-cache))
    (when-let* ((entries (akirak-omp--fetch-model-entries)))
      (setq akirak-omp--model-cache entries)))
  (if provider
      (delq nil
            (mapcar (lambda (entry)
                      (when (equal (car entry) provider)
                        (cdr entry)))
                    akirak-omp--model-cache))
    (mapcar (lambda (entry)
              (concat (car entry) "/" (cdr entry)))
            akirak-omp--model-cache)))

(defconst akirak-omp-models-dev-provider-map
  '(;; Name aliases verified against the model IDs in omp's bundled catalog
    ;; and https://models.dev/api.json.
    ("abliteration" . "abliteration-ai")
    ("bedrock-mantle" . "amazon-bedrock")
    ("charm-hyper" . "hyper")
    ("gitlab-duo" . "gitlab")
    ("gmi-cloud" . "gmicloud")
    ("kimi-code" . "kimi-code-plan-cn")
    ("kimi-code-global" . "kimi-code-plan-global")
    ("lm-studio" . "lmstudio")
    ("minimax-code" . "minimax-coding-plan")
    ("minimax-code-cn" . "minimax-cn-coding-plan")
    ("moonshot" . "moonshotai")
    ("muse-code" . "meta")
    ("nanogpt" . "nano-gpt")
    ("novita" . "novita-ai")
    ("openai-codex" . "openai")
    ("opencode-zen" . "opencode")
    ("snowflake" . "snowflake-cortex")
    ("together" . "togetherai")
    ("umans" . "umans-ai-coding-plan")
    ("vercel-ai-gateway" . "vercel")
    ("wafer-serverless" . "wafer.ai")
    ("xai-oauth" . "xai")
    ("zhipu-coding-plan" . "zhipuai-coding-plan"))
  "Mapping from omp provider names to models.dev provider names.

A provider not listed here is assumed to have the same name in models.dev.
That covers providers such as `opencode-go', whose models.dev entry uses
the same name but a different model set from `opencode'.")

(defun akirak-omp-models-dev-provider (&optional provider)
  "Return the models.dev provider name for omp PROVIDER.

PROVIDER defaults to `akirak-omp-provider'.  Return nil when PROVIDER is
nil, which makes `akirak-ai-model-complete' offer models of all
providers."
  (when-let* ((provider (or provider akirak-omp-provider)))
    (or (cdr (assoc provider akirak-omp-models-dev-provider-map))
        provider)))

(defun akirak-omp--read-model (prompt initial _history)
  "Read a model for `akirak-omp-provider', prompting with PROMPT.

The candidates are retrieved from models.dev through
`akirak-ai-model-complete', using the provider name mapped from
`akirak-omp-provider'.  INITIAL is inserted in the minibuffer as the
initial input when falling back to the models reported by omp.

When models.dev has no entry for the given provider, fall back to the
model list reported by `akirak-omp-model-list'.  A nil provider offers
the models of every models.dev provider."
  (let ((models-dev-provider (akirak-omp-models-dev-provider)))
    (if (or (null akirak-omp-provider)
            (member models-dev-provider (akirak-ai-provider-list)))
        (akirak-ai-model-complete
         prompt :provider (and akirak-omp-provider models-dev-provider))
      (if-let* ((models (akirak-omp-model-list akirak-omp-provider)))
          (completing-read prompt models nil nil initial)
        (read-string prompt initial)))))

(transient-define-infix akirak-omp-set-model ()
  :class 'akirak-transient-choice-variable
  :variable 'akirak-omp-model
  :description "Model"
  :prompt "Select a model: "
  :reader #'akirak-omp--read-model)

(defvar akirak-omp-thinking-level nil)

(transient-define-infix akirak-omp-set-thinking-level ()
  :class 'akirak-transient-choice-variable
  :cycle t
  :variable 'akirak-omp-thinking-level
  :choices '("off" "minimal" "low" "medium" "high" "xhigh" "max" "auto")
  :description "Thinking")

(defvar akirak-omp-models-scope nil)

(transient-define-infix akirak-omp-set-models-scope ()
  :class 'akirak-transient-string-variable
  :variable 'akirak-omp-models-scope
  :prompt "Models (patterns): "
  :description "Model cycle")

(defvar akirak-omp-tools nil)

(transient-define-infix akirak-omp-set-tools ()
  :class 'akirak-transient-string-variable
  :variable 'akirak-omp-tools
  :prompt "Tools: "
  :description "Tools")

(defvar akirak-omp-no-tools nil)

(transient-define-infix akirak-omp-toggle-no-tools ()
  :class 'akirak-transient-flag-variable
  :variable 'akirak-omp-no-tools
  :description "No tools")

(defcustom akirak-omp-mcp-config-file "~/.omp/agent/mcp.json"
  "Path to the mcp.json file that defines omp MCP servers."
  :type 'file)

(defvar akirak-omp-only-mcp nil)

(defun akirak-omp-mcp-server-list ()
  "Return the names of MCP servers configured for omp."
  (let ((file (expand-file-name akirak-omp-mcp-config-file)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((config (json-parse-buffer :object-type 'alist)))
          (mapcar (lambda (entry)
                    (format "%s" (car entry)))
                  (alist-get 'mcpServers config)))))))

(defun akirak-omp--read-only-mcp (prompt initial _history)
  "Read a comma-separated list of MCP server names.

PROMPT is passed to `completing-read-multiple'.  INITIAL is the current
comma-separated value.  The candidates are read from
`akirak-omp-mcp-config-file'."
  (mapconcat #'identity
             (completing-read-multiple prompt
                                       (akirak-omp-mcp-server-list)
                                       nil nil
                                       initial)
             ","))

(transient-define-infix akirak-omp-set-only-mcp ()
  :class 'akirak-transient-choice-variable
  :variable 'akirak-omp-only-mcp
  :description "Only MCP"
  :prompt "MCP servers: "
  :choices #'akirak-omp-mcp-server-list
  :reader #'akirak-omp--read-only-mcp)

(defvar akirak-omp-plugins nil)

(transient-define-infix akirak-omp-set-plugins ()
  :class 'akirak-agent-plugin-dirs-variable
  :variable 'akirak-omp-plugins
  :description "Plugins")

;;;###autoload (autoload 'akirak-omp-transient "akirak-omp" nil 'interactive)
(transient-define-prefix akirak-omp-transient ()
  "Start an omp session in the current project."
  ["Options"
   ("-p" akirak-omp-set-provider)
   ("-m" akirak-omp-set-model)
   ("-t" akirak-omp-set-thinking-level)
   ("-s" akirak-omp-set-models-scope)
   ("-T" akirak-omp-set-tools)
   ("-n" akirak-omp-toggle-no-tools)
   ("-M" akirak-omp-set-only-mcp)
   ("-P" akirak-omp-set-plugins)
   ("-c" "Continue" "--continue")
   ("-r" "Resume" "--resume")
   ("-N" "No session" "--no-session")]
  ["Interactive sessions"
   ("o" "Open interactive shell" akirak-omp--open-shell)]
  (interactive)
  (setq akirak-omp-directory (akirak-shell-project-directory))
  (transient-setup 'akirak-omp-transient))

(cl-defun akirak-omp--open-shell (&key args)
  "Start an interactive omp session in `akirak-omp-directory'.

ARGS are appended to the command line."
  (interactive)
  (when (and akirak-omp-provider
             (null akirak-omp-model))
    (user-error "Select a model for the provider %s" akirak-omp-provider))
  (let ((root akirak-omp-directory))
    (akirak-shell-eat-new :dir root
                          :command (akirak-omp--command args)
                          :environment akirak-omp-environment)))

(defun akirak-omp--model-selector ()
  "Return the \"PROVIDER/MODEL\" model selector for the current settings."
  (when akirak-omp-model
    (if (or (null akirak-omp-provider)
            (string-search "/" akirak-omp-model))
        akirak-omp-model
      (concat akirak-omp-provider "/" akirak-omp-model))))

(defun akirak-omp--command (args)
  "Return the command for launching omp with ARGS."
  (cons akirak-omp-executable
        (append akirak-omp-default-args
                ;; omp expects a model selector in the "--model=provider/model"
                ;; form.  The legacy "--provider" flag is not used, because omp
                ;; ignores it unless a bare model id is also given.
                (when-let* ((selector (akirak-omp--model-selector)))
                  (list (concat "--model=" selector)))
                (when akirak-omp-thinking-level
                  (list "--thinking" akirak-omp-thinking-level))
                (when akirak-omp-models-scope
                  (list "--models" akirak-omp-models-scope))
                (when akirak-omp-tools
                  (list "--tools" akirak-omp-tools))
                (when akirak-omp-no-tools
                  (list "--no-tools"))
                (when akirak-omp-only-mcp
                  (list (concat "--only-mcp=" akirak-omp-only-mcp)))
                (transient-args 'akirak-omp-transient)
                args)))

(defun akirak-omp-complete-slash-command ()
  "Read an omp slash command from the minibuffer."
  (completing-read "omp command: " akirak-omp-slash-commands))

(defun akirak-omp-buffer-status (buffer)
  "Return the activity state of BUFFER running omp.

The value is one of `waiting', `prompt', `fresh', or `done'.  It is
determined from the terminal output at the end of BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (let ((tail (buffer-substring-no-properties
                   (line-beginning-position -5)
                   (point-max))))
        (cond
         ;; The working row draws the interrupt key before the activity label,
         ;; and maintenance runs (compaction, retry) end with "(⎋ to cancel)".
         ((string-match-p (rx (or "(⎋ to cancel)"
                                  (seq bol (+ blank) "⎋ ")))
                          tail)
          'waiting)
         ;; A picker is open: its hint strip reads "… navigate … cancel".
         ((and (string-match-p "navigate" tail)
               (string-match-p "cancel" tail))
          'prompt)
         ;; An untouched session reports an empty context window.
         ((string-match-p (rx (* blank) "0.0%/") tail)
          'fresh)
         (t
          'done))))))

(provide 'akirak-omp)
;;; akirak-omp.el ends here
