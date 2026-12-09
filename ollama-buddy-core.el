;;; ollama-buddy-core.el --- Core functionality for ollama-buddy -*- lexical-binding: t; -*-

;; Author: James Dyer <captainflasmr@gmail.com>
;; Keywords: local, tools

;;; Commentary:

;; This file provides the core logic, configuration groups, and shared 
;; utilities for Ollama Buddy. It handles model capability discovery,
;; parameter management, and provides the fundamental infrastructure 
;; used by both the network and curl backends.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'url)
(require 'cl-lib)
(require 'dired)
(require 'org)
(require 'savehist)
(require 'pulse)

(declare-function face-remap-remove-relative "face-remap")

;; Core Customization Groups
(defgroup ollama-buddy nil
  "Customization group for Ollama Buddy."
  :group 'applications
  :prefix "ollama-buddy-")

;; Forward declarations for functions defined in ollama-buddy.el
(declare-function ollama-buddy--calculate-prompt-context-percentage "ollama-buddy")
(declare-function ollama-buddy--send "ollama-buddy")
(declare-function ollama-buddy--stream-sentinel "ollama-buddy")
(declare-function ollama-buddy--stream-filter "ollama-buddy")
(declare-function ollama-buddy--create-vision-message "ollama-buddy")
(declare-function ollama-buddy--detect-image-files "ollama-buddy")
(declare-function ollama-buddy--model-supports-vision "ollama-buddy")
(declare-function ollama-buddy--model-supports-tools "ollama-buddy")
(declare-function ollama-buddy--model-supports-thinking "ollama-buddy")
(declare-function ollama-buddy-update-mode-line "ollama-buddy")
(declare-function ollama-buddy--check-context-before-send "ollama-buddy")
(declare-function ollama-buddy--open-scratch-chat "ollama-buddy")
(declare-function ollama-buddy-curl--validate-executable "ollama-buddy-curl")
(declare-function ollama-buddy-curl--test-connection "ollama-buddy-curl")
(declare-function ollama-buddy-curl--make-request-direct "ollama-buddy-curl")
(declare-function ollama-buddy-curl--make-request "ollama-buddy-curl")
(declare-function ollama-buddy-curl--make-request-async "ollama-buddy-curl")
(declare-function ollama-buddy-curl--process-filter "ollama-buddy-curl")
(declare-function ollama-buddy-curl--process-json-line "ollama-buddy-curl")
(declare-function ollama-buddy-curl--handle-content "ollama-buddy-curl")
(declare-function ollama-buddy-provider-name "ollama-buddy-provider")
(declare-function ollama-buddy-curl--handle-completion "ollama-buddy-curl")
(declare-function ollama-buddy-curl--sentinel "ollama-buddy-curl")
(declare-function ollama-buddy-curl--send "ollama-buddy-curl")
(declare-function ollama-buddy-curl--non-streaming-sentinel "ollama-buddy-curl")
(declare-function ollama-buddy-curl-test "ollama-buddy-curl")

;; SVG/DOM forward declarations (loaded at runtime via `require 'svg')
(declare-function svg-create "svg")
(declare-function svg-rectangle "svg")
(declare-function svg-circle "svg")
(declare-function svg-image "svg")
(declare-function dom-node "dom")
(declare-function dom-append-child "dom")

;; Web search forward declarations
(declare-function ollama-buddy-web-search-count "ollama-buddy-web-search")
(declare-function ollama-buddy-web-search-get-context "ollama-buddy-web-search")
(declare-function ollama-buddy-web-search-total-tokens "ollama-buddy-web-search")

;; RAG forward declarations
(declare-function ollama-buddy-rag-count "ollama-buddy-rag")
(declare-function ollama-buddy-rag-get-context "ollama-buddy-rag")
(declare-function ollama-buddy-rag-clear-attached "ollama-buddy-rag")

;; Completion forward declarations
(declare-function ollama-buddy-completion-mode "ollama-buddy-completion")
(declare-function ollama-buddy-completion-trigger "ollama-buddy-completion")
(declare-function ollama-buddy-completion-toggle "ollama-buddy-completion")
(declare-function ollama-buddy-project-get-status-string "ollama-buddy-project")
(declare-function ollama-buddy-project-current-root "ollama-buddy-project")

;; Buffer-local variables defined in ollama-buddy.el / ollama-buddy-project.el;
;; declared here to suppress byte-compile warnings.
(defvar ollama-buddy--thinking-arrow-marker)
(defvar ollama-buddy--thinking-block-start)
(defvar ollama-buddy--thinking-content-accumulator)
(defvar ollama-buddy--thinking-api-active)
(defvar ollama-buddy--in-reasoning-section)
(defvar ollama-buddy-project-summary-file)

(defgroup ollama-buddy-params nil
  "Customization group for Ollama API parameters."
  :group 'ollama-buddy
  :prefix "ollama-buddy-param-")

(defcustom ollama-buddy-communication-backend 'network-process
  "Communication backend to use for Ollama API requests.
- `network-process': Use Emacs built-in network process (default)
- `curl': Use external curl command for requests"
  :type '(choice (const :tag "Network Process (built-in)" network-process)
                 (const :tag "Curl (external)" curl))
  :group 'ollama-buddy)

(defcustom ollama-buddy-ollama-executable "ollama"
  "Path to the ollama executable.
Used for CLI commands like signin and signout."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-curl-executable "curl"
  "Path to the curl executable.
Only used when `ollama-buddy-communication-backend' is set to `curl'."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-curl-timeout 300
  "Timeout in seconds for curl requests.
Only used when `ollama-buddy-communication-backend' is set to `curl'."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-max-file-size (* 10 1024 1024) ; 10MB
  "Maximum size for attached files in bytes."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-supported-file-types
  '("\\.txt$" "\\.md$" "\\.org$" "\\.py$" "\\.js$" "\\.el$" "\\.cpp$" "\\.c$"
    "\\.java$" "\\.json$" "\\.xml$" "\\.html$" "\\.css$" "\\.sh$" "\\.sql$"
    "\\.yaml$" "\\.yml$" "\\.toml$" "\\.ini$" "\\.cfg$")
  "List of regex patterns for supported file types."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-context-display-type 'bar
  "How to display context usage in the status bar."
  :type '(choice (const :tag "Text (numbers)" text)
                 (const :tag "Visual bar" bar))
  :group 'ollama-buddy)

(defcustom ollama-buddy-context-bar-width 10
  "Width of the context progress bar in characters."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-context-bar-chars '(?█ ?░)
  "Characters used to draw the context progress bar.
First character is for filled portion, second for empty portion."
  :type '(list character character)
  :group 'ollama-buddy)

(defcustom ollama-buddy-fallback-context-sizes
  '(("llama3.2:1b" . 2048)
    ("llama3:8b" . 4096)
    ("tinyllama" . 2048)
    ("phi3:3.8b" . 4096)
    ("gemma3:1b" . 4096)
    ("gemma3:4b" . 8192)
    ("llama3.2:3b" . 8192)
    ("llama3.2:8b" . 8192)
    ("llama3.2:70b" . 8192)
    ("starcoder2:3b" . 8192)
    ("starcoder2:7b" . 8192)
    ("starcoder2:15b" . 8192)
    ("mistral:7b" . 8192)
    ("mistral:8x7b" . 32768)
    ("codellama:7b" . 8192)
    ("codellama:13b" . 8192)
    ("codellama:34b" . 8192)
    ("qwen2.5-coder:7b" . 8192)
    ("qwen2.5-coder:3b" . 8192)
    ("qwen3:0.6b" . 4096)
    ("qwen3:1.7b" . 8192)
    ("qwen3:4b" . 8192)
    ("qwen3:8b" . 8192)
    ("deepseek-r1:7b" . 8192)
    ("deepseek-r1:1.5b" . 4096)
    ("deepseek-v4.1-flash" . 1048576)
    ("deepseek-v4-flash" . 1000000)
    ("gemma4" . 131072)
    ("gemma4:e2b" . 131072)
    ("gemma4:e4b" . 131072)
    ("gemma4:12b" . 131072)
    ("gemma4:26b" . 131072)
    ("gemma4:31b" . 131072)
    ("qwen3.5" . 262144)
    ("qwen3.6" . 262144)
    ("qwen3.8" . 262144)
    ("qwen3-vl" . 262144)
    ("lfm3" . 262144)
    ("lfm3-vl" . 262144)
    ("mimo-v2.6" . 262144))
  "Mapping of model names to their default context sizes.
Used as a fallback when context size can't be determined from the API."
  :type '(alist :key-type string :value-type integer)
  :group 'ollama-buddy)

(defcustom ollama-buddy-show-context-percentage t
  "Whether to show context percentage in the status bar."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-header-line-height 1.1
  "Relative height of the header line text.
A value of 1.0 is normal size, 1.2 is 20% larger, etc."
  :type 'float
  :group 'ollama-buddy)

(defcustom ollama-buddy-context-size-thresholds '(0.85 1.0)
  "Thresholds for context usage warnings.
First value (0.85) is the amber threshold (approaching limit).
Second value (1.0) is the red threshold (at or exceeding limit)."
  :type '(list (float :tag "Amber threshold")
               (float :tag "Red threshold"))
  :group 'ollama-buddy)

(defcustom ollama-buddy-vision-enabled t
  "Whether to enable vision support for models that support it."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-vision-models
  '("gemma3:4b" "gemma3n" "llama3.2:3b" "llama3.2:8b"
    "gemma4:e2b" "gemma4:e4b" "gemma4:latest"
    "gemma4:12b" "gemma4:26b" "gemma4:31b" "gemma4:31b-cloud"
    "qwen3.5" "qwen3.6" "qwen3.8" "qwen3-vl"
    "lfm3-vl" "lfm3-omni" "mimo-v2.6" "inkling-2-mini"
    "inkling-2-small" "muse-glimmer" "nemotron-3.5-bolt"
    "bonsai-2" "minicpm-v4.6" "granite3.2-vision"
    "translategemma" "autotrust-jev" "d1" "d3")
  "List of models known to support vision capabilities."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-tools-models
  '("qwen3" "qwen3:32b" "qwen3:14b" "qwen3:8b"
    "qwen3.5" "qwen3.6" "qwen3.8" "qwen3-vl"
    "qwen3-coder" "qwen3-coder-next"
    "deepseek-r1" "deepseek-v3.1:671b"
    "gpt-oss" "gpt-oss:120b" "gpt-oss:20b"
    "glm-4.7" "glm-4.7-flash"
    "gemma4" "llama3.1" "llama3.3" "mistral" "mistral-nemo"
    "command-r+" "granite4" "granite4.1" "granite4.2"
    "granite3.2-vision"
    "lfm3" "lfm3-vl" "mimo-v2.6" "inkling-2-mini"
    "ripple-preview" "flint" "laguna-xs-2.1"
    "nemotron-3-nano" "nemotron-3.5-bolt" "muse-glimmer"
    "rnj-1" "devstral-small-2")
  "List of models known to support tool calling."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-thinking-models
  '("deepseek-r1" "deepseek-r1:1.5b" "deepseek-r1:7b" "deepseek-r1:8b"
    "deepseek-r1:14b" "deepseek-r1:32b" "deepseek-r1:70b" "deepseek-r1:671b"
    "qwen3" "qwen3:0.6b" "qwen3:1.7b" "qwen3:4b" "qwen3:8b"
    "qwen3:14b" "qwen3:30b" "qwen3:32b" "qwen3:235b"
    "qwen3.5" "qwen3.6" "qwen3.8" "qwen3-vl"
    "qwen3-coder-next"
    "gpt-oss" "gpt-oss:20b" "gpt-oss:120b"
    "glm-4.7" "glm-4.7-flash"
    "gemma4" "gemma4:12b" "gemma4:26b" "gemma4:31b"
    "phi4-mini-reasoning" "phi4-reasoning"
    "lfm2.5-thinking" "lfm3" "lfm3-vl"
    "mimo-v2.6" "inkling-2-mini" "ripple-preview"
    "flint" "laguna-xs-2.1" "nemotron-3-nano"
    "nemotron-3.5-bolt" "muse-glimmer" "bonsai-2"
    "magistral" "granite4.2"
    "marco-o1" "skyfall" "deepthink")
  "List of models known to support thinking/reasoning capabilities.
These models emit extended reasoning in <think>...</think> blocks.
Exact name matches only; see `ollama-buddy-thinking-model-patterns'
for substring/prefix-based heuristics.
Auto-detection via Ollama's /api/show capabilities array also
supplements this list."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-thinking-model-patterns
  '("deepseek" "reasoning" "qwq" "think")
  "List of substrings used as a heuristic fallback for thinking model detection.
If any string in this list appears anywhere in the model name
\(case-insensitive), the model is assumed to support thinking/reasoning.
This allows broad families like all DeepSeek models to be recognised
without listing every variant.
Takes effect before the /api/show capabilities cache is populated."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-airplane-mode nil
  "When non-nil, restrict ollama-buddy to local Ollama models only.
All cloud models, external providers (OpenAI, Claude, Gemini, etc.) and
web search are blocked to prevent unintended internet access and token usage.
Use `ollama-buddy-toggle-airplane-mode' to toggle."
  :type 'boolean
  :group 'ollama-buddy)

(defun ollama-buddy--normalize-in-buffer-replace (value)
  "Return a normalized destination override for VALUE.
The old boolean setting used t to mean force in-buffer.  Preserve the
known states and map any other truthy value to `in-buffer'."
  (if (memq value '(nil chat in-buffer auto))
      value
    'in-buffer))

(defun ollama-buddy--set-in-buffer-replace (symbol value)
  "Set SYMBOL to normalized in-buffer override VALUE."
  (set-default symbol (ollama-buddy--normalize-in-buffer-replace value)))

(defcustom ollama-buddy-in-buffer-replace nil
  "Destination override for commands that operate on a region.
nil      - honour each command's `:destination' annotation; commands
           without one go to the chat buffer (the default).
`chat'    - override all region commands to the chat buffer.
`in-buffer' - override all region commands to stream in-buffer,
           replacing the selection in the source buffer.
The role menu's W entry cycles through these states.  For backwards
compatibility, a legacy non-nil boolean value is normalized to
`in-buffer'."
  :type '(choice (const :tag "Honour :destination" nil)
                 (const :tag "Force chat buffer" chat)
                 (const :tag "Force in-buffer" in-buffer))
  :set #'ollama-buddy--set-in-buffer-replace
  :group 'ollama-buddy)

;; Normalize values set with `setq' before this defcustom was loaded.
(setq ollama-buddy-in-buffer-replace
      (ollama-buddy--normalize-in-buffer-replace
       ollama-buddy-in-buffer-replace))

(defcustom ollama-buddy-image-formats '("\\.png$" "\\.jpg$" "\\.jpeg$" "\\.webp$" "\\.gif$")
  "List of regular expressions matching supported image file formats."
  :type '(repeat string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-collapse-thinking t
  "When non-nil, wrap thinking blocks in a collapsible overlay after streaming.
Content streams in visibly, then collapses to a `[✦ Think ▶]' header when
`</think>' is received.  Customize this option to change the behaviour.
When nil, `ollama-buddy-hide-reasoning' controls the behaviour instead."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-hide-reasoning nil
  "When non-nil, hide reasoning/thinking blocks from the stream output.
Has no effect when `ollama-buddy-collapse-thinking' is non-nil."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-thinking-enabled t
  "When non-nil, request thinking/reasoning output from models that support it.
When nil, thinking-capable models respond without emitting a thinking block.
Toggle interactively with `ollama-buddy-toggle-thinking' or the `/think'
slash command."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-thinking-level nil
  "Named thinking level to request when thinking is enabled.
When nil, boolean `true' is sent and the model uses its default
thinking behaviour.  A string selects a model-defined level such as
\"low\", \"medium\", or \"high\".  Use
`ollama-buddy-set-thinking-level' to choose from the values advertised
by the current model via `/api/show'."
  :type '(choice (const :tag "Model default" nil)
                 (string :tag "Named level"))
  :group 'ollama-buddy)


(defcustom ollama-buddy-reasoning-markers
  '(("<think>" . "</think>")
    ("<thinking>" . "</thinking>")
    ;; Common XML-style tags
    ("<reasoning>" . "</reasoning>")
    ("<cot>" . "</cot>")  ; chain-of-thought
    ("<scratch>" . "</scratch>")
    ("<workings>" . "</workings>")
    ("<calculation>" . "</calculation>")
    ("<process>" . "</process>")
    ("<analysis>" . "</analysis>")
    ("<reflection>" . "</reflection>")
    ;; Common markdown patterns
    ("```thinking" . "```")
    ("```reasoning" . "```")
    ("```internal" . "```")
    ("```cot" . "```")
    ;; ASCII-style delimiters
    ("***THINKING***" . "***END THINKING***")
    ("===REASONING===" . "===END REASONING===")
    ;; More verbose patterns
    ("Let me think step by step:" . "Therefore:")
    ("Internal reasoning:" . "Conclusion:"))
  "List of marker pairs that encapsulate reasoning/thinking sections.
Each element is a cons cell (START . END) with the start and end markers."
  :type '(repeat (cons (string :tag "Start marker")
                       (string :tag "End marker")))
  :group 'ollama-buddy)

;; Core customization options
(defcustom ollama-buddy-default-register ?a
  "Default register to store the current response when not in multishot mode."
  :type 'character
  :group 'ollama-buddy)

(defcustom ollama-buddy-streaming-enabled t
  "Whether to use streaming mode for responses.
When enabled, responses appear token by token in real time.
When disabled, responses only appear after completion."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-keepalive nil
  "How long Ollama keeps the model loaded in memory after a request.
Accepts a duration string such as \"5m\", \"10m\", \"1h\", \"0\" (unload
immediately after the response), or \"-1\" (keep loaded indefinitely).
When nil (the default) the parameter is omitted and Ollama uses its
own default of five minutes."
  :type '(choice (const :tag "Use Ollama default (5m)" nil)
                 (string :tag "Duration (e.g. \"5m\", \"1h\", \"0\", \"-1\")"))
  :group 'ollama-buddy)

(defvar ollama-buddy--response-format nil
  "When non-nil, the value to send as the `format' parameter in API requests.
Can be the string \"json\" for plain JSON mode, or an alist representing
a JSON schema for structured output.  Set via `ollama-buddy-set-response-format'
and cleared with `ollama-buddy-clear-response-format'.")

(defvar ollama-buddy--cloud-format-warning-shown nil
  "Non-nil once the cloud structured-output warning has been displayed.")

(defun ollama-buddy--warn-cloud-structured-output (model)
  "Warn that structured output is unavailable for cloud MODEL.
Ollama Cloud does not support the `format' request field.  The warning
is shown once per Emacs session to avoid flooding the echo area."
  (unless ollama-buddy--cloud-format-warning-shown
    (setq ollama-buddy--cloud-format-warning-shown t)
    (display-warning
     'ollama-buddy
     (format "Ollama Cloud does not support structured outputs; omitting `format' for %s. Use a local model for JSON/schema output."
             model)
     :warning)))

(defvar ollama-buddy-post-response-hook nil
  "Hook run after a normal (non-multishot, non-tool) response completes.
Each function is called with one argument: the model name string that
produced the response.  Used by automation such as
`ollama-buddy-annotate-directory' to chain successive requests.")

(defcustom ollama-buddy-auto-scroll t
  "Whether to auto-scroll the chat buffer during streaming output.
When non-nil (the default), the buffer scrolls to follow new output
if the cursor was at the end of the buffer.
When nil, the cursor stays in place and you can manually scroll to
view new output."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-pulse-response t
  "Whether to pulse/flash the response text when streaming completes.
When non-nil (default), the response region is briefly highlighted
to indicate completion."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-goto-prompt-on-visible-completion t
  "Whether to move point to the prompt when the response is wholly visible.
When non-nil (default), after a response completes and if the entire
response is visible in the window, point moves to the new prompt position.
When nil, point stays in its original position regardless of visibility."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-default-model nil
  "Default Ollama model to use."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-debug-mode nil
  "When non-nil, show raw JSON messages in a debug buffer."
  :type 'boolean
  :group 'ollama-buddy)


(defcustom ollama-buddy-show-params-in-header t
  "Whether to show modified parameters in the header line."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-params-modified nil
  "Set of parameters that have been explicitly modified by the user.
These are the only parameters that will be sent to Ollama."
  :type '(set symbol)
  :group 'ollama-buddy-params)

(defcustom ollama-buddy-params-defaults
  '((num_keep . 5)
    (seed . 42)
    (num_predict . 100)
    (top_k . 20)
    (top_p . 0.9)
    (min_p . 0.0)
    (typical_p . 0.7)
    (repeat_last_n . 33)
    (temperature . 0.8)
    (repeat_penalty . 1.2)
    (presence_penalty . 1.5)
    (frequency_penalty . 1.0)
    (mirostat . 1)
    (mirostat_tau . 0.8)
    (mirostat_eta . 0.6)
    (penalize_newline . t)
    (stop . ["\n" "user:"])
    (numa . nil)
    (num_ctx . 1024)
    (num_batch . 2)
    (num_gpu . 1)
    (main_gpu . 0)
    (low_vram . nil)
    (vocab_only . nil)
    (use_mmap . t)
    (use_mlock . nil)
    (num_thread . 8))
  "Default values for Ollama API parameters."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'ollama-buddy-params)

(defcustom ollama-buddy-command-definitions
  '(
    ;; General Commands
    (open-chat
     :key ?o
     :description "Open chat buffer"
     :group "General"
     :action ollama-buddy--open-chat)

    (send-region
     :key ?l
     :description "Send region"
     :group "General"
     :action ollama-buddy-send-region)

    (switch-role
     :key ?R
     :description "Switch roles"
     :group "General"
     :action ollama-buddy-roles-switch-role)

    ;; Custom commands
    (refactor-code
     :key ?r
     :description "Refactor code"
     :group "Custom"
     :prompt "Return only the refactored version of the following code, with no explanation or commentary:"
     :system "You are an expert software engineer. Return ONLY the refactored code with no preamble, explanation, or commentary. Improve readability, maintainability, and efficiency by applying clean code principles and design patterns."
     :parameters ((temperature . 0.2) (top_p . 0.7) (repeat_penalty . 1.3))
     :action (lambda () (ollama-buddy--send-with-command 'refactor-code))
     :destination in-buffer)

    (git-commit
     :key ?g
     :description "Git commit message"
     :group "Custom"
     :prompt "Write a git commit message for the following. Return only the message: a one-line imperative title of at most 50 characters, then a blank line, then one short paragraph of description (2-3 sentences, under 60 words). No headings, bullets, labels, or preamble:"
     :system "You are a version control expert. Return ONLY a git commit message in this exact shape: (1) a one-line imperative title of at most 50 characters, with no trailing period; (2) a blank line; (3) one short descriptive paragraph of 2-3 sentences and under 60 words explaining what changed and why. Do not include headings, bullet points, labels such as 'Title:' or 'Description:', or any other text."
     :action (lambda () (ollama-buddy--send-with-command 'git-commit))
     :destination chat)

    (describe-code
     :key ?c
     :description "Describe code"
     :group "Custom"
     :prompt "Describe the following code, returning only the description with no preamble:"
     :system "You are a technical documentation specialist. Return ONLY the description - no introductory phrase, no preamble. Provide a high-level summary covering main components, control flow, notable patterns, and any complex parts explained in accessible language."
     :action (lambda () (ollama-buddy--send-with-command 'describe-code))
     :destination chat)

    (dictionary-lookup
     :key ?d
     :description "Dictionary Lookup"
     :group "Custom"
     :prompt "Provide a dictionary definition for the following word, returning only the entry:"
     :system "You are a professional lexicographer. Return ONLY the dictionary entry with no preamble. Include pronunciation, all relevant parts of speech, etymology, examples of usage, and related synonyms and antonyms."
     :action (lambda () (ollama-buddy--send-with-command 'dictionary-lookup))
     :destination chat)

    (synonym
     :key ?s
     :description "Word synonym"
     :group "Custom"
     :prompt "List synonyms for the following word, returning only the synonyms:"
     :system "You are a linguistic expert. Return ONLY a concise list of synonyms with no preamble or explanation. Group by connotation or formality where helpful."
     :action (lambda () (ollama-buddy--send-with-command 'synonym))
     :destination chat)

    (proofread
     :key ?p
     :description "Proofread text"
     :group "Custom"
     :prompt "Proofread the following text and return only the corrected version, with no explanations or extra text:"
     :system "You are a professional editor. Only return the corrected text with all grammar, spelling, punctuation, and style errors corrected. Do not include explanations, lists, or any extra commentary."
     :action (lambda () (ollama-buddy--send-with-command 'proofread))
     :destination in-buffer)

    ;; System Commands
    (minibuffer-prompt
     :key ?i
     :description "Minibuffer Prompt"
     :group "System"
     :action ollama-buddy--menu-minibuffer-prompt))
  "Comprehensive command definitions for Ollama Buddy.
Each command is defined with:
  :key - Character for menu selection
  :description - String describing the action
  :model - Specific Ollama model to use (nil means use default)
  :prompt - Optional user prompt prefix
  :system - Optional system prompt/message
  :parameters - Association list of Ollama API parameters
  :action - Function to execute
  :group - Optional group name for transient menu column layout"
  :type '(repeat
          (list :tag "Command Definition"
                (symbol :tag "Command Name")
                (plist :inline t
                       :options
                       ((:key (character :tag "Menu Key Character"))
                        (:description (string :tag "Command Description"))
                        (:model (choice :tag "Specific Model"
                                        (const :tag "Use Default" nil)
                                        (string :tag "Model Name")))
                        (:prompt (string :tag "Static Prompt Text"))
                        (:system (string :tag "System Prompt/Message"))
                        (:parameters (alist :key-type symbol :value-type sexp))
                        (:action (choice :tag "Action"
                                         (function :tag "Existing Function")
                                         (sexp :tag "Lambda Expression")))
                        (:group (string :tag "Menu Group Name"))
                        (:destination (choice :tag "Response Destination"
                                              (const :tag "Honour global toggle" nil)
                                              (const :tag "Always chat buffer" chat)
                                              (const :tag "Always in-buffer replace" in-buffer)))))))
  :group 'ollama-buddy)

(defcustom ollama-buddy-params-active
  (copy-tree ollama-buddy-params-defaults)
  "Currently active values for Ollama API parameters."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'ollama-buddy-params)

(defcustom ollama-buddy-params-profiles
  '(("Default" . nil)
    ("Creative" . ((temperature . 1.0)
                   (top_p . 0.95)
                   (repeat_penalty . 1.0)))
    ("Precise" . ((temperature . 0.2)
                  (top_p . 0.5)
                  (repeat_penalty . 1.5))))
  "Predefined parameter profiles for different usage scenarios."
  :type '(alist :key-type string :value-type (alist :key-type symbol :value-type sexp))
  :group 'ollama-buddy-params)

(defcustom ollama-buddy-convert-markdown-to-org t
  "Whether to automatically convert markdown to `org-mode' format in responses."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-narrow-scratch-response t
  "Whether to narrow the scratch chat to the latest role-menu response.
When non-nil, a role-menu query that uses the disposable scratch
chat buffer narrows that buffer to the current response body when
the response completes, hiding earlier turns until the buffer is
widened with `C-x n w'.  Normal chat sessions are unaffected."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-scratch-share-context nil
  "Whether role-menu scratch-chat queries reuse previous context.
When nil (the default), each role-menu query that uses the disposable
scratch chat is independent: prior conversation history, attachments,
RAG and web-search results, and a one-off session system prompt are
cleared before the request.  The visible scratch transcript is kept,
so widening with `C-x n w' still shows earlier turns.  Set this to
non-nil to reuse scratch context between queries."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-response-post-process-functions
  '(ollama-buddy--normalize-numbered-lists)
  "Functions to run on a streamed response before markdown-to-org conversion.
Each function is called with two arguments START and END delimiting the
response region in the current buffer, and may edit that region freely.
Useful for normalising whitespace and layout coming back from models that
concatenate structured output into a single line.  Set to nil to disable."
  :type 'hook
  :group 'ollama-buddy)

(defun ollama-buddy--normalize-numbered-lists (start end)
  "Insert a newline before each numbered-list item in the region START..END.
Matches patterns like `1. [CATEGORY]' or `12. ' that are not already at
the start of a line, and breaks them onto their own line.  Handles the
case of models (notably cloud gemma) that emit numbered lists as a single
paragraph without separating newlines between items."
  (save-excursion
    (save-match-data
      (save-restriction
        (narrow-to-region start end)
        (goto-char (point-min))
        (while (re-search-forward "\\([^[:space:]]\\) *\\([0-9]+\\.\\) \\(\\[[A-Z]+\\]\\)" nil t)
          (replace-match "\\1\n\\2 \\3" t nil))))))

(defcustom ollama-buddy-global-system-prompt
  "Format responses in plain prose. Never use markdown tables. Use clear paragraphs and bullet points for structured information."
  "Global system prompt prepended to all requests for consistent formatting.
This prompt is combined with any session-specific system prompt to provide
baseline formatting instructions across all models and providers.
Set to an empty string to disable without toggling the enabled flag."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-global-system-prompt-enabled t
  "When non-nil, prepend `ollama-buddy-global-system-prompt' to all requests.
The global prompt provides consistent formatting instructions and is
combined with session-specific prompts (personas, roles, etc.)."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-system-prompt-additions nil
  "Additional instructions included in the effective system prompt.
Each element is either a string or a function returning a string or
nil.  Functions are called each time the prompt is assembled, so they
can make their contribution conditional on runtime state.  Additions
are inserted after the global prompt and before the session prompt."
  :type '(repeat (choice string function))
  :group 'ollama-buddy)

(defcustom ollama-buddy-tone-alist
  '(("Normal" . "")
    ("Concise" . "Be concise and direct. Give short, focused answers without unnecessary elaboration.")
    ("Learning" . "Explain concepts thoroughly as if teaching. Include context, examples and analogies to aid understanding.")
    ("Explanatory" . "Provide detailed explanations with reasoning. Break down complex topics step by step.")
    ("Formal" . "Use a formal, professional tone. Be precise and structured in your responses.")
    ("In-Buffer" . "Return only the requested content. No preamble, no introduction, no closing remarks, no commentary. Begin your output immediately with the content itself."))
  "Alist mapping tone names to system prompt modifier strings.
Each entry is (NAME . PROMPT-TEXT).  The selected tone text is
prepended to the global system prompt.  An empty string means no
modification (the default \"Normal\" tone).
The \"In-Buffer\" tone is automatically applied when
`ollama-buddy-in-buffer-replace' is forcing in-buffer."
  :type '(alist :key-type string :value-type string)
  :group 'ollama-buddy)


(defvar ollama-buddy--current-tone "Normal"
  "Currently active tone name from `ollama-buddy-tone-alist'.")

(defcustom ollama-buddy-sessions-directory
  (expand-file-name "ollama-buddy-sessions" user-emacs-directory)
  "Directory containing ollama-buddy session files."
  :type 'directory
  :group 'ollama-buddy)

(defcustom ollama-buddy-host "localhost"
  "Host where Ollama server is running."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-port 11434
  "Port where Ollama server is running."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-menu-columns 2
  "Number of columns to display in the Ollama Buddy menu."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-roles-directory
  (expand-file-name "ollama-buddy-presets" user-emacs-directory)
  "Directory containing ollama-buddy role preset files."
  :type 'directory
  :group 'ollama-buddy)

(defcustom ollama-buddy-history-enabled t
  "Whether to use conversation history in Ollama requests."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-max-history-length 20
  "Maximum number of message pairs to keep in conversation history."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-command-prompts-in-history nil
  "Whether role-menu command prompts are added to prompt history.
When nil (the default), only prompts you type are recorded, so canned
role-menu prompts do not clutter =M-p= history."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-show-history-indicator nil
  "Whether to show the history indicator in the header line."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-modelfile-directory
  (expand-file-name "ollama-buddy-modelfiles" user-emacs-directory)
  "Directory for storing temporary Modelfiles."
  :type 'directory
  :group 'ollama-buddy)

(defcustom ollama-buddy-new-models
  '("inkling-2-mini" "ripple-preview" "mimo-v2.6:9b" "lfm3:1.7b"
    "lfm3-vl:2b" "qwen3.8:27b" "qwen3.6:27b" "nemotron-3.5-bolt:e4b")
  "List of newly released models to highlight in the Recommended Models buffer.
These appear in a dedicated \"New\" section at the top of the buffer."
  :type '(repeat (string :tag "Model name"))
  :group 'ollama-buddy)

(defcustom ollama-buddy-available-models
  '((:name "General Chat"
           :description "Everyday conversation, Q&A and general tasks"
           :models ("gemma4:latest" "qwen3.5:4b" "qwen3.5:9b" "qwen3.5:27b"
                    "qwen3.6:27b" "qwen3.8:27b" "muse-glimmer:30b"
                    "llama3.1:8b" "mistral:latest"
                    "qwen2.5:3b" "llama3.2:3b"))
    (:name "Reasoning (Thinking Models)"
           :description "Step-by-step problem solving and analysis"
           :models ("qwen3.5:4b" "qwen3.5:9b" "qwen3.5:27b"
                    "qwen3.6:27b" "qwen3.8:27b" "gpt-oss:20b"
                    "deepseek-r1:8b" "phi4-reasoning:14b"
                    "lfm2.5-thinking:1.2b" "nemotron-3-nano:4b"
                    "deepseek-r1:1.5b"))
    (:name "Efficient & Capable"
           :description "Smaller models balancing speed, quality and memory"
           :models ("gemma4:e2b" "gemma4:e4b" "gemma4:12b" "gemma4:26b"
                    "gemma3n:e2b" "gemma3n:e4b" "lfm3:1.7b"
                    "nemotron-3.5-bolt:e4b" "granite4.2:3b"
                    "qwen2.5:3b" "llama3.2:3b"))
    (:name "Coding & Agentic"
           :description "Code generation, review, debugging and agent workflows"
           :models ("qwen3-coder:30b" "qwen3-coder-next" "devstral-small-2:24b"
                    "glm-4.7-flash" "rnj-1:8b" "mimo-v2.6:9b"
                    "ripple-preview" "flint:40b" "laguna-xs-2.1"
                    "qwen2.5-coder:7b" "qwen2.5-coder:3b"
                    "qwen2.5-coder:1.5b"))
    (:name "General Alternatives"
           :description "Other popular and versatile models"
           :models ("llama3.3:70b" "mistral-small3.2:24b" "granite4.2:8b"
                    "olmo-3:7b" "phi4:14b" "command-r7b" "smollm2:1.7b"))
    (:name "Vision & Multimodal"
           :description "Image, video and document understanding"
           :models ("qwen2.5vl:3b" "qwen3-vl:8b" "qwen3-vl:30b" "gemma4:12b"
                    "lfm3-vl:2b" "mimo-v2.6:9b" "minicpm-v4.6:1b"
                    "granite3.2-vision:2b" "gemma3n:e4b"))
    (:name "Embedding (RAG)"
           :description "Models for generating embeddings used by RAG search"
           :models ("embeddinggemma" "embeddinggemma-2" "qwen3-embedding:0.6b"
                    "nomic-embed-text" "nomic-embed-text-v2-moe"
                    "mxbai-embed-large" "bge-m3"))
    (:name "Testing"
           :description "Tiny models for fast local testing - speed over accuracy"
           :models ("tinyllama:latest" "qwen2.5:0.5b" "llama3.2:1b"
                    "qwen3:0.6b" "smollm2:135m" "lfm3:1.7b")))
  "Categorized list of recommended models from the Ollama Hub.
Each entry is a plist with :name, :description and :models keys.
This is a curated list: Ollama does not publish a JSON API for the
full public library.  Local installed models come from /api/tags and
cloud models from https://ollama.com/api/tags."
  :type '(repeat (plist :options
                        ((:name (string :tag "Category name"))
                         (:description (string :tag "Category description"))
                         (:models (repeat (string :tag "Model name"))))))
  :group 'ollama-buddy)

(defun ollama-buddy--available-models-flat ()
  "Return a flat list of all model names from `ollama-buddy-available-models'.
Also includes models from `ollama-buddy-new-models'."
  (delete-dups
   (append (copy-sequence ollama-buddy-new-models)
           (mapcan (lambda (cat) (copy-sequence (plist-get cat :models)))
                   ollama-buddy-available-models))))

(defun ollama-buddy--pull-model-annotation (model)
  "Return annotation for MODEL in pull selection.
MODEL can be a plain name or prefixed with `ollama-buddy-marker-prefix'."
  (let* ((real-name (if (and (boundp 'ollama-buddy-marker-prefix)
                             (string-prefix-p ollama-buddy-marker-prefix model))
                       (substring model (length ollama-buddy-marker-prefix))
                     model))
         (is-new (member real-name ollama-buddy-new-models))
         (cat (cl-find-if (lambda (c) (member real-name (plist-get c :models)))
                          ollama-buddy-available-models)))
    (when (or is-new cat)
      (concat (propertize " " 'display '(space :align-to 35))
              (propertize (format "%s%s"
                                  (if is-new "★ New  " "")
                                  (if cat
                                      (format "[%s] %s"
                                              (plist-get cat :name)
                                              (plist-get cat :description))
                                    ""))
                          'face 'completions-annotations)))))

(defun ollama-buddy--pull-model-completion-table (string pred action)
  "Completion table for pulling models with metadata annotations."
  (if (eq action 'metadata)
      '(metadata (annotation-function . ollama-buddy--pull-model-annotation)
                 (category . ollama-buddy-model))
    (let* ((use-prefix (and (fboundp 'ollama-buddy--should-use-marker-prefix)
                            (ollama-buddy--should-use-marker-prefix)))
           (prefix (if (boundp 'ollama-buddy-marker-prefix) 
                       ollama-buddy-marker-prefix 
                     ""))
           (models (mapcar (lambda (m)
                             (if use-prefix (concat prefix m) m))
                           (ollama-buddy--available-models-flat))))
      (complete-with-action action models string pred))))

(defcustom ollama-buddy-marker-prefix "o:"
  "Prefix used to identify Ollama models in the ollama-buddy interface."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-cloud-marker-prefix "u:"
  "Prefix used to identify Ollama cloud models in the ollama-buddy interface."
  :type 'string
  :group 'ollama-buddy)

(defun ollama-buddy--remote-providers-active-p ()
  "Return non-nil when remote providers or remote models are present.
A registered provider counts even before its asynchronous model
discovery has populated `ollama-buddy-remote-models', so model
prefixes are available consistently from the first completion."
  (or (and (boundp 'ollama-buddy-remote-models)
           ollama-buddy-remote-models)
      (and (boundp 'ollama-buddy-provider--registry)
           (hash-table-p ollama-buddy-provider--registry)
           (> (hash-table-count ollama-buddy-provider--registry) 0))))

(defun ollama-buddy--should-use-marker-prefix ()
  "Determine if marker prefix should be used.
Returns non-nil if any remote provider models are available or a
remote provider has been registered.  The `o:' prefix for local models
and `u:' prefix for cloud models are only needed when external
providers (OpenAI, Claude, Gemini, etc.) are loaded to disambiguate."
  (ollama-buddy--remote-providers-active-p))

(defun ollama-buddy--should-use-cloud-prefix ()
  "Determine if cloud marker prefix should be used.
Returns non-nil if any external provider models are available.
When only Ollama local and cloud models are used, no prefix is needed
since the cloud symbol (☁) in the UI provides sufficient indication."
  (ollama-buddy--should-use-marker-prefix))

(defun ollama-buddy--get-full-model-name (model)
  "Get the full display name for MODEL with prefix if needed."
  (if (ollama-buddy--should-use-marker-prefix)
      (concat ollama-buddy-marker-prefix model)
    model))

(defun ollama-buddy--get-full-cloud-model-name (model)
  "Get the full display name for cloud MODEL with prefix if needed."
  (if (ollama-buddy--should-use-cloud-prefix)
      (concat ollama-buddy-cloud-marker-prefix model)
    model))

(defun ollama-buddy--get-real-model-name (model)
  "Extract the actual model name from the prefixed MODEL string."
  (cond
   ((string-prefix-p ollama-buddy-marker-prefix model)
    (substring model (length ollama-buddy-marker-prefix)))
   ((string-prefix-p ollama-buddy-cloud-marker-prefix model)
    (substring model (length ollama-buddy-cloud-marker-prefix)))
   (t model)))

(defvar ollama-buddy--model-letters nil
  "Alist mapping letter keys to model names.
Each entry is (KEY . MODEL-NAME) where KEY is a string like \"a\"
or \"@a\" for models beyond the first 26, and MODEL-NAME is the
full display name including any prefix.")

(defvar ollama-buddy-cloud-models)

(defun ollama-buddy--assign-model-letters (local-models)
  "Assign letters to LOCAL-MODELS and cloud models.
LOCAL-MODELS should be the list already obtained from
`ollama-buddy--get-models'.  Cloud models from
`ollama-buddy-cloud-models' follow the local models with the `u:'
prefix only when external providers are loaded.
Supports more than 26 models by using `@a', `@b', etc. for
additional models beyond the first 26.
Updates `ollama-buddy--model-letters'."
  (ollama-buddy--ensure-cloud-models)
  (let* ((cloud-models (mapcar #'ollama-buddy--get-full-cloud-model-name
                               ollama-buddy-cloud-models))
         (all-models (append local-models cloud-models))
         (model-count (length all-models))
         (alphabet "abcdefghijklmnopqrstuvwxyz")
         (alphabet-length (length alphabet))
         letter-alist)
    ;; First 26 models get single letters a-z
    (dotimes (i (min model-count alphabet-length))
      (push (cons (char-to-string (aref alphabet i))
                  (nth i all-models))
            letter-alist))
    ;; Models beyond 26 get prefixed combinations @a, @b, etc.
    (when (> model-count alphabet-length)
      (let ((remaining-models (nthcdr alphabet-length all-models))
            (index 0))
        (dolist (model remaining-models)
          (when (< index alphabet-length)
            (push (cons (concat "@" (char-to-string (aref alphabet index)))
                        model)
                  letter-alist)
            (setq index (1+ index))))))
    (setq ollama-buddy--model-letters (nreverse letter-alist))))

(defun ollama-buddy--get-model-letter (model)
  "Return the letter key assigned to MODEL, or nil if none."
  (car (rassoc model ollama-buddy--model-letters)))

(defun ollama-buddy--get-model-by-letter (letter)
  "Return the model assigned to LETTER key, or nil if none."
  (cdr (assoc letter ollama-buddy--model-letters)))

(defcustom ollama-buddy-status-update-interval 1.0
  "Interval in seconds to update the status line with background operations."
  :type 'float
  :group 'ollama-buddy)

(defvar ollama-buddy--in-reasoning-section nil
  "Whether we are currently inside a reasoning section.")

(defvar ollama-buddy--current-response nil
  "The current response text being accumulated.")

(defvar ollama-buddy--current-tool-calls nil
  "Accumulated tool calls during streaming.")

(defvar ollama-buddy--tool-call-iteration 0
  "Current iteration count for tool-call loops.")

(defvar ollama-buddy--response-start-marker nil
  "Marker for the start of the current response, used for pulsing.")

(defvar ollama-buddy--current-system-prompt-title nil
  "Title/name of the current system prompt for display purposes.")

(defvar ollama-buddy--current-system-prompt-source nil
  "Source of the current system prompt (user, manual).")

(defvar ollama-buddy--system-prompt-registry (make-hash-table :test 'equal)
  "Registry mapping system prompt content to metadata (title, source).")

(defvar ollama-buddy--current-attachments nil
  "List of files attached to the current conversation.
Each element is a plist with :file, :content, :size, and :type.")

(defvar ollama-buddy--attachment-history nil
  "History of attached files across conversations.")

(defvar ollama-buddy--model-context-sizes (make-hash-table :test 'equal)
  "Hash table mapping model names to their maximum context window sizes.")

(defvar ollama-buddy--model-context-sources (make-hash-table :test 'equal)
  "Hash table mapping model names to their context size source.
Values are `api' (from Ollama API), `fallback' (static), or `manual'.")

(defvar ollama-buddy--current-context-percentage nil
  "The current context window percentage used.")

(defvar ollama-buddy--current-context-tokens nil
  "The current token count used in the context window.")

(defvar ollama-buddy--current-context-max-size nil
  "The maximum context size for the current model.")

(defvar ollama-buddy--current-context-breakdown nil
  "Breakdown of token counts by type (history, system prompt, current prompt).")

(defvar ollama-buddy-remote-models nil
  "List of available remote models.")

(defvar ollama-buddy-cloud-models nil
  "List of available Ollama cloud models.
Populated dynamically from `ollama-buddy-cloud-models-url' via
`ollama-buddy--ensure-cloud-models'.  Cloud models require internet
access, so no static fallback is maintained.")

(defvar ollama-buddy--cloud-models-fetched nil
  "Non-nil if a cloud model fetch has been attempted this session.
Prevents repeated network attempts when offline.")

(defcustom ollama-buddy-cloud-models-url "https://ollama.com/api/tags"
  "URL for fetching available Ollama cloud models.
The endpoint returns JSON in the same format as the local
`/api/tags' endpoint.  Use `ollama-buddy-cloud-sync-models' to
force a refresh from this URL."
  :type 'string
  :group 'ollama-buddy)

(defun ollama-buddy--cloud-model-suffix (base-name)
  "Return the cloud model name for BASE-NAME.
If BASE-NAME already contains a colon-tag (e.g. `model:7b'),
append `-cloud'; otherwise append `:cloud'.  Names that already
end in `-cloud' or `:cloud' are returned unchanged."
  (cond
   ((string-suffix-p "-cloud" base-name) base-name)
   ((string-suffix-p ":cloud" base-name) base-name)
   ((string-match-p ":" base-name) (concat base-name "-cloud"))
   (t (concat base-name ":cloud"))))

(defun ollama-buddy--fetch-cloud-models ()
  "Fetch available cloud models from `ollama-buddy-cloud-models-url'.
Returns a list of model name strings with `-cloud' or `:cloud'
suffixes appended, sorted alphabetically, or nil on failure."
  (condition-case err
      (let ((buf (generate-new-buffer " *ollama-cloud-models*")))
        (unwind-protect
            (let ((exit-code
                   (call-process ollama-buddy-curl-executable nil buf nil
                                 "-s" ollama-buddy-cloud-models-url)))
              (when (zerop exit-code)
                (let* ((json (json-read-from-string
                              (with-current-buffer buf (buffer-string))))
                       (raw-models (append (alist-get 'models json) nil)))
                  (sort
                   (mapcar
                    (lambda (entry)
                      (ollama-buddy--cloud-model-suffix
                       (alist-get 'model entry)))
                    raw-models)
                   #'string<))))
          (kill-buffer buf)))
    (error
     (message "Failed to fetch cloud models: %s" (error-message-string err))
     nil)))

(defun ollama-buddy--ensure-cloud-models ()
  "Ensure `ollama-buddy-cloud-models' is populated.
Fetches from `ollama-buddy-cloud-models-url' on first access.
Does nothing if already fetched or if airplane mode is active."
  (unless (or ollama-buddy--cloud-models-fetched
              ollama-buddy-airplane-mode)
    (setq ollama-buddy--cloud-models-fetched t)
    (let ((fetched (ollama-buddy--fetch-cloud-models)))
      (when fetched
        (setq ollama-buddy-cloud-models fetched)))))

(defcustom ollama-buddy-cloud-api-key ""
  "API key for Ollama's cloud usage and balance endpoints.
Create a key at https://ollama.com/settings/keys and treat it like a
password; consider using `auth-source' instead of setting it directly.
When empty, `ollama-buddy-web-search-api-key' is used as a fallback."
  :type 'string
  :risky t
  :group 'ollama-buddy)

(defcustom ollama-buddy-cloud-balance-url "https://ollama.com/api/balance"
  "Endpoint for Ollama Cloud balance and credit information."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-cloud-usage-url "https://ollama.com/api/usage"
  "Endpoint for Ollama Cloud usage statistics."
  :type 'string
  :group 'ollama-buddy)

(defvar ollama-buddy--terminal-candidates
  '(("kitty"          . "-e")
    ("alacritty"      . "-e")
    ("foot"           . "-e")
    ("wezterm"        . "start --")
    ("ghostty"        . "-e")
    ("gnome-terminal" . "--")
    ("kgx"            . "-e")
    ("konsole"        . "-e")
    ("xfce4-terminal" . "-e")
    ("mate-terminal"  . "-e")
    ("lxterminal"     . "-e")
    ("tilix"          . "-e")
    ("terminator"     . "-e")
    ("st"             . "-e")
    ("urxvt"          . "-e")
    ("xterm"          . "-e"))
  "Alist of (TERMINAL . FLAG) candidates for auto-detection.
Ordered by preference - modern GPU-accelerated terminals first.")

(defun ollama-buddy--detect-terminal ()
  "Detect an available terminal emulator.
Checks in order:
1. $TERMINAL environment variable
2. $TERM_PROGRAM environment variable
3. xdg-terminal-exec (freedesktop standard)
4. Scan `ollama-buddy--terminal-candidates' on PATH
Returns (TERMINAL . FLAG) or nil if none found."
  (let ((env-terminal (getenv "TERMINAL"))
        (term-program (getenv "TERM_PROGRAM")))
    (cond
     ;; $TERMINAL - look up its flag, or default to -e
     ((and env-terminal (executable-find env-terminal))
      (let ((known (assoc (file-name-nondirectory env-terminal)
                          ollama-buddy--terminal-candidates)))
        (if known known (cons env-terminal "-e"))))
     ;; $TERM_PROGRAM - usually the bare name (e.g. "kitty", "WezTerm")
     ((and term-program
           (let ((name (downcase term-program)))
             (cl-find-if (lambda (entry)
                           (and (string= (car entry) name)
                                (executable-find name)))
                         ollama-buddy--terminal-candidates))))
     ;; xdg-terminal-exec (freedesktop.org standard, no flag needed)
     ((executable-find "xdg-terminal-exec")
      '("xdg-terminal-exec" . "-e"))
     ;; Fallback: scan known terminals on PATH
     (t (cl-find-if (lambda (entry) (executable-find (car entry)))
                    ollama-buddy--terminal-candidates)))))

(defcustom ollama-buddy-launch-terminal nil
  "Terminal emulator used by `ollama-buddy-launch'.
When nil (the default), auto-detects from common terminals on PATH."
  :type '(choice (const :tag "Auto-detect" nil) string)
  :group 'ollama-buddy)

(defcustom ollama-buddy-launch-terminal-flag nil
  "Flag used to pass a command to the terminal emulator.
When nil (the default), uses the flag from auto-detection.
Most terminals use \"-e\".  gnome-terminal uses \"--\"."
  :type '(choice (const :tag "Auto-detect" nil) string)
  :group 'ollama-buddy)

(defvar ollama-buddy--agent-registry
  ;; GUI-only integrations (chatgpt, hermes-desktop, vscode) are omitted
  ;; because this registry launches agents inside a terminal emulator.
  '((:name "claude"    :executable "claude"    :label "Claude Code")
    (:name "cline"     :executable "cline"     :label "Cline")
    (:name "codex"     :executable "codex"     :label "Codex")
    (:name "copilot"   :executable "copilot"   :label "Copilot CLI")
    (:name "droid"     :executable "droid"     :label "Droid")
    (:name "dsh"       :executable "dsh"       :label "DeepSeek Harness")
    (:name "hermes"    :executable "hermes"    :label "Hermes Agent")
    (:name "kimi"      :executable "kimi"      :label "Kimi Code CLI")
    (:name "muse"      :executable "muse"      :label "Muse Code")
    (:name "omp"       :executable "omp"       :label "OMP")
    (:name "opencode"  :executable "opencode"  :label "OpenCode")
    (:name "openclaw"  :executable "openclaw"  :label "OpenClaw")
    (:name "pi"        :executable "pi"        :label "Pi")
    (:name "pool"      :executable "pool"      :label "Pool")
    (:name "qwen"      :executable "qwen"      :label "Qwen Code"))
  "Registry of known launch agents.
Each entry is a plist with:
  :name       - Agent identifier (also the `ollama launch' frontend name
                for non-direct agents)
  :executable - Binary name to check on PATH
  :label      - Human-readable description
  :direct     - When non-nil, launch the executable directly in a terminal
                instead of going through `ollama launch'.  This allows
                external tools that are not built-in ollama integrations
                to participate in the launch workflow.
  :model-flag - CLI flag for passing the model (default \"--model\").
                Set to nil to skip passing a model entirely.")

(defcustom ollama-buddy-launch-extra-agents nil
  "Additional launch agents beyond the built-in registry.
Each entry is a plist (:name :executable :label) plus optional keys.
Entries here override built-in agents with the same :name.

Use :direct t for tools that are not `ollama launch' integrations:

  \\='((:name \"my-tool\" :executable \"my-tool\" :label \"My Tool\" :direct t))

Optional keys:
  :direct     - Non-nil to launch the executable directly (not via
                `ollama launch')
  :model-flag - CLI flag for model (default \"--model\", nil to skip)"
  :type '(repeat (plist :key-type keyword :value-type string))
  :group 'ollama-buddy)

(defcustom ollama-buddy-launch-small-model-threshold 7
  "Minimum parameter count (in billions) recommended for agent launch.
Coding agents like Claude Code, OpenCode, and Codex prepend large system
prompts (20,000+ tokens of tool definitions and instructions) to every
request.  Models below this threshold may appear unresponsive as they
struggle to process the context, especially without a dedicated GPU.
Set to nil to disable the warning."
  :type '(choice (const :tag "No warning" nil) integer)
  :group 'ollama-buddy)

(defun ollama-buddy--extract-model-param-size (model)
  "Extract the parameter size in billions from MODEL name.
Parses the tag portion after the colon, looking for patterns like
\"4b\", \"27b\", \"480b\".  Returns the number as a float, or nil
if the size cannot be determined."
  (when (and model (string-match ":\\([0-9.]+\\)b" model))
    (string-to-number (match-string 1 model))))

(defun ollama-buddy--get-agent-registry ()
  "Return the merged agent registry (built-in + user-defined).
User entries in `ollama-buddy-launch-extra-agents' override
built-in entries with the same :name."
  (let ((merged (copy-sequence ollama-buddy--agent-registry)))
    (dolist (agent ollama-buddy-launch-extra-agents)
      (let ((name (plist-get agent :name)))
        (setq merged (cl-remove-if
                      (lambda (a) (string= (plist-get a :name) name))
                      merged))
        (push agent merged)))
    merged))

(defun ollama-buddy--detect-available-agents ()
  "Return list of agent plists from the registry found on PATH.
Non-direct agents require both their executable and ollama.
Direct agents only require their own executable."
  (let ((ollama-available (executable-find ollama-buddy-ollama-executable)))
    (cl-remove-if-not
     (lambda (agent)
       (and (executable-find (plist-get agent :executable))
            (or (plist-get agent :direct) ollama-available)))
     (ollama-buddy--get-agent-registry))))

(defvar ollama-buddy-current-session-name nil
  "The name of the currently loaded session.")

(defvar ollama-buddy--background-operations nil
  "Alist of active background operations.
Each entry is (OPERATION-ID . DESCRIPTION) where OPERATION-ID
is a unique identifier and DESCRIPTION is displayed in the status line.")

(defvar ollama-buddy--status-update-timer nil
  "Timer for updating the status line with background operations.")

(defvar ollama-buddy--running-models-cache nil
  "Cache for running Ollama models.")

(defvar ollama-buddy--running-models-cache-timestamp nil
  "Timestamp when running models cache was last updated.")

(defvar ollama-buddy--models-cache nil
  "Cache for available Ollama models.")

(defvar ollama-buddy--models-cache-timestamp nil
  "Timestamp when models cache was last updated.")

(defvar ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)
  "Hash table mapping model name to metadata alist.
For local Ollama models the keys come from /api/tags with fields:
  size, parameter-size, quantization, family.
For remote models keys are the full prefixed name with fields:
  context-window, display-name.")

(defvar ollama-buddy--provider-labels
  '(("a:" . "OpenAI")
    ("c:" . "Anthropic")
    ("g:" . "Google")
    ("k:" . "Grok")
    ("p:" . "Copilot")
    ("s:" . "Mistral")
    ("d:" . "DeepSeek")
    ("r:" . "OpenRouter")
    ("n:" . "OpenCode Go"))
  "Alist mapping model prefix string to provider display name.")

(defvar ollama-buddy--context-window-table
  '(;; OpenAI - longer/more-specific prefixes must come before shorter ones
    ("gpt-4.1-mini"         . 1047576)
    ("gpt-4.1-nano"         . 1047576)
    ("gpt-4.1"              . 1047576)
    ("gpt-4o-mini"          . 128000)
    ("gpt-4o"               . 128000)
    ("gpt-4-turbo"          . 128000)
    ("gpt-4"                . 8192)
    ("gpt-3.5-turbo"        . 16385)
    ("gpt-5"                . 1000000)
    ("o1-mini"              . 128000)
    ("o1"                   . 200000)
    ("o3-mini"              . 200000)
    ("o3"                   . 200000)
    ("o4-mini"              . 200000)
    ;; Anthropic Claude - newer naming (no "3-") first, then legacy
    ("claude-opus-4"        . 200000)
    ("claude-sonnet-4"      . 200000)
    ("claude-haiku-4"       . 200000)
    ("claude-haiku"         . 200000)
    ("claude-3-7-sonnet"    . 200000)
    ("claude-3-5-sonnet"    . 200000)
    ("claude-3-5-haiku"     . 200000)
    ("claude-3-opus"        . 200000)
    ("claude-3-haiku"       . 200000)
    ;; Grok (xAI)
    ("grok-4"               . 256000)
    ("grok-3-mini"          . 131072)
    ("grok-3"               . 131072)
    ("grok-2"               . 131072)
    ("grok-1"               . 8192)
    ;; DeepSeek
    ("deepseek-v4.1-flash" . 1048576)
    ("deepseek-v4-flash"   . 1000000)
    ("deepseek-chat"        . 65536)
    ("deepseek-reasoner"    . 65536)
    ;; Mistral / Codestral
    ("codestral"            . 256000)
    ("mistral-large"        . 131072)
    ("mistral-small"        . 131072))
  "Static context window sizes (tokens) for well-known remote models.
Matched by prefix of the real model name (without provider prefix).
More specific prefixes must appear before less specific ones.")

(defun ollama-buddy--get-provider-label (model)
  "Return the provider display name for MODEL based on its prefix, or nil."
  (catch 'found
    (dolist (pair ollama-buddy--provider-labels)
      (when (string-prefix-p (car pair) model)
        (throw 'found (cdr pair))))))

(defun ollama-buddy--format-context-window (tokens)
  "Format TOKENS count as a compact context-window string.
Uses M suffix for >= 1M (e.g. \"1M ctx\"), k suffix for >= 1k (\"128k ctx\"),
and plain number below that."
  (when (and tokens (> tokens 0))
    (cond
     ((>= tokens 1000000)
      (format "%dM ctx" (round (/ (float tokens) 1000000))))
     ((>= tokens 1000)
      (format "%dk ctx" (/ tokens 1000)))
     (t (format "%d ctx" tokens)))))

(defun ollama-buddy--get-context-window (model)
  "Return context window size in tokens for MODEL, or nil if unknown.
Checks `ollama-buddy--models-metadata-cache' first, then the static
`ollama-buddy--context-window-table' matched by bare model name prefix.
Strips both local Ollama prefixes (o:, u:) and remote provider prefixes
(a:, c:, g:, etc.) before doing the static table lookup."
  (let* ((meta (gethash model ollama-buddy--models-metadata-cache))
         (cached (when meta (alist-get 'context-window meta))))
    (or cached
        (let* (;; Strip local prefix (o: / u:) first
               (after-local (ollama-buddy--get-real-model-name model))
               ;; Then strip any remote provider prefix (a:, c:, g: ...)
               (bare (or (catch 'stripped
                           (dolist (pair ollama-buddy--provider-labels)
                             (when (string-prefix-p (car pair) after-local)
                               (throw 'stripped
                                      (substring after-local
                                                 (length (car pair)))))))
                         after-local))
               (found nil))
          (dolist (pair ollama-buddy--context-window-table)
            (when (and (not found)
                       (string-prefix-p (car pair) bare))
              (setq found (cdr pair))))
          found))))

(defvar ollama-buddy--models-cache-ttl 5
  "Time-to-live for models cache in seconds.")

(defvar ollama-buddy-roles--current-role "default"
  "The currently active ollama-buddy role.")

(defvar ollama-buddy--history-edit-buffer "*Ollama History Edit*"
  "Buffer name for editing Ollama conversation history.")

(defvar ollama-buddy--saved-params-active nil
  "Saved copy of params-active before applying command-specific parameters.")

(defvar ollama-buddy--saved-params-modified nil
  "Saved copy of params-modified before applying command-specific parameters.")

(defvar ollama-buddy--current-system-prompt nil
  "The current system prompt if set.")

(defvar ollama-buddy--debug-buffer "*Ollama Debug*"
  "Buffer for showing raw JSON messages.")

(defvar ollama-buddy--current-request-temporary-model nil
  "For the current request don't make current model permanent.")

(defvar ollama-buddy--response-start-position nil
  "Marker for the start position of the current response.")

(defvar ollama-buddy--current-prompt nil
  "The current prompt.")

(defvar ollama-buddy--skip-inline-processing nil
  "When non-nil, skip @file/@search/@rag inline processing in `ollama-buddy--send'.
Bound dynamically by callers that embed raw file contents in prompts.")

(defvar ollama-buddy--current-session nil
  "Name of the currently active session, or nil if none.")

(defvar ollama-buddy--conversation-history-by-model (make-hash-table :test 'equal)
  "Hash table mapping model names to their conversation histories.")

(defvar ollama-buddy--token-usage-history nil
  "History of token usage for ollama-buddy interactions.")

;; savehist is required above, so register the variable directly.
(add-to-list 'savehist-additional-variables 'ollama-buddy--token-usage-history)

(defcustom ollama-buddy-token-history-max-size 500
  "Maximum number of entries to keep in `ollama-buddy--token-usage-history'.
When the history exceeds this size, oldest entries are trimmed."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-benchmark-prompt "Explain what a binary tree is in 2-3 sentences."
  "Prompt sent to each model during `ollama-buddy-benchmark-models'."
  :type 'string
  :group 'ollama-buddy)

(defcustom ollama-buddy-response-wait-threshold nil
  "Seconds before showing elapsed time on the \"Processing...\" status.
When non-nil, after this many seconds the status line will display
\"Processing... Ns\" while waiting for the first token.
Set to 0 to always show the timer, or nil to disable it."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Seconds"))
  :group 'ollama-buddy)

(defcustom ollama-buddy-show-activity-indicator t
  "Whether to show an animated activity bar in the chat header.
The bar distinguishes waiting, thinking, streaming, and tool activity."
  :type 'boolean
  :group 'ollama-buddy)

(defcustom ollama-buddy-activity-bar-width 7
  "Width of the animated activity bar, in characters."
  :type 'integer
  :group 'ollama-buddy)

(defcustom ollama-buddy-activity-indicator-interval 0.15
  "Seconds between activity-bar animation frames."
  :type 'number
  :group 'ollama-buddy)

(defface ollama-buddy-activity-thinking-face
  '((((class color) (background dark)) :foreground "#c678dd" :weight bold)
    (((class color) (background light)) :foreground "#8e44ad" :weight bold)
    (t :weight bold))
  "Face for the thinking activity indicator."
  :group 'ollama-buddy)

(defface ollama-buddy-activity-streaming-face
  '((((class color) (background dark)) :foreground "#98c379" :weight bold)
    (((class color) (background light)) :foreground "#2e7d32" :weight bold)
    (t :weight bold))
  "Face for the streaming activity indicator."
  :group 'ollama-buddy)

(defface ollama-buddy-activity-tools-face
  '((((class color) (background dark)) :foreground "#e5c07b" :weight bold)
    (((class color) (background light)) :foreground "#b26a00" :weight bold)
    (t :weight bold))
  "Face for the tool activity indicator."
  :group 'ollama-buddy)

(defface ollama-buddy-activity-waiting-face
  '((((class color) (background dark)) :foreground "#61afef" :weight bold)
    (((class color) (background light)) :foreground "#1565c0" :weight bold)
    (t :weight bold))
  "Face for the waiting activity indicator."
  :group 'ollama-buddy)

(defvar ollama-buddy--response-wait-start nil
  "Timestamp (`float-time') when the current request was sent, nil when idle.")

(defvar ollama-buddy--response-wait-timer nil
  "Timer object for the response-wait elapsed display.")

(defvar ollama-buddy--response-wait-duration nil
  "Seconds waited for first token in the current/last request.")

(defvar ollama-buddy--response-avg-wait nil
  "Average wait time for the current model, used for countdown display.")

(defvar ollama-buddy--response-countdown-marker nil
  "Marker pointing to the start of countdown text in the RESPONSE header.")

(defconst ollama-buddy--response-heading-regexp
  "^\\*\\* \\[.*: RESPONSE.*\\]"
  "Regexp matching a response heading line.
The `.*` after RESPONSE covers the countdown suffix (for example
`~3s`) and the `with N image(s)` suffix.")

(defvar ollama-buddy--response-heading-marker nil
  "Marker at the start of the current `** [model: RESPONSE]` heading.
Used by `ollama-buddy--insert-response-properties' to add a property
drawer after the response is complete.")

(defvar ollama-buddy--current-token-count 0
  "Counter for tokens in the current response.")

(defvar ollama-buddy--last-response-metrics nil
  "Exact metrics from the final streaming chunk of the last response.
Plist keys are `:eval-count', `:prompt-eval-count',
`:prompt-eval-cached-count', `:eval-duration',
`:total-duration', and `:load-duration'.  Durations are in seconds.")

(defvar ollama-buddy--current-token-start-time nil
  "Timestamp when the current response started.")

(defvar ollama-buddy--token-update-interval 0.5
  "How often to update the token rate display, in seconds.")

(defvar ollama-buddy--token-update-timer nil
  "Timer for updating token rate display.")

(defvar ollama-buddy--activity-frame 0
  "Current animation frame for the chat activity indicator.")

(defvar ollama-buddy--activity-timer nil
  "Timer driving the animated activity indicator.")

(defvar ollama-buddy--last-token-count 0
  "Token count at last update interval.")

(defvar ollama-buddy--last-update-time nil
  "Timestamp of last token rate update.")

(defvar ollama-buddy--prompt-history nil
  "History of prompts used in ollama-buddy.")

(defvar ollama-buddy--last-status-check nil
  "Timestamp of last Ollama status check.")

(defvar ollama-buddy--status-cache nil
  "Cached status of Ollama connection.")

(defvar ollama-buddy--status-cache-ttl 5
  "Time in seconds before status cache expires.")

(defvar ollama-buddy--current-model nil
  "Current model being used for Ollama requests.")

(defvar ollama-buddy--chat-buffer "*Ollama Buddy Chat*"
  "Chat interaction buffer.")

(defvar ollama-buddy--active-process nil
  "Active Ollama process.")

(defvar ollama-buddy--stream-pending ""
  "Pending partial data from the stream not yet forming a complete JSON line.")

(defvar ollama-buddy--request-cancelled nil
  "Non-nil when the current request was explicitly cancelled by the user.")

(defvar-local ollama-buddy--turn-history-checkpoint nil
  "History length at the start of the current chat turn.
Used to discard a cancelled turn's user message, tool calls, and tool
results so they cannot affect the next request.")

(defvar ollama-buddy--stream-http-status nil
  "Non-nil when the current stream received a non-2xx HTTP response.
Holds the integer status code (e.g. 429).  The filter accumulates the full
error body and displays it; the sentinel suppresses its normal completion
message while this is set.")

(defvar ollama-buddy--status "Idle"
  "Current status of the Ollama request.")

(defvar-local ollama-buddy--header-status nil
  "Status shown in this chat buffer's header line.
When nil, use the global `ollama-buddy--status'.  Keeping a copy per
buffer means completing a scratch session cannot leave that buffer's
activity bar showing the status of another active session.")

(defvar ollama-buddy--suppress-tools-once nil
  "When non-nil, omit the tools schema from the very next send request.
Cleared automatically after it has been consumed.")

(defvar-local ollama-buddy--header-line-remapped nil
  "Non-nil if the header-line face has been remapped in this buffer.")

(defvar-local ollama-buddy--unguarded-header-cookie nil
  "Face-remap cookie for the red unguarded-mode header line.
Stored so it can be removed when unguarded mode is toggled off.")

(defvar ollama-buddy--model-letters nil
  "Alist mapping letters to model names.")

(defvar ollama-buddy--multishot-sequence nil
  "Current sequence of models for multishot execution.")

(defvar ollama-buddy--multishot-progress 0
  "Progress through current multishot sequence.")

(defvar ollama-buddy--multishot-prompt nil
  "The prompt being used for the current multishot sequence.")

(defcustom ollama-buddy-multishot-timeout 120
  "Per-model timeout in seconds during multishot sequences.
When a model takes longer than this, its request is cancelled and
the next model in the sequence is tried.  Set to nil to disable."
  :type '(choice (const :tag "Disabled" nil)
                 (integer :tag "Seconds"))
  :group 'ollama-buddy)

(defvar ollama-buddy--multishot-timer nil
  "Timer for the current multishot per-model timeout.")

(defvar ollama-buddy--model-handlers (make-hash-table :test 'equal)
  "Map of model prefixes to handler functions.")

;;; Multi-session support
;; ============================================================================

(cl-defstruct (ollama-buddy-session (:constructor ollama-buddy--make-session))
  "A single Ollama Buddy chat session."
  buffer
  name
  scratch
  state)

(defvar ollama-buddy--sessions nil
  "List of active `ollama-buddy-session' objects.")

(defvar ollama-buddy--active-session nil
  "The session whose state is currently loaded into the global variables.")

(defvar-local ollama-buddy--session nil
  "The `ollama-buddy-session' associated with the current buffer.")

(defconst ollama-buddy--session-state-variables
  '(ollama-buddy--current-model
    ollama-buddy--current-session
    ollama-buddy-current-session-name
    ollama-buddy--conversation-history-by-model
    ollama-buddy--current-attachments
    ollama-buddy--attachment-history
    ollama-buddy--current-system-prompt
    ollama-buddy--current-system-prompt-title
    ollama-buddy--current-system-prompt-source
    ollama-buddy--current-tone
    ollama-buddy--current-request-temporary-model
    ollama-buddy--current-prompt
    ollama-buddy--response-start-position
    ollama-buddy--current-response
    ollama-buddy--current-tool-calls
    ollama-buddy--tool-call-iteration
    ollama-buddy--response-start-marker
    ollama-buddy--in-reasoning-section
    ollama-buddy--current-context-percentage
    ollama-buddy--current-context-tokens
    ollama-buddy--current-context-max-size
    ollama-buddy--current-context-breakdown
    ollama-buddy--last-response-metrics
    ollama-buddy--active-process
    ollama-buddy--stream-pending
    ollama-buddy--request-cancelled
    ollama-buddy--stream-http-status
    ollama-buddy--status
    ollama-buddy--suppress-tools-once
    ollama-buddy--response-format
    ollama-buddy--multishot-sequence
    ollama-buddy--multishot-progress
    ollama-buddy--multishot-prompt
    ollama-buddy--multishot-timer
    ollama-buddy--token-update-timer
    ollama-buddy--current-token-count
    ollama-buddy--current-token-start-time
    ollama-buddy--last-token-count
    ollama-buddy--last-update-time
    ollama-buddy--response-wait-start
    ollama-buddy--response-wait-timer
    ollama-buddy--response-wait-duration
    ollama-buddy--response-avg-wait
    ollama-buddy--response-countdown-marker
    ollama-buddy--response-heading-marker
    ollama-buddy--saved-params-active
    ollama-buddy--saved-params-modified
    ollama-buddy-params-active
    ollama-buddy-params-modified
    ollama-buddy-tools-enabled
    ollama-buddy-tools-auto-execute
    ollama-buddy-tools-unguarded
    ollama-buddy-tools--current-iteration
    ollama-buddy-tools--pending-calls
    ollama-buddy-tools--pause-continuation
    ollama-buddy-tools--session-paused
    ollama-buddy-tools--stop-after-batch
    ollama-buddy-rag--current-results
    ollama-buddy-rag--search-history
    ollama-buddy-web-search--current-results
    ollama-buddy-web-search--history
    ollama-buddy-web-search--last-raw-results
    ollama-buddy-remote--request-start-time
    ollama-buddy-remote--streaming-buffer
    ollama-buddy-remote--streaming-start-point
    ollama-buddy-remote--streaming-token-count
    ollama-buddy-remote--streaming-response
    ollama-buddy-remote--streaming-prompt
    ollama-buddy-remote--streaming-headers-done
    ollama-buddy-remote--streaming-content-extractor
    ollama-buddy-remote--streaming-provider-name
    ollama-buddy-remote--streaming-temp-file
    ollama-buddy-remote--streaming-tool-call-acc
    ollama-buddy-remote--streaming-tool-continuation-p
    ollama-buddy-remote--streaming-http-error
    ollama-buddy-remote--streaming-http-status
    ollama-buddy-remote--tool-continuation-p
    ollama-buddy--reasoning-skip-newlines
    ollama-buddy--reasoning-marker-found
    ollama-buddy--reasoning-status-message
    ollama-buddy--start-point)
  "Global variables that hold per-session chat state.
Their values are swapped when switching between chat buffers.")

(defconst ollama-buddy--session-reset-variables
  '(ollama-buddy--current-session
    ollama-buddy-current-session-name
    ollama-buddy--current-attachments
    ollama-buddy--attachment-history
    ollama-buddy--current-system-prompt
    ollama-buddy--current-system-prompt-title
    ollama-buddy--current-system-prompt-source
    ollama-buddy--current-request-temporary-model
    ollama-buddy--current-prompt
    ollama-buddy--response-start-position
    ollama-buddy--current-response
    ollama-buddy--current-tool-calls
    ollama-buddy--response-start-marker
    ollama-buddy--in-reasoning-section
    ollama-buddy--current-context-percentage
    ollama-buddy--current-context-tokens
    ollama-buddy--current-context-max-size
    ollama-buddy--current-context-breakdown
    ollama-buddy--last-response-metrics
    ollama-buddy--active-process
    ollama-buddy--request-cancelled
    ollama-buddy--stream-http-status
    ollama-buddy--suppress-tools-once
    ollama-buddy--response-format
    ollama-buddy--multishot-sequence
    ollama-buddy--multishot-prompt
    ollama-buddy--multishot-timer
    ollama-buddy--token-update-timer
    ollama-buddy--current-token-start-time
    ollama-buddy--last-token-count
    ollama-buddy--last-update-time
    ollama-buddy--response-wait-start
    ollama-buddy--response-wait-timer
    ollama-buddy--response-wait-duration
    ollama-buddy--response-avg-wait
    ollama-buddy--response-countdown-marker
    ollama-buddy--response-heading-marker
    ollama-buddy--saved-params-active
    ollama-buddy--saved-params-modified
    ollama-buddy-tools--current-iteration
    ollama-buddy-tools--pending-calls
    ollama-buddy-tools--pause-continuation
    ollama-buddy-tools--session-paused
    ollama-buddy-tools--stop-after-batch
    ollama-buddy-rag--current-results
    ollama-buddy-rag--search-history
    ollama-buddy-web-search--current-results
    ollama-buddy-web-search--history
    ollama-buddy-web-search--last-raw-results
    ollama-buddy-remote--request-start-time
    ollama-buddy-remote--streaming-buffer
    ollama-buddy-remote--streaming-start-point
    ollama-buddy-remote--streaming-token-count
    ollama-buddy-remote--streaming-response
    ollama-buddy-remote--streaming-prompt
    ollama-buddy-remote--streaming-headers-done
    ollama-buddy-remote--streaming-content-extractor
    ollama-buddy-remote--streaming-provider-name
    ollama-buddy-remote--streaming-temp-file
    ollama-buddy-remote--streaming-tool-call-acc
    ollama-buddy-remote--streaming-tool-continuation-p
    ollama-buddy-remote--streaming-http-error
    ollama-buddy-remote--streaming-http-status
    ollama-buddy-remote--tool-continuation-p
    ollama-buddy--reasoning-skip-newlines
    ollama-buddy--reasoning-marker-found
    ollama-buddy--reasoning-status-message
    ollama-buddy--start-point)
  "Session state variables reset when starting a new chat session.")

(defun ollama-buddy--session-state-capture ()
  "Return an alist of the current session state.
Unbound variables are recorded as the symbol `unbound' so restoring
can make them unbound again; `ollama-buddy--current-response' uses
`boundp' as its response-in-progress flag."
  (let (state)
    (dolist (var ollama-buddy--session-state-variables)
      (push (cons var (if (boundp var)
                          (default-value var)
                        'unbound))
            state))
    (nreverse state)))

(defconst ollama-buddy--session-must-stay-unbound
  '(ollama-buddy--current-response)
  "Session state variables that use `boundp' as a state flag.
These are made unbound when their saved value is `unbound'.  Other
variables recorded as unbound are reset to nil so late-loaded modules
do not lose their variable definitions when the last session is killed.")

(defun ollama-buddy--session-state-restore (state)
  "Restore session STATE into the global variables.
Entries whose value is the symbol `unbound' are made unbound again
only for variables in `ollama-buddy--session-must-stay-unbound'.
All other unbound entries are reset to nil instead, because the
initial state is captured before optional modules load and may refer
to variables those modules later define."
  (dolist (pair state)
    (if (eq (cdr pair) 'unbound)
        (if (memq (car pair) ollama-buddy--session-must-stay-unbound)
            (when (boundp (car pair))
              (makunbound (car pair)))
          (set-default (car pair) nil))
      (set-default (car pair) (cdr pair)))))

(defun ollama-buddy--session-for-buffer (buffer)
  "Return the session associated with BUFFER, or nil."
  (seq-find (lambda (session)
              (eq (ollama-buddy-session-buffer session) buffer))
            ollama-buddy--sessions))

(defun ollama-buddy--live-sessions ()
  "Return sessions whose buffers are still alive."
  (seq-filter (lambda (session)
                (buffer-live-p (ollama-buddy-session-buffer session)))
              ollama-buddy--sessions))

(defun ollama-buddy--user-sessions ()
  "Return live, user-visible sessions, excluding the scratch session."
  (seq-remove (lambda (session)
                (ollama-buddy-session-scratch session))
              (ollama-buddy--live-sessions)))

(defun ollama-buddy--session-display-name (session)
  "Return a human-readable name for SESSION."
  (or (ollama-buddy-session-name session)
      (buffer-name (ollama-buddy-session-buffer session))))

(defun ollama-buddy--next-session-buffer-name ()
  "Return an unused chat buffer name."
  (let ((index 1) name)
    (while (get-buffer
            (setq name (if (= index 1)
                           "*Ollama Buddy Chat*"
                         (format "*Ollama Buddy Chat %d*" index))))
      (setq index (1+ index)))
    name))

(defun ollama-buddy--new-session-state ()
  "Return a fresh session state, inheriting model, tone, and tools."
  (let ((state (copy-sequence (ollama-buddy--session-state-capture))))
    (dolist (var ollama-buddy--session-reset-variables)
      (setf (alist-get var state) nil))
    (setf (alist-get 'ollama-buddy--conversation-history-by-model state)
          (make-hash-table :test 'equal))
    (setf (alist-get 'ollama-buddy--status state) "Idle")
    (setf (alist-get 'ollama-buddy--stream-pending state) "")
    (setf (alist-get 'ollama-buddy--current-token-count state) 0)
    (setf (alist-get 'ollama-buddy--multishot-progress state) 0)
    (setf (alist-get 'ollama-buddy--tool-call-iteration state) 0)
    (setf (alist-get 'ollama-buddy-tools--current-iteration state) 0)
    (setf (alist-get 'ollama-buddy-remote--streaming-token-count state) 0)
    (setf (alist-get 'ollama-buddy-remote--streaming-response state) "")
    (setf (alist-get 'ollama-buddy-remote--streaming-buffer state) "")
    (setf (alist-get 'ollama-buddy-params-active state)
          (copy-tree
           (or (ignore-errors
                 (eval (car (get 'ollama-buddy-params-active 'standard-value))))
               ollama-buddy-params-active)))
    (setf (alist-get 'ollama-buddy-params-modified state) nil)
    ;; `ollama-buddy--current-response' uses `boundp' as its in-progress
    ;; flag, so a fresh session must restore it unbound, not nil.
    (setf (alist-get 'ollama-buddy--current-response state) 'unbound)
    state))

(defun ollama-buddy--session-activate (session)
  "Make SESSION the active chat session."
  (when (and session
             (buffer-live-p (ollama-buddy-session-buffer session)))
    (unless (eq session ollama-buddy--active-session)
      (when ollama-buddy--active-session
        (setf (ollama-buddy-session-state ollama-buddy--active-session)
              (ollama-buddy--session-state-capture)))
      (setq ollama-buddy--active-session session)
      (ollama-buddy--session-state-restore
       (ollama-buddy-session-state session)))
    (set-default 'ollama-buddy--chat-buffer
                 (buffer-name (ollama-buddy-session-buffer session)))
    (set-default 'ollama-buddy--current-session
                 (ollama-buddy-session-name session))
    (set-default 'ollama-buddy-current-session-name
                 (ollama-buddy-session-name session))
    (with-current-buffer (ollama-buddy-session-buffer session)
      (setq-local ollama-buddy--session session))
    session))

(defun ollama-buddy--create-session (&optional name buffer-name scratch)
  "Create and register a new chat session named NAME.
BUFFER-NAME overrides the generated buffer name.  SCRATCH non-nil marks
the session as the disposable scratch session used by role commands."
  (let* ((buffer (generate-new-buffer
                  (or buffer-name (ollama-buddy--next-session-buffer-name))))
         (session-name (or name
                           (string-trim (buffer-name buffer) "\\*" "\\*")))
         (session (ollama-buddy--make-session
                   :buffer buffer
                   :name session-name
                   :scratch scratch
                   :state (ollama-buddy--new-session-state))))
    (with-current-buffer buffer
      (setq-local ollama-buddy--session session)
      (add-hook 'kill-buffer-hook
                #'ollama-buddy--session-buffer-killed nil t))
    (push session ollama-buddy--sessions)
    session))

(defun ollama-buddy--scratch-session ()
  "Return the live scratch session, creating one when needed.
The scratch session is a disposable chat used for role-menu queries
so they never disturb a longer conversation."
  (or (seq-find (lambda (session)
                  (and (ollama-buddy-session-scratch session)
                       (buffer-live-p (ollama-buddy-session-buffer session))))
                ollama-buddy--sessions)
      (ollama-buddy--create-session "Scratch" "*Ollama Buddy Scratch*" t)))

(defun ollama-buddy--adopt-session-buffer (buffer)
  "Create a session object for an existing chat BUFFER."
  (or (ollama-buddy--session-for-buffer buffer)
      (let ((session (ollama-buddy--make-session
                      :buffer buffer
                      :name (buffer-local-value
                             'ollama-buddy-current-session-name buffer)
                      :state (ollama-buddy--session-state-capture))))
        (with-current-buffer buffer
          (setq-local ollama-buddy--session session)
          (add-hook 'kill-buffer-hook
                    #'ollama-buddy--session-buffer-killed nil t))
        (push session ollama-buddy--sessions)
        session)))

(defun ollama-buddy--with-session-context (session function preserve-buffer)
  "Call FUNCTION with SESSION's state active.
When PRESERVE-BUFFER is non-nil, keep the current buffer selected instead
of switching to the session's chat buffer."
  (cond
   ((null session)
    (funcall function))
   ;; A callback belonging to a dead session must not run against the
   ;; wrong live session.  There is no safe context to restore.
   ((not (buffer-live-p (ollama-buddy-session-buffer session)))
    nil)
   (t
    (let ((previous ollama-buddy--active-session))
      (when previous
        (setf (ollama-buddy-session-state previous)
              (ollama-buddy--session-state-capture)))
      (unwind-protect
          (progn
            (unless (eq session previous)
              (setq ollama-buddy--active-session session)
              (ollama-buddy--session-state-restore
               (ollama-buddy-session-state session)))
            (set-default 'ollama-buddy--chat-buffer
                         (buffer-name
                          (ollama-buddy-session-buffer session)))
            (if preserve-buffer
                (funcall function)
              (with-current-buffer (ollama-buddy-session-buffer session)
                (funcall function))))
        (setf (ollama-buddy-session-state session)
              (ollama-buddy--session-state-capture))
        (setq ollama-buddy--active-session previous)
        (if (and previous
                 (buffer-live-p (ollama-buddy-session-buffer previous)))
            (progn
              (ollama-buddy--session-state-restore
               (ollama-buddy-session-state previous))
              (set-default 'ollama-buddy--chat-buffer
                           (buffer-name
                            (ollama-buddy-session-buffer previous))))
          (ollama-buddy--session-state-restore
           ollama-buddy--initial-session-state)
          (set-default 'ollama-buddy--chat-buffer "*Ollama Buddy Chat*")))))))

(defun ollama-buddy--with-session (session function)
  "Call FUNCTION with SESSION's state active and its buffer current."
  (ollama-buddy--with-session-context session function nil))

(defun ollama-buddy--with-session-state (session function)
  "Call FUNCTION with SESSION's state active, preserving the current buffer."
  (ollama-buddy--with-session-context session function t))

(defun ollama-buddy--session-timer-function (session function)
  "Return a timer callback running FUNCTION in SESSION."
  (lambda (&rest args)
    (ollama-buddy--with-session
     session
     (lambda () (apply function args)))))

(defun ollama-buddy--session-callback (session function)
  "Return an async callback running FUNCTION in SESSION."
  (lambda (&rest args)
    (ollama-buddy--with-session
     session
     (lambda () (apply function args)))))

(defun ollama-buddy--url-retrieve-in-session (url callback &rest args)
  "Call `url-retrieve' for URL with CALLBACK bound to the active session.
The URL response buffer is kept current while CALLBACK runs."
  (let ((session ollama-buddy--active-session))
    (apply #'url-retrieve
           url
           (lambda (&rest callback-args)
             (ollama-buddy--with-session-state
              session
              (lambda () (apply callback callback-args))))
           args)))

(defun ollama-buddy--session-stop (session)
  "Stop any process and timers belonging to SESSION."
  (let ((state (ollama-buddy-session-state session)))
    (when-let* ((process (alist-get 'ollama-buddy--active-process state)))
      (when (processp process)
        (let ((temp-file (or (process-get process :temp-file)
                             (alist-get
                              'ollama-buddy-remote--streaming-temp-file
                              state)))
              (header-file (process-get process :header-file)))
          (when (and temp-file (stringp temp-file) (file-exists-p temp-file))
            (ignore-errors (delete-file temp-file)))
          (when (and header-file (stringp header-file)
                     (file-exists-p header-file))
            (ignore-errors (delete-file header-file))))
        (when (process-live-p process)
          (set-process-sentinel process nil)
          (set-process-filter process nil)
          (delete-process process))
        (when-let* ((process-buffer (process-buffer process)))
          (when (buffer-live-p process-buffer)
            (kill-buffer process-buffer)))))
    (dolist (var '(ollama-buddy--token-update-timer
                   ollama-buddy--response-wait-timer
                   ollama-buddy--multishot-timer))
      (when-let* ((timer (alist-get var state)))
        (when (timerp timer)
          (cancel-timer timer))))))

(defun ollama-buddy--session-buffer-killed ()
  "Clean up the session associated with the buffer being killed."
  (let ((session (ollama-buddy--session-for-buffer (current-buffer))))
    (when session
      (when (eq session ollama-buddy--active-session)
        (setf (ollama-buddy-session-state session)
              (ollama-buddy--session-state-capture)))
      (ollama-buddy--session-stop session)
      (setq ollama-buddy--sessions (delq session ollama-buddy--sessions))
      (when (eq session ollama-buddy--active-session)
        (setq ollama-buddy--active-session nil)
        (let ((next (car (ollama-buddy--live-sessions))))
          (if next
              (ollama-buddy--session-activate next)
            (ollama-buddy--session-state-restore
             ollama-buddy--initial-session-state)
            (set-default 'ollama-buddy--chat-buffer
                         "*Ollama Buddy Chat*")))))))

(defun ollama-buddy--sync-active-session ()
  "Switch the active session to the chat buffer being visited."
  (when (and (derived-mode-p 'org-mode)
             (bound-and-true-p ollama-buddy-mode))
    (let ((session (ollama-buddy--session-for-buffer (current-buffer))))
      (when (and session
                 (not (eq session ollama-buddy--active-session)))
        (ollama-buddy--session-activate session)))))

(add-hook 'pre-command-hook #'ollama-buddy--sync-active-session)

(defvar ollama-buddy--initial-session-state nil
  "Session state captured when Ollama Buddy was loaded.")

(unless ollama-buddy--initial-session-state
  (setq ollama-buddy--initial-session-state
        (ollama-buddy--session-state-capture)))

;; Core utility functions
;; Backend detection and validation
(defun ollama-buddy--validate-curl-executable ()
  "Check if curl executable is available and working."
  (condition-case nil
      (zerop (call-process ollama-buddy-curl-executable nil nil nil "--version"))
    (error nil)))

(defun ollama-buddy--get-effective-backend ()
  "Get the effective communication backend, with fallback logic."
  (cond
   ;; If explicitly set to curl, validate it's available
   ((eq ollama-buddy-communication-backend 'curl)
    (cond
     ((not (featurep 'ollama-buddy-curl))
      (message "Curl backend: ollama-buddy-curl not loaded (use C-c e to switch properly), falling back to network-process")
      (setq ollama-buddy-communication-backend 'network-process)
      'network-process)
     ((not (and (fboundp 'ollama-buddy-curl--validate-executable)
                (ollama-buddy-curl--validate-executable)))
      (message "Curl backend: '%s' executable not found, falling back to network-process"
               (if (boundp 'ollama-buddy-curl-executable)
                   ollama-buddy-curl-executable
                 "curl"))
      (setq ollama-buddy-communication-backend 'network-process)
      'network-process)
     (t 'curl)))
   ;; Default to network-process
   (t 'network-process)))

;; Modified backend dispatcher functions
(defun ollama-buddy--make-request-backend (endpoint method &optional payload)
  "Make request using the configured backend."
  (let ((backend (ollama-buddy--get-effective-backend)))
    (cond
     ((eq backend 'curl)
      (ollama-buddy-curl--make-request endpoint method payload))
     (t
      (ollama-buddy--make-request endpoint method payload)))))

(defun ollama-buddy--make-request-async-backend (endpoint method payload callback)
  "Make async request using the configured backend."
  (let ((backend (ollama-buddy--get-effective-backend)))
    (cond
     ((eq backend 'curl)
      (ollama-buddy-curl--make-request-async endpoint method payload callback))
     (t
      (ollama-buddy--make-request-async endpoint method payload callback)))))

(defun ollama-buddy--send-backend (prompt &optional specified-model tool-continuation-p)
  "Send prompt using the configured backend."
  (let* ((model (or specified-model
                    (ollama-buddy--default-or-first-model)))
         (backend (ollama-buddy--get-effective-backend)))
    (if (and ollama-buddy-airplane-mode
             (ollama-buddy--internet-model-p model))
        (message "✈ Airplane mode is active - %s requires internet access" model)
      (cond
       ((eq backend 'curl)
        (ollama-buddy-curl--send prompt specified-model tool-continuation-p))
       (t
        (ollama-buddy--send prompt specified-model tool-continuation-p))))))

;; Function to test communication backend
(defun ollama-buddy-test-communication-backend ()
  "Test the current communication backend."
  (interactive)
  (let ((backend (ollama-buddy--get-effective-backend)))
    (message "Testing %s backend..." backend)
    (condition-case err
        (if (ollama-buddy--make-request-backend "/api/tags" "GET")
            (message "%s backend working correctly!" (capitalize (symbol-name backend)))
          (message "%s backend failed to get response" (capitalize (symbol-name backend))))
      (error
       (message "%s backend failed: %s" (capitalize (symbol-name backend)) 
                (error-message-string err))))))

;; Function to switch backend interactively
(defun ollama-buddy-switch-communication-backend ()
  "Interactively switch communication backend.
When selecting curl, automatically loads `ollama-buddy-curl' and
validates the curl executable is available."
  (interactive)
  (let ((current-backend ollama-buddy-communication-backend)
        (new-backend (intern (completing-read
                              "Select communication backend: "
                              '("network-process" "curl") nil t))))
    (when (eq new-backend 'curl)
      (unless (require 'ollama-buddy-curl nil t)
        (user-error "Cannot switch to curl: ollama-buddy-curl.el not found in load-path"))
      (unless (and (fboundp 'ollama-buddy-curl--validate-executable)
                   (ollama-buddy-curl--validate-executable))
        (user-error "Cannot switch to curl: '%s' executable not found"
                    (if (boundp 'ollama-buddy-curl-executable)
                        ollama-buddy-curl-executable
                      "curl"))))
    (setq ollama-buddy-communication-backend new-backend)
    (message "Switched from %s to %s backend"
             current-backend new-backend)
    (ollama-buddy--update-status new-backend)
    (ollama-buddy-test-communication-backend)))

(defun ollama-buddy--extract-title-from-content (content)
  "Extract a meaningful title from system prompt CONTENT."
  (when (and content (stringp content))
    (let ((content-clean (string-trim content))
          title)
      (cond
       ;; Pattern: "You are a/an [role]"
       ((string-match "^[Yy]ou are \\(?:a\\|an\\) \\([^.,:;!?\n]+\\)" content-clean)
        (setq title (capitalize (match-string 1 content-clean))))
       
       ;; Pattern: "Act as [role]"
       ((string-match "^[Aa]ct as \\(?:a\\|an\\|the\\)?\\s-*\\([^.,:;!?\n]+\\)" content-clean)
        (setq title (capitalize (match-string 1 content-clean))))
       
       ;; Pattern: "I want you to act as [role]"
       ((string-match "[Ii] want you to act as \\(?:a\\|an\\|the\\)?\\s-*\\([^.,:;!?\n]+\\)" content-clean)
        (setq title (capitalize (match-string 1 content-clean))))
       
       ;; Pattern: "Your role is [role]"
       ((string-match "[Yy]our role is \\(?:a\\|an\\|the\\)?\\s-*\\([^.,:;!?\n]+\\)" content-clean)
        (setq title (capitalize (match-string 1 content-clean))))
       
       ;; Fallback: Use first few words
       (t
        (let ((words (split-string content-clean)))
          (when words
            (setq title (mapconcat 'identity (seq-take words 3) " "))
            (when (> (length title) 30)
              (setq title (concat (substring title 0 27) "...")))))))
      
      ;; Clean up the title
      (when title
        (setq title (replace-regexp-in-string "\\s-+" " " title))
        (setq title (string-trim title))
        (when (> (length title) 40)
          (setq title (concat (substring title 0 37) "..."))))
      
      (or title "Custom Prompt"))))

(defun ollama-buddy--register-system-prompt (content title source)
  "Register system prompt CONTENT with TITLE and SOURCE metadata."
  (when (and content (stringp content) (not (string-empty-p content)))
    (let ((content-hash (secure-hash 'sha256 content)))
      (puthash content-hash
               (list :title title
                     :source source
                     :content content
                     :timestamp (current-time))
               ollama-buddy--system-prompt-registry)
      ;; Set current metadata
      (setq ollama-buddy--current-system-prompt-title title
            ollama-buddy--current-system-prompt-source source))))

(defun ollama-buddy--get-system-prompt-metadata (content)
  "Get metadata for system prompt CONTENT, generating title if needed."
  (when (and content (stringp content) (not (string-empty-p content)))
    (let* ((content-hash (secure-hash 'sha256 content))
           (metadata (gethash content-hash ollama-buddy--system-prompt-registry)))
      (unless metadata
        ;; Generate metadata if not found
        (let ((title (ollama-buddy--extract-title-from-content content)))
          (setq metadata (list :title title
                               :source "manual"
                               :content content
                               :timestamp (current-time)))
          (puthash content-hash metadata ollama-buddy--system-prompt-registry)))
      metadata)))

(defun ollama-buddy--update-system-prompt-display-info (content)
  "Update display information for the current system prompt CONTENT."
  (if (and content (not (string-empty-p content)))
      (let ((metadata (ollama-buddy--get-system-prompt-metadata content)))
        (setq ollama-buddy--current-system-prompt-title (plist-get metadata :title)
              ollama-buddy--current-system-prompt-source (plist-get metadata :source)))
    (setq ollama-buddy--current-system-prompt-title nil
          ollama-buddy--current-system-prompt-source nil)))

(defun ollama-buddy--get-prompt-content ()
  "Extract the current prompt content from the buffer.
Returns a cons cell (TEXT . POINT) with the prompt text and point position."
  (save-excursion
    (goto-char (point-max))
    (if (re-search-backward ">> \\(?:PROMPT\\|SYSTEM PROMPT\\):" nil t)
        (let ((start-point (point)))
          (search-forward ":")
          (cons (string-trim (buffer-substring-no-properties
                              (point) (point-max)))
                start-point))
      (cons "" nil))))

(defun ollama-buddy-set-system-prompt-with-title ()
  "Set the current prompt as a system prompt, allowing user to specify a title."
  (interactive)
  (let* ((prompt-data (ollama-buddy--get-prompt-content))
         (prompt-text (car prompt-data))
         (title (read-string "Title for this system prompt: "
                             (ollama-buddy--extract-title-from-content prompt-text))))
    
    ;; Add to history if non-empty
    (when (and prompt-text (not (string-empty-p prompt-text)))
      (put 'ollama-buddy--cycle-prompt-history 'history-position -1)
      (add-to-history 'ollama-buddy--prompt-history prompt-text))
    
    ;; Set as system prompt with metadata
    (setq ollama-buddy--current-system-prompt prompt-text)
    (ollama-buddy--register-system-prompt prompt-text title "manual")
    
    ;; Update the UI to reflect the change
    (ollama-buddy--prepare-prompt-area t t t)
    (ollama-buddy--prepare-prompt-area nil nil)
    
    ;; Update status to show system prompt is set
    (ollama-buddy--update-status "System prompt set")
    (message "System prompt set: %s" title)))

(defun ollama-buddy--get-system-prompt-display ()
  "Get display text for the current system prompt."
  (cond
   ((and ollama-buddy--current-system-prompt
         ollama-buddy--current-system-prompt-title)
    (let* ((source-indicator (cond
                              ((string= ollama-buddy--current-system-prompt-source "user") "U:")
                              (t "")))
           (title ollama-buddy--current-system-prompt-title))
      (format "[%s%s]" source-indicator title)))
   
   (ollama-buddy--current-system-prompt
    ;; Fallback for prompts without titles
    (let ((auto-title (ollama-buddy--extract-title-from-content 
                       ollama-buddy--current-system-prompt)))
      (ollama-buddy--update-system-prompt-display-info ollama-buddy--current-system-prompt)
      (format "[%s]" auto-title)))
   
   (t "")))

(defun ollama-buddy--set-system-prompt-with-metadata (content title source)
  "Set system prompt CONTENT with TITLE and SOURCE metadata."
  (setq ollama-buddy--current-system-prompt content)
  (ollama-buddy--register-system-prompt content title source)
  (ollama-buddy--update-status "System prompt set"))

(defun ollama-buddy--effective-system-prompt ()
  "Return the combined tone, global, additional and session prompts.
The tone modifier from `ollama-buddy-tone-alist' is prepended when
non-empty.  When `ollama-buddy-global-system-prompt-enabled' is
non-nil and `ollama-buddy-global-system-prompt' is non-empty, it
follows the tone.  Entries from `ollama-buddy-system-prompt-additions'
come next, and the session-specific
`ollama-buddy--current-system-prompt' comes last.  Parts are
separated by two newlines when combined."
  (let* ((tone-text (or (cdr (assoc ollama-buddy--current-tone
                                    ollama-buddy-tone-alist))
                        ""))
         (tone (and (not (string-empty-p tone-text)) tone-text))
         (global (and ollama-buddy-global-system-prompt-enabled
                      (stringp ollama-buddy-global-system-prompt)
                      (not (string-empty-p ollama-buddy-global-system-prompt))
                      ollama-buddy-global-system-prompt))
         (additions
          (delq nil
                (mapcar (lambda (entry)
                          (let ((text (if (functionp entry)
                                          (condition-case nil
                                              (funcall entry)
                                            (error nil))
                                        entry)))
                            (and (stringp text)
                                 (not (string-empty-p text))
                                 text)))
                        ollama-buddy-system-prompt-additions)))
         (session (and ollama-buddy--current-system-prompt
                       (not (string-empty-p ollama-buddy--current-system-prompt))
                       ollama-buddy--current-system-prompt))
         (parts (delq nil (list tone global
                                (and additions (mapconcat #'identity additions "\n\n"))
                                session))))
    (when parts
      (mapconcat #'identity parts "\n\n"))))

(defun ollama-buddy-toggle-global-system-prompt ()
  "Toggle the global system prompt on or off."
  (interactive)
  (setq ollama-buddy-global-system-prompt-enabled
        (not ollama-buddy-global-system-prompt-enabled))
  (ollama-buddy--update-status
   (if ollama-buddy-global-system-prompt-enabled "Global System Prompt enabled" "Global System Prompt disabled"))
  (message "Global system prompt %s"
           (if ollama-buddy-global-system-prompt-enabled "enabled" "disabled")))

(defun ollama-buddy-set-tone ()
  "Select a response tone from `ollama-buddy-tone-alist'."
  (interactive)
  (let ((tone (completing-read "Tone: " (mapcar #'car ollama-buddy-tone-alist) nil t)))
    (setq ollama-buddy--current-tone tone)
    (ollama-buddy--update-status (format "Tone: %s" tone))
    (ollama-buddy-update-mode-line)
    (message "Tone set to %s" tone)))

(defun ollama-buddy-show-system-prompt-info ()
  "Show detailed information about the current system prompt."
  (interactive)
  (if ollama-buddy--current-system-prompt
      (let* ((metadata (ollama-buddy--get-system-prompt-metadata 
                        ollama-buddy--current-system-prompt))
             (title (plist-get metadata :title))
             (source (plist-get metadata :source))
             (timestamp (plist-get metadata :timestamp))
             (buf (get-buffer-create "*System Prompt Info*")))
        
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (org-mode)
            (setq-local org-hide-emphasis-markers t)
            (setq-local org-hide-leading-stars t)
            
            (insert "#+TITLE: System Prompt Information\n\n")
            (insert (format "* Title: %s\n\n" (or title "Untitled")))
            (insert (format "* Source: %s\n\n" (or source "Unknown")))
            (when timestamp
              (insert (format "* Set at: %s\n\n" 
                              (format-time-string "%Y-%m-%d %H:%M:%S" timestamp))))
            (when ollama-buddy--response-format
              (insert "* Response Format:\n\n")
              (insert "#+begin_src json\n")
              (insert (if (stringp ollama-buddy--response-format)
                          ollama-buddy--response-format
                        (let ((json-encoding-pretty-print t))
                          (json-encode ollama-buddy--response-format))))
              (insert "\n#+end_src\n\n"))
            (insert "* Content:\n\n")
            (insert "#+begin_example\n")
            (insert ollama-buddy--current-system-prompt)
            (insert "\n#+end_example\n")
            
            (view-mode 1)
            (goto-char (point-min))))
        
        (display-buffer buf))
    (message "No system prompt is currently set")))

(defun ollama-buddy--extract-context-length-from-model-info (model-info)
  "Extract context length from MODEL-INFO returned by /api/show.
MODEL-INFO is the parsed JSON response containing model metadata.
The context length is stored in keys like `llama.context_length' or
`qwen3.context_length' depending on the model architecture."
  (when model-info
    (let ((context-length nil))
      ;; model_info contains architecture-specific keys like llama.context_length
      (dolist (key (mapcar #'car model-info))
        (when (and (not context-length)
                   (symbolp key)
                   (string-match-p "\\.context_length$" (symbol-name key)))
          (setq context-length (alist-get key model-info))))
      context-length)))

(defun ollama-buddy--fetch-model-context-size-sync (model)
  "Synchronously fetch context size for MODEL from Ollama API.
Returns the context size or nil if the API call fails.
As a side effect, caches all capabilities (thinking, tools, vision) in
`ollama-buddy--models-metadata-cache' from the /api/show capabilities array."
  (condition-case err
      (let* ((real-model (ollama-buddy--get-real-model-name model))
             (endpoint "/api/show")
             (payload (json-encode `((model . ,real-model))))
             (response (ollama-buddy--make-request endpoint "POST" payload)))
        (when response
          ;; Cache all capabilities from Ollama's capabilities array
          (let ((capabilities (append (alist-get 'capabilities response) nil)))
            (when capabilities
              (let ((cached-meta (or (gethash model ollama-buddy--models-metadata-cache) '())))
                (unless (alist-get 'capabilities-fetched cached-meta)
                  (push '(capabilities-fetched . t) cached-meta)
                  (when (member "thinking" capabilities)
                    (push '(thinking . t) cached-meta))
                  (when (member "tools" capabilities)
                    (push '(tools . t) cached-meta))
                  (when (member "vision" capabilities)
                    (push '(vision . t) cached-meta))
                  (puthash model cached-meta
                           ollama-buddy--models-metadata-cache)))))
          ;; Return context size
          (let ((model-info (alist-get 'model_info response)))
            (ollama-buddy--extract-context-length-from-model-info model-info))))
    (error
     (message "Warning: Failed to fetch model info for %s: %s"
              model (error-message-string err))
     nil)))

(defun ollama-buddy--fetch-model-context-size-async (model callback)
  "Asynchronously fetch context size for MODEL from Ollama API.
Calls CALLBACK with no arguments when complete (or on error).
Caches context size and capabilities as a side effect, just like
the synchronous variant."
  (let* ((real-model (ollama-buddy--get-real-model-name model))
         (payload (json-encode `((model . ,real-model)))))
    (condition-case nil
        (ollama-buddy--make-request-async-backend
         "/api/show" "POST" payload
         (lambda (_status response)
           (when response
             ;; Cache capabilities
             (let ((capabilities (append (alist-get 'capabilities response) nil)))
               (when capabilities
                 (let ((cached-meta (or (gethash model ollama-buddy--models-metadata-cache) '())))
                   (unless (alist-get 'capabilities-fetched cached-meta)
                     (push '(capabilities-fetched . t) cached-meta)
                     (when (member "thinking" capabilities)
                       (push '(thinking . t) cached-meta))
                     (when (member "tools" capabilities)
                       (push '(tools . t) cached-meta))
                     (when (member "vision" capabilities)
                       (push '(vision . t) cached-meta))
                     (puthash model cached-meta
                              ollama-buddy--models-metadata-cache)))))
             ;; Cache context size
             (let* ((model-info (alist-get 'model_info response))
                    (ctx-size (ollama-buddy--extract-context-length-from-model-info model-info)))
               (when ctx-size
                 (puthash model ctx-size ollama-buddy--model-context-sizes)
                 (puthash model 'api ollama-buddy--model-context-sources))))
           (funcall callback)))
      (error (funcall callback)))))

(defun ollama-buddy--get-fallback-context-size (model)
  "Get fallback context size for MODEL from static mappings.
Returns the size from `ollama-buddy-fallback-context-sizes' or 4096 as default."
  (if (null model)
      4096
    (let ((fallback-size nil))
      ;; First try exact match
      (setq fallback-size (cdr (assoc model ollama-buddy-fallback-context-sizes)))
      ;; Then try substring matches
      (unless fallback-size
        (dolist (entry ollama-buddy-fallback-context-sizes)
          (when (and (not fallback-size)
                     (string-match-p (car entry) model))
            (setq fallback-size (cdr entry)))))
      ;; Cloud/internet models have large context windows - use 128K as default.
      ;; Local models fall back to the conservative 4096.
      (or fallback-size
          (if (ollama-buddy--internet-model-p model) 131072 4096)))))

(defun ollama-buddy--get-model-context-size (model)
  "Get the context window size for MODEL.
Checks cache first, then static fallback mappings.
The cache is populated asynchronously by
`ollama-buddy--fetch-model-context-size-async' when a model is
selected; this function never blocks on network I/O.
Source is recorded in `ollama-buddy--model-context-sources'."
  (let* (;; Get base context size from cache or fallback (never blocks)
         (base-size
          (or
           ;; Check if we have it cached (from async fetch or manual set)
           (gethash model ollama-buddy--model-context-sizes)

           ;; Fall back to static mappings
           (let ((fallback-size (ollama-buddy--get-fallback-context-size model)))
             ;; Cache the fallback size and record source
             (puthash model fallback-size ollama-buddy--model-context-sizes)
             (puthash model 'fallback ollama-buddy--model-context-sources)
             fallback-size)))
         
         ;; Check if num_ctx parameter is set and modified
         (num-ctx (when (memq 'num_ctx ollama-buddy-params-modified)
                    (alist-get 'num_ctx ollama-buddy-params-active))))
    
    ;; Return the effective context size (base-size limited by num_ctx if set)
    (if (and num-ctx (numberp num-ctx) (> num-ctx 0))
        (min base-size num-ctx)
      base-size)))

(defun ollama-buddy-set-model-context-size (model size)
  "Manually set the context size for MODEL to SIZE."
  (interactive
   (let* ((models (ollama-buddy--get-models))
          (model (completing-read "Model: " models nil t))
          (size (read-number "Context size: "
                             (or (gethash model ollama-buddy--model-context-sizes)
                                 4096))))
     (list model size)))
  
  (puthash model size ollama-buddy--model-context-sizes)
  (puthash model 'manual ollama-buddy--model-context-sources)
  (message "Context size for %s set to %d" model size))

(defun ollama-buddy--get-model-context-source (model)
  "Get the source of the context size for MODEL.
Returns `api' if retrieved from Ollama API, `fallback' if from static mappings,
`manual' if set manually, or nil if not yet determined."
  (gethash model ollama-buddy--model-context-sources))

(defun ollama-buddy--estimate-token-count (text)
  "Estimate the number of tokens in TEXT.
This is a rough approximation based on word count."
  ;; Basic estimation: ~1.3 tokens per word for English
  (round (* 1.3 (length (split-string text)))))

(defun ollama-buddy-register-model-handler (prefix handler-function)
  "Register HANDLER-FUNCTION for models with PREFIX.
The handler function should accept the same arguments as `ollama-buddy--send`."
  (puthash prefix handler-function ollama-buddy--model-handlers))

(defvar ollama-buddy-remote--tool-continuation-p nil
  "Non-nil when the current remote request is a tool-calling continuation.
Set by the dispatch handler so remote provider send functions can
skip adding a new user message and use history only.")

(defun ollama-buddy--dispatch-to-handler (orig-fun prompt &optional specified-model tool-continuation-p)
  "Dispatch to appropriate handler based on model prefix.
ORIG-FUN is the original function being advised.
PROMPT, SPECIFIED-MODEL and TOOL-CONTINUATION-P are passed through."
  (let* ((model (or specified-model
                    (ollama-buddy--default-or-first-model)))
         (handler nil))
    ;; Find a matching handler based on model prefix
    (when model
      (maphash (lambda (prefix func)
                 (when (and (not handler)
                            (string-prefix-p prefix model))
                   (setq handler func)))
               ollama-buddy--model-handlers))
    ;; Call the handler or original function
    (if handler
        (let ((ollama-buddy-remote--tool-continuation-p tool-continuation-p))
          (funcall handler prompt model))
      (funcall orig-fun prompt specified-model tool-continuation-p))))

;; Apply the advice to ollama-buddy--send (idempotent - safe to reload)
(unless (advice-member-p #'ollama-buddy--dispatch-to-handler 'ollama-buddy--send)
  (advice-add 'ollama-buddy--send :around #'ollama-buddy--dispatch-to-handler))

(defun ollama-buddy-core-unload-function ()
  "Remove advice when `ollama-buddy-core' is unloaded."
  (advice-remove 'ollama-buddy--send #'ollama-buddy--dispatch-to-handler)
  nil)


(defun ollama-buddy--count-models-with-prefix (prefix)
  "Count the number of models in `ollama-buddy-remote-models' with PREFIX."
  (if (and (boundp 'ollama-buddy-remote-models) ollama-buddy-remote-models)
      (length (seq-filter (lambda (m) (string-prefix-p prefix m))
                          ollama-buddy-remote-models))
    0))

(defun ollama-buddy--get-enabled-external-providers ()
  "Return a list of enabled external LLM provider names with info."
  (let (providers seen-prefixes)
    (when (featurep 'ollama-buddy-openai)
      (push "a:" seen-prefixes)
      (push (format "a: OpenAI (%d)" (ollama-buddy--count-models-with-prefix "a:")) providers))
    (when (featurep 'ollama-buddy-claude)
      (push "c:" seen-prefixes)
      (push (format "c: Claude (%d)" (ollama-buddy--count-models-with-prefix "c:")) providers))
    (when (featurep 'ollama-buddy-gemini)
      (push "g:" seen-prefixes)
      (push (format "g: Gemini (%d)" (ollama-buddy--count-models-with-prefix "g:")) providers))
    (when (featurep 'ollama-buddy-grok)
      (push "k:" seen-prefixes)
      (push (format "k: Grok (%d)" (ollama-buddy--count-models-with-prefix "k:")) providers))
    (when (featurep 'ollama-buddy-copilot)
      (push "p:" seen-prefixes)
      (push (format "p: Copilot (%d)" (ollama-buddy--count-models-with-prefix "p:")) providers))
    (when (featurep 'ollama-buddy-codestral)
      (push "s:" seen-prefixes)
      (push (format "s: Codestral (%d)" (ollama-buddy--count-models-with-prefix "s:")) providers))
    (when (featurep 'ollama-buddy-deepseek)
      (push "d:" seen-prefixes)
      (push (format "d: DeepSeek (%d)" (ollama-buddy--count-models-with-prefix "d:")) providers))
    (when (featurep 'ollama-buddy-openrouter)
      (push "r:" seen-prefixes)
      (push (format "r: OpenRouter (%d)" (ollama-buddy--count-models-with-prefix "r:")) providers))
    (when (featurep 'ollama-buddy-opencode)
      (let ((prefix (if (boundp 'ollama-buddy-opencode-marker-prefix)
                        ollama-buddy-opencode-marker-prefix
                      "n:")))
        (push prefix seen-prefixes)
        (push (format "%s OpenCode Go (%d)"
                      prefix
                      (ollama-buddy--count-models-with-prefix prefix))
              providers)))
    (when (featurep 'ollama-buddy-openai-compat)
      (let ((prefix (if (boundp 'ollama-buddy-openai-compat-marker-prefix)
                        ollama-buddy-openai-compat-marker-prefix
                      "l:")))
        (push prefix seen-prefixes)
        (push (format "%s %s (%d)"
                      prefix
                      (if (boundp 'ollama-buddy-openai-compat-provider-name)
                          ollama-buddy-openai-compat-provider-name
                        "LocalAI")
                      (ollama-buddy--count-models-with-prefix prefix))
              providers)))
    ;; Include providers registered via the generic provider system
    (when (and (featurep 'ollama-buddy-provider)
               (boundp 'ollama-buddy-provider--registry))
      (maphash
       (lambda (prefix provider)
         (unless (member prefix seen-prefixes)
           (push (format "%s %s (%d)"
                         prefix
                         (ollama-buddy-provider-name provider)
                         (ollama-buddy--count-models-with-prefix prefix))
                 providers)))
       ollama-buddy-provider--registry))
    (nreverse providers)))

(defvar ollama-buddy--cloud-auth-status 'unknown
  "Cached Ollama cloud authentication status.
Can be `unknown', `authenticated', or `not-authenticated'.
Updated when signin/signout is called, auth errors are detected,
or a successful cloud model response is received.")

(defun ollama-buddy--cloud-auth-status-p ()
  "Check if Ollama cloud is authenticated. Returns t if signed in, nil otherwise."
  (eq ollama-buddy--cloud-auth-status 'authenticated))

(defun ollama-buddy--set-cloud-auth-status (authenticated)
  "Set the cloud authentication status cache.
AUTHENTICATED should be t for authenticated, nil for not authenticated."
  (setq ollama-buddy--cloud-auth-status (if authenticated 'authenticated 'not-authenticated)))

(defun ollama-buddy--copilot-auth-status-p ()
  "Check if GitHub Copilot is authenticated. Returns t if logged in, nil otherwise."
  (when (featurep 'ollama-buddy-copilot)
    (and (boundp 'ollama-buddy-copilot--oauth-token)
         (or ollama-buddy-copilot--oauth-token
             (when (fboundp 'ollama-buddy-copilot--load-oauth-token)
               (ollama-buddy-copilot--load-oauth-token))))))

(defun ollama-buddy--get-browser-auth-status ()
  "Return a list of browser-auth providers with their status.
Each element is a plist with :name, :authenticated, and :enabled."
  (let (providers)
    ;; Ollama Cloud - always available if ollama is running
    (push (list :name "Ollama Cloud"
                :enabled t
                :authenticated (ollama-buddy--cloud-auth-status-p))
          providers)
    ;; GitHub Copilot - only if feature is loaded
    (when (featurep 'ollama-buddy-copilot)
      (push (list :name "GitHub Copilot"
                  :enabled t
                  :authenticated (ollama-buddy--copilot-auth-status-p))
            providers))
    (nreverse providers)))

(defun ollama-buddy--cloud-auth-status-indicator ()
  "Return the indicator for Ollama cloud auth status."
  (pcase ollama-buddy--cloud-auth-status
    ('authenticated "[✓]")
    ('not-authenticated "[✗]")
    ('unknown "[?]")))

(defun ollama-buddy--format-auth-status ()
  "Format browser-auth provider status for display."
  (let ((providers (ollama-buddy--get-browser-auth-status)))
    (when providers
      (mapconcat
       (lambda (p)
         (let ((name (plist-get p :name)))
           (format "%s %s"
                   name
                   (if (string= name "Ollama Cloud")
                       (ollama-buddy--cloud-auth-status-indicator)
                     (if (plist-get p :authenticated) "[✓]" "[✗]")))))
       providers
       " | "))))

;;; Welcome screen

(defconst ollama-buddy--welcome-help-keys
  (concat
   "| Key               | Action             |\n"
   "|-------------------+--------------------|\n"
   "| C-c C-c / C-c RET | Send prompt        |\n"
   "| C-c C-k           | Cancel request     |\n"
   "| C-c m / C-c M     | Model menu         |\n"
   "| C-c P             | Prompts menu       |\n"
   "| C-c C             | Context menu       |\n"
   "| C-c H             | History menu       |\n"
   "| C-c S             | Sessions menu      |\n"
   "| C-c N             | New session        |\n"
   "| C-c T             | Tools menu         |\n"
   "| C-c G             | Parameters menu    |\n"
   "| C-c +             | Settings menu      |\n"
   "| C-c A             | Authentication     |\n"
   "| ? O               | Roles menu         |\n"
   "| M-p / M-n         | Prompt history     |\n"
   "| M-r               | Search prompts     |\n"
   "| @ OR /            | Inline completion  |")
  "Quick chat keybindings shown in the welcome screen Help section.")

(defconst ollama-buddy--welcome-menu-hint
  "Press *?* for the transient"
  "Hint pointing users at the transient menu on the welcome screen.")

(defun ollama-buddy--provider-summary-entry (entry)
  "Parse provider summary ENTRY into (PREFIX NAME COUNT).
ENTRY has the form \"a: OpenAI (9)\"."
  (when (string-match "\\`\\([^ ]+\\) \\(.+\\) (\\([0-9]+\\))\\'" entry)
    (list (match-string 1 entry)
          (match-string 2 entry)
          (string-to-number (match-string 3 entry)))))

(defun ollama-buddy--format-provider-summary ()
  "Build provider entries for the intro screen.
Ollama Local and Ollama Cloud are grouped under an Ollama parent heading,
followed by each external provider.  Returns nil when no providers are
available.  External providers are shown even while their model
count is still zero during discovery."
  (ollama-buddy--ensure-cloud-models)
  (let ((external-providers (ollama-buddy--get-enabled-external-providers))
        (ollama-count (length (or ollama-buddy--models-cache
                                  (ollama-buddy--get-models))))
        (cloud-count (length ollama-buddy-cloud-models))
        (ollama-entries nil)
        (parts nil))
    (when (> ollama-count 0)
      (push (format "*** %s Local [%d]"
                    ollama-buddy-marker-prefix ollama-count)
            ollama-entries))
    (when (> cloud-count 0)
      (push (format "*** %s Cloud [%d]"
                    ollama-buddy-cloud-marker-prefix cloud-count)
            ollama-entries))
    (when ollama-entries
      (push (concat "** Ollama\n"
                    (mapconcat #'identity (nreverse ollama-entries) "\n"))
            parts))
    (dolist (entry external-providers)
      (let ((parsed (ollama-buddy--provider-summary-entry entry)))
        (when parsed
          (push (format "** %s %s [%d]"
                        (nth 0 parsed) (nth 1 parsed) (nth 2 parsed))
                parts))))
    (when parts
      (mapconcat #'identity (nreverse parts) "\n"))))

(defun ollama-buddy--refresh-intro-provider-summary ()
  "Rebuild the body of the Providers section in the chat buffer intro.
Called after async model fetches complete so counts are accurate.
Only the section body is replaced, leaving the heading and the
following intro sections untouched."
  (when-let* ((buf (get-buffer ollama-buddy--chat-buffer)))
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-min))
        (when (re-search-forward "^\\* Providers\\s-*$" nil t)
          (let* ((inhibit-read-only t)
                 (body-start (line-beginning-position 2))
                 (body-end (save-excursion
                             (goto-char body-start)
                             (if (re-search-forward "^\\* " nil t)
                                 (line-beginning-position)
                               (point-max)))))
            (delete-region body-start body-end)
            (goto-char body-start)
            (insert (or (ollama-buddy--format-provider-summary)
                        "No providers available")
                    "\n\n")))))))

(defun ollama-buddy--version-summary ()
  "Return a one-line software version summary for the transient header."
  (let ((ollama-version (ollama-buddy--get-version)))
    (concat (format "Ollama Buddy v%s" (ollama-buddy--package-version))
            (when ollama-version
              (format "  ·  Ollama v%s" ollama-version)))))

(defun ollama-buddy--package-version ()
  "Return the ollama-buddy version string, or \"dev\" if unknown."
  (or (let* ((lib (locate-library "ollama-buddy"))
             (source (cond
                      ((null lib) nil)
                      ((string-match-p "\\.elc\\'" lib)
                       (concat (file-name-sans-extension lib) ".el"))
                      (t lib))))
        (when (and source (file-readable-p source))
          (with-temp-buffer
            (insert-file-contents source)
            (goto-char (point-min))
            (when (re-search-forward "^;; Version: \\([^ \t\n]+\\)" nil t)
              (match-string 1)))))
      (and (fboundp 'package-get-version)
           (ignore-errors (package-get-version)))
      "dev"))

(defun ollama-buddy--create-intro-message ()
  "Create a compact welcome message with essential commands in Org format."
  (setq-local org-hide-emphasis-markers t)
  (setq-local org-hide-leading-stars t)
  (let* ((server-running (ollama-buddy--check-status))
         (provider-summary (ollama-buddy--format-provider-summary))
         (project-root (when (and (featurep 'ollama-buddy-project)
                                  (fboundp 'ollama-buddy-project-current-root))
                         (ollama-buddy-project-current-root)))
         (project-info (when project-root
                         (ollama-buddy-project-get-status-string)))
         (init-hint (when (and project-root
                               (not (file-exists-p
                                     (expand-file-name
                                      ollama-buddy-project-summary-file
                                      project-root))))
                      "Type =/init= to generate a project summary"))
         (context-line (mapconcat #'identity
                                  (delq nil (list project-info init-hint))
                                  " · "))
         (info-lines
          (concat
           (when (not server-running)
             "⚠ Ollama is not running - start it with =ollama serve=\n")
           (when (not (string-empty-p context-line))
             (concat context-line "\n"))
           (when (or (not (file-directory-p ollama-buddy-roles-directory))
                     (and (boundp 'ollama-buddy-user-prompts-directory)
                          (not (file-directory-p
                                (symbol-value 'ollama-buddy-user-prompts-directory)))))
             "Presets/prompts not installed. Use *?* → *I* to install extras for the full experience.\n")))
         (message-text
          (concat
           (when (= (buffer-size) 0)
             (concat (format "#+TITLE: %s\n" (ollama-buddy--version-summary))
                     "#+OPTIONS: toc:nil author:t title:t\n"
                     "#+STARTUP: content\n\n"))
           info-lines
           (when (not (string-empty-p info-lines)) "\n")
           "* Providers\n"
           (or provider-summary "No providers available")
           "\n\n* "
           ollama-buddy--welcome-menu-hint
           "\n** bindings\n"
           ":PROPERTIES:\n"
           ":VISIBILITY: folded\n"
           ":END:\n\n"
           ollama-buddy--welcome-help-keys)))
    (add-face-text-property 0 (length message-text) '(:inherit bold) nil message-text)
    message-text))

(defun ollama-buddy--apply-intro-visibility ()
  "Apply Org startup visibility to the welcome screen.
This honours `#+STARTUP' and the `:VISIBILITY:' properties in the intro."
  (org-set-regexps-and-options)
  (org-cycle-set-startup-visibility))

(defun ollama-buddy-open-info ()
  "Open the Info manual for the ollama-buddy package."
  (interactive)
  (info "(ollama-buddy)"))

(defun ollama-buddy-escape-unicode (string)
  "Efficiently convert non-ASCII characters to Unicode escape sequences."
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (while (re-search-forward "[^\x00-\x7F]" nil t)
      (let* ((char (char-before))
             (unicode-escape (format "\\u%04X" char)))
        (delete-char -1)
        (insert unicode-escape)))
    (buffer-string)))

(defun ollama-buddy--register-background-operation (operation-id description)
  "Register a new background OPERATION-ID with DESCRIPTION."
  ;; Start the timer if it's not already running
  (unless ollama-buddy--status-update-timer
    (setq ollama-buddy--status-update-timer
          (run-with-timer 0 ollama-buddy-status-update-interval
                          #'ollama-buddy--update-status-with-operations)))
  
  ;; Add the operation to the list
  (push (cons operation-id description) ollama-buddy--background-operations)
  
  ;; Immediately update the status
  (ollama-buddy--update-status-with-operations))

(defun ollama-buddy--update-background-operation (operation-id new-description)
  "Update OPERATION-ID with NEW-DESCRIPTION."
  (let ((entry (assq operation-id ollama-buddy--background-operations)))
    (when entry
      (setcdr entry new-description)
      (ollama-buddy--update-status-with-operations))))

(defun ollama-buddy--complete-background-operation (operation-id &optional completion-status)
  "Mark OPERATION-ID as completed with optional COMPLETION-STATUS."
  ;; Remove the operation from the list
  (setq ollama-buddy--background-operations
        (assq-delete-all operation-id ollama-buddy--background-operations))
  
  ;; Update status with completion message if provided
  (when completion-status
    (ollama-buddy--update-status completion-status))
  
  ;; Cancel the timer if no more operations
  (when (and (null ollama-buddy--background-operations)
             ollama-buddy--status-update-timer)
    (cancel-timer ollama-buddy--status-update-timer)
    (setq ollama-buddy--status-update-timer nil))
  
  ;; Update the status display
  (ollama-buddy--update-status-with-operations))

(defun ollama-buddy--update-status-with-operations ()
  "Update status line to show background operations."
  (with-current-buffer (get-buffer-create ollama-buddy--chat-buffer)
    (let* ((regular-status ollama-buddy--status)
           (operations-text
            (when ollama-buddy--background-operations
              (mapconcat #'cdr ollama-buddy--background-operations " | ")))
           (combined-status
            (if operations-text
                (format "%s [%s...]" regular-status operations-text)
              regular-status)))
      
      ;; Call the original update status function with our combined status
      (let ((ollama-buddy--status combined-status))
        (ollama-buddy--update-status combined-status)))))

(defun ollama-buddy--thinking-values-for-model (model)
  "Return the named thinking levels advertised for MODEL by `/api/show'.
The result is a list of strings, or nil when no metadata has been
fetched.  Boolean on/off values are omitted."
  (when model
    (let* ((real-model (ollama-buddy--get-real-model-name model))
           (meta (or (gethash model ollama-buddy--models-metadata-cache)
                     (gethash real-model ollama-buddy--models-metadata-cache)))
           (values (and meta (alist-get 'thinking-values meta))))
      (delq nil (mapcar (lambda (value)
                          (when (stringp value) value))
                        (append values nil))))))

(defun ollama-buddy--thinking-level-for-model (model)
  "Return the effective named thinking level for MODEL, or nil.
`ollama-buddy-thinking-level' is used when it is supported by the
model.  If the model advertises levels and the configured level is not
one of them, nil is returned so the model default is used."
  (when model
    (let ((level (and (stringp ollama-buddy-thinking-level)
                      (not (string-empty-p ollama-buddy-thinking-level))
                      ollama-buddy-thinking-level))
          (values (ollama-buddy--thinking-values-for-model model)))
      (when (and level
                 (or (null values)
                     (member level values)))
        level))))

(defun ollama-buddy--thinking-request-value (model)
  "Return the value to send in the `think' field for MODEL.
When thinking is disabled, return `:json-false' so Ollama actually
disables it instead of falling back to the model default.  Otherwise
return the configured named level, or t for the model default."
  (if (not ollama-buddy-thinking-enabled)
      :json-false
    (or (ollama-buddy--thinking-level-for-model model) t)))

(defun ollama-buddy--thinking-indicator (model)
  "Return a header-line thinking indicator for MODEL."
  (when (ollama-buddy--model-supports-thinking model)
    (if (not ollama-buddy-thinking-enabled)
        "✧"
      (let ((level (ollama-buddy--thinking-level-for-model model)))
        (if level
            (format "✦%s" (substring level 0 (min 4 (length level))))
          "✦")))))

(defun ollama-buddy--refresh-thinking-ui ()
  "Refresh mode line and chat prompt indicators after a thinking change."
  (ollama-buddy-update-mode-line)
  (when (and (boundp 'ollama-buddy--chat-buffer)
             (get-buffer ollama-buddy--chat-buffer)
             (fboundp 'ollama-buddy--prepare-prompt-area))
    (with-current-buffer (get-buffer ollama-buddy--chat-buffer)
      (ollama-buddy--prepare-prompt-area t t))))

(defun ollama-buddy-toggle-thinking ()
  "Toggle thinking/reasoning output for models that support it.
When enabled, thinking-capable models emit a reasoning block before
responding.  When disabled, `think: false' is sent so models that
default to thinking are actually switched off."
  (interactive)
  (setq ollama-buddy-thinking-enabled (not ollama-buddy-thinking-enabled))
  (ollama-buddy--refresh-thinking-ui)
  (let* ((model (or (bound-and-true-p ollama-buddy--current-model)
                    ollama-buddy-default-model))
         (level (and ollama-buddy-thinking-enabled
                     (ollama-buddy--thinking-level-for-model model))))
    (ollama-buddy--update-status
     (if ollama-buddy-thinking-enabled "Thinking enabled" "Thinking disabled"))
    (message "Ollama Buddy thinking mode: %s"
             (if ollama-buddy-thinking-enabled
                 (if level (format "enabled (%s)" level) "enabled")
               "disabled"))))

(defun ollama-buddy-set-thinking-level ()
  "Choose the thinking level for the current model.
The available named levels come from `/api/show' when the model
advertises them.  Choose \"model default\" to send boolean true, or
\"off\" to disable thinking entirely."
  (interactive)
  (let* ((model (or (bound-and-true-p ollama-buddy--current-model)
                    ollama-buddy-default-model))
         (values (ollama-buddy--thinking-values-for-model model))
         (choices (delete-dups (append '("model default" "off") values)))
         (choice (completing-read
                  (format "Thinking level for %s: " (or model "current model"))
                  choices nil (and values t))))
    (cond
     ((string= choice "off")
      (setq ollama-buddy-thinking-enabled nil)
      (message "Thinking disabled"))
     ((string= choice "model default")
      (setq ollama-buddy-thinking-enabled t
            ollama-buddy-thinking-level nil)
      (message "Thinking enabled (model default)"))
     (t
      (setq ollama-buddy-thinking-enabled t
            ollama-buddy-thinking-level choice)
      (message "Thinking level set to %s" choice)))
    (ollama-buddy--refresh-thinking-ui)
    (ollama-buddy--update-status
     (if ollama-buddy-thinking-enabled
         (format "Thinking: %s" (or (ollama-buddy--thinking-level-for-model model)
                                    "default"))
       "Thinking disabled"))))

(defun ollama-buddy-toggle-streaming ()
  "Toggle streaming mode for Ollama responses.
When streaming is enabled, responses appear token by token in real time.
When disabled, responses only appear after completion."
  (interactive)
  (setq ollama-buddy-streaming-enabled (not ollama-buddy-streaming-enabled))
  (ollama-buddy--update-status
   (if ollama-buddy-streaming-enabled "Streaming enabled" "Streaming disabled"))
  (message "Ollama Buddy streaming mode: %s"
           (if ollama-buddy-streaming-enabled "enabled" "disabled")))

(defun ollama-buddy-toggle-auto-scroll ()
  "Toggle auto-scrolling of the chat buffer during streaming.
When enabled, the buffer follows new output.  Also jumps to the
end of the buffer so you immediately see the latest tokens."
  (interactive)
  (setq ollama-buddy-auto-scroll (not ollama-buddy-auto-scroll))
  (when ollama-buddy-auto-scroll
    (with-current-buffer (get-buffer-create ollama-buddy--chat-buffer)
      (goto-char (point-max))
      (let ((window (get-buffer-window (current-buffer) t)))
        (when window
          (set-window-point window (point-max))))))
  (ollama-buddy--update-status
   (if ollama-buddy-auto-scroll "Auto-scroll enabled" "Auto-scroll disabled"))
  (message "Ollama Buddy auto-scroll: %s"
           (if ollama-buddy-auto-scroll "enabled" "disabled")))

(defun ollama-buddy-set-keepalive ()
  "Set how long Ollama keeps the model loaded after a request.
Choose a preset or enter a custom duration string accepted by Ollama:
  \"5m\"  – five minutes (Ollama default)
  \"0\"   – unload immediately after each response
  \"-1\"  – keep loaded indefinitely
  \"default\" – omit the parameter (revert to Ollama default)"
  (interactive)
  (let* ((presets '("default" "0" "5m" "10m" "30m" "1h" "-1"))
         (choice (completing-read
                  (format "Keep-alive [current: %s]: "
                          (or ollama-buddy-keepalive "default"))
                  presets nil nil nil nil
                  (or ollama-buddy-keepalive "default")))
         (value (if (string= choice "default") nil choice)))
    (setq ollama-buddy-keepalive value)
    (ollama-buddy--update-status
     (format "Keep-alive: %s" (or value "default")))
    (message "Ollama keep-alive set to: %s"
             (or value "default (5m)"))))

(defun ollama-buddy-set-response-format ()
  "Set the response format for subsequent API requests.
Choose \"json\" for free-form JSON output, \"schema\" to enter a JSON
schema for structured output, or \"off\" to clear the format constraint."
  (interactive)
  (let ((choice (completing-read
                 (format "Response format [current: %s]: "
                         (cond ((null ollama-buddy--response-format) "off")
                               ((stringp ollama-buddy--response-format)
                                ollama-buddy--response-format)
                               (t "schema")))
                 '("json" "schema" "off") nil t)))
    (pcase choice
      ("json"
       (setq ollama-buddy--response-format "json")
       (ollama-buddy--update-status "Format: json")
       (message "Response format set to JSON"))
      ("schema"
       (let* ((input (read-string "JSON schema: "))
              (schema (condition-case err
                          (json-read-from-string input)
                        (error
                         (user-error "Invalid JSON schema: %s"
                                     (error-message-string err))))))
         (setq ollama-buddy--response-format schema)
         (ollama-buddy--update-status "Format: schema")
         (message "Response format set to JSON schema")))
      ("off"
       (setq ollama-buddy--response-format nil)
       (ollama-buddy--update-status "Format: off")
       (message "Response format cleared")))))

(defun ollama-buddy-clear-response-format ()
  "Clear any response format constraint."
  (interactive)
  (setq ollama-buddy--response-format nil)
  (ollama-buddy--update-status "Format: off")
  (message "Response format cleared"))

(defun ollama-buddy--md-to-org-convert-region (start end &optional heading-offset)
  "Convert the region from START to END from Markdown to Org-mode format.
HEADING-OFFSET controls how many extra `*' are added to markdown
headings (default 2, so MD H1 becomes org level 3 under the
** [MODEL: RESPONSE] heading).  Use 3 when converting content that
will sit under a *** Response sub-heading."
  (save-excursion
    (save-restriction
      (narrow-to-region start end)

      (goto-char (point-min))
      (while (re-search-forward "\n\n\n+" nil t)
        ;; Don't collapse blank lines adjacent to *** ✦ headings (Think/Response)
        (unless (or (looking-at "\\*\\*\\* ✦")
                    (save-excursion
                      (goto-char (match-beginning 0))
                      (forward-line 0)
                      (looking-at "\\*\\*\\* ✦")))
          (replace-match "\n\n")))

      ;; Protect code blocks with placeholders
      (goto-char (point-min))
      (let ((code-blocks '())
            (counter 0))
        (while (re-search-forward "^\\([ \t]*\\)```\\([^\n]*\\)\n\\(\\(?:.*\n\\)*?\\)\\1```" nil t)
          (let ((indent (match-string 1))
                (lang (match-string 2))
                (code (match-string 3)))
            (push (list counter indent lang code) code-blocks)
            (replace-match (format "<<<CODE-BLOCK-%d>>>" counter))
            (setq counter (1+ counter))))

        ;; Protect inline code with placeholders
        (let ((inline-codes '())
              (inline-counter 0))
          (goto-char (point-min))
          (while (re-search-forward "`\\([^`\n]+\\)`" nil t)
            (push (cons inline-counter (match-string 1)) inline-codes)
            (replace-match (format "<<<INLINE-CODE-%d>>>" inline-counter))
            (setq inline-counter (1+ inline-counter)))

          ;; Headers: offset levels so MD headings nest under the org structure
          ;; Default +2 (under ** RESPONSE), use +3 under *** Response
          ;; Only convert ## or deeper (2+ hashes) to avoid false positives
          ;; with bash/python comments that start with a single #
          (let ((offset (or heading-offset 2)))
            (goto-char (point-min))
            (while (re-search-forward "^\\(#\\{2,\\}\\) " nil t)
              (replace-match (make-string (+ offset (length (match-string 1))) ?*) nil nil nil 1))

            ;; Also offset org-style headings that the LLM emitted directly.
            ;; Match 2+ stars (single * is likely a markdown list item,
            ;; handled by the list conversion below).
            (goto-char (point-min))
            (while (re-search-forward "^\\(\\*\\*+\\) " nil t)
              (let ((stars (match-string 1)))
                ;; Skip headings already deeper than offset (converted above)
                (when (< (length stars) (+ offset 2))
                  (replace-match (make-string (+ offset (length stars)) ?*) nil nil nil 1)))))

          ;; Lists: -, *, + -> -
          (goto-char (point-min))
          (while (re-search-forward "^\\([ \t]*\\)[*+-] " nil t)
            (replace-match "\\1- "))

          ;; Bold: **text** -> *text*
          (goto-char (point-min))
          (while (re-search-forward "\\*\\*\\(.+?\\)\\*\\*" nil t)
            ;; Skip if this match is part of an org heading at line start
            (unless (save-excursion
                      (goto-char (match-beginning 0))
                      (beginning-of-line)
                      (looking-at-p "^\\*+ "))
              (replace-match "*\\1*")))

          ;; Italics: _text_ -> /text/
          (goto-char (point-min))
          (while (re-search-forward "\\_<_\\([^_]+\\)_\\_>" nil t)
            (replace-match "/\\1/"))

          ;; Images: ![alt](url) -> [[url]] (must come before links)
          (goto-char (point-min))
          (while (re-search-forward "!\\[\\(?:[^]]*\\)\\](\\([^)]+\\))" nil t)
            (replace-match "[[\\1]]"))

          ;; Links: [text](url) -> [[url][text]]
          (goto-char (point-min))
          (while (re-search-forward "\\[\\([^]]+\\)\\](\\([^)]+\\))" nil t)
            (replace-match "[[\\2][\\1]]"))

          ;; Horizontal rules: ---, ***, ___ -> -----
          (goto-char (point-min))
          (while (re-search-forward "^[ \t]*\\(-\\{3,\\}\\|\\*\\{3,\\}\\|_\\{3,\\}\\)[ \t]*$" nil t)
            (replace-match "-----"))

          ;; Blockquotes: > text -> : text
          (goto-char (point-min))
          (while (re-search-forward "^> \\(.*\\)$" nil t)
            (replace-match ": \\1"))

          ;; Fix common encoding issues
          (goto-char (point-min))
          (while (re-search-forward "â€" nil t)
            (replace-match "-"))

          ;; Restore inline code as =code=
          (dolist (item inline-codes)
            (goto-char (point-min))
            (when (search-forward (format "<<<INLINE-CODE-%d>>>" (car item)) nil t)
              (replace-match (format "=%s=" (cdr item)) t t))))

        ;; Restore code blocks with proper Org syntax (preserving indentation)
        (dolist (item code-blocks)
          (let ((n (nth 0 item))
                (indent (nth 1 item))
                (lang (nth 2 item))
                (code (nth 3 item)))
            (goto-char (point-min))
            (when (search-forward (format "<<<CODE-BLOCK-%d>>>" n) nil t)
              (replace-match (format "%s#+begin_src %s\n%s%s#+end_src"
                                     indent lang code indent)
                             t t))))))))

(defun ollama-buddy--text-after-prompt ()
  "Get the text after the prompt:."
  (interactive)
  (save-excursion
    (goto-char (point-max))
    (if (re-search-backward ">> \\(?:PROMPT\\|SYSTEM PROMPT\\):" nil t)
        (progn
          (search-forward ":")
          (string-trim (buffer-substring-no-properties
                        (point) (point-max))))
      "")))

(defun ollama-buddy--get-command-def (command-name)
  "Get command definition for COMMAND-NAME."
  (assoc command-name ollama-buddy-command-definitions))

(defun ollama-buddy--get-command-prop (command-name prop)
  "Get property PROP from command COMMAND-NAME."
  (plist-get (cdr (ollama-buddy--get-command-def command-name)) prop))

(defun ollama-buddy--param-shortname (param)
  "Create a 4-character shortened name for PARAM by using first 2 and last 2 chars.
For parameters with 4 or fewer characters, returns the full name."
  (let* ((param-name (symbol-name param))
         (param-len (length param-name)))
    (if (<= param-len 4)
        param-name
      (concat (substring param-name 0 2)
              (substring param-name (- param-len 2) param-len)))))

(defun ollama-buddy--stream-restore-window (window old-point old-window-start follow)
  "Restore WINDOW after inserting streamed text.
OLD-POINT and OLD-WINDOW-START are the pre-insertion window point and
start.  When FOLLOW is non-nil and `ollama-buddy-auto-scroll' is
enabled, move to the new end of the buffer; otherwise leave the user's
point and scroll position where they were."
  (when (window-live-p window)
    (if (and ollama-buddy-auto-scroll follow)
        (set-window-point window (point-max))
      (when old-point
        (set-window-point window old-point))
      (when old-window-start
        (set-window-start window old-window-start t)))))

(defun ollama-buddy--maybe-goto-prompt (window response-start)
  "Move point to prompt if response is wholly visible in WINDOW.
RESPONSE-START is the position where the response began.
Returns non-nil if point was moved.
Controlled by `ollama-buddy-goto-prompt-on-visible-completion'."
  (when (and ollama-buddy-goto-prompt-on-visible-completion
             window
             response-start
             (pos-visible-in-window-p response-start window)
             (pos-visible-in-window-p (point-max) window))
    (goto-char (point-max))
    (set-window-point window (point-max))
    t))

(defun ollama-buddy--response-in-progress-p ()
  "Return non-nil when a response is currently being generated.
True while a request process is running or a response heading is
waiting for its property drawer.  Late prompt-area refreshes (such as
the async model-capability callback) must not run in this state:
`ollama-buddy--prepare-prompt-area' would delete and re-insert the
region containing the in-flight response heading, gluing streamed
tokens onto the heading line and dragging
`ollama-buddy--response-heading-marker' out of place."
  (or (and (bound-and-true-p ollama-buddy--active-process)
           (process-live-p ollama-buddy--active-process))
      (and (bound-and-true-p ollama-buddy--response-heading-marker)
           (marker-buffer ollama-buddy--response-heading-marker))))

(defun ollama-buddy--narrow-scratch-response ()
  "Narrow the active scratch chat buffer to its latest response body.
Does nothing unless the current buffer belongs to the disposable
scratch session and `ollama-buddy-narrow-scratch-response' is
non-nil.  Earlier turns remain available after `widen'."
  (when (and (bound-and-true-p ollama-buddy-narrow-scratch-response)
             (derived-mode-p 'org-mode)
             (ollama-buddy--scratch-chat-buffer-p))
    (condition-case err
        (progn
          (widen)
          (save-excursion
            (goto-char (point-max))
            (when (re-search-backward ollama-buddy--response-heading-regexp nil t)
              (let ((heading (point)))
                (goto-char heading)
                (org-end-of-meta-data t)
                (let ((start (point))
                      (end (save-excursion
                             (goto-char heading)
                             (org-end-of-subtree t t))))
                  (when (and (< start end)
                             (< (point-min) start))
                    (narrow-to-region start end)
                    (goto-char (point-min))))))))
      (error
       (message "Could not narrow scratch response: %s"
                (error-message-string err))))))

(defun ollama-buddy--scratch-chat-buffer-p ()
  "Return non-nil when the current buffer is the scratch chat session buffer."
  (let ((session (ollama-buddy--session-for-buffer (current-buffer))))
    (and session (ollama-buddy-session-scratch session))))

(defun ollama-buddy--narrow-scratch-response-live (start)
  "Narrow the scratch chat around a streaming response beginning at START.
START may be a marker or a buffer position.  Does nothing unless the
current buffer belongs to the disposable scratch session and
`ollama-buddy-narrow-scratch-response' is non-nil.  Called for each
streamed token so the visible region grows with the response;
`ollama-buddy--narrow-scratch-response' re-narrows to the final
response body on completion."
  (when (and start
             (bound-and-true-p ollama-buddy-narrow-scratch-response)
             (derived-mode-p 'org-mode)
             (ollama-buddy--scratch-chat-buffer-p))
    (condition-case err
        (narrow-to-region start (point-max))
      (error
       (message "Could not narrow scratch response: %s"
                (error-message-string err))))))

(defun ollama-buddy--reset-scratch-context ()
  "Clear per-request context in the active scratch chat session.
Does nothing when `ollama-buddy-scratch-share-context' is non-nil or
the active session is not the disposable scratch session.  The
scratch buffer's visible transcript is preserved."
  (unless ollama-buddy-scratch-share-context
    (when (and ollama-buddy--active-session
               (ollama-buddy-session-scratch ollama-buddy--active-session))
      (setq ollama-buddy--conversation-history-by-model
            (make-hash-table :test 'equal)
            ollama-buddy--current-attachments nil
            ollama-buddy--attachment-history nil
            ollama-buddy--current-system-prompt nil
            ollama-buddy--current-system-prompt-title nil
            ollama-buddy--current-system-prompt-source nil)
      (dolist (var '(ollama-buddy-rag--current-results
                     ollama-buddy-rag--search-history
                     ollama-buddy-web-search--current-results
                     ollama-buddy-web-search--history
                     ollama-buddy-web-search--last-raw-results))
        (when (boundp var)
          (set-default var nil))))))

(defun ollama-buddy--attachment-context-block (attachment &optional include-path)
  "Return an Org source block for ATTACHMENT.
When INCLUDE-PATH is non-nil, include the file path.  The source type
is separated from the `#+begin_src' marker by a space."
  (let ((file (plist-get attachment :file))
        (content (plist-get attachment :content))
        (type (plist-get attachment :type)))
    (format "### File: %s\n%s\n#+begin_src%s\n%s\n#+end_src\n\n"
            (file-name-nondirectory file)
            (if include-path (format "### Path: %s\n" file) "")
            (if (and type (not (string-empty-p type)))
                (format " %s" type)
              "")
            content)))

(defun ollama-buddy--prepare-prompt-area (&optional new-prompt keep-content system-prompt)
  "Prepare the prompt area in the buffer.
When NEW-PROMPT is non-nil, replace the existing prompt area.
When KEEP-CONTENT is non-nil, preserve the existing prompt content.
When SYSTEM-PROMPT is non-nil, mark as a system prompt."
  (let* ((model (or ollama-buddy--current-model
                    ollama-buddy-default-model
                    "Default:latest"))
         (existing-content (when keep-content (ollama-buddy--text-after-prompt)))
         (cloud-indicator (if (ollama-buddy--cloud-model-p model) "☁" ""))
         (tools-indicator (if (ollama-buddy--model-supports-tools model) "⚒" ""))
         (vision-indicator (if (ollama-buddy--model-supports-vision model) "⊙" ""))
         (thinking-indicator (or (ollama-buddy--thinking-indicator model) ""))
         (in-buffer-indicator (pcase (ollama-buddy--normalize-in-buffer-replace ollama-buddy-in-buffer-replace)
                                ('in-buffer "✎")
                                ('chat "⇢")
                                (_ "")))
         (indicators (string-trim (concat cloud-indicator tools-indicator
                                          vision-indicator thinking-indicator
                                          in-buffer-indicator))))

    (let ((buf (get-buffer-create ollama-buddy--chat-buffer)))
      (with-current-buffer buf
        (when (and (buffer-narrowed-p)
                   (ollama-buddy--scratch-chat-buffer-p))
          (widen))
        (let ((inhibit-read-only t))
          ;; Clean up existing prompt
          (goto-char (point-max))
          (when (re-search-backward "\\* .*>> \\(?:PROMPT\\|SYSTEM PROMPT\\):" nil t)
            (beginning-of-line)
            (if (or new-prompt
                    (not (string-match-p "[[:alnum:]]" (ollama-buddy--text-after-prompt))))
                ;; Either replacing prompt or current prompt is empty
                (progn
                  (skip-chars-backward "\n")
                  (delete-region (point) (point-max))
                  (goto-char (point-max)))
              ;; Keeping prompt with content
              (goto-char (point-max))))

          ;; Insert new prompt header
          (insert (format "\n\n* *%s* %s%s"
                          model
                          (if (string-empty-p indicators) "" (concat indicators " "))
                          (if system-prompt ">> SYSTEM PROMPT: " ">> PROMPT: ")))

          ;; Restore content if requested
          (when (and keep-content existing-content)
            (insert existing-content)))))))

;; API Interaction

(defun ollama-buddy--get-version ()
  "Return the Ollama server version string, or nil if unavailable."
  (condition-case nil
      (let ((response (ollama-buddy--make-request "/api/version" "GET")))
        (when response
          (alist-get 'version response)))
    (error nil)))

(defun ollama-buddy--make-request (endpoint method &optional payload)
  "Generic request function for ENDPOINT with METHOD and optional PAYLOAD."
  (when (ollama-buddy--ollama-running)
    (let ((url-request-method method)
          (url-request-extra-headers '(("Content-Type" . "application/json")
                                       ("Connection" . "close")))
          (url-show-status nil)
          (url (format "http://%s:%d%s"
                       ollama-buddy-host ollama-buddy-port endpoint)))
      (condition-case err
          (with-temp-buffer
            (if payload
                (let ((url-request-data (encode-coding-string payload 'utf-8)))
                  (url-insert-file-contents url))
              (url-insert-file-contents url))
            (when (not (string-empty-p (buffer-string)))
              (json-read-from-string (buffer-string))))
        (error
         (let ((msg (error-message-string err)))
           (if (string-match-p "Connection refused\\|connection refused\\|make client process failed" msg)
               (progn
                 ;; Invalidate status cache so next check re-probes
                 (setq ollama-buddy--last-status-check nil
                       ollama-buddy--status-cache nil)
                 (message "Ollama server is not running (%s:%d) - start it with `ollama serve'"
                          ollama-buddy-host ollama-buddy-port))
             (message "Ollama request error (%s): %s" endpoint msg)))
         nil)))))

(defun ollama-buddy--make-request-async (endpoint method payload callback)
  "Make an asynchronous request to ENDPOINT using METHOD with PAYLOAD.
When complete, CALLBACK is called with the status response and result."
  (when (ollama-buddy--ollama-running)
    (let ((url-request-method method)
          (url-request-extra-headers '(("Content-Type" . "application/json")
                                       ("Connection" . "close")))
          (url-request-data (when payload (encode-coding-string payload 'utf-8)))
          (url-show-status nil)
          (url (format "http://%s:%d%s"
                       ollama-buddy-host ollama-buddy-port endpoint)))
      (ollama-buddy--url-retrieve-in-session url
                    (lambda (status)
                      (let ((url-buf (current-buffer))
                            (result nil))
                        (unwind-protect
                            (progn
                              (unless (plist-get status :error)
                                ;; Only try to parse JSON if there was no error and we have content
                                (goto-char (point-min))
                                (re-search-forward "^$" nil t) ;; Skip headers
                                (when (and (not (= (point) (point-max)))
                                           (not (string-empty-p (buffer-substring-no-properties (point) (point-max)))))
                                  (condition-case err
                                      (setq result (json-read-from-string
                                                    (buffer-substring-no-properties (point) (point-max))))
                                    (error
                                     ;; If JSON parsing fails, just return the raw response
                                     (message "Warning: Failed to parse JSON response: %s" (error-message-string err))))))
                              (funcall callback status result))
                          (when (buffer-live-p url-buf)
                            (kill-buffer url-buf)))))
                    nil t t))))

(defun ollama-buddy--ollama-running ()
  "Check if Ollama server is running using the configured backend."
  (let ((backend (ollama-buddy--get-effective-backend)))
    (cond
     ((and (eq backend 'curl)
           (featurep 'ollama-buddy-curl)
           (fboundp 'ollama-buddy-curl--test-connection))
      (ollama-buddy-curl--test-connection))
     (t
      ;; Use a direct TCP connection test - more reliable than
      ;; url-retrieve-synchronously which can return a buffer even on
      ;; connection refused without signaling an error.
      (condition-case nil
          (let ((proc (make-network-process
                       :name "ollama-buddy-probe"
                       :host ollama-buddy-host
                       :service ollama-buddy-port
                       :nowait nil
                       :noquery t)))
            (when (process-live-p proc)
              (delete-process proc))
            t)
        (error nil))))))

(defun ollama-buddy--check-status ()
  "Check Ollama status with caching for better performance."
  (let ((current-time (float-time)))
    (when (or (null ollama-buddy--last-status-check)
              (> (- current-time ollama-buddy--last-status-check)
                 ollama-buddy--status-cache-ttl))
      (setq ollama-buddy--status-cache (ollama-buddy--ollama-running)
            ollama-buddy--last-status-check current-time))
    ollama-buddy--status-cache))

(defun ollama-buddy--get-models-with-others ()
  "Get all available models, including remote and cloud models."
  (ollama-buddy--ensure-cloud-models)
  (append (ollama-buddy--get-models)
          ollama-buddy-remote-models
          (mapcar #'ollama-buddy--get-full-cloud-model-name
                  ollama-buddy-cloud-models)))

(defun ollama-buddy--models-cache-prefix-stale-p ()
  "Return non-nil when cached local models lack the required prefix."
  (and ollama-buddy--models-cache
       (ollama-buddy--should-use-marker-prefix)
       (not (string-prefix-p ollama-buddy-marker-prefix
                             (car ollama-buddy--models-cache)))))

(defun ollama-buddy--get-models ()
  "Get available Ollama models with caching.
Returns the cached list even when a transient status probe or refresh
request fails, so callers do not lose known models during a hiccup."
  (let ((current-time (float-time)))
    (when (or (null ollama-buddy--models-cache-timestamp)
              (> (- current-time ollama-buddy--models-cache-timestamp)
                 ollama-buddy--models-cache-ttl)
              (ollama-buddy--models-cache-prefix-stale-p))
      ;; Refresh opportunistically; keep the previous cache on failure.
      (when (ollama-buddy--ollama-running)
        (when-let* ((response (ollama-buddy--make-request-backend "/api/tags" "GET")))
          (setq ollama-buddy--models-cache
                (sort
                 (ollama-buddy--get-model-names-from-result response)
                 #'string<)
                ollama-buddy--models-cache-timestamp current-time))))
    ollama-buddy--models-cache))

(defun ollama-buddy--refresh-models-cache ()
  "Refresh the models cache in the background."
  (ollama-buddy--make-request-async-backend
   "/api/tags"
   "GET"
   nil
   (lambda (status result)
     (unless (plist-get status :error)
       (when result
         (setq ollama-buddy--models-cache
               (sort
                (ollama-buddy--get-model-names-from-result result)
                #'string<)
               ollama-buddy--models-cache-timestamp (float-time)))))))

(defun ollama-buddy--get-model-names-from-result (result)
  "Extract model names from API RESULT, applying prefix if needed.
Cloud models (those with a `-cloud' suffix or in `ollama-buddy-cloud-models')
are excluded since they appear under the `u:' prefix instead.
Also populates `ollama-buddy--models-metadata-cache' with size and detail info,
preserving any capability data already fetched from /api/show."
  (when result
    (let ((new-names nil)
          ;; Collect capability keys to preserve per model.
          (cap-keys '(capabilities-fetched tools vision thinking
                      thinking-values thinking-default)))
      (dolist (m (append (alist-get 'models result) nil))
        (let* ((raw-name (alist-get 'name m))
               (full-name (ollama-buddy--get-full-model-name raw-name))
               (details (alist-get 'details m))
               (size (alist-get 'size m))
               (old-meta (gethash full-name ollama-buddy--models-metadata-cache))
               (new-meta `((size          . ,size)
                           (parameter-size . ,(alist-get 'parameter_size details))
                           (quantization   . ,(alist-get 'quantization_level details))
                           (family         . ,(alist-get 'family details)))))
          ;; Preserve capability entries from previous /api/show fetch.
          (dolist (key cap-keys)
            (when-let* ((val (alist-get key old-meta)))
              (push (cons key val) new-meta)))
          (puthash full-name new-meta ollama-buddy--models-metadata-cache)
          (push full-name new-names)))
      ;; Remove stale entries for models no longer present
      ;; (but keep cloud model entries which aren't in /api/tags).
      (let ((current-set (make-hash-table :test 'equal)))
        (dolist (name new-names) (puthash name t current-set))
        (maphash (lambda (key _val)
                   (unless (or (gethash key current-set)
                               (ollama-buddy--cloud-model-p
                                (ollama-buddy--get-real-model-name key)))
                     (remhash key ollama-buddy--models-metadata-cache)))
                 ollama-buddy--models-metadata-cache))
      (cl-remove-if
       (lambda (name)
         (ollama-buddy--cloud-model-p
          (ollama-buddy--get-real-model-name name)))
       (nreverse new-names)))))

(defun ollama-buddy--get-running-models ()
  "Get list of currently running Ollama models with caching."
  (when (ollama-buddy--ollama-running)
    (let ((current-time (float-time)))
      (when (or (null ollama-buddy--running-models-cache-timestamp)
                (> (- current-time ollama-buddy--running-models-cache-timestamp)
                   ollama-buddy--models-cache-ttl))
        ;; Use backend dispatcher
        (when-let* ((response (ollama-buddy--make-request-backend "/api/ps" "GET")))
          (setq ollama-buddy--running-models-cache
                (mapcar (lambda (m)
                          (ollama-buddy--get-full-model-name (alist-get 'name m)))
                        (alist-get 'models response))
                ollama-buddy--running-models-cache-timestamp current-time)
          
          (ollama-buddy--refresh-running-models-cache)))
      ollama-buddy--running-models-cache)))

(defun ollama-buddy--refresh-running-models-cache ()
  "Refresh the running models cache in the background."
  (ollama-buddy--make-request-async-backend
   "/api/ps"
   "GET"
   nil
   (lambda (status result)
     (unless (plist-get status :error)
       (when result
         (setq ollama-buddy--running-models-cache
               (mapcar (lambda (m) (alist-get 'name m))
                       (alist-get 'models result))
               ollama-buddy--running-models-cache-timestamp (float-time)))))))

(defun ollama-buddy--ensure-cloud-model-available (model)
  "Ensure cloud MODEL has its manifest pulled locally.
MODEL may have a `u:' or `o:' prefix.  If MODEL is not a cloud model,
return immediately.  Otherwise run `ollama pull' synchronously to fetch
the manifest.  The pull is idempotent and returns instantly when the
manifest is already present."
  (when (ollama-buddy--cloud-model-p model)
    (let ((raw (ollama-buddy--get-real-model-name model)))
      (let ((inhibit-message t)
            (exit-code (call-process ollama-buddy-ollama-executable
                                     nil nil nil "pull" raw)))
        (unless (zerop exit-code)
          (user-error "Failed to pull cloud model manifest for %s (exit code %d)"
                      raw exit-code))))))

(defun ollama-buddy--cloud-model-p (model)
  "Return non-nil if MODEL is a cloud model.
Cloud models have a `-cloud' or `:cloud' suffix, `u:' prefix,
or are in `ollama-buddy-cloud-models'."
  (when model
    (or (string-suffix-p "-cloud" model)
        (string-suffix-p ":cloud" model)
        (string-prefix-p ollama-buddy-cloud-marker-prefix model)
        (member model ollama-buddy-cloud-models))))

(defun ollama-buddy--internet-model-p (model)
  "Return non-nil if MODEL requires internet access.
This includes Ollama cloud models and all external provider models
\(OpenAI, Claude, Gemini, Grok, Copilot, Codestral, DeepSeek, OpenRouter,
OpenCode Go)."
  (when model
    (or (ollama-buddy--cloud-model-p model)
        (ollama-buddy--provider-registered-model-p model)
        (seq-some (lambda (prefix) (string-prefix-p prefix model))
                  '("a:" "c:" "g:" "k:" "p:" "s:" "d:" "r:" "n:")))))

(defun ollama-buddy-toggle-airplane-mode ()
  "Toggle airplane mode on/off.
When enabled, only local Ollama models are accessible and web search
is disabled, preventing any internet access from this package."
  (interactive)
  (setq ollama-buddy-airplane-mode (not ollama-buddy-airplane-mode))
  (when (fboundp 'ollama-buddy--update-status)
    (ollama-buddy--update-status (or (bound-and-true-p ollama-buddy--status) "")))
  (message "Airplane mode %s"
           (if ollama-buddy-airplane-mode "enabled ✈ - local Ollama only" "disabled")))

(defun ollama-buddy-toggle-in-buffer-replace ()
  "Cycle the in-buffer destination override.
nil -> `chat' -> `in-buffer' -> nil.  nil honours each command's
:destination annotation (un-annotated commands use the chat
buffer); the other two force every region command to that
destination."
  (interactive)
  (setq ollama-buddy-in-buffer-replace
        (ollama-buddy--normalize-in-buffer-replace
         ollama-buddy-in-buffer-replace))
  (setq ollama-buddy-in-buffer-replace
        (pcase (ollama-buddy--normalize-in-buffer-replace ollama-buddy-in-buffer-replace)
          ('chat 'in-buffer)
          ('in-buffer nil)
          (_ 'chat)))
  (message "In-buffer destination: %s"
           (pcase (ollama-buddy--normalize-in-buffer-replace ollama-buddy-in-buffer-replace)
             ('chat "all commands -> chat buffer")
             ('in-buffer "all commands -> in-buffer")
             (_ "honour :destination (un-annotated -> chat)"))))

(defun ollama-buddy--provider-registered-model-p (model)
  "Return non-nil when MODEL's prefix has a registered handler.
Provider prefixes are registered synchronously when their module
loads, so this remains true while asynchronous model discovery is
still in flight."
  (when model
    (let ((found nil))
      (maphash (lambda (prefix _fn)
                 (when (and (not found)
                            (string-prefix-p prefix model))
                   (setq found t)))
               ollama-buddy--model-handlers)
      found)))

(defun ollama-buddy--validate-model (model)
  "Validate MODEL availability.
Cached local, registered remote, and cloud models are accepted without
a live server probe, so a transient probe failure does not trigger a
spurious model prompt.  Models with a registered provider prefix are
accepted while their async model discovery is still in flight.
Unrecognised models are only checked against a freshly fetched list
while the server is reachable."
  (when model
    (cond
     ((member model ollama-buddy--models-cache) model)
     ((member model ollama-buddy-remote-models) model)
     ((ollama-buddy--cloud-model-p model) model)
     ((ollama-buddy--provider-registered-model-p model) model)
     ((and (ollama-buddy--ollama-running)
           (member model (ollama-buddy--get-models-with-others)))
      model))))

(defun ollama-buddy--default-or-first-model ()
  "Return the configured default, current, or first local model.
Used when a command runs before any chat buffer has set a model, so
behaviour matches opening a blank chat (which picks a best guess)."
  (or ollama-buddy-default-model
      ollama-buddy--current-model
      (car (ollama-buddy--get-models))))

(defun ollama-buddy--get-valid-model (specified-model)
  "Get valid model from SPECIFIED-MODEL with fallback handling."
  (let* ((valid-model (or (ollama-buddy--validate-model specified-model)
                          (ollama-buddy--validate-model ollama-buddy-default-model))))
    (if valid-model
        (cons valid-model specified-model)
      (let ((models (ollama-buddy--get-models-with-others)))
        ;; First-opening race: the local list may not have loaded yet.
        ;; Retry the fetch once before deciding.
        (when (null ollama-buddy--models-cache)
          (setq ollama-buddy--models-cache-timestamp nil)
          (setq models (ollama-buddy--get-models-with-others)))
        (cond
         ;; The list may have arrived after the earlier validation probe
         ;; failed; trust it when it contains the requested model.
         ((and specified-model (member specified-model models))
          (cons specified-model specified-model))
         ;; Local discovery has never succeeded, so the list is known to
         ;; be incomplete: never prompt for a specified model from it.
         ((and specified-model (null ollama-buddy--models-cache))
          (cons specified-model specified-model))
         ;; No model was requested and none is configured: pick the
         ;; first available model instead of prompting, mirroring the
         ;; best guess a blank chat open would make.
         ((and (null specified-model)
               (null ollama-buddy-default-model)
               models)
          (let ((selected (car models)))
            (setq ollama-buddy--current-model selected)
            (message "No default model - using best guess: %s" selected)
            (cons selected specified-model)))
         ;; There are models to choose from, but not the requested one.
         (models
          (let ((selected (completing-read
                           (format "%s not available. Select model: "
                                   (or specified-model ""))
                           models nil t)))
            (setq ollama-buddy--current-model selected)
            (cons selected specified-model)))
         ;; Model discovery is momentarily unavailable; use the requested
         ;; model rather than prompting.  A genuinely missing model will be
         ;; reported by the request itself.
         (specified-model
          (cons specified-model specified-model))
         (t
          (error "No Ollama models available")))))))

;; Parameter handling functions

(defun ollama-buddy--apply-command-parameters (params-alist)
  "Apply parameters from PARAMS-ALIST to the current Ollama request."
  ;; Save current parameters to restore later
  (setq ollama-buddy--saved-params-active (copy-tree ollama-buddy-params-active)
        ollama-buddy--saved-params-modified (copy-tree ollama-buddy-params-modified))
  
  ;; Apply new parameters
  (dolist (param-pair params-alist)
    (let ((param (car param-pair))
          (value (cdr param-pair)))
      (setf (alist-get param ollama-buddy-params-active) value)
      (add-to-list 'ollama-buddy-params-modified param))))

(defun ollama-buddy--restore-default-parameters ()
  "Restore parameters to their state before command execution."
  (when ollama-buddy--saved-params-active
    (setq ollama-buddy-params-active ollama-buddy--saved-params-active
          ollama-buddy-params-modified ollama-buddy--saved-params-modified)
    (setq ollama-buddy--saved-params-active nil
          ollama-buddy--saved-params-modified nil)))

(defun ollama-buddy-params-get-for-request ()
  "Get only the modified parameters formatted for the Ollama API request."
  (let ((params (make-hash-table)))
    ;; Only include explicitly modified parameters
    (dolist (param ollama-buddy-params-modified)
      (puthash param (alist-get param ollama-buddy-params-active)
               params))
    
    ;; Convert to an alist for the JSON encoding
    (let ((params-alist nil))
      (maphash (lambda (k v) (push (cons k v) params-alist)) params)
      params-alist)))

(defun ollama-buddy-apply-param-profile (profile-name)
  "Apply parameter PROFILE-NAME from `ollama-buddy-params-profiles'."
  (let ((profile (alist-get profile-name ollama-buddy-params-profiles nil nil #'string=)))
    (if (null profile)
        (message "Profile '%s' not found" profile-name)
      ;; Reset all parameters to defaults
      (setq ollama-buddy-params-active (copy-tree ollama-buddy-params-defaults)
            ollama-buddy-params-modified nil)
      ;; Apply profile-specific parameters
      (dolist (param-pair profile)
        (let ((param (car param-pair))
              (value (cdr param-pair)))
          (setf (alist-get param ollama-buddy-params-active) value)
          (add-to-list 'ollama-buddy-params-modified param)))
      (ollama-buddy--update-status "Profile Applied"))))

;;; Shared stream helpers (used by both network-process and curl backends)

(defun ollama-buddy--handle-http-error (status-code error-json)
  "Handle an HTTP error with STATUS-CODE and parsed ERROR-JSON.
Inserts the error into the chat buffer, updates cloud auth status
if needed, and prepares the prompt area.  Returns the status string
for `ollama-buddy--update-status'.

ERROR-JSON may be any Lisp value - when it isn't an alist (e.g. the
body parsed as a bare integer or string because of chunked-transfer
prefixes), fall back to a generic message instead of crashing on
`alist-get'."
  (let* ((alist (and (listp error-json) error-json))
         (error-msg (or (alist-get 'error alist)
                        (alist-get 'Status alist)
                        (and (stringp error-json) error-json)
                        (format "HTTP %d" status-code)))
         (signin-url (alist-get 'signin_url alist))
         (is-auth-error (or (= status-code 401) (= status-code 403)
                            (string-match-p
                             "unauthorized\\|authentication\\|sign.?in"
                             error-msg))))
    (when is-auth-error
      (ollama-buddy--set-cloud-auth-status nil))
    (with-current-buffer ollama-buddy--chat-buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (if is-auth-error
              (progn
                (insert (format "\n\n*Authentication Error:* %s" error-msg))
                (insert "\n\nSign in with =C-c A= or =M-x ollama-buddy-cloud-signin=")
                (when signin-url
                  (insert (format "\n\nOr visit: %s" signin-url))))
            (insert (format "\n\n*Error %d:* %s" status-code error-msg)))
          (ollama-buddy--prepare-prompt-area))))
    (if is-auth-error "Auth Required" (format "Error %d" status-code))))

(declare-function ollama-buddy--finalize-thinking-block "ollama-buddy")

(defun ollama-buddy--finalize-pending-thinking ()
  "Finalize any in-progress thinking block.
Called from sentinels when a stream ends (completion or cancellation)
to ensure accumulated thinking content is preserved and folded."
  (when (and ollama-buddy--thinking-arrow-marker
             (marker-buffer ollama-buddy--thinking-arrow-marker)
             ollama-buddy--thinking-content-accumulator
             (not (string-empty-p ollama-buddy--thinking-content-accumulator)))
    (ollama-buddy--finalize-thinking-block
     ollama-buddy--thinking-arrow-marker)
    (when ollama-buddy--thinking-block-start
      (set-marker ollama-buddy--thinking-block-start nil)
      (setq ollama-buddy--thinking-block-start nil))
    (setq ollama-buddy--thinking-arrow-marker nil
          ollama-buddy--thinking-api-active nil
          ollama-buddy--in-reasoning-section nil)))

;; History-related functions

(defun ollama-buddy--add-to-history (role content &optional tool-calls)
  "Add message with ROLE and CONTENT to conversation history for current model.
Optional TOOL-CALLS includes tool call objects in the message."
  (when ollama-buddy-history-enabled
    (let* ((model ollama-buddy--current-model)
           (history (gethash model ollama-buddy--conversation-history-by-model nil)))

      ;; Create new history entry for this model if it doesn't exist
      (unless history
        (setq history nil))

      ;; Add the new message to this model's history
      ;; and put it at the end
      (let ((message (if tool-calls
                         `((role . ,role)
                           (content . ,content)
                           (tool_calls . ,(vconcat tool-calls)))
                       `((role . ,role)
                         (content . ,content)))))
        (setq history (append history (list message))))

      ;; Truncate history if needed - keep the MOST RECENT items
      ;; Calculate how many items to drop from the beginning
      (let ((max-items (* 2 ollama-buddy-max-history-length)))
        (when (> (length history) max-items)
          (setq history (seq-drop history (- (length history) max-items)))))

      ;; Update the hash table with the modified history
      (puthash model history ollama-buddy--conversation-history-by-model))))

(defun ollama-buddy--add-to-history-raw (message)
  "Add MESSAGE directly to conversation history without role/content wrapping.
Used for tool result messages which already have the correct structure."
  (when ollama-buddy-history-enabled
    (let* ((model ollama-buddy--current-model)
           (history (gethash model ollama-buddy--conversation-history-by-model nil)))
      (setq history (append history (list message)))
      (let ((max-items (* 2 ollama-buddy-max-history-length)))
        (when (> (length history) max-items)
          (setq history (seq-drop history (- (length history) max-items)))))
      (puthash model history ollama-buddy--conversation-history-by-model))))

(defun ollama-buddy--get-history-for-request ()
  "Get history for the current request."
  (if ollama-buddy-history-enabled
      (let* ((model ollama-buddy--current-model)
             (history (gethash model ollama-buddy--conversation-history-by-model nil)))
        history)
    nil))

(defun ollama-buddy--rollback-cancelled-turn ()
  "Discard the in-flight turn's history entries.
The checkpoint is recorded when a non-continuation request starts, so
cancelling removes the user message, tool calls, and tool results from
that turn and leaves the next request with a clean history."
  (when (and ollama-buddy-history-enabled
             (integerp ollama-buddy--turn-history-checkpoint))
    (let* ((model ollama-buddy--current-model)
           (history (gethash model ollama-buddy--conversation-history-by-model nil))
           (keep (min ollama-buddy--turn-history-checkpoint
                      (length history))))
      (puthash model
               (seq-take history keep)
               ollama-buddy--conversation-history-by-model)))
  (setq ollama-buddy--turn-history-checkpoint nil))

;; Response property drawers

(defun ollama-buddy--capture-final-metrics (json-data)
  "Capture exact token metrics from JSON-DATA.
JSON-DATA is the final Ollama streaming chunk.  Returns a metrics plist
and stores it in `ollama-buddy--last-response-metrics'.  Durations are
converted from nanoseconds to seconds."
  (let* ((eval-count (alist-get 'eval_count json-data))
         (prompt-count (alist-get 'prompt_eval_count json-data))
         (cached-count (alist-get 'prompt_eval_cached_count json-data))
         (eval-ns (alist-get 'eval_duration json-data))
         (total-ns (alist-get 'total_duration json-data))
         (load-ns (alist-get 'load_duration json-data))
         (metrics
          (list :eval-count (and (numberp eval-count) eval-count)
                :prompt-eval-count (and (numberp prompt-count) prompt-count)
                :prompt-eval-cached-count (and (numberp cached-count) cached-count)
                :eval-duration (and (numberp eval-ns)
                                    (/ (float eval-ns) 1e9))
                :total-duration (and (numberp total-ns)
                                     (/ (float total-ns) 1e9))
                :load-duration (and (numberp load-ns)
                                    (/ (float load-ns) 1e9)))))
    (when (or (plist-get metrics :eval-count)
              (plist-get metrics :prompt-eval-count))
      (setq ollama-buddy--last-response-metrics metrics)
      metrics)))

(defun ollama-buddy--response-stats (metrics fallback-tokens fallback-elapsed)
  "Return exact response statistics from METRICS.
FALLBACK-TOKENS and FALLBACK-ELAPSED are used when METRICS lacks
`eval_count' or `eval_duration'.  Returns a plist with `:tokens',
`:elapsed', `:rate', `:prompt-tokens', `:cached-tokens',
`:total-duration', and `:load-duration'."
  (let* ((tokens (or (plist-get metrics :eval-count) fallback-tokens 0))
         (elapsed (or (plist-get metrics :eval-duration)
                      fallback-elapsed
                      0.0))
         (rate (if (> elapsed 0)
                   (/ (float tokens) elapsed)
                 0.0)))
    (list :tokens tokens
          :elapsed elapsed
          :rate rate
          :prompt-tokens (plist-get metrics :prompt-eval-count)
          :cached-tokens (plist-get metrics :prompt-eval-cached-count)
          :total-duration (plist-get metrics :total-duration)
          :load-duration (plist-get metrics :load-duration))))

(defun ollama-buddy--scale-context-breakdown (breakdown total)
  "Scale BREAKDOWN token counts to TOTAL, preserving proportions.
Returns a copy of BREAKDOWN.  The pre-send estimate is used to keep
the relative category split while the exact API total is displayed."
  (let* ((keys '(:history-tokens :system-tokens :attachment-tokens
                 :web-search-tokens :rag-tokens :prompt-tokens))
         (sum (cl-loop for key in keys
                       sum (or (plist-get breakdown key) 0))))
    (if (or (not (numberp total)) (<= sum 0))
        (plist-put (copy-sequence breakdown) :total-tokens total)
      (let ((scaled (copy-sequence breakdown)))
        (dolist (key keys)
          (let ((value (plist-get scaled key)))
            (when (numberp value)
              (plist-put scaled key
                         (round (* value (/ (float total) sum)))))))
        (plist-put scaled :total-tokens total)))))

(defun ollama-buddy--update-context-from-metrics (model metrics)
  "Update context counters from exact METRICS for MODEL.
Uses the API's `prompt_eval_count' when available.  The existing
context breakdown is scaled to the exact prompt count so the visual
bar and the reported total remain consistent."
  (let* ((prompt-tokens (plist-get metrics :prompt-eval-count))
         (max-size (ollama-buddy--get-model-context-size model)))
    (when (and (numberp prompt-tokens)
               (numberp max-size)
               (> max-size 0))
      (setq ollama-buddy--current-context-tokens prompt-tokens
            ollama-buddy--current-context-max-size max-size
            ollama-buddy--current-context-percentage
            (/ (float prompt-tokens) max-size))
      (when (listp ollama-buddy--current-context-breakdown)
        (setq ollama-buddy--current-context-breakdown
              (ollama-buddy--scale-context-breakdown
               ollama-buddy--current-context-breakdown prompt-tokens))))))

(defun ollama-buddy--insert-response-properties (tokens elapsed rate wait-time &optional metrics)
  "Insert an org property drawer on the current response heading.
TOKENS is the token count, ELAPSED the generation time in seconds,
RATE the tokens/sec, and WAIT-TIME the time-to-first-token in seconds.
METRICS is an optional plist of exact values from the final stream
chunk; when present, prompt/cache/load details are included.
Uses `ollama-buddy--response-heading-marker' to locate the heading.
When the marker is missing, dead, or no longer sitting on a response
heading line (for example after the buffer was rewritten underneath
it), falls back to the last `** [MODEL: RESPONSE]' heading in the
current buffer.  Does nothing when no heading is found."
  (let* ((marker ollama-buddy--response-heading-marker)
         (insert-pos
          (cond
           ;; Recorded marker: trust it only while it is live, points
           ;; at this buffer, and still sits on a response heading.
           ((and marker
                 (marker-buffer marker)
                 (eq (marker-buffer marker) (current-buffer))
                 (save-excursion
                   (goto-char marker)
                   (beginning-of-line)
                   (looking-at-p ollama-buddy--response-heading-regexp)))
            (save-excursion
              (goto-char marker)
              (end-of-line)
              (point)))
           ;; Fallback: search backward for the last response heading.
           ;; No end-of-line anchor: the heading may have content
           ;; glued onto it by a mid-stream buffer rewrite.
           (t
            (save-excursion
              (goto-char (point-max))
              (when (re-search-backward ollama-buddy--response-heading-regexp nil t)
                (end-of-line)
                (point)))))))
    (when insert-pos
      (save-excursion
        (goto-char insert-pos)
        (let* ((drawer-start (1+ (point)))
               (prompt-tokens (plist-get metrics :prompt-eval-count))
               (cached-tokens (plist-get metrics :prompt-eval-cached-count))
               (load-duration (plist-get metrics :load-duration))
               (extra
                (concat
                 (if wait-time
                     (format "\n:WAIT:     %.1fs" wait-time)
                   "")
                 (if (numberp prompt-tokens)
                     (format "\n:PROMPT:   %d" prompt-tokens)
                   "")
                 (if (numberp cached-tokens)
                     (format "\n:CACHED:   %d" cached-tokens)
                   "")
                 (if (numberp load-duration)
                     (format "\n:LOAD:     %.2fs" load-duration)
                   ""))))
          (insert (format "\n:PROPERTIES:\n:TIMESTAMP: %s\n:TOKENS:   %d\n:RATE:     %.1f\n:ELAPSED:  %.1fs%s\n:END:"
                          (format-time-string "[%Y-%m-%d %a %H:%M]")
                          tokens
                          rate
                          elapsed
                          extra))
          ;; Fold the drawer; never let folding break finalization.
          (goto-char drawer-start)
          (condition-case nil
              (org-fold-hide-drawer-toggle 'hide)
            (error nil)))))
    (when marker
      (set-marker marker nil))
    (setq ollama-buddy--response-heading-marker nil)))

;; Status update functions

(defun ollama-buddy--context-bar-svg ()
  "Generate an SVG horizontal bar showing context breakdown.
Uses the same colours as the pie chart in the Context Sizes buffer.
Returns a propertized string with the SVG image."
  (require 'svg)
  (let* ((breakdown ollama-buddy--current-context-breakdown)
         (max-size (or ollama-buddy--current-context-max-size 4096))
         (total-tokens (or ollama-buddy--current-context-tokens 0))
         (free-tok (max 0 (- max-size total-tokens)))
         (bar-w (* ollama-buddy-context-bar-width 8))
         (bar-h 10)
         (svg (svg-create bar-w bar-h))
         (segments
          (if breakdown
              (let ((history-tok (plist-get breakdown :history-tokens))
                    (system-tok (plist-get breakdown :system-tokens))
                    (attach-tok (plist-get breakdown :attachment-tokens))
                    (web-tok (or (plist-get breakdown :web-search-tokens) 0))
                    (rag-tok (or (plist-get breakdown :rag-tokens) 0))
                    (prompt-tok (plist-get breakdown :prompt-tokens)))
                (cl-remove-if
                 (lambda (s) (= (cdr s) 0))
                 `(("#4CAF50" . ,history-tok)
                   ("#2196F3" . ,system-tok)
                   ("#FF9800" . ,attach-tok)
                   ("#9C27B0" . ,web-tok)
                   ("#00BCD4" . ,rag-tok)
                   ("#F44336" . ,prompt-tok)
                   ("#E0E0E0" . ,free-tok))))
            ;; No breakdown available - single filled/empty bar
            `(("#4CAF50" . ,total-tokens)
              ("#E0E0E0" . ,free-tok))))
         (total (max 1 max-size))
         (x 0.0))
    ;; Background (unfilled)
    (svg-rectangle svg 0 0 bar-w bar-h :fill "none" :rx 2 :ry 2)
    ;; Draw segments left to right
    (dolist (seg segments)
      (let* ((colour (car seg))
             (tokens (cdr seg))
             (w (* bar-w (/ (float tokens) total))))
        (when (and (> w 0) (not (string= colour "#E0E0E0")))
          (svg-rectangle svg x 0 w bar-h :fill colour))
        (setq x (+ x w))))
    ;; Border
    (svg-rectangle svg 0 0 bar-w bar-h
                   :fill "none" :stroke "#a0a0a0" :stroke-width 0.5 :rx 2 :ry 2)
    (propertize " " 'display (svg-image svg :ascent 'center :scale 1.0))))

(defun ollama-buddy--add-context-to-status-format ()
  "Calculate context percentage and display it according to preference."
  (if (and ollama-buddy-show-context-percentage
           ollama-buddy--current-context-percentage)
      (let* ((total-tokens ollama-buddy--current-context-tokens)
             (max-size ollama-buddy--current-context-max-size)
             (percentage ollama-buddy--current-context-percentage)
             (amber-threshold (nth 0 ollama-buddy-context-size-thresholds))
             (red-threshold (nth 1 ollama-buddy-context-size-thresholds))
             (status-face (cond
                           ((>= percentage red-threshold)
                            '(:inherit header-line
                                       :inverse-video t
                                       :weight bold))
                           ((>= percentage amber-threshold)
                            '(:inherit header-line
                                       :underline t
                                       :weight bold))
                           (t '(:inherit header-line)))))

        (cond
         ;; Text display
         ((eq ollama-buddy-context-display-type 'text)
          (let ((context-text
                 (propertize
                  (format "%d/%d"
                          (or total-tokens 0)
                          (or max-size 4096))
                  'face status-face)))
            (format "%s" context-text)))
         ;; Bar display
         ((eq ollama-buddy-context-display-type 'bar)
          (if (display-graphic-p)
              ;; SVG bar for GUI Emacs
              (ollama-buddy--context-bar-svg)
            ;; Terminal fallback: text bar
            (let* ((bar-width ollama-buddy-context-bar-width)
                   (filled-chars (round (* percentage bar-width)))
                   (filled-chars (min filled-chars bar-width))
                   (empty-chars (- bar-width filled-chars))
                   (filled-char (car ollama-buddy-context-bar-chars))
                   (empty-char (cadr ollama-buddy-context-bar-chars))
                   (bar-text (concat
                              (make-string filled-chars filled-char)
                              (make-string empty-chars empty-char))))
              bar-text)))))
    ""))

(defun ollama-buddy--activity-kind (&optional status)
  "Return the activity kind for STATUS, or nil when idle.
STATUS defaults to the global `ollama-buddy--status'.  Kinds are
`thinking', `streaming', `tools', and `waiting'.  An explicit STATUS
is judged only by its text, so another session's process cannot make
a quiet chat look busy."
  (let* ((explicit (and status t))
         (status (downcase (or status ollama-buddy--status "")))
         (terminal (string-match-p
                    "\\(?:completed\\|finished\\|cancelled\\|canceled\\|interrupted\\|error\\|failed\\|offline\\|idle\\)"
                    status))
         (process-live
          (and (not explicit)
               (bound-and-true-p ollama-buddy--active-process)
               (process-live-p ollama-buddy--active-process)))
         (active (and (not terminal)
                      (or process-live
                          (string-match-p "\\.\\.\\.\\|…\\|\\[" status)))))
    (when active
      (cond
       ((string-match-p "think" status) 'thinking)
       ((string-match-p "⚒\\|tool" status) 'tools)
       ((string-match-p "stream" status) 'streaming)
       ((string-match-p "working" status)
        (if (> (or ollama-buddy--current-token-count 0) 0)
            'streaming
          'waiting))
       ((string-match-p "sending\\|loading\\|waiting" status) 'waiting)
       (process-live 'streaming)
       (t nil)))))

(defun ollama-buddy--activity-face (kind)
  "Return the activity face for KIND."
  (pcase kind
    ('thinking 'ollama-buddy-activity-thinking-face)
    ('streaming 'ollama-buddy-activity-streaming-face)
    ('tools 'ollama-buddy-activity-tools-face)
    (_ 'ollama-buddy-activity-waiting-face)))

(defun ollama-buddy--activity-any-p ()
  "Return non-nil when the active status or any chat header is busy."
  (or (ollama-buddy--activity-kind)
      (seq-some
       (lambda (session)
         (let ((buffer (ollama-buddy-session-buffer session)))
           (and (buffer-live-p buffer)
                (with-current-buffer buffer
                  (and ollama-buddy--header-status
                       (ollama-buddy--activity-kind
                        ollama-buddy--header-status))))))
       (ollama-buddy--live-sessions))))

(defun ollama-buddy--activity-indicator-string ()
  "Return the animated activity-bar string for this buffer's status.
The chat header uses its own session's status rather than whichever
session happens to be active."
  (when ollama-buddy-show-activity-indicator
    (let* ((status (or ollama-buddy--header-status ollama-buddy--status))
           (kind (ollama-buddy--activity-kind status)))
      (when kind
        (let* ((width (max 1 ollama-buddy-activity-bar-width))
               (cycle (* 2 (1- width)))
               (position (if (<= cycle 0)
                             0
                           (let ((p (mod ollama-buddy--activity-frame cycle)))
                             (if (< p width) p (- cycle p)))))
               (parts (make-list width "░")))
          (setcar (nthcdr position parts) "█")
          (concat (propertize (mapconcat #'identity parts "")
                              'face (ollama-buddy--activity-face kind))
                  " "))))))

(defun ollama-buddy--activity-tick ()
  "Advance the activity animation and refresh header lines."
  (if (ollama-buddy--activity-any-p)
      (progn
        (setq ollama-buddy--activity-frame
              (1+ ollama-buddy--activity-frame))
        (force-mode-line-update t))
    (ollama-buddy--activity-stop)))

(defun ollama-buddy--activity-start ()
  "Start the activity animation timer when needed."
  (unless (timerp ollama-buddy--activity-timer)
    (setq ollama-buddy--activity-timer
          (run-with-timer 0 ollama-buddy-activity-indicator-interval
                          #'ollama-buddy--activity-tick))))

(defun ollama-buddy--activity-stop ()
  "Stop the activity animation timer and reset its frame."
  (when (timerp ollama-buddy--activity-timer)
    (cancel-timer ollama-buddy--activity-timer)
    (setq ollama-buddy--activity-timer nil))
  (setq ollama-buddy--activity-frame 0)
  ;; Clear the last animated frame from every header line.
  (force-mode-line-update t))

(defun ollama-buddy--activity-sync ()
  "Start or stop the activity animation when any chat is busy."
  (if (ollama-buddy--activity-any-p)
      (ollama-buddy--activity-start)
    (ollama-buddy--activity-stop)))

(defun ollama-buddy--update-status (status &optional original-model actual-model)
  "Update the Ollama status and refresh the display.
STATUS is the current operation status.
ORIGINAL-MODEL is the model that was requested.
ACTUAL-MODEL is the model being used instead."
  (let ((buffer (get-buffer-create ollama-buddy--chat-buffer)))
    (with-current-buffer buffer
      (setq-local ollama-buddy--header-status status)))
  (setq ollama-buddy--status status)
  (ollama-buddy--activity-sync)
  (when ollama-buddy-show-context-percentage
    (ollama-buddy--calculate-prompt-context-percentage))
  (ollama-buddy--update-unguarded-header-face)
  (with-current-buffer (get-buffer-create ollama-buddy--chat-buffer)
    (unless ollama-buddy--header-line-remapped
      (face-remap-add-relative 'header-line :height ollama-buddy-header-line-height)
      (setq ollama-buddy--header-line-remapped t))
    (let* ((model (or ollama-buddy--current-model
                      ollama-buddy-default-model
                      "No Model"))
           (history (if (and ollama-buddy-show-history-indicator
                             ollama-buddy-history-enabled)
                        (let ((history-count (/ (length
                                                 (gethash model
                                                          ollama-buddy--conversation-history-by-model
                                                          nil))
                                                2)))
                          (format "H%d/%d"
                                  history-count ollama-buddy-max-history-length))
                      ""))
           (system-indicator (ollama-buddy--get-system-prompt-display))
           (params (when ollama-buddy-show-params-in-header
                     (let ((param-str
                            (mapconcat
                             (lambda (param)
                               (let ((value (alist-get param ollama-buddy-params-active)))
                                 (format "%s:%s"
                                         (ollama-buddy--param-shortname param)
                                         (cond
                                          ((floatp value) (format "%.1f" value))
                                          ((vectorp value) "...")
                                          (t value)))))
                             ollama-buddy-params-modified " ")))
                       (if (string-empty-p param-str)
                           ""
                         (format " [%s]" param-str)))))
           (airplane-indicator (if ollama-buddy-airplane-mode
                                   (propertize "✈" 'face '(:weight bold))
                                 ""))
           (cloud-indicator (if (ollama-buddy--cloud-model-p model) "☁" ""))
           (tools-indicator (if (and (boundp 'ollama-buddy-tools-enabled)
                                     ollama-buddy-tools-enabled
                                     (ollama-buddy--model-supports-tools model))
                                "⚒" ""))
           (auto-exec-indicator (if (and (boundp 'ollama-buddy-tools-auto-execute)
                                         ollama-buddy-tools-auto-execute
                                         (boundp 'ollama-buddy-tools-enabled)
                                         ollama-buddy-tools-enabled
                                         (ollama-buddy--model-supports-tools model))
                                    "⚡" ""))
           (unguarded-indicator (if (and (boundp 'ollama-buddy-tools-unguarded)
                                         ollama-buddy-tools-unguarded
                                         (boundp 'ollama-buddy-tools-enabled)
                                         ollama-buddy-tools-enabled
                                         (ollama-buddy--model-supports-tools model))
                                    (propertize "X" 'face '(:foreground "red"))
                                  ""))
           (vision-indicator (if (ollama-buddy--model-supports-vision model) "⊙" ""))
           (thinking-indicator (or (ollama-buddy--thinking-indicator model) ""))
           (attachment-indicator (if ollama-buddy--current-attachments
                                     (propertize (format "≡%d" (length ollama-buddy--current-attachments))
                                                 'face '(:weight bold))
                                   ""))
           (web-search-indicator (if (and (featurep 'ollama-buddy-web-search)
                                          (fboundp 'ollama-buddy-web-search-count)
                                          (> (ollama-buddy-web-search-count) 0))
                                     (propertize (format "♁%d " (ollama-buddy-web-search-count))
                                                 'face '(:weight bold))
                                   ""))
           (rag-indicator (if (and (fboundp 'ollama-buddy-rag-count)
                                   (> (ollama-buddy-rag-count) 0))
                              (propertize (format "⊕%d " (ollama-buddy-rag-count))
                                          'face '(:weight bold))
                            ""))
           (scroll-indicator (if ollama-buddy-auto-scroll "↓" ""))
           (format-indicator (if (and ollama-buddy--response-format
                                      (not (ollama-buddy--cloud-model-p model)))
                                (propertize "⚙" 'face '(:weight bold))
                              ""))
           (curl-indicator (if (eq ollama-buddy-communication-backend 'curl) "⇄" ""))
           (in-buffer-indicator (pcase (ollama-buddy--normalize-in-buffer-replace ollama-buddy-in-buffer-replace)
                                  ('in-buffer "✎")
                                  ('chat "⇢")
                                  (_ "")))
           (tone-indicator (let ((tone ollama-buddy--current-tone))
                             (if (or (null tone) (string= tone "Normal"))
                                 ""
                               (propertize (format "~%c" (aref tone 0))
                                           'face '(:weight bold))))))
      (setq header-line-format
            (list '(:eval (ollama-buddy--activity-indicator-string))
                  (replace-regexp-in-string
                   "%" "%%"
                   (concat
                    (format "%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s%s %s%s%s %s%s%s"
                            airplane-indicator
                            curl-indicator
                            scroll-indicator
                            (if ollama-buddy-streaming-enabled "" "x")
                            (ollama-buddy--add-context-to-status-format)
                            (if ollama-buddy-global-system-prompt-enabled "" "<")
                            history
                            cloud-indicator
                            tools-indicator
                            auto-exec-indicator
                            unguarded-indicator
                            vision-indicator
                            thinking-indicator
                            in-buffer-indicator
                            attachment-indicator
                            web-search-indicator
                            rag-indicator
                            (if (and ollama-buddy-hide-reasoning
                                     (not ollama-buddy-collapse-thinking)) "V" "")
                            tone-indicator
                            format-indicator

                            (ollama-buddy--update-multishot-status)
                            (propertize (if (ollama-buddy--check-status) "" " OFFLINE")
                                        'face '(:weight bold))

                            (if (ollama-buddy--check-status)
                                (propertize model 'face `(:weight bold :box (:line-width 1 :style flat-button)))
                              (propertize model 'face `(:weight bold :inherit shadow :box (:line-width 1 :style flat-button))))
                            status
                            system-indicator
                            (or params ""))
                    (when (and original-model actual-model
                               (not (string= original-model actual-model)))
                      (propertize (format " [Using %s instead of %s]"
                                          actual-model original-model)
                                  'face '(:foreground "orange" :weight bold))))))))))

(defun ollama-buddy--update-unguarded-header-face ()
  "Apply or remove the red header-line background for unguarded mode."
  (when-let* ((buf (get-buffer ollama-buddy--chat-buffer)))
    (with-current-buffer buf
      (if (and (boundp 'ollama-buddy-tools-unguarded)
               ollama-buddy-tools-unguarded)
          ;; Apply red background
          (unless ollama-buddy--unguarded-header-cookie
            (setq ollama-buddy--unguarded-header-cookie
                  (face-remap-add-relative 'header-line
                                           :background "dark red"
                                           :foreground "white")))
        ;; Remove red background
        (when ollama-buddy--unguarded-header-cookie
          (face-remap-remove-relative ollama-buddy--unguarded-header-cookie)
          (setq ollama-buddy--unguarded-header-cookie nil))))))

(defun ollama-buddy--update-multishot-status ()
  "Update status line to show multishot progress.
Works with the list-based multishot sequence without using array operations."
  (if (not ollama-buddy--multishot-sequence)
      ""
    (let ((completed '())
          (remaining '())
          (i 0))
      ;; Build completed and remaining lists manually
      (dolist (key ollama-buddy--multishot-sequence)
        (if (< i ollama-buddy--multishot-progress)
            (push key completed)
          (push key remaining))
        (setq i (1+ i)))
      
      ;; Reverse the lists since we pushed elements
      (setq completed (nreverse completed))
      (setq remaining (nreverse remaining))
      
      ;; Format the status display
      (concat (propertize " Multishot: " 'face '(:weight bold))
              (if completed
                  (propertize (mapconcat 'upcase completed ",") 'face '(:weight bold))
                "")
              (when remaining
                (concat (if completed "," "")
                        (propertize (mapconcat 'identity remaining ",")
                                    'face '(:weight normal))))
              " "))))

;; Command handling functions

(provide 'ollama-buddy-core)
;;; ollama-buddy-core.el ends here
