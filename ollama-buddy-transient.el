;;; ollama-buddy-transient.el --- Transient menus for Ollama Buddy -*- lexical-binding: t; -*-

;;; Commentary:
;; This extension provides a transient-based menu system for ollama-buddy.
;; It organizes the commands into logical groups with descriptive prefixes.
;;; Code:

(require 'transient)
(require 'ollama-buddy-core)  ;; Use core instead of main package
(require 'ollama-buddy-user-prompts nil t)
(require 'ollama-buddy-project nil t)
(require 'ollama-buddy-rag nil t)

;; Forward declarations for functions defined in ollama-buddy.el
(declare-function ollama-buddy-history-edit-model "ollama-buddy")
(declare-function ollama-buddy-set-max-history-length "ollama-buddy")
(declare-function ollama-buddy-set-model-context-size "ollama-buddy")
(declare-function ollama-buddy-toggle-context-percentage "ollama-buddy")
(declare-function ollama-buddy--open-chat "ollama-buddy")
(declare-function ollama-buddy--send-with-command "ollama-buddy")
(declare-function ollama-buddy-params-edit "ollama-buddy")
(declare-function ollama-buddy--send-prompt "ollama-buddy")
(declare-function ollama-buddy--menu-help-assistant "ollama-buddy")
(declare-function ollama-buddy--cancel-request "ollama-buddy")
(declare-function ollama-buddy-set-system-prompt "ollama-buddy")
(declare-function ollama-buddy-show-system-prompt "ollama-buddy")
(declare-function ollama-buddy-reset-system-prompt "ollama-buddy")
(declare-function ollama-buddy-menu "ollama-buddy")
(declare-function ollama-buddy-manage-models "ollama-buddy")
(declare-function ollama-buddy-pull-model "ollama-buddy")
(declare-function ollama-buddy--swap-model "ollama-buddy")
(declare-function ollama-buddy-rewind "ollama-buddy")
(declare-function ollama-buddy-cloud-signin "ollama-buddy")
(declare-function ollama-buddy-cloud-signout "ollama-buddy")
(declare-function ollama-buddy-cloud-status "ollama-buddy")
(declare-function ollama-buddy-cloud-sync-models "ollama-buddy")
(declare-function ollama-buddy-cloud-show-usage "ollama-buddy")
(declare-function ollama-buddy-show-raw-model-info "ollama-buddy")
(declare-function ollama-buddy--multishot-prompt "ollama-buddy")
(declare-function ollama-buddy-roles-switch-role "ollama-buddy")
(declare-function ollama-buddy-roles-open-directory "ollama-buddy")
(declare-function ollama-buddy-install-extras "ollama-buddy")
(declare-function ollama-buddy--extras-missing-p "ollama-buddy")
(declare-function ollama-buddy-launch-external "ollama-buddy")
(declare-function ollama-buddy-toggle-debug-mode "ollama-buddy")
(declare-function ollama-buddy-toggle-show-history-indicator "ollama-buddy")
(declare-function ollama-buddy-display-token-stats "ollama-buddy")
(declare-function ollama-buddy-toggle-markdown-conversion "ollama-buddy")
(declare-function ollama-buddy-toggle-history "ollama-buddy")
(declare-function ollama-buddy-clear-history "ollama-buddy")
(declare-function ollama-buddy-history-edit "ollama-buddy")
(declare-function ollama-buddy-sessions-new "ollama-buddy")
(declare-function ollama-buddy-sessions-load "ollama-buddy")
(declare-function ollama-buddy-recommended-models "ollama-buddy")
(declare-function ollama-buddy-sessions-save "ollama-buddy")
(declare-function ollama-buddy-sessions-directory "ollama-buddy")
(declare-function ollama-buddy-params-display "ollama-buddy")
(declare-function ollama-buddy-params-help "ollama-buddy")
(declare-function ollama-buddy-params-reset "ollama-buddy")
(declare-function ollama-buddy-toggle-params-in-header "ollama-buddy")
(declare-function ollama-buddy-copilot-login "ollama-buddy-copilot")
(declare-function ollama-buddy-copilot-logout "ollama-buddy-copilot")
(declare-function ollama-buddy-copilot-status "ollama-buddy-copilot")
(declare-function ollama-buddy-web-search "ollama-buddy-web-search")
(declare-function ollama-buddy-web-search-attach "ollama-buddy-web-search")
(declare-function ollama-buddy-web-search-count "ollama-buddy-web-search")
(declare-function ollama-buddy-set-keepalive "ollama-buddy-core")
(declare-function ollama-buddy-toggle-airplane-mode "ollama-buddy-core")
(declare-function ollama-buddy-toggle-in-buffer-replace "ollama-buddy-core")
(declare-function ollama-buddy-tools-toggle "ollama-buddy-tools")
(declare-function ollama-buddy-tools-info "ollama-buddy-tools")
(declare-function ollama-buddy-completion-toggle "ollama-buddy-completion")
(declare-function ollama-buddy-jump-to-prompt "ollama-buddy")
(declare-function ollama-buddy-show-context-info "ollama-buddy")
(declare-function ollama-buddy-toggle-context-display-type "ollama-buddy")
(declare-function ollama-buddy-benchmark-models "ollama-buddy")
(declare-function ollama-buddy-show-attachments "ollama-buddy")
(declare-function ollama-buddy-clear-attachments "ollama-buddy")
(declare-function ollama-buddy-annotate-apply-last-response "ollama-buddy-annotate")
(declare-function ollama-buddy-sessions-rename "ollama-buddy")
(declare-function ollama-buddy-previous-history "ollama-buddy")
(declare-function ollama-buddy-next-history "ollama-buddy")
(declare-function ollama-buddy-history-search "ollama-buddy")
(declare-function ollama-buddy-unload-all-models "ollama-buddy")
(declare-function ollama-buddy-exit "ollama-buddy")

(defun ollama-buddy-transient--completion-toggle ()
  "Toggle completion mode if loaded, else prompt to load it."
  (interactive)
  (if (fboundp 'ollama-buddy-completion-toggle)
      (ollama-buddy-completion-toggle)
    (message "Completion mode requires ollama-buddy-completion: (require 'ollama-buddy-completion)")))

(defun ollama-buddy-transient--tools-toggle ()
  "Toggle tool calling if ollama-buddy-tools is loaded, else prompt to load it."
  (interactive)
  (if (fboundp 'ollama-buddy-tools-toggle)
      (ollama-buddy-tools-toggle)
    (message "Tool calling requires ollama-buddy-tools: (require 'ollama-buddy-tools)")))

(defun ollama-buddy-transient--tools-info ()
  "Show tool info if ollama-buddy-tools is loaded, else prompt to load it."
  (interactive)
  (if (fboundp 'ollama-buddy-tools-info)
      (ollama-buddy-tools-info)
    (message "Tool calling requires ollama-buddy-tools: (require 'ollama-buddy-tools)")))

(defun ollama-buddy-transient--tools-auto-execute ()
  "Toggle tool auto-execute if ollama-buddy-tools is loaded."
  (interactive)
  (if (fboundp 'ollama-buddy-tools-toggle-auto-execute)
      (ollama-buddy-tools-toggle-auto-execute)
    (message "Tool calling requires ollama-buddy-tools: (require 'ollama-buddy-tools)")))

(defun ollama-buddy-transient--tools-unguarded ()
  "Toggle unguarded tool mode if ollama-buddy-tools is loaded."
  (interactive)
  (if (fboundp 'ollama-buddy-tools-toggle-unguarded)
      (ollama-buddy-tools-toggle-unguarded)
    (message "Tool calling requires ollama-buddy-tools: (require 'ollama-buddy-tools)")))

(declare-function ollama-buddy-rag-index-or-update-directory "ollama-buddy-rag")
(declare-function ollama-buddy-rag-search "ollama-buddy-rag")
(declare-function ollama-buddy-rag-attach "ollama-buddy-rag")
(declare-function ollama-buddy-rag-list-indexes "ollama-buddy-rag")
(declare-function ollama-buddy-rag-delete-index "ollama-buddy-rag")
(declare-function ollama-buddy-rag-pause "ollama-buddy-rag")
(declare-function ollama-buddy-rag-resume "ollama-buddy-rag")
(declare-function ollama-buddy-rag-clear-attached "ollama-buddy-rag")
(declare-function ollama-buddy-rag-count "ollama-buddy-rag")

(transient-define-prefix ollama-buddy-transient-settings-menu ()
  "Display and application settings for Ollama Buddy."
  [["Display"
    ("d" "Debug mode" ollama-buddy-toggle-debug-mode)
    ("#" "Token statistics" ollama-buddy-display-token-stats)
    ("m" "Markdown conversion" ollama-buddy-toggle-markdown-conversion)
    (">" "History indicator" ollama-buddy-toggle-show-history-indicator)
    ("F" "Parameters in header" ollama-buddy-toggle-params-in-header)]

   ["Behaviour"
    ("s" "Streaming" ollama-buddy-toggle-streaming)
    ("g" "Auto-scroll" ollama-buddy-toggle-auto-scroll)
    ("e" "Communication backend" ollama-buddy-switch-communication-backend)
    ("!" "Airplane mode" ollama-buddy-toggle-airplane-mode)]

   ["Model"
    ("v" "Keep alive" ollama-buddy-set-keepalive)
    ("b" "Benchmark models" ollama-buddy-benchmark-models)]])

(transient-define-prefix ollama-buddy-transient-model-menu ()
  "Model selection, inspection, and thinking controls."
  [:description
   (lambda ()
     (format "Model: %s"
             (or (bound-and-true-p ollama-buddy--current-model)
                 (bound-and-true-p ollama-buddy-default-model)
                 "none")))]
  [["Selection"
    ("m" "Switch model" ollama-buddy--swap-model)
    ("M" "Manage models" ollama-buddy-manage-models)
    ("L" "Recommended models" ollama-buddy-recommended-models)
    ("l" "Pull or update model" ollama-buddy-pull-model)]

   ["Inspect"
    ("i" "Model information" ollama-buddy-show-raw-model-info)
    ("U" "Multishot prompt" ollama-buddy--multishot-prompt)
    ("u" "Unload all models" ollama-buddy-unload-all-models)
    ("v" "Keep alive" ollama-buddy-set-keepalive)]

   ["Thinking"
    ("T" "Toggle thinking" ollama-buddy-toggle-thinking)
    ("V" "Thinking level" ollama-buddy-set-thinking-level)]])

(transient-define-prefix ollama-buddy-transient-prompts-menu ()
  "System prompts, user prompts, roles, and tone controls."
  [["System Prompt"
    ("s" "System prompt menu" ollama-buddy-transient-system-prompts-menu)
    ("i" "Show current" ollama-buddy-show-system-prompt-info)
    ("r" "Reset current" ollama-buddy-reset-system-prompt)
    ("<" "Toggle global prompt" ollama-buddy-toggle-global-system-prompt)]

   ["Prompt Library"
    ("u" "User prompts" ollama-buddy-transient-user-prompts-menu)
    ("~" "Set tone" ollama-buddy-set-tone)]

   ["Roles"
    ("R" "Roles menu" ollama-buddy-transient-roles-management-menu)
    ("b" "Dynamic role menu" ollama-buddy-role-transient-menu)]])

(transient-define-prefix ollama-buddy-transient-context-menu ()
  "Attachments, RAG, web search, project, and context display."
  [["Attach Context"
    ("a" "Attachments" ollama-buddy-transient-attachment-menu)
    ("r" "RAG" ollama-buddy-transient-rag-menu
     :if (lambda () (featurep 'ollama-buddy-rag)))
    ("w" "Web search" ollama-buddy-transient-web-search-menu
     :if (lambda () (featurep 'ollama-buddy-web-search)))
    ("p" "Project" ollama-buddy-transient-project-menu
     :if (lambda () (and (featurep 'ollama-buddy-project)
                         (ollama-buddy-project-current-root))))]

   ["Manage Context"
    ("l" "Show attachments" ollama-buddy-show-attachments)
    ("0" "Clear attachments" ollama-buddy-clear-attachments)
    ("n" "Annotate last response" ollama-buddy-annotate-apply-last-response
     :if (lambda () (featurep 'ollama-buddy-annotate)))]

   ["Display"
    ("i" "Context information" ollama-buddy-show-context-info)
    ("$" "Set context size" ollama-buddy-set-model-context-size)
    ("%" "Toggle percentage" ollama-buddy-toggle-context-percentage)
    ("&" "Toggle display type" ollama-buddy-toggle-context-display-type)]])

(transient-define-prefix ollama-buddy-transient-history-menu ()
  "Conversation history and session management."
  [["History"
    ("t" "Toggle history" ollama-buddy-toggle-history)
    ("x" "Clear history" ollama-buddy-clear-history)
    ("e" "Edit history" ollama-buddy-history-edit-model)
    ("m" "Max history length" ollama-buddy-set-max-history-length)]

   ["Browse Prompts"
    ("p" "Previous prompt" ollama-buddy-previous-history)
    ("n" "Next prompt" ollama-buddy-next-history)
    ("s" "Search prompts" ollama-buddy-history-search)]

   ["Sessions"
    ("N" "New session" ollama-buddy-sessions-new)
    ("f" "Load session" ollama-buddy-sessions-load)
    ("S" "Save session" ollama-buddy-sessions-save)
    ("r" "Rename session" ollama-buddy-sessions-rename)
    ("d" "Sessions directory" ollama-buddy-sessions-directory)]])

(transient-define-prefix ollama-buddy-transient-tools-menu ()
  "Tool calling, in-buffer replacement, and completion settings."
  [:description
   (lambda ()
     (format "Tools: %s   Completion: %s"
             (if (and (featurep 'ollama-buddy-tools)
                      (bound-and-true-p ollama-buddy-tools-enabled))
                 "on" "off")
             (if (and (featurep 'ollama-buddy-completion)
                      (bound-and-true-p ollama-buddy-completion-mode))
                 "on" "off")))]
  [["Tool Calling"
    ("t" "Toggle tools" ollama-buddy-transient--tools-toggle)
    ("e" "Auto-execute tools" ollama-buddy-transient--tools-auto-execute)
    ("u" "Unguarded tool mode" ollama-buddy-transient--tools-unguarded)
    ("l" "List registered tools" ollama-buddy-transient--tools-info)]

   ["Editing"
    ("i" "In-buffer replace" ollama-buddy-toggle-in-buffer-replace)
    ("c" "Completion mode" ollama-buddy-transient--completion-toggle)]])

(transient-define-prefix ollama-buddy-transient-system-prompts-menu ()
  "System prompts menu for Ollama Buddy."
  ["System Prompts"
   ("u" "User Defined" ollama-buddy-transient-user-prompts-menu
    :if (lambda () (featurep 'ollama-buddy-user-prompts)))
   ("s" "Show Current" ollama-buddy-show-system-prompt-info)
   ("r" "Reset Current" ollama-buddy-reset-system-prompt)])

(transient-define-prefix ollama-buddy-transient-roles-management-menu ()
  "Role management menu for Ollama Buddy."
  ["Roles"
   ("R" "Switch role" ollama-buddy-roles-switch-role)
   ("D" "Open roles directory" ollama-buddy-roles-open-directory)
   ("b" "Dynamic role menu" ollama-buddy-role-transient-menu)])

(transient-define-prefix ollama-buddy-transient-project-menu ()
  "Project menu for Ollama Buddy."
  ["Project"
   ("p" "Attach File" ollama-buddy-project-attach-file)
   ("c" "Attach Context" ollama-buddy-project-attach-context)
   ("d" "Switch Directory" ollama-buddy-project-switch-directory)])

;;;###autoload
(transient-define-prefix ollama-buddy-transient-menu ()
  "Ollama Buddy dashboard."
  :info-manual "(ollama-buddy)Top"
  [:description
   (lambda ()
     (format "Model: %s   Streaming: %s   Tools: %s"
             (or (bound-and-true-p ollama-buddy--current-model)
                 (bound-and-true-p ollama-buddy-default-model)
                 "none")
             (if (bound-and-true-p ollama-buddy-streaming-enabled) "on" "off")
             (if (and (featurep 'ollama-buddy-tools)
                      (bound-and-true-p ollama-buddy-tools-enabled))
                 "on" "off")))
   ["Chat"
    ("o" "Open chat" ollama-buddy--open-chat)
    ("j" "Jump to prompt" ollama-buddy-jump-to-prompt)
    ("u" "Rewind" (lambda () (interactive) (ollama-buddy-rewind t)))
    ("K" "Exit" ollama-buddy-exit)
    ("l" "Launch agent" ollama-buddy-launch-external
     :if (lambda () (ollama-buddy--detect-available-agents)))]

   ["Menus"
    ("m" "Model" ollama-buddy-transient-model-menu)
    ("p" "Prompts" ollama-buddy-transient-prompts-menu)
    ("c" "Context" ollama-buddy-transient-context-menu)
    ("h" "History & sessions" ollama-buddy-transient-history-menu)
    ("t" "Tools" ollama-buddy-transient-tools-menu)
    ("P" "Parameters" ollama-buddy-transient-parameter-menu)
    ("s" "Settings" ollama-buddy-transient-settings-menu)
    ("A" "Authentication" ollama-buddy-transient-auth-menu)]

   ["Help"
    ("H" "Help / menu assistant" ollama-buddy--menu-help-assistant)
    ("i" "Info manual" ollama-buddy-open-info)
    ("I" "Install extras" ollama-buddy-install-extras
     :if (lambda () (ollama-buddy--extras-missing-p)))]])

(transient-define-prefix ollama-buddy-transient-profile-menu ()
  "Parameter profiles menu for Ollama Buddy."
  ["Parameter Profiles"
   [:description
    (lambda ()
      (format "Current modified parameters: %s"
              (mapconcat #'symbol-name ollama-buddy-params-modified ", ")))]
   
   ["Available Profiles"
    ("d" "Default" (lambda () (interactive)
                     (ollama-buddy-apply-param-profile "Default")
                     (message "Applied Default profile")))
    ("c" "Creative" (lambda () (interactive)
                      (ollama-buddy-apply-param-profile "Creative")
                      (message "Applied Creative profile")))
    ("p" "Precise" (lambda () (interactive)
                     (ollama-buddy-apply-param-profile "Precise")
                     (message "Applied Precise profile")))]
   
   ]
  (interactive)
  (transient-setup 'ollama-buddy-transient-profile-menu))

(transient-define-prefix ollama-buddy-transient-parameter-menu ()
  "Parameter menu for Ollama Buddy."
  ["Parameters"
   ["Generation"
    ("t" "Temperature" (lambda () (interactive) (ollama-buddy-params-edit 'temperature)))
    ("k" "Top K" (lambda () (interactive) (ollama-buddy-params-edit 'top_k)))
    ("p" "Top P" (lambda () (interactive) (ollama-buddy-params-edit 'top_p)))
    ("m" "Min P" (lambda () (interactive) (ollama-buddy-params-edit 'min_p)))
    ("y" "Typical P" (lambda () (interactive) (ollama-buddy-params-edit 'typical_p)))
    ("r" "Repeat Penalty" (lambda () (interactive) (ollama-buddy-params-edit 'repeat_penalty)))]
   
   ["More Generation"
    ("f" "Frequency Penalty" (lambda () (interactive) (ollama-buddy-params-edit 'frequency_penalty)))
    ("s" "Presence Penalty" (lambda () (interactive) (ollama-buddy-params-edit 'presence_penalty)))
    ("n" "Repeat Last N" (lambda () (interactive) (ollama-buddy-params-edit 'repeat_last_n)))
    ("x" "Stop Sequences" (lambda () (interactive) (ollama-buddy-params-edit 'stop)))
    ("w" "Penalize Newline" (lambda () (interactive) (ollama-buddy-params-edit 'penalize_newline)))]
   
   ["Mirostat"
    ("M" "Mirostat Mode" (lambda () (interactive) (ollama-buddy-params-edit 'mirostat)))
    ("T" "Mirostat Tau" (lambda () (interactive) (ollama-buddy-params-edit 'mirostat_tau)))
    ("E" "Mirostat Eta" (lambda () (interactive) (ollama-buddy-params-edit 'mirostat_eta)))]
   
   ["Resource"
    ("c" "Num Ctx" (lambda () (interactive) (ollama-buddy-params-edit 'num_ctx)))
    ("b" "Num Batch" (lambda () (interactive) (ollama-buddy-params-edit 'num_batch)))
    ("g" "Num GPU" (lambda () (interactive) (ollama-buddy-params-edit 'num_gpu)))
    ("G" "Main GPU" (lambda () (interactive) (ollama-buddy-params-edit 'main_gpu)))
    ("K" "Num Keep" (lambda () (interactive) (ollama-buddy-params-edit 'num_keep)))]
   ]
  
  [["More Resource"
    ("P" "Num Predict" (lambda () (interactive) (ollama-buddy-params-edit 'num_predict)))
    ("S" "Seed" (lambda () (interactive) (ollama-buddy-params-edit 'seed)))
    ("N" "NUMA" (lambda () (interactive) (ollama-buddy-params-edit 'numa)))
    ("V" "Low VRAM" (lambda () (interactive) (ollama-buddy-params-edit 'low_vram)))
    ("o" "Vocab Only" (lambda () (interactive) (ollama-buddy-params-edit 'vocab_only)))]
   
   ["Memory"
    ("U" "Use MMAP" (lambda () (interactive) (ollama-buddy-params-edit 'use_mmap)))
    ("L" "Use MLOCK" (lambda () (interactive) (ollama-buddy-params-edit 'use_mlock)))
    ("C" "Num Thread" (lambda () (interactive) (ollama-buddy-params-edit 'num_thread)))]

   ["Profiles"
    ("d" "Default Profile" (lambda () (interactive)
                             (ollama-buddy-apply-param-profile "Default")
                             (message "Applied Default profile")))
    ("a" "Creative Profile" (lambda () (interactive)
                              (ollama-buddy-apply-param-profile "Creative")
                              (message "Applied Creative profile")))
    ("e" "Precise Profile" (lambda () (interactive)
                             (ollama-buddy-apply-param-profile "Precise")
                             (message "Applied Precise profile")))
]
   
   ["Actions"
    ("l" "Display All" ollama-buddy-params-display)
    ("0" "Reset All" ollama-buddy-params-reset)
    ("h" "Help" ollama-buddy-params-help)
    ("F" "Toggle Display in Header" ollama-buddy-toggle-params-in-header)]
   ])

(defun ollama-buddy--auth-cloud-description ()
  "Return description for Ollama Cloud auth with status indicator."
  (format "Ollama Cloud %s" (ollama-buddy--cloud-auth-status-indicator)))

(defun ollama-buddy--auth-copilot-description ()
  "Return description for GitHub Copilot auth with status indicator."
  (format "GitHub Copilot %s"
          (if (ollama-buddy--copilot-auth-status-p) "[✓]" "[✗]")))

(transient-define-prefix ollama-buddy-transient-auth-menu ()
  "Authentication menu for browser-based providers."
  [:description
   (lambda () (concat "Authentication - "
                      (or (ollama-buddy--format-auth-status) "No providers")))
   ["Ollama Cloud"
    ("c" "Sign In" ollama-buddy-cloud-signin)
    ("x" "Sign Out" ollama-buddy-cloud-signout)
    ("s" "Status" ollama-buddy-cloud-status)
    ("u" "Usage Report" ollama-buddy-cloud-show-usage)
    ("y" "Sync Models" ollama-buddy-cloud-sync-models)]
   [:if (lambda () (featurep 'ollama-buddy-copilot))
        "GitHub Copilot"
        ("p" "Login" ollama-buddy-copilot-login)
        ("l" "Logout" ollama-buddy-copilot-logout)
        ("t" "Status" ollama-buddy-copilot-status)]
   ])

(transient-define-prefix ollama-buddy-transient-attachment-menu ()
  "File attachment menu."
  ["File Attachments"
   ("j" "Attach file" ollama-buddy-attach-file)
   ("l" "Show attachments" ollama-buddy-show-attachments)
   ("d" "Detach file" ollama-buddy-detach-file)
   ("0" "Clear all attachments" ollama-buddy-clear-attachments)])

(defun ollama-buddy--web-search-status ()
  "Return web search status for transient display."
  (if (and (featurep 'ollama-buddy-web-search)
           (fboundp 'ollama-buddy-web-search-count))
      (let ((count (ollama-buddy-web-search-count)))
        (if (> count 0)
            (format "♁ %d attached" count)
          "No searches attached"))
    "Module not loaded"))

(transient-define-prefix ollama-buddy-transient-web-search-menu ()
  "Web search menu for Ollama Buddy."
  [:description
   (lambda () (concat "Web Search - " (ollama-buddy--web-search-status)))
   ["Search"
    ("s" "Search & Display" ollama-buddy-web-search)
    ("j" "Search & Attach" ollama-buddy-web-search-attach)]
   ["Manage"
    ("l" "Show Attachments" ollama-buddy-show-attachments)
    ("0" "Clear All" ollama-buddy-clear-attachments)]
   ["Info"
    :description
    (lambda ()
      "Use @search(query) inline in prompts for automatic search")]
   ])

(defun ollama-buddy--rag-status ()
  "Return RAG status string for transient menu."
  (let ((count (ollama-buddy-rag-count)))
    (if (> count 0)
        (format "%d attached" count)
      "No context attached")))

(transient-define-prefix ollama-buddy-transient-rag-menu ()
  "RAG (Retrieval-Augmented Generation) menu for Ollama Buddy."
  [:description
   (lambda () (concat "RAG - " (ollama-buddy--rag-status)))
   ["Index"
    ("i" "Index/Update Directory" ollama-buddy-rag-index-or-update-directory)
    ("w" "List Indexes" ollama-buddy-rag-list-indexes)
    ("d" "Delete Index" ollama-buddy-rag-delete-index)
    ("c" "Pause/Cancel" ollama-buddy-rag-pause)
    ("r" "Resume Paused" ollama-buddy-rag-resume)]
   ["Search"
    ("s" "Search & Display" ollama-buddy-rag-search)
    ("a" "Search & Attach" ollama-buddy-rag-attach)]
   ["Context"
    ("l" "Show Attachments" ollama-buddy-show-attachments)
    ("0" "Clear RAG Context" ollama-buddy-rag-clear-attached)]])

(transient-define-prefix ollama-buddy-transient-user-prompts-menu ()
  "Transient menu for user system prompts."
  ["User System Prompts"
   [("S" "Save Current" ollama-buddy-user-prompts-save)
    ("j" "Set as System Prompt" ollama-buddy-user-prompts-load)
    ("N" "Create New" ollama-buddy-user-prompts-create-new)
    ("l" "List All Prompts" ollama-buddy-user-prompts-list)]
   [("e" "Edit Prompt" ollama-buddy-user-prompts-edit)
    ("s" "Set with Current Prompt" ollama-buddy-set-system-prompt)
    ("d" "Delete Prompt" ollama-buddy-user-prompts-delete)
    ("r" "Reset Prompt" ollama-buddy-reset-system-prompt)]])

;;;###autoload
(defun ollama-buddy-transient-menu-wrapper ()
  "Wrapper function for safely loading the Ollama Buddy transient menu.
This ensures all required functions are loaded before displaying the menu."
  (interactive)
  ;; Make sure the main package is loaded
  (require 'ollama-buddy)
  ;; Now call the transient menu
  (call-interactively 'ollama-buddy-transient-menu))

(defun ollama-buddy--role-menu-ensure-command (cmd-def)
  "Create or update an interactive command for CMD-DEF.
CMD-DEF is a single entry from `ollama-buddy-command-definitions':
  (NAME :key ?x :description \"...\" :action FN ...)
Returns the interned command symbol."
  (let* ((name (car cmd-def))
         (plist (cdr cmd-def))
         (action (plist-get plist :action))
         (sym (intern (format "ollama-buddy-role-cmd--%s" name))))
    (defalias sym
      (if (and (symbolp action) (commandp action))
          action
        (lambda ()
          (interactive)
          (funcall action))))
    (put sym 'function-documentation
         (or (plist-get plist :description) (symbol-name name)))
    sym))

(defvar ollama-buddy--role-menu-cache nil
  "Cached transient group vectors for the role menu.")

(defvar ollama-buddy--role-menu-cache-key nil
  "The `ollama-buddy-command-definitions' value when the cache was built.")

(defun ollama-buddy--role-menu-build-groups ()
  "Build transient group vectors from `ollama-buddy-command-definitions'.
Uses a cached result when command definitions have not changed."
  (if (and ollama-buddy--role-menu-cache
           (eq ollama-buddy--role-menu-cache-key
               ollama-buddy-command-definitions))
      ollama-buddy--role-menu-cache
    (let ((groups (make-hash-table :test 'equal))
          (group-order nil)
          (seen-keys (make-hash-table :test 'equal)))
      (dolist (cmd-def ollama-buddy-command-definitions)
        (let* ((name (car cmd-def))
               (plist (cdr cmd-def))
               (key (plist-get plist :key))
               (key-str (when key (char-to-string key))))
          ;; Skip quit and entries without keys, deduplicate keys
          (when (and key-str
                     (not (eq name 'quit))
                     (not (gethash key-str seen-keys)))
            (puthash key-str t seen-keys)
            (let* ((group-name (or (plist-get plist :group) "Commands"))
                   (desc (or (plist-get plist :description) (symbol-name name)))
                   (model (plist-get plist :model))
                   (in-buf (eq (plist-get plist :destination) 'in-buffer))
                   (full-desc (concat desc
                                      (if model (format " [%s]" model) "")
                                      (if in-buf " ✎" "")))
                   (sym (ollama-buddy--role-menu-ensure-command cmd-def))
                   (spec (list key-str full-desc sym)))
              (unless (gethash group-name groups)
                (push group-name group-order))
              (puthash group-name
                       (append (gethash group-name groups) (list spec))
                       groups)))))
      (setq ollama-buddy--role-menu-cache-key ollama-buddy-command-definitions
            ollama-buddy--role-menu-cache
            (mapcar (lambda (gname)
                      (apply #'vector gname (gethash gname groups)))
                    (nreverse group-order))))))

(defun ollama-buddy--selection-status ()
  "Return a string describing the current selection and active mode indicators."
  (let ((selection (if (use-region-p)
                       (let* ((beg (region-beginning))
                              (end (region-end))
                              (chars (- end beg))
                              (lines (count-lines beg end)))
                         (format "Selection: %d chars, %d lines" chars lines))
                     "No selection"))
        (in-buffer (if (bound-and-true-p ollama-buddy-in-buffer-replace)
                       " ✎ In-Buffer" "")))
    (concat selection in-buffer)))

;;;###autoload
(defun ollama-buddy-role-transient-menu ()
  "Dynamic role-specific command menu.
Rebuilds the transient prefix each invocation to reflect the
current role's `ollama-buddy-command-definitions'."
  (interactive)
  (require 'ollama-buddy)
  (let* ((group-vectors (ollama-buddy--role-menu-build-groups))
         (selection-status (ollama-buddy--selection-status))
         (toggle-label (if (bound-and-true-p ollama-buddy-in-buffer-replace)
                           "In-Buffer Replace [ON]  ✎"
                         "In-Buffer Replace [OFF]")))
    (eval
     `(transient-define-prefix ollama-buddy--role-transient-menu-impl ()
        "Dynamic role-specific command menu."
        [:description
         (lambda () ,selection-status)
         ,@group-vectors]
        [("W" ,toggle-label ollama-buddy-toggle-in-buffer-replace)]))
    (transient-setup 'ollama-buddy--role-transient-menu-impl)))

(provide 'ollama-buddy-transient)
;;; ollama-buddy-transient.el ends here
