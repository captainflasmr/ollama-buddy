;;; ollama-buddy-copilot.el --- GitHub Copilot Chat integration for ollama-buddy -*- lexical-binding: t; -*-

;; Author: James Dyer <captainflasmr@gmail.com>
;; Keywords: applications, tools, convenience
;; URL: https://github.com/captainflasmr/ollama-buddy

;;; Commentary:
;;
;; This extension provides GitHub Copilot Chat integration for the ollama-buddy package.
;; It allows users to interact with GitHub Copilot models using the same interface
;; as ollama-buddy, providing seamless switching between local Ollama models and
;; cloud-based GitHub Copilot models.
;;
;; Requirements:
;; - Active GitHub Copilot subscription
;;
;; Setup:
;; 1. Run M-x ollama-buddy-copilot-login
;; 2. Follow the prompts to authenticate with GitHub
;; 3. Your OAuth token will be saved for future sessions
;;
;; Usage:
;; (require 'ollama-buddy-copilot)
;; Models will appear with the "p:" prefix (e.g., p:gpt-4o)

;;; Code:

(require 'json)
(require 'url)
(require 'cl-lib)
(require 'ollama-buddy-core)
(require 'ollama-buddy-remote)
(require 'ollama-buddy-provider)

(defgroup ollama-buddy-copilot nil
  "GitHub Copilot Chat integration for Ollama Buddy."
  :group 'ollama-buddy
  :prefix "ollama-buddy-copilot-")

(defun ollama-buddy-copilot--custom-set (symbol value)
  "Set SYMBOL to VALUE and refresh the registered Copilot provider."
  (set-default symbol value)
  (when (fboundp 'ollama-buddy-copilot--register-provider)
    (ollama-buddy-copilot--register-provider)))

(defcustom ollama-buddy-copilot-marker-prefix "p:"
  "Prefix to indicate that a model is from GitHub Copilot rather than Ollama."
  :type 'string
  :group 'ollama-buddy-copilot)

(defcustom ollama-buddy-copilot-token-file
  (expand-file-name "ollama-buddy-copilot-token.json" user-emacs-directory)
  "File to store the GitHub OAuth token for Copilot."
  :type 'file
  :group 'ollama-buddy-copilot)

;; GitHub OAuth App Client ID for Copilot (VS Code's client ID)
(defconst ollama-buddy-copilot--client-id "Iv1.b507a08c87ecfe98"
  "GitHub OAuth App Client ID for Copilot authentication.")

(defcustom ollama-buddy-copilot-default-model "gpt-4o"
  "Default GitHub Copilot model to use."
  :type 'string
  :set #'ollama-buddy-copilot--custom-set
  :group 'ollama-buddy-copilot)

(defcustom ollama-buddy-copilot-api-endpoint "https://api.githubcopilot.com/chat/completions"
  "Endpoint for GitHub Copilot chat completions API."
  :type 'string
  :set #'ollama-buddy-copilot--custom-set
  :group 'ollama-buddy-copilot)

(defcustom ollama-buddy-copilot-available-models
  '(;; OpenAI models
    "gpt-4.1"
    "gpt-4o"
    "gpt-5"
    "gpt-5-mini"
    ;; Anthropic models
    "claude-sonnet-4"
    "claude-sonnet-4.5"
    "claude-haiku-4.5"
    "claude-opus-4.1"
    "claude-opus-4.5"
    ;; Google models
    "gemini-2.5-pro"
    "gemini-3-flash"
    "gemini-3-pro"
    ;; xAI models
    "grok-code-fast-1")
  "List of available Copilot models.
These are the models available through GitHub Copilot Chat.
Model availability depends on your Copilot subscription plan."
  :type '(repeat string)
  :set #'ollama-buddy-copilot--custom-set
  :group 'ollama-buddy-copilot)

(defcustom ollama-buddy-copilot-temperature 0.7
  "Temperature setting for Copilot requests (0.0-2.0).
Lower values make the output more deterministic, higher values more creative."
  :type 'float
  :set #'ollama-buddy-copilot--custom-set
  :group 'ollama-buddy-copilot)

(defcustom ollama-buddy-copilot-max-tokens nil
  "Maximum number of tokens to generate in the response.
Use nil for API default behavior (adaptive)."
  :type '(choice integer (const nil))
  :set #'ollama-buddy-copilot--custom-set
  :group 'ollama-buddy-copilot)

;; Internal variables

(defvar ollama-buddy-copilot--current-token-count 0
  "Counter for tokens in the current Copilot response.")

(defvar ollama-buddy-copilot--oauth-token nil
  "Cached GitHub OAuth token for Copilot.")

(defvar ollama-buddy-copilot--access-token nil
  "Cached Copilot access token obtained from OAuth token.")

(defvar ollama-buddy-copilot--token-expiry nil
  "Expiry time for the cached Copilot access token.")

(defvar ollama-buddy-copilot--device-code nil
  "Device code for pending authentication.")

(defvar ollama-buddy-copilot--poll-timer nil
  "Timer for polling during device flow authentication.")

(defvar ollama-buddy-copilot--token-refresh-timer nil
  "Timer for proactively refreshing the Copilot access token.")

(defvar ollama-buddy-copilot--token-refresh-buffer nil
  "URL response buffer for an in-flight access-token refresh.")

;;; Token persistence functions
;; ============================================================================

(defun ollama-buddy-copilot--save-token-data ()
  "Persist OAuth token, access token, and expiry to disk."
  (let ((data (json-encode
               `((oauth_token . ,ollama-buddy-copilot--oauth-token)
                 (access_token . ,ollama-buddy-copilot--access-token)
                 (expires_at
                  . ,(when ollama-buddy-copilot--token-expiry
                       (float-time ollama-buddy-copilot--token-expiry))))))
        (saved-modes (default-file-modes)))
    (unwind-protect
        (progn
          (set-default-file-modes #o600)
          (with-temp-file ollama-buddy-copilot-token-file
            (insert data))
          (set-file-modes ollama-buddy-copilot-token-file #o600))
      (set-default-file-modes saved-modes))))

(defun ollama-buddy-copilot--save-oauth-token (token)
  "Save OAuth TOKEN and the current access-token cache."
  (setq ollama-buddy-copilot--oauth-token token)
  (ollama-buddy-copilot--save-token-data))

(defun ollama-buddy-copilot--load-oauth-token ()
  "Load OAuth and access tokens from disk, returning the OAuth token.
The cached access token is used only while it is unexpired."
  (when (file-exists-p ollama-buddy-copilot-token-file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents ollama-buddy-copilot-token-file)
          (let* ((json-object-type 'alist)
                 (json-key-type 'symbol)
                 (data (json-read))
                 (expiry (alist-get 'expires_at data)))
            (setq ollama-buddy-copilot--oauth-token
                  (alist-get 'oauth_token data)
                  ollama-buddy-copilot--access-token
                  (alist-get 'access_token data)
                  ollama-buddy-copilot--token-expiry
                  (when expiry (seconds-to-time expiry)))
            (unless (ollama-buddy-copilot--token-valid-p 0)
              (setq ollama-buddy-copilot--access-token nil
                    ollama-buddy-copilot--token-expiry nil))
            ollama-buddy-copilot--oauth-token))
      (error nil))))

(defun ollama-buddy-copilot--ensure-oauth-token ()
  "Ensure we have an OAuth token, loading from file if needed."
  (unless ollama-buddy-copilot--oauth-token
    (ollama-buddy-copilot--load-oauth-token))
  ollama-buddy-copilot--oauth-token)

(defun ollama-buddy-copilot--token-valid-p (&optional margin)
  "Return non-nil when the access token is valid for MARGIN seconds."
  (and ollama-buddy-copilot--access-token
       ollama-buddy-copilot--token-expiry
       (time-less-p (time-add (current-time) (or margin 0))
                    ollama-buddy-copilot--token-expiry)))

(defun ollama-buddy-copilot--schedule-token-refresh ()
  "Schedule a background access-token refresh before expiry."
  (when ollama-buddy-copilot--token-refresh-timer
    (cancel-timer ollama-buddy-copilot--token-refresh-timer)
    (setq ollama-buddy-copilot--token-refresh-timer nil))
  (when ollama-buddy-copilot--token-expiry
    (let ((seconds (- (float-time ollama-buddy-copilot--token-expiry)
                      (float-time)
                      120)))
      (when (> seconds 0)
        (setq ollama-buddy-copilot--token-refresh-timer
              (run-at-time seconds nil
                           #'ollama-buddy-copilot--refresh-access-token-async))))))

(defun ollama-buddy-copilot--clear-access-token ()
  "Clear the cached access token and persist the cleared cache."
  (setq ollama-buddy-copilot--access-token nil
        ollama-buddy-copilot--token-expiry nil)
  (ollama-buddy-copilot--save-token-data))

(defun ollama-buddy-copilot--handle-access-token-response (status)
  "Handle the async Copilot access-token response for STATUS."
  (let ((buffer (current-buffer)))
    (unwind-protect
        (let ((status-code nil))
          (goto-char (point-min))
          (when (re-search-forward "^HTTP/[0-9.]+ \\([0-9]+\\)" nil t)
            (setq status-code (string-to-number (match-string 1))))
          (cond
           ((plist-get status :error)
            (ollama-buddy-copilot--clear-access-token)
            (message "Copilot token refresh failed: %s"
                     (error-message-string (plist-get status :error))))
           ((and status-code (not (and (>= status-code 200)
                                       (< status-code 300))))
            (ollama-buddy-copilot--clear-access-token)
            (when (memq status-code '(401 403))
              (setq ollama-buddy-copilot--oauth-token nil)
              (when (file-exists-p ollama-buddy-copilot-token-file)
                (ignore-errors (delete-file ollama-buddy-copilot-token-file)))
              (ollama-buddy-copilot--show-auth-error
               "GitHub Copilot authentication expired"))
            (message "Copilot token refresh failed: HTTP %s" status-code))
           (t
            (let* ((json-object-type 'alist)
                   (json-array-type 'vector)
                   (json-key-type 'symbol)
                   (response (progn
                               (goto-char (point-min))
                               (when (re-search-forward "\r?\n\r?\n" nil t)
                                 (json-read))))
                   (new-token (alist-get 'token response))
                   (expires-at (alist-get 'expires_at response)))
              (if (and (stringp new-token)
                       (not (string-empty-p new-token)))
                  (progn
                    (setq ollama-buddy-copilot--access-token new-token
                          ollama-buddy-copilot--token-expiry
                          (when expires-at (seconds-to-time expires-at)))
                    (ollama-buddy-copilot--save-token-data)
                    (ollama-buddy-copilot--schedule-token-refresh))
                (ollama-buddy-copilot--clear-access-token)
                (message "Copilot token refresh returned no access token"))))))
      (setq ollama-buddy-copilot--token-refresh-buffer nil)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun ollama-buddy-copilot--refresh-access-token-async ()
  "Refresh the Copilot access token in the background."
  (when (and ollama-buddy-copilot--token-refresh-buffer
             (buffer-live-p ollama-buddy-copilot--token-refresh-buffer))
    (user-error "Copilot token refresh already in progress"))
  (let ((oauth-token (ollama-buddy-copilot--ensure-oauth-token)))
    (unless oauth-token
      (ollama-buddy-copilot--show-auth-error
       "Not authenticated with GitHub Copilot")
      (user-error "GitHub Copilot authentication required"))
    (let ((url-request-method "GET")
          (url-request-extra-headers
           `(("Authorization" . ,(concat "token " oauth-token))
             ("Accept" . "application/json")
             ("Editor-Version" . "Emacs/29.0")
             ("Editor-Plugin-Version" . "ollama-buddy/1.0.0")
             ("User-Agent" . "ollama-buddy"))))
      (setq ollama-buddy-copilot--token-refresh-buffer
            (url-retrieve
             "https://api.github.com/copilot_internal/v2/token"
             #'ollama-buddy-copilot--handle-access-token-response
             nil t)))))

;;; Device flow authentication
;; ============================================================================

(defun ollama-buddy-copilot-login ()
  "Start GitHub device flow authentication for Copilot."
  (interactive)
  (message "Starting GitHub Copilot authentication...")
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          '(("Accept" . "application/json")
            ("Content-Type" . "application/json")))
         (url-request-data
          (json-encode `((client_id . ,ollama-buddy-copilot--client-id)
                         (scope . "read:user")))))
    (url-retrieve
     "https://github.com/login/device/code"
     #'ollama-buddy-copilot--handle-device-code-response)))

(defun ollama-buddy-copilot--parse-response ()
  "Parse the HTTP response body, handling both JSON and form-urlencoded formats."
  (goto-char (point-min))
  ;; Skip past HTTP headers (look for blank line)
  (when (re-search-forward "^\r?\n" nil t)
    (let ((body (string-trim (buffer-substring-no-properties (point) (point-max)))))
      ;; Check if it's JSON (starts with {) or form-urlencoded
      (if (string-match-p "^{" body)
          ;; JSON response
          (let ((json-object-type 'alist)
                (json-key-type 'symbol))
            (json-read-from-string body))
        ;; Form-urlencoded response (parse key=value&key2=value2)
        (let ((pairs (split-string body "&"))
              (result nil))
          (dolist (pair pairs)
            (let ((trimmed (string-trim pair)))
              (when (string-match "\\([^=]+\\)=\\(.*\\)" trimmed)
                (push (cons (intern (match-string 1 trimmed))
                            (url-unhex-string (match-string 2 trimmed)))
                      result))))
          result)))))

(defun ollama-buddy-copilot--handle-device-code-response (status)
  "Handle the device code response from GitHub.
STATUS is the URL retrieval status."
  (let ((url-buf (current-buffer)))
    (unwind-protect
        (if (plist-get status :error)
            (message "Failed to start authentication: %s"
                     (prin1-to-string (plist-get status :error)))
          (let* ((response (ollama-buddy-copilot--parse-response))
                 (device-code (alist-get 'device_code response))
                 (user-code (alist-get 'user_code response))
                 (verification-uri (alist-get 'verification_uri response))
                 (interval-raw (alist-get 'interval response))
                 (interval (if (stringp interval-raw)
                               (string-to-number interval-raw)
                             (or interval-raw 5))))

            (setq ollama-buddy-copilot--device-code device-code)

            ;; Show instructions to user
            (message "GitHub Copilot Authentication")
            (let ((buf (get-buffer-create "*Copilot Auth*")))
              (with-current-buffer buf
                (erase-buffer)
                (insert "GitHub Copilot Authentication\n")
                (insert "==============================\n\n")
                (insert (format "1. Open: %s\n" verification-uri))
                (insert (format "2. Enter code: %s\n\n" user-code))
                (insert "Waiting for authentication...\n")
                (insert "(This buffer will close automatically when done)"))
              (pop-to-buffer buf))

            ;; Copy code to clipboard
            (kill-new user-code)
            (message "Code %s copied to clipboard. Opening browser..." user-code)

            ;; Try to open browser
            (browse-url verification-uri)

            ;; Start polling for token
            (ollama-buddy-copilot--start-polling interval)))
      (when (buffer-live-p url-buf)
        (kill-buffer url-buf)))))

(defvar ollama-buddy-copilot--poll-interval 5
  "Polling interval in seconds.")

(defun ollama-buddy-copilot--start-polling (interval)
  "Start polling for OAuth token every INTERVAL seconds."
  ;; Use at least 6 seconds to avoid immediate rate limiting
  (setq ollama-buddy-copilot--poll-interval (max interval 6))
  (when ollama-buddy-copilot--poll-timer
    (cancel-timer ollama-buddy-copilot--poll-timer))
  ;; Schedule first poll
  (ollama-buddy-copilot--schedule-next-poll))

(defun ollama-buddy-copilot--schedule-next-poll ()
  "Schedule the next poll for OAuth token."
  (when ollama-buddy-copilot--device-code
    (setq ollama-buddy-copilot--poll-timer
          (run-at-time ollama-buddy-copilot--poll-interval nil
                       #'ollama-buddy-copilot--do-poll))))

(defun ollama-buddy-copilot--do-poll ()
  "Perform a poll and schedule the next one if still waiting."
  (ollama-buddy-copilot--poll-for-token))

(defun ollama-buddy-copilot--slow-down ()
  "Increase polling interval due to rate limiting."
  (setq ollama-buddy-copilot--poll-interval
        (+ ollama-buddy-copilot--poll-interval 5))
  (message "Rate limited, increasing interval to %d seconds..."
           ollama-buddy-copilot--poll-interval)
  (ollama-buddy-copilot--schedule-next-poll))

(defun ollama-buddy-copilot--poll-for-token ()
  "Poll GitHub for the OAuth access token."
  (condition-case err
      (let* ((url-request-method "POST")
             (url-request-extra-headers
              '(("Accept" . "application/json")
                ("Content-Type" . "application/json")))
             (url-request-data
              (json-encode `((client_id . ,ollama-buddy-copilot--client-id)
                             (device_code . ,ollama-buddy-copilot--device-code)
                             (grant_type . "urn:ietf:params:oauth:grant-type:device_code")))))
        (url-retrieve
         "https://github.com/login/oauth/access_token"
         #'ollama-buddy-copilot--handle-poll-response
         nil t))
    (error
     (message "Error during polling: %s" (error-message-string err)))))

(defun ollama-buddy-copilot--handle-poll-response (status)
  "Handle the polling response from GitHub.
STATUS is the URL retrieval status."
  (let ((url-buf (current-buffer)))
    (unwind-protect
        (condition-case err
            (progn
              (if (plist-get status :error)
                  (progn
                    (ollama-buddy-copilot--stop-polling)
                    (message "Authentication failed: %s"
                             (prin1-to-string (plist-get status :error))))
                (let* ((response (ollama-buddy-copilot--parse-response))
                       (error-code (alist-get 'error response))
                       (error-desc (alist-get 'error_description response))
                       (access-token (alist-get 'access_token response)))

                  (cond
                   ;; Still waiting for user
                   ((equal error-code "authorization_pending")
                    (ollama-buddy-copilot--schedule-next-poll))

                   ;; Rate limited - increase interval
                   ((equal error-code "slow_down")
                    (ollama-buddy-copilot--slow-down))

                   ;; Token expired
                   ((equal error-code "expired_token")
                    (ollama-buddy-copilot--stop-polling)
                    (message "Authentication expired. Please run M-x ollama-buddy-copilot-login again."))

                   ;; User denied access
                   ((equal error-code "access_denied")
                    (ollama-buddy-copilot--stop-polling)
                    (message "Authentication denied by user."))

                   ;; Got the token!
                   (access-token
                    (ollama-buddy-copilot--stop-polling)
                    (setq ollama-buddy-copilot--oauth-token access-token
                          ollama-buddy-copilot--access-token nil
                          ollama-buddy-copilot--token-expiry nil)
                    (ollama-buddy-copilot--save-oauth-token access-token)
                    (when (get-buffer "*Copilot Auth*")
                      (kill-buffer "*Copilot Auth*"))
                    (message "GitHub Copilot authentication successful! Token saved.")
                    (condition-case nil
                        (ollama-buddy-copilot--refresh-access-token-async)
                      (error nil)))

                   ;; Unknown error
                   (error-code
                    (ollama-buddy-copilot--stop-polling)
                    (message "Authentication error: %s - %s" error-code (or error-desc "")))

                   ;; No token and no error - unexpected response
                   (t
                    (ollama-buddy-copilot--stop-polling)
                    (message "Unexpected response from GitHub: %S" response))))))
          (error
           (message "Error in poll response handler: %s" (error-message-string err))))
      (when (buffer-live-p url-buf)
        (kill-buffer url-buf)))))

(defun ollama-buddy-copilot--stop-polling ()
  "Stop polling for OAuth token."
  (when ollama-buddy-copilot--poll-timer
    (cancel-timer ollama-buddy-copilot--poll-timer)
    (setq ollama-buddy-copilot--poll-timer nil))
  (setq ollama-buddy-copilot--device-code nil))

(defun ollama-buddy-copilot-logout ()
  "Remove saved Copilot authentication."
  (interactive)
  (setq ollama-buddy-copilot--oauth-token nil
        ollama-buddy-copilot--access-token nil
        ollama-buddy-copilot--token-expiry nil)
  (when ollama-buddy-copilot--token-refresh-timer
    (cancel-timer ollama-buddy-copilot--token-refresh-timer)
    (setq ollama-buddy-copilot--token-refresh-timer nil))
  (when (and ollama-buddy-copilot--token-refresh-buffer
             (buffer-live-p ollama-buddy-copilot--token-refresh-buffer))
    (kill-buffer ollama-buddy-copilot--token-refresh-buffer)
    (setq ollama-buddy-copilot--token-refresh-buffer nil))
  (when (file-exists-p ollama-buddy-copilot-token-file)
    (delete-file ollama-buddy-copilot-token-file))
  (message "Copilot authentication removed."))

(defun ollama-buddy-copilot-status ()
  "Check and display Copilot authentication status."
  (interactive)
  (if (ollama-buddy-copilot--ensure-oauth-token)
      (message "Copilot: Authenticated")
    (message "Copilot: Not authenticated. Run M-x ollama-buddy-copilot-login")))

;;; API interaction functions
;; ============================================================================

(defun ollama-buddy-copilot--show-auth-error (message)
  "Display auth error MESSAGE in the chat buffer with login instructions."
  (with-current-buffer (get-buffer-create ollama-buddy--chat-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (format "\n\n*Authentication Error:* %s\n\n" message))
      (insert "Please login using =C-c A= (Authentication → Copilot → Login) or =M-x ollama-buddy-copilot-login=\n")
      (insert "\n*** FAILED")
      (ollama-buddy--prepare-prompt-area)
      (ollama-buddy--update-status "Auth Required"))))

(defun ollama-buddy-copilot--get-access-token ()
  "Return a cached Copilot access token, refreshing it in the background.
This function never performs blocking network I/O.  When no valid token
is available it starts an asynchronous refresh and asks the caller to
retry shortly."
  (unless (ollama-buddy-copilot--ensure-oauth-token)
    (ollama-buddy-copilot--show-auth-error
     "Not authenticated with GitHub Copilot")
    (user-error "GitHub Copilot authentication required"))
  (cond
   ((ollama-buddy-copilot--token-valid-p 60)
    ;; Refresh proactively while the current token can still be used.
    (unless (or (ollama-buddy-copilot--token-valid-p 180)
                (and ollama-buddy-copilot--token-refresh-buffer
                     (buffer-live-p ollama-buddy-copilot--token-refresh-buffer)))
      (condition-case nil
          (ollama-buddy-copilot--refresh-access-token-async)
        (error nil)))
    ollama-buddy-copilot--access-token)
   ((and ollama-buddy-copilot--token-refresh-buffer
         (buffer-live-p ollama-buddy-copilot--token-refresh-buffer))
    (user-error "Copilot token refresh in progress; retry shortly"))
   (t
    (ollama-buddy-copilot--refresh-access-token-async)
    (user-error "Copilot token refresh started; retry shortly"))))

(defun ollama-buddy-copilot--handle-auth-error (status _body)
  "Handle a Copilot HTTP auth failure with STATUS."
  (when (memq status '(401 403))
    (ollama-buddy-copilot--clear-access-token)
    (message "Copilot authentication error; refreshing access token...")
    (condition-case nil
        (ollama-buddy-copilot--refresh-access-token-async)
      (error nil))))

(defun ollama-buddy-copilot--register-provider ()
  "Register or refresh the Copilot provider with current settings."
  (ollama-buddy-provider-create
   :name "copilot"
   :prefix ollama-buddy-copilot-marker-prefix
   :endpoint ollama-buddy-copilot-api-endpoint
   :api-key  #'ollama-buddy-copilot--get-access-token
   :api-type 'openai
   :models ollama-buddy-copilot-available-models
   :models-endpoint nil
   :default-model ollama-buddy-copilot-default-model
   :temperature ollama-buddy-copilot-temperature
   :max-tokens ollama-buddy-copilot-max-tokens
   :auth-error-fn #'ollama-buddy-copilot--handle-auth-error
   :extra-headers '(("Editor-Version" . "vscode/1.85.0")
                    ("Editor-Plugin-Version" . "copilot-chat/0.12.0")
                    ("Openai-Organization" . "github-copilot")
                    ("Openai-Intent" . "conversation-panel")
                    ("User-Agent" . "GitHubCopilotChat/0.12.0"))))

(ollama-buddy-copilot--register-provider)

;; Refresh the token in the background on load when the saved access
;; token is missing or expired.
(when (ollama-buddy-copilot--ensure-oauth-token)
  (if (ollama-buddy-copilot--token-valid-p 60)
      (ollama-buddy-copilot--schedule-token-refresh)
    (condition-case nil
        (ollama-buddy-copilot--refresh-access-token-async)
      (error nil))))

(provide 'ollama-buddy-copilot)
;;; ollama-buddy-copilot.el ends here
