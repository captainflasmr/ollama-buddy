;;; ollama-buddy-completion.el --- Inline ghost-text completions -*- lexical-binding: t; -*-

;;; Commentary:
;; Ghost-text code completions powered by Ollama's /api/generate endpoint
;; or any registered remote provider (for example `n:deepseek-v4.1-flash').
;;
;; Enable `ollama-buddy-completion-mode' in a buffer, then press C-c TAB
;; to trigger a completion.  Press TAB to accept, anything else dismisses.
;;
;; Requires `ollama-buddy-completion-model' to be set (or a model already
;; selected in the ollama-buddy chat buffer).  Provider-prefixed model
;; names are dispatched through the provider registry; plain model names
;; continue to use the local Ollama server.

;;; Code:

(require 'json)
(require 'ollama-buddy-core)

;;; Customisation

(defgroup ollama-buddy-completion nil
  "Inline ghost-text completions for ollama-buddy."
  :group 'ollama-buddy
  :prefix "ollama-buddy-completion-")

(defcustom ollama-buddy-completion-model nil
  "Model to use for completions.
nil means fall back to `ollama-buddy--current-model'.  Use a provider
prefix such as `n:' to route completions through a registered remote
provider instead of the local Ollama server."
  :type '(choice (const :tag "Use current model" nil)
                 (string :tag "Model name"))
  :group 'ollama-buddy-completion)

(defcustom ollama-buddy-completion-max-tokens 80
  "Maximum tokens to generate per completion."
  :type 'integer
  :group 'ollama-buddy-completion)

(defcustom ollama-buddy-completion-context-lines 50
  "Lines of text before point to send as the prompt prefix."
  :type 'integer
  :group 'ollama-buddy-completion)

(defcustom ollama-buddy-completion-suffix-lines 20
  "Lines of text after point to send as the suffix for fill-in-the-middle."
  :type 'integer
  :group 'ollama-buddy-completion)

;;; Face

(defface ollama-buddy-completion-face
  '((((class color) (background dark))
     :foreground "#7a9ec2" :slant italic)
    (((class color) (background light))
     :foreground "#6272a4" :slant italic)
    (t :slant italic))
  "Face for ghost-text inline completions.
Uses a distinct blue-grey so the suggestion is clearly visible regardless
of theme, without conflicting with normal text or comments."
  :group 'ollama-buddy-completion)

;;; Buffer-local state

(defvar-local ollama-buddy-completion--overlay  nil)
(defvar-local ollama-buddy-completion--process  nil)
(defvar-local ollama-buddy-completion--position nil)
(defvar-local ollama-buddy-completion--text     "")
(defvar-local ollama-buddy-completion--request-id 0
  "Identifier for the most recent completion request in this buffer.")
(defvar-local ollama-buddy-completion--remote-pending nil
  "Non-nil while a remote completion request is in flight.")

;;; Helpers

(defun ollama-buddy-completion--model ()
  "Return the model name to use, including any provider prefix."
  (or ollama-buddy-completion-model
      (and (boundp 'ollama-buddy--current-model)
           ollama-buddy--current-model)
      ""))

(defun ollama-buddy-completion--dismiss ()
  "Remove the ghost-text overlay and kill any in-progress request."
  (when (and ollama-buddy-completion--process
             (process-live-p ollama-buddy-completion--process))
    (delete-process ollama-buddy-completion--process))
  (setq ollama-buddy-completion--process nil
        ollama-buddy-completion--remote-pending nil
        ollama-buddy-completion--request-id
        (1+ ollama-buddy-completion--request-id))
  (when (overlayp ollama-buddy-completion--overlay)
    (delete-overlay ollama-buddy-completion--overlay))
  (setq ollama-buddy-completion--overlay nil
        ollama-buddy-completion--text     ""))

(defun ollama-buddy-completion--clean-text (text)
  "Strip markdown code fences and leading/trailing blank lines from TEXT."
  (let ((s text))
    ;; Remove opening fence (```lang or ```)
    (when (string-match "\\`[ \t]*```[a-z]*[ \t]*\n?" s)
      (setq s (substring s (match-end 0))))
    ;; Remove closing fence
    (when (string-match "\n?[ \t]*```[ \t]*\\'" s)
      (setq s (substring s 0 (match-beginning 0))))
    ;; Trim leading blank lines
    (when (string-match "\\`\n+" s)
      (setq s (substring s (match-end 0))))
    s))

(defun ollama-buddy-completion--show (text)
  "Display TEXT as multi-line ghost text at the trigger position.
Return non-nil when a non-empty suggestion was displayed."
  (when (and (buffer-live-p (current-buffer))
             ollama-buddy-completion--position)
    (let ((display (ollama-buddy-completion--clean-text text)))
      (when (> (length display) 0)
        (unless (overlayp ollama-buddy-completion--overlay)
          (setq ollama-buddy-completion--overlay
                (make-overlay ollama-buddy-completion--position
                              ollama-buddy-completion--position
                              (current-buffer) t t)))
        (overlay-put ollama-buddy-completion--overlay
                     'after-string
                     (propertize display 'face 'ollama-buddy-completion-face))
        t))))

;;; Response parsing

(defun ollama-buddy-completion--extract-text (raw)
  "Return (text . done) by parsing all complete JSON lines in RAW.
RAW is the full accumulated HTTP response including headers."
  (let* ((body-start (when (string-match "\r?\n\r?\n" raw)
                       (match-end 0)))
         (body       (if body-start (substring raw body-start) nil))
         (text       "")
         (done       nil))
    (when body
      (dolist (line (split-string body "\n"))
        (let ((l (string-trim line)))
          (when (string-prefix-p "{" l)
            (condition-case nil
                (let* ((json-object-type 'alist)
                       (json-key-type    'symbol)
                       (obj (json-read-from-string l)))
                  (when-let* ((e (alist-get 'error obj)))
                    (message "ollama-buddy-completion: %s" e))
                  (let ((r (alist-get 'response obj))
                        (d (alist-get 'done obj)))
                    (when (and (stringp r) (> (length r) 0))
                      (setq text (concat text r)))
                    (when (eq d t)
                      (setq done t))))
              (error nil))))))
    (cons text done)))

;;; Network process

(defun ollama-buddy-completion--filter (proc data)
  "Accumulate DATA from PROC and update the ghost-text overlay."
  (process-put proc :raw (concat (or (process-get proc :raw) "") data))
  (when (buffer-live-p (process-get proc :target-buf))
    (let* ((result (ollama-buddy-completion--extract-text
                    (process-get proc :raw)))
           (text   (car result))
           (done   (cdr result)))
      (with-current-buffer (process-get proc :target-buf)
        (let ((displayed nil))
          (when (> (length text) 0)
            (setq ollama-buddy-completion--text text
                  displayed (ollama-buddy-completion--show text)))
          (when done
            (when (and ollama-buddy-completion--process
                       (process-live-p ollama-buddy-completion--process))
              (delete-process ollama-buddy-completion--process))
            (setq ollama-buddy-completion--process nil)
            (unless (or displayed
                        (overlayp ollama-buddy-completion--overlay))
              (message "ollama-buddy-completion: no usable completion returned"))))))))

(defun ollama-buddy-completion--sentinel (proc _event)
  "Clean up PROC on completion."
  (unless (process-live-p proc)
    (let ((buf (process-get proc :target-buf)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (eq ollama-buddy-completion--process proc)
            (setq ollama-buddy-completion--process nil)))))))

;;; Core trigger

(defun ollama-buddy-completion--remote-callback (target request-id)
  "Return a callback for a remote completion in TARGET.
REQUEST-ID identifies the completion request that owns the callback."
  (lambda (text error)
    (when (buffer-live-p target)
      (with-current-buffer target
        (when (= request-id ollama-buddy-completion--request-id)
          (setq ollama-buddy-completion--remote-pending nil)
          (if (and text (> (length text) 0))
              (progn
                (setq ollama-buddy-completion--text text)
                (unless (ollama-buddy-completion--show text)
                  (message "ollama-buddy-completion: no usable completion returned")))
            (message "ollama-buddy-completion: %s"
                     (or error "no completion returned"))))))))

(defun ollama-buddy-completion--try-remote (model prefix suffix request-id)
  "Try a remote completion for MODEL with PREFIX and SUFFIX.
REQUEST-ID identifies this request.  Return non-nil when a registered
provider handled the request."
  (and (fboundp 'ollama-buddy-provider-completion)
       (condition-case err
           (let ((handled
                  (progn
                    (setq ollama-buddy-completion--remote-pending t)
                    (ollama-buddy-provider-completion
                     model prefix suffix ollama-buddy-completion-max-tokens
                     (ollama-buddy-completion--remote-callback
                      (current-buffer) request-id)))))
             (unless handled
               (setq ollama-buddy-completion--remote-pending nil))
             handled)
         (error
          (setq ollama-buddy-completion--remote-pending nil)
          (message "ollama-buddy-completion: %s" (error-message-string err))
          t))))

(defun ollama-buddy-completion--request-local (model prefix suffix pos target)
  "Request a completion from the local Ollama server.
MODEL is the configured model, PREFIX and SUFFIX are the buffer context,
POS is the trigger position, and TARGET is the originating buffer."
  (let* ((real-model (ollama-buddy--get-real-model-name model))
         (system-msg "You are a code completion engine. Continue the code from exactly where it left off. Output ONLY the raw code that comes next. Never output markdown fences, backticks, explanations, or comments about the code. Do not repeat code that is already present.")
         (payload   (json-encode
                     `((model   . ,real-model)
                       (prompt  . ,prefix)
                       (suffix  . ,suffix)
                       (system  . ,system-msg)
                       (stream  . t)
                       (think   . :json-false)
                       (options . ((num_predict . ,ollama-buddy-completion-max-tokens)
                                   (temperature . 0))))))
         (request   (concat "POST /api/generate HTTP/1.1\r\n"
                            (format "Host: %s:%d\r\n"
                                    ollama-buddy-host ollama-buddy-port)
                            "Content-Type: application/json\r\n"
                            "Connection: close\r\n"
                            (format "Content-Length: %d\r\n\r\n"
                                    (string-bytes payload))
                            payload)))
    (setq ollama-buddy-completion--position pos
          ollama-buddy-completion--text     "")
    (condition-case err
        (let ((proc (make-network-process
                     :name     "ollama-buddy-completion"
                     :buffer   nil
                     :host     ollama-buddy-host
                     :service  ollama-buddy-port
                     :coding   'utf-8
                     :filter   #'ollama-buddy-completion--filter
                     :sentinel #'ollama-buddy-completion--sentinel)))
          (process-put proc :raw        "")
          (process-put proc :target-buf target)
          (setq ollama-buddy-completion--process proc)
          (process-send-string proc request))
      (error
       (message "ollama-buddy-completion: connection failed - %s"
                (error-message-string err))))))

(defun ollama-buddy-completion--do-trigger ()
  "Internal: initiate a completion request at point."
  (let ((model (ollama-buddy-completion--model)))
    (unless (string-empty-p model)
      (ollama-buddy-completion--dismiss)
      (let* ((pos       (point))
             (ctx-start (save-excursion
                          (forward-line (- ollama-buddy-completion-context-lines))
                          (point)))
             (ctx-end   (save-excursion
                          (forward-line ollama-buddy-completion-suffix-lines)
                          (point)))
             (prefix    (buffer-substring-no-properties ctx-start pos))
             (suffix    (buffer-substring-no-properties pos ctx-end))
             (target    (current-buffer))
             (request-id ollama-buddy-completion--request-id))
        (setq ollama-buddy-completion--position pos
              ollama-buddy-completion--text     "")
        (message "Completing with %s..." model)
        (unless (ollama-buddy-completion--try-remote
                 model prefix suffix request-id)
          (if (ollama-buddy--get-provider-label model)
              (message "ollama-buddy-completion: no provider registered for %s"
                       model)
            (ollama-buddy-completion--request-local
             model prefix suffix pos target)))))))

;;; Pre-command hook - dismiss on any non-accept command

(defun ollama-buddy-completion--pre-command ()
  "Dismiss ghost text or cancel a pending request on non-accept commands."
  (unless (and (eq this-command 'ollama-buddy-completion-accept-or-tab)
               (overlayp ollama-buddy-completion--overlay))
    (when (or (overlayp ollama-buddy-completion--overlay)
              ollama-buddy-completion--remote-pending
              (and ollama-buddy-completion--process
                   (process-live-p ollama-buddy-completion--process)))
      (ollama-buddy-completion--dismiss))))

;;; Interactive commands

(defun ollama-buddy-completion-accept-or-tab ()
  "Accept the ghost-text completion, or run `indent-for-tab-command'."
  (interactive)
  (if (and (overlayp ollama-buddy-completion--overlay)
           (> (length ollama-buddy-completion--text) 0))
      (let ((text (ollama-buddy-completion--clean-text
                   ollama-buddy-completion--text)))
        (ollama-buddy-completion--dismiss)
        (insert text))
    (indent-for-tab-command)))

(defun ollama-buddy-completion-trigger ()
  "Trigger a completion at point immediately."
  (interactive)
  (ollama-buddy-completion--do-trigger))

;;; Minor mode

(defvar ollama-buddy-completion-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB")     #'ollama-buddy-completion-accept-or-tab)
    (define-key map (kbd "C-c TAB") #'ollama-buddy-completion-trigger)
    map)
  "Keymap for `ollama-buddy-completion-mode'.")

(define-minor-mode ollama-buddy-completion-mode
  "Inline ghost-text completions powered by Ollama or a remote provider.
Trigger with \\[ollama-buddy-completion-trigger], accept with \\[ollama-buddy-completion-accept-or-tab].
\\{ollama-buddy-completion-mode-map}"
  :lighter " ⊡"
  :keymap ollama-buddy-completion-mode-map
  (if ollama-buddy-completion-mode
      (add-hook 'pre-command-hook #'ollama-buddy-completion--pre-command nil t)
    (remove-hook 'pre-command-hook #'ollama-buddy-completion--pre-command t)
    (ollama-buddy-completion--dismiss)))

;;;###autoload
(defun ollama-buddy-completion-toggle ()
  "Toggle buffer-local completion mode in the current buffer."
  (interactive)
  (ollama-buddy-completion-mode (if ollama-buddy-completion-mode -1 1))
  (if ollama-buddy-completion-mode
      (message "Completion mode enabled in %s (C-c TAB to complete)"
               (buffer-name))
    (message "Completion mode disabled in %s" (buffer-name))))

(provide 'ollama-buddy-completion)
;;; ollama-buddy-completion.el ends here
