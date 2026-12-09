;;; ollama-buddy-session-test.el --- Multi-session tests -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; Tests for the multi-session chat support.

;;; Code:

(require 'ert)
(require 'ollama-buddy-core)
(require 'ollama-buddy)
(require 'ollama-buddy-remote)

(defmacro ollama-buddy-test--with-clean-sessions (&rest body)
  "Run BODY with an empty session registry, then clean up."
  (declare (indent 0) (debug t))
  `(let ((ollama-buddy--sessions nil)
         (ollama-buddy--active-session nil))
     (unwind-protect
         (progn ,@body)
       (dolist (session ollama-buddy--sessions)
         (when (buffer-live-p (ollama-buddy-session-buffer session))
           (kill-buffer (ollama-buddy-session-buffer session))))
       (setq ollama-buddy--sessions nil
             ollama-buddy--active-session nil))))

(ert-deftest ollama-buddy-test-session-create-unique-buffers ()
  "Creating sessions gives each one its own buffer."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((first (ollama-buddy--create-session "one"))
           (second (ollama-buddy--create-session "two")))
      (should (= 2 (length ollama-buddy--sessions)))
      (should-not (eq (ollama-buddy-session-buffer first)
                      (ollama-buddy-session-buffer second)))
      (should (equal "one" (ollama-buddy-session-name first)))
      (should (equal "two" (ollama-buddy-session-name second))))))

(ert-deftest ollama-buddy-test-session-meaningful-name-uses-first-prompt ()
  "An unnamed session falls back to a name generated from its first prompt."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session)))
      (ollama-buddy--session-activate session)
      (setq ollama-buddy--current-model "test-model")
      (puthash "test-model"
               '(((role . "assistant") (content . "preamble"))
                 ((role . "tool") (content . "tool result"))
                 ((role . "user") (content . "What about Eliza Dushku")))
               ollama-buddy--conversation-history-by-model)
      (should (equal "eliza-dushku"
                     (ollama-buddy--meaningful-session-name)))
      (setq ollama-buddy-current-session-name "my-custom-name")
      (should (equal "my-custom-name"
                     (ollama-buddy--meaningful-session-name))))))

(ert-deftest ollama-buddy-test-session-save-uses-heuristic-name ()
  "Saving an unnamed session proposes its first-prompt heuristic name."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((dir (make-temp-file "ob-sessions-" t))
           (ollama-buddy-sessions-directory dir)
           (session (ollama-buddy--create-session))
           (captured-default nil))
      (unwind-protect
          (progn
            (ollama-buddy--session-activate session)
            (setq ollama-buddy--current-model "test-model")
            (puthash "test-model"
                     '(((role . "user")
                        (content . "What about Eliza Dushku")))
                     ollama-buddy--conversation-history-by-model)
            (cl-letf (((symbol-function 'read-string)
                       (lambda (_prompt default &rest _)
                         (setq captured-default default)
                         "saved-session")))
              (ollama-buddy-sessions-save))
            (should (string-match-p "eliza-dushku" captured-default)))
        (delete-directory dir t)))))

(ert-deftest ollama-buddy-test-session-state-isolation ()
  "Switching sessions preserves model and history independently."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((first (ollama-buddy--create-session "one"))
          (second (ollama-buddy--create-session "two")))
      (ollama-buddy--session-activate first)
      (setq ollama-buddy--current-model "model-one")
      (puthash "model-one"
               '((role . "user") (content . "hello"))
               ollama-buddy--conversation-history-by-model)

      (ollama-buddy--session-activate second)
      (setq ollama-buddy--current-model "model-two")
      (should (equal "model-two" ollama-buddy--current-model))
      (should-not (gethash "model-one"
                           ollama-buddy--conversation-history-by-model))

      (ollama-buddy--session-activate first)
      (should (equal "model-one" ollama-buddy--current-model))
      (should (equal '((role . "user") (content . "hello"))
                     (gethash "model-one"
                              ollama-buddy--conversation-history-by-model))))))

(ert-deftest ollama-buddy-test-session-with-session-restores ()
  "Running code in another session restores the previous state."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((first (ollama-buddy--create-session "one"))
          (second (ollama-buddy--create-session "two"))
          inside after)
      (ollama-buddy--session-activate first)
      (setq ollama-buddy--current-model "model-one")
      (ollama-buddy--session-activate second)
      (setq ollama-buddy--current-model "model-two")

      (ollama-buddy--with-session
       first
       (lambda () (setq inside ollama-buddy--current-model)))
      (setq after ollama-buddy--current-model)

      (should (equal "model-one" inside))
      (should (equal "model-two" after))
      (should (eq second ollama-buddy--active-session)))))

(ert-deftest ollama-buddy-test-session-with-session-state-preserves-buffer ()
  "Running session state without switching buffers keeps the URL buffer."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "one")))
      (with-temp-buffer
        (let ((original (current-buffer))
              observed)
          (ollama-buddy--with-session-state
           session
           (lambda () (setq observed (current-buffer))))
          (should (eq original observed)))))))

(ert-deftest ollama-buddy-test-session-delayed-send-keeps-session ()
  "A delayed inline-processing callback sends in the originating session."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((first (ollama-buddy--create-session "one"))
          (second (ollama-buddy--create-session "two"))
          pending calls)
      (cl-letf (((symbol-function 'ollama-buddy--validate-send-request)
                 (lambda (&rest _) t))
                ((symbol-function 'ollama-buddy--process-inline-web-search-async)
                 (lambda (_prompt callback)
                   (setq pending callback)))
                ((symbol-function 'ollama-buddy--send-payload)
                 (lambda (prompt model _continuation)
                   (push (list prompt model
                               ollama-buddy--current-model
                               (ollama-buddy-session-name
                                ollama-buddy--active-session))
                         calls)))
                ((symbol-function 'featurep) (lambda (&rest _) nil)))
        (ollama-buddy--session-activate first)
        (setq ollama-buddy--current-model "model-one")
        (ollama-buddy--send "hello one" "model-one")

        (ollama-buddy--session-activate second)
        (setq ollama-buddy--current-model "model-two")
        (funcall pending "processed one")

        (should (equal '(("processed one" "model-one" "model-one" "one"))
                       (reverse calls)))
        (should (eq second ollama-buddy--active-session))
        (should (equal "model-two" ollama-buddy--current-model))))))

(ert-deftest ollama-buddy-test-session-kill-cleans-up ()
  "Killing a session buffer removes it from the registry."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "one")))
      (ollama-buddy--session-activate session)
      (kill-buffer (ollama-buddy-session-buffer session))
      (should-not (memq session ollama-buddy--sessions))
      (should-not ollama-buddy--active-session))))

(ert-deftest ollama-buddy-test-session-kill-switches-to-next ()
  "Killing the active session activates another live session."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((first (ollama-buddy--create-session "one"))
          (second (ollama-buddy--create-session "two")))
      (ollama-buddy--session-activate first)
      (kill-buffer (ollama-buddy-session-buffer first))
      (should (eq second ollama-buddy--active-session))
      (should (equal (buffer-name (ollama-buddy-session-buffer second))
                     ollama-buddy--chat-buffer)))))

(ert-deftest ollama-buddy-test-session-kill-last-preserves-module-state ()
  "Killing the last session must not unbind late-loaded module state.
The initial session state is captured before optional modules define
their variables, so restoring it must reset those variables to nil
rather than making them unbound."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "one")))
      (ollama-buddy--session-activate session)
      (kill-buffer (ollama-buddy-session-buffer session))
      (should (boundp 'ollama-buddy-rag--current-results))
      (should-not (ollama-buddy-rag-get-context)))))

(ert-deftest ollama-buddy-test-dead-session-callback-is-dropped ()
  "A callback for a killed session must not run in another session."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((first (ollama-buddy--create-session "one"))
           (second (ollama-buddy--create-session "two"))
           (called nil)
           (callback nil))
      (ollama-buddy--session-activate first)
      (setq callback
            (ollama-buddy--session-timer-function
             first
             (lambda () (setq called t))))
      (kill-buffer (ollama-buddy-session-buffer first))
      (ollama-buddy--session-activate second)
      (funcall callback)
      (should-not called)
      (should (eq second ollama-buddy--active-session)))))

(ert-deftest ollama-buddy-test-autosave-widens-narrowed-chat ()
  "Autosave writes the whole chat buffer, not just the narrowed region."
  :tags '(core)
  (let* ((sessions-dir (make-temp-file "ob-sessions-" t))
         (ollama-buddy-sessions-directory sessions-dir)
         (session (ollama-buddy--create-session
                   "narrowed" "*OB narrowed autosave*")))
    (unwind-protect
        (progn
          (ollama-buddy--session-activate session)
          (with-current-buffer (ollama-buddy-session-buffer session)
            (insert "TRANSCRIPT HEADER\nresponse body\n")
            (narrow-to-region (point-min) (point-max))
            (goto-char (point-min))
            (forward-line 1)
            (narrow-to-region (point) (point-max))
            (ollama-buddy--autosave-transcript))
          (let ((recovery (ollama-buddy--session-recovery-file session)))
            (should (file-exists-p recovery))
            (with-temp-buffer
              (insert-file-contents recovery)
              (should (string-match-p "TRANSCRIPT HEADER" (buffer-string)))
              (should (string-match-p "response body" (buffer-string))))))
      (when (buffer-live-p (ollama-buddy-session-buffer session))
        (kill-buffer (ollama-buddy-session-buffer session)))
      (delete-directory sessions-dir t))))

(ert-deftest ollama-buddy-test-open-chat-excludes-scratch-from-completion ()
  "The scratch session never appears in the open-chat completion list."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((scratch (ollama-buddy--scratch-session))
          (first (ollama-buddy--create-session "one"))
          (second (ollama-buddy--create-session "two"))
          (choices nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq choices (mapcar #'car collection))
                   (caar collection)))
                ((symbol-function 'ollama-buddy--initialize-chat-buffer)
                 (lambda () nil)))
        (with-temp-buffer
          (ollama-buddy--open-chat)))
      (should (= 2 (length choices)))
      (should-not (seq-some (lambda (choice)
                              (string-match-p "Scratch" choice))
                            choices))
      (should (memq ollama-buddy--active-session (list first second)))
      (should-not (eq scratch ollama-buddy--active-session)))))

(ert-deftest ollama-buddy-test-open-chat-creates-first-session ()
  "Open chat with no live sessions creates and activates one."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (cl-letf (((symbol-function 'ollama-buddy--initialize-chat-buffer)
               (lambda () nil)))
      (with-temp-buffer
        (ollama-buddy--open-chat)
        (should (= 1 (length (ollama-buddy--live-sessions))))
        (should (eq ollama-buddy--active-session
                    (car (ollama-buddy--live-sessions))))
        (should (eq (ollama-buddy-session-buffer ollama-buddy--active-session)
                    (window-buffer)))))))

(ert-deftest ollama-buddy-test-open-chat-single-session-opens-it ()
  "Open chat with one live session opens it without prompting."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "solo")))
      (cl-letf (((symbol-function 'ollama-buddy--initialize-chat-buffer)
                 (lambda () nil))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (error "should not prompt"))))
        (with-temp-buffer
          (ollama-buddy--open-chat)
          (should (eq session ollama-buddy--active-session))
          (should (eq (ollama-buddy-session-buffer session)
                      (window-buffer))))))))

(ert-deftest ollama-buddy-test-open-chat-selects-when-multiple ()
  "Open chat with several sessions reads which one to open."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((first (ollama-buddy--create-session "first"))
           (second (ollama-buddy--create-session "second"))
           (prompted nil))
      (cl-letf (((symbol-function 'ollama-buddy--initialize-chat-buffer)
                 (lambda () nil))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq prompted t)
                   (car (rassq second collection)))))
        (with-temp-buffer
          (ollama-buddy--open-chat)
          (should prompted)
          (should (eq second ollama-buddy--active-session))
          (should (eq (ollama-buddy-session-buffer second)
                      (window-buffer)))
          ;; The other session is untouched.
          (should (memq first ollama-buddy--sessions)))))))

(ert-deftest ollama-buddy-test-ensure-chat-session-resolves-active ()
  "Ensure chat session resolves to the active session without prompting."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((first (ollama-buddy--create-session "first"))
           (second (ollama-buddy--create-session "second")))
      (ollama-buddy--session-activate second)
      (cl-letf (((symbol-function 'ollama-buddy--initialize-chat-buffer)
                 (lambda () nil))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (error "should not prompt"))))
        (with-temp-buffer
          (ollama-buddy--ensure-chat-session)
          (should (eq second ollama-buddy--active-session)))))))

(ert-deftest ollama-buddy-test-scratch-session-reused ()
  "The scratch session is created once and reused."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((scratch (ollama-buddy--scratch-session))
           (again (ollama-buddy--scratch-session)))
      (should (eq scratch again))
      (should (ollama-buddy-session-scratch scratch))
      (should (equal "Scratch" (ollama-buddy-session-name scratch)))
      (should (equal "*Ollama Buddy Scratch*"
                     (buffer-name (ollama-buddy-session-buffer scratch))))
      (should (= 1 (length (ollama-buddy--live-sessions)))))))

(ert-deftest ollama-buddy-test-scratch-session-recreated-after-kill ()
  "Killing the scratch buffer makes the next query recreate it."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((scratch (ollama-buddy--scratch-session)))
      (kill-buffer (ollama-buddy-session-buffer scratch))
      (should-not (memq scratch ollama-buddy--sessions))
      (let ((recreated (ollama-buddy--scratch-session)))
        (should-not (eq scratch recreated))
        (should (ollama-buddy-session-scratch recreated))
        (should (equal "*Ollama Buddy Scratch*"
                       (buffer-name
                        (ollama-buddy-session-buffer recreated))))))))

(ert-deftest ollama-buddy-test-open-scratch-chat-opens-scratch ()
  "Open scratch chat activates the scratch session and its buffer."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (cl-letf (((symbol-function 'ollama-buddy--initialize-chat-buffer)
               (lambda () nil)))
      (with-temp-buffer
        (ollama-buddy--open-scratch-chat)
        (should (ollama-buddy-session-scratch ollama-buddy--active-session))
        (should (eq (ollama-buddy-session-buffer ollama-buddy--active-session)
                    (window-buffer)))
        (should (equal "*Ollama Buddy Scratch*"
                       (buffer-name
                        (ollama-buddy-session-buffer
                         ollama-buddy--active-session))))))))

(ert-deftest ollama-buddy-test-setup-chat-send-narrows-scratch-early ()
  "A scratch request narrows to the response before streaming starts."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((scratch (ollama-buddy--create-session
                     "Scratch" "*OB Scratch Early*" t))
           (buffer (ollama-buddy-session-buffer scratch))
           (ollama-buddy--chat-buffer (buffer-name buffer))
           (ollama-buddy--active-session scratch)
           (ollama-buddy-narrow-scratch-response t)
           (ollama-buddy-streaming-enabled t)
           (ollama-buddy--multishot-sequence nil)
           (ollama-buddy--current-model "test-model")
           (ollama-buddy--current-prompt "test")
           (ollama-buddy--current-tool-calls nil)
           (ollama-buddy--tool-call-iteration 0)
           (ollama-buddy--active-process nil)
           (ollama-buddy--request-cancelled nil)
           (ollama-buddy--last-response-metrics nil)
           (request (list :model "test-model"
                          :original-model "test-model"
                          :has-images nil
                          :prompt "test")))
      (with-current-buffer buffer
        (org-mode)
        (insert "* *old-model* >> PROMPT: previous question\n\nold answer\n\n")
        (setq-local ollama-buddy--session scratch))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (&rest _) nil))
                ((symbol-function 'set-register) (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--update-status)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--start-response-wait-timer)
                 (lambda (&rest _) nil))
                ((symbol-function 'visual-line-mode) (lambda (&rest _) nil)))
        (ollama-buddy--setup-chat-send request nil))
      (with-current-buffer buffer
        (should (buffer-narrowed-p))
        ;; No response text has arrived yet, so the early view is empty.
        (should (= (point-min) (point-max)))
        (should (string-match-p
                 "\\*\\* \\[test-model: RESPONSE\\]"
                 (save-restriction
                   (widen)
                   (buffer-substring-no-properties
                    (point-min) (point-max)))))))))

(ert-deftest ollama-buddy-test-activity-header-uses-session-status ()
  "A completed scratch header ignores another session's active status."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let* ((normal (ollama-buddy--create-session "normal"))
           (scratch (ollama-buddy--create-session "scratch"
                                                  "*OB Scratch Test*" t)))
      ;; The normal session is still streaming; the scratch session is done.
      (with-current-buffer (ollama-buddy-session-buffer normal)
        (setq-local ollama-buddy--header-status
                    "Streaming from OpenAI..."))
      (with-current-buffer (ollama-buddy-session-buffer scratch)
        (setq-local ollama-buddy--header-status "Finished [10 2.0]"))
      (let ((ollama-buddy--status "Streaming from OpenAI...")
            (ollama-buddy-show-activity-indicator t)
            (ollama-buddy--active-process nil))
        (with-current-buffer (ollama-buddy-session-buffer scratch)
          (should-not (ollama-buddy--activity-indicator-string)))
        (with-current-buffer (ollama-buddy-session-buffer normal)
          (should (ollama-buddy--activity-indicator-string)))))))

(ert-deftest ollama-buddy-test-activity-any-p-checks-all-sessions ()
  "The activity timer sees a busy non-active chat session."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "other")))
      (with-current-buffer (ollama-buddy-session-buffer session)
        (setq-local ollama-buddy--header-status "Working..."))
      (let ((ollama-buddy--status "Idle")
            (ollama-buddy--active-process nil))
        (should (ollama-buddy--activity-any-p))))))

(ert-deftest ollama-buddy-test-update-status-records-buffer-status ()
  "Updating a session's status stores it in that session's header."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((session (ollama-buddy--create-session "status-test")))
      (let ((ollama-buddy--chat-buffer
             (buffer-name (ollama-buddy-session-buffer session)))
            (ollama-buddy-show-context-percentage nil)
            (ollama-buddy-show-history-indicator nil)
            (ollama-buddy-show-params-in-header nil)
            (ollama-buddy--current-model "test-model")
            (ollama-buddy--current-attachments nil)
            (ollama-buddy--multishot-sequence nil))
        (cl-letf (((symbol-function 'ollama-buddy--check-status)
                   (lambda (&rest _) t))
                  ((symbol-function 'ollama-buddy--cloud-model-p)
                   (lambda (_) nil))
                  ((symbol-function 'ollama-buddy--model-supports-tools)
                   (lambda (_) nil))
                  ((symbol-function 'ollama-buddy--model-supports-vision)
                   (lambda (_) nil))
                  ((symbol-function 'ollama-buddy--thinking-indicator)
                   (lambda (_) ""))
                  ((symbol-function 'ollama-buddy--get-system-prompt-display)
                   (lambda () ""))
                  ((symbol-function 'ollama-buddy--update-multishot-status)
                   (lambda () "")))
          (ollama-buddy--update-status "Finished [1 1.0]")))
      (with-current-buffer (ollama-buddy-session-buffer session)
        (should (equal "Finished [1 1.0]"
                       ollama-buddy--header-status)))
      (ollama-buddy--activity-stop))))

(ert-deftest ollama-buddy-test-session-state-restores-unbound ()
  "Unbound state variables are restored as unbound across switches."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((first (ollama-buddy--create-session "first"))
          (second (ollama-buddy--create-session "second")))
      (ollama-buddy--session-activate first)
      (setq ollama-buddy--current-response "partial")
      (ollama-buddy--session-activate second)
      (should-not (boundp 'ollama-buddy--current-response))
      (ollama-buddy--session-activate first)
      (should (equal "partial" ollama-buddy--current-response))
      (makunbound 'ollama-buddy--current-response)
      (ollama-buddy--session-activate second)
      (should-not (boundp 'ollama-buddy--current-response)))))

(defconst ollama-buddy-test--remote-sample-response
  "This expression calls the user-defined function `my/set-font-size-overrides` with an association list mapping faces to relative font sizes.

## Key details

- `default` is set to 110, the base size for all faces.
- `variable-pitch` is set to 120 for prose buffers.

Example usage:

```elisp
(my/set-font-size-overrides
 '((default . 110)))
```"
  "Sample markdown response exercising headings, lists, and fences.")

(defconst ollama-buddy-test--remote-sample-prompt
  "Describe the following code, returning only the description with no preamble:\n\n(my/set-font-size-overrides\n '((default . 110)\n   (variable-pitch . 120)\n   (mode-line . 1.0)))"
  "Sample role-command prompt text inserted into the chat buffer.")

(defun ollama-buddy-test--simulate-remote-turn (scratch &optional mid-flight-hook)
  "Run a simulated remote streaming turn in the scratch session SCRATCH.
Prepares the chat buffer for \"OpenCode Go\" with model
\"n:test-model\", deletes the loading placeholder exactly like
`ollama-buddy-remote--start-streaming-request' does, optionally calls
MID-FLIGHT-HOOK (simulating an async reply landing between the
placeholder deletion and the first token), then streams the sample
response and finalizes.  Returns the chat buffer."
  (let (start-point)
    (with-current-buffer ollama-buddy--chat-buffer
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (setq start-point
              (ollama-buddy-remote--prepare-chat-buffer "OpenCode Go"))
        (save-excursion
          (goto-char start-point)
          (when (looking-at "Loading response\\.\\.\\.")
            (delete-region start-point
                          (+ start-point
                             (length "Loading response...")))))))
    (when mid-flight-hook
      (funcall mid-flight-hook))
    (setq ollama-buddy-remote--streaming-start-point start-point)
    (ollama-buddy-remote--streaming-insert-content
     ollama-buddy-test--remote-sample-response)
    (ollama-buddy-remote--streaming-finalize)
    (ollama-buddy-session-buffer scratch)))

(ert-deftest ollama-buddy-test-remote-tool-batch-start ()
  "A remote tool batch starts before the empty eager response heading."
  (with-temp-buffer
    (insert "* *p:model* >> PROMPT: do it\n\n"
            "** [p:model: RESPONSE]\n\n"
            "tool content")
    (let ((start (save-excursion
                   (goto-char (point-min))
                   (search-forward "tool content")
                   (match-beginning 0)))
          (expected (save-excursion
                      (goto-char (point-min))
                      (search-forward "do it")
                      (point))))
      (should (equal expected
                     (ollama-buddy-remote--tool-batch-start start)))))
  ;; Without a response heading, fall back to the supplied position.
  (with-temp-buffer
    (insert "content")
    (should (equal (point-min)
                   (ollama-buddy-remote--tool-batch-start (point-min))))))

(ert-deftest ollama-buddy-test-remote-capture-usage-shapes ()
  "Provider usage fields are normalized into response metrics."
  (let ((ollama-buddy--last-response-metrics nil))
    (ollama-buddy-remote--capture-usage
     '((usage . ((prompt_tokens . 12)
                 (prompt_tokens_details . ((cached_tokens . 3)))))))
    (should (equal '(:prompt-eval-count 12 :prompt-eval-cached-count 3)
                   ollama-buddy--last-response-metrics))
    (setq ollama-buddy--last-response-metrics nil)
    (ollama-buddy-remote--capture-usage
     '((usage . ((input_tokens . 10)
                 (cache_read_input_tokens . 4)))))
    (should (equal '(:prompt-eval-count 10 :prompt-eval-cached-count 4)
                   ollama-buddy--last-response-metrics))
    (setq ollama-buddy--last-response-metrics nil)
    (ollama-buddy-remote--capture-usage
     '((usageMetadata . ((promptTokenCount . 20)
                         (cachedContentTokenCount . 5)))))
    (should (equal '(:prompt-eval-count 20 :prompt-eval-cached-count 5)
                   ollama-buddy--last-response-metrics))))

(ert-deftest ollama-buddy-test-remote-response-layout ()
  "A remote streaming response keeps heading, drawer, and body layout.
The response heading sits on its own line, the property drawer goes
directly under it, and the response body starts after a blank line -
matching the local Ollama response layout."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((ollama-buddy--current-model "n:test-model")
          (ollama-buddy-history-enabled nil)
          (ollama-buddy-narrow-scratch-response nil)
          (ollama-buddy-remote--streaming-buffer "")
          (ollama-buddy-remote--streaming-headers-done t)
          (ollama-buddy-remote--streaming-token-count 0)
          (ollama-buddy-remote--streaming-response "")
          (ollama-buddy-remote--streaming-prompt
           ollama-buddy-test--remote-sample-prompt)
          (ollama-buddy-remote--streaming-start-point nil)
          (ollama-buddy-remote--streaming-tool-call-acc nil)
          (ollama-buddy-remote--streaming-tool-continuation-p nil)
          (ollama-buddy-remote--streaming-http-error nil)
          (scratch nil))
      (cl-letf (((symbol-function 'ollama-buddy--check-status)
                 (lambda (&rest _) t))
                ((symbol-function 'ollama-buddy--ollama-running)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--format-provider-summary)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--update-status)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--autosave-transcript)
                 (lambda (&rest _) nil))
                ((symbol-function 'featurep) (lambda (&rest _) nil)))
        ;; Role commands run in the scratch session.
        (ollama-buddy--session-activate
         (setq scratch (ollama-buddy--scratch-session)))
        (with-temp-buffer (ollama-buddy--open-chat))
        ;; Prompt area plus prompt text, like a role command.
        (ollama-buddy--prepare-prompt-area t nil)
        (with-current-buffer ollama-buddy--chat-buffer
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert ollama-buddy-test--remote-sample-prompt)))
        ;; Remote prepare -> placeholder delete -> stream -> finalize.
        (let ((chat (ollama-buddy-test--simulate-remote-turn scratch)))
          (with-current-buffer chat
            (let ((text (buffer-string)))
              ;; Heading on its own line, not glued to the body.
              (should-not (string-match-p
                           "\\*\\* \\[n:test-model: RESPONSE\\]This expression"
                           text))
              ;; The drawer sits between the heading line and the body.
              (should (string-match-p
                       "\\*\\* \\[n:test-model: RESPONSE\\]\n:PROPERTIES:"
                       text))
              (should (string-match-p ":TIMESTAMP:" text))
              (should (string-match-p ":TOKENS:" text))
              (should (string-match-p ":ELAPSED:" text))
              (should (string-match-p ":END:\n\nThis expression" text))
              (let ((heading (string-match-p
                              "\\*\\* \\[n:test-model: RESPONSE\\]" text))
                    (drawer (and (string-match-p
                                  "\\*\\* \\[n:test-model: RESPONSE\\]" text)
                                 (string-match ":PROPERTIES:"
                                               text
                                               (string-match-p
                                                "\\*\\* \\[n:test-model: RESPONSE\\]"
                                                text))))
                    (body (string-match-p "This expression calls" text)))
                (should heading)
                (should drawer)
                (should (< heading drawer))
                (should (< drawer body)))
              ;; Markdown was converted under the response heading.
              (should (string-match-p "\\*\\*\\*\\* Key details" text))
              (should (string-match-p "#\\+begin_src elisp" text)))))))))

(ert-deftest ollama-buddy-test-remote-response-narrows-scratch ()
  "A completed remote scratch-chat response is narrowed to its body."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((ollama-buddy--current-model "n:test-model")
          (ollama-buddy-history-enabled nil)
          (ollama-buddy-narrow-scratch-response t)
          (ollama-buddy-remote--streaming-buffer "")
          (ollama-buddy-remote--streaming-headers-done t)
          (ollama-buddy-remote--streaming-token-count 0)
          (ollama-buddy-remote--streaming-response "")
          (ollama-buddy-remote--streaming-prompt
           ollama-buddy-test--remote-sample-prompt)
          (ollama-buddy-remote--streaming-start-point nil)
          (ollama-buddy-remote--streaming-tool-call-acc nil)
          (ollama-buddy-remote--streaming-tool-continuation-p nil)
          (ollama-buddy-remote--streaming-http-error nil)
          (scratch nil))
      (cl-letf (((symbol-function 'ollama-buddy--check-status)
                 (lambda (&rest _) t))
                ((symbol-function 'ollama-buddy--ollama-running)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--format-provider-summary)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--update-status)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--autosave-transcript)
                 (lambda (&rest _) nil))
                ((symbol-function 'featurep) (lambda (&rest _) nil)))
        (ollama-buddy--session-activate
         (setq scratch (ollama-buddy--scratch-session)))
        (with-temp-buffer (ollama-buddy--open-chat))
        (ollama-buddy--prepare-prompt-area t nil)
        (with-current-buffer ollama-buddy--chat-buffer
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert ollama-buddy-test--remote-sample-prompt)))
        (let ((chat (ollama-buddy-test--simulate-remote-turn scratch)))
          (with-current-buffer chat
            (should (buffer-narrowed-p))
            (should (string-match-p "This expression" (buffer-string)))
            (should-not (string-match-p ":PROPERTIES:" (buffer-string)))
            (should-not (string-match-p ">> PROMPT:" (buffer-string)))))))))

(ert-deftest ollama-buddy-test-remote-streaming-narrows-live ()
  "The scratch chat is narrowed while a remote response streams in."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((ollama-buddy--current-model "n:test-model")
          (ollama-buddy-history-enabled nil)
          (ollama-buddy-narrow-scratch-response t)
          (ollama-buddy-stream-live-conversion nil)
          (ollama-buddy-remote--streaming-buffer "")
          (ollama-buddy-remote--streaming-headers-done t)
          (ollama-buddy-remote--streaming-token-count 0)
          (ollama-buddy-remote--streaming-response "")
          (ollama-buddy-remote--streaming-prompt
           ollama-buddy-test--remote-sample-prompt)
          (ollama-buddy-remote--streaming-start-point nil)
          (ollama-buddy-remote--streaming-tool-call-acc nil)
          (ollama-buddy-remote--streaming-tool-continuation-p nil)
          (ollama-buddy-remote--streaming-http-error nil)
          (scratch nil))
      (cl-letf (((symbol-function 'ollama-buddy--check-status)
                 (lambda (&rest _) t))
                ((symbol-function 'ollama-buddy--ollama-running)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--format-provider-summary)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--update-status)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--autosave-transcript)
                 (lambda (&rest _) nil))
                ((symbol-function 'featurep) (lambda (&rest _) nil)))
        (ollama-buddy--session-activate
         (setq scratch (ollama-buddy--scratch-session)))
        (with-temp-buffer (ollama-buddy--open-chat))
        (ollama-buddy--prepare-prompt-area t nil)
        (with-current-buffer ollama-buddy--chat-buffer
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert ollama-buddy-test--remote-sample-prompt)))
        (let* ((chat ollama-buddy--chat-buffer)
               (start (ollama-buddy-remote--prepare-chat-buffer
                       "OpenCode Go")))
          (setq ollama-buddy-remote--streaming-start-point start)
          ;; The placeholder phase is already narrowed.
          (with-current-buffer chat
            (should (buffer-narrowed-p))
            (should (string-match-p "Loading response" (buffer-string))))
          ;; Placeholder removal, exactly like the real streaming start.
          (with-current-buffer chat
            (let ((inhibit-read-only t))
              (save-excursion
                (goto-char start)
                (when (looking-at "Loading response\\.\\.\\.")
                  (delete-region start
                                 (+ start
                                    (length "Loading response...")))))))
          (ollama-buddy-remote--streaming-insert-content "partial answer")
          (with-current-buffer chat
            (should (buffer-narrowed-p))
            (should (equal "partial answer"
                           (buffer-substring-no-properties
                            (point-min) (point-max))))
            (should-not (string-match-p ">> PROMPT:"
                                        (buffer-string)))))))))

(ert-deftest ollama-buddy-test-remote-response-late-refresh-guarded ()
  "A late model-capability callback must not clobber a streaming turn.
`ollama-buddy--initialize-chat-buffer' schedules an async context-size
fetch whose callback rewrites the prompt area.  When it lands while a
remote response is in flight, the rewrite is skipped instead of
deleting and re-inserting the response heading."
  :tags '(core)
  (ollama-buddy-test--with-clean-sessions
    (let ((ollama-buddy--current-model "n:test-model")
          (ollama-buddy-history-enabled nil)
          (ollama-buddy-narrow-scratch-response nil)
          (ollama-buddy-remote--streaming-buffer "")
          (ollama-buddy-remote--streaming-headers-done t)
          (ollama-buddy-remote--streaming-token-count 0)
          (ollama-buddy-remote--streaming-response "")
          (ollama-buddy-remote--streaming-prompt
           ollama-buddy-test--remote-sample-prompt)
          (ollama-buddy-remote--streaming-start-point nil)
          (ollama-buddy-remote--streaming-tool-call-acc nil)
          (ollama-buddy-remote--streaming-tool-continuation-p nil)
          (ollama-buddy-remote--streaming-http-error nil)
          (scratch nil)
          (fetch-callback nil))
      (cl-letf (((symbol-function 'ollama-buddy--check-status)
                 (lambda (&rest _) t))
                ;; Ollama is running so the context fetch is scheduled.
                ((symbol-function 'ollama-buddy--ollama-running)
                 (lambda (&rest _) t))
                ((symbol-function 'ollama-buddy--format-provider-summary)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--update-status)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--autosave-transcript)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy--fetch-model-context-size-async)
                 (lambda (_model callback)
                   (setq fetch-callback callback)))
                ((symbol-function 'featurep) (lambda (&rest _) nil)))
        (ollama-buddy--session-activate
         (setq scratch (ollama-buddy--scratch-session)))
        (with-temp-buffer (ollama-buddy--open-chat))
        (should fetch-callback)
        ;; Prompt area plus prompt text, like a role command.
        (ollama-buddy--prepare-prompt-area t nil)
        (with-current-buffer ollama-buddy--chat-buffer
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert ollama-buddy-test--remote-sample-prompt)))
        ;; The /api/show reply lands between the placeholder deletion
        ;; and the first streamed token; the guard must skip the
        ;; prompt-area rewrite.
        (let ((chat (ollama-buddy-test--simulate-remote-turn
                     scratch (lambda () (funcall fetch-callback)))))
          (with-current-buffer chat
            (let ((text (buffer-string)))
              (should-not (string-match-p
                           "\\*\\* \\[n:test-model: RESPONSE\\]This expression"
                           text))
              (should (string-match-p
                       "\\*\\* \\[n:test-model: RESPONSE\\]\n:PROPERTIES:"
                       text))
              (should (string-match-p ":TIMESTAMP:" text))
              (should (string-match-p ":END:\n\nThis expression" text)))))))))

(ert-deftest ollama-buddy-test-response-properties-fallback-heading ()
  "The property drawer falls back to the last response heading.
When the recorded heading marker is invalid (dragged off the heading
by a buffer rewrite, or pointing at another buffer), the drawer is
inserted under the last `** [MODEL: RESPONSE]' heading instead of
erroring; with no heading at all, nothing is inserted."
  :tags '(core)
  ;; Dragged marker: no longer on a response heading line.
  (with-temp-buffer
    (insert "* some other heading\n\n** [n:unit-model: RESPONSE]glued body\n")
    (let ((ollama-buddy--response-heading-marker
           (copy-marker 3)))              ; points at "* some other..."
      (ollama-buddy--insert-response-properties 5 1.0 5.0 0.2)
      (should (string-match-p
               "\\*\\* \\[n:unit-model: RESPONSE\\]glued body\n:PROPERTIES:"
               (buffer-string)))
      (should (string-match-p ":TIMESTAMP:" (buffer-string)))
      (should (null ollama-buddy--response-heading-marker))))
  ;; No response heading anywhere: do nothing, never error.
  (with-temp-buffer
    (insert "just some chat text\n")
    (let ((ollama-buddy--response-heading-marker nil))
      (ollama-buddy--insert-response-properties 5 1.0 5.0 0.2)
      (should (equal "just some chat text\n" (buffer-string)))
      (should (null ollama-buddy--response-heading-marker)))))

(provide 'ollama-buddy-session-test)
;;; ollama-buddy-session-test.el ends here
