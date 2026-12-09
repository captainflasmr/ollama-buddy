;;; ollama-buddy-command-test.el --- Role command selection tests -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;;; Commentary:

;; Tests for the region-or-symbol fallback used by role commands.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy)

(ert-deftest ollama-buddy-test-command-uses-symbol-at-point ()
  "A prompt command without a region uses the symbol under point."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-synonym
            :prompt "List synonyms for:"
            :destination chat
            :action ignore)))
        (captured nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (_command selected)
                 (setq captured selected)
                 "dummy prompt"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (ollama-buddy--send-with-command 'test-synonym)
        (should (equal "hello" captured))))))

(ert-deftest ollama-buddy-test-command-prefers-active-region ()
  "An active region takes precedence over the symbol at point."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-synonym
            :prompt "List synonyms for:"
            :destination chat
            :action ignore)))
        (captured nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (_command selected)
                 (setq captured selected)
                 "dummy prompt"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (set-mark (point))
        (goto-char (point-max))
        (activate-mark)
        (ollama-buddy--send-with-command 'test-synonym)
        (should (equal "hello world" captured))))))

(ert-deftest ollama-buddy-test-command-skips-inline-processing ()
  "Role commands must not interpret @rag() inside selected diffs or docs."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-git
            :prompt "Write a commit message:"
            :destination chat
            :action ignore)))
        (captured nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (_command _selected)
                 "Write a commit message:\n\nRAG docs: @rag(query)"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _)
                 (setq captured ollama-buddy--skip-inline-processing))))
      (with-temp-buffer
        (insert "RAG docs: @rag(query)")
        (goto-char (point-min))
        (set-mark (point))
        (goto-char (point-max))
        (activate-mark)
        (ollama-buddy--send-with-command 'test-git)
        (should captured)))))

(ert-deftest ollama-buddy-test-git-commit-command-is-concise ()
  "The default git-commit command asks for a short title and paragraph."
  :tags '(ui)
  (let ((prompt (ollama-buddy--get-command-prop 'git-commit :prompt))
        (system (ollama-buddy--get-command-prop 'git-commit :system)))
    (should (string-match-p "one-line imperative title" prompt))
    (should (string-match-p "at most 50 characters" prompt))
    (should (string-match-p "blank line" prompt))
    (should (string-match-p "one short paragraph" prompt))
    (should (string-match-p "one-line imperative title" system))
    (should (string-match-p "blank line" system))
    (should (string-match-p "one short descriptive paragraph" system))
    (should-not (string-match-p "under 50 characters" system))))

(ert-deftest ollama-buddy-test-command-prompts-not-in-history-by-default ()
  "Role-menu command prompts do not pollute M-p history by default."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-git
            :prompt "Write a commit message:"
            :destination chat
            :action ignore)))
        (ollama-buddy-command-prompts-in-history nil)
        (ollama-buddy--prompt-history nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (_command _selected) "Write a commit message:\n\ndiff"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (insert "diff")
        (goto-char (point-min))
        (set-mark (point))
        (goto-char (point-max))
        (activate-mark)
        (ollama-buddy--send-with-command 'test-git)
        (should-not ollama-buddy--prompt-history)))))

(ert-deftest ollama-buddy-test-command-prompts-history-opt-in ()
  "Role-menu command prompts can be recorded when explicitly enabled."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-git
            :prompt "Write a commit message:"
            :destination chat
            :action ignore)))
        (ollama-buddy-command-prompts-in-history t)
        (ollama-buddy--prompt-history nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (_command _selected) "Write a commit message:\n\ndiff"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _) nil)))
      (with-temp-buffer
        (insert "diff")
        (goto-char (point-min))
        (set-mark (point))
        (goto-char (point-max))
        (activate-mark)
        (ollama-buddy--send-with-command 'test-git)
        (should (equal '("Write a commit message:")
                       ollama-buddy--prompt-history))))))

(ert-deftest ollama-buddy-test-in-buffer-command-uses-symbol-bounds ()
  "An in-buffer rewrite without a region replaces the symbol at point."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-rewrite
            :prompt "Rewrite this:"
            :destination in-buffer
            :action ignore)))
        (captured nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional _sub)
                 (eq feature 'ollama-buddy-rewrite)))
              ((symbol-function 'ollama-buddy-rewrite-from-command)
               (lambda (&rest args) (setq captured args))))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (ollama-buddy--send-with-command 'test-rewrite)
        (should captured)
        (should (equal "hello" (nth 3 captured)))   ; selected-text argument
        (should (= (point-min) (nth 1 captured)))   ; r-start
        (should (= (+ (point-min) 5) (nth 2 captured))))))) ; r-end

(ert-deftest ollama-buddy-test-send-region-uses-symbol-at-point ()
  "Send region inserts the symbol at point when no region is active."
  :tags '(ui)
  (let ((chat (generate-new-buffer " *ob-send-region-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy--open-scratch-chat)
                   (lambda () (set-buffer chat))))
          (with-temp-buffer
            (insert "hello world")
            (goto-char (point-min))
            (deactivate-mark)
            (ollama-buddy-send-region))
          (with-current-buffer chat
            (should (equal "hello" (buffer-string)))))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-test-send-region-prefers-active-region ()
  "Send region inserts the whole active region when one exists."
  :tags '(ui)
  (let ((chat (generate-new-buffer " *ob-send-region-test*")))
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy--open-scratch-chat)
                   (lambda () (set-buffer chat))))
          (with-temp-buffer
            (insert "hello world")
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (ollama-buddy-send-region))
          (with-current-buffer chat
            (should (equal "hello world" (buffer-string)))))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-test-in-buffer-command-preserves-active-session ()
  "An in-buffer rewrite does not switch to the scratch session."
  :tags '(ui)
  (let* ((session (ollama-buddy--create-session
                   "active" "*OB in-buffer active*"))
         (ollama-buddy-command-definitions
          '((test-rewrite
             :prompt "Rewrite this:"
             :destination in-buffer
             :action ignore)))
         (captured nil))
    (unwind-protect
        (progn
          (ollama-buddy--session-activate session)
          (setq ollama-buddy--current-model "test-model"
                ollama-buddy--current-system-prompt "BASE PROMPT")
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional _sub)
                       (eq feature 'ollama-buddy-rewrite)))
                    ((symbol-function 'ollama-buddy-rewrite-from-command)
                     (lambda (&rest args) (setq captured args))))
            (with-temp-buffer
              (insert "hello world")
              (goto-char (point-min))
              (deactivate-mark)
              (ollama-buddy--send-with-command 'test-rewrite)))
          (should (eq session ollama-buddy--active-session))
          (should captured)
          (should (string-match-p "BASE PROMPT" (nth 4 captured))))
      (when (buffer-live-p (ollama-buddy-session-buffer session))
        (kill-buffer (ollama-buddy-session-buffer session))))))

(ert-deftest ollama-buddy-test-in-buffer-command-gets-best-guess-model ()
  "An in-buffer rewrite without any chat open picks the first model."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-rewrite
            :prompt "Rewrite this:"
            :destination in-buffer
            :action ignore)))
        (captured nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional _sub)
                 (eq feature 'ollama-buddy-rewrite)))
              ((symbol-function 'ollama-buddy-rewrite-from-command)
               (lambda (&rest args) (setq captured args)))
              ((symbol-function 'ollama-buddy--get-models)
               (lambda () '("llama3.2:1b" "qwen3:8b"))))
      (let ((ollama-buddy-default-model nil)
            (ollama-buddy--current-model nil))
        (with-temp-buffer
          (insert "hello world")
          (goto-char (point-min))
          (deactivate-mark)
          (ollama-buddy--send-with-command 'test-rewrite)
          (should captured)
          ;; Argument order: source-buf r-start r-end original-text
          ;; system-prompt full-prompt model
          (should (equal "llama3.2:1b" (nth 6 captured))))))))

(defun ollama-buddy-command-test--route (destination override)
  "Run test-route with DESTINATION annotation and OVERRIDE.
Return (REWRITE-CALLED SEND-CALLED)."
  (let* ((rewrite-called nil)
         (send-called nil)
         (ollama-buddy-command-definitions
          (list (append (list 'test-route
                              :prompt "Do:"
                              :action 'ignore)
                        (when destination
                          (list :destination destination)))))
         (ollama-buddy-default-model "llama3.2:1b")
         (ollama-buddy-in-buffer-replace override))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional _sub)
                 (eq feature 'ollama-buddy-rewrite)))
              ((symbol-function 'ollama-buddy-rewrite-from-command)
               (lambda (&rest _) (setq rewrite-called t)))
              ((symbol-function 'ollama-buddy--session-for-buffer)
               (lambda (&rest _) t))
              ((symbol-function 'ollama-buddy--ensure-chat-session)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--prepare-command-prompt)
               (lambda (&rest _) "dummy prompt"))
              ((symbol-function 'ollama-buddy--send-backend)
               (lambda (&rest _) (setq send-called t))))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (ollama-buddy--send-with-command 'test-route)))
    (list rewrite-called send-called)))

(ert-deftest ollama-buddy-test-command-nil-honours-in-buffer ()
  "nil override honours an in-buffer :destination annotation."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route 'in-buffer nil)))
    (should (nth 0 result))
    (should-not (nth 1 result))))

(ert-deftest ollama-buddy-test-command-nil-honours-chat ()
  "nil override honours a chat :destination annotation."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route 'chat nil)))
    (should-not (nth 0 result))
    (should (nth 1 result))))

(ert-deftest ollama-buddy-test-command-nil-unannotated-uses-chat ()
  "nil override sends un-annotated commands to chat."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route nil nil)))
    (should-not (nth 0 result))
    (should (nth 1 result))))

(ert-deftest ollama-buddy-test-command-chat-overrides-in-buffer ()
  "The chat override forces an in-buffer command to chat."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route 'in-buffer 'chat)))
    (should-not (nth 0 result))
    (should (nth 1 result))))

(ert-deftest ollama-buddy-test-command-in-buffer-overrides-chat ()
  "The in-buffer override forces a chat command in-buffer."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route 'chat 'in-buffer)))
    (should (nth 0 result))
    (should-not (nth 1 result))))

(ert-deftest ollama-buddy-test-command-legacy-truthy-forces-in-buffer ()
  "A legacy truthy override forces in-buffer."
  :tags '(ui)
  (let ((result (ollama-buddy-command-test--route 'chat t)))
    (should (nth 0 result))
    (should-not (nth 1 result))))

(ert-deftest ollama-buddy-test-toggle-in-buffer-replace-cycles ()
  "The override cycles nil -> chat -> in-buffer -> nil."
  :tags '(core)
  (let ((ollama-buddy-in-buffer-replace nil))
    (ollama-buddy-toggle-in-buffer-replace)
    (should (eq 'chat ollama-buddy-in-buffer-replace))
    (ollama-buddy-toggle-in-buffer-replace)
    (should (eq 'in-buffer ollama-buddy-in-buffer-replace))
    (ollama-buddy-toggle-in-buffer-replace)
    (should-not ollama-buddy-in-buffer-replace)))

(ert-deftest ollama-buddy-test-legacy-in-buffer-value-normalized ()
  "Legacy boolean t is treated as the forced in-buffer state."
  :tags '(core)
  (should (eq 'in-buffer
              (ollama-buddy--normalize-in-buffer-replace t)))
  (should (eq 'chat
              (ollama-buddy--normalize-in-buffer-replace 'chat)))
  (should (eq 'in-buffer
              (ollama-buddy--normalize-in-buffer-replace 'in-buffer)))
  (should-not (ollama-buddy--normalize-in-buffer-replace nil))
  (let ((ollama-buddy-in-buffer-replace t))
    (ollama-buddy-toggle-in-buffer-replace)
    (should-not ollama-buddy-in-buffer-replace)))

(defmacro ollama-buddy-command-test--with-prompt-stubs (override prompt &rest body)
  "Run BODY with prompt command stubs using OVERRIDE and PROMPT.
Exposes `rewrite-args', `send-args', and `scratch-called' to BODY."
  (declare (indent 2) (debug t))
  `(let ((rewrite-args nil)
         (send-args nil)
         (scratch-called nil)
         (ollama-buddy-in-buffer-replace ,override)
         (ollama-buddy-default-model "llama3.2:1b")
         (ollama-buddy--chat-buffer
          (generate-new-buffer " *ob-prompt-test*")))
     (unwind-protect
         (cl-letf (((symbol-function 'featurep)
                    (lambda (feature &optional _sub)
                      (eq feature 'ollama-buddy-rewrite)))
                   ((symbol-function 'read-string)
                    (lambda (&rest _) ,prompt))
                   ((symbol-function 'ollama-buddy--open-scratch-chat)
                    (lambda () (setq scratch-called t)))
                   ((symbol-function 'ollama-buddy--send-backend)
                    (lambda (&rest args) (setq send-args args)))
                   ((symbol-function 'ollama-buddy-rewrite-from-command)
                    (lambda (&rest args) (setq rewrite-args args))))
           ,@body)
       (when (buffer-live-p ollama-buddy--chat-buffer)
         (kill-buffer ollama-buddy--chat-buffer)))))

(ert-deftest ollama-buddy-test-minibuffer-prompt-in-buffer ()
  "Forced in-buffer rewrites the minibuffer prompt selection."
  :tags '(ui)
  (ollama-buddy-command-test--with-prompt-stubs 'in-buffer "do it"
    (with-temp-buffer
      (insert "hello world")
      (goto-char (point-min))
      (deactivate-mark)
      (ollama-buddy--menu-minibuffer-prompt)
      (should rewrite-args)
      (should (equal "hello" (nth 3 rewrite-args)))
      (should (equal "do it\n\nhello" (nth 5 rewrite-args)))
      (should-not send-args)
      (should-not scratch-called))))

(ert-deftest ollama-buddy-test-minibuffer-prompt-selection-in-chat ()
  "The minibuffer prompt appends the selection when sending to chat."
  :tags '(ui)
  (ollama-buddy-command-test--with-prompt-stubs nil "do it"
    (with-temp-buffer
      (insert "hello world")
      (goto-char (point-min))
      (deactivate-mark)
      (ollama-buddy--menu-minibuffer-prompt)
      (should-not rewrite-args)
      (should scratch-called)
      (should (equal '("do it\n\nhello") send-args)))))

(ert-deftest ollama-buddy-test-minibuffer-prompt-selection-skips-inline ()
  "A selected diff must not trigger inline @rag() processing."
  :tags '(ui)
  (let ((ollama-buddy-in-buffer-replace nil)
        (ollama-buddy-default-model "llama3.2:1b")
        (ollama-buddy--chat-buffer (generate-new-buffer " *ob-prompt-test*"))
        (captured nil))
    (unwind-protect
        (cl-letf (((symbol-function 'featurep)
                   (lambda (feature &optional _sub)
                     (eq feature 'ollama-buddy-rewrite)))
                  ((symbol-function 'read-string)
                   (lambda (&rest _) "do it"))
                  ((symbol-function 'ollama-buddy--open-scratch-chat)
                   (lambda () nil))
                  ((symbol-function 'ollama-buddy--send-backend)
                   (lambda (&rest _)
                     (setq captured ollama-buddy--skip-inline-processing))))
          (with-temp-buffer
            (insert "RAG docs: @rag(query)")
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (ollama-buddy--menu-minibuffer-prompt)
            (should captured)))
      (kill-buffer ollama-buddy--chat-buffer))))

(defun ollama-buddy-command-test--scratch-chat-buffer ()
  "Create an org scratch chat buffer containing two response turns."
  (let ((buffer (generate-new-buffer " *ob-scratch-response*")))
    (with-current-buffer buffer
      (org-mode)
      (insert "* *model* >> PROMPT:\n\nfirst prompt\n"
              "** [model: RESPONSE]\n"
              ":PROPERTIES:\n:TOKENS: 1\n:END:\n\n"
              "first answer\n"
              "* *model* >> PROMPT:\n\nsecond prompt\n"
              "** [model: RESPONSE]\n\nsecond answer\n"
              "* *model* >> PROMPT:\n"))
    buffer))

(ert-deftest ollama-buddy-test-narrow-scratch-response ()
  "The scratch chat narrows to the latest response body."
  (let ((buffer (ollama-buddy-command-test--scratch-chat-buffer))
        (ollama-buddy-narrow-scratch-response t))
    (unwind-protect
        (with-current-buffer buffer
          (let ((session (ollama-buddy--make-session
                          :buffer buffer :name "Scratch" :scratch t)))
            (cl-letf (((symbol-function 'ollama-buddy--session-for-buffer)
                       (lambda (_) session)))
              (ollama-buddy--narrow-scratch-response)
              (should (buffer-narrowed-p))
              (should (equal "second answer\n"
                             (buffer-substring-no-properties
                              (point-min) (point-max))))
              (widen)
              (should (string-match-p "first answer" (buffer-string))))))
      (kill-buffer buffer))))

(ert-deftest ollama-buddy-test-narrow-scratch-response-disabled ()
  "The scratch response is not narrowed when the option is nil."
  (let ((buffer (ollama-buddy-command-test--scratch-chat-buffer))
        (ollama-buddy-narrow-scratch-response nil))
    (unwind-protect
        (with-current-buffer buffer
          (let ((session (ollama-buddy--make-session
                          :buffer buffer :name "Scratch" :scratch t)))
            (cl-letf (((symbol-function 'ollama-buddy--session-for-buffer)
                       (lambda (_) session)))
              (ollama-buddy--narrow-scratch-response)
              (should-not (buffer-narrowed-p)))))
      (kill-buffer buffer))))

(ert-deftest ollama-buddy-test-narrow-scratch-response-ignores-normal-chat ()
  "Normal chat responses are not narrowed."
  (let ((buffer (ollama-buddy-command-test--scratch-chat-buffer))
        (ollama-buddy-narrow-scratch-response t))
    (unwind-protect
        (with-current-buffer buffer
          (let ((session (ollama-buddy--make-session
                          :buffer buffer :name "Chat" :scratch nil)))
            (cl-letf (((symbol-function 'ollama-buddy--session-for-buffer)
                       (lambda (_) session)))
              (ollama-buddy--narrow-scratch-response)
              (should-not (buffer-narrowed-p)))))
      (kill-buffer buffer))))

(ert-deftest ollama-buddy-test-narrow-scratch-response-countdown-heading ()
  "Scratch narrowing finds the latest response even with a countdown."
  :tags '(ui)
  (let* ((buffer (generate-new-buffer " *ob-scratch-countdown*"))
         (session (ollama-buddy--make-session
                   :buffer buffer :name "Scratch" :scratch t)))
    (setq ollama-buddy--sessions (list session)
          ollama-buddy--active-session session)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (org-mode)
            (setq-local ollama-buddy--session session)
            (insert "* *o:qwen2.5:3b* >> PROMPT: synonyms\n\nappropriately\n\n")
            (insert "** [o:qwen2.5:3b: RESPONSE]\n\nfirst synonym response\n\n")
            (insert "* *o:qwen2.5:3b* >> PROMPT: dictionary\n\nappropriately\n\n")
            (insert "** [o:qwen2.5:3b: RESPONSE ~3s]\n\nsecond dictionary response\n\n"))
          (let ((ollama-buddy-narrow-scratch-response t))
            (with-current-buffer buffer
              (ollama-buddy--narrow-scratch-response)
              (should (buffer-narrowed-p))
              (should (string-match-p
                       "second dictionary response"
                       (buffer-substring-no-properties
                        (point-min) (point-max))))
              (should-not (string-match-p
                           "first synonym response"
                           (buffer-substring-no-properties
                            (point-min) (point-max)))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (setq ollama-buddy--sessions nil
            ollama-buddy--active-session nil))))

(ert-deftest ollama-buddy-test-narrow-scratch-response-live-grows ()
  "Live narrowing follows the streaming response as it grows."
  (let ((buffer (generate-new-buffer " *ob-scratch-live*"))
        (ollama-buddy-narrow-scratch-response t))
    (unwind-protect
        (with-current-buffer buffer
          (org-mode)
          (insert "* *model* >> PROMPT:\n\nprompt text\n"
                  "** [model: RESPONSE]\n\n")
          (let ((start (copy-marker (point)))
                (session (ollama-buddy--make-session
                          :buffer buffer :name "Scratch" :scratch t)))
            (cl-letf (((symbol-function 'ollama-buddy--session-for-buffer)
                       (lambda (_) session)))
              (insert "part one")
              (ollama-buddy--narrow-scratch-response-live start)
              (should (buffer-narrowed-p))
              (should (equal "part one"
                             (buffer-substring-no-properties
                              (point-min) (point-max))))
              (should-not (string-match-p ">> PROMPT:" (buffer-string)))
              (goto-char (point-max))
              (insert "\npart two")
              (ollama-buddy--narrow-scratch-response-live start)
              (should (equal "part one\npart two"
                             (buffer-substring-no-properties
                              (point-min) (point-max)))))))
      (kill-buffer buffer))))

(ert-deftest ollama-buddy-test-reset-scratch-context ()
  "Scratch role-menu context is cleared unless sharing is enabled."
  (let* ((scratch (ollama-buddy--make-session :name "Scratch" :scratch t))
         (normal (ollama-buddy--make-session :name "Chat" :scratch nil))
         (history (make-hash-table :test 'equal)))
    (puthash "m" '(((role . "user") (content . "old"))) history)
    (let ((ollama-buddy--active-session scratch)
          (ollama-buddy--conversation-history-by-model history)
          (ollama-buddy--current-attachments '((:file "x" :content "y")))
          (ollama-buddy--attachment-history '("x"))
          (ollama-buddy--current-system-prompt "old system")
          (ollama-buddy--current-system-prompt-title "Old")
          (ollama-buddy--current-system-prompt-source "test")
          (ollama-buddy-scratch-share-context nil))
      (ollama-buddy--reset-scratch-context)
      (should (= 0 (hash-table-count
                    ollama-buddy--conversation-history-by-model)))
      (should-not ollama-buddy--current-attachments)
      (should-not ollama-buddy--attachment-history)
      (should-not ollama-buddy--current-system-prompt)
      ;; A normal session is left alone.
      (setq ollama-buddy--active-session normal
            ollama-buddy--current-system-prompt "keep me")
      (ollama-buddy--reset-scratch-context)
      (should (equal "keep me" ollama-buddy--current-system-prompt)))
    ;; Sharing preserves the accumulated history.
    (let ((ollama-buddy--active-session scratch)
          (ollama-buddy--conversation-history-by-model
           (let ((h (make-hash-table :test 'equal)))
             (puthash "m" '(((role . "user") (content . "old"))) h)
             h))
          (ollama-buddy-scratch-share-context t))
      (ollama-buddy--reset-scratch-context)
      (should (= 1 (hash-table-count
                    ollama-buddy--conversation-history-by-model))))))

(ert-deftest ollama-buddy-test-minibuffer-prompt-no-selection-falls-back()
  "Forced in-buffer without a selection falls back to chat."
  :tags '(ui)
  (ollama-buddy-command-test--with-prompt-stubs 'in-buffer "do it"
    (with-temp-buffer
      (insert " ")
      (goto-char (point-min))
      (deactivate-mark)
      (ollama-buddy--menu-minibuffer-prompt)
      (should-not rewrite-args)
      (should scratch-called)
      (should (equal '("do it") send-args)))))

(ert-deftest ollama-buddy-test-compose-in-buffer-system ()
  "The in-buffer system prompt prepends the clean-output tone."
  :tags '(core)
  (let ((ollama-buddy--current-system-prompt nil)
        (tone (cdr (assoc "In-Buffer" ollama-buddy-tone-alist))))
    (should tone)
    (should (equal tone (ollama-buddy--compose-in-buffer-system)))
    (should (equal (concat tone "\n\nbase prompt")
                   (ollama-buddy--compose-in-buffer-system "base prompt")))))

(ert-deftest ollama-buddy-test-remote-model-info-spacing ()
  "Remote model info leaves one blank line before the next prompt."
  (let ((ollama-buddy--chat-buffer (generate-new-buffer " *ob-model-info*"))
        (ollama-buddy--current-model "n:test-model"))
    (unwind-protect
        (with-current-buffer ollama-buddy--chat-buffer
          (org-mode)
          (insert "* *n:test-model* ⚒✦ >> PROMPT: \n")
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) buffer))
                    ((symbol-function 'ollama-buddy--update-status)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--get-provider-label)
                     (lambda (_) "OpenCode Go"))
                    ((symbol-function 'ollama-buddy--get-context-window)
                     (lambda (_) nil))
                    ((symbol-function 'ollama-buddy--model-supports-tools)
                     (lambda (_) t))
                    ((symbol-function 'ollama-buddy--model-supports-vision)
                     (lambda (_) nil))
                    ((symbol-function 'ollama-buddy--model-supports-thinking)
                     (lambda (_) t))
                    ((symbol-function 'ollama-buddy--prepare-prompt-area)
                     (lambda (&rest _)
                       (goto-char (point-max))
                       (insert "\n\n* *n:test-model* >> PROMPT: "))))
            (ollama-buddy--show-remote-model-info "n:test-model"))
          (let ((text (buffer-string)))
            (should (string-match-p
                     "Capabilities: tools, thinking\n\n\\* \\*n:test-model\\* >> PROMPT:"
                     text))
            (should-not (string-match-p
                         "Capabilities: tools, thinking\n\n\n"
                         text))))
      (kill-buffer ollama-buddy--chat-buffer))))

(ert-deftest ollama-buddy-test-menu-model-overrides-survive-role-load ()
  "A :model assignment is reapplied after a role preset is loaded."
  :tags '(ui)
  (let* ((directory (make-temp-file "ob-roles-" t))
         (ollama-buddy-roles-directory directory)
         (ollama-buddy-command-definitions
          '((refactor-code :prompt "default" :action ignore)))
         (ollama-buddy-menu-model-overrides nil)
         (ollama-buddy-roles--current-role "default"))
    (unwind-protect
        (progn
          (ollama-buddy-update-menu-entry
           'refactor-code :model "o:qwen2.5-coder:3b")
          (should
           (equal "o:qwen2.5-coder:3b"
                  (plist-get
                   (cdr (assq 'refactor-code ollama-buddy-command-definitions))
                   :model)))
          (with-temp-file
              (expand-file-name "ollama-buddy--preset__test.el" directory)
            (insert "(setq ollama-buddy-command-definitions\n"
                    "      '((refactor-code :prompt \"role\" :action ignore)\n"
                    "        (other-command :prompt \"other\")))\n"))
          (ollama-buddy-roles--load-role-preset "test")
          (let ((entry (cdr (assq 'refactor-code
                                  ollama-buddy-command-definitions))))
            (should (equal "o:qwen2.5-coder:3b" (plist-get entry :model)))
            (should (equal "role" (plist-get entry :prompt))))
          (should
           (equal "o:qwen2.5-coder:3b"
                  (cdr (assq 'refactor-code
                             ollama-buddy-menu-model-overrides)))))
      (delete-directory directory t))))

(ert-deftest ollama-buddy-test-menu-model-overrides-can-be-cleared ()
  "Setting :model nil removes a stored model override."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((proofread :prompt "Proofread:" :action ignore)))
        (ollama-buddy-menu-model-overrides nil))
    (ollama-buddy-update-menu-entry
     'proofread :model "o:qwen2.5:3b")
    (should (assq 'proofread ollama-buddy-menu-model-overrides))
    (ollama-buddy-update-menu-entry 'proofread :model nil)
    (should-not (assq 'proofread ollama-buddy-menu-model-overrides))
    (should-not
     (plist-get (cdr (assq 'proofread ollama-buddy-command-definitions))
                :model))))

(ert-deftest ollama-buddy-test-apply-menu-model-overrides-direct ()
  "Directly declared overrides are applied to matching commands."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((dictionary-lookup :prompt "Define:" :action ignore)
           (synonym :prompt "Synonyms:" :action ignore)))
        (ollama-buddy-menu-model-overrides
         '((dictionary-lookup . "o:qwen2.5:3b")
           (missing-command . "o:qwen2.5:3b"))))
    (ollama-buddy-apply-menu-model-overrides)
    (should
     (equal "o:qwen2.5:3b"
            (plist-get
             (cdr (assq 'dictionary-lookup ollama-buddy-command-definitions))
             :model)))
    (should-not
     (assq 'missing-command ollama-buddy-command-definitions))))

(provide 'ollama-buddy-command-test)
;;; ollama-buddy-command-test.el ends here
