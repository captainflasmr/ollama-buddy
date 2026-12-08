;;; ollama-buddy-stream-test.el --- Tests for live Markdown to Org streaming -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;;; Commentary:

;; Tests for `ollama-buddy-stream'.

;;; Code:

(require 'ert)
(require 'ollama-buddy)
(require 'ollama-buddy-stream)

(defun ollama-buddy-stream-test--convert (text &optional level)
  "Convert TEXT with a fresh live converter at LEVEL.
Return the inserted buffer text, including the flushed remainder."
  (with-temp-buffer
    (let ((ollama-buddy-stream--converter
           (ollama-buddy-stream-converter-make :level (or level 2))))
      (insert (ollama-buddy-stream-feed text level))
      (insert (or (ollama-buddy-stream-flush) ""))
      (buffer-string))))

(ert-deftest ollama-buddy-stream-test-converts-complete-lines ()
  "Complete lines are converted to Org as they arrive."
  (should (equal "**** Heading\nSome *bold* and =code=.\n"
                 (ollama-buddy-stream-test--convert
                  "## Heading\nSome **bold** and `code`.\n"))))

(ert-deftest ollama-buddy-stream-test-buffers-partial-lines ()
  "An unfinished line is held until the next newline."
  (with-temp-buffer
    (let ((ollama-buddy-stream--converter
           (ollama-buddy-stream-converter-make :level 2)))
      (should (equal "" (ollama-buddy-stream-feed "Hello")))
      (should (equal "Hello world\n" (ollama-buddy-stream-feed " world\n")))
      (should (equal "" (or (ollama-buddy-stream-flush) ""))))))

(ert-deftest ollama-buddy-stream-test-flushes-partial-line ()
  "The flush emits the unfinished final line."
  (should (equal "A final *bold* line"
                 (ollama-buddy-stream-test--convert "A final **bold** line"))))

(ert-deftest ollama-buddy-stream-test-code-fence-across-chunks ()
  "A fenced code block can span several streamed chunks."
  (with-temp-buffer
    (let ((ollama-buddy-stream--converter
           (ollama-buddy-stream-converter-make :level 2)))
      (should (equal "#+begin_src python\n"
                     (ollama-buddy-stream-feed "```python\n")))
      (should (equal "print('**not bold**')\n"
                     (ollama-buddy-stream-feed "print('**not bold**')\n")))
      (should (equal "#+end_src\n"
                     (ollama-buddy-stream-feed "```\n"))))))

(ert-deftest ollama-buddy-stream-test-flush-closes-open-fence ()
  "Flushing an unfinished response closes an open source block."
  (should (equal "#+begin_src elisp\n(+ 1 2)\n#+end_src"
                 (ollama-buddy-stream-test--convert
                  "```elisp\n(+ 1 2)"))))

(ert-deftest ollama-buddy-stream-test-chunk-boundaries-do-not-matter ()
  "Feeding one character at a time gives the same Org as one chunk."
  (let* ((text "## Heading\n\n- one\n- two **bold**\n\n```sh\necho hi\n```\nLast")
         (whole (ollama-buddy-stream-test--convert text)))
    (with-temp-buffer
      (let ((ollama-buddy-stream--converter
             (ollama-buddy-stream-converter-make :level 2)))
        (dolist (char (string-to-list text))
          (insert (ollama-buddy-stream-feed (char-to-string char))))
        (insert (or (ollama-buddy-stream-flush) "")))
      (should (equal whole (buffer-string))))))

(ert-deftest ollama-buddy-stream-test-collapses-blank-lines ()
  "Runs of blank lines outside code blocks collapse to one."
  (should (equal "a\n\nb\n"
                 (ollama-buddy-stream-test--convert "a\n\n\nb\n"))))

(ert-deftest ollama-buddy-stream-test-links-lists-quotes-rules ()
  "Links, lists, quotes and horizontal rules are converted."
  (should (equal "- [[https://example.com][link]]\n: quoted\n-----\n"
                 (ollama-buddy-stream-test--convert
                  "- [link](https://example.com)\n> quoted\n---\n"))))

(ert-deftest ollama-buddy-stream-test-heading-level ()
  "The heading level offset follows the response or thought heading."
  (should (equal "***** Heading\n"
                 (ollama-buddy-stream-test--convert "## Heading\n" 3)))
  (with-temp-buffer
    (let ((ollama-buddy-stream--converter
           (ollama-buddy-stream-converter-make :level 2)))
      (should (equal "**** Heading\n"
                     (ollama-buddy-stream-feed "## Heading\n")))
      (ollama-buddy-stream-set-level 3)
      (should (equal "***** Heading\n"
                     (ollama-buddy-stream-feed "## Heading\n"))))))

(ert-deftest ollama-buddy-stream-test-insert-helper-uses-live-conversion ()
  "The insert helper converts only when both options are enabled."
  (let ((ollama-buddy-stream-live-conversion t)
        (ollama-buddy-convert-markdown-to-org t))
    (with-temp-buffer
      (ollama-buddy-stream-start 2)
      (ollama-buddy-stream-insert-text "## Head")
      (should (equal "" (buffer-string)))
      (ollama-buddy-stream-insert-text "ing\nText")
      (should (equal "**** Heading\n" (buffer-string)))
      (ollama-buddy-stream-flush-insert)
      (should (equal "**** Heading\nText" (buffer-string)))
      (should (ollama-buddy-stream-used-p)))))

(ert-deftest ollama-buddy-stream-test-insert-helper-passes-through-when-off ()
  "The insert helper leaves text untouched when disabled."
  (let ((ollama-buddy-stream-live-conversion nil)
        (ollama-buddy-convert-markdown-to-org t))
    (with-temp-buffer
      (ollama-buddy-stream-start 2)
      (ollama-buddy-stream-insert-text "## Heading\n")
      (should (equal "## Heading\n" (buffer-string)))
      (should-not (ollama-buddy-stream-used-p)))))

(ert-deftest ollama-buddy-stream-test-shadow-buffer-mirrors-raw-text ()
  "Raw chunks reach the shadow buffer before line conversion."
  (let ((ollama-buddy-stream-live-conversion t)
        (ollama-buddy-convert-markdown-to-org t)
        (ollama-buddy-stream-shadow-buffer t)
        (chat (generate-new-buffer " *ob-shadow-chat*")))
    (unwind-protect
        (with-current-buffer chat
          (org-mode)
          (ollama-buddy-stream-start 2)
          (ollama-buddy-stream-insert-text
           "## Heading\nSome **bold**")
          (let ((shadow (get-buffer
                         (ollama-buddy-stream--shadow-name chat))))
            (should shadow)
            (with-current-buffer shadow
              ;; The unfinished Markdown line is visible immediately.
              (should (equal "## Heading\nSome **bold**"
                             (buffer-string))))
            ;; The chat buffer has only the converted complete line.
            (should (equal "**** Heading\n" (buffer-string)))))
      (when-let* ((shadow (get-buffer
                           (ollama-buddy-stream--shadow-name chat))))
        (kill-buffer shadow))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-stream-test-inline-shadow-preview ()
  "The unfinished raw line is previewed inline with the shadow face."
  (let ((ollama-buddy-stream-live-conversion t)
        (ollama-buddy-convert-markdown-to-org t)
        (ollama-buddy-stream-shadow-buffer t)
        (chat (generate-new-buffer " *ob-inline-shadow*")))
    (unwind-protect
        (with-current-buffer chat
          (org-mode)
          (ollama-buddy-stream-start 2)
          (ollama-buddy-stream-insert-text
           "## Heading\nSome **bold**")
          ;; Only the converted complete line is real buffer text.
          (should (equal "**** Heading\n" (buffer-string)))
          (let ((overlay ollama-buddy-stream--inline-overlay))
            (should (overlayp overlay))
            (should (equal "Some **bold**"
                           (substring-no-properties
                            (overlay-get overlay 'after-string))))
            (should (eq 'shadow
                        (get-text-property
                         0 'face (overlay-get overlay 'after-string)))))
          ;; The newline converts the line and removes the preview.
          (ollama-buddy-stream-insert-text " text\n")
          (should (equal "**** Heading\nSome *bold* text\n"
                         (buffer-string)))
          (should-not ollama-buddy-stream--inline-overlay))
      (when-let* ((shadow (get-buffer
                           (ollama-buddy-stream--shadow-name chat))))
        (kill-buffer shadow))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-stream-test-inline-shadow-flush ()
  "Flushing a final line removes the inline preview."
  (let ((ollama-buddy-stream-live-conversion t)
        (ollama-buddy-convert-markdown-to-org t)
        (ollama-buddy-stream-shadow-buffer t)
        (chat (generate-new-buffer " *ob-inline-flush*")))
    (unwind-protect
        (with-current-buffer chat
          (org-mode)
          (ollama-buddy-stream-start 2)
          (ollama-buddy-stream-insert-text "final **line**")
          (should (overlayp ollama-buddy-stream--inline-overlay))
          (ollama-buddy-stream-flush-insert)
          (should (equal "final *line*" (buffer-string)))
          (should-not ollama-buddy-stream--inline-overlay))
      (when-let* ((shadow (get-buffer
                           (ollama-buddy-stream--shadow-name chat))))
        (kill-buffer shadow))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-stream-test-shadow-buffer-clears-on-start ()
  "Starting a new response clears the previous raw shadow text."
  (let ((ollama-buddy-stream-live-conversion t)
        (ollama-buddy-convert-markdown-to-org t)
        (ollama-buddy-stream-shadow-buffer t)
        (chat (generate-new-buffer " *ob-shadow-reset*")))
    (unwind-protect
        (with-current-buffer chat
          (org-mode)
          (ollama-buddy-stream-start 2)
          (ollama-buddy-stream-insert-text "first raw chunk")
          (ollama-buddy-stream-start 2)
          (let ((shadow (get-buffer
                         (ollama-buddy-stream--shadow-name chat))))
            (should shadow)
            (with-current-buffer shadow
              (should (equal "" (buffer-string))))))
      (when-let* ((shadow (get-buffer
                           (ollama-buddy-stream--shadow-name chat))))
        (kill-buffer shadow))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-stream-test-shadow-buffer-inactive-without-live ()
  "The shadow buffer is not created when live conversion is off."
  (let ((ollama-buddy-stream-live-conversion nil)
        (ollama-buddy-convert-markdown-to-org t)
        (ollama-buddy-stream-shadow-buffer t)
        (chat (generate-new-buffer " *ob-shadow-off*")))
    (unwind-protect
        (with-current-buffer chat
          (org-mode)
          (ollama-buddy-stream-start 2)
          (ollama-buddy-stream-insert-text "raw chunk")
          (should-not (get-buffer
                       (ollama-buddy-stream--shadow-name chat))))
      (when-let* ((shadow (get-buffer
                           (ollama-buddy-stream--shadow-name chat))))
        (kill-buffer shadow))
      (kill-buffer chat))))

(ert-deftest ollama-buddy-stream-test-local-stream-live-conversion ()
  "The local stream inserts Org as tokens arrive and does not reconvert."
  (let* ((ollama-buddy--chat-buffer (generate-new-buffer " *test-live-org*"))
         (ollama-buddy-stream-live-conversion t)
         (ollama-buddy-convert-markdown-to-org t)
         (ollama-buddy-collapse-thinking nil)
         (ollama-buddy-hide-reasoning nil)
         (ollama-buddy--current-model "test-model")
         (ollama-buddy--current-original-model "test-model")
         (ollama-buddy--current-has-images nil)
         (ollama-buddy--header-inserted-p t)
         (ollama-buddy--current-token-count 0)
         (ollama-buddy--current-token-start-time nil)
         (ollama-buddy--token-update-timer nil)
         (ollama-buddy--current-response "")
         (ollama-buddy--current-tool-calls nil)
         (ollama-buddy--tool-call-iteration 0)
         (ollama-buddy--in-reasoning-section nil)
         (ollama-buddy--reasoning-skip-newlines nil)
         (ollama-buddy--thinking-api-active nil)
         (ollama-buddy--last-response-metrics nil)
         (ollama-buddy--token-usage-history nil)
         (ollama-buddy--response-wait-duration 0)
         (ollama-buddy-default-register ?z)
         (inserted nil))
    (unwind-protect
        (progn
          (with-current-buffer ollama-buddy--chat-buffer
            (org-mode)
            (insert "** [test-model: RESPONSE]\n\n")
            (setq ollama-buddy--response-start-position (copy-marker (point-max))
                  ollama-buddy--turn-start-position (copy-marker (point-max))))
          (ollama-buddy-stream-start 2)
          (cl-letf (((symbol-function 'run-with-timer)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-token-rate-display)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-status)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--narrow-scratch-response-live)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--narrow-scratch-response)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--prepare-prompt-area)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--insert-response-properties)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-context-from-metrics)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--trim-token-history)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--autosave-transcript)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--add-to-history)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--maybe-goto-prompt)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--cancel-response-wait-timer)
                     (lambda (&rest _) nil)))
            (dolist (chunk '("## Heading\n"
                             "Some **bold**"
                             " and `code`.\n"
                             "```sh\n"
                             "echo hi\n"
                             "```\n"))
              (ollama-buddy--stream-process-json
               `((message . ((content . ,chunk))))))
            (ollama-buddy--stream-process-json
             '((message . ((content . ""))) (done . t))))
          (with-current-buffer ollama-buddy--chat-buffer
            (setq inserted (buffer-string)))
          (should (string-match-p "\\*\\*\\*\\* Heading" inserted))
          (should (string-match-p "Some \\*bold\\* and =code=\\." inserted))
          (should (string-match-p "#\\+begin_src sh\necho hi\n#\\+end_src"
                                  inserted))
          (should-not (string-match-p "## Heading" inserted))
          (should-not (string-match-p "\\*\\*bold\\*\\*" inserted))
          (should-not (string-match-p "```" inserted)))
      (ignore-errors (kill-buffer ollama-buddy--chat-buffer)))))

(ert-deftest ollama-buddy-stream-test-restore-window-preserves-user-point ()
  "Streaming does not drag the cursor back to the output tail."
  (let ((buffer (get-buffer-create " *ollama-buddy-stream-window-test*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "first line\nsecond line\nthird line\n"))
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (set-window-point (selected-window) (point-min))
            (let ((old-point (window-point (selected-window)))
                  (old-start (window-start (selected-window))))
              (goto-char (point-max))
              (insert "streamed line\n")
              (let ((ollama-buddy-auto-scroll t))
                (ollama-buddy--stream-restore-window
                 (selected-window) old-point old-start nil))
              (should (= old-point (window-point (selected-window))))))
          (with-current-buffer buffer
            (goto-char (point-max))
            (set-window-point (selected-window) (point-max))
            (let ((old-point (window-point (selected-window)))
                  (old-start (window-start (selected-window))))
              (insert "more streamed text\n")
              (let ((ollama-buddy-auto-scroll t))
                (ollama-buddy--stream-restore-window
                 (selected-window) old-point old-start t))
              (should (= (point-max) (window-point (selected-window)))))))
      (kill-buffer buffer))))

(ert-deftest ollama-buddy-stream-test-streaming-keeps-user-point ()
  "Streaming follows output only while the cursor is at the tail."
  (let* ((chat (generate-new-buffer " *ob-stream-point*"))
         (ollama-buddy--chat-buffer chat)
         (ollama-buddy-auto-scroll t)
         (ollama-buddy-stream-live-conversion nil)
         (ollama-buddy-collapse-thinking nil)
         (ollama-buddy-hide-reasoning nil)
         (ollama-buddy--current-model "test-model")
         (ollama-buddy--current-original-model "test-model")
         (ollama-buddy--current-has-images nil)
         (ollama-buddy--header-inserted-p t)
         (ollama-buddy--current-token-count 0)
         (ollama-buddy--current-token-start-time nil)
         (ollama-buddy--token-update-timer nil)
         (ollama-buddy--current-response "")
         (ollama-buddy--current-tool-calls nil)
         (ollama-buddy--tool-call-iteration 0)
         (ollama-buddy--in-reasoning-section nil)
         (ollama-buddy--reasoning-skip-newlines nil)
         (ollama-buddy--thinking-api-active nil)
         (ollama-buddy--last-response-metrics nil)
         (ollama-buddy--token-usage-history nil)
         (ollama-buddy--response-wait-duration 0)
         (ollama-buddy-default-register ?z))
    (unwind-protect
        (progn
          (with-current-buffer chat
            (org-mode)
            (insert "** [test-model: RESPONSE]\n\n")
            (setq ollama-buddy--response-start-position (copy-marker (point-max))
                  ollama-buddy--turn-start-position (copy-marker (point-max))))
          (set-window-buffer (selected-window) chat)
          (cl-letf (((symbol-function 'run-with-timer)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-token-rate-display)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-status)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--narrow-scratch-response-live)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--narrow-scratch-response)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--prepare-prompt-area)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--insert-response-properties)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--update-context-from-metrics)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--trim-token-history)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--autosave-transcript)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--add-to-history)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--maybe-goto-prompt)
                     (lambda (&rest _) nil))
                    ((symbol-function 'ollama-buddy--cancel-response-wait-timer)
                     (lambda (&rest _) nil)))
            (with-current-buffer chat
              (set-window-point (selected-window) (point-min))
              (let ((before (window-point (selected-window))))
                (ollama-buddy--stream-process-json
                 '((message . ((content . "Hello")))))
                (should (= before (window-point (selected-window))))))
            (with-current-buffer chat
              (set-window-point (selected-window) (point-max))
              (ollama-buddy--stream-process-json
               '((message . ((content . " world")))))
              (should (= (point-max) (window-point (selected-window)))))))
      (kill-buffer chat))))

(provide 'ollama-buddy-stream-test)
;;; ollama-buddy-stream-test.el ends here
