;;; ollama-buddy-rewrite-test.el --- Tests for in-buffer rewrite -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; Offline ERT tests for the in-buffer rewrite request builder.  These
;; cover the remote-provider shapes so commands such as `proofread' work
;; with prefixed models (e.g. OpenCode Go's "n:deepseek-v4.1-flash").

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-provider)
(require 'ollama-buddy-rewrite)

(defun ollama-buddy-rewrite-test--provider (api-type endpoint)
  "Return a provider struct for API-TYPE using ENDPOINT."
  (ollama-buddy-provider--make
   :name "Test"
   :prefix "t:"
   :api-type api-type
   :api-key "test-key"
   :endpoint endpoint
   :temperature 0.5
   :max-tokens nil))

(defun ollama-buddy-rewrite-test--json (string)
  "Parse JSON STRING into an alist."
  (let ((json-object-type 'alist)
        (json-array-type 'vector)
        (json-key-type 'symbol))
    (json-read-from-string string)))

(ert-deftest ollama-buddy-rewrite-test-openai-shape ()
  "Remote rewrite builds an OpenAI-compatible streaming request."
  (let* ((provider (ollama-buddy-rewrite-test--provider
                    'openai "https://example.com/v1/chat/completions"))
         (parts (ollama-buddy-rewrite--remote-request-parts
                 provider "t:test-model" "SYS" "USR"))
         (headers (nth 1 parts))
         (body (ollama-buddy-rewrite-test--json (nth 2 parts))))
    (should (equal (nth 0 parts) "https://example.com/v1/chat/completions"))
    (should (eq (nth 3 parts)
                #'ollama-buddy-remote--openai-extract-content))
    (should (equal (cdr (assoc "Authorization" headers))
                   "Bearer test-key"))
    (should (equal (alist-get 'model body) "test-model"))
    (should (eq (alist-get 'stream body) t))
    (should (= (length (alist-get 'messages body)) 2))
    (should (equal (alist-get 'role (aref (alist-get 'messages body) 0))
                   "system"))))

(ert-deftest ollama-buddy-rewrite-test-claude-shape ()
  "Remote rewrite builds an Anthropic streaming request."
  (let* ((provider (ollama-buddy-rewrite-test--provider
                    'claude "https://example.com/v1/messages"))
         (parts (ollama-buddy-rewrite--remote-request-parts
                 provider "t:test-model" "SYS" "USR"))
         (headers (nth 1 parts))
         (body (ollama-buddy-rewrite-test--json (nth 2 parts))))
    (should (eq (nth 3 parts)
                #'ollama-buddy-remote--claude-extract-content))
    (should (equal (cdr (assoc "anthropic-version" headers)) "2023-06-01"))
    (should (equal (alist-get 'system body) "SYS"))
    (should (eq (alist-get 'stream body) t))
    ;; Claude messages are a single user turn; the system prompt is top-level.
    (should (= (length (alist-get 'messages body)) 1))))

(ert-deftest ollama-buddy-rewrite-test-gemini-shape ()
  "Remote rewrite builds a Gemini streaming request."
  (let* ((provider (ollama-buddy-rewrite-test--provider
                    'gemini
                    "https://example.com/v1beta/models/%s:generateContent"))
         (parts (ollama-buddy-rewrite--remote-request-parts
                 provider "t:test-model" "SYS" "USR"))
         (endpoint (nth 0 parts))
         (headers (nth 1 parts))
         (body (ollama-buddy-rewrite-test--json (nth 2 parts))))
    (should (string-match-p
             (regexp-quote ":streamGenerateContent?alt=sse")
             endpoint))
    (should-not (string-match-p "key=" endpoint))
    (should (string-match-p "test-model" endpoint))
    (should (equal (cdr (assoc "x-goog-api-key" headers)) "test-key"))
    (should (eq (nth 3 parts)
                #'ollama-buddy-remote--gemini-extract-content))
    (should (alist-get 'systemInstruction body))
    (should (alist-get 'contents body))))

(ert-deftest ollama-buddy-rewrite-test-empty-response-restores-original ()
  "An empty stream restores the original instead of accepting the placeholder."
  (with-temp-buffer
    (insert "ORIGINAL")
    (let ((original (buffer-string))
          (start (copy-marker (point-min) nil)))
      (delete-region (point-min) (point-max))
      (insert "[Rewriting...]")
      (let ((end (copy-marker (point-max) t)))
        (setq ollama-buddy--rewrite-state
              (list :source-buffer (current-buffer)
                    :start-marker start
                    :end-marker end
                    :original-text original
                    :first-content t
                    :was-modified nil))
        (unwind-protect
            (progn
              (ollama-buddy--rewrite-complete)
              (should (equal original (buffer-string)))
              (should-not ollama-buddy--rewrite-state))
          (setq ollama-buddy--rewrite-state nil)
          (when (markerp start) (set-marker start nil))
          (when (markerp end) (set-marker end nil)))))))

(ert-deftest ollama-buddy-rewrite-test-http-error-captured ()
  "A non-2xx response is recorded for the sentinel failure path."
  (let ((proc (make-pipe-process :name "ob-rewrite-test" :noquery t)))
    (unwind-protect
        (progn
          (ollama-buddy--rewrite-filter
           proc
           (concat "HTTP/1.1 500 Internal Server Error\r\n"
                   "Content-Type: application/json\r\n\r\n"
                   "{\"error\":\"boom\"}\n"))
          (should (equal 500 (process-get proc :http-error)))
          (should (string-match-p "boom" (process-get proc :http-body))))
      (delete-process proc))))

(ert-deftest ollama-buddy-rewrite-test-format-error ()
  "API error bodies are reduced to a readable message."
  (should (equal (ollama-buddy-rewrite--format-error
                  "{\"error\":{\"message\":\"Invalid credential\"}}")
                 "Invalid credential"))
  (should (equal (ollama-buddy-rewrite--format-error "plain failure")
                 "plain failure")))

(ert-deftest ollama-buddy-rewrite-test-overlay-preserves-unrelated-overlays ()
  "Rewrite styling uses its own overlay and leaves other overlays alone."
  (with-temp-buffer
    (insert "old")
    (let ((start (copy-marker (point-min) nil)))
      (delete-region (point-min) (point-max))
      (insert "[Rewriting...]")
      (let ((end (copy-marker (point-max) t))
            (unrelated nil))
        (setq ollama-buddy--rewrite-state
              (list :source-buffer (current-buffer)
                    :start-marker start
                    :end-marker end
                    :original-text "old"
                    :first-content t
                    :was-modified nil))
        (unwind-protect
            (progn
              (ollama-buddy--rewrite-insert-content "new")
              (should (equal "new" (buffer-string)))
              (should (overlayp (plist-get ollama-buddy--rewrite-state :overlay)))
              (should-not (get-text-property (point-min) 'face))
              (setq unrelated (make-overlay (point-min) (point-max)))
              (overlay-put unrelated 'my-test-property t)
              (ollama-buddy-rewrite-accept)
              (should (overlay-buffer unrelated))
              (should-not ollama-buddy--rewrite-state))
          (setq ollama-buddy--rewrite-state nil)
          (when (and unrelated (overlay-buffer unrelated))
            (delete-overlay unrelated))
          (when (markerp start) (set-marker start nil))
          (when (markerp end) (set-marker end nil)))))))

(ert-deftest ollama-buddy-rewrite-test-diff-skips-refine-for-large-regions ()
  "Large rewrites skip synchronous smerge refinement."
  (let ((ollama-buddy-rewrite-refine-max-chars 0)
        (ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil)
        (refined nil)
        (shown-message nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil))
      (cl-letf (((symbol-function 'smerge-refine-regions)
                 (lambda (&rest _) (setq refined t)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq shown-message (apply #'format format-string args)))))
        (ollama-buddy-rewrite-show-diff))
      (should-not refined)
      (should (string-match-p "── Original" (buffer-string)))
      (should (string-match-p "word highlighting skipped" shown-message)))))

(ert-deftest ollama-buddy-rewrite-test-diff-shown-on-complete ()
  "The inline diff appears automatically when a rewrite completes."
  (let ((ollama-buddy-rewrite-show-diff-on-complete t)
        (ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil))
      (ollama-buddy--rewrite-complete)
      (should (string-match-p "── Original" (buffer-string)))
      (should (string-match-p "old text" (buffer-string)))
      (should (markerp (plist-get ollama-buddy--rewrite-state :diff-end-marker))))))

(ert-deftest ollama-buddy-rewrite-test-diff-disabled-on-complete ()
  "No inline diff is shown when the option is disabled."
  (let ((ollama-buddy-rewrite-show-diff-on-complete nil)
        (ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil))
      (ollama-buddy--rewrite-complete)
      (should-not (string-match-p "── Original" (buffer-string)))
      (should-not (plist-get ollama-buddy--rewrite-state :diff-end-marker)))))

(ert-deftest ollama-buddy-rewrite-test-reject-clears-modified-flag ()
  "Rejecting a rewrite restores the buffer's pre-rewrite modified state."
  (let ((ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil
                  :was-modified nil))
      (ollama-buddy-rewrite-reject)
      (should (equal "old text" (buffer-string)))
      (should-not (buffer-modified-p)))))

(ert-deftest ollama-buddy-rewrite-test-reject-keeps-modified-flag ()
  "Rejecting in an already-modified buffer keeps it flagged as modified."
  (let ((ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil
                  :was-modified t))
      (ollama-buddy-rewrite-reject)
      (should (equal "old text" (buffer-string)))
      (should (buffer-modified-p)))))

(ert-deftest ollama-buddy-rewrite-test-fail-restores-modified-state ()
  "A failed rewrite restores the buffer's pre-rewrite modified state."
  (let ((ollama-buddy--rewrite-process nil)
        (ollama-buddy--rewrite-state nil))
    (with-temp-buffer
      (insert "new text")
      (setq ollama-buddy--rewrite-state
            (list :source-buffer (current-buffer)
                  :start-marker (copy-marker (point-min))
                  :end-marker (copy-marker (point-max) t)
                  :original-text "old text"
                  :first-content nil
                  :diff-end-marker nil
                  :was-modified nil))
      (ollama-buddy-rewrite--fail "test failure")
      (should (equal "old text" (buffer-string)))
      (should-not (buffer-modified-p)))))

(provide 'ollama-buddy-rewrite-test)
;;; ollama-buddy-rewrite-test.el ends here
