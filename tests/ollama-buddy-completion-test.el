;;; ollama-buddy-completion-test.el --- Tests for inline completion -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for local/remote inline completion dispatch.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-completion)
(require 'ollama-buddy-provider)

(ert-deftest ollama-buddy-test-completion-model-keeps-provider-prefix ()
  "The completion model keeps a remote provider prefix."
  (let ((ollama-buddy-completion-model "n:deepseek-v4.1-flash"))
    (should (equal "n:deepseek-v4.1-flash"
                   (ollama-buddy-completion--model)))))

(ert-deftest ollama-buddy-test-completion-ignores-thinking-only-response ()
  "Reasoning text is not treated as a code completion."
  (let ((raw (concat "HTTP/1.1 200 OK\r\n\r\n"
                     "{\"response\":\"\",\"thinking\":\"reasoning\",\"done\":true}\n")))
    (should (equal '("" . t)
                   (ollama-buddy-completion--extract-text raw)))))

(ert-deftest ollama-buddy-test-completion-fence-only-response-is-empty ()
  "A response containing only a code fence is not displayed."
  (with-temp-buffer
    (insert "code")
    (setq ollama-buddy-completion--position (point-max))
    (should-not (ollama-buddy-completion--show "```\n"))
    (should-not (overlayp ollama-buddy-completion--overlay))))

(ert-deftest ollama-buddy-test-completion-remote-dispatch ()
  "Provider-prefixed completion models go through the provider API."
  (with-temp-buffer
    (insert "before line\n")
    (let ((ollama-buddy-completion-model "n:deepseek-v4.1-flash")
          (ollama-buddy-completion-context-lines 10)
          (ollama-buddy-completion-suffix-lines 10)
          (captured nil))
      (cl-letf (((symbol-function 'ollama-buddy-provider-completion)
                 (lambda (model prefix suffix max-tokens callback)
                   (setq captured (list model prefix suffix max-tokens))
                   (funcall callback "next line" nil)
                   t)))
        (ollama-buddy-completion--do-trigger)
        (should (equal "n:deepseek-v4.1-flash" (nth 0 captured)))
        (should (string-match-p "before line" (nth 1 captured)))
        (should (= 80 (nth 3 captured)))
        (should (equal "next line" ollama-buddy-completion--text))
        (should (overlayp ollama-buddy-completion--overlay))))))

(ert-deftest ollama-buddy-test-completion-pre-command-cancels-pending ()
  "A non-accept command cancels an in-flight remote completion."
  (with-temp-buffer
    (setq ollama-buddy-completion--remote-pending t)
    (let ((this-command 'self-insert-command)
          (before ollama-buddy-completion--request-id))
      (ollama-buddy-completion--pre-command)
      (should-not ollama-buddy-completion--remote-pending)
      (should (> ollama-buddy-completion--request-id before)))))

(ert-deftest ollama-buddy-test-completion-local-fallback ()
  "Unhandled models fall back to the local Ollama request path."
  (with-temp-buffer
    (insert "before line\n")
    (let ((ollama-buddy-completion-model "tinyllama:latest")
          (ollama-buddy-completion-context-lines 10)
          (ollama-buddy-completion-suffix-lines 10)
          (captured nil))
      (cl-letf (((symbol-function 'ollama-buddy-provider-completion)
                 (lambda (&rest _) nil))
                ((symbol-function 'ollama-buddy-completion--request-local)
                 (lambda (&rest args)
                   (setq captured args))))
        (ollama-buddy-completion--do-trigger)
        (should captured)
        (should (equal "tinyllama:latest" (nth 0 captured)))))))

(provide 'ollama-buddy-completion-test)
;;; ollama-buddy-completion-test.el ends here
