;;; ollama-buddy-tools-test.el --- Tests for ollama-buddy-tools -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for tool-call progress reporting.  Tool progress belongs in
;; the chat header line, not the minibuffer.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-tools)

(ert-deftest ollama-buddy-tools-test-process-tool-calls-header-only ()
  "Tool progress updates the header line without echoing to the minibuffer."
  (let ((ollama-buddy-tools-unguarded t)
        (ollama-buddy-tools-auto-execute t)
        statuses
        messages)
    (ollama-buddy-tools-register
     'test-header-only
     "Test tool"
     '((type . "object"))
     (lambda (_args) "ok")
     t)
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy--update-status)
                   (lambda (status &rest _)
                     (push status statuses)))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) messages)))
                  ((symbol-function 'ollama-buddy-tools--check-result-size)
                   (lambda (result _name) result)))
          (let ((results
                 (ollama-buddy-tools--process-tool-calls
                  '(((function (name . "test-header-only")
                               (arguments . nil)))))))
            (should (equal "ok" (alist-get 'content (car results))))))
      (cl-letf (((symbol-function 'message) #'ignore))
        (ollama-buddy-tools-unregister 'test-header-only)))
    (should (member "⚒ Running test-header-only…" statuses))
    (should (member "⚒ Tools complete" statuses))
    (should-not
     (seq-some (lambda (msg)
                 (string-match-p
                  "⚒ \\(?:Running\\|Tools complete\\)" msg))
               messages))))

(provide 'ollama-buddy-tools-test)
;;; ollama-buddy-tools-test.el ends here
