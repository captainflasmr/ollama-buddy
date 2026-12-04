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

(provide 'ollama-buddy-command-test)
;;; ollama-buddy-command-test.el ends here
