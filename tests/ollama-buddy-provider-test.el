;;; ollama-buddy-provider-test.el --- Provider registration tests -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;;; Commentary:

;; Tests for synchronous provider handler registration.

;;; Code:

(require 'ert)
(require 'ollama-buddy-core)
(require 'ollama-buddy-provider)

(ert-deftest ollama-buddy-test-provider-create-registers-handler-immediately ()
  "provider-create registers the send handler before any discovery runs."
  :tags '(provider)
  (let ((ollama-buddy--model-handlers (make-hash-table :test 'equal))
        (ollama-buddy-provider--registry (make-hash-table :test 'equal))
        (ollama-buddy--provider-labels nil)
        (ollama-buddy-remote-models nil))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) nil)))
      (ollama-buddy-provider-create
       :name "TestGo"
       :prefix "n:"
       :endpoint "https://example.invalid/v1/chat/completions"
       :api-key "test-key"
       :models-endpoint "https://example.invalid/v1/models"
       :models '("alpha")))
    ;; The handler is registered synchronously, so dispatch and
    ;; validation work before model discovery has produced anything.
    (should (functionp (gethash "n:" ollama-buddy--model-handlers)))
    (let ((ollama-buddy--models-cache nil)
          (ollama-buddy-cloud-models nil))
      (cl-letf (((symbol-function 'ollama-buddy--ollama-running)
                 (lambda () nil)))
        (should (equal "n:alpha"
                       (ollama-buddy--validate-model "n:alpha")))))))

(ert-deftest ollama-buddy-test-remote-header-file-hides-secrets ()
  "Curl header files keep secrets out of argv and use private permissions."
  (let ((file (ollama-buddy-remote--write-header-file
               '(("Authorization" . "Bearer secret-token")
                 ("Content-Type" . "application/json")))))
    (unwind-protect
        (progn
          (should (file-exists-p file))
          (should (zerop (logand (file-modes file) #o077)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p
                     "Authorization: Bearer secret-token"
                     (buffer-string)))
            (should (string-match-p
                     "Content-Type: application/json"
                     (buffer-string)))))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest ollama-buddy-test-provider-model-name-keeps-tags ()
  "Provider prefixes are stripped without losing Ollama tags."
  (require 'ollama-buddy-provider)
  (let ((fake (ollama-buddy-provider--make
               :name "Test" :prefix "t:" :api-type 'openai
               :endpoint "https://example.com" :api-key "k"
               :temperature 0.7 :max-tokens nil)))
    (cl-letf (((symbol-function 'ollama-buddy-provider--get-for-model)
               (lambda (model)
                 (when (string-prefix-p "t:" model) fake))))
      (should (equal "model:tag"
                     (ollama-buddy--get-provider-model-name "t:model:tag")))
      (should (equal "gemma3:4b"
                     (ollama-buddy--get-provider-model-name "gemma3:4b"))))))

(ert-deftest ollama-buddy-test-provider-registration-enables-prefixes ()
  "Registering a provider enables local model prefixes before discovery."
  (let ((ollama-buddy--model-handlers (make-hash-table :test 'equal))
        (ollama-buddy-provider--registry (make-hash-table :test 'equal))
        (ollama-buddy--provider-labels nil)
        (ollama-buddy-remote-models nil))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest _) nil)))
      (ollama-buddy-provider-create
       :name "TestGo"
       :prefix "n:"
       :endpoint "https://example.invalid/v1/chat/completions"
       :api-key "test-key"
       :models-endpoint "https://example.invalid/v1/models"
       :models '("alpha")))
    (should (ollama-buddy--should-use-marker-prefix))
    (should (equal "o:llama3.2:1b"
                   (ollama-buddy--get-full-model-name "llama3.2:1b")))))

(provide 'ollama-buddy-provider-test)
;;; ollama-buddy-provider-test.el ends here
