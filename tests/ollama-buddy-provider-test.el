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

(ert-deftest ollama-buddy-test-provider-completion-payloads ()
  "Completion payloads follow each provider's API shape."
  (let ((openai (ollama-buddy-provider--completion-payload
                 'openai "deepseek-v4.1-flash" "before" "after" 80))
        (claude (ollama-buddy-provider--completion-payload
                 'claude "claude-sonnet-4" "before" "after" 80))
        (gemini (ollama-buddy-provider--completion-payload
                 'gemini "gemini-2.5-pro" "before" "after" 80)))
    (should (equal "deepseek-v4.1-flash" (alist-get 'model openai)))
    (should (= 80 (alist-get 'max_tokens openai)))
    (should (eq :json-false (alist-get 'stream openai)))
    (should (equal "none" (alist-get 'reasoning_effort openai)))
    (should (= 2 (length (alist-get 'messages openai))))
    (should (equal "system"
                   (alist-get 'role (aref (alist-get 'messages openai) 0))))
    (should-not
     (alist-get 'reasoning_effort
                (ollama-buddy-provider--completion-payload
                 'openai "gpt-4o" "before" "after" 80)))

    (should (equal "claude-sonnet-4" (alist-get 'model claude)))
    (should (stringp (alist-get 'system claude)))
    (should (= 1 (length (alist-get 'messages claude))))

    (should (alist-get 'systemInstruction gemini))
    (should (= 1 (length (alist-get 'contents gemini))))
    (should (= 80 (alist-get 'maxOutputTokens
                             (alist-get 'generationConfig gemini))))))

(ert-deftest ollama-buddy-test-provider-completion-extract-response ()
  "Completion text is extracted from each provider's response shape."
  (should
   (equal "next line"
          (ollama-buddy-provider--completion-extract-response
           'openai
           '((choices . [((message . ((content . "next line"))))])))))
  (should
   (equal "next line"
          (ollama-buddy-provider--completion-extract-response
           'claude
           '((content . [((type . "text") (text . "next line"))])))))
  (should
   (equal "next line"
          (ollama-buddy-provider--completion-extract-response
           'gemini
           '((candidates . [((content . ((parts . [((text . "next line"))]))))]))))))

(ert-deftest ollama-buddy-test-provider-completion-dispatch ()
  "Only registered provider models are handled by the completion API."
  (let* ((provider (ollama-buddy-provider--make
                    :name "TestGo" :prefix "n:" :api-type 'openai
                    :endpoint "https://example.invalid/v1/chat/completions"
                    :api-key "test-key" :temperature 0 :max-tokens nil
                    :default-model "deepseek-v4.1-flash"))
         (registry (make-hash-table :test 'equal))
         (captured nil))
    (puthash "n:" provider registry)
    (let ((ollama-buddy-provider--registry registry))
      (cl-letf (((symbol-function 'ollama-buddy-provider--completion-request)
                 (lambda (prov model prefix suffix max-tokens callback)
                   (setq captured (list prov model prefix suffix
                                        max-tokens callback)))))
        (should (ollama-buddy-provider-completion
                 "n:deepseek-v4.1-flash" "before" "after" 80 #'ignore))
        (should (eq provider (nth 0 captured)))
        (should (equal "n:deepseek-v4.1-flash" (nth 1 captured)))
        (should (equal "before" (nth 2 captured)))
        (should (equal "after" (nth 3 captured)))
        (should (= 80 (nth 4 captured)))
        (should (functionp (nth 5 captured))))
      (should-not (ollama-buddy-provider-completion
                   "local-model" "before" "after" 80 #'ignore)))))

(ert-deftest ollama-buddy-test-provider-completion-request-callback ()
  "A provider completion parses the HTTP response and calls back."
  (let* ((provider (ollama-buddy-provider--make
                    :name "TestGo" :prefix "n:" :api-type 'openai
                    :endpoint "https://example.invalid/v1/chat/completions"
                    :api-key "test-key" :temperature 0 :max-tokens nil
                    :default-model "deepseek-v4.1-flash"))
         (registry (make-hash-table :test 'equal))
         (request-url nil)
         (result nil))
    (puthash "n:" provider registry)
    (let ((ollama-buddy-provider--registry registry))
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (url callback &rest _)
                   (setq request-url url)
                   (with-temp-buffer
                     (insert "HTTP/1.1 200 OK\r\n\r\n")
                     (insert "{\"choices\":[{\"message\":{\"content\":\"next line\"}}]}")
                     (funcall callback nil))
                   nil)))
        (should
         (ollama-buddy-provider-completion
          "n:deepseek-v4.1-flash" "before" "after" 80
          (lambda (content error)
            (setq result (cons content error)))))
        (should (equal "https://example.invalid/v1/chat/completions"
                       request-url))
        (should (equal "next line" (car result)))
        (should-not (cdr result))))))

(provide 'ollama-buddy-provider-test)
;;; ollama-buddy-provider-test.el ends here
