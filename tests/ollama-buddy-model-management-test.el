;;; ollama-buddy-model-management-test.el --- Model management tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'ollama-buddy)

(ert-deftest ollama-buddy-test-model-management-provider-groups ()
  "Model management groups models by provider like the intro."
  (let ((ollama-buddy-remote-models
         '("p:gpt-4o" "p:gpt-4.1" "n:deepseek-v4.1-flash"))
        (ollama-buddy-cloud-models '("qwen3-coder:480b-cloud"))
        (ollama-buddy-airplane-mode nil)
        (ollama-buddy-marker-prefix "o:")
        (ollama-buddy-cloud-marker-prefix "u:")
        (ollama-buddy--model-letters nil)
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy--get-models)
                   (lambda (&rest _) '("llama3.2:1b" "qwen3:8b")))
                  ((symbol-function 'ollama-buddy--get-running-models)
                   (lambda (&rest _) nil))
                  ((symbol-function 'ollama-buddy--ensure-cloud-models)
                   (lambda (&rest _) nil))
                  ((symbol-function 'ollama-buddy--get-enabled-external-providers)
                   (lambda ()
                     '("p: Copilot (2)" "n: OpenCode Go (1)")))
                  ((symbol-function 'ollama-buddy--detect-available-agents)
                   (lambda (&rest _) nil))
                  ((symbol-function 'ollama-buddy--fetch-model-capabilities-async)
                   (lambda (&rest _) nil))
                  ((symbol-function 'display-buffer)
                   (lambda (&rest _) nil))
                  ((symbol-function 'ollama-buddy--model-supports-tools)
                   (lambda (_) t))
                  ((symbol-function 'ollama-buddy--model-supports-vision)
                   (lambda (_) nil))
                  ((symbol-function 'ollama-buddy--model-supports-thinking)
                   (lambda (_) nil)))
          (puthash "llama3.2:1b" '((size . 2147483648))
                   ollama-buddy--models-metadata-cache)
          (puthash "qwen3:8b" '((size . 5368709120))
                   ollama-buddy--models-metadata-cache)
          (ollama-buddy-manage-models)
          (with-current-buffer "*Ollama Models Management*"
            (let ((text (buffer-string)))
              (should (string-match-p "\\* Providers" text))
              (should (string-match-p "\\*\\* Ollama" text))
              (should (string-match-p "\\*\\*\\* o: Local \\[2\\]" text))
              (should (string-match-p "\\*\\*\\* u: Cloud \\[1\\]" text))
              (should (string-match-p "\\*\\* p: Copilot \\[2\\]" text))
              (should (string-match-p
                       "\\*\\* n: OpenCode Go \\[1\\]" text))
              ;; Local rows keep Ollama-specific actions.
              (should (string-match-p "Pull" text))
              (should (string-match-p "Copy" text))
              (should (string-match-p "Delete" text))
              (should (string-match-p "2.0 GB" text))
              (should (string-match-p "5.0 GB" text))
              ;; External rows expose only Select and Info.
              (let* ((start (string-match "\\*\\* p: Copilot" text))
                     (end (string-match "\\*\\* n: OpenCode Go" text))
                     (section (substring text start end)))
                (should (string-match-p "p:gpt-4o" section))
                (should (string-match-p "Info" section))
                (should-not (string-match-p "Pull" section))
                (should-not (string-match-p "Copy" section))
                (should-not (string-match-p "Delete" section))
                (should-not (string-match-p "Unload" section))
                (should-not (string-match-p "Launch" section))))))
      (when (get-buffer "*Ollama Models Management*")
        (kill-buffer "*Ollama Models Management*")))))

(ert-deftest ollama-buddy-test-provider-model-context-size ()
  "Provider-prefixed models use their real context window, not 4096."
  :tags '(core)
  (let ((ollama-buddy--models-metadata-cache (make-hash-table :test 'equal))
        (ollama-buddy--model-context-sizes (make-hash-table :test 'equal))
        (ollama-buddy--model-context-sources (make-hash-table :test 'equal))
        (ollama-buddy--provider-labels
         (cons '("n:" . "OpenCode Go") ollama-buddy--provider-labels)))
    (should (ollama-buddy--internet-model-p "n:deepseek-v4.1-flash"))
    (should (= 1048576
               (ollama-buddy--get-fallback-context-size
                "n:deepseek-v4.1-flash")))
    (should (= 1048576
               (ollama-buddy--get-context-window
                "n:deepseek-v4.1-flash")))
    (should (= 1048576
               (ollama-buddy--get-model-context-size
                "n:deepseek-v4.1-flash")))
    (should (= 1000000
               (ollama-buddy--get-context-window "n:deepseek-v4-flash")))))
