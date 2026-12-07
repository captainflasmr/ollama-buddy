;;; ollama-buddy-core-test.el --- Tests for ollama-buddy-core -*- lexical-binding: t; -*-

;; Copyright (C) 2024 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for ollama-buddy-core.el
;; Run with: make test-core

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-core)

;;; Token Estimation Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-estimate-token-count-empty ()
  "Test token estimation with empty string."
  :tags '(core)
  (should (= 0 (ollama-buddy--estimate-token-count ""))))

(ert-deftest ollama-buddy-test-estimate-token-count-single-word ()
  "Test token estimation with single word."
  :tags '(core)
  ;; Single word = 1 word * 1.3 = 1 (rounded)
  (should (= 1 (ollama-buddy--estimate-token-count "hello"))))

(ert-deftest ollama-buddy-test-estimate-token-count-sentence ()
  "Test token estimation with a typical sentence."
  :tags '(core)
  ;; "The quick brown fox" = 4 words * 1.3 = 5 (rounded)
  (should (= 5 (ollama-buddy--estimate-token-count "The quick brown fox"))))

(ert-deftest ollama-buddy-test-estimate-token-count-longer-text ()
  "Test token estimation with longer text."
  :tags '(core)
  ;; 10 words * 1.3 = 13
  (let ((text "one two three four five six seven eight nine ten"))
    (should (= 13 (ollama-buddy--estimate-token-count text)))))

;;; Exact Response Metric Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-capture-final-metrics ()
  "Final chunk metrics are captured and durations become seconds."
  :tags '(core)
  (let ((ollama-buddy--last-response-metrics nil))
    (let ((metrics
           (ollama-buddy--capture-final-metrics
            '((eval_count . 120)
              (prompt_eval_count . 50)
              (prompt_eval_cached_count . 30)
              (eval_duration . 2000000000)
              (total_duration . 3000000000)
              (load_duration . 500000000)))))
      (should (= 120 (plist-get metrics :eval-count)))
      (should (= 50 (plist-get metrics :prompt-eval-count)))
      (should (= 30 (plist-get metrics :prompt-eval-cached-count)))
      (should (= 2.0 (plist-get metrics :eval-duration)))
      (should (= 3.0 (plist-get metrics :total-duration)))
      (should (= 0.5 (plist-get metrics :load-duration)))
      (should (equal metrics ollama-buddy--last-response-metrics)))))

(ert-deftest ollama-buddy-test-response-stats-prefers-exact-metrics ()
  "Exact eval_count and eval_duration drive tokens, elapsed and rate."
  :tags '(core)
  (let ((stats (ollama-buddy--response-stats
                '(:eval-count 100
                  :eval-duration 4.0
                  :prompt-eval-count 25
                  :prompt-eval-cached-count 10)
                500 10.0)))
    (should (= 100 (plist-get stats :tokens)))
    (should (= 4.0 (plist-get stats :elapsed)))
    (should (= 25.0 (plist-get stats :rate)))
    (should (= 25 (plist-get stats :prompt-tokens)))
    (should (= 10 (plist-get stats :cached-tokens)))))

(ert-deftest ollama-buddy-test-response-stats-falls-back ()
  "Missing exact metrics fall back to the streamed estimate."
  :tags '(core)
  (let ((stats (ollama-buddy--response-stats nil 42 3.0)))
    (should (= 42 (plist-get stats :tokens)))
    (should (= 3.0 (plist-get stats :elapsed)))
    (should (= 14.0 (plist-get stats :rate)))))

(ert-deftest ollama-buddy-test-update-context-from-metrics ()
  "Exact prompt counts update context usage and percentage."
  :tags '(core)
  (let ((ollama-buddy--current-context-tokens nil)
        (ollama-buddy--current-context-max-size nil)
        (ollama-buddy--current-context-percentage nil)
        (ollama-buddy--current-context-breakdown
         '(:history-tokens 10 :prompt-tokens 5 :total-tokens 15))
        (ollama-buddy--model-context-sizes (make-hash-table :test 'equal)))
    (puthash "test-model" 1000 ollama-buddy--model-context-sizes)
    (ollama-buddy--update-context-from-metrics
     "test-model" '(:prompt-eval-count 250))
    (should (= 250 ollama-buddy--current-context-tokens))
    (should (= 1000 ollama-buddy--current-context-max-size))
    (should (= 0.25 ollama-buddy--current-context-percentage))
    (should (= 250 (plist-get ollama-buddy--current-context-breakdown
                              :total-tokens)))))

;;; Launch Agent Registry Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-agent-registry-has-unique-entries ()
  "The built-in launch registry has unique names and no direct OMP."
  :tags '(core)
  (let* ((names (mapcar (lambda (agent) (plist-get agent :name))
                        ollama-buddy--agent-registry))
         (omp (cl-find "omp" ollama-buddy--agent-registry
                       :key (lambda (agent) (plist-get agent :name))
                       :test #'string=)))
    (should (= (length names) (length (delete-dups (copy-sequence names)))))
    (should (member "kimi" names))
    (should (member "qwen" names))
    (should (member "copilot" names))
    (should omp)
    (should-not (plist-get omp :direct))))

;;; Thinking Control Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-thinking-request-value-disabled ()
  "Disabled thinking must send an explicit false value."
  :tags '(core)
  (let ((ollama-buddy-thinking-enabled nil)
        (ollama-buddy-thinking-level "low"))
    (should (eq :json-false
                (ollama-buddy--thinking-request-value "qwen3:8b")))))

(ert-deftest ollama-buddy-test-thinking-request-value-default ()
  "Enabled thinking without a named level sends boolean true."
  :tags '(core)
  (let ((ollama-buddy-thinking-enabled t)
        (ollama-buddy-thinking-level nil)
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (should (eq t (ollama-buddy--thinking-request-value "qwen3:8b")))))

(ert-deftest ollama-buddy-test-thinking-request-value-named-level ()
  "A supported named level is sent verbatim."
  :tags '(core)
  (let ((ollama-buddy-thinking-enabled t)
        (ollama-buddy-thinking-level "low")
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (puthash "gpt-oss:20b"
             '((thinking-values . ["low" "medium" "high"]))
             ollama-buddy--models-metadata-cache)
    (should (equal "low"
                   (ollama-buddy--thinking-request-value "gpt-oss:20b")))))

(ert-deftest ollama-buddy-test-thinking-unsupported-level-falls-back ()
  "An unsupported named level falls back to boolean true."
  :tags '(core)
  (let ((ollama-buddy-thinking-enabled t)
        (ollama-buddy-thinking-level "extreme")
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (puthash "gpt-oss:20b"
             '((thinking-values . ["low" "medium" "high"]))
             ollama-buddy--models-metadata-cache)
    (should (eq t
                (ollama-buddy--thinking-request-value "gpt-oss:20b")))))

(ert-deftest ollama-buddy-test-thinking-indicator-shows-level ()
  "The header indicator reflects the active named level."
  :tags '(core)
  (let ((ollama-buddy-thinking-enabled t)
        (ollama-buddy-thinking-level "high")
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (puthash "gpt-oss:20b"
             '((thinking-values . ["low" "medium" "high"]))
             ollama-buddy--models-metadata-cache)
    (cl-letf (((symbol-function 'ollama-buddy--model-supports-thinking)
               (lambda (_) t)))
      (should (equal "✦high"
                     (ollama-buddy--thinking-indicator "gpt-oss:20b")))
      (setq ollama-buddy-thinking-enabled nil)
      (should (equal "✧"
                     (ollama-buddy--thinking-indicator "gpt-oss:20b"))))))

;;; Cloud Model Detection Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-cloud-model-p-suffix ()
  "Test cloud model detection by -cloud suffix."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should (ollama-buddy--cloud-model-p "anything-cloud"))
    (should (ollama-buddy--cloud-model-p "model:tag-cloud"))))

(ert-deftest ollama-buddy-test-cloud-model-p-in-list ()
  "Test cloud model detection by membership in cloud models list."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should (ollama-buddy--cloud-model-p "qwen3-coder:480b-cloud"))
    (should (ollama-buddy--cloud-model-p "deepseek-v3.1:671b-cloud"))))

(ert-deftest ollama-buddy-test-cloud-model-p-prefix ()
  "Test cloud model detection by u: prefix."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should (ollama-buddy--cloud-model-p "u:qwen3-coder:480b-cloud"))
    (should (ollama-buddy--cloud-model-p "u:some-model"))))

(ert-deftest ollama-buddy-test-cloud-model-p-local ()
  "Test that local models are not detected as cloud."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should-not (ollama-buddy--cloud-model-p "llama3.2:1b"))
    (should-not (ollama-buddy--cloud-model-p "qwen2.5-coder:3b"))
    (should-not (ollama-buddy--cloud-model-p "tinyllama:latest"))))

(ert-deftest ollama-buddy-test-cloud-model-p-nil ()
  "Test cloud model detection with nil input."
  :tags '(core)
  (should-not (ollama-buddy--cloud-model-p nil)))

;;; Title Extraction Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-extract-title-you-are ()
  "Test title extraction from 'You are a...' pattern."
  :tags '(core)
  ;; Note: capitalize produces Title Case, regex captures until punctuation
  (should (equal "Helpful Assistant"
                 (ollama-buddy--extract-title-from-content
                  "You are a helpful assistant.")))
  ;; Long titles get truncated at 40 chars with "..."
  (should (string-prefix-p "Expert Programmer Who Writes"
                 (ollama-buddy--extract-title-from-content
                  "You are an expert programmer who writes clean code."))))

(ert-deftest ollama-buddy-test-extract-title-act-as ()
  "Test title extraction from 'Act as...' pattern."
  :tags '(core)
  ;; Note: capitalize produces Title Case, regex captures until punctuation
  (should (equal "Python Expert"
                 (ollama-buddy--extract-title-from-content
                  "Act as a Python expert.")))
  ;; Captures full phrase up to punctuation
  (should (equal "Code Reviewer For This Project"
                 (ollama-buddy--extract-title-from-content
                  "Act as the code reviewer for this project."))))

(ert-deftest ollama-buddy-test-extract-title-i-want-you ()
  "Test title extraction from 'I want you to act as...' pattern."
  :tags '(core)
  ;; Note: capitalize produces Title Case
  (should (equal "Technical Writer"
                 (ollama-buddy--extract-title-from-content
                  "I want you to act as a technical writer."))))

(ert-deftest ollama-buddy-test-extract-title-your-role ()
  "Test title extraction from 'Your role is...' pattern."
  :tags '(core)
  ;; Note: capitalize produces Title Case
  (should (equal "Senior Developer"
                 (ollama-buddy--extract-title-from-content
                  "Your role is the senior developer."))))

(ert-deftest ollama-buddy-test-extract-title-fallback ()
  "Test title extraction fallback to first words."
  :tags '(core)
  (should (equal "Just some random"
                 (ollama-buddy--extract-title-from-content
                  "Just some random text here."))))

(ert-deftest ollama-buddy-test-extract-title-nil ()
  "Test title extraction with nil input."
  :tags '(core)
  (should (null (ollama-buddy--extract-title-from-content nil))))

(ert-deftest ollama-buddy-test-extract-title-empty ()
  "Test title extraction with empty string."
  :tags '(core)
  ;; Empty string after trim should return "Custom Prompt"
  (should (equal "Custom Prompt"
                 (ollama-buddy--extract-title-from-content "   "))))

;;; Unicode Escaping Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-escape-unicode-ascii ()
  "Test that ASCII strings pass through unchanged."
  :tags '(core)
  (should (equal "hello world"
                 (ollama-buddy-escape-unicode "hello world")))
  (should (equal "foo123!@#"
                 (ollama-buddy-escape-unicode "foo123!@#"))))

(ert-deftest ollama-buddy-test-escape-unicode-non-ascii ()
  "Test escaping of non-ASCII characters."
  :tags '(core)
  ;; café -> caf\u00E9
  (should (equal "caf\\u00E9"
                 (ollama-buddy-escape-unicode "café")))
  ;; 你好 -> \u4F60\u597D
  (should (equal "\\u4F60\\u597D"
                 (ollama-buddy-escape-unicode "你好"))))

(ert-deftest ollama-buddy-test-escape-unicode-mixed ()
  "Test escaping of mixed ASCII and non-ASCII."
  :tags '(core)
  ;; Mixed content should have non-ASCII escaped
  (let ((result (ollama-buddy-escape-unicode "hello, señor")))
    (should (string-prefix-p "hello, se" result))
    (should (string-match-p "\\\\u00F1or" result))))

(ert-deftest ollama-buddy-test-escape-unicode-empty ()
  "Test escaping empty string."
  :tags '(core)
  (should (equal "" (ollama-buddy-escape-unicode ""))))

;;; Model Name Handling Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-get-real-model-name-with-prefix ()
  "Test extracting real model name when prefix is present."
  :tags '(core)
  (with-ollama-buddy-test-env
    ;; When remote models exist, prefix should be stripped
    (let ((ollama-buddy-remote-models '("a:gpt-4")))
      (should (equal "llama3.2:1b"
                     (ollama-buddy--get-real-model-name "o:llama3.2:1b"))))))

(ert-deftest ollama-buddy-test-get-real-model-name-no-prefix ()
  "Test model name without prefix passes through."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should (equal "llama3.2:1b"
                   (ollama-buddy--get-real-model-name "llama3.2:1b")))))

(ert-deftest ollama-buddy-test-get-real-model-name-no-remote ()
  "Test model name when no remote models configured but cloud models exist.
The `o:' prefix is always stripped regardless of whether remote providers
are loaded, so the real model name is returned without the prefix."
  :tags '(core)
  (with-ollama-buddy-test-env
    ;; With only cloud models (no remote providers), o: prefix is still
    ;; stripped - get-real-model-name always removes known prefixes
    (let ((ollama-buddy-remote-models nil))
      (should (equal "llama3.2:1b"
                     (ollama-buddy--get-real-model-name "o:llama3.2:1b"))))))

(ert-deftest ollama-buddy-test-get-real-model-name-cloud-prefix ()
  "Test extracting real model name from u: prefixed cloud model."
  :tags '(core)
  (with-ollama-buddy-test-env
    (should (equal "qwen3-coder:480b-cloud"
                   (ollama-buddy--get-real-model-name "u:qwen3-coder:480b-cloud")))))

;;; Provider Indicator Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-get-enabled-external-providers-none ()
  "Test provider detection when no providers loaded."
  :tags '(core)
  ;; When no provider features are present
  (cl-letf (((symbol-function 'featurep) (lambda (_feature &optional _subfeature) nil)))
    (should (equal '() (ollama-buddy--get-enabled-external-providers)))))

(ert-deftest ollama-buddy-test-provider-summary-compact ()
  "Provider summary lists one entry per provider and omits empty ones."
  :tags '(core)
  (let ((ollama-buddy--models-cache (make-list 18 nil))
        (ollama-buddy-cloud-models (make-list 10 nil)))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-cloud-models)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--get-enabled-external-providers)
               (lambda ()
                 '("a: OpenAI (9)" "c: Claude (0)" "g: Gemini (7)"))))
      (should (equal (concat "** Ollama\n"
                             "*** o: Local [18]\n"
                             "*** u: Cloud [10]\n"
                             "** a: OpenAI [9]\n"
                             "** c: Claude [0]\n"
                             "** g: Gemini [7]")
                     (ollama-buddy--format-provider-summary))))))

(ert-deftest ollama-buddy-test-provider-summary-local-only ()
  "Local Ollama models appear even when no external providers are loaded."
  :tags '(core)
  (let ((ollama-buddy--models-cache (make-list 3 nil))
        (ollama-buddy-cloud-models nil))
    (cl-letf (((symbol-function 'ollama-buddy--ensure-cloud-models)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--get-enabled-external-providers)
               (lambda () nil)))
      (should (equal (concat "** Ollama\n"
                             "*** o: Local [3]")
                     (ollama-buddy--format-provider-summary))))))

(ert-deftest ollama-buddy-test-provider-refresh-preserves-intro ()
  "Refreshing provider counts leaves later intro sections intact."
  :tags '(core)
  (let ((ollama-buddy--chat-buffer "*OB-provider-refresh*")
        (ollama-buddy--models-cache '("local-1"))
        (ollama-buddy-cloud-models nil))
    (cl-letf (((symbol-function 'ollama-buddy--check-status) (lambda () t))
              ((symbol-function 'ollama-buddy--get-version) (lambda () "0.0.0"))
              ((symbol-function 'ollama-buddy--ensure-cloud-models)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--get-enabled-external-providers)
               (lambda () nil))
              ((symbol-function 'featurep) (lambda (&rest _) nil)))
      (unwind-protect
          (progn
            (with-current-buffer (get-buffer-create ollama-buddy--chat-buffer)
              (org-mode)
              (insert (ollama-buddy--create-intro-message)))
            (cl-letf (((symbol-function 'ollama-buddy--format-provider-summary)
                       (lambda ()
                         (concat "** Ollama\n"
                                 "*** o: Local [2]\n"
                                 "*** u: Cloud [1]"))))
              (ollama-buddy--refresh-intro-provider-summary))
            (with-current-buffer ollama-buddy--chat-buffer
              (should (string-match-p
                       "\\*\\* Ollama\n\\*\\*\\* o: Local \\[2\\]\n\\*\\*\\* u: Cloud \\[1\\]\n\n\\* Press \\*\\?\\* for the transient"
                       (buffer-string)))
              (should (string-match-p
                       "^\\* Press \\*\\?\\* for the transient$"
                       (buffer-string)))))
        (when (get-buffer ollama-buddy--chat-buffer)
          (kill-buffer ollama-buddy--chat-buffer))))))

(ert-deftest ollama-buddy-test-version-summary ()
  "The welcome title shows the package and Ollama versions."
  :tags '(core)
  (cl-letf (((symbol-function 'ollama-buddy--package-version)
             (lambda () "8.0.0"))
            ((symbol-function 'ollama-buddy--get-version)
             (lambda () "0.40.19")))
    (should (equal "Ollama Buddy v8.0.0  ·  Ollama v0.40.19"
                   (ollama-buddy--version-summary))))
  (cl-letf (((symbol-function 'ollama-buddy--package-version)
             (lambda () "8.0.0"))
            ((symbol-function 'ollama-buddy--get-version)
             (lambda () nil)))
    (should (equal "Ollama Buddy v8.0.0"
                   (ollama-buddy--version-summary)))))

(ert-deftest ollama-buddy-test-intro-visibility-uses-org-properties ()
  "Org startup visibility folds the bindings subtree from its property."
  :tags '(core)
  (cl-letf (((symbol-function 'ollama-buddy--check-status) (lambda () t))
            ((symbol-function 'ollama-buddy--get-version) (lambda () "0.0.0"))
            ((symbol-function 'ollama-buddy--format-provider-summary)
             (lambda () nil))
            ((symbol-function 'featurep) (lambda (&rest _) nil)))
    (with-temp-buffer
      (org-mode)
      (insert (ollama-buddy--create-intro-message))
      (ollama-buddy--apply-intro-visibility)
      (goto-char (point-min))
      (re-search-forward "^| C-c C-c" nil t)
      (should (eq (get-char-property (point) 'invisible)
                  'org-fold-outline)))))

(ert-deftest ollama-buddy-test-intro-points-to-menu ()
  "The welcome screen points to the transient menu without listing commands."
  :tags '(core)
  (cl-letf (((symbol-function 'ollama-buddy--check-status) (lambda () t))
            ((symbol-function 'ollama-buddy--get-version) (lambda () "0.0.0"))
            ((symbol-function 'ollama-buddy--format-provider-summary)
             (lambda () "** Ollama\n*** Local [1]\n*** Cloud [2]"))
            ((symbol-function 'featurep) (lambda (&rest _) nil)))
    (let ((intro (ollama-buddy--create-intro-message)))
      (should (string-match-p (regexp-quote ollama-buddy--welcome-menu-hint)
                              intro))
      (should (string-match-p "\\`#\\+TITLE: Ollama Buddy v" intro))
      (should (string-match-p "Ollama v0\\.0\\.0" intro))
      (should (string-match-p "#\\+OPTIONS: toc:nil author:t title:t" intro))
      (should (string-match-p "#\\+STARTUP: content" intro))
      (should-not (string-match-p "\\* Info" intro))
      (should-not (string-match-p "#\\+BEGIN_SRC" intro))
      (should-not (string-match-p (regexp-quote "|o(Y)o|") intro))
      (should (string-match-p "\\* Providers" intro))
      (should (string-match-p "\\*\\* Ollama\n\\*\\*\\* Local \\[1\\]" intro))
      (should (string-match-p "\\* Press \\*\\?\\* for the transient\n\\*\\* bindings" intro))
      (should (< (string-match-p "\\* Providers" intro)
                 (string-match-p "\\* Press" intro)))
      (should (string-match-p "\\*\\* bindings" intro))
      (should (string-match-p
               (regexp-quote "| C-c C-c / C-c RET | Send prompt")
               intro))
      (should-not (string-match-p (regexp-quote "| ? / C-c O") intro))
      (should (string-match-p (regexp-quote "| @ OR /") intro))
      (should (string-match-p "\\*\\* bindings\n:PROPERTIES:\n:VISIBILITY: folded" intro))
      (should-not (string-match-p ":VISIBILITY: all" intro))
      (should-not (string-match-p "^\\* Ollama Buddy" intro))
      (should-not (string-match-p "More Commands" intro))
      (should-not (string-match-p "Browse prompt history" intro)))))

;;; Cloud Model Auto-Pull Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-ensure-cloud-non-cloud-skips ()
  "Test that a non-cloud model skips the pull entirely."
  :tags '(core)
  (with-ollama-buddy-test-env
    (let ((pull-called nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (&rest _) (setq pull-called t) 0)))
        (ollama-buddy--ensure-cloud-model-available "llama3.2:1b")
        (should-not pull-called)))))

(ert-deftest ollama-buddy-test-ensure-cloud-always-pulls ()
  "Test that a cloud model always triggers an idempotent ollama pull."
  :tags '(core)
  (with-ollama-buddy-test-env
    (let ((pull-called nil)
          (pulled-model nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (_prog &rest args)
                   (setq pull-called t
                         pulled-model (nth 4 args))
                   0)))
        (ollama-buddy--ensure-cloud-model-available "u:deepseek-v3.1:671b-cloud")
        (should pull-called)
        (should (equal "deepseek-v3.1:671b-cloud" pulled-model))))))

;;; Cloud Model Suffix Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-cloud-model-suffix-no-tag ()
  "Test that a base name without a colon tag gets `:cloud'."
  :tags '(core)
  (should (equal "glm-5.2:cloud"
                 (ollama-buddy--cloud-model-suffix "glm-5.2")))
  (should (equal "kimi-k2.6:cloud"
                 (ollama-buddy--cloud-model-suffix "kimi-k2.6")))
  (should (equal "nemotron-3-super:cloud"
                 (ollama-buddy--cloud-model-suffix "nemotron-3-super"))))

(ert-deftest ollama-buddy-test-cloud-model-suffix-with-tag ()
  "Test that a base name with a colon tag gets `-cloud'."
  :tags '(core)
  (should (equal "deepseek-v3.1:671b-cloud"
                 (ollama-buddy--cloud-model-suffix "deepseek-v3.1:671b")))
  (should (equal "gpt-oss:120b-cloud"
                 (ollama-buddy--cloud-model-suffix "gpt-oss:120b")))
  (should (equal "qwen3.5:397b-cloud"
                 (ollama-buddy--cloud-model-suffix "qwen3.5:397b"))))

(ert-deftest ollama-buddy-test-cloud-model-suffix-already-cloud ()
  "Test that names already ending in `-cloud' or `:cloud' are unchanged."
  :tags '(core)
  (should (equal "glm-5.2:cloud"
                 (ollama-buddy--cloud-model-suffix "glm-5.2:cloud")))
  (should (equal "deepseek-v3.1:671b-cloud"
                 (ollama-buddy--cloud-model-suffix "deepseek-v3.1:671b-cloud"))))

;;; Cloud Model Fetch Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-fetch-cloud-models-parses-response ()
  "Test that `ollama-buddy--fetch-cloud-models' parses JSON and appends suffixes."
  :tags '(core)
  (with-ollama-buddy-test-env
    (let ((fake-json
           "{\"models\":[{\"model\":\"glm-5.2\"},{\"model\":\"deepseek-v3.1:671b\"},{\"model\":\"gpt-oss:120b\"}]}"))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (_prog _in out _err &rest _args)
                   (with-current-buffer out
                     (erase-buffer)
                     (insert fake-json))
                   0)))
        (let ((result (ollama-buddy--fetch-cloud-models)))
          (should result)
          (should (member "glm-5.2:cloud" result))
          (should (member "deepseek-v3.1:671b-cloud" result))
          (should (member "gpt-oss:120b-cloud" result)))))))

(ert-deftest ollama-buddy-test-fetch-cloud-models-failure ()
  "Test that `ollama-buddy--fetch-cloud-models' returns nil on curl failure."
  :tags '(core)
  (with-ollama-buddy-test-env
    (cl-letf (((symbol-function 'call-process)
               (lambda (&rest _) 1)))
      (should-not (ollama-buddy--fetch-cloud-models)))))

(ert-deftest ollama-buddy-test-ensure-cloud-models-fetches-once ()
  "Test that `ensure-cloud-models' fetches when not yet fetched."
  :tags '(core)
  (let ((ollama-buddy-cloud-models nil)
        (ollama-buddy--cloud-models-fetched nil)
        (ollama-buddy-airplane-mode nil)
        (fetch-called nil))
    (cl-letf (((symbol-function 'ollama-buddy--fetch-cloud-models)
               (lambda ()
                 (setq fetch-called t)
                 '("glm-5.2:cloud" "kimi-k2.6:cloud"))))
      (ollama-buddy--ensure-cloud-models)
      (should fetch-called)
      (should (equal '("glm-5.2:cloud" "kimi-k2.6:cloud")
                     ollama-buddy-cloud-models))
      (should ollama-buddy--cloud-models-fetched)
      ;; Second call should not fetch again
      (setq fetch-called nil)
      (ollama-buddy--ensure-cloud-models)
      (should-not fetch-called))))

(ert-deftest ollama-buddy-test-ensure-cloud-models-skips-airplane ()
  "Test that `ensure-cloud-models' does nothing in airplane mode."
  :tags '(core)
  (let ((ollama-buddy-cloud-models nil)
        (ollama-buddy--cloud-models-fetched nil)
        (ollama-buddy-airplane-mode t)
        (fetch-called nil))
    (cl-letf (((symbol-function 'ollama-buddy--fetch-cloud-models)
               (lambda () (setq fetch-called t) '("should-not-appear:cloud"))))
      (ollama-buddy--ensure-cloud-models)
      (should-not fetch-called)
      (should-not ollama-buddy-cloud-models))))

(ert-deftest ollama-buddy-test-validate-model-uses-cache ()
  "Cached models validate without a live probe."
  :tags '(core)
  (let ((ollama-buddy--models-cache '("llama3.2:1b"))
        (ollama-buddy-remote-models nil)
        (ollama-buddy-cloud-models nil))
    (cl-letf (((symbol-function 'ollama-buddy--ollama-running)
               (lambda () nil)))
      (should (equal "llama3.2:1b"
                     (ollama-buddy--validate-model "llama3.2:1b"))))))

(ert-deftest ollama-buddy-test-get-models-returns-cache-on-probe-failure ()
  "A failed status probe does not discard the cached model list."
  :tags '(core)
  (let ((ollama-buddy--models-cache '("llama3.2:1b"))
        (ollama-buddy--models-cache-timestamp (- (float-time) 100)))
    (cl-letf (((symbol-function 'ollama-buddy--ollama-running)
               (lambda () nil)))
      (should (equal '("llama3.2:1b") (ollama-buddy--get-models))))))

(ert-deftest ollama-buddy-test-get-models-refreshes-stale-unprefixed-cache ()
  "A fresh cache is refreshed when local models need provider prefixes."
  :tags '(core)
  (let ((ollama-buddy--models-cache '("llama3.2:1b"))
        (ollama-buddy--models-cache-timestamp (float-time))
        (ollama-buddy--models-metadata-cache (make-hash-table :test 'equal))
        (ollama-buddy-remote-models '("a:gpt-4"))
        (requests 0))
    (cl-letf (((symbol-function 'ollama-buddy--ollama-running)
               (lambda () t))
              ((symbol-function 'ollama-buddy--make-request-backend)
               (lambda (&rest _)
                 (setq requests (1+ requests))
                 '((models . [((name . "llama3.2:1b"))])))))
      (should (equal '("o:llama3.2:1b")
                     (ollama-buddy--get-models)))
      (should (= 1 requests)))))

(ert-deftest ollama-buddy-test-get-valid-model-uses-requested-from-list ()
  "A requested model in the fetched list is used without prompting."
  :tags '(core)
  (let ((ollama-buddy--current-model nil))
    (cl-letf (((symbol-function 'ollama-buddy--validate-model)
               (lambda (&rest _) nil))
              ((symbol-function 'ollama-buddy--get-models-with-others)
               (lambda () '("llama3.2:1b")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (error "should not prompt"))))
      (should (equal '("llama3.2:1b" . "llama3.2:1b")
                     (ollama-buddy--get-valid-model "llama3.2:1b"))))))

(ert-deftest ollama-buddy-test-get-valid-model-trusts-request-when-list-empty ()
  "With no model list available, the requested model is used as-is."
  :tags '(core)
  (cl-letf (((symbol-function 'ollama-buddy--validate-model)
             (lambda (&rest _) nil))
            ((symbol-function 'ollama-buddy--get-models-with-others)
             (lambda () nil))
            ((symbol-function 'completing-read)
             (lambda (&rest _) (error "should not prompt"))))
    (should (equal '("llama3.2:1b" . "llama3.2:1b")
                   (ollama-buddy--get-valid-model "llama3.2:1b")))))

(ert-deftest ollama-buddy-test-validate-model-accepts-registered-prefix ()
  "Models with a registered provider prefix validate before discovery lands."
  :tags '(core)
  (let ((ollama-buddy--models-cache nil)
        (ollama-buddy-remote-models nil)
        (ollama-buddy-cloud-models nil)
        (ollama-buddy--model-handlers
         (let ((table (make-hash-table :test 'equal)))
           (puthash "n:" (lambda (&rest _) nil) table)
           table)))
    (cl-letf (((symbol-function 'ollama-buddy--ollama-running)
               (lambda () nil)))
      (should (equal "n:deepseek-v4.1-flash"
                     (ollama-buddy--validate-model
                      "n:deepseek-v4.1-flash"))))))

(ert-deftest ollama-buddy-test-get-valid-model-retries-and-trusts-on-first-open ()
  "A specified model is trusted without prompting while the local
list has never loaded, after one retry of the fetch."
  :tags '(core)
  (let ((ollama-buddy--models-cache nil)
        (ollama-buddy--models-cache-timestamp nil)
        (fetch-calls 0))
    (cl-letf (((symbol-function 'ollama-buddy--validate-model)
               (lambda (&rest _) nil))
              ((symbol-function 'ollama-buddy--get-models-with-others)
               (lambda ()
                 (setq fetch-calls (1+ fetch-calls))
                 '("n:some-remote")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (error "should not prompt"))))
      (should (equal '("llama3.2:1b" . "llama3.2:1b")
                     (ollama-buddy--get-valid-model "llama3.2:1b")))
      (should (= 2 fetch-calls)))))

(ert-deftest ollama-buddy-test-default-or-first-model ()
  "The resolver prefers default, then current, then the first model."
  :tags '(core)
  (should (equal "configured-default"
                 (let ((ollama-buddy-default-model "configured-default")
                       (ollama-buddy--current-model "current-model"))
                   (ollama-buddy--default-or-first-model))))
  (should (equal "current-model"
                 (let ((ollama-buddy-default-model nil)
                       (ollama-buddy--current-model "current-model"))
                   (ollama-buddy--default-or-first-model))))
  (cl-letf (((symbol-function 'ollama-buddy--get-models)
             (lambda () '("llama3.2:1b" "qwen3:8b"))))
    (should (equal "llama3.2:1b"
                   (let ((ollama-buddy-default-model nil)
                         (ollama-buddy--current-model nil))
                     (ollama-buddy--default-or-first-model))))))

(ert-deftest ollama-buddy-test-get-valid-model-auto-picks-when-unspecified ()
  "With no requested model and no default, the first model is used."
  :tags '(core)
  (let ((ollama-buddy-default-model nil)
        (ollama-buddy--current-model nil))
    (cl-letf (((symbol-function 'ollama-buddy--validate-model)
               (lambda (&rest _) nil))
              ((symbol-function 'ollama-buddy--get-models-with-others)
               (lambda () '("llama3.2:1b" "qwen3:8b")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (error "should not prompt"))))
      (should (equal '("llama3.2:1b" . nil)
                     (ollama-buddy--get-valid-model nil)))
      (should (equal "llama3.2:1b" ollama-buddy--current-model)))))

(ert-deftest ollama-buddy-test-get-valid-model-still-prompts-for-bad-default ()
  "A configured but unavailable default with nothing specified still prompts."
  :tags '(core)
  (let ((ollama-buddy-default-model "missing-model")
        (ollama-buddy--current-model nil)
        (prompted nil))
    (cl-letf (((symbol-function 'ollama-buddy--validate-model)
               (lambda (&rest _) nil))
              ((symbol-function 'ollama-buddy--get-models-with-others)
               (lambda () '("llama3.2:1b")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (setq prompted t) "llama3.2:1b")))
      (should (equal '("llama3.2:1b" . nil)
                     (ollama-buddy--get-valid-model nil)))
      (should prompted))))

(ert-deftest ollama-buddy-test-attachment-context-block ()
  "Attachment blocks use correctly ordered Org source markers."
  (let ((attachment '(:file "/tmp/example.el"
                     :content "(message \"hi\")"
                     :type "elisp")))
    (let ((block (ollama-buddy--attachment-context-block attachment)))
      (should (string-match-p
               "\\`### File: example\\.el\n\n#\\+begin_src elisp\n" block))
      (should (string-match-p "\n#\\+end_src\n\n\\'" block))
      (should-not (string-match-p "#\\+end_src elisp" block)))
    (let ((block (ollama-buddy--attachment-context-block attachment t)))
      (should (string-match-p "### Path: /tmp/example\\.el" block)))))

(ert-deftest ollama-buddy-test-annotate-validate-early-return ()
  "A malformed annotation database returns cleanly from validation."
  (require 'ollama-buddy-annotate)
  (cl-letf (((symbol-function 'ollama-buddy-annotate--load-existing)
             (lambda (_path) (error "malformed database"))))
    (should-not (ollama-buddy-annotate-validate "/tmp/example.db"))))

(ert-deftest ollama-buddy-test-activity-kinds ()
  "Activity statuses map to distinct visual indicator kinds."
  (let ((ollama-buddy--active-process nil)
        (ollama-buddy--current-token-count 0))
    (dolist (pair '(("Thinking... [1 2.0]" . thinking)
                    ("Working..." . waiting)
                    ("Streaming from OpenCode Go..." . streaming)
                    ("⚒ Preparing tool call…" . tools)
                    ("Sending request to OpenAI..." . waiting)
                    ("Stream Completed [10 tokens, 2.0]" . nil)
                    ("Stream Cancelled" . nil)
                    ("Cancelled" . nil)
                    ("Idle" . nil)
                    ("CANCELLED" . nil)))
      (let ((ollama-buddy--status (car pair)))
        (should (eq (cdr pair) (ollama-buddy--activity-kind))))))
  (let ((ollama-buddy--active-process nil)
        (ollama-buddy--current-token-count 1)
        (ollama-buddy--status "Working... [1 2.0]"))
    (should (eq 'streaming (ollama-buddy--activity-kind)))))

(ert-deftest ollama-buddy-test-activity-indicator-string ()
  "The activity indicator is a propertized moving bar."
  (let ((ollama-buddy-show-activity-indicator t)
        (ollama-buddy-activity-bar-width 4)
        (ollama-buddy--activity-frame 0)
        (ollama-buddy--active-process nil)
        (ollama-buddy--current-token-count 0)
        (ollama-buddy--status "Working..."))
    (let ((bar (ollama-buddy--activity-indicator-string)))
      (should (string-match-p "█" bar))
      (should (string-match-p "░" bar))
      (should (get-text-property 0 'face bar)))))

(provide 'ollama-buddy-core-test)
;;; ollama-buddy-core-test.el ends here
