;;; ollama-buddy-payload-test.el --- Payload construction tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for chat payload construction.  All tests are offline and
;; mock the model-discovery and context helpers.

;;; Code:

(require 'ert)
(require 'json)
(require 'cl-lib)
(require 'test-helper)
(require 'ollama-buddy)

(defun ollama-buddy-test--build-payload (model &optional metadata)
  "Build a chat payload for MODEL with all network helpers mocked.
METADATA is an optional metadata hash table."
  (let ((ollama-buddy--models-metadata-cache
         (or metadata (make-hash-table :test 'equal)))
        (ollama-buddy-params-modified nil)
        (ollama-buddy--current-attachments nil)
        (ollama-buddy--current-system-prompt nil)
        (ollama-buddy-streaming-enabled t)
        (ollama-buddy-keepalive nil)
        (ollama-buddy-vision-enabled t)
        (ollama-buddy--cloud-format-warning-shown t))
    (cl-letf (((symbol-function 'ollama-buddy--get-valid-model)
               (lambda (_) (cons model model)))
              ((symbol-function 'ollama-buddy--ensure-cloud-model-available)
               (lambda (_) nil))
              ((symbol-function 'ollama-buddy--model-supports-vision)
               (lambda (_) nil))
              ((symbol-function 'ollama-buddy--model-supports-tools)
               (lambda (_) nil))
              ((symbol-function 'ollama-buddy--model-supports-thinking)
               (lambda (_) t))
              ((symbol-function 'ollama-buddy--get-history-for-request)
               (lambda () nil))
              ((symbol-function 'ollama-buddy--effective-system-prompt)
               (lambda () nil))
              ((symbol-function 'ollama-buddy-params-get-for-request)
               (lambda () nil))
              ((symbol-function 'ollama-buddy-rag-get-context)
               (lambda () nil))
              ((symbol-function 'ollama-buddy-web-search-get-context)
               (lambda () nil)))
      (ollama-buddy--build-chat-payload "hello" model nil))))

(defun ollama-buddy-test--payload-alist (result)
  "Parse the :payload from RESULT into an alist."
  (json-read-from-string (plist-get result :payload)))

;;; Thinking Payload Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-payload-thinking-disabled-sends-false ()
  "Disabled thinking sends `think: false' rather than omitting the field."
  :tags '(core)
  (let* ((ollama-buddy-thinking-enabled nil)
         (ollama-buddy-thinking-level nil)
         (payload (ollama-buddy-test--payload-alist
                   (ollama-buddy-test--build-payload "qwen3:8b"))))
    (should (equal :json-false (alist-get 'think payload)))))

(ert-deftest ollama-buddy-test-payload-thinking-enabled-sends-true ()
  "Enabled thinking without a named level sends boolean true."
  :tags '(core)
  (let* ((ollama-buddy-thinking-enabled t)
         (ollama-buddy-thinking-level nil)
         (payload (ollama-buddy-test--payload-alist
                   (ollama-buddy-test--build-payload "qwen3:8b"))))
    (should (eq t (alist-get 'think payload)))))

(ert-deftest ollama-buddy-test-payload-thinking-named-level ()
  "A supported named thinking level is sent in the payload."
  :tags '(core)
  (let* ((ollama-buddy-thinking-enabled t)
         (ollama-buddy-thinking-level "low")
         (metadata (make-hash-table :test 'equal))
         (payload nil))
    (puthash "gpt-oss:20b"
             '((thinking-values . ["low" "medium" "high"]))
             metadata)
    (setq payload (ollama-buddy-test--payload-alist
                   (ollama-buddy-test--build-payload "gpt-oss:20b" metadata)))
    (should (equal "low" (alist-get 'think payload)))))

;;; Structured Output Payload Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-payload-format-local-model ()
  "Local models receive the `format' field."
  :tags '(core)
  (let* ((ollama-buddy--response-format "json")
         (payload (ollama-buddy-test--payload-alist
                   (ollama-buddy-test--build-payload "qwen3:8b"))))
    (should (equal "json" (alist-get 'format payload)))))

(ert-deftest ollama-buddy-test-payload-format-cloud-model-omitted ()
  "Cloud models do not receive the unsupported `format' field."
  :tags '(core)
  (let* ((ollama-buddy--response-format "json")
         (payload (ollama-buddy-test--payload-alist
                   (ollama-buddy-test--build-payload "glm-4.7:cloud"))))
    (should-not (assoc 'format payload))))

;;; Cloud API Key Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-cloud-api-key-falls-back-to-web-search ()
  "An empty cloud key falls back to the web search key."
  :tags '(core)
  (let ((ollama-buddy-cloud-api-key "")
        (ollama-buddy-web-search-api-key "search-key"))
    (should (equal "search-key" (ollama-buddy--cloud-api-key)))))

(ert-deftest ollama-buddy-test-cloud-api-key-prefers-cloud-key ()
  "A configured cloud key takes precedence over the web search key."
  :tags '(core)
  (let ((ollama-buddy-cloud-api-key "cloud-key")
        (ollama-buddy-web-search-api-key "search-key"))
    (should (equal "cloud-key" (ollama-buddy--cloud-api-key)))))

;;; Cloud Balance Parsing Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-cloud-balance-current-plan ()
  "Current included-credit balances are converted to a usage alist."
  :tags '(core)
  (let ((usage
         (ollama-buddy--cloud-balance->usage
          '((included . ((balance_usd . 75.0)
                         (allowance_usd . 100.0)
                         (period . ((from . "2026-11-01T00:00:00Z")
                                    (until . "2026-12-01T00:00:00Z")))))
            (purchased . ((balance_usd . 25.0)))))))
    (should (equal "25.0%" (alist-get 'session usage)))
    (should (null (alist-get 'weekly usage)))
    (should (= 75.0 (alist-get 'balance-usd usage)))
    (should (= 100.0 (alist-get 'allowance-usd usage)))
    (should (= 25.0 (alist-get 'purchased-usd usage)))
    (should (equal "2026-12-01T00:00:00Z"
                   (alist-get 'session-reset usage)))))

(ert-deftest ollama-buddy-test-cloud-balance-legacy-plan ()
  "Legacy remaining percentages are converted to used percentages."
  :tags '(core)
  (let ((usage
         (ollama-buddy--cloud-balance->usage
          '((included . ((session . ((remaining_percent . 75)
                                     (resets_at . "2026-12-01T00:00:00Z")))
                         (weekly . ((remaining_percent . 40)
                                    (resets_at . "2026-12-08T00:00:00Z")))))
            (purchased . ((balance_usd . 25.0)))))))
    (should (equal "25.0%" (alist-get 'session usage)))
    (should (equal "60.0%" (alist-get 'weekly usage)))
    (should (equal "2026-12-01T00:00:00Z"
                   (alist-get 'session-reset usage)))
    (should (equal "2026-12-08T00:00:00Z"
                   (alist-get 'weekly-reset usage)))
    (should (= 25.0 (alist-get 'purchased-usd usage)))))

(ert-deftest ollama-buddy-test-cloud-balance-missing-data ()
  "An unrecognised balance response returns nil."
  :tags '(core)
  (should-not (ollama-buddy--cloud-balance->usage '((foo . bar)))))

;;; Thinking Metadata Cache Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-store-thinking-metadata ()
  "`/api/show' thinking values and default are cached."
  :tags '(core)
  (let ((ollama-buddy--models-metadata-cache (make-hash-table :test 'equal)))
    (ollama-buddy--store-model-capabilities
     "gpt-oss:20b"
     '((capabilities . ["completion" "thinking"])
       (thinking . ((values . ["low" "medium" "high"])
                    (default . "medium")))))
    (should (equal '("low" "medium" "high")
                   (ollama-buddy--thinking-values-for-model "gpt-oss:20b")))
    (should (equal "medium"
                   (alist-get 'thinking-default
                              (gethash "gpt-oss:20b"
                                       ollama-buddy--models-metadata-cache))))))

;;; ollama-buddy-payload-test.el ends here
