;;; ollama-buddy-copilot-test.el --- Copilot integration tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-copilot)

(ert-deftest ollama-buddy-copilot-test-cold-token-fetch ()
  "A cold cache starts an async refresh instead of blocking."
  (let* ((token-file (make-temp-file "copilot-token-test" nil ".json"))
         (ollama-buddy-copilot-token-file token-file)
         (ollama-buddy-copilot--oauth-token "oauth")
         (ollama-buddy-copilot--access-token nil)
         (ollama-buddy-copilot--token-expiry nil)
         (ollama-buddy-copilot--token-refresh-buffer nil)
         (ollama-buddy-copilot--token-refresh-timer nil)
         (url-buffer (generate-new-buffer " *copilot-token-test*"))
         (callback nil)
         (refresh-called nil))
    (unwind-protect
        (progn
          (with-current-buffer url-buffer
            (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n"
                    "{\"token\":\"access-token\",\"expires_at\":4102444800}"))
          (cl-letf (((symbol-function 'ollama-buddy-copilot--ensure-oauth-token)
                     (lambda () "oauth"))
                    ((symbol-function 'url-retrieve)
                     (lambda (_url cb &rest _)
                       (setq callback cb
                             refresh-called t)
                       url-buffer)))
            (should-error (ollama-buddy-copilot--get-access-token)
                          :type 'user-error)
            (should refresh-called)
            (should (eq url-buffer
                        ollama-buddy-copilot--token-refresh-buffer))
            (with-current-buffer url-buffer
              (funcall callback nil))
            (should (equal "access-token"
                           ollama-buddy-copilot--access-token))
            (should ollama-buddy-copilot--token-expiry)
            (should-not ollama-buddy-copilot--token-refresh-buffer)))
      (when (buffer-live-p url-buffer)
        (kill-buffer url-buffer))
      (when ollama-buddy-copilot--token-refresh-timer
        (cancel-timer ollama-buddy-copilot--token-refresh-timer))
      (when (file-exists-p token-file)
        (delete-file token-file)))))

(ert-deftest ollama-buddy-copilot-test-cached-token ()
  "A cached unexpired token is returned without a network call."
  (let ((ollama-buddy-copilot--access-token "cached-token")
        (ollama-buddy-copilot--token-expiry
         (time-add (current-time) 3600))
        (called nil))
    (cl-letf (((symbol-function 'ollama-buddy-copilot--ensure-oauth-token)
               (lambda () "oauth"))
              ((symbol-function 'url-retrieve)
               (lambda (&rest _) (setq called t) nil)))
      (should (equal "cached-token"
                     (ollama-buddy-copilot--get-access-token)))
      (should-not called))))

(ert-deftest ollama-buddy-copilot-test-auth-error-clears-cache ()
  "A 401/403 response clears the access-token cache and starts a refresh."
  (let* ((token-file (make-temp-file "copilot-token-test" nil ".json"))
         (ollama-buddy-copilot-token-file token-file)
         (ollama-buddy-copilot--oauth-token "oauth")
         (ollama-buddy-copilot--access-token "stale-token")
         (ollama-buddy-copilot--token-expiry (time-add (current-time) 3600))
         (refreshed nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy-copilot--refresh-access-token-async)
                   (lambda () (setq refreshed t))))
          (ollama-buddy-copilot--handle-auth-error 401 nil)
          (should-not ollama-buddy-copilot--access-token)
          (should-not ollama-buddy-copilot--token-expiry)
          (should refreshed))
      (when (file-exists-p token-file)
        (delete-file token-file)))))

(ert-deftest ollama-buddy-copilot-test-custom-set-refreshes-provider ()
  "Changing a Copilot defcustom refreshes the registered provider."
  (let ((old-value ollama-buddy-copilot-temperature)
        (registered nil))
    (unwind-protect
        (cl-letf (((symbol-function 'ollama-buddy-copilot--register-provider)
                   (lambda () (setq registered t))))
          (ollama-buddy-copilot--custom-set
           'ollama-buddy-copilot-temperature 0.2)
          (should registered)
          (should (= 0.2 ollama-buddy-copilot-temperature)))
      (setq ollama-buddy-copilot-temperature old-value))))

(provide 'ollama-buddy-copilot-test)
;;; ollama-buddy-copilot-test.el ends here
