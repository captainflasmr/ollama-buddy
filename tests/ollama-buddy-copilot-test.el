;;; ollama-buddy-copilot-test.el --- Copilot integration tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-copilot)

(ert-deftest ollama-buddy-copilot-test-cold-token-fetch ()
  "A cold access-token cache returns the fetched token synchronously."
  (let ((ollama-buddy-copilot--oauth-token "oauth")
        (ollama-buddy-copilot--access-token nil)
        (ollama-buddy-copilot--token-expiry nil)
        (url-buffer (generate-new-buffer " *copilot-token-test*")))
    (unwind-protect
        (progn
          (with-current-buffer url-buffer
            (insert "HTTP/1.1 200 OK\nContent-Type: application/json\n\n"
                    "{\"token\":\"access-token\",\"expires_at\":4102444800}"))
          (cl-letf (((symbol-function 'ollama-buddy-copilot--ensure-oauth-token)
                     (lambda () "oauth"))
                    ((symbol-function 'url-retrieve-synchronously)
                     (lambda (&rest _) url-buffer)))
            (should (equal "access-token"
                           (ollama-buddy-copilot--get-access-token)))
            (should (equal "access-token"
                           ollama-buddy-copilot--access-token))
            (should ollama-buddy-copilot--token-expiry)))
      (when (buffer-live-p url-buffer)
        (kill-buffer url-buffer)))))

(ert-deftest ollama-buddy-copilot-test-cached-token ()
  "A cached unexpired token is returned without a network call."
  (let ((ollama-buddy-copilot--access-token "cached-token")
        (ollama-buddy-copilot--token-expiry
         (time-add (current-time) 3600))
        (called nil))
    (cl-letf (((symbol-function 'ollama-buddy-copilot--ensure-oauth-token)
               (lambda () "oauth"))
              ((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (setq called t) nil)))
      (should (equal "cached-token"
                     (ollama-buddy-copilot--get-access-token)))
      (should-not called))))

(provide 'ollama-buddy-copilot-test)
;;; ollama-buddy-copilot-test.el ends here
