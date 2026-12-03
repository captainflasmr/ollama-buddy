;;; ollama-buddy-transient-test.el --- Tests for menus and keymaps -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for the modern/legacy chat keymaps and the transient
;; sub-menu wiring in ollama-buddy-transient.el.
;; Run with: make test

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy)

;;; Keymap Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-modern-keymap-core-bindings ()
  "The modern chat keymap keeps the familiar send/cancel/dashboard keys."
  :tags '(ui)
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C-c"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c RET"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C-k"))
              #'ollama-buddy--cancel-request))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "?"))
              #'ollama-buddy-transient-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c O"))
              #'ollama-buddy-transient-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "M-p"))
              #'ollama-buddy-previous-history))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "M-n"))
              #'ollama-buddy-next-history))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "M-r"))
              #'ollama-buddy-history-search))
  ;; Attach remains in the Context sub-menu.
  (should-not (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C-a"))))

(ert-deftest ollama-buddy-test-modern-keymap-submenu-bindings ()
  "The modern chat keymap opens each transient sub-menu directly."
  :tags '(ui)
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c M"))
              #'ollama-buddy-transient-model-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c m"))
              #'ollama-buddy-transient-model-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c P"))
              #'ollama-buddy-transient-prompts-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C"))
              #'ollama-buddy-transient-context-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c H"))
              #'ollama-buddy-transient-history-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c T"))
              #'ollama-buddy-transient-tools-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c G"))
              #'ollama-buddy-transient-parameter-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c S"))
              #'ollama-buddy-transient-settings-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c A"))
              #'ollama-buddy-transient-auth-menu)))

(ert-deftest ollama-buddy-test-modern-keymap-org-safe ()
  "The modern chat keymap does not shadow Org mode bindings."
  :tags '(ui)
  (dolist (key '("C-c O" "C-c M" "C-c m" "C-c P" "C-c C" "C-c H" "C-c T"
                 "C-c G" "C-c S" "C-c A" "M-p" "M-n"))
    (should-not (lookup-key org-mode-map (kbd key)))))

(ert-deftest ollama-buddy-test-modern-keymap-has-no-reserved-lowercase ()
  "The modern keymap avoids lowercase C-c letters except the Model alias."
  :tags '(ui)
  (dolist (letter (string-to-list "abcdefghijklnopqrstuvwxyz"))
    (should-not (lookup-key ollama-buddy--modern-mode-map
                            (vconcat (kbd "C-c") (vector letter)))))
  ;; C-c m is a deliberate everyday shortcut for the Model menu.
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c m"))
              #'ollama-buddy-transient-model-menu)))

(ert-deftest ollama-buddy-test-legacy-keymap-bindings ()
  "The legacy chat keymap restores the previous direct bindings."
  :tags '(ui)
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c C-c"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c RET"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c C-k"))
              #'ollama-buddy--cancel-request))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "?"))
              #'ollama-buddy-transient-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c C-a"))
              #'ollama-buddy-attach-file))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "M-r"))
              #'ollama-buddy-history-search))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c m"))
              #'ollama-buddy--swap-model))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c l"))
              #'ollama-buddy-pull-model))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c M"))
              #'ollama-buddy-manage-models))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c p"))
              #'ollama-buddy-transient-parameter-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c s"))
              #'ollama-buddy-transient-user-prompts-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c y"))
              #'ollama-buddy-transient-system-prompts-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c a"))
              #'ollama-buddy-transient-attachment-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c A"))
              #'ollama-buddy-transient-auth-menu))
  (should (eq (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c n"))
              #'ollama-buddy-annotate-apply-last-response)))

(ert-deftest ollama-buddy-test-refresh-mode-map ()
  "The active map follows `ollama-buddy-legacy-keybindings'."
  :tags '(ui)
  (let ((ollama-buddy-legacy-keybindings nil))
    (ollama-buddy--refresh-mode-map)
    (should (eq ollama-buddy-mode-map ollama-buddy--modern-mode-map)))
  (let ((ollama-buddy-legacy-keybindings t))
    (ollama-buddy--refresh-mode-map)
    (should (eq ollama-buddy-mode-map ollama-buddy--legacy-mode-map)))
  ;; Restore the default modern map for the remaining tests.
  (let ((ollama-buddy-legacy-keybindings nil))
    (ollama-buddy--refresh-mode-map)))

;;; Transient Menu Tests
;; ============================================================================

(ert-deftest ollama-buddy-test-transient-submenus-defined ()
  "All dashboard sub-menu prefixes are defined."
  :tags '(ui)
  (dolist (command '(ollama-buddy-transient-menu
                     ollama-buddy-transient-model-menu
                     ollama-buddy-transient-prompts-menu
                     ollama-buddy-transient-context-menu
                     ollama-buddy-transient-history-menu
                     ollama-buddy-transient-tools-menu
                     ollama-buddy-transient-parameter-menu
                     ollama-buddy-transient-settings-menu
                     ollama-buddy-transient-auth-menu))
    (should (fboundp command))
    (should (get command 'transient--layout))))

(defun ollama-buddy-test--dashboard-command (key)
  "Return the command bound to KEY in the Ollama Buddy dashboard."
  (condition-case nil
      (let ((suffix (transient-get-suffix 'ollama-buddy-transient-menu key)))
        (plist-get (cdr suffix) :command))
    (error nil)))

(ert-deftest ollama-buddy-test-dashboard-actions ()
  "The dashboard provides the chat actions and current sub-menus."
  :tags '(ui)
  (should (eq (ollama-buddy-test--dashboard-command "s")
              #'ollama-buddy--send-prompt))
  (should (eq (ollama-buddy-test--dashboard-command "x")
              #'ollama-buddy--cancel-request))
  (should (eq (ollama-buddy-test--dashboard-command "S")
              #'ollama-buddy-transient-settings-menu))
  (should (eq (ollama-buddy-test--dashboard-command "G")
              #'ollama-buddy-transient-parameter-menu))
  (should (eq (ollama-buddy-test--dashboard-command "P")
              #'ollama-buddy-transient-prompts-menu))
  (should (eq (ollama-buddy-test--dashboard-command "M")
              #'ollama-buddy-transient-model-menu))
  (should (eq (ollama-buddy-test--dashboard-command "C")
              #'ollama-buddy-transient-context-menu))
  (should (eq (ollama-buddy-test--dashboard-command "H")
              #'ollama-buddy-transient-history-menu))
  (should (eq (ollama-buddy-test--dashboard-command "T")
              #'ollama-buddy-transient-tools-menu))
  (should (eq (ollama-buddy-test--dashboard-command "A")
              #'ollama-buddy-transient-auth-menu))
  ;; Lowercase sub-menu keys should be gone from the dashboard.
  (dolist (key '("m" "p" "c" "h" "t" "g"))
    (should-not (ollama-buddy-test--dashboard-command key)))
  ;; Removed entries must stay removed.
  (should-not (ollama-buddy-test--dashboard-command "j"))
  (should-not (ollama-buddy-test--dashboard-command "K")))

(provide 'ollama-buddy-transient-test)
;;; ollama-buddy-transient-test.el ends here
