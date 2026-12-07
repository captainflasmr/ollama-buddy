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
  "The modern chat keymap keeps the familiar send/cancel/transient keys."
  :tags '(ui)
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C-c"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c RET"))
              #'ollama-buddy--send-prompt))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c C-k"))
              #'ollama-buddy--cancel-request))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "?"))
              #'ollama-buddy-transient-menu))
  (should-not (lookup-key ollama-buddy--modern-mode-map (kbd "C-c O")))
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
              #'ollama-buddy-transient-sessions-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c +"))
              #'ollama-buddy-transient-settings-menu))
  (should (eq (lookup-key ollama-buddy--modern-mode-map (kbd "C-c A"))
              #'ollama-buddy-transient-auth-menu)))

(ert-deftest ollama-buddy-test-modern-keymap-org-safe ()
  "The modern chat keymap does not shadow Org mode bindings."
  :tags '(ui)
  ;; C-c + is deliberately omitted: Org binds it to `org-table-sum', and the
  ;; Settings menu follows the legacy keymap in using that key.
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
  (should-not (lookup-key ollama-buddy--legacy-mode-map (kbd "C-c O")))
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
  "All transient sub-menu prefixes are defined."
  :tags '(ui)
  (dolist (command '(ollama-buddy-transient-menu
                     ollama-buddy-transient-model-menu
                     ollama-buddy-transient-prompts-menu
                     ollama-buddy-transient-context-menu
                     ollama-buddy-transient-history-menu
                     ollama-buddy-transient-sessions-menu
                     ollama-buddy-transient-tools-menu
                     ollama-buddy-transient-parameter-menu
                     ollama-buddy-transient-settings-menu
                     ollama-buddy-transient-auth-menu))
    (should (fboundp command))
    (should (get command 'transient--layout))))

(ert-deftest ollama-buddy-test-transient-menu-keys-unique ()
  "No transient menu defines the same key twice."
  :tags '(ui)
  (dolist (menu '(ollama-buddy-transient-menu
                  ollama-buddy-transient-model-menu
                  ollama-buddy-transient-prompts-menu
                  ollama-buddy-transient-context-menu
                  ollama-buddy-transient-history-menu
                  ollama-buddy-transient-sessions-menu
                  ollama-buddy-transient-tools-menu
                  ollama-buddy-transient-parameter-menu
                  ollama-buddy-transient-settings-menu
                  ollama-buddy-transient-auth-menu))
    ;; Layouts are nested vectors and lists.  Suffix entries are plists
    ;; beginning with a transient child class and carrying a :key property;
    ;; groups are plists carrying :description instead.
    (let ((keys nil)
          (stack (list (get menu 'transient--layout))))
      (while stack
        (let ((item (pop stack)))
          (cond
           ((vectorp item)
            (dotimes (i (length item))
              (push (aref item i) stack)))
           ((consp item)
            (if (plist-member (cdr item) :key)
                (let ((key (plist-get (cdr item) :key)))
                  (when (member key keys)
                    (ert-fail (format "%s defines key %S twice" menu key)))
                  (push key keys))
              (dolist (child item)
                (when (or (vectorp child) (consp child))
                  (push child stack)))))))))))

(ert-deftest ollama-buddy-test-transient-quick-actions-group ()
  "The top-level transient's primary group is named Quick Actions."
  :tags '(ui)
  (let ((descriptions nil)
        (stack (list (get 'ollama-buddy-transient-menu 'transient--layout))))
    (while stack
      (let ((item (pop stack)))
        (cond
         ((vectorp item)
          (dotimes (i (length item))
            (push (aref item i) stack)))
         ((consp item)
          (let ((description (if (keywordp (car item))
                                 (plist-get item :description)
                               (plist-get (cdr item) :description))))
            (when (stringp description)
              (push description descriptions)))
          (dolist (child item)
            (when (or (vectorp child) (consp child))
              (push child stack)))))))
    (should (member "Quick Actions" descriptions))
    (should-not (member "Chat" descriptions))))

(defun ollama-buddy-test--suffix-command (menu key)
  "Return the command bound to KEY in transient MENU."
  (condition-case nil
      (let ((suffix (transient-get-suffix menu key)))
        (plist-get (cdr suffix) :command))
    (error nil)))

(defun ollama-buddy-test--transient-command (key)
  "Return the command bound to KEY in the Ollama Buddy transient."
  (ollama-buddy-test--suffix-command 'ollama-buddy-transient-menu key))

(ert-deftest ollama-buddy-test-transient-actions ()
  "The transient provides the chat actions and current sub-menus."
  :tags '(ui)
  (should-not (ollama-buddy-test--transient-command "x"))
  (should (eq (ollama-buddy-test--transient-command "o")
              #'ollama-buddy--open-chat))
  (should (eq (ollama-buddy-test--transient-command "R")
              #'ollama-buddy-transient-rag-menu))
  (should (eq (ollama-buddy-test--suffix-command
               'ollama-buddy-transient-chat-menu "R")
              #'ollama-buddy-roles-switch-role))
  (should (eq (ollama-buddy-test--transient-command "n")
              #'ollama-buddy-sessions-new))
  (should (eq (ollama-buddy-test--transient-command "m")
              #'ollama-buddy--swap-model))
  (should (eq (ollama-buddy-test--transient-command "g")
              #'ollama-buddy-manage-models))
  (should (eq (ollama-buddy-test--transient-command "r")
              #'ollama-buddy-recommended-models))
  (should (eq (ollama-buddy-test--transient-command "j")
              #'ollama-buddy-user-prompts-load))
  (should (eq (ollama-buddy-test--transient-command "l")
              #'ollama-buddy-user-prompts-list))
  (should (eq (ollama-buddy-test--transient-command "~")
              #'ollama-buddy-set-tone))
  (should (eq (ollama-buddy-test--transient-command "s")
              #'ollama-buddy-show-system-prompt-info))
  (dolist (pair '(("t" . ollama-buddy-transient--tools-toggle)
                  ("c" . ollama-buddy-transient--completion-toggle)
                  ("e" . ollama-buddy-transient--tools-auto-execute)
                  ("u" . ollama-buddy-transient--tools-unguarded)
                  ("G" . ollama-buddy-toggle-auto-scroll)
                  ("!" . ollama-buddy-toggle-airplane-mode)))
    (should (eq (ollama-buddy-test--transient-command (car pair))
                (cdr pair)))
    (should (plist-get
             (cdr (transient-get-suffix 'ollama-buddy-transient-menu
                                        (car pair)))
             :transient)))
  (should (eq (ollama-buddy-test--transient-command "S")
              #'ollama-buddy-transient-chat-menu))
  (should (eq (ollama-buddy-test--transient-command "M")
              #'ollama-buddy-transient-model-menu))
  (should (eq (ollama-buddy-test--transient-command "P")
              #'ollama-buddy-transient-parameter-menu))
  (should (eq (ollama-buddy-test--transient-command "H")
              #'ollama-buddy-transient-prompts-menu))
  (should (eq (ollama-buddy-test--transient-command "C")
              #'ollama-buddy-transient-context-menu))
  (should (eq (ollama-buddy-test--transient-command "T")
              #'ollama-buddy-transient-tools-menu))
  (should (eq (ollama-buddy-test--transient-command "A")
              #'ollama-buddy-transient-auth-menu))
  (should (eq (ollama-buddy-test--transient-command "O")
              #'ollama-buddy-role-transient-menu))
  ;; Merged menus replace the old top-level parameter and settings
  ;; entries, while the direct chat actions remain available.
  (should-not (ollama-buddy-test--transient-command "+"))
  ;; Lowercase sub-menu keys should be gone from the transient; "m" is now a
  ;; direct switch-model action and "c" toggles completion.
  (dolist (key '("p" "h"))
    (should-not (ollama-buddy-test--transient-command key)))
  ;; Removed entries must stay removed.
  (should-not (ollama-buddy-test--transient-command "K")))

(ert-deftest ollama-buddy-test-merged-transient-menus ()
  "The merged sub-menus expose their expected keys."
  :tags '(ui)
  (dolist (key '("o" "R" "D" "n" "l" "s" "r" "d" "b"))
    (should (ollama-buddy-test--suffix-command
             'ollama-buddy-transient-chat-menu key)))
  (dolist (key '("m" "g" "r" "p" "l" "i" "u" "x" "v" "b"
                 "t" "s"))
    (should (ollama-buddy-test--suffix-command
             'ollama-buddy-transient-model-menu key)))
  (dolist (key '("S" "R" "<" "a" "n" "E" "d" "t" "x" "e" "m"))
    (should (ollama-buddy-test--suffix-command
             'ollama-buddy-transient-prompts-menu key)))
  (should-not (ollama-buddy-test--suffix-command
               'ollama-buddy-transient-prompts-menu "s"))
  (dolist (key '("a" "d" "l" "0" "w" "j" "p" "c" "D"
                 "i" "$" "%" "&" "n"))
    (should (ollama-buddy-test--suffix-command
             'ollama-buddy-transient-context-menu key)))
  (should-not (ollama-buddy-test--suffix-command
               'ollama-buddy-transient-context-menu "r"))
  (dolist (key '("l" "i" "c" "d" "#" "m" ">" "F" "s" "b"))
    (should (ollama-buddy-test--suffix-command
             'ollama-buddy-transient-tools-menu key)))
  (dolist (key '("i" "c" "d" "m" ">" "F" "s"))
    (should (plist-get
             (cdr (transient-get-suffix 'ollama-buddy-transient-tools-menu key))
             :transient))))

(ert-deftest ollama-buddy-test-transient-annotate-command-defined ()
  "The transient's annotation suffix is loaded before menu setup."
  (should (fboundp 'ollama-buddy-annotate-apply-last-response)))

(ert-deftest ollama-buddy-test-submenu-lowercase-actions ()
  "Sub-menu actions use lowercase keys where there is no collision."
  :tags '(ui)
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "g")
              #'ollama-buddy-manage-models))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "r")
              #'ollama-buddy-recommended-models))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "u")
              #'ollama-buddy--multishot-prompt))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "x")
              #'ollama-buddy-unload-all-models))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "t")
              #'ollama-buddy-toggle-thinking))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "s")
              #'ollama-buddy-set-thinking-level))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "b")
              #'ollama-buddy-benchmark-models))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "p")
              #'ollama-buddy-pull-model))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-model-menu "l")
              #'ollama-buddy-launch-external))
  ;; Duplicated settings entries moved to their dedicated menus.
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-settings-menu "f"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-settings-menu "p"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-settings-menu "v"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "o"))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "n")
              #'ollama-buddy-sessions-new))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "l")
              #'ollama-buddy-sessions-load))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "s")
              #'ollama-buddy-sessions-save))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "c"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "f"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "w"))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "r")
              #'ollama-buddy-sessions-rename))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-sessions-menu "d")
              #'ollama-buddy-sessions-directory))
  ;; Browse Prompts was removed from the Prompts & History menu.
  (dolist (key '("p" "r" "b"))
    (should-not (ollama-buddy-test--suffix-command
                 'ollama-buddy-transient-prompts-menu key)))
  ;; Prompt Library actions live directly in the Prompts & History menu.
  (should-not (ollama-buddy-test--suffix-command
               'ollama-buddy-transient-prompts-menu "u"))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "a")
              #'ollama-buddy-user-prompts-save))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "n")
              #'ollama-buddy-user-prompts-create-new))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "E")
              #'ollama-buddy-user-prompts-edit))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "d")
              #'ollama-buddy-user-prompts-delete))
  (should-not (ollama-buddy-test--suffix-command
               'ollama-buddy-transient-prompts-menu "~"))
  (dolist (key '("p" "n" "s"))
    (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-history-menu key)))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-history-menu "t")
              #'ollama-buddy-toggle-history))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-history-menu "c"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-history-menu "w"))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-roles-management-menu "r")
              #'ollama-buddy-roles-switch-role))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-roles-management-menu "d")
              #'ollama-buddy-roles-open-directory))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-user-prompts-menu "a")
              #'ollama-buddy-user-prompts-save))
  (should (eq (ollama-buddy-test--suffix-command 'ollama-buddy-transient-user-prompts-menu "n")
              #'ollama-buddy-user-prompts-create-new))
  ;; Set as System Prompt and List All Prompts were removed from the menu.
  (dolist (key '("j" "l"))
    (should-not (ollama-buddy-test--suffix-command
                 'ollama-buddy-transient-user-prompts-menu key))))

(ert-deftest ollama-buddy-test-no-duplicate-submenu-actions ()
  "Actions duplicated across sub-menus are kept in one place only."
  :tags '(ui)
  ;; System prompt show/reset live in the dedicated System Prompts menu.
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-prompts-menu "i"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-system-prompts-menu "u"))
  ;; Dynamic role menu lives only on the top-level transient R key.
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-roles-management-menu "b"))
  ;; Attachment show/clear live in Context.
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-attachment-menu "l"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-attachment-menu "0"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-web-search-menu "l"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-web-search-menu "0"))
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-rag-menu "l"))
  ;; User prompt reset lives in the System Prompts menu.
  (should-not (ollama-buddy-test--suffix-command 'ollama-buddy-transient-user-prompts-menu "r")))

(ert-deftest ollama-buddy-test-bye-slash-command ()
  "The /bye slash command closes the chat buffer."
  :tags '(ui)
  (should (eq (cadr (assoc "bye" ollama-buddy-slash-commands))
              #'ollama-buddy-quit))
  (let ((ollama-buddy--chat-buffer "*OB-quit-test*")
        (ollama-buddy--active-process nil))
    (get-buffer-create ollama-buddy--chat-buffer)
    (ollama-buddy-quit)
    (should-not (get-buffer ollama-buddy--chat-buffer))))

(ert-deftest ollama-buddy-test-selection-status-shows-symbol ()
  "The role-menu header shows the model plus the symbol under point."
  :tags '(ui)
  (let ((ollama-buddy-in-buffer-replace nil))
    ;; With a model known, it leads the header line.
    (let ((ollama-buddy-default-model "llama3.2:1b")
          (ollama-buddy--current-model nil)
          (ollama-buddy--models-cache nil))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (should (equal "Model: llama3.2:1b · Symbol: hello"
                       (ollama-buddy--selection-status)))))
    ;; With no model known, the segment is omitted.
    (let ((ollama-buddy-default-model nil)
          (ollama-buddy--current-model nil)
          (ollama-buddy--models-cache nil))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (should (equal "Symbol: hello" (ollama-buddy--selection-status))))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (set-mark (point))
        (goto-char (+ (point-min) 5))
        (activate-mark)
        (should (string-match-p "\\`Selection: 5 chars, 1 lines"
                                (ollama-buddy--selection-status))))
      (with-temp-buffer
        (insert " ")
        (goto-char (point-min))
        (deactivate-mark)
        (should (equal "No selection or symbol"
                       (ollama-buddy--selection-status))))))
    (let ((ollama-buddy-in-buffer-replace 'in-buffer))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (should (string-suffix-p " ✎ In-Buffer"
                                 (ollama-buddy--selection-status)))))
    (let ((ollama-buddy-in-buffer-replace 'chat))
      (with-temp-buffer
        (insert "hello world")
        (goto-char (point-min))
        (deactivate-mark)
        (should (string-suffix-p " ⇢ Chat"
                                 (ollama-buddy--selection-status))))))

(ert-deftest ollama-buddy-test-role-menu-labels-in-buffer-commands ()
  "Role-menu in-buffer commands are labelled [in-buffer]."
  :tags '(ui)
  (let ((ollama-buddy-command-definitions
         '((test-in-buffer
            :key ?x
            :description "Rewrite"
            :destination in-buffer
            :action ignore)
           (test-chat
            :key ?y
            :description "Explain"
            :destination chat
            :action ignore)))
        (ollama-buddy--role-menu-cache nil)
        (ollama-buddy--role-menu-cache-key nil))
    (let* ((groups (ollama-buddy--role-menu-build-groups))
           (group (car groups))
           (specs (cl-loop for i from 1 below (length group)
                           collect (aref group i))))
      (let ((in-buffer-spec (assoc "x" specs))
            (chat-spec (assoc "y" specs)))
        (should in-buffer-spec)
        (should chat-spec)
        (should (string-suffix-p " [in-buffer]" (nth 1 in-buffer-spec)))
        (should-not (string-match-p "in-buffer" (nth 1 chat-spec)))))))

(ert-deftest ollama-buddy-test-role-menu-has-roles-directory ()
  "The role menu provides Roles directory on D."
  :tags '(ui)
  (with-temp-buffer
    (cl-letf (((symbol-function 'transient-setup)
               (lambda (&rest _) nil)))
      (ollama-buddy-role-transient-menu))
    (should (eq (ollama-buddy-test--suffix-command
                 'ollama-buddy--role-transient-menu-impl "D")
                #'ollama-buddy-roles-open-directory))
    (should (eq (ollama-buddy-test--suffix-command
                 'ollama-buddy--role-transient-menu-impl "W")
                #'ollama-buddy-toggle-in-buffer-replace))
    (let ((w (transient-get-suffix 'ollama-buddy--role-transient-menu-impl "W")))
      (should (plist-get (cdr w) :transient))
      (should (functionp (plist-get (cdr w) :description))))))

(provide 'ollama-buddy-transient-test)
;;; ollama-buddy-transient-test.el ends here
