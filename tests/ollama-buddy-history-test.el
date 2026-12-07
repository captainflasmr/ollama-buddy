;;; ollama-buddy-history-test.el --- History view tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'ollama-buddy)

(ert-deftest ollama-buddy-test-history-toggle-early-return ()
  "Declining to discard edits returns from the toggle without error."
  :tags '(ui)
  (with-temp-buffer
    (setq-local ollama-buddy--history-view-mode 'edit)
    (setq-local ollama-buddy-editing-history t)
    (insert "unsaved history")
    (set-buffer-modified-p t)
    (let ((ollama-buddy--current-model "test-model"))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (should-not (ollama-buddy-history-toggle-edit-model))
        (should (eq ollama-buddy--history-view-mode 'edit))
        (should ollama-buddy-editing-history)))))

(ert-deftest ollama-buddy-test-history-display-tool-calls ()
  "The history display shows tool names, arguments, and results."
  (let* ((history
          '(((role . "user") (content . "create tmp.txt"))
            ((role . "assistant") (content . "")
             (tool_calls
              . [((id . "call_1")
                  (type . "function")
                  (function
                   (name . "write_file")
                   (arguments . "{\"content\":\"hello world\",\"path\":\"~/tmp.txt\"}"))) ]))
            ((role . "tool") (tool_call_id . "call_1")
             (content . "Successfully wrote 1 lines (11) to ~/tmp.txt"))
            ((role . "assistant") (content . "Created."))
            ((role . "user") (content . "remove it"))
            ((role . "assistant") (content . "")
             (tool_calls
              . [((id . "call_2")
                  (type . "function")
                  (function
                   (name . "execute_shell")
                   (arguments . "{\"command\":\"rm ~/tmp.txt\"}"))) ]))
            ((role . "tool") (tool_call_id . "call_2") (content . ""))
            ((role . "assistant") (content . "Removed."))))
         (display (ollama-buddy--history-format-display "p:gpt-4.1" history)))
    (should (string-match-p "History contains 8 messages (2 user prompts)"
                            display))
    (should (string-match-p "\\* \\[ASSISTANT\\]" display))
    (should (string-match-p "\\*\\* Tool Calls" display))
    (should (string-match-p "\\*\\*\\* write_file" display))
    (should (string-match-p "\\*\\*\\* execute_shell" display))
    (should (string-match-p "\"content\"" display))
    (should (string-match-p "\\* \\[TOOL RESULT: write_file\\]" display))
    (should (string-match-p "\\* \\[TOOL RESULT: execute_shell\\]" display))
    (should (string-match-p "(empty result)" display))
    (should (string-match-p "Successfully wrote 1 lines" display)))
  ;; Empty history still renders a useful message.
  (should (string-match-p "No conversation history available"
                          (ollama-buddy--history-format-display "m" nil))))

(provide 'ollama-buddy-history-test)
;;; ollama-buddy-history-test.el ends here
