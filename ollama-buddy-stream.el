;;; ollama-buddy-stream.el --- Line-buffered Markdown to Org streaming -*- lexical-binding: t; -*-

;; Author: James Dyer <captainflasmr@gmail.com>
;; Version: 8.0.1
;; Package-Requires: ((emacs "29.1"))
;; Keywords: applications, tools, convenience
;; URL: https://github.com/captainflasmr/ollama-buddy
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; Streaming models emit Markdown token by token.  The chat buffer is Org.
;; Converting the whole response at the end works, but during the stream the
;; buffer contains raw Markdown, and converting a partially streamed region can
;; rewrite text and disturb folds.
;;
;; This module converts complete lines as they arrive and leaves the unfinished
;; line in a small state object until the next newline or the end of the
;; response.  A line is converted once and never rewritten.  Fenced code blocks
;; are tracked across lines, so a code fence that spans several chunks still
;; becomes one Org source block.
;;
;; The module has no dependencies on the rest of Ollama Buddy.  Callers insert
;; the strings it returns and decide when to start or flush a converter.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup ollama-buddy-stream nil
  "Streaming options for Ollama Buddy."
  :group 'ollama-buddy)

(defcustom ollama-buddy-stream-live-conversion nil
  "Experimental: convert Markdown to Org line by line while streaming.
This option is opt-in and nil by default.  When non-nil, complete
lines are converted as they arrive instead of converting the whole
response at the end.  The response is still accumulated as raw
Markdown for history and the kill register.  When nil, the whole
response is converted once at the end, as before.  This option only
has an effect when `ollama-buddy-convert-markdown-to-org' is non-nil."
  :type 'boolean
  :group 'ollama-buddy-stream)

(defcustom ollama-buddy-stream-shadow-buffer nil
  "When non-nil, mirror raw Markdown to a read-only shadow buffer.
The shadow buffer receives every streamed chunk before line-buffered
conversion, so a long unfinished line is visible while it arrives.
It is only populated while `ollama-buddy-stream-live-conversion' and
`ollama-buddy-convert-markdown-to-org' are both non-nil.  Show it with
`ollama-buddy-stream-shadow-show'."
  :type 'boolean
  :group 'ollama-buddy-stream)

(defconst ollama-buddy-stream--fence-regexp
  "\\`\\([ \t]*\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\([^`[:space:]]*\\)[^`]*\\'"
  "Regexp for a Markdown fence line: indent, fence, language.")

(cl-defstruct (ollama-buddy-stream-converter
               (:constructor ollama-buddy-stream-converter-make)
               (:copier nil))
  "State for line-buffered Markdown to Org conversion."
  (level 2 :documentation "Org level offset for Markdown headings.")
  (fence nil :documentation "The open code fence string, or nil.")
  (fence-indent 0 :documentation "Indentation of the open code fence.")
  (pending "" :documentation "The unfinished line, without a newline.")
  (last-empty nil :documentation "Non-nil after an empty line was emitted.")
  (used nil :documentation "Non-nil once the converter has emitted text."))

(defvar-local ollama-buddy-stream--converter nil
  "The live converter of the current buffer, or nil.")

(defvar-local ollama-buddy-stream--shadow-buffer nil
  "The raw Markdown shadow buffer of the current chat buffer, or nil.")

(defvar-local ollama-buddy-stream--inline-overlay nil
  "Overlay showing the unfinished raw Markdown line in the chat buffer.")

(defun ollama-buddy-stream-active-p ()
  "Return non-nil when live Markdown to Org conversion is enabled.
This checks both `ollama-buddy-stream-live-conversion' and
`ollama-buddy-convert-markdown-to-org'."
  (and ollama-buddy-stream-live-conversion
       (bound-and-true-p ollama-buddy-convert-markdown-to-org)))

(defun ollama-buddy-stream--inline-clear ()
  "Remove the inline raw Markdown preview overlay."
  (when (overlayp ollama-buddy-stream--inline-overlay)
    (delete-overlay ollama-buddy-stream--inline-overlay))
  (setq ollama-buddy-stream--inline-overlay nil))

(defun ollama-buddy-stream--inline-update (text)
  "Show unfinished raw Markdown TEXT inline in the current chat buffer.
The text uses the `shadow' face and is removed again when the line is
converted or the response ends."
  (ollama-buddy-stream--inline-clear)
  (when (and ollama-buddy-stream-shadow-buffer
             (ollama-buddy-stream-active-p)
             text
             (not (string-empty-p text)))
    (let ((overlay (make-overlay (point-max) (point-max) nil t t)))
      (overlay-put overlay 'after-string (propertize text 'face 'shadow))
      (overlay-put overlay 'priority 100)
      (setq ollama-buddy-stream--inline-overlay overlay))))

(defun ollama-buddy-stream-pending-text ()
  "Return the raw Markdown line waiting for a newline, or nil."
  (and ollama-buddy-stream--converter
       (ollama-buddy-stream-converter-pending
        ollama-buddy-stream--converter)))

(defun ollama-buddy-stream--shadow-name (&optional buffer)
  "Return the raw Markdown shadow buffer name for BUFFER."
  (format "*Ollama Buddy Raw Stream: %s*"
          (string-trim (buffer-name (or buffer (current-buffer)))
                       "\\*" "\\*")))

(defun ollama-buddy-stream--shadow-ensure (&optional buffer)
  "Return the raw Markdown shadow buffer for BUFFER, creating it if needed."
  (when ollama-buddy-stream-shadow-buffer
    (let* ((source (or buffer (current-buffer)))
           (shadow (get-buffer-create
                    (ollama-buddy-stream--shadow-name source))))
      (with-current-buffer shadow
        (unless (derived-mode-p 'fundamental-mode)
          (fundamental-mode))
        (setq buffer-read-only t)
        (visual-line-mode 1)
        (setq header-line-format
              "Raw Markdown stream (read-only; updates while streaming)"))
      (with-current-buffer source
        (setq-local ollama-buddy-stream--shadow-buffer shadow))
      shadow)))

(defun ollama-buddy-stream-shadow-start ()
  "Clear and prepare the raw Markdown shadow buffer for a new response."
  (when (and ollama-buddy-stream-shadow-buffer
             (ollama-buddy-stream-active-p))
    (when-let* ((shadow (ollama-buddy-stream--shadow-ensure)))
      (with-current-buffer shadow
        (let ((inhibit-read-only t))
          (erase-buffer))))))

(defun ollama-buddy-stream--shadow-append (text)
  "Append raw streaming TEXT to the live shadow buffer, when enabled."
  (when (and ollama-buddy-stream-shadow-buffer
             (ollama-buddy-stream-active-p)
             (stringp text)
             (not (string-empty-p text)))
    (let ((shadow (if (buffer-live-p ollama-buddy-stream--shadow-buffer)
                      ollama-buddy-stream--shadow-buffer
                    (ollama-buddy-stream--shadow-ensure))))
      (when (buffer-live-p shadow)
        (with-current-buffer shadow
          (let* ((inhibit-read-only t)
                 (window (get-buffer-window shadow t))
                 (follow (and window (= (window-point window) (point-max)))))
            (goto-char (point-max))
            (insert text)
            (when (and window follow)
              (set-window-point window (point-max)))))))))

(defun ollama-buddy-stream-shadow-show (&optional buffer)
  "Show the raw Markdown shadow buffer for BUFFER in a side window.
BUFFER defaults to the current buffer."
  (interactive)
  (let* ((source (or buffer (current-buffer)))
         (shadow (with-current-buffer source
                   (or (and (buffer-live-p ollama-buddy-stream--shadow-buffer)
                            ollama-buddy-stream--shadow-buffer)
                       (ollama-buddy-stream--shadow-ensure)))))
    (unless shadow
      (user-error "Raw Markdown shadow buffer is disabled"))
    (display-buffer
     shadow
     '((display-buffer-reuse-window display-buffer-in-side-window)
       (side . right)
       (slot . 0)
       (window-width . 0.33)))
    (with-current-buffer shadow
      (goto-char (point-max)))
    shadow))

(defun ollama-buddy-stream-shadow-hide (&optional buffer)
  "Hide the raw Markdown shadow buffer for BUFFER.
BUFFER defaults to the current buffer."
  (interactive)
  (let* ((source (or buffer (current-buffer)))
         (shadow (with-current-buffer source
                   (and (buffer-live-p ollama-buddy-stream--shadow-buffer)
                        ollama-buddy-stream--shadow-buffer))))
    (when shadow
      (dolist (window (get-buffer-window-list shadow nil t))
        (ignore-errors (delete-window window))))))

(defun ollama-buddy-stream-start (&optional level)
  "Start a new live conversion with heading LEVEL.
When live conversion is disabled, clear any previous converter instead.
When enabled, clear the raw Markdown shadow buffer and inline preview
for the new response."
  (ollama-buddy-stream--inline-clear)
  (setq ollama-buddy-stream--converter
        (when (ollama-buddy-stream-active-p)
          (ollama-buddy-stream-converter-make :level (or level 2))))
  (ollama-buddy-stream-shadow-start))

(defun ollama-buddy-stream-clear ()
  "Forget the live converter of the current buffer."
  (ollama-buddy-stream--inline-clear)
  (setq ollama-buddy-stream--converter nil))

(defun ollama-buddy-stream-used-p ()
  "Return non-nil when the live converter has emitted text."
  (and ollama-buddy-stream--converter
       (ollama-buddy-stream-converter-used ollama-buddy-stream--converter)))

(defun ollama-buddy-stream-set-level (level)
  "Set the Org heading LEVEL of the live converter, when there is one."
  (when ollama-buddy-stream--converter
    (setf (ollama-buddy-stream-converter-level
           ollama-buddy-stream--converter)
          level)))

(defun ollama-buddy-stream--ensure-converter (&optional level)
  "Return the live converter, creating it with LEVEL when necessary."
  (or ollama-buddy-stream--converter
      (setq ollama-buddy-stream--converter
            (ollama-buddy-stream-converter-make :level (or level 2)))))

(defun ollama-buddy-stream--fence-close-p (fence line)
  "Return non-nil when LINE closes the open FENCE."
  (and (string-match "\\`\\([ \t]*\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\'" line)
       (string-prefix-p fence (match-string 2 line))))

(defun ollama-buddy-stream--protect-code (line)
  "Replace inline code spans in LINE with placeholders.
Return (PROTECTED . CODES), where CODES are the code strings in order."
  (let ((codes nil)
        (counter 0))
    (while (string-match "`\\([^`\n]+\\)`" line)
      (push (match-string 1 line) codes)
      (setq line (replace-match (format "\x00%d\x00" counter) t t line))
      (setq counter (1+ counter)))
    (cons line (nreverse codes))))

(defun ollama-buddy-stream--restore-code (text codes)
  "Restore the inline code strings CODES into TEXT as Org code spans."
  (let ((counter 0))
    (dolist (code codes)
      (setq text (replace-regexp-in-string
                  (regexp-quote (format "\x00%d\x00" counter))
                  (concat "=" code "=")
                  text t t))
      (setq counter (1+ counter)))
    text))

(defun ollama-buddy-stream--convert-heading (level line)
  "Convert a Markdown or Org heading at LEVEL in LINE."
  (cond
   ;; Markdown H2 and deeper.  A single # is commonly a shell comment.
   ((string-match "\\`\\(#\\{2,\\}\\)[ \t]+\\(.*?\\)[ \t#]*\\'" line)
    (concat (make-string (+ level (length (match-string 1 line))) ?*)
            " " (match-string 2 line)))
   ;; Org headings that the model emitted directly.  Leave headings that
   ;; are already deep enough alone.
   ((string-match "\\`\\(\\*\\{2,\\}\\) " line)
    (let ((stars (match-string 1 line)))
      (if (< (length stars) (+ level 2))
          (concat (make-string (+ level (length stars)) ?*)
                  " " (substring line (match-end 0)))
        line)))
   (t line)))

(defun ollama-buddy-stream--convert-inline-line (converter line)
  "Convert the inline Markdown of LINE with CONVERTER.
Headings, lists, emphasis, links, rules and quotes are handled.  Inline
code is protected first so its contents are not changed."
  (if (string-empty-p line)
      line
    (let* ((protected (ollama-buddy-stream--protect-code line))
           (text (car protected))
           (codes (cdr protected))
           (level (ollama-buddy-stream-converter-level converter)))
      (setq text (ollama-buddy-stream--convert-heading level text))

      ;; Lists: -, *, + all become Org dash lists.
      (setq text (replace-regexp-in-string "^\\([ \t]*\\)[*+-] " "\\1- " text))

      ;; Bold.  Skip a line that is an Org heading.
      (unless (string-match-p "\\`\\*+ " text)
        (setq text (replace-regexp-in-string
                    "\\*\\*\\(.+?\\)\\*\\*" "*\\1*" text)))

      ;; Italics.
      (setq text (replace-regexp-in-string
                  "\\_<_\\([^_]+\\)_\\_>" "/\\1/" text))

      ;; Images before links.
      (setq text (replace-regexp-in-string
                  "!\\[\\(?:[^]]*\\)\\](\\([^)]+\\))" "[[\\1]]" text))

      ;; Links.
      (setq text (replace-regexp-in-string
                  "\\[\\([^]]+\\)\\](\\([^)]+\\))" "[[\\2][\\1]]" text))

      ;; Horizontal rules.
      (setq text (replace-regexp-in-string
                  "^[ \t]*\\(-\\{3,\\}\\|\\*\\{3,\\}\\|_\\{3,\\}\\)[ \t]*$"
                  "-----" text))

      ;; Blockquotes.
      (setq text (replace-regexp-in-string "^> \\(.*\\)$" ": \\1" text))

      ;; Common UTF-8 mojibake from a few models.
      (setq text (replace-regexp-in-string "â€" "-" text))

      (ollama-buddy-stream--restore-code text codes))))

(defun ollama-buddy-stream--convert-line (converter line)
  "Convert one complete Markdown LINE with CONVERTER.
Return the Org text for LINE, without a newline."
  (let ((fence (ollama-buddy-stream-converter-fence converter)))
    (cond
     ;; Inside a fence: a matching close ends it; other lines stay raw.
     (fence
      (if (ollama-buddy-stream--fence-close-p fence line)
          (progn
            (setf (ollama-buddy-stream-converter-fence converter) nil)
            (concat (make-string
                     (ollama-buddy-stream-converter-fence-indent converter)
                     ?\s)
                    "#+end_src"))
        line))
     ;; A fence opens a source block.
     ((string-match ollama-buddy-stream--fence-regexp line)
      (let ((indent (length (match-string 1 line)))
            (marker (match-string 2 line))
            (lang (match-string 3 line)))
        (setf (ollama-buddy-stream-converter-fence converter) marker
              (ollama-buddy-stream-converter-fence-indent converter) indent)
        (concat (make-string indent ?\s)
                "#+begin_src"
                (if (string-empty-p lang) "" (concat " " lang)))))
     (t (ollama-buddy-stream--convert-inline-line converter line)))))

(defun ollama-buddy-stream-feed (text &optional level)
  "Convert the complete lines in TEXT and return the Org text.
The unfinished final line is kept in the converter until the next call
or `ollama-buddy-stream-flush'.  LEVEL is the heading offset, used when
this creates a new converter."
  (if (or (null text) (string-empty-p text))
      ""
    (let* ((converter (ollama-buddy-stream--ensure-converter level))
           (pending (concat (ollama-buddy-stream-converter-pending converter)
                            text))
           (parts (split-string pending "\n"))
           (complete (butlast parts))
           (tail (car (last parts)))
           (output nil))
      (setf (ollama-buddy-stream-converter-pending converter) tail)
      (dolist (line complete)
        (let* ((in-fence (ollama-buddy-stream-converter-fence converter))
               (converted (ollama-buddy-stream--convert-line converter line)))
          ;; Collapse runs of blank lines outside code blocks.
          (unless (and (not in-fence)
                       (string-empty-p line)
                       (ollama-buddy-stream-converter-last-empty converter))
            (push (concat converted "\n") output)
            (setf (ollama-buddy-stream-converter-last-empty converter)
                  (and (not in-fence) (string-empty-p line))))))
      (when output
        (setf (ollama-buddy-stream-converter-used converter) t))
      (apply #'concat (nreverse output)))))

(defun ollama-buddy-stream-flush ()
  "Flush the unfinished line of the live converter.
Also close an open code fence.  Return the text to insert, or nil."
  (ollama-buddy-stream--inline-clear)
  (when ollama-buddy-stream--converter
    (let* ((converter ollama-buddy-stream--converter)
           (pending (ollama-buddy-stream-converter-pending converter))
           (parts nil))
      (unless (string-empty-p pending)
        (push (ollama-buddy-stream--convert-line converter pending) parts)
        (setf (ollama-buddy-stream-converter-pending converter) ""))
      (when (ollama-buddy-stream-converter-fence converter)
        (push (concat (make-string
                       (ollama-buddy-stream-converter-fence-indent converter)
                       ?\s)
                      "#+end_src")
              parts)
        (setf (ollama-buddy-stream-converter-fence converter) nil))
      (when parts
        (setf (ollama-buddy-stream-converter-used converter) t)
        (string-join (nreverse parts) "\n")))))

(defun ollama-buddy-stream-insert-text (text)
  "Insert TEXT at point, converting complete lines when enabled.
When live conversion is disabled, insert TEXT unchanged.  The raw
TEXT is also appended to the read-only shadow buffer when that option
is enabled."
  (if (ollama-buddy-stream-active-p)
      (progn
        (ollama-buddy-stream--shadow-append text)
        (ollama-buddy-stream--inline-clear)
        (let ((converted (ollama-buddy-stream-feed text)))
          (unless (string-empty-p converted)
            (insert converted)))
        (ollama-buddy-stream--inline-update
         (ollama-buddy-stream-pending-text)))
    (ollama-buddy-stream--inline-clear)
    (insert text)))

(defun ollama-buddy-stream-flush-insert ()
  "Insert the unfinished line and close an open code fence, when active."
  (when (and (ollama-buddy-stream-active-p)
             ollama-buddy-stream--converter)
    (ollama-buddy-stream--inline-clear)
    (let ((converted (ollama-buddy-stream-flush)))
      (when converted
        (insert converted)))
    (ollama-buddy-stream--inline-clear)))

(provide 'ollama-buddy-stream)
;;; ollama-buddy-stream.el ends here
