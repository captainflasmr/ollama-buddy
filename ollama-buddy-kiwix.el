;;; ollama-buddy-kiwix.el --- Offline Wikipedia tool via Kiwix -*- lexical-binding: t; -*-

;; Author: James Dyer <captainflasmr@gmail.com>
;; Keywords: applications, tools, convenience
;; URL: https://github.com/captainflasmr/ollama-buddy

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; This module exposes a local offline Wikipedia as an LLM tool.  It
;; talks to `kiwix-serve', which serves a downloaded ZIM file and
;; provides a full-text search API backed by the index embedded in the
;; ZIM.  No cloud service and no pre-computed embedding index are
;; required.
;;
;; Setup:
;;
;;   1. Download a Wikipedia ZIM file, for example
;;      `wikipedia_en_all_nopic' from https://library.kiwix.org.
;;
;;   2. Start the server:
;;
;;        kiwix-serve --port 8080 --address 127.0.0.1 \
;;          ~/zim/wikipedia_en_all_nopic_YYYY-MM.zim
;;
;;   3. Enable tool calling in Ollama Buddy:
;;
;;        (setq ollama-buddy-tools-enabled t)
;;
;;   4. Opt in by loading this module explicitly.  Unlike the built-in
;;      web-search and RAG modules, the main package does not require
;;      this file:
;;
;;        (require 'ollama-buddy-kiwix)
;;
;; The `wikipedia_search' tool is registered when this module loads.
;; When `ollama-buddy-kiwix-prefer' is non-nil, a system-prompt
;; instruction asks the model to consult Wikipedia before answering
;; factual questions.  Use `M-x ollama-buddy-kiwix-status' to verify the
;; server and `M-x ollama-buddy-kiwix-register-tool' to re-register after
;; a customisation change.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'json)
(require 'shr)
(require 'subr-x)
(require 'url)
(require 'ollama-buddy-core)
(require 'ollama-buddy-tools)

(defgroup ollama-buddy-kiwix nil
  "Offline Wikipedia integration through Kiwix."
  :group 'ollama-buddy
  :prefix "ollama-buddy-kiwix-")

(defcustom ollama-buddy-kiwix-enabled t
  "Whether to register the offline Wikipedia tool when this module loads.
Requiring `ollama-buddy-kiwix' is the opt-in.  Set this to nil before
loading the module only if you want the helper commands without
registering the tool."
  :type 'boolean
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-base-url "http://127.0.0.1:8080"
  "Base URL of the local `kiwix-serve' instance.
Do not include a trailing slash."
  :type 'string
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-book nil
  "Exact ZIM name to search, or nil to auto-detect one.
For example, \"wikipedia_en_all_nopic_2026-06\" as reported in the
Kiwix content link (usually the ZIM filename without the extension).
When nil, the book is discovered from the Kiwix OPDS catalogue,
preferring a name that matches
`ollama-buddy-kiwix-book-preference'."
  :type '(choice (const :tag "Auto-detect" nil)
                 string)
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-book-preference "wikipedia_en_all_nopic"
  "Regexp used to choose a ZIM book when auto-detecting.
The first book whose name matches is used.  If nothing matches, a
book whose name contains \"wikipedia\" is chosen, then the first
available book."
  :type 'regexp
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-max-results 6
  "Maximum number of search hits to include in a tool result."
  :type 'integer
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-max-articles 1
  "Maximum number of full article extracts to fetch per query.
Search snippets are returned for all hits; full extracts are fetched
only for this many top results.  One extract is usually enough and
keeps the tool result focused; the model can search again for related
topics."
  :type 'integer
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-article-max-chars 3500
  "Maximum number of characters taken from each article.
Wikipedia articles can be very long; limiting the extract keeps tool
results within a reasonable context budget."
  :type 'integer
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-snippet-length 350
  "Maximum number of characters per search snippet."
  :type 'integer
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-timeout 30
  "Timeout in seconds for requests to `kiwix-serve'."
  :type 'integer
  :group 'ollama-buddy-kiwix)

(defcustom ollama-buddy-kiwix-prefer t
  "When non-nil, ask the model to prefer Wikipedia for factual questions.
This adds an instruction to the effective system prompt through
`ollama-buddy-system-prompt-additions'."
  :type 'boolean
  :group 'ollama-buddy-kiwix)

(defconst ollama-buddy-kiwix--tool-name "wikipedia_search"
  "Name of the offline Wikipedia tool.")

(defconst ollama-buddy-kiwix--tool-description
  (concat
   "Search and read the local offline Wikipedia (Kiwix). "
   "PREFERRED SOURCE for factual, historical, biographical, scientific, "
   "geographic, cultural, or general-knowledge questions: call this tool "
   "FIRST and base your answer on the returned article extracts instead of "
   "relying on memory. Prefer it over web search for stable encyclopedic "
   "knowledge, and do not answer such questions from memory when this tool "
   "is available. Use it for encyclopedic knowledge only; skip it for casual "
   "conversation, programming, file, or task-specific questions. Returns "
   "ranked article titles, URLs, snippets, and article extracts.")
  "Description shown to the model for the Wikipedia tool.")

(defvar ollama-buddy-kiwix--book-cache nil
  "Cached auto-detected ZIM book name.")

(defvar ollama-buddy-kiwix--last-results nil
  "Most recent raw search results, retained for debugging.")

;;; HTTP helpers

(defun ollama-buddy-kiwix--url (path &optional params)
  "Build a Kiwix URL from PATH and optional PARAMS.
PARAMS is an alist of (KEY . VALUE) query parameters."
  (let ((base (string-trim-right ollama-buddy-kiwix-base-url "/")))
    (concat base path
            (when params
              (concat "?"
                      (mapconcat (lambda (pair)
                                   (format "%s=%s"
                                           (car pair)
                                           (url-hexify-string
                                            (format "%s" (cdr pair)))))
                                 params
                                 "&"))))))

(defun ollama-buddy-kiwix--http-get (url)
  "Fetch URL synchronously and return the response body as a string.
Signal an error if the server is unreachable, the request times out,
or the response status is not 200."
  (let ((buffer (let ((url-show-status nil))
                  (url-retrieve-synchronously
                   url t t ollama-buddy-kiwix-timeout))))
    (unless buffer
      (error "Kiwix server did not respond within %s seconds (%s)"
             ollama-buddy-kiwix-timeout url))
    (unwind-protect
        (with-current-buffer buffer
          (let ((status (bound-and-true-p url-http-response-status)))
            (unless status
              (error "Could not connect to kiwix-serve at %s"
                     ollama-buddy-kiwix-base-url))
            (unless (= status 200)
              (error "Kiwix-serve returned HTTP %s for %s" status url)))
          (goto-char (point-min))
          (unless (re-search-forward "\r?\n\r?\n" nil t)
            (error "Malformed HTTP response from %s" url))
          (decode-coding-string
           (buffer-substring-no-properties (point) (point-max))
           'utf-8))
      (kill-buffer buffer))))

;;; XML and text helpers

(defun ollama-buddy-kiwix--parse-xml (xml)
  "Parse XML and return the DOM, or nil on failure."
  (condition-case nil
      (with-temp-buffer
        (insert xml)
        (libxml-parse-xml-region (point-min) (point-max)))
    (error nil)))

(defun ollama-buddy-kiwix--dom-text (node)
  "Return concatenated textual content under NODE."
  (cond
   ((stringp node) node)
   ((consp node)
    (mapconcat #'ollama-buddy-kiwix--dom-text (cddr node) ""))
   (t "")))

(defun ollama-buddy-kiwix--node-text (node tag)
  "Return trimmed text of the first TAG element under NODE."
  (when-let* ((child (car (dom-by-tag node tag))))
    (string-trim (ollama-buddy-kiwix--dom-text child))))

(defun ollama-buddy-kiwix--decode-entities (text)
  "Decode the common XML entities in TEXT."
  (let ((result (or text "")))
    (setq result (replace-regexp-in-string "&lt;" "<" result t t))
    (setq result (replace-regexp-in-string "&gt;" ">" result t t))
    (setq result (replace-regexp-in-string "&quot;" "\"" result t t))
    (setq result (replace-regexp-in-string "&apos;" "'" result t t))
    (setq result (replace-regexp-in-string "&#39;" "'" result t t))
    (setq result (replace-regexp-in-string "&nbsp;" " " result t t))
    (setq result (replace-regexp-in-string "&amp;" "&" result t t))
    result))

(defun ollama-buddy-kiwix--clean-text (text)
  "Strip tags, decode entities and collapse whitespace in TEXT."
  (when text
    (string-trim
     (replace-regexp-in-string
      "[[:space:]]+" " "
      (ollama-buddy-kiwix--decode-entities
       (replace-regexp-in-string "<[^>]+>" "" text))))))

(defun ollama-buddy-kiwix--normalize-article (text)
  "Normalise extracted article TEXT while preserving paragraphs."
  (string-trim
   (replace-regexp-in-string
    "\n\\{3,\\}" "\n\n"
    (replace-regexp-in-string "[ \t]+\n" "\n" (or text "")))))

(defun ollama-buddy-kiwix--truncate (text max)
  "Truncate TEXT to at most MAX characters at a word boundary."
  (let ((text (or text "")))
    (if (<= (length text) max)
        text
      (let* ((head (substring text 0 max))
             (cut (or (string-match "[ \t\n][^ \t\n]*\\'" head)
                      max)))
        (concat (substring head 0 cut) "...")))))

;;; Catalogue and search

(defun ollama-buddy-kiwix--entry-zim-name (entry)
  "Return the ZIM name from ENTRY's Kiwix content link.
The OPDS `<name>' element is the book's display name and is not
necessarily the identifier accepted by the `/search' endpoint.  The
content link carries the ZIM name derived from the filename."
  (let ((link (cl-find-if
               (lambda (node)
                 (and (eq (car-safe node) 'link)
                      (equal (dom-attr node 'type) "text/html")
                      (dom-attr node 'href)))
               (dom-by-tag entry 'link))))
    (when link
      (let ((href (dom-attr link 'href)))
        (when (string-match "/content/\\([^/?#]+\\)" href)
          (match-string 1 href))))))

(defun ollama-buddy-kiwix--parse-books (xml)
  "Parse OPDS XML and return an alist of (ZIM-NAME . TITLE)."
  (when-let* ((dom (ollama-buddy-kiwix--parse-xml xml)))
    (delq nil
          (mapcar
           (lambda (entry)
             (when-let* ((name (or (ollama-buddy-kiwix--entry-zim-name entry)
                                   (ollama-buddy-kiwix--node-text entry 'name))))
               (cons name (or (ollama-buddy-kiwix--node-text entry 'title)
                              name))))
           (dom-by-tag dom 'entry)))))

(defun ollama-buddy-kiwix--fetch-books ()
  "Return the books advertised by the local Kiwix server."
  (ollama-buddy-kiwix--parse-books
   (ollama-buddy-kiwix--http-get
    (ollama-buddy-kiwix--url "/catalog/v2/entries"
                             '(("count" . "-1"))))))

(defun ollama-buddy-kiwix--book-name (&optional refresh)
  "Return the ZIM book name to search.
When REFRESH is non-nil, discard the cached auto-detected name."
  (cond
   ((and (stringp ollama-buddy-kiwix-book)
         (not (string-empty-p ollama-buddy-kiwix-book)))
    ollama-buddy-kiwix-book)
   ((and (not refresh) ollama-buddy-kiwix--book-cache)
    ollama-buddy-kiwix--book-cache)
   (t
    (let* ((books (ollama-buddy-kiwix--fetch-books))
           (match (or (cl-find-if
                       (lambda (book)
                         (and (stringp ollama-buddy-kiwix-book-preference)
                              (not (string-empty-p
                                    ollama-buddy-kiwix-book-preference))
                              (string-match-p ollama-buddy-kiwix-book-preference
                                              (car book))))
                       books)
                      (cl-find-if
                       (lambda (book)
                         (string-match-p "wikipedia" (car book)))
                       books)
                      (car books))))
      (unless match
        (error "Kiwix is running but no ZIM books are available"))
      (setq ollama-buddy-kiwix--book-cache (car match))
      (car match)))))

(defun ollama-buddy-kiwix--parse-search-results (xml)
  "Parse a Kiwix search XML response and return result plists.
Each result has :title, :url and :snippet keys."
  (let* ((dom (ollama-buddy-kiwix--parse-xml xml))
         (items (and dom (dom-by-tag dom 'item))))
    (if items
        (delq nil
              (mapcar
               (lambda (item)
                 (let ((title (ollama-buddy-kiwix--node-text item 'title))
                       (url (ollama-buddy-kiwix--node-text item 'link))
                       (snippet (ollama-buddy-kiwix--clean-text
                                 (ollama-buddy-kiwix--node-text item 'description))))
                   (when (and title url)
                     (list :title title :url url :snippet (or snippet "")))))
               items))
      ;; Fall back to a tolerant regexp parse when the XML is not
      ;; well-formed (for example because a snippet contains raw HTML).
      (with-temp-buffer
        (insert xml)
        (goto-char (point-min))
        (let (results)
          (while (re-search-forward "<item>\\(.*?\\)</item>" nil t)
            (let ((item (match-string 1)))
              (when (string-match "<title>\\(.*?\\)</title>" item)
                (let ((title (ollama-buddy-kiwix--clean-text (match-string 1 item)))
                      (url (when (string-match "<link>\\(.*?\\)</link>" item)
                             (string-trim (match-string 1 item))))
                      (snippet (when (string-match "<description>\\(.*?\\)</description>" item)
                                 (ollama-buddy-kiwix--clean-text
                                  (match-string 1 item)))))
                  (when (and title url)
                    (push (list :title title :url url :snippet (or snippet ""))
                          results))))))
          (nreverse results))))))

(defun ollama-buddy-kiwix--suggest (query book limit)
  "Return up to LIMIT title-match results for QUERY in BOOK.
Uses Kiwix's title suggestion endpoint, which ranks exact and prefix
title matches better than the full-text index does for long articles."
  (condition-case nil
      (let* ((url (ollama-buddy-kiwix--url
                   "/suggest"
                   (list (cons "content" book)
                         (cons "term" query)
                         (cons "count" limit))))
             (body (ollama-buddy-kiwix--http-get url))
             (json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (items (json-read-from-string body)))
        (delq nil
              (mapcar
               (lambda (item)
                 (when (equal (alist-get 'kind item) "path")
                   (let ((title (alist-get 'value item))
                         (path (alist-get 'path item)))
                     (when (and (stringp title) (stringp path))
                       (list :title title
                             :url (concat "/content/" book "/"
                                          (url-hexify-string path))
                             :snippet "Exact or prefix title match.")))))
               items)))
    (error nil)))

(defconst ollama-buddy-kiwix--query-stopwords
  '("a" "an" "the" "of" "in" "on" "at" "for" "to" "from" "by" "with"
    "and" "or" "what" "who" "whom" "whose" "when" "where" "why" "how"
    "is" "was" "were" "are" "be" "been" "being" "do" "does" "did"
    "can" "could" "would" "should" "will" "shall" "may" "might"
    "tell" "me" "please" "give" "show" "find"
    "original" "name" "named" "called" "also"
    "history" "historical" "information" "info" "details" "detail"
    "biography" "born" "known" "life" "story" "summary" "overview"
    "about" "much" "many" "long" "old" "tall" "big" "large" "small")
  "Words ignored when simplifying a natural-language Wikipedia query.")

(defun ollama-buddy-kiwix--simplify-query (query)
  "Return QUERY with question words and generic request words removed.
The original query is always tried first; this is only a fallback for
queries such as \"Manchester United original name\" whose extra words
hide the article title from the title-suggestion endpoint."
  (let* ((query (string-trim (or query "")))
         (cleaned (replace-regexp-in-string "[?!.,;:]+\\'" "" query))
         (words (split-string cleaned "[[:space:]]+" t))
         (kept (seq-remove
                (lambda (word)
                  (member (downcase word)
                          ollama-buddy-kiwix--query-stopwords))
                words)))
    (if kept
        (mapconcat #'identity kept " ")
      query)))

(defun ollama-buddy-kiwix--strong-suggestion-p (query suggestions)
  "Return non-nil when SUGGESTIONS contains a strong title match for QUERY."
  (cl-some (lambda (result)
             (>= (ollama-buddy-kiwix--title-score
                  query (plist-get result :title))
                 60))
           suggestions))

(defun ollama-buddy-kiwix--query-and-suggestions (query book limit)
  "Return (EFFECTIVE-QUERY . SUGGESTIONS) for QUERY in BOOK.
LIMIT is the maximum number of title suggestions to request.  Try the
original query first, then its stopword-stripped form when the
original produces no exact or prefix title match."
  (let* ((original (ollama-buddy-kiwix--suggest query book limit))
         (simple (ollama-buddy-kiwix--simplify-query query)))
    (cond
     ((ollama-buddy-kiwix--strong-suggestion-p query original)
      (cons query original))
     ((and simple
           (not (string-empty-p simple))
           (not (string= (downcase simple) (downcase query))))
      (let ((simple-suggestions
             (ollama-buddy-kiwix--suggest simple book limit)))
        (if (ollama-buddy-kiwix--strong-suggestion-p simple simple-suggestions)
            (cons simple simple-suggestions)
          (cons query original))))
     (t
      (cons query original)))))

(defun ollama-buddy-kiwix--search (query &optional book limit)
  "Search the offline Wikipedia for QUERY in BOOK.
LIMIT defaults to `ollama-buddy-kiwix-max-results' and is capped at
the server's maximum of 140 results.  Full-text hits are combined
with title suggestions so that the main article for a title-like
query is not pushed out by list and outline pages.  Return a plist
with :query (the effective query after fallback simplification) and
:results."
  (let* ((book (or book (ollama-buddy-kiwix--book-name)))
         (limit (max 1 (min (or limit ollama-buddy-kiwix-max-results) 140)))
         (choice (ollama-buddy-kiwix--query-and-suggestions
                  query book (min 3 limit)))
         (effective-query (car choice))
         (titles (cdr choice))
         (url (ollama-buddy-kiwix--url
               "/search"
               (list (cons "pattern" effective-query)
                     (cons "books.name" book)
                     (cons "format" "xml")
                     (cons "pageLength" limit))))
         (fulltext (ollama-buddy-kiwix--parse-search-results
                    (ollama-buddy-kiwix--http-get url))))
    (list :query effective-query
          :results (append fulltext titles))))

;;; Article extraction

(defconst ollama-buddy-kiwix--ignored-tags
  '(script style noscript header footer nav aside img)
  "HTML tags whose contents should not be included in article extracts.")

(defconst ollama-buddy-kiwix--ignored-classes
  '("mw-editsection" "navbox" "vertical-navbox" "catlinks" "printfooter"
    "mw-jump-link" "noprint" "sistersitebox" "metadata" "hatnote" "footer"
    "zim-footer" "zim-header" "reference" "mw-ref" "thumb" "thumbcaption"
    "thumbinner" "gallery")
  "Class names whose elements should not be included in article extracts.")

(defun ollama-buddy-kiwix--ignored-class-p (node)
  "Return non-nil when NODE has one of the ignored classes."
  (when-let* ((class (and (consp node) (dom-attr node 'class))))
    (cl-some (lambda (name)
               (member name ollama-buddy-kiwix--ignored-classes))
             (split-string class "[[:space:]]+"))))

(defun ollama-buddy-kiwix--skip-node-p (node)
  "Return non-nil when NODE should be omitted from an article."
  (and (consp node)
       (or (memq (car node) ollama-buddy-kiwix--ignored-tags)
           (ollama-buddy-kiwix--ignored-class-p node))))

(defun ollama-buddy-kiwix--prune-dom (node)
  "Remove navigation and metadata children from NODE in place.
Return NODE."
  (when (consp node)
    (let ((children (cddr node)))
      (setcdr (cdr node)
              (cl-loop for child in children
                       unless (ollama-buddy-kiwix--skip-node-p child)
                       collect (progn
                                 (ollama-buddy-kiwix--prune-dom child)
                                 child)))))
  node)

(defun ollama-buddy-kiwix--html-to-text (html)
  "Render Kiwix article HTML to plain text."
  (with-temp-buffer
    (insert (or html ""))
    (let* ((dom (condition-case nil
                    (libxml-parse-html-region (point-min) (point-max))
                  (error nil)))
           (main (and dom
                      (or (car (dom-by-id dom "mw-content-text"))
                          (car (dom-by-tag dom 'article))
                          (car (dom-by-tag dom 'main))
                          (car (dom-by-class dom "mw-parser-output"))
                          (car (dom-by-class dom "content"))
                          dom))))
      (erase-buffer)
      (if main
          (let ((shr-width 100)
                (shr-use-fonts nil))
            (ollama-buddy-kiwix--prune-dom main)
            (shr-insert-document main))
        (insert (replace-regexp-in-string "<[^>]+>" " " html)))
      (ollama-buddy-kiwix--normalize-article
       (buffer-substring-no-properties (point-min) (point-max))))))

(defun ollama-buddy-kiwix--article-text (url)
  "Fetch the article at URL and return its text."
  (ollama-buddy-kiwix--html-to-text (ollama-buddy-kiwix--http-get url)))

(defun ollama-buddy-kiwix--absolute-url (url)
  "Turn a Kiwix-relative URL into an absolute one."
  (if (string-match-p "\\`https?://" url)
      url
    (concat (string-trim-right ollama-buddy-kiwix-base-url "/")
            (if (string-prefix-p "/" url) url (concat "/" url)))))

;;; Formatting and tool entry point

(defun ollama-buddy-kiwix--useful-result-p (result)
  "Return non-nil when RESULT is an article rather than a namespace page."
  (let ((title (downcase (or (plist-get result :title) ""))))
    (not (string-match-p
          "\\`\\(category\\|special\\|portal\\|wikipedia\\|help\\|template\\|file\\|draft\\|talk\\|user\\|module\\):"
          title))))

(defun ollama-buddy-kiwix--title-score (query title)
  "Score how well TITLE matches QUERY for article-selection purposes."
  (let* ((q (downcase (string-trim (or query ""))))
         (q (replace-regexp-in-string "[?!.,;:]+\\'" "" q))
         (title (downcase (string-trim (or title ""))))
         (match (cond
                 ((string= q title) 100)
                 ((string-prefix-p q title) 60)
                 ((string-match-p (regexp-quote q) title) 30)
                 (t 0)))
         (penalty (cond
                   ((string-match-p "(disambiguation)" title) 80)
                   ((string-match-p
                     "\\`\\(list of\\|outline of\\|index of\\|timeline of\\)"
                     title)
                    30)
                   ((and (string-match-p "([^)]+)" title)
                         (not (string-match-p "([^)]+)" q)))
                    20)
                   (t 0))))
    (- match penalty)))

(defun ollama-buddy-kiwix--sort-results (query results)
  "Sort RESULTS by how well their titles match QUERY.
The sort is stable, so the search engine's original order is
preserved for equally scored results."
  (cl-stable-sort (copy-sequence results)
                  (lambda (a b)
                    (> (ollama-buddy-kiwix--title-score
                        query (plist-get a :title))
                       (ollama-buddy-kiwix--title-score
                        query (plist-get b :title))))))

(defun ollama-buddy-kiwix--article-results (query results limit)
  "Choose up to LIMIT RESULTS to fetch in full for QUERY.
Prefer exact and prefix title matches, and push list, outline and
disambiguation pages down the order."
  (seq-take (ollama-buddy-kiwix--sort-results query results)
            (max 0 limit)))

(defun ollama-buddy-kiwix--format-results (query book results)
  "Format search RESULTS for QUERY from BOOK as plain text."
  (let* ((results (seq-take
                   (ollama-buddy-kiwix--sort-results
                    query
                    (cl-remove-duplicates
                     (seq-filter #'ollama-buddy-kiwix--useful-result-p results)
                     :key (lambda (result) (plist-get result :url))
                     :test #'string=))
                   ollama-buddy-kiwix-max-results))
         (article-results (ollama-buddy-kiwix--article-results
                           query results ollama-buddy-kiwix-max-articles)))
    (concat
     (format "Offline Wikipedia search for \"%s\" (book: %s)\n" query book)
     (if (null results)
         "\nNo matching articles were found. Try broader or different search terms.\n"
       (concat
        "\nSearch hits:\n\n"
        (mapconcat
         (lambda (result)
           (format "- %s\n  URL: %s\n  %s\n"
                   (plist-get result :title)
                   (ollama-buddy-kiwix--absolute-url (plist-get result :url))
                   (ollama-buddy-kiwix--truncate
                    (plist-get result :snippet)
                    ollama-buddy-kiwix-snippet-length)))
         results
         "\n")
        "\nArticle extracts:\n\n"
        (mapconcat
         (lambda (result)
           (let* ((title (plist-get result :title))
                  (url (ollama-buddy-kiwix--absolute-url
                        (plist-get result :url)))
                  (text (condition-case err
                            (ollama-buddy-kiwix--article-text url)
                          (error (format "[Could not fetch article: %s]"
                                         (error-message-string err))))))
             (format "=== %s ===\nURL: %s\n\n%s"
                     title
                     url
                     (let ((extract (ollama-buddy-kiwix--truncate
                                     text ollama-buddy-kiwix-article-max-chars)))
                       (if (string-empty-p (string-trim extract))
                           "[No article text returned]"
                         extract)))))
         article-results
         "\n\n")
        "\n\nCite the article title(s) used in your answer.\n")))))

(defun ollama-buddy-kiwix--tool-search (args)
  "Execute the offline Wikipedia tool with ARGS alist.
ARGS must contain a `query' key."
  (let* ((raw-query (alist-get 'query args))
         (query (string-trim (if (stringp raw-query)
                                 raw-query
                               (format "%s" (or raw-query ""))))))
    (if (string-empty-p query)
        "Error: the query parameter is required."
      (condition-case err
          (let* ((book (ollama-buddy-kiwix--book-name))
                 (search (ollama-buddy-kiwix--search query book))
                 (effective-query (plist-get search :query))
                 (results (plist-get search :results)))
            (setq ollama-buddy-kiwix--last-results results)
            (ollama-buddy-kiwix--format-results effective-query book results))
        (error
         (format "Offline Wikipedia search failed: %s\n\nCheck that kiwix-serve is running at %s and serving the ZIM file. Start it with:\n  kiwix-serve --port 8080 /path/to/wikipedia_en_all_nopic_YYYY-MM.zim\nUse M-x ollama-buddy-kiwix-status to diagnose."
                 (error-message-string err)
                 ollama-buddy-kiwix-base-url))))))

;;; Registration and diagnostics

(defun ollama-buddy-kiwix-register-tool ()
  "Register the `wikipedia_search' tool with Ollama Buddy."
  (interactive)
  (ollama-buddy-tools-register
   ollama-buddy-kiwix--tool-name
   ollama-buddy-kiwix--tool-description
   '((type . "object")
     (required . ["query"])
     (properties . ((query . ((type . "string")
                              (description . "Concise search terms, for example \"Ada Lovelace\" or \"causes of the French Revolution\". Use keywords rather than a full question."))))))
   #'ollama-buddy-kiwix--tool-search
   t)  ; read-only
  (when (called-interactively-p 'interactive)
    (message "Registered tool: %s" ollama-buddy-kiwix--tool-name)))

(defun ollama-buddy-kiwix-unregister-tool ()
  "Remove the `wikipedia_search' tool from Ollama Buddy."
  (interactive)
  (ollama-buddy-tools-unregister ollama-buddy-kiwix--tool-name))

(defun ollama-buddy-kiwix--system-prompt-hint ()
  "Return the system-prompt instruction for the offline Wikipedia tool."
  (when (and ollama-buddy-kiwix-prefer
             ollama-buddy-kiwix-enabled
             (bound-and-true-p ollama-buddy-tools-enabled)
             (ollama-buddy-tools-get ollama-buddy-kiwix--tool-name))
    (concat
     "You have access to a local offline copy of Wikipedia through the "
     "`wikipedia_search' tool. Treat it as your preferred source for "
     "encyclopedic and factual questions: call it before answering questions "
     "about people, places, events, science, history, culture, or definitions, "
     "and prefer it over web search for stable encyclopedic knowledge. Base "
     "your answer on the returned article extracts and cite the article titles "
     "you used. Skip it for casual conversation, programming, or local file "
     "and task-specific questions. If the tool returns no useful results or is "
     "unavailable, say so and answer from the other available context.")))

(defun ollama-buddy-kiwix-status ()
  "Check the local Kiwix server and report the selected ZIM book."
  (interactive)
  (condition-case err
      (let* ((books (ollama-buddy-kiwix--fetch-books))
             (book (ollama-buddy-kiwix--book-name t)))
        (message "Kiwix OK at %s: %d book(s); using %s"
                 ollama-buddy-kiwix-base-url
                 (length books)
                 book))
    (error
     (message "Kiwix unavailable: %s" (error-message-string err)))))

;;; Setup

(add-to-list 'ollama-buddy-system-prompt-additions
             #'ollama-buddy-kiwix--system-prompt-hint)

(when ollama-buddy-kiwix-enabled
  (ollama-buddy-kiwix-register-tool))

(provide 'ollama-buddy-kiwix)
;;; ollama-buddy-kiwix.el ends here
