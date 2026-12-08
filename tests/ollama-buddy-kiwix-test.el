;;; ollama-buddy-kiwix-test.el --- Tests for ollama-buddy-kiwix -*- lexical-binding: t; -*-

;; Copyright (C) 2026 James Dyer

;; Author: James Dyer <captainflasmr@gmail.com>

;;; Commentary:

;; ERT tests for ollama-buddy-kiwix.el.  These tests are fully
;; offline: HTTP access is replaced with fixture responses.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'ollama-buddy-kiwix)

(defconst test-kiwix--books-xml
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<feed xmlns=\"http://www.w3.org/2005/Atom\">
  <entry>
    <id>urn:uuid:1111</id>
    <title>Wikipedia (English) medicine</title>
    <name>wikipedia_en_medicine_maxi</name>
    <link type=\"text/html\" href=\"/content/wikipedia_en_medicine_maxi_2026-10\" />
  </entry>
  <entry>
    <id>urn:uuid:2222</id>
    <title>Wikipedia (English) all nopic</title>
    <name>wikipedia_en_all_nopic</name>
    <link rel=\"http://opds-spec.org/image/thumbnail\"
          href=\"/catalog/v2/illustration/2222/?size=48\"
          type=\"image/png\" />
    <link type=\"text/html\" href=\"/content/wikipedia_en_all_nopic_2026-06\" />
  </entry>
</feed>"
  "Minimal OPDS catalogue fixture.")

(defconst test-kiwix--search-xml
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<rss version=\"2.0\">
  <channel>
    <title>Search: Albert Einstein</title>
    <item>
      <title>Albert Einstein</title>
      <link>/content/wikipedia_en_all_nopic_2026-06/A/Albert_Einstein</link>
      <description>Theoretical physicist &lt;b&gt;(1879-1955)&lt;/b&gt; &amp; Nobel laureate.</description>
    </item>
    <item>
      <title>Einstein family</title>
      <link>/content/wikipedia_en_all_nopic_2026-06/A/Einstein_family</link>
      <description>Family of Albert Einstein.</description>
    </item>
  </channel>
</rss>"
  "Minimal Kiwix search response fixture.")

(defconst test-kiwix--suggest-json
  "[{\"value\":\"Albert Einstein\",\"label\":\"Albert Einstein\",\"kind\":\"path\",\"path\":\"Albert_Einstein\"},
    {\"value\":\"Albert Einstein (album)\",\"label\":\"Albert Einstein (album)\",\"kind\":\"path\",\"path\":\"Albert_Einstein_(album)\"},
    {\"value\":\"Albert Einstein \",\"label\":\"containing Albert Einstein\",\"kind\":\"pattern\"}]"
  "Minimal Kiwix title-suggestion fixture.")

(defconst test-kiwix--article-html
  "<html><body>
     <header>Site header should not appear</header>
     <div id=\"mw-content-text\">
       <p>Albert Einstein was a theoretical physicist.</p>
       <p>He developed the theory of relativity.</p>
     </div>
     <footer>Site footer should not appear</footer>
   </body></html>"
  "Minimal Kiwix article fixture.")

(ert-deftest ollama-buddy-kiwix-test-parse-books ()
  "Test parsing an OPDS catalogue."
  (let ((books (ollama-buddy-kiwix--parse-books test-kiwix--books-xml)))
    (should (= 2 (length books)))
    (should (equal "wikipedia_en_all_nopic_2026-06" (car (nth 1 books))))
    (should (equal "Wikipedia (English) all nopic" (cdr (nth 1 books))))))

(ert-deftest ollama-buddy-kiwix-test-book-auto-detection ()
  "Test that auto-detection prefers the configured ZIM name."
  (let ((ollama-buddy-kiwix-book nil)
        (ollama-buddy-kiwix--book-cache nil)
        (ollama-buddy-kiwix-book-preference "wikipedia_en_all_nopic"))
    (cl-letf (((symbol-function 'ollama-buddy-kiwix--http-get)
               (lambda (_url) test-kiwix--books-xml)))
      (should (equal "wikipedia_en_all_nopic_2026-06"
                     (ollama-buddy-kiwix--book-name t))))))

(ert-deftest ollama-buddy-kiwix-test-parse-search-results ()
  "Test parsing the RSS search response and cleaning snippets."
  (let ((results (ollama-buddy-kiwix--parse-search-results
                  test-kiwix--search-xml)))
    (should (= 2 (length results)))
    (should (equal "Albert Einstein" (plist-get (nth 0 results) :title)))
    (should (equal "/content/wikipedia_en_all_nopic_2026-06/A/Albert_Einstein"
                   (plist-get (nth 0 results) :url)))
    (should (string-match-p "Theoretical physicist" 
                            (plist-get (nth 0 results) :snippet)))
    (should-not (string-match-p "<b>" (plist-get (nth 0 results) :snippet)))))

(ert-deftest ollama-buddy-kiwix-test-parse-search-results-fallback ()
  "Test the regexp fallback for malformed search XML."
  (let ((results (ollama-buddy-kiwix--parse-search-results
                  "<rss><channel><item><title>Test</title><link>/content/x/A/Test</link><description>A & B</description></item></channel></rss>")))
    (should (= 1 (length results)))
    (should (equal "Test" (plist-get (car results) :title)))
    (should (equal "A & B" (plist-get (car results) :snippet)))))

(ert-deftest ollama-buddy-kiwix-test-suggest ()
  "Test parsing title suggestions and building article URLs."
  (let ((ollama-buddy-kiwix-base-url "http://127.0.0.1:8080"))
    (cl-letf (((symbol-function 'ollama-buddy-kiwix--http-get)
               (lambda (url)
                 (should (string-match-p "/suggest" url))
                 test-kiwix--suggest-json)))
      (let ((suggestions (ollama-buddy-kiwix--suggest
                          "Albert Einstein"
                          "wikipedia_en_all_nopic_2026-06"
                          5)))
        (should (= 2 (length suggestions)))
        (should (equal "Albert Einstein"
                       (plist-get (car suggestions) :title)))
        (should (equal "/content/wikipedia_en_all_nopic_2026-06/Albert_Einstein"
                       (plist-get (car suggestions) :url)))
        (should (string-match-p
                 "Albert_Einstein_%28album%29"
                 (plist-get (nth 1 suggestions) :url)))))))

(ert-deftest ollama-buddy-kiwix-test-simplify-query ()
  "Test removal of question and generic request words."
  (should (equal "Manchester United"
                 (ollama-buddy-kiwix--simplify-query
                  "what was the original name of Manchester United")))
  (should (equal "black hole"
                 (ollama-buddy-kiwix--simplify-query "black hole"))))

(ert-deftest ollama-buddy-kiwix-test-query-fallback ()
  "Test falling back to a simplified query when titles are hidden."
  (cl-letf (((symbol-function 'ollama-buddy-kiwix--suggest)
             (lambda (query _book _limit)
               (when (string= query "Manchester United")
                 (list (list :title "Manchester United"
                             :url "/content/book/Manchester_United"
                             :snippet ""))))))
    (let ((choice (ollama-buddy-kiwix--query-and-suggestions
                   "Manchester United original name" "book" 3)))
      (should (equal "Manchester United" (car choice)))
      (should (equal "Manchester United"
                     (plist-get (car (cdr choice)) :title))))))

(ert-deftest ollama-buddy-kiwix-test-search-uses-effective-query ()
  "Test that the full-text request uses the simplified query."
  (let ((requested-url nil))
    (cl-letf (((symbol-function 'ollama-buddy-kiwix--suggest)
               (lambda (query _book _limit)
                 (when (string= query "Manchester United")
                   (list (list :title "Manchester United"
                               :url "/content/book/Manchester_United"
                               :snippet "")))))
              ((symbol-function 'ollama-buddy-kiwix--http-get)
               (lambda (url)
                 (setq requested-url url)
                 test-kiwix--search-xml)))
      (let ((result (ollama-buddy-kiwix--search
                     "Manchester United original name" "book" 3)))
        (should (equal "Manchester United" (plist-get result :query)))
        (should (string-match-p "pattern=Manchester%20United" requested-url))))))

(ert-deftest ollama-buddy-kiwix-test-html-to-text ()
  "Test that only the article content is extracted from Kiwix HTML."
  (let ((text (ollama-buddy-kiwix--html-to-text test-kiwix--article-html)))
    (should (string-match-p "theoretical physicist" text))
    (should (string-match-p "theory of relativity" text))
    (should-not (string-match-p "Site header" text))
    (should-not (string-match-p "Site footer" text))))

(ert-deftest ollama-buddy-kiwix-test-useful-result-p ()
  "Test that namespace pages are filtered out."
  (should (ollama-buddy-kiwix--useful-result-p
           '(:title "Black hole" :url "/content/x/Black_hole")))
  (should-not (ollama-buddy-kiwix--useful-result-p
               '(:title "Category:Black holes" :url "/content/x/Category"))))

(ert-deftest ollama-buddy-kiwix-test-article-selection ()
  "Test that exact title matches are preferred for full extracts."
  (let ((results '((:title "Outline of black holes" :url "/content/x/Outline")
                   (:title "Black hole" :url "/content/x/Black_hole")
                   (:title "Rogue black hole" :url "/content/x/Rogue"))))
    (should (equal "Black hole"
                   (plist-get
                    (car (ollama-buddy-kiwix--article-results
                          "black hole" results 1))
                    :title)))
    (should (= 2 (length (ollama-buddy-kiwix--article-results
                          "black hole" results 2))))))

(ert-deftest ollama-buddy-kiwix-test-format-results ()
  "Test formatting includes hits, URLs and article extracts."
  (let ((ollama-buddy-kiwix-base-url "http://127.0.0.1:8080")
        (ollama-buddy-kiwix-max-articles 1)
        (ollama-buddy-kiwix-article-max-chars 1000))
    (cl-letf (((symbol-function 'ollama-buddy-kiwix--article-text)
               (lambda (_url) "Article body text.")))
      (let ((formatted
             (ollama-buddy-kiwix--format-results
              "Albert Einstein"
              "wikipedia_en_all_nopic_2026-06"
              (ollama-buddy-kiwix--parse-search-results
               test-kiwix--search-xml))))
        (should (string-match-p "Offline Wikipedia search" formatted))
        (should (string-match-p "Albert Einstein" formatted))
        (should (string-match-p "http://127.0.0.1:8080/content/" formatted))
        (should (string-match-p "Article body text" formatted))
        (should (string-match-p "Cite the article" formatted))))))

(ert-deftest ollama-buddy-kiwix-test-tool-end-to-end ()
  "Test the tool entry point with mocked HTTP responses."
  (let ((ollama-buddy-kiwix-book "wikipedia_en_all_nopic_2026-06")
        (ollama-buddy-kiwix--book-cache nil)
        (ollama-buddy-kiwix-max-results 2)
        (ollama-buddy-kiwix-max-articles 1))
    (cl-letf (((symbol-function 'ollama-buddy-kiwix--http-get)
               (lambda (url)
                 (cond
                  ((string-match-p "/search" url) test-kiwix--search-xml)
                  ((string-match-p "/suggest" url) test-kiwix--suggest-json)
                  ((string-match-p "/content/" url) test-kiwix--article-html)
                  (t (error "Unexpected URL: %s" url))))))
      (let ((result (ollama-buddy-kiwix--tool-search
                     '((query . "Albert Einstein")))))
        (should (string-match-p "Albert Einstein" result))
        (should (string-match-p "theoretical physicist" result))))))

(ert-deftest ollama-buddy-kiwix-test-register-tool ()
  "Test that the Wikipedia tool is registered as a safe tool."
  (ollama-buddy-kiwix-register-tool)
  (let ((spec (ollama-buddy-tools-get "wikipedia_search")))
    (should spec)
    (should (plist-get spec :safe))
    (should (functionp (plist-get spec :function)))
    (should (string-match-p "PREFERRED SOURCE" (plist-get spec :description)))))

(ert-deftest ollama-buddy-kiwix-test-system-prompt-hint ()
  "Test the preference hint is conditional on the option and tool state."
  (ollama-buddy-kiwix-register-tool)
  (let ((ollama-buddy-kiwix-enabled t)
        (ollama-buddy-tools-enabled t)
        (ollama-buddy-kiwix-prefer t))
    (should (string-match-p "wikipedia_search"
                            (ollama-buddy-kiwix--system-prompt-hint)))
    (let ((ollama-buddy-kiwix-prefer nil))
      (should-not (ollama-buddy-kiwix--system-prompt-hint)))))

(ert-deftest ollama-buddy-kiwix-test-system-prompt-additions ()
  "Test string and function entries in the effective system prompt."
  (let ((ollama-buddy-global-system-prompt "")
        (ollama-buddy--current-tone "Normal")
        (ollama-buddy--current-system-prompt nil)
        (ollama-buddy-system-prompt-additions
         (list "STRING ADDITION"
               (lambda () "FUNCTION ADDITION"))))
    (let ((prompt (ollama-buddy--effective-system-prompt)))
      (should (string-match-p "STRING ADDITION" prompt))
      (should (string-match-p "FUNCTION ADDITION" prompt)))))

(ert-deftest ollama-buddy-kiwix-test-absolute-url ()
  "Test conversion of relative Kiwix URLs to absolute URLs."
  (let ((ollama-buddy-kiwix-base-url "http://127.0.0.1:8080/"))
    (should (equal "http://127.0.0.1:8080/content/x/A/Test"
                   (ollama-buddy-kiwix--absolute-url "/content/x/A/Test")))
    (should (equal "https://example.com/article"
                   (ollama-buddy-kiwix--absolute-url
                    "https://example.com/article")))))

(provide 'ollama-buddy-kiwix-test)
;;; ollama-buddy-kiwix-test.el ends here
