;;; wikipedia-test.el --- Tests for wikipedia.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;;; Commentary:

;; Comprehensive test suite for the wikipedia.el package.
;; Covers: parsing, formatting, caching, draft encoding, watchlist logic,
;; history annotation, XTools helpers, database operations, and URL building.
;;
;; Run with: emacs -batch -L .. -L . -l wikipedia-test.el -f ert-run-tests-batch-and-exit
;; Or via the project Makefile: make test

;;; Code:

(require 'ert)
(require 'cl-lib)

;;;; Provide mediawiki stubs for batch testing
;; The real mediawiki package is an external dependency; these stubs
;; provide just enough interface to load the wikipedia modules.

(unless (featurep 'mediawiki)
  (defvar mediawiki-site-alist
    '(("en" :url "https://en.wikipedia.org/w/index.php")
      ("es" :url "https://es.wikipedia.org/w/index.php"))
    "Stub site configuration for tests.")
  (defvar mediawiki-site nil "Stub current site.")
  (defvar mediawiki-page-title nil "Stub page title.")
  (defun mediawiki-site (&optional _site) nil)
  (defun mediawiki-api-call (&rest _args) nil)
  (defun mediawiki-open (&rest _args) nil)
  (defun mediawiki-save (&rest _args) nil)
  (defun mediawiki-mode (&rest _args) nil)
  (provide 'mediawiki))

(unless (featurep 'mediawiki-api)
  (defun mediawiki-make-api-url (_site)
    "https://en.wikipedia.org/w/api.php")
  (provide 'mediawiki-api))

(unless (featurep 'mediawiki-http)
  (unless (fboundp 'url-http-post)
    (defun url-http-post (&rest _args) nil))
  (provide 'mediawiki-http))

;; Add project root to load path
(let ((dir (file-name-directory (or load-file-name (buffer-file-name)))))
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'wikipedia-adapter)
(require 'wikipedia-cache)
(require 'wikipedia-common)
(require 'wikipedia-diff)
(require 'wikipedia-draft)
(require 'wikipedia-watchlist)
(require 'wikipedia-auto)
(require 'wikipedia-history)
(require 'wikipedia-xtools)
(require 'wikipedia-user)
(require 'wikipedia-mirror)
(require 'wikipedia-sync)

;; Conditionally load database module (requires SQLite support)
(defvar wikipedia-test--sqlite-available
  (condition-case nil
      (progn (require 'wikipedia-db) t)
    (error nil))
  "Non-nil if SQLite is available for database tests.")

(require 'wikipedia-page)

(ert-deftest authentication/expired-session-logs-in-before-watchlist ()
  "Refresh authenticates a selected site before requesting private data."
  (let ((wp--current-site "en") (mediawiki-site "en") authenticated calls)
    (cl-letf (((symbol-function 'mediawiki-do-login)
               (lambda (site)
                 (push 'login calls)
                 (should (equal site "en"))
                 (setq authenticated t)))
              ((symbol-function 'mediawiki-api-call)
               (lambda (_site _action params)
                 (if (equal (cdr (assoc "meta" params)) "userinfo")
                     `((query (userinfo (id . ,(if authenticated 1 0)))))
                   (push 'watchlist calls)
                   (should authenticated)
                   (throw 'watchlist-requested t)))))
      ;; Stop at the successful private-data boundary, before rendering.
      (should (catch 'watchlist-requested
                (wikipedia-watchlist-refresh)
                nil))
      (should (equal (reverse calls) '(login watchlist))))))

(ert-deftest authentication/explicit-login-forces-same-site-authentication ()
  (let ((wp--current-site "en") (mediawiki-site "en") logged-in)
    (cl-letf (((symbol-function 'mediawiki-do-login)
               (lambda (site) (setq logged-in site)))
              ((symbol-function 'mediawiki-site)
               (lambda (&rest _) (error "Site selection must not replace login")))
              ((symbol-function 'mediawiki-api-call)
               (lambda (&rest _) '((query (userinfo (id . 1)))))))
      (wikipedia-login "en")
      (should (equal logged-in "en")))))

(ert-deftest authentication/valid-session-preserves-buffer-site ()
  (let ((wp--current-site "en") (mediawiki-site "es"))
    (cl-letf (((symbol-function 'mediawiki-do-login)
               (lambda (&rest _) (ert-fail "Unnecessary login")))
              ((symbol-function 'mediawiki-api-call)
               (lambda (site &rest _)
                 (should (equal site "es"))
                 '((query (userinfo (id . 1)))))))
      (wp--ensure-logged-in)
      (should (equal mediawiki-site "es")))))

(ert-deftest authentication/login-failure-stops-refresh ()
  (dolist (failure '(error quit))
    (let ((wp--current-site "en") (mediawiki-site "en"))
      (cl-letf (((symbol-function 'mediawiki-do-login)
                 (lambda (&rest _) (signal failure '("Login failed"))))
                ((symbol-function 'mediawiki-api-call)
                 (lambda (_site _action params)
                   (should (equal (cdr (assoc "meta" params)) "userinfo"))
                   '((query (userinfo (id . 0) (anon . "")))))))
        (should (eq (condition-case err
                        (wikipedia-watchlist-refresh)
                      ((error quit) (car err)))
                    failure))))))

(ert-deftest authentication/unsuccessful-login-is-not-accepted ()
  (let ((wp--current-site "en") (mediawiki-site "en"))
    (cl-letf (((symbol-function 'mediawiki-do-login) #'ignore)
              ((symbol-function 'mediawiki-api-call)
               (lambda (&rest _) '((query (userinfo (id . 0)))))))
      (should-error (wikipedia-login "en") :type 'wp-login-required))))

(ert-deftest authentication/background-expiry-does-not-prompt ()
  (let ((wp--current-site "en") (mediawiki-site "en"))
    (cl-letf (((symbol-function 'mediawiki-do-login)
               (lambda (&rest _) (ert-fail "Background login attempted")))
              ((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'mediawiki-api-call)
               (lambda (_site _action params)
                 (should (equal (cdr (assoc "meta" params)) "userinfo"))
                 '((query (userinfo (id . 0) (anon . "")))))))
      (should-not (wikipedia-auto-update--tick)))))

(ert-deftest authentication/network-error-does-not-trigger-login ()
  (let ((wp--current-site "en") (mediawiki-site "en"))
    (cl-letf (((symbol-function 'mediawiki-do-login)
               (lambda (&rest _) (ert-fail "Login after network error")))
              ((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'mediawiki-api-call)
               (lambda (&rest _) (error "Network unavailable"))))
      (should-error (wp--ensure-logged-in))
      (wikipedia-auto-update--tick))))

;;;; Failure hook

(ert-deftest auto-update/failure-runs-failure-functions ()
  "A failed background update runs `wikipedia-failure-functions' once."
  (let ((wp--current-site "en") (mediawiki-site "en") reported)
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh)
               (lambda () (error "Network unavailable"))))
      (let ((wikipedia-failure-functions
             (list (lambda (job err)
                     (push (cons job (error-message-string err)) reported))))
            (inhibit-message t))
        (wikipedia-auto-update--tick)))
    (should (equal reported '((wikipedia-auto-update . "Network unavailable"))))))

(ert-deftest auto-update/expired-login-runs-failure-functions ()
  "A background update that finds the session expired is reported."
  (let ((wp--current-site "en") (mediawiki-site "en") reported)
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh)
               (lambda () (signal 'wp-login-required '("en")))))
      (let ((wikipedia-failure-functions
             (list (lambda (job _err) (push job reported))))
            (inhibit-message t))
        (wikipedia-auto-update--tick)))
    (should (equal reported '(wikipedia-auto-update)))))

(ert-deftest auto-update/broken-failure-function-is-demoted ()
  "A failure function that signals does not break the background update."
  (let ((wp--current-site "en") (mediawiki-site "en"))
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh)
               (lambda () (error "Network unavailable"))))
      (let ((wikipedia-failure-functions (list (lambda (&rest _) (error "Hook broke"))))
            (inhibit-message t))
        (should-not (wikipedia-auto-update--tick))))))

(ert-deftest auto-update/update-now-runs-no-failure-function ()
  "An update the user asked for is not reported as an unattended failure."
  (let ((wp--current-site "en") (mediawiki-site "en") reported)
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh)
               (lambda () (error "Network unavailable"))))
      (let ((wikipedia-failure-functions
             (list (lambda (&rest args) (push args reported))))
            (inhibit-message t))
        (wikipedia-auto-update-now)))
    (should-not reported)))

(ert-deftest auto-update/success-runs-no-failure-function ()
  "A successful background update runs no failure function."
  (let ((wp--current-site "en") (mediawiki-site "en") reported)
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh) #'ignore))
      (let ((wikipedia-failure-functions
             (list (lambda (&rest args) (push args reported)))))
        (wikipedia-auto-update--tick)))
    (should-not reported)))

;;;; Test helpers

(defmacro wikipedia-test--with-site (&rest body)
  "Execute BODY with a mock wiki site configured."
  (declare (indent 0))
  `(let ((wp--current-site "en")
         (mediawiki-site-alist
          '(("en" :url "https://en.wikipedia.org/w/index.php")
            ("es" :url "https://es.wikipedia.org/w/index.php"))))
     ,@body))

(defmacro wikipedia-test--with-cache (&rest body)
  "Execute BODY with a fresh revision cache (max 5 entries).
The \"en\" site is active, so bare revision IDs key under
\"en.wikipedia.org\"."
  (declare (indent 0))
  `(wikipedia-test--with-site
     (let ((wikipedia--revision-cache (make-hash-table :test 'equal))
           (wikipedia--revision-cache-keys nil)
           (wikipedia--revision-cache-max-size 5)
           (wikipedia--prefetch-in-flight (make-hash-table :test 'equal))
           (wikipedia--prefetch-pending-callbacks (make-hash-table :test 'equal))
           (wikipedia--prefetch-pending-status-callbacks
            (make-hash-table :test 'equal)))
       ,@body)))

(defmacro wikipedia-test--with-draft-dir (&rest body)
  "Execute BODY with a temporary draft directory, cleaned up afterward."
  (declare (indent 0))
  `(let* ((tmpdir (make-temp-file "wp-draft-test-" t))
          (wikipedia-draft-directory tmpdir))
     (unwind-protect
         (progn ,@body)
       (delete-directory tmpdir t))))


;;;; ================================================================
;;;; 1. CRITICAL: Adapter parsing tests
;;;; ================================================================

;;; wp--parse-number

(ert-deftest wp-parse-number/string ()
  "Parse a numeric string."
  (should (= (wp--parse-number "42") 42)))

(ert-deftest wp-parse-number/number ()
  "Return numbers unchanged."
  (should (= (wp--parse-number 42) 42)))

(ert-deftest wp-parse-number/nil ()
  "Return nil for nil input."
  (should (null (wp--parse-number nil))))

(ert-deftest wp-parse-number/empty-string ()
  "Return nil for empty string."
  (should (null (wp--parse-number ""))))

(ert-deftest wp-parse-number/zero ()
  "Parse \"0\" as 0, not nil."
  (should (eql (wp--parse-number "0") 0)))

(ert-deftest wp-parse-number/negative ()
  "Parse negative number string."
  (should (= (wp--parse-number "-100") -100)))

;;; wp--parse-revision

(ert-deftest wp-parse-revision/basic ()
  "Parse a typical revision object.
The API returns numbers as JSON numbers, not strings."
  (let* ((rev '((revid . 12345)
                (parentid . 12344)
                (timestamp . "2024-01-15T10:30:00Z")
                (user . "ExampleUser")
                (comment . "Fixed typo")
                (size . 5432)))
         (parsed (wp--parse-revision rev)))
    (should (= (alist-get 'revid parsed) 12345))
    (should (= (alist-get 'parentid parsed) 12344))
    (should (equal (alist-get 'timestamp parsed) "2024-01-15T10:30:00Z"))
    (should (equal (alist-get 'user parsed) "ExampleUser"))
    (should (equal (alist-get 'comment parsed) "Fixed typo"))
    (should (= (alist-get 'size parsed) 5432))))

(ert-deftest wp-parse-revision/missing-comment ()
  "Missing comment defaults to empty string."
  (let* ((rev '((revid . 1) (timestamp . "2024-01-01T00:00:00Z")
                (user . "Bot") (size . 100)))
         (parsed (wp--parse-revision rev)))
    (should (equal (alist-get 'comment parsed) ""))))

(ert-deftest wp-parse-revision/minor-edit ()
  "Minor flag is truthy when present.
The API marks a boolean flag with an empty string, which is non-nil
in Lisp, and omits the field entirely when the flag is unset."
  (let* ((rev '((revid . 1) (minor . "")
                (timestamp . "2024-01-01T00:00:00Z")
                (user . "User") (size . 100)))
         (parsed (wp--parse-revision rev)))
    (should (alist-get 'minor parsed))))

(ert-deftest wp-parse-revision/not-minor ()
  "A revision without the minor flag parses as not minor."
  (let* ((rev '((revid . 1) (user . "User") (size . 100)))
         (parsed (wp--parse-revision rev)))
    (should (null (alist-get 'minor parsed)))))

(ert-deftest wp-parse-revision/no-parent ()
  "First revision of a page has nil parentid."
  (let* ((rev '((revid . 1) (timestamp . "2024-01-01T00:00:00Z")
                (user . "Creator") (size . 500)))
         (parsed (wp--parse-revision rev)))
    (should (null (alist-get 'parentid parsed)))))

;;; wp--parse-watchlist-entry

(ert-deftest wp-parse-watchlist-entry/basic ()
  "Parse a typical watchlist entry."
  (let* ((entry '((title . "Example page")
                  (revid . 67890) (old_revid . 67889)
                  (timestamp . "2024-03-01T14:00:00Z")
                  (user . "Editor") (comment . "Updated section")
                  (oldlen . 1000) (newlen . 1050)))
         (parsed (wp--parse-watchlist-entry entry)))
    (should (equal (alist-get 'title parsed) "Example page"))
    (should (= (alist-get 'revid parsed) 67890))
    (should (= (alist-get 'old_revid parsed) 67889))
    (should (= (alist-get 'oldlen parsed) 1000))
    (should (= (alist-get 'newlen parsed) 1050))))

;;; wp--parse-contrib-entry

(ert-deftest wp-parse-contrib-entry/basic ()
  "Parse a typical contribution entry."
  (let* ((entry '((revid . 111) (parentid . 110)
                  (title . "Some Article")
                  (timestamp . "2024-02-20T08:15:00Z")
                  (comment . "Added references")
                  (sizediff . 250)))
         (parsed (wp--parse-contrib-entry entry)))
    (should (= (alist-get 'revid parsed) 111))
    (should (= (alist-get 'parentid parsed) 110))
    (should (equal (alist-get 'title parsed) "Some Article"))
    (should (= (alist-get 'sizediff parsed) 250))))

(ert-deftest wp-parse-contrib-entry/negative-sizediff ()
  "Parse a contribution with negative size diff."
  (let* ((entry '((revid . 222) (title . "Article")
                  (sizediff . -100)))
         (parsed (wp--parse-contrib-entry entry)))
    (should (= (alist-get 'sizediff parsed) -100))))

;;; wp--extract-revision-content

(ert-deftest wp-extract-revision-content/basic ()
  "Extract wikitext from a revision object.
The slot's text is under the `*' key in the API's default output
format, not under `content'."
  (let ((rev '((revid . 123)
               (slots . ((main . ((contentmodel . "wikitext")
                                  (contentformat . "text/x-wiki")
                                  (* . "== Hello ==\nThis is wikitext."))))))))
    (should (equal (wp--extract-revision-content rev)
                   "== Hello ==\nThis is wikitext."))))

(ert-deftest wp-extract-revision-content/nil ()
  "Return nil for nil input."
  (should (null (wp--extract-revision-content nil))))

(ert-deftest wp-extract-revision-content/no-slots ()
  "Return nil when the revision carries no slots."
  (should (null (wp--extract-revision-content '((revid . 123))))))

;;; wp--response-page

(ert-deftest wp-response-page/keyed-by-page-id ()
  "Pages arrive keyed by page ID, so the page is the entry's value."
  (let* ((page '((title . "Emacs") (revisions . (((revid . 7))))))
         (response `((query . ((pages . ((,(intern "18933234") . ,page))))))))
    (should (equal (alist-get 'title (wp--response-page response)) "Emacs"))))

(ert-deftest wp-response-page/missing ()
  "A response with no pages yields nil."
  (should (null (wp--response-page '((batchcomplete . ""))))))

;;; wp--preview

(ert-deftest wp-preview/extracts-html ()
  "Preview HTML comes from the `*' key of the parse text object."
  (wikipedia-test--with-site
    (cl-letf (((symbol-function 'mediawiki-api-call)
               (lambda (&rest _)
                 '((parse . ((title . "Test") (pageid . 1)
                             (text . ((* . "<p>Hello</p>")))))))))
      (should (equal (wp--preview "Test" "hello") "<p>Hello</p>")))))

;;; wp--compare-revisions

(ert-deftest wp-compare-revisions/extracts-body ()
  "The diff body is under the `*' key of the compare object."
  (wikipedia-test--with-site
    (cl-letf (((symbol-function 'mediawiki-api-call)
               (lambda (&rest _)
                 '((compare . ((fromrevid . 1) (torevid . 2)
                               (* . "<tr>diff rows</tr>")))))))
      (should (equal (wp--compare-revisions 1 2) "<tr>diff rows</tr>")))))

;;; Token retrieval

(ert-deftest wp-get-csrf-token/reads-query-tokens ()
  "The CSRF token is read from the tokens object under `query'."
  (wikipedia-test--with-site
    (cl-letf (((symbol-function 'mediawiki-api-call)
               (lambda (&rest _)
                 '((batchcomplete . "")
                   (query . ((tokens . ((csrftoken . "abc+\\")))))))))
      (should (equal (wp--get-csrf-token "en") "abc+\\")))))

(ert-deftest wp-get-csrf-token/errors-when-absent ()
  "A response without a token is an error rather than a nil token."
  (wikipedia-test--with-site
    (cl-letf (((symbol-function 'mediawiki-api-call)
               (lambda (&rest _) '((batchcomplete . "")))))
      (should-error (wp--get-csrf-token "en")))))

(ert-deftest wp-get-watch-token/falls-back-to-csrf ()
  "A wiki that issues no watch token is served by the CSRF token."
  (wikipedia-test--with-site
    (cl-letf (((symbol-function 'mediawiki-api-call)
               (lambda (&rest _)
                 '((query . ((tokens . ((csrftoken . "csrf+\\")))))))))
      (should (equal (wp--get-watch-token "en") "csrf+\\")))))

;;; wp--batch-titles

(ert-deftest wp-batch-titles/empty ()
  (should (null (wp--batch-titles nil 50))))

(ert-deftest wp-batch-titles/single-batch ()
  (let ((result (wp--batch-titles '("A" "B" "C") 50)))
    (should (= (length result) 1))
    (should (equal (car result) '("A" "B" "C")))))

(ert-deftest wp-batch-titles/exact-fit ()
  (let ((result (wp--batch-titles '("A" "B" "C" "D") 2)))
    (should (= (length result) 2))
    (should (equal (car result) '("A" "B")))
    (should (equal (cadr result) '("C" "D")))))

(ert-deftest wp-batch-titles/overflow ()
  (let ((result (wp--batch-titles '("A" "B" "C" "D" "E") 2)))
    (should (= (length result) 3))
    (should (equal (nth 2 result) '("E")))))

;;; wp--format-timestamp-for-api

(ert-deftest wp-format-timestamp-for-api/known-value ()
  "Format epoch 1704067200 -> 2024-01-01T00:00:00Z."
  (should (equal (wp--format-timestamp-for-api 1704067200)
                 "2024-01-01T00:00:00Z")))


;;;; ================================================================
;;;; 2. CRITICAL: Display & formatting utilities
;;;; ================================================================

;;; wikipedia--format-timestamp

(ert-deftest format-timestamp/default-length ()
  "Default format truncates to 16 chars (YYYY-MM-DD HH:MM)."
  (should (equal (wikipedia--format-timestamp "2024-01-15T10:30:00Z")
                 "2024-01-15 10:30")))

(ert-deftest format-timestamp/with-seconds ()
  "Length 19 includes seconds."
  (should (equal (wikipedia--format-timestamp "2024-01-15T10:30:45Z" 19)
                 "2024-01-15 10:30:45")))

(ert-deftest format-timestamp/nil ()
  "Return empty string for nil."
  (should (equal (wikipedia--format-timestamp nil) "")))

(ert-deftest format-timestamp/short-string ()
  "Handle timestamps shorter than requested length."
  (should (equal (wikipedia--format-timestamp "2024-01" 16) "2024-01")))

(ert-deftest format-timestamp/replaces-T-separator ()
  "Replace T with space in ISO 8601 format."
  (should-not (string-match-p "T"
               (wikipedia--format-timestamp "2024-01-15T10:30:00Z"))))

;;; wikipedia--size-change-face

(ert-deftest size-change-face/positive ()
  (should (eq (wikipedia--size-change-face 100) 'success)))

(ert-deftest size-change-face/negative ()
  (should (eq (wikipedia--size-change-face -50) 'error)))

(ert-deftest size-change-face/zero ()
  (should (eq (wikipedia--size-change-face 0) 'default)))

;;; wikipedia--format-size-change

(ert-deftest format-size-change/positive ()
  (should (string-prefix-p "+" (wikipedia--format-size-change 100))))

(ert-deftest format-size-change/negative ()
  (should (string-prefix-p "-" (wikipedia--format-size-change -50))))

(ert-deftest format-size-change/zero ()
  (should (equal (substring-no-properties (wikipedia--format-size-change 0))
                 "+0")))

(ert-deftest format-size-change/nil ()
  (should (equal (wikipedia--format-size-change nil) "")))

(ert-deftest format-size-change/has-face-property ()
  "Formatted string carries a face property."
  (should (get-text-property 0 'face (wikipedia--format-size-change 100))))


;;;; ================================================================
;;;; 3. CRITICAL: URL utilities
;;;; ================================================================

(ert-deftest page-url/basic ()
  (wikipedia-test--with-site
    (let ((url (wikipedia--page-url "Test Article")))
      (should (string-match-p "en\\.wikipedia\\.org" url))
      (should (string-match-p "title=" url)))))

(ert-deftest page-url/encodes-spaces ()
  (wikipedia-test--with-site
    (should-not (string-match-p " " (wikipedia--page-url "Two Words")))))

(ert-deftest page-url/encodes-special-chars ()
  (wikipedia-test--with-site
    (let ((url (wikipedia--page-url "Test/Article&More")))
      (should-not (string-match-p "&More" url)))))

(ert-deftest revision-url/includes-oldid ()
  (wikipedia-test--with-site
    (should (string-match-p "oldid=12345"
             (wikipedia--revision-url "Test" 12345)))))

(ert-deftest user-page-url/includes-user-prefix ()
  (wikipedia-test--with-site
    (should (string-match-p "User:" (wikipedia--user-page-url "TestUser")))))

(ert-deftest build-revision-api-url/parameters ()
  "API URL includes required query parameters."
  (wikipedia-test--with-site
    (let ((url (wikipedia--build-revision-api-url "en" "Test Page" 12345)))
      (should (string-match-p "api\\.php" url))
      (should (string-match-p "action=query" url))
      (should (string-match-p "format=json" url))
      (should (string-match-p "rvstartid=12345" url))
      (should (string-match-p "rvendid=12345" url)))))


;;;; ================================================================
;;;; 4. IMPORTANT: Cache tests
;;;; ================================================================

(ert-deftest cache/put-and-get ()
  (wikipedia-test--with-cache
    (wikipedia--cache-put 100 "content A")
    (should (equal (wikipedia--cache-get 100) "content A"))))

(ert-deftest cache/get-missing ()
  (wikipedia-test--with-cache
    (should (null (wikipedia--cache-get 999)))))

(ert-deftest cache/update-existing-no-duplicate-key ()
  "Updating an existing entry doesn't grow the key list."
  (wikipedia-test--with-cache
    (wikipedia--cache-put 100 "v1")
    (wikipedia--cache-put 100 "v2")
    (should (equal (wikipedia--cache-get 100) "v2"))
    (should (= (hash-table-count wikipedia--revision-cache) 1))
    (should (= (length wikipedia--revision-cache-keys) 1))))

(ert-deftest cache/eviction-triggers ()
  "Cache evicts when exceeding max size."
  (wikipedia-test--with-cache
    ;; max-size is 5 in fixture; insert 7 entries
    (dotimes (i 7)
      (wikipedia--cache-put (1+ i) (format "c%d" i)))
    ;; After eviction, count should be well below 7
    (should (< (hash-table-count wikipedia--revision-cache) 7))))

(ert-deftest cache/eviction-removes-oldest ()
  "Oldest entries (lowest revids) are evicted first."
  (wikipedia-test--with-cache
    (dotimes (i 7)
      (wikipedia--cache-put (1+ i) (format "c%d" i)))
    ;; Newest should survive
    (should (wikipedia--cache-get 7))
    (should (wikipedia--cache-get 6))))

(ert-deftest cache/keys-and-table-stay-in-sync ()
  "Key list length matches hash table count."
  (wikipedia-test--with-cache
    (dotimes (i 4)
      (wikipedia--cache-put (1+ i) (format "c%d" i)))
    (should (= (length wikipedia--revision-cache-keys)
               (hash-table-count wikipedia--revision-cache)))))

(ert-deftest cache/entries-are-scoped-to-site ()
  "A revision cached on one site is not returned for the same ID elsewhere.
Revision IDs are site-local, so site B must not receive site A's content."
  (wikipedia-test--with-cache
    (wikipedia--cache-put 7 "from site A")
    (should (equal (wikipedia--cache-get 7) "from site A"))
    (let ((wp--current-site "es"))
      (should-not (wikipedia--cache-get 7))
      (wikipedia--cache-put 7 "from site B")
      (should (equal (wikipedia--cache-get 7) "from site B")))
    (should (equal (wikipedia--cache-get 7) "from site A"))
    (should (equal (wikipedia--cache-get 7 "es.wikipedia.org") "from site B"))))

(ert-deftest cache/in-flight-state-is-scoped-to-site ()
  "An in-flight fetch on one site does not suppress a fetch on another."
  (wikipedia-test--with-cache
    (let (started)
      (cl-letf (((symbol-function 'wikipedia--fetch-revision-start)
                 (lambda (site _title revid _attempts)
                   (push (cons site revid) started))))
        (wikipedia--fetch-revision-async "Example" 42)
        (let ((wp--current-site "es"))
          (wikipedia--fetch-revision-async "Ejemplo" 42))
        (should (equal (sort started (lambda (a b) (string< (car a) (car b))))
                       '(("en" . 42) ("es" . 42))))))))

(ert-deftest finish-revision-fetch/isolates-callback-errors ()
  "One failing waiter neither blocks the others nor leaves stale state."
  (wikipedia-test--with-cache
    (let ((key (wikipedia--cache-key "en.wikipedia.org" 42))
          second-called)
      (puthash key (list (lambda (_) (setq second-called t))
                         (lambda (_) (error "First waiter failed")))
               wikipedia--prefetch-pending-callbacks)
      (puthash key (list #'ignore) wikipedia--prefetch-pending-status-callbacks)
      (wikipedia--finish-revision-fetch "en.wikipedia.org" 42 "content")
      (should second-called)
      (should-not (gethash key wikipedia--prefetch-pending-callbacks))
      (should-not (gethash key wikipedia--prefetch-pending-status-callbacks)))))


;;;; ================================================================
;;;; 5. CRITICAL: Draft encode/decode tests
;;;; ================================================================

(ert-deftest draft-encode/ascii ()
  "Safe ASCII passes through unchanged."
  (should (equal (wikipedia-draft--encode-title "Simple Title")
                 "Simple Title")))

(ert-deftest draft-encode/preserves-safe-chars ()
  "Dots, hyphens, spaces pass through."
  (should (equal (wikipedia-draft--encode-title "a-b.c d") "a-b.c d")))

(ert-deftest draft-encode/escapes-slash ()
  "Slash is escaped."
  (let ((encoded (wikipedia-draft--encode-title "Test/Article")))
    (should-not (string-match-p "/" encoded))
    (should (string-match-p "_" encoded))))

(ert-deftest draft-encode/escapes-underscore ()
  "Underscore itself is escaped (ensures _XX is unambiguous)."
  (should-not (equal (wikipedia-draft--encode-title "foo_bar") "foo_bar")))

(ert-deftest draft-encode/unicode ()
  "Unicode characters are escaped as UTF-8 byte sequences."
  (let ((encoded (wikipedia-draft--encode-title "日本語")))
    (should (string-match-p "_" encoded))
    (should-not (string-match-p "日" encoded))))

(ert-deftest draft-roundtrip/special-chars ()
  "Round-trip preserves special characters."
  (let ((title "Test/Article:With&Special<Chars>"))
    (should (equal (wikipedia-draft--decode-title
                    (wikipedia-draft--encode-title title))
                   title))))

(ert-deftest draft-roundtrip/unicode ()
  "Round-trip preserves Unicode."
  (let ((title "日本語の記事"))
    (should (equal (wikipedia-draft--decode-title
                    (wikipedia-draft--encode-title title))
                   title))))

(ert-deftest draft-roundtrip/mixed ()
  "Round-trip preserves mixed ASCII and Unicode."
  (let ((title "Article about café culture"))
    (should (equal (wikipedia-draft--decode-title
                    (wikipedia-draft--encode-title title))
                   title))))

(ert-deftest draft-roundtrip/empty ()
  "Round-trip preserves empty string."
  (should (equal (wikipedia-draft--decode-title
                  (wikipedia-draft--encode-title ""))
                 "")))

(ert-deftest draft-roundtrip/underscore ()
  "Round-trip preserves underscore."
  (should (equal (wikipedia-draft--decode-title
                  (wikipedia-draft--encode-title "foo_bar"))
                 "foo_bar")))

(ert-deftest draft-roundtrip/hex-lookalike ()
  "Title resembling _XX escape sequences round-trips correctly."
  (let ((title "item_FF_00"))
    (should (equal (wikipedia-draft--decode-title
                    (wikipedia-draft--encode-title title))
                   title))))

(ert-deftest draft-decode/trailing-underscore ()
  "Trailing underscore without hex digits is treated as literal."
  (should (equal (wikipedia-draft--decode-title "test_") "test_")))

(ert-deftest draft-decode/underscore-then-non-hex ()
  "Underscore followed by non-hex is treated as literal."
  (should (equal (wikipedia-draft--decode-title "a_GZ") "a_GZ")))

;;; Draft file path

(ert-deftest draft-file-for-title/structure ()
  "File path ends with .wiki inside the site's draft directory."
  (let ((wikipedia-draft-directory "/tmp/test-drafts"))
    (let ((path (wikipedia-draft--file-for-title "Simple" "en.wikipedia.org")))
      (should (string-suffix-p ".wiki" path))
      (should (string-prefix-p "/tmp/test-drafts/en.wikipedia.org/" path)))))

;;; Draft I/O

(ert-deftest draft-write-and-list ()
  "Written draft appears in the list with its site."
  (wikipedia-test--with-draft-dir
    (wikipedia-draft--write "Test Page" "en.wikipedia.org" "content")
    (should (member '("en.wikipedia.org" . "Test Page")
                    (wikipedia-draft--list)))))

(ert-deftest draft-write-read-content ()
  "Written content can be read back verbatim."
  (wikipedia-test--with-draft-dir
    (let ((content "== Section ==\n''italic'' and '''bold'''.\n"))
      (wikipedia-draft--write "Article" "en.wikipedia.org" content)
      (let ((read-back (with-temp-buffer
                         (insert-file-contents
                          (wikipedia-draft--file-for-title "Article" "en.wikipedia.org"))
                         (buffer-string))))
        (should (equal read-back content))))))

(ert-deftest draft-write-unicode-content ()
  "Draft preserves Unicode content."
  (wikipedia-test--with-draft-dir
    (let ((content "日本語 with emojis and accents"))
      (wikipedia-draft--write "日本語" "ja.wikipedia.org" content)
      (let ((coding-system-for-read 'utf-8)
            (read-back (with-temp-buffer
                         (insert-file-contents
                          (wikipedia-draft--file-for-title "日本語" "ja.wikipedia.org"))
                         (buffer-string))))
        (should (equal read-back content))))))

(ert-deftest draft-list/empty-directory ()
  (wikipedia-test--with-draft-dir
    (should (null (wikipedia-draft--list)))))

(ert-deftest draft-list/nonexistent-directory ()
  (let ((wikipedia-draft-directory "/tmp/nonexistent-wp-draft-xyz"))
    (should (null (wikipedia-draft--list)))))

(ert-deftest draft-list/multiple-drafts ()
  "Drafts from every site are all listed."
  (wikipedia-test--with-draft-dir
    (wikipedia-draft--write "Alpha" "en.wikipedia.org" "a")
    (wikipedia-draft--write "Beta" "en.wikipedia.org" "b")
    (wikipedia-draft--write "Gamma" "es.wikipedia.org" "c")
    (let ((drafts (wikipedia-draft--list)))
      (should (= (length drafts) 3))
      (should (member '("en.wikipedia.org" . "Alpha") drafts))
      (should (member '("en.wikipedia.org" . "Beta") drafts))
      (should (member '("es.wikipedia.org" . "Gamma") drafts)))))

(ert-deftest draft-write/same-title-on-two-sites-does-not-overwrite ()
  "Saving the same title from two wikis keeps both drafts."
  (wikipedia-test--with-draft-dir
    (wikipedia-draft--write "Test" "en.wikipedia.org" "english")
    (wikipedia-draft--write "Test" "es.wikipedia.org" "español")
    (should (equal (wikipedia-test--file-string
                    (wikipedia-draft--file-for-title "Test" "en.wikipedia.org"))
                   "english"))
    (should (equal (wikipedia-test--file-string
                    (wikipedia-draft--file-for-title "Test" "es.wikipedia.org"))
                   "español"))))

(defun wikipedia-test--file-string (file)
  "Return the contents of FILE as a string."
  (let ((coding-system-for-read 'utf-8))
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(ert-deftest draft-migrate-legacy/files-under-active-site ()
  "Drafts saved before per-site storage move into the active site's directory."
  (wikipedia-test--with-draft-dir
    (wikipedia-test--with-site
      (let ((legacy (expand-file-name "Old Draft.wiki" wikipedia-draft-directory)))
        (with-temp-file legacy (insert "legacy"))
        (should (equal (wikipedia-draft--list)
                       '(("en.wikipedia.org" . "Old Draft"))))
        (should-not (file-exists-p legacy))
        (should (equal (wikipedia-test--file-string
                        (wikipedia-draft--file-for-title "Old Draft" "en.wikipedia.org"))
                       "legacy"))))))

(ert-deftest draft-migrate-legacy/requires-session ()
  "Legacy drafts cannot be filed without knowing the site."
  (wikipedia-test--with-draft-dir
    (let ((wp--current-site nil)
          (mediawiki-site nil))
      (with-temp-file (expand-file-name "Old Draft.wiki" wikipedia-draft-directory)
        (insert "legacy"))
      (should-error (wikipedia-draft--list) :type 'user-error))))

(ert-deftest draft-migrate-legacy/does-not-overwrite-existing ()
  "A legacy draft is left in place when the site already has that title."
  (wikipedia-test--with-draft-dir
    (wikipedia-test--with-site
      (wikipedia-draft--write "Old Draft" "en.wikipedia.org" "new")
      (let ((legacy (expand-file-name "Old Draft.wiki" wikipedia-draft-directory)))
        (with-temp-file legacy (insert "legacy"))
        (wikipedia-draft--migrate-legacy "en.wikipedia.org")
        (should (file-exists-p legacy))
        (should (equal (wikipedia-test--file-string
                        (wikipedia-draft--file-for-title "Old Draft" "en.wikipedia.org"))
                       "new"))))))


;;;; ================================================================
;;;; 6. IMPORTANT: Watchlist logic tests
;;;; ================================================================

;;; wikipedia-watchlist--group-entries

(ert-deftest watchlist-group/basic ()
  "Group entries by title."
  (let* ((entries '(((title . "A") (revid . 1))
                    ((title . "B") (revid . 2))
                    ((title . "A") (revid . 3))))
         (groups (wikipedia-watchlist--group-entries entries)))
    (should (= (length groups) 2))
    (should (equal (caar groups) "A"))
    (should (= (length (cdar groups)) 2))
    (should (equal (caadr groups) "B"))
    (should (= (length (cdadr groups)) 1))))

(ert-deftest watchlist-group/empty ()
  (should (null (wikipedia-watchlist--group-entries nil))))

(ert-deftest watchlist-group/preserves-first-appearance-order ()
  (let* ((entries '(((title . "C") (revid . 1))
                    ((title . "A") (revid . 2))
                    ((title . "B") (revid . 3))
                    ((title . "A") (revid . 4))))
         (titles (mapcar #'car (wikipedia-watchlist--group-entries entries))))
    (should (equal titles '("C" "A" "B")))))

(ert-deftest watchlist-group/single-entry-per-title ()
  (let* ((entries '(((title . "X") (revid . 1))
                    ((title . "Y") (revid . 2))
                    ((title . "Z") (revid . 3))))
         (groups (wikipedia-watchlist--group-entries entries)))
    (should (= (length groups) 3))
    (dolist (g groups)
      (should (= (length (cdr g)) 1)))))

;;; wikipedia-watchlist--summarize-users

(ert-deftest watchlist-summarize-users/single ()
  (should (equal (wikipedia-watchlist--summarize-users '(((user . "Alice"))))
                 "Alice")))

(ert-deftest watchlist-summarize-users/repeated ()
  "Repeated user shows count."
  (let ((result (wikipedia-watchlist--summarize-users
                 '(((user . "Alice")) ((user . "Alice")) ((user . "Alice"))))))
    (should (string-match-p "Alice" result))
    (should (string-match-p "3×" result))))

(ert-deftest watchlist-summarize-users/multiple ()
  "Multiple users comma-separated."
  (let ((result (wikipedia-watchlist--summarize-users
                 '(((user . "Alice")) ((user . "Bob"))))))
    (should (string-match-p "Alice" result))
    (should (string-match-p "Bob" result))
    (should (string-match-p ", " result))))

(ert-deftest watchlist-summarize-users/nil-user ()
  "Entry with nil user is skipped."
  (let ((result (wikipedia-watchlist--summarize-users
                 '(((user . "Alice")) ((user . nil))))))
    (should (equal result "Alice"))))

;;; wikipedia-watchlist--total-size-change

(ert-deftest watchlist-total-size-change/basic ()
  (should (= (wikipedia-watchlist--total-size-change
              '(((oldlen . 100) (newlen . 150))
                ((oldlen . 150) (newlen . 120))))
             20)))

(ert-deftest watchlist-total-size-change/skips-missing ()
  (should (= (wikipedia-watchlist--total-size-change
              '(((oldlen . 100) (newlen . 200))
                ((oldlen . nil) (newlen . nil))))
             100)))

(ert-deftest watchlist-total-size-change/empty ()
  (should (= (wikipedia-watchlist--total-size-change nil) 0)))

(ert-deftest watchlist-total-size-change/negative ()
  "Deletions produce negative total."
  (should (= (wikipedia-watchlist--total-size-change
              '(((oldlen . 500) (newlen . 200))))
             -300)))

;;; wikipedia-watchlist--format-seconds-ago

(ert-deftest watchlist-format-seconds-ago/just-now ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 0) "just now"))
  (should (equal (wikipedia-watchlist--format-seconds-ago 30) "just now"))
  (should (equal (wikipedia-watchlist--format-seconds-ago 59) "just now")))

(ert-deftest watchlist-format-seconds-ago/one-minute ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 60) "1 minute ago"))
  (should (equal (wikipedia-watchlist--format-seconds-ago 119) "1 minute ago")))

(ert-deftest watchlist-format-seconds-ago/minutes-plural ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 120) "2 minutes ago"))
  (should (equal (wikipedia-watchlist--format-seconds-ago 3599) "59 minutes ago")))

(ert-deftest watchlist-format-seconds-ago/one-hour ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 3600) "1 hour ago")))

(ert-deftest watchlist-format-seconds-ago/hours-plural ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 7200) "2 hours ago")))

(ert-deftest watchlist-format-seconds-ago/one-day ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 86400) "1 day ago")))

(ert-deftest watchlist-format-seconds-ago/days-plural ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 172800) "2 days ago")))

(ert-deftest watchlist-format-seconds-ago/one-week ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 604800) "1 week ago")))

(ert-deftest watchlist-format-seconds-ago/weeks-plural ()
  (should (equal (wikipedia-watchlist--format-seconds-ago 1209600) "2 weeks ago")))

(ert-deftest watchlist-format-seconds-ago/months ()
  (should (string-match-p "month"
           (wikipedia-watchlist--format-seconds-ago 2592000))))

;;; Column width computation

(ert-deftest watchlist-compute-column-widths/basic ()
  "Compute max width of each column."
  (let ((entries `((id1 ,(vector ">" "3" "Short" "12:00" "User" "+10" "" "comment"))
                   (id2 ,(vector " " "" "A Longer Title" "13:00" "U" "-5" "" "")))))
    (let ((widths (wikipedia-watchlist--compute-column-widths entries)))
      ;; Column 2 (Page): "A Longer Title" = 14
      (should (= (nth 2 widths) 14))
      ;; Column 4 (User): "User" = 4
      (should (= (nth 4 widths) 4)))))

(ert-deftest watchlist-compute-column-widths/uses-string-width ()
  "Column widths use display width, not character count."
  ;; CJK character "中" has string-width 2 but length 1
  (let* ((entries (list (list 'id1 (vector "" "" "中" "" "" "" "" "")))))
    (let ((widths (wikipedia-watchlist--compute-column-widths entries)))
      (should (= (nth 2 widths) 2)))))


;;;; ================================================================
;;;; 7. IMPORTANT: History annotation tests
;;;; ================================================================

(ert-deftest history-annotate-diffs/basic ()
  "Compute size diffs between consecutive revisions."
  (let ((revisions '(((revid . 3) (size . 300))
                     ((revid . 2) (size . 250))
                     ((revid . 1) (size . 100)))))
    (let ((annotated (wikipedia-history--annotate-diffs revisions)))
      ;; Oldest (revid 1) has no previous -> nil diff
      (should (null (alist-get 'sizediff (nth 2 annotated))))
      ;; revid 2: 250 - 100 = 150
      (should (= (alist-get 'sizediff (nth 1 annotated)) 150))
      ;; revid 3: 300 - 250 = 50
      (should (= (alist-get 'sizediff (nth 0 annotated)) 50)))))

(ert-deftest history-annotate-diffs/empty ()
  (should (null (wikipedia-history--annotate-diffs nil))))

(ert-deftest history-annotate-diffs/single ()
  "Single revision has nil diff."
  (let ((annotated (wikipedia-history--annotate-diffs
                    '(((revid . 1) (size . 500))))))
    (should (= (length annotated) 1))
    (should (null (alist-get 'sizediff (car annotated))))))

(ert-deftest history-annotate-diffs/missing-size ()
  "Missing size fields produce nil diffs."
  (let ((annotated (wikipedia-history--annotate-diffs
                    '(((revid . 2) (size . nil))
                      ((revid . 1) (size . 100))))))
    ;; revid 1: no prev -> nil
    (should (null (alist-get 'sizediff (nth 1 annotated))))
    ;; revid 2: size is nil -> nil diff
    (should (null (alist-get 'sizediff (nth 0 annotated))))))

(ert-deftest history-annotate-diffs/preserves-original-fields ()
  "Annotation preserves all original revision fields."
  (let ((annotated (wikipedia-history--annotate-diffs
                    '(((revid . 1) (user . "Alice") (size . 200))))))
    (should (equal (alist-get 'user (car annotated)) "Alice"))
    (should (= (alist-get 'revid (car annotated)) 1))))

(ert-deftest history-annotate-diffs/negative-growth ()
  "Deletions produce negative diffs."
  (let ((annotated (wikipedia-history--annotate-diffs
                    '(((revid . 2) (size . 100))
                      ((revid . 1) (size . 500))))))
    (should (= (alist-get 'sizediff (nth 0 annotated)) -400))))


;;;; ================================================================
;;;; 8. IMPORTANT: XTools helper tests
;;;; ================================================================

(ert-deftest xtools-format-groups/vector ()
  (should (equal (wikipedia-xtools--format-groups ["sysop" "bureaucrat"])
                 "sysop, bureaucrat")))

(ert-deftest xtools-format-groups/list ()
  (should (equal (wikipedia-xtools--format-groups '("autoconfirmed" "editor"))
                 "autoconfirmed, editor")))

(ert-deftest xtools-format-groups/string ()
  (should (equal (wikipedia-xtools--format-groups "sysop") "sysop")))

(ert-deftest xtools-format-groups/symbols ()
  (should (string-match-p "sysop"
           (wikipedia-xtools--format-groups '[sysop editor]))))

(ert-deftest xtools-is-admin/sysop ()
  (should (wikipedia-xtools--is-admin ["sysop" "autoconfirmed"])))

(ert-deftest xtools-is-admin/bureaucrat ()
  (should (wikipedia-xtools--is-admin '("bureaucrat"))))

(ert-deftest xtools-is-admin/not ()
  (should-not (wikipedia-xtools--is-admin ["autoconfirmed" "editor"])))

(ert-deftest xtools-is-admin/nil ()
  (should-not (wikipedia-xtools--is-admin nil)))

(ert-deftest xtools-is-admin/empty-vector ()
  (should-not (wikipedia-xtools--is-admin [])))


;;;; ================================================================
;;;; 9. IMPORTANT: Mirror formatting tests
;;;; ================================================================

(ert-deftest mirror-format-entry/basic ()
  "Format a watched page with revisions."
  (let* ((row '(1 "Test Article" "en.wikipedia.org" 1704067200 1 5))
         (entry (wikipedia-mirror--format-entry row))
         (cols (cadr entry)))
    (should (equal (car entry) '(1 "Test Article" "en.wikipedia.org")))
    (should (equal (aref cols 0) "Test Article"))
    (should (equal (aref cols 1) "en.wikipedia.org"))
    (should (equal (aref cols 2) "5"))
    (should (equal (aref cols 4) "Yes"))))

(ert-deftest mirror-format-entry/unwatched ()
  (let* ((row '(1 "Article" "en.wikipedia.org" nil 0 3))
         (cols (cadr (wikipedia-mirror--format-entry row))))
    (should (equal (aref cols 3) "Never"))
    (should (equal (aref cols 4) "No"))))

(ert-deftest mirror-format-entry/zero-revisions ()
  (let* ((row '(1 "Empty" "en.wikipedia.org" nil 0 0))
         (cols (cadr (wikipedia-mirror--format-entry row))))
    (should (equal (aref cols 2) "0"))))

(ert-deftest mirror-format-entry/retains-site-identity ()
  "Rows from different sites keep their own site in the entry ID.
Commands on a row read the site from there, so a page from the
Spanish wiki is never opened or synced against the English one."
  (let ((en (wikipedia-mirror--format-entry '(1 "Test" "en.wikipedia.org" nil 1 1)))
        (es (wikipedia-mirror--format-entry '(2 "Test" "es.wikipedia.org" nil 1 1))))
    (should (equal (nth 2 (car en)) "en.wikipedia.org"))
    (should (equal (nth 2 (car es)) "es.wikipedia.org"))
    (should-not (equal (car en) (car es)))))

(ert-deftest mirror-ensure-site/logs-in-to-row-site ()
  "Opening a row from another site logs in to that site first."
  (wikipedia-test--with-site
    (let (logged-in)
      (cl-letf (((symbol-function 'wp--login)
                 (lambda (name) (setq logged-in name))))
        (wikipedia-mirror--ensure-site "en.wikipedia.org")
        (should-not logged-in)
        (wikipedia-mirror--ensure-site "es.wikipedia.org")
        (should (equal logged-in "es"))
        (should-error (wikipedia-mirror--ensure-site "fr.wikipedia.org")
                      :type 'user-error)))))


;;;; ================================================================
;;;; 10. USEFUL: Database tests (conditional on SQLite support)
;;;; ================================================================

(when wikipedia-test--sqlite-available
  (defmacro wikipedia-test--with-db (&rest body)
    "Execute BODY with a temporary database."
    (declare (indent 0))
    `(let* ((tmpfile (make-temp-file "wp-test-db-" nil ".db"))
            (wikipedia-db-file tmpfile)
            (wikipedia-db--connection nil))
       (unwind-protect
           (progn ,@body)
         (when wikipedia-db--connection
           (wikipedia-db-close))
         (delete-file tmpfile))))

  (ert-deftest db/insert-and-get-page ()
    (wikipedia-test--with-db
      (let ((page-id (wikipedia-db-insert-page "Test Article" "en.wikipedia.org")))
        (should page-id)
        (let ((page (wikipedia-db-get-page "Test Article" "en.wikipedia.org")))
          (should page)
          (should (equal (nth 1 page) "Test Article"))))))

  (ert-deftest db/insert-page-idempotent ()
    (wikipedia-test--with-db
      (should (= (wikipedia-db-insert-page "Article" "en.wikipedia.org")
                 (wikipedia-db-insert-page "Article" "en.wikipedia.org")))))

  (ert-deftest db/get-page-not-found ()
    (wikipedia-test--with-db
      (should (null (wikipedia-db-get-page "Nonexistent" "en.wikipedia.org")))))

  (ert-deftest db/page-operations-require-site ()
    "The storage layer never guesses a site on the caller's behalf."
    (wikipedia-test--with-db
      (should-error (wikipedia-db-insert-page "Test" nil))
      (should-error (wikipedia-db-get-page "Test" ""))
      (should-error (wikipedia-db-get-watched-pages nil))
      (should-error (wikipedia-db-get-ai-scores nil))))

  (ert-deftest db/insert-and-get-revision ()
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision
                   pid 12345 12344 "User" "2024-01-01T00:00:00Z" "comment" 500)))
        (should rid)
        (let ((revisions (wikipedia-db-get-revisions pid)))
          (should (= (length revisions) 1))
          (should (= (nth 1 (car revisions)) 12345))))))

  (ert-deftest db/insert-revision-idempotent ()
    (wikipedia-test--with-db
      (let ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org")))
        (wikipedia-db-insert-revision pid 100 nil "User" nil nil nil)
        (wikipedia-db-insert-revision pid 100 nil "User" nil nil nil)
        (should (= (length (wikipedia-db-get-revisions pid)) 1)))))

  (ert-deftest db/insert-and-get-content ()
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision pid 100 nil nil nil nil nil)))
        (wikipedia-db-insert-content rid "== Hello ==\nWorld")
        (should (equal (wikipedia-db-get-content rid) "== Hello ==\nWorld")))))

  (ert-deftest db/has-content-p ()
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision pid 100 nil nil nil nil nil)))
        (should-not (wikipedia-db-has-content-p rid))
        (wikipedia-db-insert-content rid "content")
        (should (wikipedia-db-has-content-p rid)))))

  (ert-deftest db/set-and-get-watched ()
    (wikipedia-test--with-db
      (wikipedia-db-set-watched "A" t "en.wikipedia.org")
      (wikipedia-db-set-watched "B" nil "en.wikipedia.org")
      (wikipedia-db-set-watched "C" t "en.wikipedia.org")
      (wikipedia-db-set-watched "D" t "es.wikipedia.org")
      (let* ((watched (wikipedia-db-get-watched-pages "en.wikipedia.org"))
             (titles (mapcar #'cadr watched)))
        (should (= (length watched) 2))
        (should (member "A" titles))
        (should (member "C" titles)))))

  (ert-deftest db/reconcile-watched ()
    "Reconciling makes the stored watched set equal to the given titles."
    (wikipedia-test--with-db
      (wikipedia-db-set-watched "Stale" t "en.wikipedia.org")
      (wikipedia-db-set-watched "Kept" t "en.wikipedia.org")
      (wikipedia-db-set-watched "Other" t "es.wikipedia.org")
      (let ((changes (wikipedia-db-reconcile-watched '("Kept" "New") "en.wikipedia.org")))
        (should (equal changes '(1 . 1)))
        (should (equal (sort (mapcar #'cadr (wikipedia-db-get-watched-pages "en.wikipedia.org"))
                             #'string<)
                       '("Kept" "New")))
        (should (equal (mapcar #'cadr (wikipedia-db-get-watched-pages "es.wikipedia.org"))
                       '("Other")))
        (should (wikipedia-db-get-page "Stale" "en.wikipedia.org")))))

  (ert-deftest db/get-latest-revision ()
    (wikipedia-test--with-db
      (let ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org")))
        (wikipedia-db-insert-revision pid 100 nil "A" nil nil nil)
        (wikipedia-db-insert-revision pid 200 100 "B" nil nil nil)
        (wikipedia-db-insert-revision pid 150 100 "C" nil nil nil)
        (should (= (nth 1 (wikipedia-db-get-latest-revision pid)) 200)))))

  (ert-deftest db/get-revision-by-revid ()
    (wikipedia-test--with-db
      (let ((pid (wikipedia-db-insert-page "My Page" "en.wikipedia.org")))
        (wikipedia-db-insert-revision pid 999 nil "Author" "2024-01-01" "test" 100)
        (let ((row (wikipedia-db-get-revision-by-revid 999 pid)))
          (should row)
          (should (= (nth 2 row) 999))
          (should (equal (nth 8 row) "My Page"))))))

  (ert-deftest db/get-revision-by-revid-is-scoped-to-page ()
    "The same revision ID on two sites resolves to each page's own row."
    (wikipedia-test--with-db
      (let ((en (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
            (es (wikipedia-db-insert-page "Test" "es.wikipedia.org")))
        (wikipedia-db-insert-revision en 7 nil "English" nil nil nil)
        (wikipedia-db-insert-revision es 7 nil "Spanish" nil nil nil)
        (should (equal (nth 4 (wikipedia-db-get-revision-by-revid 7 en)) "English"))
        (should (equal (nth 4 (wikipedia-db-get-revision-by-revid 7 es)) "Spanish"))
        (should-error (wikipedia-db-get-revision-by-revid 7 nil)))))

  (ert-deftest sync-page/stores-under-active-site ()
    "Synchronizing records the page under the active site's canonical name."
    (wikipedia-test--with-db
      (wikipedia-test--with-site
        (cl-letf (((symbol-function 'wp--ensure-logged-in) #'ignore)
                  ((symbol-function 'wp--get-page-history)
                   (lambda (&rest _) '(((revid . 5) (parentid . 4) (user . "U")))))
                  ((symbol-function 'wp--get-revision-content)
                   (lambda (&rest _) "content")))
          (let ((wp--current-site "es"))
            (wikipedia-sync-page "Test"))
          (should-not (wikipedia-db-get-page "Test" "en.wikipedia.org"))
          (let ((page (wikipedia-db-get-page "Test" "es.wikipedia.org")))
            (should page)
            (should (numberp (nth 3 page))))))))

  (ert-deftest sync-page/content-failure-is-not-marked-synced ()
    "A failed content fetch propagates and leaves last_synced unset."
    (wikipedia-test--with-db
      (wikipedia-test--with-site
        (cl-letf (((symbol-function 'wp--ensure-logged-in) #'ignore)
                  ((symbol-function 'wp--get-page-history)
                   (lambda (&rest _) '(((revid . 5) (parentid . 4)))))
                  ((symbol-function 'wp--get-revision-content)
                   (lambda (&rest _) nil)))
          (should-error (wikipedia-sync-page "Test"))
          (should (null (nth 3 (wikipedia-db-get-page "Test" "en.wikipedia.org"))))
          (should (equal (wikipedia-sync--sync-titles '("Test") "Syncing")
                         '("Test")))))))

  (ert-deftest ai-review-restore-cached-scores/uses-active-site ()
    "Restored scores come from the active site only."
    (wikipedia-test--with-db
      (wikipedia-test--with-site
        (wikipedia-db-set-ai-score "Test" "en.wikipedia.org" 0.9 "english" 1 2)
        (wikipedia-db-set-ai-score "Test" "es.wikipedia.org" 0.1 "spanish" 3 4)
        (with-temp-buffer
          (setq-local wikipedia-watchlist--scores (make-hash-table :test 'equal))
          (let ((wp--current-site "es"))
            (wikipedia-ai-review--restore-cached-scores))
          (should (equal (gethash "Test" wikipedia-watchlist--scores) '(0.1 . "spanish")))
          (should (equal (gethash "Test" wikipedia-ai-review--scored-revisions) '(3 . 4)))))))

  (ert-deftest db/update-page-synced ()
    (wikipedia-test--with-db
      (let ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org")))
        (wikipedia-db-update-page-synced pid)
        (should (numberp (nth 3 (wikipedia-db-get-page "Test" "en.wikipedia.org")))))))

  (ert-deftest db/multiple-sites ()
    "Same title from different sites creates separate records."
    (wikipedia-test--with-db
      (wikipedia-db-insert-page "Test" "en.wikipedia.org")
      (wikipedia-db-insert-page "Test" "es.wikipedia.org")
      (should (wikipedia-db-get-page "Test" "en.wikipedia.org"))
      (should (wikipedia-db-get-page "Test" "es.wikipedia.org"))
      (should-not (= (car (wikipedia-db-get-page "Test" "en.wikipedia.org"))
                     (car (wikipedia-db-get-page "Test" "es.wikipedia.org"))))))

  (ert-deftest db/stats ()
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision pid 100 nil nil nil nil nil)))
        (wikipedia-db-set-watched "Test" t "en.wikipedia.org")
        (wikipedia-db-insert-content rid "hello")
        (let ((stats (wikipedia-db-stats)))
          (should (= (plist-get stats :pages) 1))
          (should (= (plist-get stats :watched) 1))
          (should (= (plist-get stats :revisions) 1))
          (should (= (plist-get stats :content) 1))))))

  (ert-deftest db/revisions-ordered-by-revid-desc ()
    "Revisions are returned newest first."
    (wikipedia-test--with-db
      (let ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org")))
        (wikipedia-db-insert-revision pid 10 nil nil nil nil nil)
        (wikipedia-db-insert-revision pid 30 nil nil nil nil nil)
        (wikipedia-db-insert-revision pid 20 nil nil nil nil nil)
        (let ((revs (wikipedia-db-get-revisions pid)))
          (should (= (nth 1 (nth 0 revs)) 30))
          (should (= (nth 1 (nth 1 revs)) 20))
          (should (= (nth 1 (nth 2 revs)) 10))))))

  (ert-deftest db/content-upsert ()
    "Inserting content for same revision replaces it."
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision pid 100 nil nil nil nil nil)))
        (wikipedia-db-insert-content rid "version 1")
        (wikipedia-db-insert-content rid "version 2")
        (should (equal (wikipedia-db-get-content rid) "version 2")))))

  (ert-deftest db/insert-content-nil-is-noop ()
    "Inserting nil content does nothing."
    (wikipedia-test--with-db
      (let* ((pid (wikipedia-db-insert-page "Test" "en.wikipedia.org"))
             (rid (wikipedia-db-insert-revision pid 100 nil nil nil nil nil)))
        (wikipedia-db-insert-content rid nil)
        (should-not (wikipedia-db-has-content-p rid))))))


;;;; ================================================================
;;;; 11. USEFUL: Diff utility tests
;;;; ================================================================

;;; wikipedia--write-temp-file

(ert-deftest write-temp-file/basic ()
  "Write content to temp file and verify."
  (let ((file (wikipedia--write-temp-file "hello world" 42)))
    (unwind-protect
        (progn
          (should (file-exists-p file))
          (should (string-match-p "wp-rev-42" file))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "hello world")))
      (delete-file file))))

(ert-deftest write-temp-file/nil-content ()
  "Nil content signals an error."
  (should-error (wikipedia--write-temp-file nil 1) :type 'error))

(ert-deftest write-temp-file/unicode ()
  "Unicode content is preserved."
  (let ((file (wikipedia--write-temp-file "日本語テスト" 99)))
    (unwind-protect
        (let ((coding-system-for-read 'utf-8))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "日本語テスト")))
      (delete-file file))))

;;; wikipedia--generate-unified-diff

(ert-deftest generate-unified-diff/identical-files ()
  "Identical content produces empty diff."
  (let ((f1 (wikipedia--write-temp-file "same content" 1))
        (f2 (wikipedia--write-temp-file "same content" 2)))
    (unwind-protect
        (should (equal (wikipedia--generate-unified-diff f1 f2 1 2) ""))
      (delete-file f1)
      (delete-file f2))))

(ert-deftest generate-unified-diff/different-files ()
  "Different content produces non-empty diff with revision labels."
  (let ((f1 (wikipedia--write-temp-file "line one\n" 10))
        (f2 (wikipedia--write-temp-file "line one\nline two\n" 11)))
    (unwind-protect
        (let ((diff (wikipedia--generate-unified-diff f1 f2 10 11)))
          (should (> (length diff) 0))
          (should (string-match-p "Revision 10" diff))
          (should (string-match-p "Revision 11" diff))
          (should (string-match-p "\\+line two" diff)))
      (delete-file f1)
      (delete-file f2))))

(ert-deftest generate-unified-diff/deletion ()
  "Removing lines shows - prefix."
  (let ((f1 (wikipedia--write-temp-file "keep\nremove\n" 1))
        (f2 (wikipedia--write-temp-file "keep\n" 2)))
    (unwind-protect
        (let ((diff (wikipedia--generate-unified-diff f1 f2 1 2)))
          (should (string-match-p "-remove" diff)))
      (delete-file f1)
      (delete-file f2))))


;;;; ================================================================
;;;; 12. USEFUL: Buffer creation tests
;;;; ================================================================

(ert-deftest create-revision-buffer/basic ()
  "Create a read-only buffer with content."
  (let ((buf (wikipedia--create-revision-buffer "Test" 42 "== Section ==")))
    (unwind-protect
        (with-current-buffer buf
          (should (string-match-p "WP Rev 42" (buffer-name)))
          (should buffer-read-only)
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "== Section ==")))
      (kill-buffer buf))))

(ert-deftest create-revision-buffer/nil-content ()
  "Nil content produces empty buffer."
  (let ((buf (wikipedia--create-revision-buffer "Test" 1 nil)))
    (unwind-protect
        (with-current-buffer buf
          (should (equal (buffer-substring-no-properties (point-min) (point-max))
                         "")))
      (kill-buffer buf))))

(ert-deftest create-revision-buffer/point-at-beginning ()
  "Point is at beginning of buffer."
  (let ((buf (wikipedia--create-revision-buffer "T" 1 "content")))
    (unwind-protect
        (with-current-buffer buf
          (should (= (point) (point-min))))
      (kill-buffer buf))))


;;;; ================================================================
;;;; 13. USEFUL: Tabulated list entry formatting
;;;; ================================================================

;;; wikipedia-history--make-entry

(ert-deftest history-make-entry/basic ()
  "Format a history entry with all fields."
  (let* ((rev '((revid . 12345)
                (timestamp . "2024-06-15T08:30:00Z")
                (user . "Editor")
                (sizediff . 42)
                (comment . "Added intro")
                (minor . nil)))
         (entry (wikipedia-history--make-entry rev))
         (cols (cadr entry)))
    (should (= (car entry) 12345))
    (should (equal (aref cols 0) "12345"))
    (should (equal (aref cols 2) "Editor"))
    ;; Comment should not have "m " prefix since minor is nil
    (should (equal (aref cols 4) "Added intro"))))

(ert-deftest history-make-entry/minor-edit ()
  "Minor edit comment has 'm ' prefix."
  (let* ((rev '((revid . 1) (timestamp . "2024-01-01T00:00:00Z")
                (user . "U") (sizediff . 0) (comment . "Fix")
                (minor . (minor))))
         (entry (wikipedia-history--make-entry rev))
         (cols (cadr entry)))
    (should (string-prefix-p "m " (aref cols 4)))))

(ert-deftest history-make-entry/nil-user ()
  "Nil user shows empty string."
  (let* ((rev '((revid . 1) (timestamp . "2024-01-01T00:00:00Z")
                (user . nil) (sizediff . nil) (comment . nil) (minor . nil)))
         (cols (cadr (wikipedia-history--make-entry rev))))
    (should (equal (aref cols 2) ""))))

;;; wikipedia-user--make-contrib-entry

(ert-deftest user-make-contrib-entry/basic ()
  "Format a user contribution entry."
  (let* ((contrib '((revid . 555)
                    (title . "Some Article")
                    (timestamp . "2024-03-15T12:00:00Z")
                    (comment . "Expanded")
                    (sizediff . 200)))
         (entry (wikipedia-user--make-contrib-entry contrib))
         (cols (cadr entry)))
    (should (= (car entry) 555))
    (should (equal (aref cols 1) "Some Article"))
    (should (equal (aref cols 3) "Expanded"))))

(ert-deftest user-make-contrib-entry/nil-fields ()
  "Nil fields produce empty strings."
  (let* ((contrib '((revid . 1) (title . nil) (timestamp . nil)
                    (comment . nil) (sizediff . nil)))
         (cols (cadr (wikipedia-user--make-contrib-entry contrib))))
    (should (equal (aref cols 1) ""))
    (should (equal (aref cols 3) ""))))

;;; wikipedia-mirror-history--format-entry

(ert-deftest mirror-history-format-entry/basic ()
  "Format a local history revision row."
  (let* ((row '(1 42 41 "Editor" "2024-01-15T10:30:00Z" "Fixed typo" 5000))
         (entry (wikipedia-mirror-history--format-entry row))
         (cols (cadr entry)))
    (should (= (car entry) 1))
    (should (equal (aref cols 0) "42"))
    (should (equal (aref cols 2) "Editor"))
    (should (equal (aref cols 3) "5000"))
    (should (equal (aref cols 4) "Fixed typo"))))

(ert-deftest mirror-history-format-entry/nil-fields ()
  "Nil fields produce empty strings."
  (let* ((row '(1 100 nil nil nil nil nil))
         (cols (cadr (wikipedia-mirror-history--format-entry row))))
    (should (equal (aref cols 2) ""))
    (should (equal (aref cols 3) ""))
    (should (equal (aref cols 4) ""))))


;;;; ================================================================
;;;; 14. USEFUL: Watchlist display helper tests
;;;; ================================================================

;;; wikipedia-watchlist--apply-unread-face

(ert-deftest watchlist-apply-unread-face/unread ()
  "Unread rows get bold face applied to string cells."
  (let* ((row (vector ">" "Title" "12:00" "User" "+10" "comment"))
         (result (wikipedia-watchlist--apply-unread-face row t)))
    ;; Each string cell should have the unread face
    (should (eq (get-text-property 0 'face (aref result 1))
                'wikipedia-watchlist-unread))))

(ert-deftest watchlist-apply-unread-face/read ()
  "Read rows are returned unchanged."
  (let* ((row (vector ">" "Title" "12:00" "User" "+10" "comment"))
         (result (wikipedia-watchlist--apply-unread-face row nil)))
    (should (eq result row))))

;;; wikipedia-watchlist--build-format

(ert-deftest watchlist-build-format/basic ()
  "Build column format vector."
  (let ((result (wikipedia-watchlist--build-format
                 '(2 3 40 20 20 8 6) '(1 1 30 15 10 6 4))))
    (should (vectorp result))
    (should (= (length result) 8))
    ;; Each column width should be min of max and actual
    (should (= (nth 1 (aref result 2)) 30))   ; Page: min(40,30)=30
    (should (= (nth 1 (aref result 4)) 10))   ; User: min(20,10)=10
    ;; Last column (Summary) always has width 0
    (should (= (nth 1 (aref result 7)) 0))))

(ert-deftest watchlist-build-format/actual-exceeds-max ()
  "When actual width exceeds max, max is used."
  (let ((result (wikipedia-watchlist--build-format
                 '(2 3 40 20 20 8 6) '(3 2 50 25 25 12 8))))
    (should (= (nth 1 (aref result 2)) 40))   ; min(40,50)=40
    (should (= (nth 1 (aref result 5)) 8))))  ; min(8,12)=8

;;; wikipedia-watchlist--group-has-unread-p

(ert-deftest watchlist-group-has-unread-p/all-unread ()
  "Group with no read entries is unread."
  (let ((wikipedia-watchlist--read (make-hash-table :test 'eql))
        (entries '(((revid . 1)) ((revid . 2)))))
    (should (wikipedia-watchlist--group-has-unread-p entries))))

(ert-deftest watchlist-group-has-unread-p/all-read ()
  "Group with all read entries is read."
  (let ((wikipedia-watchlist--read (make-hash-table :test 'eql))
        (entries '(((revid . 1)) ((revid . 2)))))
    (puthash 1 t wikipedia-watchlist--read)
    (puthash 2 t wikipedia-watchlist--read)
    (should-not (wikipedia-watchlist--group-has-unread-p entries))))

(ert-deftest watchlist-group-has-unread-p/partial ()
  "Group with some unread entries is unread."
  (let ((wikipedia-watchlist--read (make-hash-table :test 'eql))
        (entries '(((revid . 1)) ((revid . 2)))))
    (puthash 1 t wikipedia-watchlist--read)
    (should (wikipedia-watchlist--group-has-unread-p entries))))


;;;; ================================================================
;;;; 15. USEFUL: Render unified diff (integration test)
;;;; ================================================================

(ert-deftest render-unified-diff/produces-diff-mode-buffer ()
  "Render diff creates a read-only diff-mode buffer."
  (let ((buf (wikipedia--render-unified-diff
              "old content\n" "new content\n"
              100 101 "*test-diff*")))
    (unwind-protect
        (with-current-buffer buf
          (should buffer-read-only)
          (should (derived-mode-p 'diff-mode))
          (should (string-match-p "Revision 100" (buffer-string)))
          (should (string-match-p "Revision 101" (buffer-string))))
      (kill-buffer buf))))

(ert-deftest render-unified-diff/identical-content ()
  "Identical content produces an empty-ish diff buffer."
  (let ((buf (wikipedia--render-unified-diff
              "same\n" "same\n" 1 2 "*test-diff-empty*")))
    (unwind-protect
        (with-current-buffer buf
          ;; No +/- lines since content is the same
          (should-not (string-match-p "^[-+]same" (buffer-string))))
      (kill-buffer buf))))


;;;; ================================================================
;;;; 16. USEFUL: Prefetch queue logic tests
;;;; ================================================================

(ert-deftest prefetch-watchlist-diffs/builds-queue ()
  "Prefetch populates queue with uncached revisions."
  (wikipedia-test--with-cache
    ;; Mock the drain function to not actually fetch
    (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
      (let ((entries '(((title . "A") (revid . 10) (old_revid . 9))
                       ((title . "B") (revid . 20) (old_revid . 19)))))
        (wikipedia--prefetch-watchlist-diffs entries)
        ;; Should have 4 items: revid 9, 10, 19, 20
        (should (= (length wikipedia--prefetch-queue) 4))))))

(ert-deftest prefetch-watchlist-diffs/skips-cached ()
  "Already-cached revisions are not queued."
  (wikipedia-test--with-cache
    (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
      ;; Pre-cache revision 10
      (wikipedia--cache-put 10 "cached content")
      (let ((entries '(((title . "A") (revid . 10) (old_revid . 9)))))
        (wikipedia--prefetch-watchlist-diffs entries)
        ;; Should only queue revision 9 (10 is cached)
        (should (= (length wikipedia--prefetch-queue) 1))
        (should (= (cdr (car wikipedia--prefetch-queue)) 9))))))

(ert-deftest prefetch-watchlist-diffs/skips-nil-revids ()
  "Entries with nil revids are skipped entirely."
  (wikipedia-test--with-cache
    (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
      (let ((entries '(((title . "A") (revid . nil) (old_revid . nil)))))
        (wikipedia--prefetch-watchlist-diffs entries)
        (should (= (length wikipedia--prefetch-queue) 0))))))

(ert-deftest revision-fetch-retry-delay/parses-retry-after ()
  "HTTP 429 responses use the Retry-After header as retry delay."
  (with-temp-buffer
    (insert "HTTP/1.1 429 Too Many Requests\r\nretry-after: 17\r\n\r\n")
    (should (= (wikipedia--revision-fetch-retry-delay
                '(:error (error http 429)))
               17))))

(ert-deftest revision-fetch-retry-delay/non-rate-limit ()
  "Non-rate-limit responses do not schedule a retry."
  (with-temp-buffer
    (insert "HTTP/1.1 500 Internal Server Error\r\n\r\n")
    (should-not (wikipedia--revision-fetch-retry-delay
                 '(:error (error http 500))))))

(ert-deftest parse-async-revision-response/reads-json ()
  "The async fetch reads wikitext from the live response shape."
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n"
            "{\"batchcomplete\":\"\",\"query\":{\"pages\":{\"18933234\":"
            "{\"pageid\":18933234,\"ns\":0,\"title\":\"Emacs\",\"revisions\":"
            "[{\"revid\":1371584339,\"parentid\":1371000000,\"slots\":{\"main\":"
            "{\"contentmodel\":\"wikitext\",\"contentformat\":\"text/x-wiki\","
            "\"*\":\"'''Emacs''' is a text editor.\"}}}]}}}}")
    (should (equal (wikipedia--parse-async-revision-response)
                   "'''Emacs''' is a text editor."))))

(ert-deftest parse-async-revision-response/missing-page ()
  "A response without the requested revision yields nil, not an error."
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\n\r\n"
            "{\"batchcomplete\":\"\",\"query\":{\"pages\":{\"-1\":"
            "{\"ns\":0,\"title\":\"Nonexistent\",\"missing\":\"\"}}}}")
    (should-not (wikipedia--parse-async-revision-response))))

(ert-deftest revision-fetch-callback/retries-rate-limit-without-failing ()
  "HTTP 429 schedules a retry without firing pending callbacks.
The retry carries the site the fetch was started on, so switching
sites between attempts does not redirect it."
  (wikipedia-test--with-cache
    (let ((key (wikipedia--cache-key "en.wikipedia.org" 42))
          scheduled callback-called)
      (puthash key (list (lambda (_) (setq callback-called t)))
               wikipedia--prefetch-pending-callbacks)
      (cl-letf (((symbol-function 'wikipedia--revision-fetch-retry-delay)
                 (lambda (_status) 3))
                ((symbol-function 'run-at-time)
                 (lambda (delay _repeat function &rest args)
                   (setq scheduled (list delay function args)))))
        (let ((wp--current-site "es"))
          (wikipedia--handle-revision-fetch-response
           '(:error (error http 429)) "en" "Example" 42 0))
        (should-not callback-called)
        (should (equal (car scheduled) 3))
        (should (eq (cadr scheduled) #'wikipedia--fetch-revision-start))
        (should (equal (caddr scheduled) '("en" "Example" 42 1)))
        (should (eq (gethash key wikipedia--prefetch-in-flight) 'retrying))
        (should (gethash key wikipedia--prefetch-pending-callbacks))))))


;;;; Unattended prefetch and scoring failures

(defmacro wikipedia-test--with-unattended-reports (reported &rest body)
  "Run BODY collecting `wikipedia-failure-functions' calls into REPORTED.
Each call is pushed as (JOB . MESSAGE).  The deduplication record and
the set of unattended fetches start empty."
  (declare (indent 1))
  `(let ((wikipedia--unattended-reported (make-hash-table :test 'equal))
         (wikipedia--prefetch-unattended (make-hash-table :test 'equal))
         (wikipedia-failure-functions
          (list (lambda (job err)
                  (push (cons job (error-message-string err)) ,reported))))
         (inhibit-message t))
     ,@body))

(defun wikipedia-test--prefetch-fails (status)
  "Prefetch revision 42 of Example unattended and fail it with STATUS."
  (let ((wikipedia--unattended t))
    (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
      (wikipedia--prefetch-watchlist-diffs
       '(((title . "Example") (revid . 42) (old_revid . 41))))))
  (puthash (wikipedia--cache-key "en.wikipedia.org" 42) t
           wikipedia--prefetch-in-flight)
  (wikipedia--handle-revision-fetch-response status "en" "Example" 42 0))

(ert-deftest prefetch/unattended-failure-is-reported-once-per-reason ()
  "A failing unattended prefetch is reported once until its reason changes."
  (wikipedia-test--with-cache
    (let (reported)
      (wikipedia-test--with-unattended-reports reported
        (wikipedia-test--prefetch-fails '(:error (error http 500)))
        (wikipedia-test--prefetch-fails '(:error (error http 500)))
        (wikipedia-test--prefetch-fails '(:error (error http 404))))
      (should (equal (mapcar #'car reported)
                     '(wikipedia-auto-update-prefetch wikipedia-auto-update-prefetch)))
      (should (string-match-p "Example.*42.*404" (car (mapcar #'cdr reported)))))))

(ert-deftest prefetch/success-clears-the-reported-failure ()
  "After an unattended prefetch succeeds, the same failure is reported again."
  (wikipedia-test--with-cache
    (let (reported)
      (wikipedia-test--with-unattended-reports reported
        (wikipedia-test--prefetch-fails '(:error (error http 500)))
        (let ((wikipedia--unattended t))
          (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
            (wikipedia--prefetch-watchlist-diffs
             '(((title . "Example") (revid . 42) (old_revid . 41))))))
        (cl-letf (((symbol-function 'wikipedia--parse-async-revision-response)
                   (lambda () "content")))
          (wikipedia--handle-revision-fetch-response '() "en" "Example" 42 0))
        (remhash (wikipedia--cache-key "en.wikipedia.org" 42) wikipedia--revision-cache)
        (wikipedia-test--prefetch-fails '(:error (error http 500))))
      (should (= 2 (length reported))))))

(ert-deftest prefetch/attended-failure-is-not-reported ()
  "A prefetch a command started is not reported."
  (wikipedia-test--with-cache
    (let (reported)
      (wikipedia-test--with-unattended-reports reported
        (cl-letf (((symbol-function 'wikipedia--prefetch-drain-queue) #'ignore))
          (wikipedia--prefetch-watchlist-diffs
           '(((title . "Example") (revid . 42) (old_revid . 41)))))
        (wikipedia--handle-revision-fetch-response
         '(:error (error http 500)) "en" "Example" 42 0))
      (should-not reported))))

(ert-deftest ai-review/unattended-scoring-failure-is-reported-once ()
  "A scoring failure in an unattended review is reported once per reason."
  (let (reported)
    (wikipedia-test--with-unattended-reports reported
      (let ((wikipedia-ai-review--unattended t)
            (wikipedia-ai-review--processed 0)
            (wikipedia-ai-review--failed 0))
        (wikipedia-ai-review--record-failed "Example" "could not fetch diff")
        (wikipedia-ai-review--record-failed "Example" "could not fetch diff"))
      (let ((wikipedia-ai-review--unattended nil)
            (wikipedia-ai-review--processed 0)
            (wikipedia-ai-review--failed 0))
        (wikipedia-ai-review--record-failed "Other" "could not fetch diff")))
    (should (equal reported
                   '((wikipedia-auto-update-scoring
                      . "AI scoring of Example failed: could not fetch diff"))))))

(ert-deftest auto-update/tick-marks-its-work-unattended ()
  "The timer's update runs unattended; an update the user asked for does not."
  (let ((wp--current-site "en") (mediawiki-site "en") seen)
    (cl-letf (((symbol-function 'wikipedia-auto-update--scoring-p) #'ignore)
              ((symbol-function 'wikipedia-auto-update--refresh)
               (lambda () (push wikipedia--unattended seen))))
      (wikipedia-auto-update--tick)
      (wikipedia-auto-update-now))
    (should (equal seen '(nil t)))))

;;;; AI review queue state

(ert-deftest ai-review-active-p/true-while-request-in-flight ()
  "A review with an in-flight request is active even when the queue is empty."
  (let ((wikipedia-ai-review--queue nil)
        (wikipedia-ai-review--active t))
    (should (wikipedia-ai-review--active-p))
    (should (wikipedia-auto-update--scoring-p))))

(ert-deftest ai-review-maybe-auto-score/skips-while-active ()
  "Auto scoring does not signal when a review is already active."
  (let ((wikipedia-ai-review-auto t)
        (wikipedia-ai-review--active t)
        called)
    (cl-letf (((symbol-function 'wikipedia-ai-review-watchlist)
               (lambda () (setq called t)))
              ((symbol-function 'require)
               (lambda (feature &rest _)
                 (eq feature 'gptel))))
      (wikipedia-ai-review--maybe-auto-score)
      (should-not called))))

(ert-deftest ai-review-record-skipped/counts-processed-entry ()
  "Skipped entries contribute to processed and skipped counts."
  (let ((wikipedia-ai-review--processed 0)
        (wikipedia-ai-review--skipped 0))
    (wikipedia-ai-review--record-skipped "Example" "No diff")
    (should (= wikipedia-ai-review--processed 1))
    (should (= wikipedia-ai-review--skipped 1))))

(ert-deftest ai-review-process-next/fails-after-async-nil-diff ()
  "A nil async diff is counted as failed, not retried synchronously."
  (let ((wikipedia-ai-review--queue '(("Example" 1 2)))
        (wikipedia-ai-review--watchlist-buffer nil)
        (wikipedia-ai-review--processed 0)
        (wikipedia-ai-review--scored 0)
        (wikipedia-ai-review--skipped 0)
        (wikipedia-ai-review--failed 0)
        (wikipedia-ai-review--total 1)
        (wikipedia-ai-review--active t))
    (cl-letf (((symbol-function 'wikipedia-ai-review--fetch-diff-async)
               (lambda (_old _rev _title callback)
                 (funcall callback nil)))
              ((symbol-function 'wikipedia-ai-review--range-current-p)
               (lambda (&rest _) t))
              ((symbol-function 'wikipedia-watchlist--maybe-sort-by-score)
               #'ignore))
      (wikipedia-ai-review--process-next)
      (should (= wikipedia-ai-review--processed 1))
      (should (= wikipedia-ai-review--scored 0))
      (should (= wikipedia-ai-review--skipped 0))
      (should (= wikipedia-ai-review--failed 1)))))

(ert-deftest ai-review-process-next/skips-group-when-watchlist-changed ()
  "A queued group whose revision range is no longer shown is skipped."
  (let ((wikipedia-ai-review--queue '(("Example" 1 2)))
        (wikipedia-ai-review--watchlist-buffer nil)
        (wikipedia-ai-review--processed 0)
        (wikipedia-ai-review--scored 0)
        (wikipedia-ai-review--skipped 0)
        (wikipedia-ai-review--failed 0)
        (wikipedia-ai-review--total 1)
        (wikipedia-ai-review--active t)
        fetched)
    (cl-letf (((symbol-function 'wikipedia-ai-review--fetch-diff-async)
               (lambda (&rest _) (setq fetched t)))
              ((symbol-function 'wikipedia-watchlist--maybe-sort-by-score)
               #'ignore))
      (wikipedia-ai-review--process-next)
      (should-not fetched)
      (should (= wikipedia-ai-review--skipped 1))
      (should (= wikipedia-ai-review--processed 1)))))

(ert-deftest ai-review-range-current-p/matches-watchlist-buffer ()
  "A range is current only while the watchlist buffer shows it for that site."
  (with-temp-buffer
    (setq-local wikipedia-watchlist--grouped-entries
                '(("Example" . (((revid . 2) (old_revid . 1))))))
    (setq-local wikipedia-watchlist--site "en.wikipedia.org")
    (let ((wikipedia-ai-review--watchlist-buffer (current-buffer))
          (wikipedia-ai-review--site "en.wikipedia.org"))
      (should (wikipedia-ai-review--range-current-p "Example" 1 2))
      (should-not (wikipedia-ai-review--range-current-p "Example" 1 3))
      (should-not (wikipedia-ai-review--range-current-p "Other" 1 2))
      (setq-local wikipedia-watchlist--site "es.wikipedia.org")
      (should-not (wikipedia-ai-review--range-current-p "Example" 1 2)))))

(ert-deftest ai-review-fetch-diff-async/calls-callback-once ()
  "An error raised by the callback is not answered with a second nil call."
  (wikipedia-test--with-cache
    (wikipedia--cache-put 1 "one")
    (wikipedia--cache-put 2 "two")
    (let (calls)
      (should-error
       (wikipedia-ai-review--fetch-diff-async
        1 2 "Example"
        (lambda (diff)
          (push diff calls)
          (error "Downstream failure"))))
      (should (= (length calls) 1))
      (should (stringp (car calls))))))

(ert-deftest ai-review-record-result/storage-error-counts-once ()
  "A storage error counts the group as failed, not as scored and failed."
  (let ((wikipedia-ai-review--processed 0)
        (wikipedia-ai-review--scored 0)
        (wikipedia-ai-review--failed 0))
    (cl-letf (((symbol-function 'wikipedia-ai-review--store-score)
               (lambda (&rest _) (error "Database unavailable"))))
      (wikipedia-ai-review--record-result "Example" (cons 0.5 "reason") 1 2))
    (should (= wikipedia-ai-review--processed 1))
    (should (= wikipedia-ai-review--scored 0))
    (should (= wikipedia-ai-review--failed 1))))

(ert-deftest diff-follow/shows-failure-when-fetch-fails ()
  "Diff follow renders an explicit failure instead of staying at Loading."
  (wikipedia-test--with-cache
    (let ((source (generate-new-buffer "*follow-source*")))
      (unwind-protect
          (with-current-buffer source
            (setq wikipedia-diff-follow--last-revid 2)
            (cl-letf (((symbol-function 'wikipedia--fetch-revision-async)
                       (lambda (_title _revid callback &optional _status)
                         (funcall callback nil)))
                      ((symbol-function 'wikipedia-diff-follow--display-buffer)
                       #'ignore))
              (wikipedia-diff-follow--fetch-both-async 1 2 "Example" nil)
              (with-current-buffer wikipedia-diff-follow--buffer-name
                (should (string-match-p "Could not fetch" (buffer-string)))
                (should (string-match-p "failed" header-line-format)))))
        (kill-buffer source)
        (when (get-buffer wikipedia-diff-follow--buffer-name)
          (kill-buffer wikipedia-diff-follow--buffer-name))))))

(ert-deftest watchlist-mark-read/rolls-back-on-server-failure ()
  "A rejected mark-as-read request restores the local unread state."
  (with-temp-buffer
    (setq-local wikipedia-watchlist--read (make-hash-table :test 'eql))
    (let (pending-callback)
      (cl-letf (((symbol-function 'wp--mark-pages-seen-async)
                 (lambda (_titles callback) (setq pending-callback callback)))
                ((symbol-function 'wikipedia-watchlist--redisplay) #'ignore))
        (puthash 10 t wikipedia-watchlist--read)
        (wikipedia-watchlist--mark-read-async '("Example") '(10 11 12))
        (should (gethash 11 wikipedia-watchlist--read))
        (funcall pending-callback nil)
        (should (gethash 10 wikipedia-watchlist--read))
        (should-not (gethash 11 wikipedia-watchlist--read))
        (should-not (gethash 12 wikipedia-watchlist--read))
        (wikipedia-watchlist--mark-read-async '("Example") '(11))
        (funcall pending-callback t)
        (should (gethash 11 wikipedia-watchlist--read))))))

(ert-deftest api-call-async/http-200-with-api-error-fails ()
  "A MediaWiki error carried in an HTTP 200 body is not a success."
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n"
            "{\"error\":{\"code\":\"badtoken\",\"info\":\"Invalid CSRF token.\"}}")
    (should-not (wp--async-response-success-p "edit"))))

(ert-deftest api-call-async/http-200-without-error-succeeds ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\n\r\n"
            "{\"setnotificationtimestamp\":{\"result\":\"Success\"}}")
    (should (wp--async-response-success-p "setnotificationtimestamp"))))

(ert-deftest api-call-async/empty-object-succeeds ()
  "An empty JSON object is a valid response, not a failure."
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\n\r\n{}")
    (should (wp--async-response-success-p "logout"))))

(ert-deftest api-call-async/unparsable-body-fails ()
  (with-temp-buffer
    (insert "HTTP/1.1 200 OK\r\n\r\n<html>gateway error</html>")
    (should-not (wp--async-response-success-p "edit"))))

(ert-deftest api-call-async/non-2xx-fails ()
  (with-temp-buffer
    (insert "HTTP/1.1 500 Internal Server Error\r\n\r\n{}")
    (should-not (wp--async-response-success-p "edit"))))

(ert-deftest get-watchlist-titles/follows-continuation ()
  "The full watched set is collected across continuation pages."
  (wikipedia-test--with-site
    (let (requests)
      (cl-letf (((symbol-function 'wp--api-post)
                 (lambda (_site _action params)
                   (push params requests)
                   ;; Mirrors the live shape: watchlistraw is returned
                   ;; at the top level, beside continue.
                   (if (assoc "wrcontinue" params)
                       '((watchlistraw . (((ns . 0) (title . "C")))))
                     '((continue . ((wrcontinue . "0|C") (continue . "-||")))
                       (watchlistraw . (((ns . 0) (title . "A"))
                                        ((ns . 0) (title . "B")))))))))
        (should (equal (wp--get-watchlist-titles) '("A" "B" "C")))
        (should (= (length requests) 2))
        (should (equal (cdr (assoc "wrcontinue" (car requests))) "0|C"))
        (should (equal (cdr (assoc "list" (car requests))) "watchlistraw"))))))

(ert-deftest continue-params/nil-without-continue ()
  (should-not (wp--continue-params '((batchcomplete . "")))))

(ert-deftest continue-params/stringifies-values ()
  "Continuation values are sent back as strings, whatever their type."
  (should (equal (wp--continue-params
                  '((continue . ((rvcontinue . 20240101) (continue . "-||")))))
                 '(("rvcontinue" . "20240101") ("continue" . "-||")))))

(ert-deftest xtools-display-top-editors/handles-vector-and-nested-timestamps ()
  "Top editors from `json-read' are a vector with nested edit objects."
  (let ((data '((project . "en.wikipedia.org")
                (top_editors . [((rank . 1) (username . "Alice") (count . 73) (minor . 2)
                                 (first_edit . ((id . 1) (timestamp . "2014-05-16T16:49:11Z")))
                                 (latest_edit . ((id . 2) (timestamp . "2017-09-20T02:48:59Z"))))]))))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (wikipedia-xtools--display-top-editors "Emacs" data)
            (with-current-buffer "*XTools Top Editors: Emacs*"
              (should (string-match-p "Alice.*73 edits (2 minor)" (buffer-string)))
              (should (string-match-p "2014-05-16 16:49:11 - 2017-09-20 02:48:59"
                                      (buffer-string)))))
        (when (get-buffer "*XTools Top Editors: Emacs*")
          (kill-buffer "*XTools Top Editors: Emacs*"))))))

(ert-deftest xtools-display-page-stats/reads-creator ()
  "Page stats show the creator field returned by the live API."
  (let ((data '((project . "en.wikipedia.org") (revisions . 2273)
                (creator . "Stephen Gilbert") (created_at . "2001-11-06T22:14:32Z")
                (assessment . ((value . "B"))))))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (progn
            (wikipedia-xtools--display-page-stats "Emacs" data)
            (with-current-buffer "*XTools Page: Emacs*"
              (should (string-match-p "Created by:.*Stephen Gilbert" (buffer-string)))
              (should (string-match-p "Assessment:.*B" (buffer-string)))))
        (when (get-buffer "*XTools Page: Emacs*")
          (kill-buffer "*XTools Page: Emacs*"))))))

(ert-deftest completion-display-title/decodes-entities ()
  "Entities in displaytitle are decoded so AT&T is offered as AT&T."
  (should (equal (wikipedia-completion--display-title
                  '((displaytitle . "AT&amp;T") (title . "AT&T")))
                 "AT&T"))
  (should (equal (wikipedia-completion--display-title
                  '((displaytitle . "<i>iPhone</i>") (title . "IPhone")))
                 "iPhone")))

(ert-deftest extract-title-from-url/query-plus-is-space ()
  "In a query string, + encodes a space; in a path it is literal."
  (should (equal (wikipedia--extract-title-from-url
                  "https://en.wikipedia.org/w/index.php?title=Foo+Bar")
                 "Foo Bar"))
  (should (equal (wikipedia--extract-title-from-url
                  "https://en.wikipedia.org/w/index.php?title=Foo%2BBar")
                 "Foo+Bar"))
  (should (equal (wikipedia--extract-title-from-url
                  "https://en.wikipedia.org/wiki/C%2B%2B")
                 "C++"))
  (should (equal (wikipedia--extract-title-from-url
                  "https://en.wikipedia.org/wiki/Google+")
                 "Google+")))

(ert-deftest auto-update-interval/rejects-zero ()
  "A zero interval would create a one-shot timer, so it is rejected."
  (should-error (wikipedia-auto-update--check-interval 0) :type 'user-error)
  (should-error (wikipedia-auto-update--check-interval -5) :type 'user-error)
  (should-error (wikipedia-auto-update--check-interval 1.5) :type 'user-error)
  (should-not (wikipedia-auto-update--check-interval 60)))

(ert-deftest canonical-site/derives-host-from-site-url ()
  (wikipedia-test--with-site
    (should (equal (wp--canonical-site) "en.wikipedia.org"))
    (should (equal (wp--canonical-site "es") "es.wikipedia.org"))
    (should (equal (wp--site-name-for-canonical "es.wikipedia.org") "es"))
    (should-not (wp--site-name-for-canonical "fr.wikipedia.org"))))

(ert-deftest show-diff/uses-async-fetch-when-cache-missing ()
  "Showing a diff fetches missing revisions asynchronously."
  (wikipedia-test--with-cache
    (let (fetched rendered)
      (cl-letf (((symbol-function 'wp--get-revision-content)
                 (lambda (&rest _) (error "synchronous fetch used")))
                ((symbol-function 'wikipedia--fetch-revision-async)
                 (lambda (_title revid callback &optional _status-callback)
                   (push revid fetched)
                   (funcall callback (format "content-%d" revid))))
                ((symbol-function 'wikipedia--show-diff-contents)
                 (lambda (from-content to-content from-rev to-rev title)
                   (setq rendered
                         (list from-content to-content from-rev to-rev title))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (wikipedia--show-diff 1 2 "Example")
        (should (equal (sort fetched #'<) '(1 2)))
        (should (equal rendered '("content-1" "content-2" 1 2 "Example")))))))

(ert-deftest show-diff/rate-limited-fetch-updates-loading-buffer ()
  "Rate-limited interactive diff fetches update the loading buffer."
  (wikipedia-test--with-cache
    (let ((buffer-name (wikipedia--diff-buffer-name "Example" 1 2)))
      (unwind-protect
          (cl-letf (((symbol-function 'wikipedia--fetch-revision-async)
                     (lambda (_title _revid _callback status-callback)
                       (when status-callback
                         (funcall status-callback
                                  '(:event rate-limited
                                    :retry-delay 49
                                    :attempt 1
                                    :max-attempts 3)))))
                    ((symbol-function 'pop-to-buffer) #'ignore))
            (wikipedia--show-diff 1 2 "Example")
            (with-current-buffer buffer-name
              (should (string-match-p "Rate limited" (buffer-string)))
              (should (string-match-p "retrying in 49s" (buffer-string)))))
        (when (get-buffer buffer-name)
          (kill-buffer buffer-name))))))


;;;; Completion tests

(require 'wikipedia-completion)

(ert-deftest completion-read-page-title/uses-completion-table ()
  "Reading a page title offers API-backed completion and keeps the default."
  (let (seen-collection seen-default)
    (cl-letf (((symbol-function 'wikipedia--page-title-at-point)
               (lambda () "Alan Turing"))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest args)
                 (setq seen-collection collection
                       seen-default (nth 4 args))
                 "Typed Title")))
      (should (equal (wikipedia--read-page-title) "Typed Title"))
      (should (functionp seen-collection))
      (should (equal seen-default "Alan Turing"))
      (should (equal (funcall seen-collection "" nil 'metadata)
                     '(metadata (category . wikipedia-page)))))))

(ert-deftest completion-read-page-title/prefix-drives-fetch ()
  "Candidates offered for the typed text come from the prefix fetch."
  (cl-letf (((symbol-function 'wikipedia--page-title-at-point) (lambda () nil))
            ((symbol-function 'wikipedia-completion--fetch)
             (lambda (prefix)
               (when (equal prefix "Alan")
                 '("Alan Turing" "Alan Watts"))))
            ((symbol-function 'completing-read)
             (lambda (_prompt collection &rest _args)
               (car (all-completions "Alan" collection)))))
    (should (equal (wikipedia--read-page-title) "Alan Turing"))))

(ert-deftest completion-table/offers-non-prefix-matches ()
  "Titles that merely contain the input are offered, in API order."
  (cl-letf (((symbol-function 'wikipedia-completion--fetch)
             (lambda (_input) '("Ehrlich" "Paul Ehrlich" "Paul R. Ehrlich"))))
    (let ((table (wikipedia-completion--make-table)))
      (should (equal (all-completions "Ehrlich" table)
                     '("Ehrlich" "Paul Ehrlich" "Paul R. Ehrlich")))
      (should (test-completion "paul r. ehrlich" table))
      (should-not (test-completion "Anne Ehrlich" table))
      ;; TAB expands a shared prefix, and leaves text with none unchanged.
      (should (equal (try-completion "Paul" table) "Paul "))
      (should (equal (try-completion "R. Ehrlich" table) "R. Ehrlich")))))

(ert-deftest completion-table/requires-every-typed-word ()
  "Fuzzy API matches lacking one of the typed words are dropped."
  (cl-letf (((symbol-function 'wikipedia-completion--fetch)
             (lambda (_input)
               '("Paul Erlich" "Ehrlich paul" "Erich Paulun" "Paul Ehrlich"
                 "Aline Ehrlich" "Paul R. Ehrlich" "San Francisco Ballet"))))
    (let ((table (wikipedia-completion--make-table)))
      (should (equal (all-completions "ehrlich paul" table)
                     '("Ehrlich paul" "Paul Ehrlich" "Paul R. Ehrlich")))
      ;; A partially typed final word still matches.
      (should (equal (all-completions "paul ehr" table)
                     '("Ehrlich paul" "Paul Ehrlich" "Paul R. Ehrlich"))))))

(ert-deftest completion-table/uses-minibuffer-input ()
  "When a style passes an empty prefix, the minibuffer contents drive the fetch."
  (let (fetched)
    (cl-letf (((symbol-function 'wikipedia-completion--fetch)
               (lambda (input) (push input fetched) '("Paul R. Ehrlich")))
              ((symbol-function 'minibufferp) (lambda (&rest _) t))
              ((symbol-function 'minibuffer-contents-no-properties)
               (lambda () "Paul Ehrlich")))
      (should (equal (all-completions "" (wikipedia-completion--make-table))
                     '("Paul R. Ehrlich")))
      (should (equal fetched '("Paul Ehrlich"))))))

(ert-deftest completion-fetch/merges-prefix-and-search-results ()
  "Prefix matches come first; search matches are appended without duplicates."
  (wikipedia-completion--clear-cache)
  (cl-letf (((symbol-function 'wp--ensure-logged-in) #'ignore)
            ((symbol-function 'wikipedia-completion--prefix-titles)
             (lambda (_) '("Paul Ehrlich" "Paul Ehrlich Institute")))
            ((symbol-function 'wikipedia-completion--search-titles)
             (lambda (_) '("Paul Ehrlich" "Paul R. Ehrlich"))))
    (should (equal (wikipedia-completion--fetch "Paul Ehrlich")
                   '("Paul Ehrlich" "Paul Ehrlich Institute" "Paul R. Ehrlich")))))

(ert-deftest completion-search-titles/restricts-each-word-to-title ()
  "The search query requires every typed word to begin a word of the title."
  (let (params)
    (cl-letf (((symbol-function 'wikipedia-completion--generator-titles)
               (lambda (p) (setq params p) nil)))
      (wikipedia-completion--search-titles "Ehrlich  pau")
      (should (equal (cdr (assoc "gsrsearch" params))
                     "intitle:Ehrlich* intitle:pau*"))
      (should (equal (cdr (assoc "generator" params)) "search")))))

(ert-deftest completion-generator-titles/no-results ()
  "A query matching nothing carries no pages and yields nil."
  (cl-letf (((symbol-function 'wp--api-call)
             (lambda (&rest _) '((batchcomplete . "")))))
    (should-not (wikipedia-completion--generator-titles nil))))

(ert-deftest completion-generator-titles/sorted-by-index ()
  "Pages are returned in the generator's ranking order, not API order.
The ranking index arrives as a number."
  (cl-letf (((symbol-function 'wp--api-call)
             (lambda (&rest _)
               `((query
                  . ((pages
                      . ((,(intern "3") . ((title . "Bob Ehrlich") (index . 3)))
                         (,(intern "1") . ((title . "Ehrlich") (index . 1)))
                         (,(intern "2") . ((title . "IPhone") (index . 2)
                                           (displaytitle . "<i>iPhone</i>")))))))))))
    (should (equal (wikipedia-completion--generator-titles nil)
                   '("Ehrlich" "iPhone" "Bob Ehrlich")))))

(ert-deftest completion-generator-titles/decodes-entities ()
  "A displaytitle carrying entities is offered decoded."
  (cl-letf (((symbol-function 'wp--api-call)
             (lambda (&rest _)
               `((query
                  . ((pages
                      . ((,(intern "1") . ((title . "AT&T") (index . 1)
                                           (displaytitle . "AT&amp;T")))))))))))
    (should (equal (wikipedia-completion--generator-titles nil) '("AT&T")))))

(ert-deftest completion-link-bounds/inside-link ()
  "Detect bounds when point is inside [[...]]."
  (with-temp-buffer
    (insert "Some text [[Foo")
    ;; Point is right after "Foo", inside an unclosed link.
    (let ((bounds (wikipedia-completion--link-bounds)))
      (should bounds)
      (should (= (car bounds) (+ 2 (search-backward "[["))))
      ;; End should be at point (after "Foo").
      (goto-char (point-max))
      (let ((bounds2 (wikipedia-completion--link-bounds)))
        (should (= (cdr bounds2) (point)))))))

(ert-deftest completion-link-bounds/outside-link ()
  "Return nil when point is outside any link."
  (with-temp-buffer
    (insert "Some text without links")
    (should-not (wikipedia-completion--link-bounds))))

(ert-deftest completion-link-bounds/closed-link ()
  "Return nil when the link is already closed."
  (with-temp-buffer
    (insert "Text [[Foo]] bar")
    (goto-char (point-max))
    (should-not (wikipedia-completion--link-bounds))))

(ert-deftest completion-link-bounds/after-pipe ()
  "Return nil when point is in the display text after |."
  (with-temp-buffer
    (insert "Text [[Foo|Ba")
    (goto-char (point-max))
    (should-not (wikipedia-completion--link-bounds))))

(ert-deftest completion-fetch/caches-results ()
  "Fetched results are cached."
  (let ((wikipedia-completion--cache (make-hash-table :test #'equal))
        (call-count 0))
    (cl-letf (((symbol-function 'wp--ensure-logged-in) #'ignore)
              ((symbol-function 'wp--api-call)
               (lambda (_action _params)
                 (cl-incf call-count)
                 ;; Return a fake generator+info query result.
                 `((query
                    . ((pages
                        . ((,(intern "1") . ((title . "Foo") (index . 1)
                                             (displaytitle . "Foo")))
                           (,(intern "2") . ((title . "Foobar") (index . 2)
                                             (displaytitle . "Foobar")))))))))))
      (let ((r1 (wikipedia-completion--fetch "Fo"))
            (r2 (wikipedia-completion--fetch "Fo")))
        (should (equal r1 '("Foo" "Foobar")))
        (should (equal r2 '("Foo" "Foobar")))
        ;; Each fetch makes two API calls (prefix search and title
        ;; search); the second fetch is served from the cache.
        (should (= call-count 2))))))

(ert-deftest completion-fetch/empty-prefix ()
  "Empty prefix returns nil without calling the API."
  (let ((wikipedia-completion--cache (make-hash-table :test #'equal)))
    (should-not (wikipedia-completion--fetch ""))
    (should-not (wikipedia-completion--fetch nil))))

(provide 'wikipedia-test)

;;; wikipedia-test.el ends here
