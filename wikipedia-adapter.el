;;; wikipedia-adapter.el --- Adapter layer for mediawiki.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; This module provides an adapter layer that isolates the dependency on
;; mediawiki.el.  All interactions with mediawiki.el should go through
;; this module, allowing the underlying implementation to be replaced
;; if needed.
;;
;; The adapter provides:
;;   `wp--login' - Establish a session with a wiki site
;;   `wp--api-call' - Make API requests to the wiki
;;   `wp--open-page-buffer' - Open a page in a buffer for editing
;;   `wp--publish-page-buffer' - Publish the current buffer to the wiki
;;
;; Naming: This module uses the short `wp--' prefix instead of
;; `wikipedia-adapter--' since its functions are called from nearly
;; every other module.
;;
;; XML convention: MediaWiki API responses are parsed by `xml-parse-region'
;; into trees of the form (TAG ATTRS . CHILDREN).  To navigate these
;; trees, `(cadr NODE)' extracts the attribute alist and `(cddr NODE)'
;; extracts the child list.  So `(cddr (assq 'KEY (cddr NODE)))' means
;; "get the children of the KEY child element of NODE".

;;; Code:

(require 'mediawiki)
(require 'mm-url)
(require 'seq)
(require 'url-parse)

(declare-function mediawiki-make-api-url "mediawiki-api")
(declare-function url-http-post "mediawiki-http")

;; Dynamic variables from url.el used in `wp--api-call-async'
(defvar url-request-method)
(defvar url-request-extra-headers)
(defvar url-request-data)

(defvar wp--current-site nil
  "The currently active wiki site name.")

(defun wp--login (site)
  "Establish a session with SITE.
SITE should be a site name configured in `mediawiki-site-alist'."
  (save-window-excursion
    (mediawiki-site site))
  (setq wp--current-site site))

(defun wp--api-call (action params)
  "Make an API call with ACTION and PARAMS.
ACTION is the MediaWiki API action (e.g., \"query\").
PARAMS is an alist of additional parameters.
Returns the parsed response.  Note that mediawiki.el uses XML format
internally, so the response is an XML-derived structure, not JSON."
  (let ((site (wp--get-site)))
    (mediawiki-api-call site action params)))

(defun wp--api-call-raw (site action params)
  "Make an API call to SITE with ACTION and PARAMS.
Unlike `mediawiki-api-call', this does not expect the response to contain
an element named after the action.  This is needed for APIs like `thank'
that return `result' instead of the action name.
Returns non-nil on success, signals an error on failure."
  (wp--api-post site action params)
  t)

(defun wp--api-post (site action params)
  "POST ACTION with PARAMS to SITE and return the parsed `api' element.
Signals an error when the response cannot be parsed or carries a
MediaWiki `error' element."
  (let* ((url (mediawiki-make-api-url site))
         (all-params (append params
                             (list (cons "format" "xml")
                                   (cons "action" action))))
         (raw (url-http-post url all-params))
         (result (assoc 'api
                        (with-temp-buffer
                          (insert raw)
                          (xml-parse-region (point-min) (point-max))))))
    (unless result
      (error "Failed to parse API response"))
    (wp--check-api-error result)
    result))

(defun wp--check-api-error (api)
  "Signal an error if the parsed API element carries an `error' child."
  (let ((error-elem (assq 'error (cddr api))))
    (when error-elem
      (error "API error (%s): %s"
             (cdr (assq 'code (cadr error-elem)))
             (cdr (assq 'info (cadr error-elem)))))))

(defun wp--active-site ()
  "Return the active site name, or nil when no session is active."
  (or wp--current-site
      (bound-and-true-p mediawiki-site)))

(defun wp--get-site ()
  "Return the current site, signaling an error if none is active."
  (or (wp--active-site)
      (error "No active wiki session; use `wikipedia-login' first")))

(defun wp--site-url (site)
  "Return the base URL configured for SITE in `mediawiki-site-alist'.
Entries are either mediawiki.el's positional form (NAME URL ...) or a
plist form (NAME :url URL ...)."
  (let ((site-info (cdr (assoc site mediawiki-site-alist))))
    (or (plist-get site-info :url)
        (car-safe site-info)
        (error "Cannot determine URL for site %s" site))))

(defun wp--canonical-site (&optional site)
  "Return the canonical identifier of SITE, defaulting to the active site.
Site names in `mediawiki-site-alist' are user-chosen labels, so
persistent state (database rows, drafts, cached revisions) is keyed by
the host of the site's URL instead, e.g. \"en.wikipedia.org\"."
  (let ((site (or site (wp--get-site))))
    (or (url-host (url-generic-parse-url (wp--site-url site)))
        (error "Cannot determine host for site %s" site))))

(defun wp--site-name-for-canonical (canonical)
  "Return the `mediawiki-site-alist' name whose host is CANONICAL, or nil."
  (seq-find (lambda (name)
              (ignore-errors (equal (wp--canonical-site name) canonical)))
            (mapcar #'car mediawiki-site-alist)))

;;;; Async API calls

(defun wp--api-call-async (action params &optional callback)
  "Make an async API call with ACTION and PARAMS.
CALLBACK is called with non-nil on success, nil on failure.  A
response counts as a success only when the HTTP status is 2xx and the
XML body carries no MediaWiki `error' element: the API reports
failures such as `badtoken' with HTTP 200."
  (let* ((site (wp--get-site))
         (url (mediawiki-make-api-url site))
         (all-params (append params
                             (list (cons "format" "xml")
                                   (cons "action" action))))
         (url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/x-www-form-urlencoded; charset=utf-8")))
         (url-request-data (mm-url-encode-www-form-urlencoded all-params)))
    (url-retrieve
     url
     (lambda (status callback-arg)
       (let ((success (and (not (plist-get status :error))
                           (wp--async-response-success-p action))))
         (when (buffer-live-p (current-buffer))
           (kill-buffer))
         (when callback-arg
           (funcall callback-arg success))))
     (list callback)
     t nil)))

(defun wp--async-response-success-p (action)
  "Return non-nil if the HTTP response in the current buffer succeeded.
ACTION names the API action for error messages.  Checks the raw HTTP
status line for a 2xx response, since `url-retrieve' sometimes reports
success in the status plist but not the status line depending on
redirect handling, then parses the XML body for an API error."
  (goto-char (point-min))
  (and (looking-at-p "HTTP/[0-9.]+ 2")
       (condition-case err
           (progn
             (wp--check-api-error (wp--parse-response-body))
             t)
         (error
          (message "wikipedia: %s failed: %s" action (error-message-string err))
          nil))))

(defun wp--parse-response-body ()
  "Parse the XML body after the HTTP headers in the current buffer.
Returns the `api' element, signaling an error when there is none."
  (goto-char (point-min))
  (unless (re-search-forward "\r?\n\r?\n" nil t)
    (error "Response has no body"))
  (or (assq 'api (xml-parse-region (point) (point-max)))
      (error "Response is not a MediaWiki API document")))

(defun wp--open-page-buffer (title)
  "Open TITLE for editing in a buffer.
Returns the buffer containing the page content."
  (let ((mediawiki-site (wp--get-site)))
    (mediawiki-open title)))

(defvar wikipedia-ai--pending-summary)

(defun wp--publish-page-buffer (&optional summary)
  "Publish the current buffer to the wiki.
SUMMARY is the edit summary.  If nil, the user will be prompted.
When `wikipedia-ai--pending-summary' is set, it pre-fills the prompt."
  (let ((initial (bound-and-true-p wikipedia-ai--pending-summary)))
    (setq wikipedia-ai--pending-summary nil)
    (if (wp--current-page-title)
        (let ((summary (or summary
                          (read-string
                           (format "Edit summary for %s: "
                                   (wp--current-page-title))
                           initial))))
          (mediawiki-save summary))
      (let* ((title (or (when buffer-file-name
                          (file-name-base buffer-file-name))
                        (error "No page title for this buffer")))
             (summary (or summary
                         (read-string (format "Edit summary for %s: " title)
                                      initial)))
             (content (buffer-substring-no-properties (point-min) (point-max)))
             (site (wp--get-site))
             (token (wp--get-csrf-token site)))
        (wp--api-call-raw
         site "edit"
         (list (cons "title" title)
               (cons "text" content)
               (cons "summary" summary)
               (cons "token" token)))))))

(defun wp--current-page-title ()
  "Return the title of the page in the current buffer, or nil."
  (when (bound-and-true-p mediawiki-page-title)
    mediawiki-page-title))

(defun wp--preview (title wikitext)
  "Preview WIKITEXT as if it were the content of TITLE.
Returns the parsed HTML as a string."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "parse"
                  (list (cons "title" title)
                        (cons "text" wikitext)
                        (cons "prop" "text")
                        (cons "disableeditsection" "1")
                        (cons "preview" "1"))))
         (text-element (assq 'text (cddr result))))
    (wp--extract-preview-html text-element)))

(defun wp--extract-preview-html (text-element)
  "Extract HTML string from TEXT-ELEMENT returned by parse API."
  (when text-element
    (let ((content (cddr text-element)))
      (cond
       ((stringp (car content)) (car content))
       ((stringp (car (last text-element))) (car (last text-element)))
       (t nil)))))

(defun wp--ensure-logged-in ()
  "Ensure we have an active session, prompting for login if needed.
Also propagates the site name to the buffer-local `mediawiki-site'
so that `mediawiki-save' and other mediawiki.el functions find it."
  (unless (or wp--current-site (bound-and-true-p mediawiki-site))
    (save-window-excursion
      (call-interactively #'mediawiki-site)))
  (when (bound-and-true-p mediawiki-site)
    (setq wp--current-site mediawiki-site))
  (when (and wp--current-site (not mediawiki-site))
    (setq mediawiki-site wp--current-site)))

(defun wp--get-page-history (title &optional limit)
  "Fetch revision history for TITLE.
LIMIT is the maximum number of revisions to fetch (default 50).
Returns a list of revision alists with keys: revid, parentid,
timestamp, user, comment, size, minor."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "query"
                  (list (cons "titles" title)
                        (cons "prop" "revisions")
                        (cons "rvprop" "ids|timestamp|user|comment|size|flags")
                        (cons "rvlimit" (number-to-string (or limit 50))))))
         (pages (cddr (assq 'pages (cddr result))))
         (page (car pages))
         (revisions (cddr (assq 'revisions (cddr page)))))
    (mapcar #'wp--parse-revision revisions)))

(defun wp--parse-revision (rev)
  "Parse a revision element REV into an alist."
  (let ((attrs (cadr rev)))
    `((revid . ,(wp--parse-number (cdr (assq 'revid attrs))))
      (parentid . ,(wp--parse-number (cdr (assq 'parentid attrs))))
      (timestamp . ,(cdr (assq 'timestamp attrs)))
      (user . ,(cdr (assq 'user attrs)))
      (comment . ,(or (cdr (assq 'comment attrs)) ""))
      (size . ,(wp--parse-number (cdr (assq 'size attrs))))
      (minor . ,(assq 'minor attrs)))))

(defun wp--parse-number (value)
  "Parse VALUE as a number.
If VALUE is already a number, return it.  If it's a string, convert it.
If it's nil or empty, return nil."
  (cond
   ((numberp value) value)
   ((and (stringp value) (not (string-empty-p value)))
    (string-to-number value))
   (t nil)))

(defun wp--get-latest-revision-content (title)
  "Fetch the latest revision content and ID for TITLE.
Returns a cons cell (REVID . CONTENT), or nil if the page doesn't exist."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "query"
                  (list (cons "titles" title)
                        (cons "prop" "revisions")
                        (cons "rvprop" "ids|content")
                        (cons "rvslots" "main")
                        (cons "rvlimit" "1"))))
         (pages (cddr (assq 'pages (cddr result))))
         (page (car pages))
         (revisions (cddr (assq 'revisions (cddr page))))
         (rev (car revisions))
         (revid (wp--parse-number (cdr (assq 'revid (cadr rev)))))
         (content (wp--extract-revision-content rev)))
    (when (and revid content)
      (cons revid content))))

(defun wp--get-revision-content (title revid)
  "Fetch the wikitext content of TITLE at revision REVID."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "query"
                  (list (cons "titles" title)
                        (cons "prop" "revisions")
                        (cons "rvprop" "content")
                        (cons "rvslots" "main")
                        (cons "rvstartid" (number-to-string revid))
                        (cons "rvendid" (number-to-string revid)))))
         (pages (cddr (assq 'pages (cddr result))))
         (page (car pages))
         (revisions (cddr (assq 'revisions (cddr page))))
         (rev (car revisions)))
    (wp--extract-revision-content rev)))

(defun wp--extract-revision-content (rev)
  "Extract wikitext content from revision element REV."
  (when rev
    (let* ((slots (assq 'slots (cddr rev)))
           (slot (assq 'slot (cddr slots))))
      (when slot
        (let ((content (car (last slot))))
          (if (stringp content)
              content
            nil))))))

(defun wp--compare-revisions (from-rev to-rev)
  "Get diff between FROM-REV and TO-REV revision IDs.
Returns the diff HTML as a string."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "compare"
                  (list (cons "fromrev" (number-to-string from-rev))
                        (cons "torev" (number-to-string to-rev)))))
         (diff-body (cddr result)))
    (wp--extract-diff-content diff-body)))

(defun wp--extract-diff-content (diff-body)
  "Extract diff content string from DIFF-BODY."
  (when diff-body
    (let ((body-element (assq 'body diff-body)))
      (if body-element
          (car (seq-filter #'stringp (cddr body-element)))
        (car (seq-filter #'stringp diff-body))))))

(defun wp--get-watchlist (&optional limit days)
  "Fetch the user's watchlist.
LIMIT is the maximum number of entries to fetch (default 50). DAYS is how many
days back to fetch (default 30). Returns a list of watchlist entry alists. By
default, shows only unseen changes and only includes page edits and page
creations."
  (let* ((site (wp--get-site))
         ;; Default to 30 days; 86400 = seconds per day
         (end-time (wp--format-timestamp-for-api (- (float-time) (* (or days 30) 86400))))
         (result (mediawiki-api-call
                  site "query"
                  (list (cons "list" "watchlist")
                        (cons "wlprop" "ids|title|timestamp|user|comment|sizes")
                        (cons "wlallrev" "1")
                        (cons "wlshow" "unread")
                        (cons "wltype" "edit|new")
                        (cons "wlend" end-time)
                        (cons "wllimit" (number-to-string (or limit 50))))))
         (watchlist (cddr (assq 'watchlist (cddr result)))))
    (mapcar #'wp--parse-watchlist-entry watchlist)))

(defun wp--get-watchlist-titles ()
  "Return every page title on the user's watchlist for the active site.
Uses the `watchlistraw' list with continuation, so the result is the
complete set of watched pages rather than recent edit events."
  (let ((site (wp--get-site))
        (continue nil)
        (titles nil)
        (more t))
    (while more
      (let* ((api (wp--api-post site "query"
                                (append (list (cons "list" "watchlistraw")
                                              (cons "wrlimit" "max"))
                                        continue)))
             ;; In XML output the raw watchlist sits directly under
             ;; <api>, not inside <query> like other list modules.
             (raw (or (assq 'watchlistraw (cddr api))
                      (assq 'watchlistraw (cddr (assq 'query (cddr api)))))))
        (dolist (entry (cddr raw))
          (when (consp entry)
            (push (cdr (assq 'title (cadr entry))) titles)))
        (setq continue (wp--continue-params api)
              more (and continue t))))
    (delete-dups (nreverse titles))))

(defun wp--continue-params (api)
  "Return the query parameters needed to continue the API result, or nil.
The `continue' element's attributes are sent back verbatim on the next
request, as the MediaWiki API requires."
  (let ((continue (assq 'continue (cddr api))))
    (when continue
      (mapcar (lambda (attr)
                (cons (symbol-name (car attr)) (cdr attr)))
              (cadr continue)))))

(defun wp--parse-watchlist-entry (entry)
  "Parse a watchlist ENTRY element into an alist."
  (let ((attrs (cadr entry)))
    `((title . ,(cdr (assq 'title attrs)))
      (revid . ,(wp--parse-number (cdr (assq 'revid attrs))))
      (old_revid . ,(wp--parse-number (cdr (assq 'old_revid attrs))))
      (timestamp . ,(cdr (assq 'timestamp attrs)))
      (user . ,(cdr (assq 'user attrs)))
      (comment . ,(or (cdr (assq 'comment attrs)) ""))
      (oldlen . ,(wp--parse-number (cdr (assq 'oldlen attrs))))
      (newlen . ,(wp--parse-number (cdr (assq 'newlen attrs)))))))

(defun wp--thank-revision (revid)
  "Send a thank notification for revision REVID.
Returns non-nil on success."
  (let* ((site (wp--get-site))
         (token (wp--get-csrf-token site)))
    (wp--api-call-raw
     site "thank"
     (list (cons "rev" (number-to-string revid))
           (cons "token" token)))))

(defun wp--get-csrf-token (site)
  "Get a CSRF token for SITE."
  (let* ((result (mediawiki-api-call
                  site "query"
                  (list (cons "meta" "tokens")
                        (cons "type" "csrf")))))
    (wp--extract-csrf-token result)))

(defun wp--extract-csrf-token (result)
  "Extract CSRF token from API RESULT."
  (let ((token (wp--find-token-in-tree result)))
    (or token
        (error "Failed to get CSRF token"))))

(defun wp--find-token-in-tree (tree)
  "Recursively search TREE for csrftoken attribute."
  (cond
   ((null tree) nil)
   ((not (listp tree)) nil)
   ((and (listp tree) (assq 'csrftoken (cadr tree)))
    (cdr (assq 'csrftoken (cadr tree))))
   ((and (listp tree) (assq 'csrftoken tree))
    (cdr (assq 'csrftoken tree)))
   (t (let ((found nil))
        (dolist (elem tree found)
          (when (and (not found) (listp elem))
            (setq found (wp--find-token-in-tree elem))))))))

(defun wp--get-watch-token (site)
  "Get a watch token for SITE."
  (let* ((result (mediawiki-api-call
                  site "query"
                  (list (cons "meta" "tokens")
                        (cons "type" "watch"))))
         (tokens-elem (assq 'tokens (cddr result)))
         (token-attrs (when tokens-elem (cadr tokens-elem))))
    (or (cdr (assq 'watchtoken token-attrs))
        (cdr (assq 'csrftoken token-attrs))
        (wp--extract-csrf-token result))))

(defun wp--set-watch (title unwatch)
  "Add or remove TITLE from the user's watchlist.
When UNWATCH is non-nil, remove it; otherwise add it.
Returns non-nil on success."
  (let* ((site (wp--get-site))
         (token (wp--get-watch-token site))
         (params (list (cons "titles" title)
                       (cons "token" token))))
    (when unwatch
      (push (cons "unwatch" "1") params))
    (mediawiki-api-call site "watch" params)
    t))

(defun wp--set-watch-async (title unwatch &optional callback)
  "Add or remove TITLE from the user's watchlist asynchronously.
When UNWATCH is non-nil, remove it; otherwise add it.
CALLBACK is called with non-nil on success."
  (let* ((site (wp--get-site))
         (token (wp--get-watch-token site))
         (params (list (cons "titles" title)
                       (cons "token" token))))
    (when unwatch
      (push (cons "unwatch" "1") params))
    (wp--api-call-async "watch" params callback)))

(defun wp--mark-page-seen (title)
  "Mark TITLE as seen on the watchlist.
This sets the notification timestamp to now, marking all revisions as seen.
Returns non-nil on success."
  (let* ((site (wp--get-site))
         (token (wp--get-csrf-token site)))
    (mediawiki-api-call
     site "setnotificationtimestamp"
     (list (cons "titles" title)
           (cons "token" token)))
    t))

(defun wp--mark-pages-seen-async (titles &optional callback)
  "Mark TITLES as seen on the watchlist asynchronously.
TITLES is a list of page titles.  They are batched into groups of 50
for the API.  CALLBACK is called with non-nil when all batches complete."
  (let* ((site (wp--get-site))
         (token (wp--get-csrf-token site))
         ;; MediaWiki API limits `titles' parameter to 50 values per request
         (batches (wp--batch-titles titles 50))
         (pending (length batches))
         (all-success t))
    (if (zerop pending)
        (when callback (funcall callback t))
      (dolist (batch batches)
        (wp--api-call-async
         "setnotificationtimestamp"
         (list (cons "titles" (string-join batch "|"))
               (cons "token" token))
         (lambda (success)
           (unless success (setq all-success nil))
           (cl-decf pending)
           (when (and (zerop pending) callback)
             (funcall callback all-success)))))))
  nil)

(defun wp--batch-titles (titles batch-size)
  "Split TITLES into batches of at most BATCH-SIZE."
  (let ((result nil))
    (while titles
      (push (seq-take titles batch-size) result)
      (setq titles (seq-drop titles batch-size)))
    (nreverse result)))

(defun wp--get-user-contributions (username &optional limit)
  "Fetch contributions for USERNAME.
LIMIT is the maximum number of contributions to fetch (default 50).
Returns a list of contribution alists."
  (let* ((site (wp--get-site))
         (result (mediawiki-api-call
                  site "query"
                  (list (cons "list" "usercontribs")
                        (cons "ucuser" username)
                        (cons "ucprop" "ids|title|timestamp|comment|sizediff|flags")
                        (cons "uclimit" (number-to-string (or limit 50))))))
         (contribs (cddr (assq 'usercontribs (cddr result)))))
    (mapcar #'wp--parse-contrib-entry contribs)))

(defun wp--format-timestamp-for-api (time)
  "Format TIME (as seconds since epoch) for the MediaWiki API."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (seconds-to-time time) t))

(defun wp--parse-contrib-entry (entry)
  "Parse a user contribution ENTRY element into an alist."
  (let ((attrs (cadr entry)))
    `((revid . ,(wp--parse-number (cdr (assq 'revid attrs))))
      (parentid . ,(wp--parse-number (cdr (assq 'parentid attrs))))
      (title . ,(cdr (assq 'title attrs)))
      (timestamp . ,(cdr (assq 'timestamp attrs)))
      (comment . ,(or (cdr (assq 'comment attrs)) ""))
      (sizediff . ,(wp--parse-number (cdr (assq 'sizediff attrs))))
      (minor . ,(assq 'minor attrs)))))

;;;; Reverting edits

(defun wp--undo-revision (title revid &optional summary)
  "Undo revision REVID on page TITLE.
Uses the MediaWiki undo mechanism, which performs a server-side
three-way merge to remove the changes made by this revision while
preserving subsequent edits.  SUMMARY is the edit summary; if nil,
the server generates an automatic summary.
Signals an error if the undo cannot be applied cleanly (e.g. due to
conflicting intermediate edits)."
  (let* ((site (wp--get-site))
         (token (wp--get-csrf-token site))
         (params (list (cons "title" title)
                       (cons "undo" (number-to-string revid))
                       (cons "token" token))))
    (when summary
      (push (cons "summary" summary) params))
    (wp--api-call-raw site "edit" params)))

(defun wp--restore-revision (title revid &optional summary)
  "Restore page TITLE to the content of revision REVID.
Fetches the wikitext at REVID and submits it as a new edit, completely
replacing the current page content.  SUMMARY is the edit summary; if
nil, a default summary is generated."
  (let* ((site (wp--get-site))
         (token (wp--get-csrf-token site))
         (content (wp--get-revision-content title revid)))
    (unless content
      (error "Failed to fetch content for revision %d" revid))
    (wp--api-call-raw
     site "edit"
     (list (cons "title" title)
           (cons "text" content)
           (cons "summary" (or summary (format "Restored revision %d" revid)))
           (cons "token" token)))))

;;;; Editing mode helpers

(defun wp--activate-editing-mode ()
  "Activate the wiki editing major mode in the current buffer."
  (mediawiki-mode))

(defun wp--set-page-title (title)
  "Set the page title for the current buffer to TITLE."
  (setq mediawiki-page-title title))

(provide 'wikipedia-adapter)

;;; wikipedia-adapter.el ends here
