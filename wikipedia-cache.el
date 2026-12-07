;;; wikipedia-cache.el --- Revision cache and prefetch for wikipedia.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; In-memory revision content cache with oldest-first eviction and an
;; async prefetch queue.  This complements the persistent SQLite store
;; in wikipedia-db.el: the in-memory cache serves the diff-follow mode
;; and prefetch pipeline where low-latency access is needed, while the
;; database provides long-term storage for synced pages.
;;
;; Revision IDs are only unique within one wiki, so every table in this
;; module is keyed by (SITE . REVID), where SITE is the canonical site
;; identifier returned by `wp--canonical-site'.  Callers pass a bare
;; revision ID and the key is derived from the active site; an in-flight
;; fetch captures its site so that retries after a site switch still
;; target the wiki the request was made against.

;;; Code:

(require 'wikipedia-adapter)

(declare-function mediawiki-make-api-url "mediawiki-api")

;;;; Revision content cache

(defvar wikipedia--revision-cache (make-hash-table :test 'equal)
  "Cache of revision content, keyed by (SITE . REVID).")

(defvar wikipedia--revision-cache-keys nil
  "List of cache keys in cache, newest first (oldest evicted first).")

(defvar wikipedia--revision-cache-max-size 200
  "Maximum number of revisions to keep in the cache.
200 keeps memory reasonable (~10 MB at ~50 KB per revision) while
covering typical watchlist + prefetch working sets.")

(defvar wikipedia--prefetch-in-flight (make-hash-table :test 'equal)
  "Cache keys of revisions currently being fetched.")

(defvar wikipedia--prefetch-pending-callbacks (make-hash-table :test 'equal)
  "Callbacks waiting for in-flight revision fetches.
Maps a cache key to a list of callbacks to invoke when the fetch
completes.  This allows multiple callers (e.g. prefetch and AI review)
to request the same revision concurrently without dropping callbacks.")

(defvar wikipedia--prefetch-pending-status-callbacks (make-hash-table :test 'equal)
  "Status callbacks waiting for in-flight revision fetch updates.
Maps a cache key to a list of callbacks to invoke with fetch status
plists, such as rate-limit retry notifications.")

(defun wikipedia--cache-key (site revid)
  "Return the cache key for REVID on SITE."
  (cons site revid))

(defun wikipedia--cache-get (revid &optional site)
  "Get cached content for REVID on SITE, or nil if not cached.
SITE defaults to the canonical identifier of the active site."
  (gethash (wikipedia--cache-key (or site (wp--canonical-site)) revid)
           wikipedia--revision-cache))

(defun wikipedia--cache-put (revid content &optional site)
  "Store CONTENT in cache for REVID on SITE, evicting old entries if needed.
SITE defaults to the canonical identifier of the active site."
  (let ((key (wikipedia--cache-key (or site (wp--canonical-site)) revid)))
    (unless (gethash key wikipedia--revision-cache)
      (push key wikipedia--revision-cache-keys)
      (when (>= (hash-table-count wikipedia--revision-cache)
                wikipedia--revision-cache-max-size)
        (wikipedia--cache-evict)))
    (puthash key content wikipedia--revision-cache)))

(defun wikipedia--cache-evict ()
  "Evict oldest entries from the revision cache.
Shrinks to half capacity to amortize eviction cost."
  (let ((target (/ wikipedia--revision-cache-max-size 2)))
    (while (and wikipedia--revision-cache-keys
                (> (hash-table-count wikipedia--revision-cache) target))
      (let ((old-key (car (last wikipedia--revision-cache-keys))))
        (remhash old-key wikipedia--revision-cache)
        (setq wikipedia--revision-cache-keys
              (nbutlast wikipedia--revision-cache-keys))))))

(defun wikipedia--get-revision-content-cached (title revid)
  "Get revision content for TITLE at REVID, using cache if available."
  (or (wikipedia--cache-get revid)
      (let ((content (wp--get-revision-content title revid)))
        (when content
          (wikipedia--cache-put revid content))
        content)))

;;;; Async prefetching

(defun wikipedia--build-revision-api-url (site title revid)
  "Build API URL for fetching revision REVID of TITLE from SITE.
SITE is a `mediawiki-site-alist' name."
  (let ((api-url (mediawiki-make-api-url site)))
    (format "%s?%s" api-url
            (url-build-query-string
             `(("action" "query")
               ("format" "json")
               ("titles" ,title)
               ("prop" "revisions")
               ("rvprop" "content")
               ("rvslots" "main")
               ("rvstartid" ,(number-to-string revid))
               ("rvendid" ,(number-to-string revid)))))))

(defun wikipedia--parse-async-revision-response ()
  "Parse revision content from async response in current buffer.
Returns the wikitext content or nil."
  (goto-char (point-min))
  (when (re-search-forward "\r?\n\r?\n" nil t)
    (let* ((response (wp--parse-json
                      (buffer-substring-no-properties (point) (point-max))))
           (rev (car (alist-get 'revisions (wp--response-page response))))
           (content (wp--extract-revision-content rev)))
      (and (stringp content) content))))

(defvar wikipedia--revision-fetch-max-retries 3
  "Maximum retries for rate-limited async revision fetches.")

(defun wikipedia--fetch-revision-async (title revid &optional callback status-callback)
  "Fetch revision REVID for TITLE from the active site asynchronously.
CALLBACK is called with the content when done (optional).
STATUS-CALLBACK is called with status plists for intermediate
fetch-state updates.
The content is always stored in the cache.  If the revision is
already cached, CALLBACK fires immediately.  If a fetch is already
in-flight, CALLBACK is queued and fires when that fetch completes.
The active site is captured when the fetch starts, so a later site
switch does not redirect retries or callbacks."
  (when revid
    (let* ((site (wp--get-site))
           (key (wikipedia--cache-key (wp--canonical-site site) revid))
           (cached (gethash key wikipedia--revision-cache)))
      (cond
       ;; Already cached — fire callback immediately.
       (cached
        (when callback (funcall callback cached)))
       ;; Already in-flight — register callback for when it completes.
       ((gethash key wikipedia--prefetch-in-flight)
        (wikipedia--queue-revision-callbacks key callback status-callback))
       ;; New fetch.
       (t
        (puthash key t wikipedia--prefetch-in-flight)
        (wikipedia--queue-revision-callbacks key callback status-callback)
        (wikipedia--fetch-revision-start site title revid 0))))))

(defun wikipedia--queue-revision-callbacks (key callback status-callback)
  "Queue CALLBACK and STATUS-CALLBACK for cache KEY when non-nil."
  (when callback
    (wikipedia--queue-revision-callback
     key callback wikipedia--prefetch-pending-callbacks))
  (when status-callback
    (wikipedia--queue-revision-callback
     key status-callback wikipedia--prefetch-pending-status-callbacks)))

(defun wikipedia--queue-revision-callback (key callback table)
  "Queue CALLBACK for cache KEY in TABLE."
  (puthash key (cons callback (gethash key table)) table))

(defun wikipedia--fetch-revision-start (site title revid attempts)
  "Start fetching REVID for TITLE from SITE after ATTEMPTS previous attempts.
SITE is the `mediawiki-site-alist' name captured when the fetch was
requested."
  (puthash (wikipedia--cache-key (wp--canonical-site site) revid)
           t wikipedia--prefetch-in-flight)
  (let ((url (wikipedia--build-revision-api-url site title revid)))
    (url-retrieve
     url
     (lambda (status site-arg title-arg revid-arg attempts-arg)
       (unwind-protect
           (wikipedia--handle-revision-fetch-response
            status site-arg title-arg revid-arg attempts-arg)
         (when (buffer-live-p (current-buffer))
           (kill-buffer (current-buffer)))))
     (list site title revid attempts)
     t t)))

(defun wikipedia--handle-revision-fetch-response (status site title revid attempts)
  "Handle async revision fetch STATUS for TITLE and REVID from SITE.
ATTEMPTS is the number of previous attempts for this request."
  (let ((retry-delay (wikipedia--revision-fetch-retry-delay status))
        (canonical (wp--canonical-site site))
        (content nil))
    (cond
     ((and retry-delay (< attempts wikipedia--revision-fetch-max-retries))
      (puthash (wikipedia--cache-key canonical revid)
               'retrying wikipedia--prefetch-in-flight)
      (message "wikipedia: rate limited fetching rev %d; retrying in %ds"
               revid retry-delay)
      (wikipedia--notify-revision-fetch-status
       canonical revid (list :event 'rate-limited
                             :retry-delay retry-delay
                             :attempt (1+ attempts)
                             :max-attempts wikipedia--revision-fetch-max-retries))
      (run-at-time retry-delay nil #'wikipedia--fetch-revision-start
                   site title revid (1+ attempts)))
     (t
      (remhash (wikipedia--cache-key canonical revid)
               wikipedia--prefetch-in-flight)
      (let ((failure (when-let* ((err (plist-get status :error)))
                       (format "%S" err))))
        (unless failure
          (condition-case err
              (setq content (wikipedia--parse-async-revision-response))
            (error
             (setq failure (error-message-string err))
             (message "wikipedia: prefetch parse error for rev %d: %s"
                      revid failure)))
          (if content
              (wikipedia--cache-put revid content canonical)
            (setq failure (or failure "the response held no revision content"))))
        (wikipedia--prefetch-finished canonical title revid failure))
      (wikipedia--finish-revision-fetch canonical revid content)))))

(defun wikipedia--revision-fetch-retry-delay (status)
  "Return retry delay in seconds for rate-limited STATUS, or nil."
  (when (equal (plist-get status :error) '(error http 429))
    (save-excursion
      (goto-char (point-min))
      (if (re-search-forward "^retry-after:[ \t]*\\([0-9]+\\)" nil t)
          (string-to-number (match-string 1))
        60))))

(defun wikipedia--finish-revision-fetch (site revid content)
  "Run pending callbacks for REVID on SITE with CONTENT and clear pending state.
The pending state is cleared before any callback runs, and each
callback runs in isolation, so one failing callback neither prevents
the remaining waiters from running nor leaves stale callbacks queued."
  (let* ((key (wikipedia--cache-key site revid))
         (callbacks (gethash key wikipedia--prefetch-pending-callbacks)))
    (remhash key wikipedia--prefetch-pending-callbacks)
    (remhash key wikipedia--prefetch-pending-status-callbacks)
    (dolist (cb callbacks)
      (wikipedia--call-revision-callback cb content revid))))

(defun wikipedia--notify-revision-fetch-status (site revid status)
  "Run pending status callbacks for REVID on SITE with STATUS."
  (dolist (cb (gethash (wikipedia--cache-key site revid)
                       wikipedia--prefetch-pending-status-callbacks))
    (wikipedia--call-revision-callback cb status revid)))

(defun wikipedia--call-revision-callback (callback argument revid)
  "Call CALLBACK with ARGUMENT, reporting instead of propagating errors.
REVID identifies the fetch in the error message."
  (condition-case err
      (funcall callback argument)
    (error
     (message "wikipedia: callback error for rev %d: %s"
              revid (error-message-string err)))))

(defvar wikipedia--prefetch-queue nil
  "Queue of (TITLE . REVID) pairs pending prefetch.")

;;;; Unattended failures

(defvar wikipedia-failure-functions)

(defvar wikipedia--unattended nil
  "Non-nil while running work that the auto-update timer started.
Asynchronous work started meanwhile records this, so that its later
failure is reported through `wikipedia-failure-functions'.")

(defvar wikipedia--unattended-reported (make-hash-table :test 'equal)
  "Unattended failures already reported, mapping (JOB . ITEM) to the reason.")

(defvar wikipedia--prefetch-unattended (make-hash-table :test 'equal)
  "Cache keys of prefetches that the auto-update timer started.")

(defun wikipedia--report-unattended-failure (job item text)
  "Run `wikipedia-failure-functions' for JOB failing on ITEM with TEXT.
A failure is reported once for as long as ITEM keeps failing for the same
reason: the timer retries every few minutes.  TEXT is the full message;
ITEM names what failed, such as a page and revision."
  (let ((key (cons job item)))
    (unless (equal (gethash key wikipedia--unattended-reported) text)
      (puthash key text wikipedia--unattended-reported)
      (with-demoted-errors "wikipedia-failure-functions: %S"
        (run-hook-with-args 'wikipedia-failure-functions job (list 'error text))))))

(defun wikipedia--unattended-settled (job item)
  "Forget the reported failure of JOB on ITEM, which has now succeeded."
  (remhash (cons job item) wikipedia--unattended-reported))

(defun wikipedia--prefetch-finished (site title revid failure)
  "Record how the prefetch of REVID of TITLE on SITE ended.
FAILURE is nil on success, or the reason it failed.  Only a prefetch the
auto-update timer started is reported."
  (let ((key (wikipedia--cache-key site revid))
        (item (format "%s revision %d" title revid)))
    (when (gethash key wikipedia--prefetch-unattended)
      (remhash key wikipedia--prefetch-unattended)
      (if failure
          (wikipedia--report-unattended-failure
           'wikipedia-auto-update-prefetch item
           (format "prefetching %s failed: %s" item failure))
        (wikipedia--unattended-settled 'wikipedia-auto-update-prefetch item)))))

(defvar wikipedia--prefetch-max-concurrent 2
  "Maximum number of concurrent prefetch requests.
Kept conservative to avoid triggering MediaWiki API rate limits.")

(defun wikipedia--prefetch-watchlist-diffs (entries)
  "Prefetch revision content for all watchlist ENTRIES asynchronously.
This fetches in the background without blocking Emacs, throttled to
`wikipedia--prefetch-max-concurrent' concurrent requests.  When
`wikipedia--unattended' is non-nil, a failed fetch is reported."
  (setq wikipedia--prefetch-queue nil)
  (let ((site (wp--canonical-site)))
    (dolist (entry entries)
      (let ((title (alist-get 'title entry))
            (revid (alist-get 'revid entry))
            (old-revid (alist-get 'old_revid entry)))
        (when (and title revid old-revid)
          (dolist (id (list old-revid revid))
            (unless (wikipedia--cached-or-in-flight-p site id)
              (when wikipedia--unattended
                (puthash (wikipedia--cache-key site id) t
                         wikipedia--prefetch-unattended))
              (push (cons title id) wikipedia--prefetch-queue)))))))
  (setq wikipedia--prefetch-queue (nreverse wikipedia--prefetch-queue))
  (wikipedia--prefetch-drain-queue))

(defun wikipedia--cached-or-in-flight-p (site revid)
  "Return non-nil if REVID on SITE is cached or currently being fetched."
  (let ((key (wikipedia--cache-key site revid)))
    (or (gethash key wikipedia--revision-cache)
        (gethash key wikipedia--prefetch-in-flight))))

(defun wikipedia--prefetch-drain-queue ()
  "Start prefetch requests up to the concurrency limit."
  (while (and wikipedia--prefetch-queue
              (< (hash-table-count wikipedia--prefetch-in-flight)
                 wikipedia--prefetch-max-concurrent))
    (let* ((item (pop wikipedia--prefetch-queue))
           (title (car item))
           (revid (cdr item)))
      (wikipedia--fetch-revision-async
       title revid
       (lambda (_) (wikipedia--prefetch-drain-queue))))))

(provide 'wikipedia-cache)

;;; wikipedia-cache.el ends here
