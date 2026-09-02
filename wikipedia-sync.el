;;; wikipedia-sync.el --- Sync Wikipedia pages to local database -*- lexical-binding: t -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; Synchronize watched Wikipedia pages to local SQLite storage.  Every
;; database row written here is scoped to the canonical identifier of
;; the active site (see `wp--canonical-site'), so the same title on two
;; wikis never shares a record.

;;; Code:

(require 'wikipedia-db)
(require 'wikipedia-adapter)
(require 'wikipedia-common)

(defgroup wikipedia-sync nil
  "Synchronization settings for Wikipedia local mirror."
  :group 'wikipedia)

(defcustom wikipedia-sync-revision-limit 20
  "Maximum number of revisions to sync per page."
  :type 'integer
  :group 'wikipedia-sync)

(defcustom wikipedia-sync-fetch-content t
  "Whether to fetch full content for revisions during sync."
  :type 'boolean
  :group 'wikipedia-sync)

;;;###autoload
(defun wikipedia-sync-page (title)
  "Sync page TITLE from the active site to the local database.
Signals an error when any part of the sync fails, in which case the
page's last-synced time is left unchanged."
  (interactive (list (wikipedia--read-page-title)))
  (wp--ensure-logged-in)
  (let* ((site (wp--canonical-site))
         (page-id (wikipedia-db-insert-page title site)))
    (message "Syncing %s..." title)
    (let ((revisions (wp--get-page-history title wikipedia-sync-revision-limit)))
      (wikipedia-sync--store-revisions page-id title revisions)
      (wikipedia-db-update-page-synced page-id)
      (message "Synced %s (%s): %d revisions" title site (length revisions)))))

(defun wikipedia-sync--store-revisions (page-id title revisions)
  "Store REVISIONS for PAGE-ID (TITLE) in database.
Errors while fetching content propagate to the caller so that a
partially synced page is not reported as synced."
  (dolist (rev revisions)
    (let* ((revid (alist-get 'revid rev))
           (parentid (alist-get 'parentid rev))
           (user (alist-get 'user rev))
           (timestamp (alist-get 'timestamp rev))
           (comment (alist-get 'comment rev))
           (size (alist-get 'size rev))
           (rev-row-id (wikipedia-db-insert-revision
                        page-id revid parentid user timestamp comment size)))
      ;; Only fetch content for the latest revision to save bandwidth
      (when (and wikipedia-sync-fetch-content
                 (eql revid (alist-get 'revid (car revisions)))
                 (not (wikipedia-db-has-content-p rev-row-id)))
        (wikipedia-sync--fetch-content title revid rev-row-id)))))

(defun wikipedia-sync--fetch-content (title revid rev-row-id)
  "Fetch content for TITLE at REVID and store with REV-ROW-ID.
Signals an error when the wiki returns no content for the revision."
  (let ((content (wp--get-revision-content title revid)))
    (unless content
      (error "No content returned for %s revision %d" title revid))
    (wikipedia-db-insert-content rev-row-id content)))

(defun wikipedia-sync--sync-titles (titles operation)
  "Sync each page in TITLES, reporting progress as OPERATION.
Returns the list of titles that failed to sync."
  (message "%s %d pages..." operation (length titles))
  (let ((failed nil))
    (dolist (title titles)
      (condition-case err
          (wikipedia-sync-page title)
        (error
         (push title failed)
         (message "Failed to sync %s: %s" title (error-message-string err))))
      ;; Pause between pages to stay well under the MediaWiki API rate
      ;; limit of ~200 req/s for authenticated users.  Each sync page
      ;; fires multiple API calls (history + content), so 0.5 s keeps
      ;; bursts modest without noticeably slowing a typical sync.
      (sleep-for 0.5))
    (nreverse failed)))

;;;###autoload
(defun wikipedia-sync-watchlist ()
  "Sync every page on the active site's watchlist to the local database.
The complete watched set is fetched (with continuation, so it is not
capped or limited to recent edits) and the database's watched flags
are reconciled against it: pages no longer watched are unmarked."
  (interactive)
  (wp--ensure-logged-in)
  (message "Fetching watchlist...")
  (let* ((site (wp--canonical-site))
         (titles (wp--get-watchlist-titles))
         (changes (wikipedia-db-reconcile-watched titles site)))
    (message "Watchlist for %s: %d pages (%d newly watched, %d unwatched)"
             site (length titles) (car changes) (cdr changes))
    (let ((failed (wikipedia-sync--sync-titles titles "Syncing")))
      (if failed
          (message "Sync complete with %d failures: %s"
                   (length failed) (string-join failed ", "))
        (message "Sync complete!")))))

;;;###autoload
(defun wikipedia-sync-update ()
  "Update all pages marked watched for the active site in the database."
  (interactive)
  (wp--ensure-logged-in)
  (let ((watched (wikipedia-db-get-watched-pages (wp--canonical-site))))
    (if (null watched)
        (message "No watched pages in database. Run M-x wikipedia-sync-watchlist first.")
      (let* ((titles (mapcar #'cadr watched))
             (failed (wikipedia-sync--sync-titles titles "Updating")))
        (if failed
            (message "Update complete with %d failures" (length failed))
          (message "Update complete!"))))))

(provide 'wikipedia-sync)

;;; wikipedia-sync.el ends here
