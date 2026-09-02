;;; wikipedia-db.el --- SQLite storage for Wikipedia pages -*- lexical-binding: t -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; Local SQLite database for storing Wikipedia pages and revisions.
;;
;; Pages are identified by (TITLE, SITE), where SITE is the canonical
;; site identifier from `wp--canonical-site' (e.g. "en.wikipedia.org").
;; Every page-level operation takes SITE explicitly: revision IDs and
;; titles are only unique within one wiki, so nothing here guesses a
;; site on the caller's behalf.

;;; Code:

(require 'seq)
(require 'sqlite)

(defgroup wikipedia-db nil
  "Local database settings for Wikipedia."
  :group 'wikipedia)

(defcustom wikipedia-db-file
  (expand-file-name "wikipedia.db" user-emacs-directory)
  "Path to the SQLite database file."
  :type 'file
  :group 'wikipedia-db)

(defvar wikipedia-db--connection nil
  "Active database connection.")

(defun wikipedia-db--ensure-connection ()
  "Ensure database connection is open, creating schema if needed."
  (unless (and wikipedia-db--connection
               (sqlitep wikipedia-db--connection))
    (setq wikipedia-db--connection (sqlite-open wikipedia-db-file))
    (wikipedia-db--init-schema))
  wikipedia-db--connection)

(defun wikipedia-db--init-schema ()
  "Initialize database schema."
  (let ((db wikipedia-db--connection))
    (sqlite-execute db "
      CREATE TABLE IF NOT EXISTS pages (
        id INTEGER PRIMARY KEY,
        title TEXT NOT NULL,
        site TEXT NOT NULL DEFAULT 'en.wikipedia.org',
        last_synced INTEGER, -- epoch seconds (via time-convert)
        watched INTEGER DEFAULT 0,
        UNIQUE(title, site)
      )")
    (sqlite-execute db "
      CREATE TABLE IF NOT EXISTS revisions (
        id INTEGER PRIMARY KEY,
        page_id INTEGER NOT NULL,
        revid INTEGER NOT NULL,
        parentid INTEGER,
        user TEXT,
        timestamp TEXT,
        comment TEXT,
        size INTEGER,
        FOREIGN KEY (page_id) REFERENCES pages(id),
        UNIQUE (page_id, revid)
      )")
    (sqlite-execute db "
      CREATE TABLE IF NOT EXISTS content (
        revision_id INTEGER PRIMARY KEY,
        content TEXT,
        FOREIGN KEY (revision_id) REFERENCES revisions(id)
      )")
    ;; AI review scores: 0.0 = trivial/no review needed,
    ;; 1.0 = highly significant/definitely review.  See
    ;; `wikipedia-ai-review-system-prompt' for the scoring criteria.
    (sqlite-execute db "
      CREATE TABLE IF NOT EXISTS ai_scores (
        page_id INTEGER PRIMARY KEY,
        score REAL NOT NULL, -- 0.0 (trivial) to 1.0 (needs review)
        reason TEXT DEFAULT '',
        old_revid INTEGER,
        revid INTEGER,
        scored_at INTEGER, -- epoch seconds
        FOREIGN KEY (page_id) REFERENCES pages(id)
      )")
    (sqlite-execute db "CREATE INDEX IF NOT EXISTS idx_pages_title ON pages(title)")
    (sqlite-execute db "CREATE INDEX IF NOT EXISTS idx_revisions_page ON revisions(page_id)")
    (sqlite-execute db "CREATE INDEX IF NOT EXISTS idx_revisions_revid ON revisions(revid)")))

(defun wikipedia-db-close ()
  "Close the database connection."
  (interactive)
  (when (and wikipedia-db--connection
             (sqlitep wikipedia-db--connection))
    (sqlite-close wikipedia-db--connection)
    (setq wikipedia-db--connection nil)))

(defun wikipedia-db--check-site (site)
  "Signal an error unless SITE is a non-empty canonical site string."
  (unless (and (stringp site) (not (string-empty-p site)))
    (error "Database operation requires a site, got %S" site)))

(defun wikipedia-db-get-page (title site)
  "Get page record for TITLE from SITE.
Returns a list (ID TITLE SITE LAST_SYNCED WATCHED) or nil."
  (wikipedia-db--check-site site)
  (let ((db (wikipedia-db--ensure-connection)))
    (car (sqlite-select db
                        "SELECT id, title, site, last_synced, watched FROM pages WHERE title = ? AND site = ?"
                        (list title site)))))

(defun wikipedia-db-insert-page (title site)
  "Insert or get page record for TITLE from SITE.  Return page id."
  (wikipedia-db--check-site site)
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-execute db
                    "INSERT OR IGNORE INTO pages (title, site) VALUES (?, ?)"
                    (list title site))
    (caar (sqlite-select db
                         "SELECT id FROM pages WHERE title = ? AND site = ?"
                         (list title site)))))

(defun wikipedia-db-update-page-synced (page-id)
  "Update last_synced timestamp for PAGE-ID."
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-execute db
                    "UPDATE pages SET last_synced = ? WHERE id = ?"
                    (list (time-convert nil 'integer) page-id))))

(defun wikipedia-db-set-watched (title watched site)
  "Set WATCHED status for page TITLE from SITE."
  (let ((db (wikipedia-db--ensure-connection)))
    (wikipedia-db-insert-page title site)
    (sqlite-execute db
                    "UPDATE pages SET watched = ? WHERE title = ? AND site = ?"
                    (list (if watched 1 0) title site))))

(defun wikipedia-db-reconcile-watched (titles site)
  "Make TITLES exactly the set of watched pages for SITE.
Pages in TITLES are inserted if missing and marked watched; every
other page stored for SITE is marked unwatched.  Returns a cons
\(ADDED . REMOVED) with the number of pages newly marked watched and
the number newly marked unwatched."
  (wikipedia-db--check-site site)
  (let* ((db (wikipedia-db--ensure-connection))
         (before (mapcar #'cadr (wikipedia-db-get-watched-pages site)))
         (added (seq-count (lambda (title) (not (member title before))) titles))
         (removed (seq-count (lambda (title) (not (member title titles))) before)))
    (sqlite-execute db "UPDATE pages SET watched = 0 WHERE site = ?" (list site))
    (dolist (title titles)
      (wikipedia-db-set-watched title t site))
    (cons added removed)))

(defun wikipedia-db-get-watched-pages (site)
  "Get all watched pages from SITE.
Returns rows of (ID TITLE LAST_SYNCED)."
  (wikipedia-db--check-site site)
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-select db
                   "SELECT id, title, last_synced FROM pages WHERE watched = 1 AND site = ?"
                   (list site))))

(defun wikipedia-db-insert-revision (page-id revid &optional parentid user timestamp comment size)
  "Insert revision for PAGE-ID.  Return revision row id."
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-execute db
                    "INSERT OR IGNORE INTO revisions (page_id, revid, parentid, user, timestamp, comment, size)
                     VALUES (?, ?, ?, ?, ?, ?, ?)"
                    (list page-id revid parentid user timestamp comment size))
    (caar (sqlite-select db
                         "SELECT id FROM revisions WHERE page_id = ? AND revid = ?"
                         (list page-id revid)))))

(defun wikipedia-db-get-revisions (page-id &optional limit)
  "Get revisions for PAGE-ID, optionally limited to LIMIT entries.
Returns rows of (ID REVID PARENTID USER TIMESTAMP COMMENT SIZE),
newest first."
  (let ((db (wikipedia-db--ensure-connection))
        (limit (or limit 50)))
    (sqlite-select db
                   "SELECT id, revid, parentid, user, timestamp, comment, size
                    FROM revisions WHERE page_id = ? ORDER BY revid DESC LIMIT ?"
                   (list page-id limit))))

(defun wikipedia-db-get-revision-by-revid (revid page-id)
  "Get the revision record for REVID belonging to PAGE-ID.
Revision IDs are only unique within one wiki, so PAGE-ID is required
to select the right row.  Returns (ID PAGE_ID REVID PARENTID USER
TIMESTAMP COMMENT SIZE TITLE) or nil."
  (unless page-id
    (error "Revision lookup requires a page ID"))
  (let ((db (wikipedia-db--ensure-connection)))
    (car (sqlite-select db
                        "SELECT r.id, r.page_id, r.revid, r.parentid, r.user, r.timestamp, r.comment, r.size, p.title
                         FROM revisions r JOIN pages p ON r.page_id = p.id
                         WHERE r.revid = ? AND r.page_id = ?"
                        (list revid page-id)))))

(defun wikipedia-db-insert-content (revision-id content)
  "Insert CONTENT for REVISION-ID.
CONTENT must be a string or nil."
  (when (and revision-id (stringp content))
    (let ((db (wikipedia-db--ensure-connection)))
      (sqlite-execute db
                      "INSERT OR REPLACE INTO content (revision_id, content) VALUES (?, ?)"
                      (list revision-id content)))))

(defun wikipedia-db-get-content (revision-id)
  "Get content for REVISION-ID."
  (let ((db (wikipedia-db--ensure-connection)))
    (caar (sqlite-select db
                         "SELECT content FROM content WHERE revision_id = ?"
                         (list revision-id)))))

(defun wikipedia-db-has-content-p (revision-id)
  "Check if content exists for REVISION-ID."
  (let ((db (wikipedia-db--ensure-connection)))
    (caar (sqlite-select db
                         "SELECT 1 FROM content WHERE revision_id = ?"
                         (list revision-id)))))

(defun wikipedia-db-get-latest-revision (page-id)
  "Get the latest revision for PAGE-ID.
Returns (ID REVID PARENTID USER TIMESTAMP COMMENT SIZE) or nil."
  (let ((db (wikipedia-db--ensure-connection)))
    (car (sqlite-select db
                        "SELECT id, revid, parentid, user, timestamp, comment, size
                         FROM revisions WHERE page_id = ? ORDER BY revid DESC LIMIT 1"
                        (list page-id)))))

(defun wikipedia-db-stats ()
  "Return database statistics."
  (interactive)
  (let ((db (wikipedia-db--ensure-connection)))
    (let ((pages (caar (sqlite-select db "SELECT COUNT(*) FROM pages")))
          (watched (caar (sqlite-select db "SELECT COUNT(*) FROM pages WHERE watched = 1")))
          (revisions (caar (sqlite-select db "SELECT COUNT(*) FROM revisions")))
          (content (caar (sqlite-select db "SELECT COUNT(*) FROM content"))))
      (message "Wikipedia DB: %d pages (%d watched), %d revisions, %d with content"
               pages watched revisions content)
      (list :pages pages :watched watched :revisions revisions :content content))))

;;;; AI review scores

(defun wikipedia-db-set-ai-score (title site score reason &optional old-revid revid)
  "Store AI review SCORE and REASON for page TITLE on SITE.
OLD-REVID and REVID record the revision range that was scored."
  (let* ((db (wikipedia-db--ensure-connection))
         (page-id (wikipedia-db-insert-page title site)))
    (sqlite-execute db
                    "INSERT OR REPLACE INTO ai_scores
                     (page_id, score, reason, old_revid, revid, scored_at)
                     VALUES (?, ?, ?, ?, ?, ?)"
                    (list page-id score reason old-revid revid
                          (time-convert nil 'integer)))))

(defun wikipedia-db-get-ai-scores (site)
  "Get all AI review scores for SITE.
Returns a list of (TITLE SCORE REASON OLD_REVID REVID) lists."
  (wikipedia-db--check-site site)
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-select db
                   "SELECT p.title, a.score, a.reason, a.old_revid, a.revid
                    FROM ai_scores a
                    JOIN pages p ON a.page_id = p.id
                    WHERE p.site = ?"
                   (list site))))

(defun wikipedia-db-clear-ai-scores (site)
  "Clear all AI review scores for SITE."
  (wikipedia-db--check-site site)
  (let ((db (wikipedia-db--ensure-connection)))
    (sqlite-execute db
                    "DELETE FROM ai_scores WHERE page_id IN
                     (SELECT id FROM pages WHERE site = ?)"
                    (list site))))

(provide 'wikipedia-db)

;;; wikipedia-db.el ends here
