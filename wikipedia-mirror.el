;;; wikipedia-mirror.el --- Browse local Wikipedia mirror -*- lexical-binding: t -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; Browse locally stored Wikipedia pages and revisions.  The mirror
;; lists pages from every site in the database; each row carries its
;; site, and every operation on a row is scoped to that site.

;;; Code:

(require 'wikipedia-db)
(require 'tabulated-list)

(declare-function wp--ensure-logged-in "wikipedia-adapter")
(declare-function wp--open-page-buffer "wikipedia-adapter")
(declare-function wp--active-site "wikipedia-adapter")
(declare-function wp--canonical-site "wikipedia-adapter")
(declare-function wp--site-name-for-canonical "wikipedia-adapter")
(declare-function wp--login "wikipedia-adapter")

(defvar wikipedia-mirror-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'wikipedia-mirror-open-page)
    (define-key map "o" #'wikipedia-mirror-open-page)
    (define-key map "h" #'wikipedia-mirror-show-history)
    (define-key map "s" #'wikipedia-mirror-sync-page)
    (define-key map "S" #'wikipedia-mirror-sync-all)
    (define-key map "g" #'wikipedia-mirror-refresh)
    (define-key map "q" #'quit-window)
    map)
  "Keymap for `wikipedia-mirror-mode'.")

(define-derived-mode wikipedia-mirror-mode tabulated-list-mode "WP-Mirror"
  "Major mode for browsing local Wikipedia mirror.
\\{wikipedia-mirror-mode-map}"
  (setq tabulated-list-format
        [("Title" 40 t)
         ("Site" 18 t)
         ("Revisions" 10 t)
         ("Last Synced" 20 t)
         ("Watched" 8 t)])
  (setq tabulated-list-sort-key '("Title"))
  (tabulated-list-init-header))

;;;###autoload
(defun wikipedia-mirror ()
  "Browse the local Wikipedia mirror."
  (interactive)
  (let ((buf (get-buffer-create "*Wikipedia Mirror*")))
    (with-current-buffer buf
      (wikipedia-mirror-mode)
      (wikipedia-mirror-refresh))
    (pop-to-buffer buf)))

(defun wikipedia-mirror-refresh ()
  "Refresh the mirror page list."
  (interactive)
  (let ((db (wikipedia-db--ensure-connection)))
    (let ((pages (sqlite-select db "
      SELECT p.id, p.title, p.site, p.last_synced, p.watched,
             (SELECT COUNT(*) FROM revisions WHERE page_id = p.id) as rev_count
      FROM pages p ORDER BY p.site, p.title")))
      (setq tabulated-list-entries
            (mapcar #'wikipedia-mirror--format-entry pages))
      (tabulated-list-print t))))

(defun wikipedia-mirror--format-entry (row)
  "Format ROW as a tabulated list entry.
ROW columns: id, title, site, last_synced, watched, rev_count.  The
entry ID is (PAGE-ID TITLE SITE) so that commands on the row know
which site the page belongs to."
  (pcase-let ((`(,id ,title ,site ,last-synced ,watched ,rev-count) row))
    (list (list id title site)
          (vector
           title
           site
           (number-to-string (or rev-count 0))
           (if last-synced
               (format-time-string "%Y-%m-%d %H:%M" last-synced)
             "Never")
           (if (eql watched 1) "Yes" "No")))))

(defun wikipedia-mirror--page-at-point ()
  "Return (PAGE-ID TITLE SITE) for the row at point, or nil."
  (tabulated-list-get-id))

(defun wikipedia-mirror--ensure-site (site)
  "Make SITE the active wiki session, logging in to it if needed.
SITE is a canonical identifier such as \"en.wikipedia.org\"."
  (unless (and (wp--active-site)
               (equal (wp--canonical-site) site))
    (let ((name (wp--site-name-for-canonical site)))
      (unless name
        (user-error "No entry in `mediawiki-site-alist' for %s" site))
      (wp--login name))))

(defun wikipedia-mirror-open-page ()
  "Open the page at point for editing online, on the page's own site."
  (interactive)
  (pcase-let ((`(,_id ,title ,site) (wikipedia-mirror--page-at-point)))
    (when title
      (wikipedia-mirror--ensure-site site)
      (wp--open-page-buffer title))))

(defun wikipedia-mirror-show-history ()
  "Show local history for page at point."
  (interactive)
  (pcase-let ((`(,_id ,title ,site) (wikipedia-mirror--page-at-point)))
    (when title
      (wikipedia-mirror-history title site))))

(declare-function wikipedia-sync-page "wikipedia-sync")
(defun wikipedia-mirror-sync-page ()
  "Sync the page at point from the page's own site."
  (interactive)
  (pcase-let ((`(,_id ,title ,site) (wikipedia-mirror--page-at-point)))
    (when title
      (require 'wikipedia-sync)
      (wikipedia-mirror--ensure-site site)
      (wikipedia-sync-page title)
      (wikipedia-mirror-refresh))))

(declare-function wikipedia-sync-update "wikipedia-sync")
(defun wikipedia-mirror-sync-all ()
  "Sync all pages marked watched for the active site."
  (interactive)
  (require 'wikipedia-sync)
  (wikipedia-sync-update)
  (wikipedia-mirror-refresh))

;;; Local history browser

(defvar wikipedia-mirror-history-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'wikipedia-mirror-history-view)
    (define-key map "v" #'wikipedia-mirror-history-view)
    (define-key map "d" #'wikipedia-mirror-history-diff)
    (define-key map "g" #'wikipedia-mirror-history-refresh)
    (define-key map "q" #'quit-window)
    map)
  "Keymap for `wikipedia-mirror-history-mode'.")

(defvar-local wikipedia-mirror-history--page-id nil
  "Page ID for current history buffer.")

(defvar-local wikipedia-mirror-history--page-title nil
  "Page title for current history buffer.")

(defvar-local wikipedia-mirror-history--site nil
  "Canonical site of the page in the current history buffer.")

(define-derived-mode wikipedia-mirror-history-mode tabulated-list-mode "WP-LocalHist"
  "Major mode for browsing local revision history.
\\{wikipedia-mirror-history-mode-map}"
  (setq tabulated-list-format
        [("Rev ID" 12 t)
         ("Date" 20 t)
         ("User" 20 t)
         ("Size" 8 t)
         ("Comment" 0 nil)])
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header))

(defun wikipedia-mirror-history (title site)
  "Show local history for TITLE on SITE.
SITE is a canonical identifier such as \"en.wikipedia.org\"."
  (let* ((page (wikipedia-db-get-page title site))
         (page-id (car page)))
    (unless page-id
      (user-error "Page '%s' (%s) not in local database" title site))
    (let ((buf (get-buffer-create
                (format "*WP Local History: %s (%s)*" title site))))
      (with-current-buffer buf
        (wikipedia-mirror-history-mode)
        (setq wikipedia-mirror-history--page-id page-id)
        (setq wikipedia-mirror-history--page-title title)
        (setq wikipedia-mirror-history--site site)
        (wikipedia-mirror-history-refresh))
      (pop-to-buffer buf))))

(defun wikipedia-mirror-history-refresh ()
  "Refresh the local history list."
  (interactive)
  (let ((revisions (wikipedia-db-get-revisions wikipedia-mirror-history--page-id 100)))
    (setq tabulated-list-entries
          (mapcar #'wikipedia-mirror-history--format-entry revisions))
    (tabulated-list-print t)))

(defun wikipedia-mirror-history--format-entry (row)
  "Format revision ROW as a tabulated list entry.
ROW columns from `wikipedia-db-get-revisions':
id, revid, parentid, user, timestamp, comment, size."
  (pcase-let ((`(,row-id ,revid ,_parentid ,user ,timestamp ,comment ,size) row))
    (list row-id
          (vector
           (number-to-string revid)
           (or timestamp "")
           (or user "")
           (if size (number-to-string size) "")
           (or comment "")))))

(defun wikipedia-mirror-history--row-id-at-point ()
  "Get revision row ID at point."
  (tabulated-list-get-id))

(defun wikipedia-mirror-history--revid-at-point ()
  "Get revision ID at point."
  (let ((entry (tabulated-list-get-entry)))
    (when entry
      (string-to-number (aref entry 0)))))

(declare-function wikipedia--display-revision-buffer "wikipedia-common")

(defun wikipedia-mirror-history-view ()
  "View content of revision at point."
  (interactive)
  (let* ((row-id (wikipedia-mirror-history--row-id-at-point))
         (revid (wikipedia-mirror-history--revid-at-point))
         (content (wikipedia-db-get-content row-id)))
    (unless content
      (user-error "No content stored for revision %d" revid))
    (wikipedia--display-revision-buffer
     wikipedia-mirror-history--page-title revid content)))

(declare-function wikipedia--show-diff-contents "wikipedia-diff")

(defun wikipedia-mirror-history-diff ()
  "Show diff between revision at point and its parent."
  (interactive)
  (let* ((row-id (wikipedia-mirror-history--row-id-at-point))
         (revid (wikipedia-mirror-history--revid-at-point))
         (page-id wikipedia-mirror-history--page-id)
         (new-content (wikipedia-db-get-content row-id)))
    (unless new-content
      (user-error "No content stored for revision %d" revid))
    ;; rev-data columns from `wikipedia-db-get-revision-by-revid':
    ;; id, page_id, revid, parentid, user, timestamp, comment, size, title
    (pcase-let ((`(,_id ,_page-id ,_revid ,parentid . ,_)
                 (wikipedia-db-get-revision-by-revid revid page-id)))
      (unless parentid
        (user-error "This is the first revision (no parent)"))
      (pcase-let ((`(,parent-row-id . ,_)
                   (wikipedia-db-get-revision-by-revid parentid page-id)))
        (let ((old-content (wikipedia-db-get-content parent-row-id)))
          (unless old-content
            (user-error "No content stored for parent revision %d" parentid))
          (require 'wikipedia-diff)
          (wikipedia--show-diff-contents old-content new-content parentid revid
                                         wikipedia-mirror-history--page-title))))))

(provide 'wikipedia-mirror)

;;; wikipedia-mirror.el ends here
