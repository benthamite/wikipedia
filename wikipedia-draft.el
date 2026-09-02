;;; wikipedia-draft.el --- Per-page local drafts for wikipedia.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; This module provides a per-page local draft system for wikipedia.el.
;; Each draft is stored as a separate .wiki file in a per-site
;; subdirectory of a dedicated directory, keyed by page title.  Drafts
;; can be saved, opened, and deleted via interactive commands.
;;
;; Layout: `wikipedia-draft-directory'/SITE/TITLE.wiki, where SITE is
;; the canonical site identifier (e.g. "en.wikipedia.org") and TITLE is
;; the encoded page title.  Drafts written by earlier versions directly
;; under `wikipedia-draft-directory' are moved into the active site's
;; subdirectory the first time drafts are accessed with a session open.

;;; Code:

(require 'seq)
(require 'wikipedia-adapter)

(defcustom wikipedia-draft-directory
  (expand-file-name "wikipedia-drafts" user-emacs-directory)
  "Directory where local Wikipedia drafts are stored.
Each draft is saved as a .wiki file named after the page title inside
a subdirectory named after the page's site."
  :type 'directory
  :group 'wikipedia)

;;;###autoload
(defun wikipedia-draft-save ()
  "Save the current editing buffer as a local draft.
The draft is stored under `wikipedia-draft-directory' in the active
site's subdirectory as a .wiki file named after the page title."
  (interactive)
  (let ((title (wikipedia-draft--require-title))
        (site (wikipedia-draft--site)))
    (wikipedia-draft--write title site (buffer-substring-no-properties
                                        (point-min) (point-max)))
    (message "Draft saved for \"%s\" (%s)" title site)))

;;;###autoload
(defun wikipedia-draft-open ()
  "Open a previously saved draft for editing.
Prompts for a draft to open from the list of saved drafts."
  (interactive)
  (pcase-let ((`(,site . ,title)
               (wikipedia-draft--read-draft "Open draft: " (wikipedia-draft--list))))
    (wikipedia-draft--open-file title site)))

;;;###autoload
(defun wikipedia-draft-delete ()
  "Delete a previously saved draft.
Prompts for a draft to delete from the list of saved drafts."
  (interactive)
  (pcase-let ((`(,site . ,title)
               (wikipedia-draft--read-draft "Delete draft: " (wikipedia-draft--list))))
    (wikipedia-draft--delete-file title site)))

(defun wikipedia-draft--require-title ()
  "Return the page title for the current buffer.
Signal an error if no page title is set."
  (or (wp--current-page-title)
      (error "No page title set in this buffer")))

(defun wikipedia-draft--site ()
  "Return the canonical site for the active session.
Legacy drafts stored directly under `wikipedia-draft-directory' are
filed under this site before it is returned."
  (let ((site (wp--canonical-site)))
    (wikipedia-draft--migrate-legacy site)
    site))

(defun wikipedia-draft--read-draft (prompt drafts)
  "Read a draft using PROMPT from DRAFTS, a list of (SITE . TITLE).
Returns the chosen (SITE . TITLE).  Signal an error if DRAFTS is empty."
  (when (null drafts)
    (error "No drafts found in %s" wikipedia-draft-directory))
  (let* ((candidates (mapcar (lambda (draft)
                               (cons (wikipedia-draft--label draft) draft))
                             drafts))
         (choice (completing-read prompt candidates nil t)))
    (cdr (assoc choice candidates))))

(defun wikipedia-draft--label (draft)
  "Return the completion label for DRAFT, a (SITE . TITLE) pair."
  (format "%s (%s)" (cdr draft) (car draft)))

(defun wikipedia-draft--write (title site content)
  "Write CONTENT to the draft file for TITLE on SITE."
  (wikipedia-draft--ensure-directory site)
  (let ((file (wikipedia-draft--file-for-title title site))
        (coding-system-for-write 'utf-8))
    (with-temp-file file
      (insert content))))

(defun wikipedia-draft--ensure-directory (site)
  "Create the draft directory for SITE if it does not exist."
  (make-directory (wikipedia-draft--site-directory site) t))

(defun wikipedia-draft--site-directory (site)
  "Return the directory holding drafts for SITE."
  (expand-file-name site wikipedia-draft-directory))

(defun wikipedia-draft--file-for-title (title site)
  "Return the draft file path for TITLE on SITE."
  (expand-file-name
   (concat (wikipedia-draft--encode-title title) ".wiki")
   (wikipedia-draft--site-directory site)))

(defun wikipedia-draft--encode-title (title)
  "Encode TITLE into a safe filename.
Characters not matching [a-zA-Z0-9 .-] are escaped as their UTF-8
byte representation: each byte becomes _XX (2 hex digits).  Since
underscore is not in the safe set, _XX sequences are unambiguous."
  (mapconcat
   (lambda (char)
     (if (string-match-p "[a-zA-Z0-9 .-]" (char-to-string char))
         (char-to-string char)
       (mapconcat (lambda (byte) (format "_%02X" byte))
                  (encode-coding-string (char-to-string char) 'utf-8)
                  "")))
   title ""))

(defun wikipedia-draft--decode-title (encoded)
  "Decode ENCODED filename back into a page title.
Reverses the encoding done by `wikipedia-draft--encode-title'.
Consecutive _XX sequences are collected and decoded as UTF-8 bytes."
  (let ((result "")
        (i 0)
        (len (length encoded)))
    (while (< i len)
      (if (and (= (aref encoded i) ?_)
               (<= (+ i 3) len)
               (string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'"
                               (substring encoded (1+ i) (+ i 3))))
          (let ((bytes nil))
            (while (and (< i len)
                        (= (aref encoded i) ?_)
                        (<= (+ i 3) len)
                        (string-match-p "\\`[0-9A-Fa-f][0-9A-Fa-f]\\'"
                                        (substring encoded (1+ i) (+ i 3))))
              (push (string-to-number (substring encoded (1+ i) (+ i 3)) 16)
                    bytes)
              (setq i (+ i 3)))
            (setq result
                  (concat result
                          (decode-coding-string
                           (apply #'unibyte-string (nreverse bytes))
                           'utf-8))))
        (setq result (concat result (char-to-string (aref encoded i))))
        (setq i (1+ i))))
    result))

(defun wikipedia-draft--list ()
  "Return a list of (SITE . TITLE) for every saved draft, across all sites.
Legacy drafts stored directly under `wikipedia-draft-directory' are
filed under the active site first; with no active session they cannot
be assigned a site, so an error asks for a login instead."
  (when (file-directory-p wikipedia-draft-directory)
    (when (wikipedia-draft--legacy-files)
      (let ((site (wp--active-site)))
        (unless site
          (user-error "Drafts in %s predate per-site storage; run `wikipedia-login' so they can be filed under a site"
                      wikipedia-draft-directory))
        (wikipedia-draft--migrate-legacy (wp--canonical-site site))))
    (mapcan (lambda (site)
              (mapcar (lambda (file)
                        (cons site (wikipedia-draft--decode-title
                                    (file-name-sans-extension file))))
                      (directory-files (wikipedia-draft--site-directory site)
                                       nil "\\.wiki\\'")))
            (wikipedia-draft--sites))))

(defun wikipedia-draft--sites ()
  "Return the site subdirectories present under `wikipedia-draft-directory'."
  (seq-filter (lambda (name)
                (file-directory-p (wikipedia-draft--site-directory name)))
              (directory-files wikipedia-draft-directory nil "\\`[^.]")))

(defun wikipedia-draft--legacy-files ()
  "Return draft files stored directly under `wikipedia-draft-directory'.
These predate per-site storage."
  (when (file-directory-p wikipedia-draft-directory)
    (directory-files wikipedia-draft-directory nil "\\.wiki\\'")))

(defun wikipedia-draft--migrate-legacy (site)
  "Move legacy drafts under `wikipedia-draft-directory' into SITE's directory.
A legacy draft whose title already has a draft for SITE is left in
place and reported, so nothing is overwritten."
  (let ((legacy (wikipedia-draft--legacy-files)))
    (when legacy
      (wikipedia-draft--ensure-directory site)
      (dolist (file legacy)
        (let ((old (expand-file-name file wikipedia-draft-directory))
              (new (expand-file-name file (wikipedia-draft--site-directory site))))
          (if (file-exists-p new)
              (message "Draft %s already exists for %s; leaving %s in place"
                       file site old)
            (rename-file old new))))
      (message "Filed %d legacy draft%s under %s"
               (length legacy) (if (= (length legacy) 1) "" "s") site))))

(declare-function wikipedia-edit-mode "wikipedia")
(defvar mediawiki-site)

(defun wikipedia-draft--open-file (title site)
  "Open the draft file for TITLE on SITE and set up the editing environment.
Activates the wiki editing mode, sets the page title, points the
buffer at the `mediawiki-site-alist' entry for SITE so that publishing
targets the right wiki, and enables `wikipedia-edit-mode'."
  (let ((file (wikipedia-draft--file-for-title title site))
        (site-name (wp--site-name-for-canonical site)))
    (unless (file-exists-p file)
      (error "Draft file not found for \"%s\" (%s)" title site))
    (unless site-name
      (user-error "No entry in `mediawiki-site-alist' for %s" site))
    (find-file file)
    (wp--activate-editing-mode)
    (wp--set-page-title title)
    (setq mediawiki-site site-name)
    (wikipedia-edit-mode 1)))

(defun wikipedia-draft--delete-file (title site)
  "Delete the draft file for TITLE on SITE after confirmation."
  (let ((file (wikipedia-draft--file-for-title title site)))
    (unless (file-exists-p file)
      (error "Draft file not found for \"%s\" (%s)" title site))
    (when (yes-or-no-p (format "Delete draft for \"%s\" (%s)?" title site))
      (delete-file file t)
      (message "Draft deleted for \"%s\" (%s)" title site))))

(provide 'wikipedia-draft)

;;; wikipedia-draft.el ends here
