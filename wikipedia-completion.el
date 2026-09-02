;;; wikipedia-completion.el --- Completion at point for wiki links -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; This module provides page-title completion backed by the MediaWiki
;; API.  The completion table serves both minibuffer prompts for page
;; titles and completion-at-point inside `[[...]]' links in
;; mediawiki-mode buffers.  Candidates combine a prefix search with a
;; title search, so both partially typed words and words appearing
;; anywhere in a title are matched.

;;; Code:

(require 'mm-url)
(require 'wikipedia-adapter)

(defcustom wikipedia-completion-limit 15
  "Maximum number of candidates to fetch from each API query.
Two queries are made per input (a prefix search and a title search),
so up to twice this many candidates may be offered."
  :type 'integer
  :group 'wikipedia)

(defvar wikipedia-completion--cache (make-hash-table :test #'equal)
  "Cache mapping input strings to (TIMESTAMP . TITLES) results.")

(defvar wikipedia-completion--cache-ttl 300
  "Seconds before a cached completion result expires.")

(defun wikipedia-completion--clear-cache ()
  "Clear the completion cache."
  (clrhash wikipedia-completion--cache))

(defun wikipedia-completion--fetch (input)
  "Return page titles relevant to INPUT, best matches first.
Two API queries are merged: a prefix search, which handles partially
typed words (\"Paul Ehr\"), and a full-text search restricted to
titles, which finds pages whose title contains the typed words in any
position (\"Ehrlich\" finds \"Paul R. Ehrlich\").  Prefix matches
come first, then search matches not already listed.  Results are
cached for `wikipedia-completion--cache-ttl' seconds."
  (when (and input (not (string-empty-p input)))
    (let ((cached (gethash input wikipedia-completion--cache)))
      (if (and cached
               (< (- (float-time) (car cached))
                  wikipedia-completion--cache-ttl))
          (cdr cached)
        (condition-case nil
            (progn
              (wp--ensure-logged-in)
              (let ((titles
                     (delete-dups
                      (append (wikipedia-completion--prefix-titles input)
                              (wikipedia-completion--search-titles input)))))
                (puthash input (cons (float-time) titles)
                         wikipedia-completion--cache)
                titles))
          (error nil))))))

(defun wikipedia-completion--prefix-titles (input)
  "Return titles from a prefix search for INPUT, in API ranking order."
  (wikipedia-completion--generator-titles
   (list (cons "generator" "prefixsearch")
         (cons "gpssearch" input)
         (cons "gpslimit" (number-to-string wikipedia-completion-limit)))))

(defun wikipedia-completion--search-titles (input)
  "Return titles from a title-restricted search for INPUT, in ranking order.
Each word of INPUT must begin a word of the title, in any position.
The search engine matches whole words only, so every word carries a
trailing wildcard; without it a partially typed word such as \"pau\"
matches nothing while \"paul\" does."
  (let ((words (split-string input "[[:space:]]+" t)))
    (when words
      (wikipedia-completion--generator-titles
       (list (cons "generator" "search")
             (cons "gsrsearch"
                   (mapconcat (lambda (w) (concat "intitle:" w "*")) words " "))
             (cons "gsrlimit" (number-to-string wikipedia-completion-limit)))))))

(defun wikipedia-completion--generator-titles (generator-params)
  "Run a query with GENERATOR-PARAMS and return display titles in rank order.
The API returns pages keyed by page ID in arbitrary order, each with an
`index' field giving the generator's ranking, so pages are sorted by
that field.  Titles are taken from displaytitle so that titles like
\"iPhone\" keep their intended capitalization.  Returns nil when the
query matches nothing, in which case the response carries no pages."
  (let* ((response (wp--api-call
                    "query"
                    (append generator-params
                            (list (cons "prop" "info")
                                  (cons "inprop" "displaytitle")))))
         (pages (mapcar #'cdr (alist-get 'pages (alist-get 'query response))))
         (ranked (sort pages
                       (lambda (a b)
                         (< (wikipedia-completion--rank a)
                            (wikipedia-completion--rank b))))))
    (mapcar #'wikipedia-completion--display-title ranked)))

(defun wikipedia-completion--rank (page)
  "Return the generator ranking of PAGE, or 0 when it carries none."
  (or (alist-get 'index page) 0))

(defun wikipedia-completion--display-title (page)
  "Extract the best title from PAGE, a page alist.
Prefer the displaytitle (which preserves intentional capitalization
like \"iPhone\"), falling back to the canonical title.  The
displaytitle is HTML: markup such as italics is stripped and
character entities such as \"&amp;\" are decoded, so that \"AT&T\" is
offered as such rather than as \"AT&amp;T\"."
  (let ((display (alist-get 'displaytitle page))
        (canonical (alist-get 'title page)))
    (if display
        (mm-url-decode-entities-string
         (replace-regexp-in-string "<[^>]+>" "" display))
      canonical)))

(defun wikipedia-completion--link-bounds ()
  "Return (BEG . END) of the link target if point is inside [[...]].
BEG is just after `[[' (or after `|' if in display text portion).
END is point.  Returns nil if point is not inside a wiki link."
  (save-excursion
    (let ((pos (point))
          (open nil))
      ;; Search backward for [[ that isn't closed before point.
      (when (re-search-backward "\\[\\[" (line-beginning-position 0) t)
        (setq open (+ (point) 2))
        (goto-char open)
        ;; Check that there's no ]] between the [[ and point.
        (unless (re-search-forward "\\]\\]" pos t)
          ;; If there's a pipe, we're in the display text — don't complete.
          (goto-char open)
          (if (re-search-forward "|" pos t)
              nil
            (cons open pos)))))))

;;;###autoload
(defun wikipedia-completion-at-point ()
  "Completion-at-point function for wiki link targets.
Returns completion data when point is inside `[[...]]'."
  (when-let* ((bounds (wikipedia-completion--link-bounds)))
    (let ((beg (car bounds))
          (end (cdr bounds)))
      (list beg end
            (wikipedia-completion--make-table)
            :exclusive t
            :company-prefix-length t))))

(defun wikipedia-completion--input (string)
  "Return the text to search for, given the STRING Emacs passed to the table.
Completion styles such as `orderless' call the table with only the
part of the input before the first completion boundary, which for this
table is the empty string, so STRING alone is not enough to know what
the user typed.  In the minibuffer the full input is the minibuffer
contents; in a buffer it is the link target being typed.  STRING is
used when neither applies."
  (cond
   ((minibufferp)
    (minibuffer-contents-no-properties))
   ((wikipedia-completion--link-bounds)
    (let ((bounds (wikipedia-completion--link-bounds)))
      (buffer-substring-no-properties (car bounds) (cdr bounds))))
   (t string)))

(defun wikipedia-completion--make-table ()
  "Return a completion table of page titles relevant to the user's input.
Unlike `completion-table-dynamic', the table does not narrow the API
results to those starting with the typed text: titles that contain the
typed words in any position (\"Ehrlich\" for \"Paul R. Ehrlich\") are
wanted too.  A candidate is kept only if it contains every typed word,
since the API's fuzzy matching also returns near misses such as
\"Erich Paulun\" for \"Ehrlich Paul\".  Matching is case-insensitive."
  (lambda (string pred action)
    (cond
     ((eq action 'metadata)
      '(metadata (category . wikipedia-page)))
     ((eq (car-safe action) 'boundaries)
      nil)
     (t
      (let* ((completion-ignore-case t)
             (input (wikipedia-completion--input string))
             (candidates (seq-filter
                          (lambda (title)
                            (and (wikipedia-completion--contains-words-p
                                  title input)
                                 (or (null pred) (funcall pred title))))
                          (wikipedia-completion--fetch input))))
        (cond
         ((eq action t) candidates)
         ((eq action 'lambda)
          (and (member-ignore-case string candidates) t))
         ((null action)
          (cond
           ((and (= (length candidates) 1)
                 (string-equal-ignore-case string (car candidates)))
            t)
           ((try-completion string candidates))
           (t string)))))))))

(defun wikipedia-completion--contains-words-p (title input)
  "Return non-nil if TITLE contains every whitespace-separated word of INPUT.
Comparison ignores case, and a word may match anywhere in TITLE, so a
partially typed final word still matches."
  (let ((case-fold-search t))
    (seq-every-p (lambda (word) (string-match-p (regexp-quote word) title))
                 (split-string input "[[:space:]]+" t))))

(provide 'wikipedia-completion)

;;; wikipedia-completion.el ends here
