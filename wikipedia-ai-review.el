;;; wikipedia-ai-review.el --- AI-powered watchlist review for wikipedia.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Pablo Stafforini

;;; Commentary:

;; This module uses AI to score watchlist changes by review priority.
;; Each watchlist group is assigned a score between 0.0 and 1.0 based
;; on how much the edit warrants manual review.  Scores are displayed
;; in the watchlist buffer and can be used to sort entries.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'wikipedia-ai)
(require 'wikipedia-cache)
(require 'wikipedia-common)
(require 'wikipedia-db)
(require 'wikipedia-diff)

(declare-function gptel-request "gptel-request")
(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel-use-tools)
(defvar gptel-use-context)
(defvar wikipedia-watchlist-mode-map)
(defvar wikipedia-watchlist--grouped-entries)
(defvar wikipedia-watchlist--scores)
(defvar wikipedia-watchlist--site)
(defvar wikipedia--prefetch-queue)

(declare-function wikipedia-watchlist--rebuild-list "wikipedia-watchlist")
(declare-function wikipedia-watchlist--maybe-sort-by-score "wikipedia-watchlist")

;;;; User options

(defcustom wikipedia-ai-review-system-prompt
  "You are a Wikipedia edit reviewer.  You will be shown a unified diff \
of changes to a Wikipedia article.  Citations have been stripped, so \
the diff shows only prose and structural markup.  Each diff line is \
one sentence.

If the same text appears as both removed and added at different \
positions, it was MOVED, not rewritten — score moves low unless the \
new location changes the meaning.

Rate the edit from 0.0 (trivial, no review needed) to 1.0 (highly \
significant, definitely review).

Respond with a JSON object containing two fields:
- \"score\": a float between 0.0 and 1.0
- \"reason\": a brief (one sentence) explanation of your assessment, \
with the edit(s) as the tacit subject (e.g. \"adds a new section\" not \
\"the edit adds a new section\")

Output ONLY the JSON object, with no surrounding text or markup fences."
  "System prompt for the AI watchlist review command."
  :type 'string
  :group 'wikipedia-ai)

(defcustom wikipedia-ai-review-prompt
  "Flag edits that add, remove, or rewrite sentences, change factual \
claims, or alter the article's structure.  Score low for section moves, \
heading-level changes, whitespace, and formatting-only edits."
  "User prompt describing which edits to flag during AI review.
This prompt tells the AI what kinds of edits you consider noteworthy."
  :type 'string
  :group 'wikipedia-ai)

(defcustom wikipedia-ai-review-auto nil
  "When non-nil, automatically score watchlist entries after refresh.
Runs `wikipedia-ai-review-watchlist' each time the watchlist is
refreshed, so entries are always scored without pressing \\`R'."
  :type 'boolean
  :group 'wikipedia-ai)

(defcustom wikipedia-ai-review-verbose nil
  "When non-nil, show per-entry progress messages during scoring.
Otherwise only the completion message is shown."
  :type 'boolean
  :group 'wikipedia-ai)

(defcustom wikipedia-ai-review-backend nil
  "The gptel backend name for AI review, e.g. \"Gemini\" or \"Claude\".
When nil, the backend is inferred from `wikipedia-ai-review-model',
falling back to `gptel-backend'."
  :type '(choice (const :tag "Infer from model or use gptel default" nil)
                 (string :tag "Backend name"))
  :group 'wikipedia-ai)

(defcustom wikipedia-ai-review-model nil
  "The gptel model for AI review.
When nil, defaults to `gptel-model'."
  :type '(choice (const :tag "Use gptel default" nil)
                 (symbol :tag "Model name"))
  :group 'wikipedia-ai)

;;;; Internal state

(defvar wikipedia-ai-review--queue nil
  "Queue of groups to process: list of (TITLE OLD-REVID REVID).")

(defvar wikipedia-ai-review--total 0
  "Total number of groups being reviewed.")

(defvar wikipedia-ai-review--scored 0
  "Number of groups scored so far in the current review.")

(defvar wikipedia-ai-review--processed 0
  "Number of groups processed so far in the current review.")

(defvar wikipedia-ai-review--skipped 0
  "Number of groups skipped so far in the current review.")

(defvar wikipedia-ai-review--failed 0
  "Number of groups whose LLM scoring failed in the current review.")

(defvar wikipedia-ai-review--active nil
  "Non-nil while a review cycle has queued or in-flight work.")

(defvar wikipedia-ai-review--generation 0
  "Generation counter to discard stale callbacks.
Incremented each time a new review cycle starts.  Each LLM callback
captures the generation value at dispatch time; if the generation has
advanced by the time the callback fires, the result is stale (a newer
review cycle has superseded it) and is silently dropped.")

(defvar wikipedia-ai-review--watchlist-buffer nil
  "The watchlist buffer being scored.")

(defvar wikipedia-ai-review--site nil
  "Canonical site of the watchlist being scored.
Scores are persisted under this site, and a result is discarded when
the watchlist buffer has since been refreshed for another site.")

(defvar wikipedia-ai-review--scored-revisions
  (make-hash-table :test 'equal)
  "Map from TITLE to (OLD-REVID . REVID) for the last scored revision range.
Holds entries for the site of the current watchlist buffer only; it is
rebuilt whenever scores are restored from the database.")

(defun wikipedia-ai-review--active-p ()
  "Return non-nil when an AI review cycle has pending work."
  (or wikipedia-ai-review--active wikipedia-ai-review--queue))

;;;; Backend resolution

(defun wikipedia-ai-review--resolve-backend-and-model ()
  "Return (BACKEND . MODEL) for review commands.
Per-review overrides (`wikipedia-ai-review-backend' and
`wikipedia-ai-review-model') take precedence over the per-command
alist in `wikipedia-ai-backend' / `wikipedia-ai-model'."
  (wikipedia-ai--resolve (or wikipedia-ai-review-backend
                             (wikipedia-ai--lookup-backend 'review))
                         (or wikipedia-ai-review-model
                             (wikipedia-ai--lookup-model 'review))))

;;;; Async diff fetching

(defun wikipedia-ai-review--fetch-diff-async (old-revid revid title callback)
  "Fetch diff between OLD-REVID and REVID for TITLE asynchronously.
Fires two revision fetches in parallel (using the shared cache module);
when both complete, normalizes the wikitext (stripping citations and
splitting sentences) and computes a unified diff.  Calls CALLBACK with
the diff text or nil."
  (let ((pending 2)
        (from-content (wikipedia--cache-get old-revid))
        (to-content (wikipedia--cache-get revid)))
    (cl-flet ((maybe-done
                ()
                (cl-decf pending)
                (when (zerop pending)
                  (setq from-content (or from-content (wikipedia--cache-get old-revid)))
                  (setq to-content (or to-content (wikipedia--cache-get revid)))
                  ;; The diff is computed inside the error handler and
                  ;; the callback is invoked exactly once outside it, so
                  ;; an error raised by the callback itself is never
                  ;; answered with a second nil call.
                  (funcall callback
                           (when (and from-content to-content)
                             (wikipedia-ai-review--diff-contents
                              from-content to-content old-revid revid))))))
      (if from-content
          (maybe-done)
        (wikipedia--fetch-revision-async
         title old-revid (lambda (_) (maybe-done))))
      (if to-content
          (maybe-done)
        (wikipedia--fetch-revision-async
         title revid (lambda (_) (maybe-done)))))))

(defun wikipedia-ai-review--diff-contents (from-content to-content old-revid revid)
  "Return the normalized unified diff from FROM-CONTENT to TO-CONTENT.
OLD-REVID and REVID label the diff.  Returns nil if the diff cannot
be computed."
  (condition-case err
      (let* ((from-file (wikipedia--write-temp-file
                         (wikipedia--normalize-wikitext-for-diff from-content)
                         old-revid))
             (to-file (wikipedia--write-temp-file
                       (wikipedia--normalize-wikitext-for-diff to-content)
                       revid)))
        (unwind-protect
            (wikipedia--generate-unified-diff
             from-file to-file old-revid revid 1)
          (delete-file from-file)
          (delete-file to-file)))
    (error
     (message "AI review: could not compute diff %d → %d: %s"
              old-revid revid (error-message-string err))
     nil)))

;;;; Response parsing

(defun wikipedia-ai-review--parse-response (response)
  "Parse RESPONSE JSON from the LLM.
Returns (SCORE . REASON) where SCORE is a float 0.0-1.0, or nil on failure."
  (condition-case nil
      (let* ((cleaned (replace-regexp-in-string
                       "\\`[ \t\n]*```\\(?:json\\)?[ \t\n]*" ""
                       (replace-regexp-in-string
                        "[ \t\n]*```[ \t\n]*\\'" ""
                        (string-trim response))))
             (json (json-parse-string cleaned
                                      :object-type 'alist
                                      :false-object nil))
             (score (alist-get 'score json))
             (reason (or (alist-get 'reason json) "")))
        (if (and score (numberp score) (<= 0.0 score) (<= score 1.0))
            (cons score reason)
          (cons nil (format "Invalid score: %s" score))))
    (error (cons nil (format "Could not parse: %s"
                             (truncate-string-to-width response 100))))))

;;;; Storing results

(defun wikipedia-ai-review--store-score (title score-data old-revid revid)
  "Store SCORE-DATA for TITLE and refresh the watchlist display.
OLD-REVID and REVID record which revision range was scored.  The
score is persisted under `wikipedia-ai-review--site'."
  (wikipedia-db-set-ai-score title wikipedia-ai-review--site
                             (car score-data) (cdr score-data)
                             old-revid revid)
  (puthash title (cons old-revid revid) wikipedia-ai-review--scored-revisions)
  (let ((buffer wikipedia-ai-review--watchlist-buffer))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (puthash title score-data wikipedia-watchlist--scores)
        (wikipedia-watchlist--rebuild-list)
        (tabulated-list-print t)))))

(defun wikipedia-ai-review--record-score (title score-data old-revid revid)
  "Record SCORE-DATA for TITLE and count the group as scored.
OLD-REVID and REVID record which revision range was scored.  The
score is stored before the counters change, so a storage or display
error propagates to the caller with the counters untouched and the
group can be counted as failed instead."
  (wikipedia-ai-review--store-score title score-data old-revid revid)
  (wikipedia--unattended-settled 'wikipedia-auto-update-scoring title)
  (cl-incf wikipedia-ai-review--processed)
  (cl-incf wikipedia-ai-review--scored))

(defun wikipedia-ai-review--record-skipped (title reason)
  "Record TITLE as skipped because REASON prevented scoring."
  (cl-incf wikipedia-ai-review--processed)
  (cl-incf wikipedia-ai-review--skipped)
  (when wikipedia-ai-review-verbose
    (message "Skipping AI score for %s: %s" title reason)))

(defvar wikipedia-ai-review--unattended nil
  "Non-nil when the auto-update timer started the current review cycle.
Its scoring failures are then reported through `wikipedia-failure-functions'.")

(defun wikipedia-ai-review--record-failed (title reason)
  "Record TITLE as failed because REASON prevented scoring.
In a review the auto-update timer started, report the failure."
  (cl-incf wikipedia-ai-review--processed)
  (cl-incf wikipedia-ai-review--failed)
  (message "Scoring failed for %s: %s" title reason)
  (when wikipedia-ai-review--unattended
    (wikipedia--report-unattended-failure
     'wikipedia-auto-update-scoring title
     (format "AI scoring of %s failed: %s" title reason))))

;;;; Async processing

(defun wikipedia-ai-review--process-next ()
  "Process the next group in the review queue.
A group whose revision range no longer matches the watchlist buffer
\(because the watchlist was refreshed after the review started) is
skipped rather than scored against stale revisions."
  (if (null wikipedia-ai-review--queue)
      (wikipedia-ai-review--done)
    (let* ((group (pop wikipedia-ai-review--queue))
           (title (nth 0 group))
           (old-revid (nth 1 group))
           (revid (nth 2 group)))
      (when wikipedia-ai-review-verbose
        (message "Scoring %d/%d: %s..."
                 (1+ wikipedia-ai-review--scored) wikipedia-ai-review--total title))
      (if (not (wikipedia-ai-review--range-current-p title old-revid revid))
          (progn
            (wikipedia-ai-review--record-skipped title "watchlist changed")
            (wikipedia-ai-review--process-next))
        (wikipedia-ai-review--fetch-diff-async
         old-revid revid title
         (lambda (diff-text)
           (cond
            ((not (wikipedia-ai-review--range-current-p title old-revid revid))
             (wikipedia-ai-review--record-skipped title "watchlist changed")
             (wikipedia-ai-review--process-next))
            ((null diff-text)
             (wikipedia-ai-review--record-failed title "could not fetch diff")
             (wikipedia-ai-review--process-next))
            ((string-empty-p (string-trim diff-text))
             (wikipedia-ai-review--record-result
              title (cons 0.0 "No net change") old-revid revid)
             (wikipedia-ai-review--process-next))
            (t
             (wikipedia-ai-review--send-to-llm
              title old-revid revid diff-text)))))))))

(defun wikipedia-ai-review--record-result (title score-data old-revid revid)
  "Record SCORE-DATA for TITLE at OLD-REVID..REVID, counting a failure on error.
A storage or display error counts the group as failed, never as both
scored and failed."
  (condition-case err
      (wikipedia-ai-review--record-score title score-data old-revid revid)
    (error
     (wikipedia-ai-review--record-failed title (error-message-string err)))))

(defun wikipedia-ai-review--range-current-p (title old-revid revid)
  "Return non-nil if the watchlist buffer still shows TITLE at OLD-REVID..REVID.
The buffer must also still be for `wikipedia-ai-review--site'.  A
mismatch means the watchlist was refreshed after the group was
queued, so a score for this range would be stale."
  (let ((buffer wikipedia-ai-review--watchlist-buffer))
    (and (buffer-live-p buffer)
         (with-current-buffer buffer
           (and (equal wikipedia-watchlist--site wikipedia-ai-review--site)
                (equal (wikipedia-ai-review--group-range
                        (cdr (assoc title wikipedia-watchlist--grouped-entries)))
                       (cons old-revid revid)))))))

(defun wikipedia-ai-review--group-range (entries)
  "Return (OLD-REVID . REVID) spanning the watchlist group ENTRIES.
OLD-REVID is the oldest non-zero base revision and REVID the newest
revision.  Returns nil when either cannot be determined."
  (let ((revids (delq nil (mapcar (lambda (e) (alist-get 'revid e)) entries)))
        (old-revids (cl-remove-if
                     (lambda (x) (or (null x) (zerop x)))
                     (mapcar (lambda (e) (alist-get 'old_revid e)) entries))))
    (when (and revids old-revids)
      (cons (apply #'min old-revids) (apply #'max revids)))))

(defun wikipedia-ai-review--send-to-llm (title old-revid revid diff-text)
  "Send DIFF-TEXT for TITLE to the LLM for scoring.
OLD-REVID and REVID identify the revision range."
  (let* ((resolved (wikipedia-ai-review--resolve-backend-and-model))
         (gptel-backend (car resolved))
         (gptel-model (cdr resolved))
         (gptel-use-tools nil)
         (gptel-use-context nil)
         (gen wikipedia-ai-review--generation)
         (prompt (format "%s\n\nArticle: %s\n\nDiff:\n%s"
                         wikipedia-ai-review-prompt title diff-text)))
    (gptel-request prompt
     :system wikipedia-ai-review-system-prompt
     :transforms nil
     :callback
     (lambda (response info)
       (when (= gen wikipedia-ai-review--generation)
         (condition-case err
             (cond
              ((not (wikipedia-ai-review--range-current-p title old-revid revid))
               (wikipedia-ai-review--record-skipped title "watchlist changed"))
              ((stringp response)
               (let ((result (wikipedia-ai-review--parse-response response)))
                 (if (car result)
                     (wikipedia-ai-review--record-score
                      title result old-revid revid)
                   (wikipedia-ai-review--record-failed title (cdr result)))))
              (t
               (wikipedia-ai-review--record-failed
                title (or (plist-get info :status) "no response"))))
           (error
            (wikipedia-ai-review--record-failed
             title (error-message-string err))))
         (wikipedia-ai-review--process-next))))))

(defun wikipedia-ai-review--done ()
  "Called when all groups have been scored."
  (setq wikipedia-ai-review--active nil
        wikipedia-ai-review--queue nil)
  (let ((buffer wikipedia-ai-review--watchlist-buffer))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (wikipedia-watchlist--maybe-sort-by-score))))
  (message (concat "AI review complete: %d/%d processed, %d scored, "
                   "%d skipped, %d failed. Press S to sort by score.")
           wikipedia-ai-review--processed
           wikipedia-ai-review--total
           wikipedia-ai-review--scored
           wikipedia-ai-review--skipped
           wikipedia-ai-review--failed))

;;;; Gathering watchlist data

(defun wikipedia-ai-review--gather-groups ()
  "Gather watchlist groups that need scoring.
Returns a list of (TITLE OLD-REVID REVID) for each unscored or
stale group, skipping entries already scored for the same revision range."
  (let ((buffer (get-buffer "*Wikipedia Watchlist*")))
    (unless buffer
      (user-error "No watchlist buffer found; run `wikipedia-watchlist' first"))
    (with-current-buffer buffer
      (unless wikipedia-watchlist--grouped-entries
        (user-error "Watchlist has no entries"))
      (cl-loop for group in wikipedia-watchlist--grouped-entries
               for title = (car group)
               for range = (wikipedia-ai-review--group-range (cdr group))
               when range
               unless (equal range (gethash title
                                            wikipedia-ai-review--scored-revisions))
               collect (list title (car range) (cdr range))))))

;;;###autoload
(defun wikipedia-ai-review-watchlist ()
  "Score watchlist changes using AI to prioritize review.
Analyzes the unified diff of each watchlist group and assigns a score
between 0.0 and 1.0 based on the criteria in `wikipedia-ai-review-prompt'.

Scores appear in the watchlist buffer's Score column.  Press S to sort
by score (highest first), or I to see the AI's reasoning.

Requires the `gptel' package."
  (interactive)
  (unless (require 'gptel nil t)
    (user-error "This command requires the `gptel' package"))
  (when (wikipedia-ai-review--active-p)
    (user-error "AI review is already in progress"))
  (let ((groups (wikipedia-ai-review--gather-groups)))
    (if (null groups)
        (when (called-interactively-p 'any)
          (message "All watchlist entries already scored for current revisions."))
      (setq wikipedia-ai-review--watchlist-buffer
            (get-buffer "*Wikipedia Watchlist*"))
      (setq wikipedia-ai-review--site
            (buffer-local-value 'wikipedia-watchlist--site
                                wikipedia-ai-review--watchlist-buffer))
      (cl-incf wikipedia-ai-review--generation)
      (setq wikipedia--prefetch-queue nil
            wikipedia-ai-review--unattended wikipedia--unattended)
      (setq wikipedia-ai-review--queue groups
            wikipedia-ai-review--scored 0
            wikipedia-ai-review--processed 0
            wikipedia-ai-review--skipped 0
            wikipedia-ai-review--failed 0
            wikipedia-ai-review--active t
            wikipedia-ai-review--total (length groups))
      (message "Starting AI review of %d watchlist entries..." (length groups))
      (wikipedia-ai-review--process-next))))

;;;; Score restoration and keybinding integration

(defun wikipedia-ai-review--restore-cached-scores ()
  "Restore scores for the active site from the database to the watchlist buffer.
The scored-revision table is rebuilt from scratch so that entries
from a previously active site are not carried over."
  (clrhash wikipedia-ai-review--scored-revisions)
  (dolist (row (wikipedia-db-get-ai-scores (wp--canonical-site)))
    (let ((title (nth 0 row))
          (score (nth 1 row))
          (reason (nth 2 row))
          (old-revid (nth 3 row))
          (revid (nth 4 row)))
      (puthash title (cons score reason) wikipedia-watchlist--scores)
      (puthash title (cons old-revid revid)
               wikipedia-ai-review--scored-revisions))))

(defun wikipedia-ai-review--invalidate-stale-scores ()
  "Remove scores whose revision range no longer matches the watchlist.
Called after refresh so that stale DB-restored scores from previous
sessions are not displayed alongside current diffs."
  (when wikipedia-watchlist--grouped-entries
    (let ((stale nil))
      (maphash
       (lambda (title _)
         (let ((group (assoc title wikipedia-watchlist--grouped-entries)))
           (unless (and group
                        (equal (wikipedia-ai-review--group-range (cdr group))
                               (gethash title
                                        wikipedia-ai-review--scored-revisions)))
             (push title stale))))
       wikipedia-watchlist--scores)
      (dolist (title stale)
        (remhash title wikipedia-watchlist--scores)))))

(add-hook 'wikipedia-watchlist-mode-hook
          #'wikipedia-ai-review--restore-cached-scores)

(defun wikipedia-ai-review--maybe-auto-score (&rest _)
  "Run AI review after watchlist refresh if `wikipedia-ai-review-auto' is set."
  (when (and wikipedia-ai-review-auto
             (require 'gptel nil t))
    (if (wikipedia-ai-review--active-p)
        (message "AI review already in progress; skipping auto-score.")
      (condition-case err
          (wikipedia-ai-review-watchlist)
        (error
         (message "AI review auto-score failed: %s"
                  (error-message-string err))
         (when wikipedia--unattended
           (wikipedia--report-unattended-failure
            'wikipedia-auto-update-scoring "the review"
            (format "AI review could not start: %s"
                    (error-message-string err)))))))))

(with-eval-after-load 'wikipedia-watchlist
  (define-key wikipedia-watchlist-mode-map "R"
              #'wikipedia-ai-review-watchlist)
  (advice-add 'wikipedia-watchlist-refresh :after
              #'wikipedia-ai-review--maybe-auto-score))

(provide 'wikipedia-ai-review)

;;; wikipedia-ai-review.el ends here
