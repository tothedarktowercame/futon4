;;; arxana-browser-pattern-performance.el --- Pattern outcome leaderboard -*- lexical-binding: t; -*-

;;; Commentary:
;; Read-only Arxana browser for the aggregate produced from 猴's immutable
;; pattern/feedback records.  The server owns outcome semantics; this module
;; only renders its projection and preserves unknown historical scores.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url)

(defgroup arxana-pattern-performance nil
  "Pattern selection performance inside Arxana Browser."
  :group 'arxana-browser)

(defcustom arxana-pattern-performance-base-url
  (or (getenv "FUTON3C_URL") "http://localhost:7070")
  "Base URL of the futon3c pattern performance projection."
  :type 'string
  :group 'arxana-pattern-performance)

(defcustom arxana-pattern-performance-cache-seconds 30
  "Seconds to reuse a pattern performance snapshot."
  :type 'integer
  :group 'arxana-pattern-performance)

(defvar arxana-pattern-performance--cache nil
  "Cons of (UNIX-TIME . SNAPSHOT-PLIST), or nil.")

(defvar arxana-pattern-rejections--cache nil
  "Cons of (UNIX-TIME . REJECTION-SNAPSHOT-PLIST), or nil.")

(defun arxana-pattern-performance--fetch-path (path)
  "Fetch an authoritative pattern projection at PATH, or nil."
  (let* ((url (concat (string-remove-suffix "/" arxana-pattern-performance-base-url)
                      path))
         (url-request-method "GET")
         (url-request-extra-headers '(("Accept" . "application/json")))
         (buf (ignore-errors (url-retrieve-synchronously url t t 10))))
    (when buf
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (re-search-forward "\n\n" nil 'move)
            (condition-case nil
                (let ((json-object-type 'plist)
                      (json-array-type 'list)
                      (json-key-type 'keyword)
                      (json-false nil))
                  (let ((data (json-read)))
                    (and (plist-get data :ok) data)))
              (error nil)))
        (kill-buffer buf)))))

(defun arxana-pattern-performance--fetch ()
  "Fetch the authoritative pattern performance projection, or nil."
  (arxana-pattern-performance--fetch-path "/api/alpha/patterns/performance"))

(defun arxana-pattern-rejections--fetch ()
  "Fetch rejected retrieval cases, or nil."
  (arxana-pattern-performance--fetch-path "/api/alpha/patterns/rejected-cases"))

(defun arxana-pattern-performance--snapshot (&optional force)
  "Return the current performance snapshot; FORCE bypasses the cache."
  (let ((now (float-time)))
    (when (or force
              (null arxana-pattern-performance--cache)
              (> (- now (car arxana-pattern-performance--cache))
                 arxana-pattern-performance-cache-seconds))
      (setq arxana-pattern-performance--cache
            (cons now (arxana-pattern-performance--fetch))))
    (cdr arxana-pattern-performance--cache)))

(defun arxana-pattern-performance-clear-cache ()
  "Force a fresh performance fetch on the next render."
  (interactive)
  (setq arxana-pattern-performance--cache nil
        arxana-pattern-rejections--cache nil)
  (message "[arxana-pattern-performance] cache cleared"))

(defun arxana-pattern-rejections--snapshot (&optional force)
  "Return rejected cases; FORCE bypasses the cache."
  (let ((now (float-time)))
    (when (or force
              (null arxana-pattern-rejections--cache)
              (> (- now (car arxana-pattern-rejections--cache))
                 arxana-pattern-performance-cache-seconds))
      (setq arxana-pattern-rejections--cache
            (cons now (arxana-pattern-rejections--fetch))))
    (cdr arxana-pattern-rejections--cache)))

(defun arxana-browser--pattern-performance-format ()
  "Tabulated format for the pattern performance leaderboard."
  [("ID"       38 t)
   ("Ruled"     6 t)
   ("Apply"     6 t)
   ("Adapt"     6 t)
   ("Reject"    7 t)
   ("Text"      5 t)
   ("None"      5 t)
   ("Mismatch"  9 t)
   ("Avg"       7 t)
   ("?Score"    7 t)])

(defun arxana-browser--pattern-performance-row (item)
  "Tabulated row for one pattern performance ITEM."
  (vector (or (plist-get item :id) "")
          (number-to-string (or (plist-get item :ruled) 0))
          (number-to-string (or (plist-get item :applied) 0))
          (number-to-string (or (plist-get item :adapted) 0))
          (number-to-string (or (plist-get item :rejected) 0))
          (number-to-string (or (plist-get item :rejected-text) 0))
          (number-to-string (or (plist-get item :slate-none) 0))
          (format "%.3f" (float (or (plist-get item :mismatch) 0)))
          (let ((score (plist-get item :avg-score)))
            (if (numberp score) (format "%.3f" score) "?"))
          (number-to-string (or (plist-get item :unknown-score) 0))))

(defun arxana-browser--pattern-performance-items ()
  "Return leaderboard items from the authoritative snapshot."
  (let* ((snapshot (arxana-pattern-performance--snapshot))
         (patterns (and snapshot (plist-get snapshot :patterns))))
    (cond
     ((null snapshot)
      (list (list :type 'info :label "Pattern performance unavailable"
                  :description (concat "Could not reach "
                                       arxana-pattern-performance-base-url))))
     ((null patterns)
      (list (list :type 'info :label "No pattern rulings"
                  :description "猴 has not published any readable pattern feedback.")))
     (t (mapcar (lambda (item)
                  (append (list :type 'pattern-performance) item))
                patterns)))))

(defun arxana-browser-pattern-performance-headline ()
  "Headline for the pattern performance leaderboard."
  (let* ((snapshot (arxana-pattern-performance--snapshot))
         (feedback (or (plist-get snapshot :feedback-count) 0))
         (patterns (length (plist-get snapshot :patterns)))
         (unresolved (or (plist-get snapshot :unresolved-count) 0))
         (none (or (plist-get snapshot :none-count) 0)))
    (format "Pattern Performance — %d rulings, %d none-slates across %d patterns%s"
            feedback none patterns
            (if (> unresolved 0) (format "; %d unresolved" unresolved) ""))))

(defun arxana-browser--pattern-performance-current-pattern ()
  "Return the pattern plist at the top of the browser stack."
  (when (boundp 'arxana-browser--stack)
    (plist-get (car arxana-browser--stack) :pattern)))

(defun arxana-browser--pattern-performance-detail-format ()
  "Tabulated format for one pattern's rulings."
  [("At"       19 t)
   ("Outcome"  14 t)
   ("Score"     7 t)
   ("Rank"      5 t)
   ("Source"   18 t)
   ("Ruling"    0 nil)])

(defun arxana-browser--pattern-performance-detail-row (item)
  "Tabulated row for one feedback ruling ITEM."
  (let ((at (or (plist-get item :at) ""))
        (score (plist-get item :shown-score))
        (rank (plist-get item :shown-rank)))
    (vector (if (>= (length at) 19) (substring at 0 19) at)
            (or (plist-get item :outcome) "")
            (if (numberp score) (format "%.3f" score) "?")
            (if (numberp rank) (number-to-string rank) "?")
            (or (plist-get item :shown-source) "")
            (or (plist-get item :text) ""))))

(defun arxana-browser--pattern-performance-detail-items ()
  "Return ruling rows for the current leaderboard pattern."
  (let* ((pattern (arxana-browser--pattern-performance-current-pattern))
         (rulings (plist-get pattern :rulings))
         (none-slates
          (mapcar (lambda (slate)
                    (list :type 'pattern-performance-ruling
                          :at (plist-get slate :at)
                          :outcome "none-slate"
                          :shown-source (plist-get slate :shown-source)
                          :text (plist-get slate :reason)))
                  (plist-get pattern :none-slates)))
         (rows (append rulings none-slates)))
    (if rows
        (mapcar (lambda (ruling)
                  (append (list :type 'pattern-performance-ruling) ruling))
                rows)
      (list (list :type 'info :label "No rulings"
                  :description "This aggregate carries no ruling rows.")))))

(defun arxana-browser-pattern-performance-detail-headline ()
  "Headline for the current pattern's ruling detail."
  (let* ((pattern (arxana-browser--pattern-performance-current-pattern))
         (id (or (plist-get pattern :id) "?"))
         (ruled (or (plist-get pattern :ruled) 0))
         (none (or (plist-get pattern :slate-none) 0))
         (mismatch (float (or (plist-get pattern :mismatch) 0))))
    (format "%s — %d rulings · %d none-slates · mismatch %.3f"
            id ruled none mismatch)))

;; Rejected retrieval case studies

(defun arxana-browser--pattern-rejections-format ()
  "Tabulated format for rejected retrieval cases."
  [("At"         19 t)
   ("Pattern"    38 t)
   ("Source"     18 t)
   ("Diagnosis"  19 t)
   ("Score"       7 t)
   ("Coverage"    9 t)
   ("Ruling"       0 nil)])

(defun arxana-browser--pattern-rejections-row (item)
  "Tabulated row for rejected case ITEM."
  (let ((at (or (plist-get item :created-at) ""))
        (score (plist-get item :selected-score)))
    (vector (if (>= (length at) 19) (substring at 0 19) at)
            (or (plist-get item :pattern-id) "")
            (or (plist-get item :retrieval-source) "")
            (or (plist-get item :diagnosis) "unreviewed")
            (if (numberp score) (format "%.3f" score) "?")
            (or (plist-get item :score-coverage) "absent")
            (or (plist-get item :ruling) ""))))

(defun arxana-browser--pattern-rejections-items ()
  "Return rejected case-study items."
  (let* ((snapshot (arxana-pattern-rejections--snapshot))
         (cases (plist-get snapshot :cases)))
    (cond
     ((null snapshot)
      (list (list :type 'info :label "Rejected cases unavailable"
                  :description "Could not reach the rejected-case projection.")))
     ((null cases)
      (list (list :type 'info :label "No rejected cases"
                  :description "No linked ordinary or text rejections exist.")))
     (t (mapcar (lambda (case) (append (list :type 'pattern-rejection) case))
                cases)))))

(defun arxana-browser-pattern-rejections-headline ()
  "Headline for the rejected-case leaderboard."
  (let* ((snapshot (arxana-pattern-rejections--snapshot))
         (count (or (plist-get snapshot :case-count) 0))
         (unreviewed (or (plist-get (plist-get snapshot :diagnoses) :unreviewed) 0)))
    (format "Pattern Rejections — %d cases · %d unreviewed" count unreviewed)))

(defun arxana-browser--pattern-rejection-current-case ()
  "Return the rejected case at the top of the browser stack."
  (when (boundp 'arxana-browser--stack)
    (plist-get (car arxana-browser--stack) :case)))

(defun arxana-browser--pattern-rejection-detail-format ()
  "Tabulated format for a rejected case's retrieval trace."
  [("Rank"       5 t)
   ("Candidate" 38 t)
   ("Score"      7 t)
   ("Source"    18 t)
   ("Evidence"   0 nil)])

(defun arxana-browser--pattern-rejection-detail-row (item)
  "Tabulated row for one case-study trace ITEM."
  (let ((rank (plist-get item :rank))
        (score (plist-get item :score)))
    (vector (if (numberp rank) (number-to-string rank) "")
            (or (plist-get item :id) "")
            (if (numberp score) (format "%.3f" score) "?")
            (or (plist-get item :source) "")
            (or (plist-get item :quote) ""))))

(defun arxana-browser--pattern-rejection-detail-items ()
  "Return query, ruling, and candidate rows for the current case."
  (let* ((case (arxana-browser--pattern-rejection-current-case))
         (context (list (list :type 'pattern-rejection-context
                              :id "[operator query]" :score nil
                              :source (or (plist-get case :turn-id) "")
                              :quote (or (plist-get case :query) ""))
                        (list :type 'pattern-rejection-context
                              :id "[ruling]" :score nil
                              :source (or (plist-get case :diagnosis) "unreviewed")
                              :quote (or (plist-get case :ruling) ""))))
         (candidates
          (mapcar (lambda (candidate)
                    (append (list :type 'pattern-rejection-candidate) candidate))
                  (plist-get case :candidates))))
    (append context candidates)))

(defun arxana-browser-pattern-rejection-detail-headline ()
  "Headline for the current rejected retrieval case."
  (let ((case (arxana-browser--pattern-rejection-current-case)))
    (format "%s — %s · %s · score coverage %s"
            (or (plist-get case :pattern-id) "?")
            (or (plist-get case :outcome) "rejected")
            (or (plist-get case :diagnosis) "unreviewed")
            (or (plist-get case :score-coverage) "absent"))))

(defun arxana-browser-pattern-performance ()
  "Open the Pattern Performance leaderboard directly."
  (interactive)
  (when (fboundp 'arxana-browser) (arxana-browser))
  (when (and (boundp 'arxana-browser--stack)
             (fboundp 'arxana-browser--render))
    (setq arxana-browser--stack
          (cons (list :type 'menu :label "Pattern Performance"
                      :description "Pattern selections judged by agent use rulings."
                      :view 'pattern-performance)
                arxana-browser--stack))
    (arxana-browser--render)))

(defun arxana-browser-pattern-rejections ()
  "Open rejected pattern retrieval case studies directly."
  (interactive)
  (when (fboundp 'arxana-browser) (arxana-browser))
  (when (and (boundp 'arxana-browser--stack)
             (fboundp 'arxana-browser--render))
    (setq arxana-browser--stack
          (cons (list :type 'menu :label "Pattern Rejections"
                      :description "Rejected selections with query and candidate evidence."
                      :view 'pattern-rejections)
                arxana-browser--stack))
    (arxana-browser--render)))

(provide 'arxana-browser-pattern-performance)
;;; arxana-browser-pattern-performance.el ends here
