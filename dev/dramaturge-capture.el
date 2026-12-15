;;; dramaturge-capture.el --- Record a live Android Emacs surface -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;;; Commentary:

;; A consent-bounded observer for the Android tt-mirror embodiment.  It records
;; PNG frames, mirror flow-control state, and the key events sent while active.
;; `dramaturge-capture-start' and `dramaturge-capture-stop' are intended for
;; phone-local bindings (currently <home> and <end> on phone2).

;;; Code:

(require 'cl-lib)

(defgroup dramaturge-capture nil
  "Record live Emacs surfaces for dramaturge inspection."
  :group 'convenience)

(defcustom dramaturge-capture-directory
  (let ((termux-downloads
         "/data/data/com.termux/files/home/storage/downloads/"))
    (expand-file-name
     "dramaturge-captures"
     (if (file-directory-p termux-downloads)
         termux-downloads
       "~/storage/downloads/")))
  "Parent directory for timestamped capture bundles."
  :type 'directory)

(defcustom dramaturge-capture-interval 0.25
  "Seconds between PNG and state samples."
  :type 'number)

(defcustom dramaturge-capture-frame-limit 240
  "Maximum frames in one capture before it stops automatically."
  :type 'integer)

(defvar dramaturge-capture--timer nil)
(defvar dramaturge-capture--bundle nil)
(defvar dramaturge-capture--sequence 0)
(defvar dramaturge-capture--started-at nil)
(defvar dramaturge-capture--last-error nil)

(defun dramaturge-capture-active-p ()
  "Return non-nil while a capture is active."
  (timerp dramaturge-capture--timer))

(defun dramaturge-capture--value (symbol &optional default)
  "Return SYMBOL's value when bound, otherwise DEFAULT."
  (if (boundp symbol) (symbol-value symbol) default))

(defun dramaturge-capture--append (record)
  "Append one printed RECORD to the active bundle's event log."
  (when dramaturge-capture--bundle
    (let ((print-length nil)
          (print-level nil))
      (write-region (concat (prin1-to-string record) "\n") nil
                    (expand-file-name "events.el" dramaturge-capture--bundle)
                    'append 'silent))))

(defun dramaturge-capture--state ()
  "Return the current terminal state as a plist."
  (let ((snapshot (dramaturge-capture--value 'tt-mirror-last-snapshot)))
    (list :time (float-time)
          :kind 'frame
          :frame dramaturge-capture--sequence
          :snapshot-seq (plist-get snapshot :seq)
          :sent (dramaturge-capture--value 'tt-mirror--sent 0)
          :acked (plist-get snapshot :acked)
          :hold (dramaturge-capture--value 'tt-mirror--hold 0)
          :predictions (length (dramaturge-capture--value
                                'tt-mirror--predictions))
          :queued (length (dramaturge-capture--value
                           'tt-mirror--queued-events))
          :visible (frame-visible-p (selected-frame)))))

(defun dramaturge-capture--sample ()
  "Write one PNG and state record, containing errors within the timer."
  (condition-case err
      (if (>= dramaturge-capture--sequence dramaturge-capture-frame-limit)
          (dramaturge-capture-stop 'limit)
        (when (and (eq window-system 'android)
                   (fboundp 'android-export-frames)
                   (eq (frame-visible-p (selected-frame)) t))
          (let* ((name (format "frame-%06d.png"
                               dramaturge-capture--sequence))
                 (path (expand-file-name name dramaturge-capture--bundle))
                 (coding-system-for-write 'no-conversion))
            (redisplay t)
            (write-region (android-export-frames nil 'png) nil path nil 'silent)
            (dramaturge-capture--append (dramaturge-capture--state))
            (setq dramaturge-capture--sequence
                  (1+ dramaturge-capture--sequence)
                  dramaturge-capture--last-error nil))))
    (error
     (let ((text (error-message-string err)))
       (unless (equal text dramaturge-capture--last-error)
         (setq dramaturge-capture--last-error text)
         (dramaturge-capture--append
          (list :time (float-time) :kind 'error :message text)))))))

(defun dramaturge-capture--observe-key (event &rest _)
  "Record terminal EVENT when capture is active."
  (when (dramaturge-capture-active-p)
    (dramaturge-capture--append
     (list :time (float-time) :kind 'key :event event
           :next-number (1+ (dramaturge-capture--value 'tt-mirror--sent 0))))))

;;;###autoload
(defun dramaturge-capture-start ()
  "Start a bounded live capture in a new timestamped bundle."
  (interactive)
  (when (dramaturge-capture-active-p)
    (dramaturge-capture-stop 'restart))
  (unless (and (eq window-system 'android)
               (fboundp 'android-export-frames))
    (user-error "Dramaturge capture needs Android PNG export"))
  (let ((stamp (format-time-string "%Y%m%dT%H%M%S")))
    (setq dramaturge-capture--bundle
          (expand-file-name stamp dramaturge-capture-directory)
          dramaturge-capture--sequence 0
          dramaturge-capture--started-at (float-time)
          dramaturge-capture--last-error nil)
    (make-directory dramaturge-capture--bundle t)
    (dramaturge-capture--append
     (list :time dramaturge-capture--started-at :kind 'start
           :interval dramaturge-capture-interval
           :frame-limit dramaturge-capture-frame-limit))
    (setq dramaturge-capture--timer
          (run-at-time 0 dramaturge-capture-interval
                       #'dramaturge-capture--sample))
    (message "Dramaturge recording: %s (<end> stops)"
             dramaturge-capture--bundle)))

;;;###autoload
(defun dramaturge-capture-stop (&optional reason)
  "Stop capture and write a DONE marker with optional REASON."
  (interactive)
  (when (timerp dramaturge-capture--timer)
    (cancel-timer dramaturge-capture--timer))
  (setq dramaturge-capture--timer nil)
  (if (not dramaturge-capture--bundle)
      (message "Dramaturge capture is not active")
    (let* ((stopped (float-time))
           (record (list :time stopped :kind 'stop
                         :reason (or reason 'operator)
                         :frames dramaturge-capture--sequence
                         :elapsed (- stopped dramaturge-capture--started-at))))
      (dramaturge-capture--append record)
      (write-region (concat "DONE: " (prin1-to-string record) "\n") nil
                    (expand-file-name "DONE" dramaturge-capture--bundle)
                    nil 'silent)
      (message "Dramaturge stopped: %d frames in %s"
               dramaturge-capture--sequence dramaturge-capture--bundle)))
  dramaturge-capture--bundle)

(unless (advice-member-p #'dramaturge-capture--observe-key
                         'tt-mirror-send-event)
  (with-eval-after-load 'tt-mirror-terminal
    (advice-add 'tt-mirror-send-event :before
                #'dramaturge-capture--observe-key)))

(provide 'dramaturge-capture)
;;; dramaturge-capture.el ends here
