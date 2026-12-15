;;; dramaturge-capture.el --- Record a live Android Emacs surface -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;;; Commentary:

;; A consent-bounded observer for the Android tt-mirror embodiment.  It records
;; PNG frames, mirror flow-control state, and the key events sent while active.
;; `dramaturge-capture-start' and `dramaturge-capture-stop' are intended for
;; phone-local bindings (currently <home> and <end> on phone2).

;;; Code:

(require 'cl-lib)
(require 'seq)

(declare-function android-export-frames nil (&optional frames type))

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
  "Seconds between cheap state samples."
  :type 'number)

(defcustom dramaturge-capture-frame-interval 1.0
  "Seconds between PNG exports.
PNG compression runs synchronously on Android, so this is deliberately
slower than `dramaturge-capture-interval'."
  :type 'number)

(defcustom dramaturge-capture-frame-limit 240
  "Maximum frames in one capture before it stops automatically."
  :type 'integer)

(defvar dramaturge-capture--timer nil)
(defvar dramaturge-capture--frame-timer nil)
(defvar dramaturge-capture--bundle nil)
(defvar dramaturge-capture--sequence 0)
(defvar dramaturge-capture--started-at nil)
(defvar dramaturge-capture--last-error nil)
(defvar dramaturge-capture--command-start nil)

(defun dramaturge-capture--android-frame ()
  "Return the live Android frame whose backing bitmap can be captured."
  (seq-find (lambda (frame)
              (and (frame-live-p frame)
                   (eq (window-system frame) 'android)
                   (frame-visible-p frame)))
            (frame-list)))

(defun dramaturge-capture-active-p ()
  "Return non-nil while a capture is active."
  (or (timerp dramaturge-capture--timer)
      (timerp dramaturge-capture--frame-timer)))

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

(defun dramaturge-capture--state (&optional kind)
  "Return the current terminal state as a plist."
  (let ((snapshot (dramaturge-capture--value 'tt-mirror-last-snapshot)))
    (list :time (float-time)
          :kind (or kind 'state)
          :frame dramaturge-capture--sequence
          :snapshot-seq (plist-get snapshot :seq)
          :sent (dramaturge-capture--value 'tt-mirror--sent 0)
          :acked (plist-get snapshot :acked)
          :hold (dramaturge-capture--value 'tt-mirror--hold 0)
          :predictions (length (dramaturge-capture--value
                                'tt-mirror--predictions))
          :queued (length (dramaturge-capture--value
                           'tt-mirror--queued-events))
          :visible (when-let* ((frame (dramaturge-capture--android-frame)))
                     (frame-visible-p frame)))))

(defun dramaturge-capture--sample-state ()
  "Write one cheap state record."
  (condition-case err
      (dramaturge-capture--append (dramaturge-capture--state))
    (error
     (dramaturge-capture--record-error err))))

(defun dramaturge-capture--record-error (err)
  "Record ERR once until a successful frame export."
  (let ((text (error-message-string err)))
    (unless (equal text dramaturge-capture--last-error)
      (setq dramaturge-capture--last-error text)
      (dramaturge-capture--append
       (list :time (float-time) :kind 'error :message text)))))

(defun dramaturge-capture--sample-frame ()
  "Write one PNG and frame record, containing errors within the timer."
  (condition-case err
      (if (>= dramaturge-capture--sequence dramaturge-capture-frame-limit)
          (dramaturge-capture-stop 'limit)
        (when-let* ((frame (and (fboundp 'android-export-frames)
                                (dramaturge-capture--android-frame))))
          (unless (eq (frame-visible-p frame) t)
            (error "Android capture frame is not visible: %S"
                   (frame-visible-p frame)))
          (let* ((name (format "frame-%06d.png"
                               dramaturge-capture--sequence))
                 (path (expand-file-name name dramaturge-capture--bundle))
                 (coding-system-for-write 'no-conversion))
            (redisplay t)
            (write-region (android-export-frames (list frame) 'png)
                          nil path nil 'silent)
            (dramaturge-capture--append (dramaturge-capture--state 'frame))
            (setq dramaturge-capture--sequence
                  (1+ dramaturge-capture--sequence)
                  dramaturge-capture--last-error nil))))
    (error (dramaturge-capture--record-error err))))

(defun dramaturge-capture--native-buffer-p ()
  "Return non-nil for a locally executed editing embodiment.
Ordinary `*tt-mirror*' commands are remote transport input and have their own
event observer.  The indirect native relay deliberately executes commands in
that buffer, so include it when its buffer-local mode is active."
  (or (not (equal (buffer-name) "*tt-mirror*"))
      (bound-and-true-p tt-native-relay-mode)))

(defun dramaturge-capture--native-pre-command ()
  "Record a native Android command before it changes the buffer."
  (when (and (dramaturge-capture-active-p)
             (dramaturge-capture--native-buffer-p))
    (setq dramaturge-capture--command-start (float-time))
    (dramaturge-capture--append
     (list :time dramaturge-capture--command-start
           :kind 'native-command-start
           :buffer (buffer-name)
           :command this-command
           :keys (this-command-keys-vector)
           :event last-command-event
           :prefix current-prefix-arg
           :point (point)
           :tick (buffer-chars-modified-tick)))))

(defun dramaturge-capture--native-post-command ()
  "Record completion and duration of a native Android command."
  (when (and (dramaturge-capture-active-p)
             dramaturge-capture--command-start
             (dramaturge-capture--native-buffer-p))
    (let ((stopped (float-time)))
      (dramaturge-capture--append
       (list :time stopped
             :kind 'native-command-end
             :buffer (buffer-name)
             :command this-command
             :duration (- stopped dramaturge-capture--command-start)
             :point (point)
             :tick (buffer-chars-modified-tick))))
    (setq dramaturge-capture--command-start nil)))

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
  (unless (and (fboundp 'android-export-frames)
               (dramaturge-capture--android-frame))
    (user-error "Dramaturge capture needs Android PNG export"))
  (let ((frame (dramaturge-capture--android-frame)))
    (make-frame-visible frame)
    (raise-frame frame))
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
           :frame-interval dramaturge-capture-frame-interval
           :frame-limit dramaturge-capture-frame-limit))
    (add-hook 'pre-command-hook #'dramaturge-capture--native-pre-command)
    (add-hook 'post-command-hook #'dramaturge-capture--native-post-command)
    (setq dramaturge-capture--timer
          (run-at-time 0 dramaturge-capture-interval
                       #'dramaturge-capture--sample-state)
          dramaturge-capture--frame-timer
          (run-at-time 0 dramaturge-capture-frame-interval
                       #'dramaturge-capture--sample-frame))
    (message "Dramaturge recording: %s (<end> stops)"
             dramaturge-capture--bundle)))

;;;###autoload
(defun dramaturge-capture-stop (&optional reason)
  "Stop capture and write a DONE marker with optional REASON."
  (interactive)
  (when (timerp dramaturge-capture--timer)
    (cancel-timer dramaturge-capture--timer))
  (when (timerp dramaturge-capture--frame-timer)
    (cancel-timer dramaturge-capture--frame-timer))
  (setq dramaturge-capture--timer nil
        dramaturge-capture--frame-timer nil
        dramaturge-capture--command-start nil)
  (remove-hook 'pre-command-hook #'dramaturge-capture--native-pre-command)
  (remove-hook 'post-command-hook #'dramaturge-capture--native-post-command)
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
