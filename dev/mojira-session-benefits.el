;;; mojira-session-benefits.el --- Session mission benefits -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'mojira-mission-patterns)
(require 'mojira-related-sessions)

(defvar-local mojira-session-benefits--agent nil)
(defvar-local mojira-session-benefits--session nil)
(defvar-local mojira-session-benefits--generation nil)
(defvar-local mojira-session-benefits--clock nil)
(defvar-local mojira-session-benefits--certificate nil)

(defun mojira-session-benefits--item (mission)
  "Find MISSION in the current benefit certificate."
  (seq-find (lambda (item) (equal mission (alist-get 'item/id item)))
            (alist-get 'reached-items mojira-session-benefits--certificate)))

(defun mojira-session-benefits--render ()
  "Render the session, its actual clocked mission, room, and benefit paths."
  (let* ((inhibit-read-only t)
         (mission (alist-get 'mission-id mojira-session-benefits--clock))
         (room (or (alist-get 'futon-room-address mojira-session-benefits--clock) "unassigned"))
         (item (and mission (mojira-session-benefits--item mission)))
         (status (alist-get 'invariant/status mojira-session-benefits--certificate)))
    (erase-buffer)
    (insert (format "※ s b · %s · %s\n\n"
                    (or mojira-session-benefits--session "no session")
                    (or mojira-session-benefits--agent "no agent")))
    (insert "g refresh · q quit\n\n")
    (cond
     ((null mojira-session-benefits--clock) (insert "Loading session clock…\n"))
     ((alist-get 'error mojira-session-benefits--clock)
      (insert (format "Clock error: %s\n" (alist-get 'error mojira-session-benefits--clock))))
     ((not mission) (insert "This session is not clocked into a mission.\n"))
     (t
      (insert (format "Mission  %s\nRoom     %s\n\n" mission room))
      (cond
       ((null mojira-session-benefits--certificate) (insert "Loading benefit certificate…\n"))
       ((alist-get 'error mojira-session-benefits--certificate)
        (insert (format "Benefit certificate error: %s\n"
                        (alist-get 'error mojira-session-benefits--certificate))))
       ((not item)
        (insert (format "Benefits  not reached by certificate (%s)\n\n"
                        (or status "unknown status")))
        (insert "The room assignment is real, but this certificate contains no\nbenefit path for the mission. Admission is not benefit attestation.\n"))
       (t
        (insert (format "Benefits  %s (%s)\n"
                        (string-join (or (alist-get 'benefits item) '("none")) ", ")
                        (or (alist-get 'result item) "unknown")))
        (dolist (edge (alist-get 'path/edges item))
          (insert (format "  %s --%s--> %s\n"
                          (or (alist-get 'target edge) mission)
                          (or (alist-get 'via edge) "?")
                          (or (alist-get 'to edge) "?"))))))))
    (goto-char (point-min))))

(defun mojira-session-benefits-refresh ()
  "Refresh this view from the live session clock and benefit certificate."
  (interactive)
  (let ((buffer (current-buffer)) (token (list t))
        (agent mojira-session-benefits--agent)
        (session mojira-session-benefits--session))
    (setq mojira-session-benefits--generation token
          mojira-session-benefits--clock nil
          mojira-session-benefits--certificate nil)
    (mojira-session-benefits--render)
    (if (not agent)
        (progn
          (setq mojira-session-benefits--clock '((error . "No REPL agent found")))
          (mojira-session-benefits--render))
      (mojira-mission-patterns--fetch
       (concat "/api/alpha/agent-clock?agent-id=" (url-hexify-string agent)
               (if session (concat "&session-id=" (url-hexify-string session)) ""))
       (lambda (clock failure)
         (when (and (buffer-live-p buffer)
                    (eq token (buffer-local-value 'mojira-session-benefits--generation buffer)))
           (with-current-buffer buffer
             (setq mojira-session-benefits--clock
                   (if failure `((error . ,failure)) (or clock '((error . "Empty clock response")))))
             (mojira-session-benefits--render)
             (when (alist-get 'mission-id mojira-session-benefits--clock)
               (mojira-mission-patterns--fetch
                "/api/alpha/cascade-live/invariants/missions-reach-benefits"
                (lambda (certificate certificate-failure)
                  (when (and (buffer-live-p buffer)
                             (eq token (buffer-local-value
                                        'mojira-session-benefits--generation buffer)))
                    (with-current-buffer buffer
                      (setq mojira-session-benefits--certificate
                            (if certificate-failure
                                `((error . ,certificate-failure))
                              (or certificate '((error . "Empty benefit certificate")))))
                      (mojira-session-benefits--render)))))))))))))

(defvar mojira-session-benefits-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'mojira-session-benefits-refresh)
    (define-key map (kbd "q") #'quit-window)
    map))

(define-derived-mode mojira-session-benefits-mode special-mode "Session benefits"
  "Read-only view of a session's clocked mission and certified benefits.")

;;;###autoload
(defun mojira-session-benefits ()
  "Show the current REPL session's mission and benefits in a side window."
  (interactive)
  (let ((agent (mojira-mission-patterns--agent))
        (session (mojira-related-sessions--current-session))
        (buffer (get-buffer-create "*※ s b*")))
    (with-current-buffer buffer
      (mojira-session-benefits-mode)
      (setq mojira-session-benefits--agent agent
            mojira-session-benefits--session session))
    (display-buffer-in-side-window buffer '((side . right) (window-width . 0.35)))
    (with-current-buffer buffer (mojira-session-benefits-refresh))))

(provide 'mojira-session-benefits)
;;; mojira-session-benefits.el ends here
