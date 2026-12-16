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

(defconst mojira-session-benefits--relation-file
  "/home/joe/storage/cascade-live/work-grammar/relation.json")
(defconst mojira-session-benefits--registry-file
  "/home/joe/code/futon4/holes/missions/M-formal-cascade-live/registry-ledger-v1.jsonl")

(defun mojira-session-benefits--capability (clock)
  "Return the capability id named by CLOCK's registry room endpoint."
  (let ((endpoint (alist-get 'room-endpoint (alist-get 'hazel-room-binding clock))))
    (when (and (stringp endpoint)
               (string-match "\\`room/capability-\\(.+\\)\\'" endpoint))
      (upcase (match-string 1 endpoint)))))

(defun mojira-session-benefits--file-button (label file)
  (insert-text-button label 'face 'link 'follow-link t 'file file
                      'action (lambda (button)
                                (find-file-other-window (button-get button 'file)))))

(defun mojira-session-benefits-correction ()
  "Open a review packet for the current mission's missing benefit path."
  (interactive)
  (let* ((clock mojira-session-benefits--clock)
         (mission (alist-get 'mission-id clock))
         (binding (alist-get 'hazel-room-binding clock))
         (capability (mojira-session-benefits--capability clock))
         (basis (alist-get 'admission-basis binding))
         (buffer (get-buffer-create "*※ s b correction*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Benefit-path correction · %s\n\n" (or mission "no mission")))
        (if (not (and mission capability basis))
            (insert "No correction can be prepared: the clock lacks a registry-authorized capability binding.\n")
          (insert (format "WANT  %s appears in missions-reach-benefits.\n" mission))
          (insert (format "HAVE  %s admits it to %s (%s).\n" basis capability
                          (or (alist-get 'futon-address binding) "no F-number")))
          (insert "\nDISCHARGE (both writes are required; neither is an attestation of realised benefit):\n")
          (insert "1. Add the reviewed item→capability edge to the certificate population source.\n")
          (insert "2. Materialise the same edge as cascade/builds in Arxana.\n")
          (insert "3. Reset the certificate cache and confirm this mission reaches the capability's population.\n\n")
          (insert "Population-source edge\n")
          (insert (format "[\"item:%s\", \"builds\", \"capability:%s\",\n {\"source\": \"%s\"}]\n\n"
                          mission capability basis))
          (insert "Arxana loader row\n")
          (insert (format "{:item %S :capability %S :source %S}\n\n"
                          mission capability basis))
          (insert "Open authority: ")
          (mojira-session-benefits--file-button "relation.json" mojira-session-benefits--relation-file)
          (insert "\nOpen admission evidence: ")
          (mojira-session-benefits--file-button "registry ledger" mojira-session-benefits--registry-file)
          (insert "\n\nThis packet does not write either authority. A reviewed loader input is the admission boundary.\n"))
        (goto-char (point-min))))
    (display-buffer-in-side-window buffer '((side . right) (window-width . 0.42)))))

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
    (insert "g refresh · c correction route · q quit\n\n")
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
        (insert (if (mojira-session-benefits--capability mojira-session-benefits--clock)
                    "Cause     missing from certificate population/store projection\n\nPress c for the evidence-bearing correction route.\n"
                  "The room assignment is real, but this certificate contains no\nbenefit path for the mission. Admission is not benefit attestation.\n")))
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
    (define-key map (kbd "c") #'mojira-session-benefits-correction)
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
