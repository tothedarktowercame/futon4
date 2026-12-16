;;; mojira-session-benefits-test.el --- Session benefits tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'mojira-session-benefits)
(require 'mojira-dispatch)

(ert-deftest mojira-session-benefits-renders-room-and-certified-path ()
  (with-temp-buffer
    (mojira-session-benefits-mode)
    (setq mojira-session-benefits--agent "codex-33"
          mojira-session-benefits--session "session-33"
          mojira-session-benefits--clock
          '((mission-id . "M-diagramprover") (futon-room-address . "F 2.10"))
          mojira-session-benefits--certificate
          '((invariant/status . "holds")
            (reached-items
             ((item/id . "M-diagramprover") (result . "through-one-hop")
              (benefits "R-K4")
              (path/edges ((via . "enlarges") (target . "capability:K4")
                           (to . "capability:R-K4")))))))
    (mojira-session-benefits--render)
    (should (string-match-p "Mission  M-diagramprover" (buffer-string)))
    (should (string-match-p "Room     F 2.10" (buffer-string)))
    (should (string-match-p "Benefits  R-K4 (through-one-hop)" (buffer-string)))
    (should (string-match-p "capability:K4 --enlarges--> capability:R-K4"
                            (buffer-string)))))

(ert-deftest mojira-session-benefits-keeps-admission-distinct-from-benefit ()
  (with-temp-buffer
    (mojira-session-benefits-mode)
    (setq mojira-session-benefits--clock
          '((mission-id . "M-formal-cascade-live") (futon-room-address . "F 2.13")
            (hazel-room-binding
             (room-endpoint . "room/capability-k7")
             (futon-address . "F 2.13")
             (admission-basis . "relation/capability-k7-offers-m-formal-cascade-live")))
          mojira-session-benefits--certificate
          '((invariant/status . "holds") (reached-items)))
    (mojira-session-benefits--render)
    (should (string-match-p "Room     F 2.13" (buffer-string)))
    (should (string-match-p "Benefits  not reached by certificate (holds)" (buffer-string)))
    (should (string-match-p "missing from certificate population/store projection"
                            (buffer-string)))
    (should (string-match-p "Press c for the evidence-bearing correction route"
                            (buffer-string)))))

(ert-deftest mojira-session-benefits-correction-is-grounded-in-clock-binding ()
  (let ((source (generate-new-buffer " *benefits-source*")))
    (unwind-protect
        (with-current-buffer source
          (mojira-session-benefits-mode)
          (setq mojira-session-benefits--clock
                '((mission-id . "M-formal-cascade-live")
                  (hazel-room-binding
                   (room-endpoint . "room/capability-k7")
                   (futon-address . "F 2.13")
                   (admission-basis . "relation/capability-k7-offers-m-formal-cascade-live"))))
          (cl-letf (((symbol-function 'display-buffer-in-side-window) (lambda (&rest _) nil)))
            (mojira-session-benefits-correction))
          (with-current-buffer "*※ s b correction*"
            (should (string-match-p "WANT  M-formal-cascade-live appears" (buffer-string)))
            (should (string-match-p "HAVE  relation/capability-k7-offers-m-formal-cascade-live admits it to K7 (F 2.13)"
                                    (buffer-string)))
            (should (string-match-p "both writes are required" (buffer-string)))
            (should (string-match-p ":item \"M-formal-cascade-live\" :capability \"K7\""
                                    (buffer-string)))))
      (kill-buffer source)
      (when (get-buffer "*※ s b correction*") (kill-buffer "*※ s b correction*")))))

(ert-deftest mojira-session-benefits-refresh-binds-agent-and-session ()
  (with-temp-buffer
    (mojira-session-benefits-mode)
    (setq mojira-session-benefits--agent "codex-35"
          mojira-session-benefits--session "session-35")
    (let (requests)
      (cl-letf (((symbol-function 'mojira-mission-patterns--fetch)
                 (lambda (path callback) (push (cons path callback) requests))))
        (mojira-session-benefits-refresh)
        (should (equal (caar requests)
                       "/api/alpha/agent-clock?agent-id=codex-35&session-id=session-35"))
        (funcall (cdar requests)
                 '((mission-id . "M-formal-cascade-live")
                   (futon-room-address . "F 2.13")) nil)
        (should (equal (caar requests)
                       "/api/alpha/cascade-live/invariants/missions-reach-benefits"))))))

(ert-deftest mojira-session-benefits-is-dispatchable ()
  (let ((mojira-codes-file "/home/joe/code/futon4/dev/mojira-codes.json") called)
    (mojira--load-table)
    (should (member "s b" (mapcar #'car mojira-shortcodes)))
    (cl-letf (((symbol-function 'mojira-session-benefits)
               (lambda () (interactive) (setq called t))))
      (mojira-dispatch "s b")
      (should called))))

(provide 'mojira-session-benefits-test)
;;; mojira-session-benefits-test.el ends here
