;;; arxana-browser-pattern-performance-test.el --- Pattern performance tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'arxana-browser-core)
(require 'arxana-browser-pattern-performance)

(ert-deftest arxana-pattern-performance-row-preserves-unknown-score ()
  (should
   (equal ["p/a" "3" "0" "1" "1" "1" "0" "0.400" "?" "2"]
          (arxana-browser--pattern-performance-row
           '(:id "p/a" :ruled 3 :adapted 1 :rejected 1 :rejected-text 1
             :mismatch 0.4 :avg-score nil :unknown-score 2)))))

(ert-deftest arxana-pattern-performance-shows-none-slate-count-and-reason ()
  (let ((arxana-browser--stack
         '((:view pattern-performance-detail
            :pattern (:id "p/a" :ruled 0 :slate-none 1
                      :none-slates ((:turn-id "turn-n" :at "now"
                                     :reason "all off topic"
                                     :shown-source "embedding")))))))
    (let* ((pattern (plist-get (car arxana-browser--stack) :pattern))
           (row (arxana-browser--pattern-performance-row pattern))
           (item (car (arxana-browser--pattern-performance-detail-items))))
      (should (equal "1" (aref row 6)))
      (should (equal "none-slate" (plist-get item :outcome)))
      (should (equal "all off topic" (plist-get item :text))))))

(ert-deftest arxana-pattern-performance-items-use-server-outcome-semantics ()
  (let ((snapshot '(:ok t :feedback-count 2 :unresolved-count 0
                    :patterns ((:id "p/a" :ruled 2 :rejected 1
                                :rejected-text 1 :mismatch 0.5)))))
    (cl-letf (((symbol-function 'arxana-pattern-performance--snapshot)
               (lambda (&optional _force) snapshot)))
      (let ((item (car (arxana-browser--pattern-performance-items))))
        (should (eq 'pattern-performance (plist-get item :type)))
        (should (= 1 (plist-get item :rejected)))
        (should (= 1 (plist-get item :rejected-text)))))))

(ert-deftest arxana-pattern-performance-detail-retains-provenance ()
  (let ((arxana-browser--stack
         '((:view pattern-performance-detail
            :pattern (:id "p/a"
                      :rulings ((:feedback-id "feedback-1" :turn-ref "turn-1"
                                 :focus-id "focus-1" :outcome "adapted")))))))
    (let ((item (car (arxana-browser--pattern-performance-detail-items))))
      (should (equal "feedback-1" (plist-get item :feedback-id)))
      (should (equal "turn-1" (plist-get item :turn-ref)))
      (should (equal "focus-1" (plist-get item :focus-id))))))

(ert-deftest arxana-pattern-rejections-preserve-missing-scores ()
  (let ((snapshot '(:ok t :case-count 1 :diagnoses (:unreviewed 1)
                    :cases ((:case-id "feedback-1" :pattern-id "p/a"
                             :retrieval-source "previous" :diagnosis "unreviewed"
                             :score-coverage "partial" :selected-score nil
                             :ruling "wrong scope")))))
    (cl-letf (((symbol-function 'arxana-pattern-rejections--snapshot)
               (lambda (&optional _force) snapshot)))
      (let* ((item (car (arxana-browser--pattern-rejections-items)))
             (row (arxana-browser--pattern-rejections-row item)))
        (should (eq 'pattern-rejection (plist-get item :type)))
        (should (equal "?" (aref row 4)))
        (should (equal "partial" (aref row 5)))))))

(ert-deftest arxana-pattern-rejection-detail-shows-query-ruling-and-candidates ()
  (let ((arxana-browser--stack
         '((:view pattern-rejection-detail
            :case (:turn-id "turn-1" :query "operator query"
                   :ruling "wrong scope" :diagnosis "unreviewed"
                   :candidates ((:id "p/a" :rank 1 :score 0.8)))))))
    (let ((items (arxana-browser--pattern-rejection-detail-items)))
      (should (equal "[operator query]" (plist-get (nth 0 items) :id)))
      (should (equal "wrong scope" (plist-get (nth 1 items) :quote)))
      (should (equal "p/a" (plist-get (nth 2 items) :id)))
      (should (= 0.8 (plist-get (nth 2 items) :score))))))

(provide 'arxana-browser-pattern-performance-test)
;;; arxana-browser-pattern-performance-test.el ends here
