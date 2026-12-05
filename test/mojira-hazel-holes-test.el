;;; mojira-hazel-holes-test.el --- Tests for ※ h z -*- lexical-binding: t; -*-

(require 'ert)
(defconst mojira-hazel-holes-test-dir
  (file-name-directory (or load-file-name buffer-file-name)))
(load-file (expand-file-name "../dev/mojira-hazel-holes.el"
                             mojira-hazel-holes-test-dir))
(load-file (expand-file-name "../dev/mojira-dispatch.el"
                             mojira-hazel-holes-test-dir))

(ert-deftest mojira-hazel-holes-renders-status-and-opens-evidence ()
  (let* ((dir (make-temp-file "mojira-hazel-holes-" t))
         (evidence (expand-file-name "blocker.json" dir))
         (ledger (expand-file-name "subrule-ledger.tsv" dir))
         (tracker (expand-file-name "intake.json" dir))
         (mojira-hazel-holes-file tracker))
    (unwind-protect
        (progn
          (with-temp-file evidence (insert "{}"))
          (with-temp-file ledger
            (insert "id\tparent\tstatus\tstatement\n"
                    "B1.1\tB1\tactive\tEvery local has an introduction.\n"
                    "B1.2\tB1\tunchecked\tThe statement shows every hypothesis.\n"))
          (with-temp-file tracker
            (insert
             (json-encode
              `((source . ((ledger . ,ledger)))
                (counts . ((room-replayed . 1) (named-blocker . 1)))
                (items . [((id . "B1.1") (parent . "B1")
                           (state . "room-replayed") (evidence . []))
                          ((id . "B1.2") (parent . "B1")
                           (state . "named-blocker")
                           (claim_boundary . "no retained fixture pair")
                           (evidence . [((path . ,evidence))]))])))))
          (with-temp-buffer
            (mojira-hazel-holes-mode)
            (mojira-hazel-holes-refresh)
            (let ((header (mapconcat (lambda (part) (if (stringp part) part ""))
                                     header-line-format "")))
              (should (string-match-p "What the rule means" header))
              (should (string-match-p "Reconstruction status" header))
              (should (string-match-p "Ledger status" header)))
            (dolist (text '("The statement shows every hypothesis" "unchecked"
                            "named-blocker" "no retained fixture pair"))
              (goto-char (point-min))
              (should (search-forward text nil t)))
            (goto-char (point-min))
            (search-forward "B1.2")
            (beginning-of-line)
            (let (opened)
              (cl-letf (((symbol-function 'find-file)
                         (lambda (path) (setq opened path))))
                (mojira-hazel-holes-open-evidence)
                (should (equal opened evidence))))))
      (delete-directory dir t))))

(ert-deftest mojira-hazel-holes-shortcode-is-declared ()
  (let* ((file (expand-file-name "../dev/mojira-codes.json"
                                  mojira-hazel-holes-test-dir))
         (json-object-type 'alist) (json-array-type 'list) (json-key-type 'symbol)
         (table (json-read-file file)))
    (should (seq-find (lambda (row) (equal (alist-get 'code row) "h z"))
                      (alist-get 'codes table)))))

(ert-deftest mojira-hazel-family-shortcodes-are-derived-and-compact ()
  (let* ((file (make-temp-file "mojira-hazel-families-" nil ".json"))
         (mojira-hazel-intake-file file))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-encode
                     '((items . [((parent . "B2")) ((parent . "B3"))
                                  ((parent . "R2"))])))))
          (should (equal '("h z b 2" "h z b 3" "h z r 2")
                         (mojira--hazel-family-codes)))
          (should (equal "B3" (mojira--hazel-family-from-code "h z b 3")))
          (should (equal "B2" (mojira--hazel-family-from-code "h zhb2")))
          (should (equal "R2" (mojira--hazel-family-from-code "hzr2")))
          (should-not (mojira--hazel-family-from-code "h z b 9")))
      (delete-file file))))

(ert-deftest mojira-dispatch-opens-any-hazel-family ()
  (let* ((file (make-temp-file "mojira-hazel-dispatch-" nil ".json"))
         (mojira-hazel-intake-file file)
         opened)
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-encode '((items . [((parent . "B3"))])))))
          (cl-letf (((symbol-function 'mojira--open-hazel-family)
                     (lambda (family) (setq opened family))))
            (mojira-dispatch "h z b 3")
            (should (equal opened "B3"))))
      (delete-file file))))

(ert-deftest mojira-hazel-holes-family-filter-is-a-room ()
  (let ((mojira-hazel-holes--family "B4"))
    (should (equal
             '("B4.1" "B4.2")
             (mapcar (lambda (row) (alist-get 'id row))
                     (seq-filter
                      (lambda (row)
                        (equal mojira-hazel-holes--family (alist-get 'parent row)))
                      '(((id . "B3.1") (parent . "B3"))
                        ((id . "B4.1") (parent . "B4"))
                        ((id . "B4.2") (parent . "B4")))))))))

(provide 'mojira-hazel-holes-test)
;;; mojira-hazel-holes-test.el ends here
