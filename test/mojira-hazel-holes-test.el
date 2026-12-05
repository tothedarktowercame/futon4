;;; mojira-hazel-holes-test.el --- Tests for ※ h z -*- lexical-binding: t; -*-

(require 'ert)
(defconst mojira-hazel-holes-test-dir
  (file-name-directory (or load-file-name buffer-file-name)))
(load-file (expand-file-name "../dev/mojira-hazel-holes.el"
                             mojira-hazel-holes-test-dir))

(ert-deftest mojira-hazel-holes-renders-status-and-opens-evidence ()
  (let* ((dir (make-temp-file "mojira-hazel-holes-" t))
         (evidence (expand-file-name "blocker.json" dir))
         (tracker (expand-file-name "intake.json" dir))
         (mojira-hazel-holes-file tracker))
    (unwind-protect
        (progn
          (with-temp-file evidence (insert "{}"))
          (with-temp-file tracker
            (insert
             (json-encode
              `((counts . ((room-replayed . 1) (named-blocker . 1)))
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
              (should (string-match-p "Hazel status" header)))
            (should (search-forward "named-blocker" nil t))
            (should (search-forward "no retained fixture pair" nil t))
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

(provide 'mojira-hazel-holes-test)
;;; mojira-hazel-holes-test.el ends here
