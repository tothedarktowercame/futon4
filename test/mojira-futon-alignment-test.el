;;; mojira-futon-alignment-test.el --- Tests for ※ f a -*- lexical-binding: t; -*-

(require 'ert)
(defconst mojira-futon-alignment-test-dir
  (file-name-directory (or load-file-name buffer-file-name)))
(load-file (expand-file-name "../dev/mojira-futon-alignment.el"
                             mojira-futon-alignment-test-dir))

(ert-deftest mojira-futon-alignment-renders-projection-and-opens-source ()
  (let* ((dir (make-temp-file "mojira-futon-alignment-" t))
         (source (expand-file-name "M-one.md" dir))
         (projection (expand-file-name "missions.json" dir))
         (mojira-futon-alignment-file projection))
    (unwind-protect
        (progn
          (with-temp-file source (insert "# M-one\n"))
          (with-temp-file projection
            (insert (json-encode
                     `((generated . "2026-12-05T00:00Z")
                       (rows . [((mission . "M-one") (benefit . "B01 (A record)")
                                 (status . "done") (link . "linked")
                                 (path . ,source) (code . [2 3 4])
                                 (reading . "current"))])))))
          (with-temp-buffer
            (mojira-futon-alignment-mode)
            (mojira-futon-alignment-refresh)
            (should (equal mojira-futon-alignment--generated "2026-12-05T00:00Z"))
            ;; `tabulated-list-mode' renders its column titles through the
            ;; header line.  The projection timestamp must not replace them.
            (let ((header (mapconcat (lambda (part)
                                       (if (stringp part) part ""))
                                     header-line-format "")))
              (should (string-match-p "Benefit / capability" header))
              (should (string-match-p "Mission" header)))
            (should (search-forward "B01 (A record)" nil t))
            (goto-char (point-min))
            (search-forward "M-one")
            (beginning-of-line)
            (let (opened)
              (cl-letf (((symbol-function 'find-file)
                         (lambda (path) (setq opened path))))
                (mojira-futon-alignment-open-source)
                (should (equal opened source))))))
      (delete-directory dir t))))

(ert-deftest mojira-futon-alignment-shortcode-is-declared ()
  (let* ((file (expand-file-name "../dev/mojira-codes.json"
                                  mojira-futon-alignment-test-dir))
         (json-object-type 'alist) (json-array-type 'list) (json-key-type 'symbol)
         (table (json-read-file file)))
    (should (seq-find (lambda (row) (equal (alist-get 'code row) "f a"))
                      (alist-get 'codes table)))))

(provide 'mojira-futon-alignment-test)
;;; mojira-futon-alignment-test.el ends here
