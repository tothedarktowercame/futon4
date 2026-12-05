;;; mojira-hazel-holes.el --- ※ h z: Hazel holes and status -*- lexical-binding: t; -*-

(require 'json)
(require 'seq)
(require 'tabulated-list)

(defgroup mojira-hazel-holes nil
  "Browse the native PaperPrinter/Hazel reconstruction tracker."
  :group 'applications)

(defcustom mojira-hazel-holes-file
  (expand-file-name "~/storage/cascade-live/hazel-harness/paperprinter/intake.json")
  "Authoritative Hazel reconstruction intake."
  :type 'file
  :group 'mojira-hazel-holes)

(defvar-local mojira-hazel-holes--rows nil)
(defvar-local mojira-hazel-holes--source nil)

(defun mojira-hazel-holes--field (key row)
  (alist-get key row nil nil #'eq))

(defun mojira-hazel-holes--read ()
  (unless (file-readable-p mojira-hazel-holes-file)
    (user-error "Hazel tracker is not readable: %s" mojira-hazel-holes-file))
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'symbol))
    (json-read-file mojira-hazel-holes-file)))

(defun mojira-hazel-holes--evidence (row)
  (let ((evidence (mojira-hazel-holes--field 'evidence row)))
    (if (listp evidence) (number-to-string (length evidence)) "0")))

(defun mojira-hazel-holes--boundary (row)
  (let ((boundary (mojira-hazel-holes--field 'claim_boundary row)))
    (if (stringp boundary) boundary "")))

(defun mojira-hazel-holes--entry (row)
  (let ((id (or (mojira-hazel-holes--field 'id row) "")))
    (list id
          (vector id
                  (or (mojira-hazel-holes--field 'parent row) "")
                  (or (mojira-hazel-holes--field 'state row) "")
                  (mojira-hazel-holes--evidence row)
                  (mojira-hazel-holes--boundary row)))))

(defun mojira-hazel-holes--counts (counts)
  (mapconcat (lambda (pair)
               (format "%s %s" (symbol-name (car pair)) (cdr pair)))
             counts " · "))

(defun mojira-hazel-holes-refresh ()
  "Reread Hazel's reconstruction intake and redraw the table."
  (interactive)
  (let* ((data (mojira-hazel-holes--read))
         (rows (or (mojira-hazel-holes--field 'items data) nil))
         (counts (or (mojira-hazel-holes--field 'counts data) nil))
         (source (mojira-hazel-holes--field 'source data)))
    (setq mojira-hazel-holes--rows rows
          mojira-hazel-holes--source source
          tabulated-list-entries (mapcar #'mojira-hazel-holes--entry rows)
          mode-line-process
          (list (format " · ※ h z · %d Hazel holes · %s · f/g refresh · RET evidence"
                        (length rows) (mojira-hazel-holes--counts counts))))
    (tabulated-list-print t)))

(defun mojira-hazel-holes-open-evidence ()
  "Open the first recorded evidence artifact for the hole at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (row (seq-find (lambda (candidate)
                          (equal id (mojira-hazel-holes--field 'id candidate)))
                        mojira-hazel-holes--rows))
         (record (car (and row (mojira-hazel-holes--field 'evidence row))))
         (path (and record (mojira-hazel-holes--field 'path record))))
    (if (and path (file-readable-p path))
        (find-file path)
      (user-error "No readable evidence artifact for %s" (or id "this row")))))

(defvar mojira-hazel-holes-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "f") #'mojira-hazel-holes-refresh)
    (define-key map (kbd "g") #'mojira-hazel-holes-refresh)
    (define-key map (kbd "RET") #'mojira-hazel-holes-open-evidence)
    map))

(define-derived-mode mojira-hazel-holes-mode tabulated-list-mode "※ Hazel-holes"
  "Read-only browser for Hazel reconstruction holes and native states."
  (setq tabulated-list-format
        [("Hole" 16 t)
         ("Parent" 10 t)
         ("Hazel status" 24 t)
         ("Evidence" 9 t)
         ("Claim boundary / blocker" 0 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;;###autoload
(defun mojira-hazel-holes ()
  "Open `※ h z', the Hazel holes/status browser."
  (interactive)
  (let ((buffer (get-buffer-create "*※ h z*")))
    (with-current-buffer buffer
      (mojira-hazel-holes-mode)
      (mojira-hazel-holes-refresh))
    (pop-to-buffer buffer)))

(provide 'mojira-hazel-holes)
;;; mojira-hazel-holes.el ends here
