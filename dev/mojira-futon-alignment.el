;;; mojira-futon-alignment.el --- ※ f a: browse FUTON layer alignment -*- lexical-binding: t; -*-

;; A quick live Emacs reading of the same mission/benefit/code projection used
;; by Cascade Live.  The producer owns the JSON; this view is read-only and
;; says when the projection was generated rather than presenting it as now.

(require 'json)
(require 'tabulated-list)
(require 'subr-x)

(defgroup mojira-futon-alignment nil
  "Browse the FUTON benefit → mission → code alignment."
  :group 'applications)

(defcustom mojira-futon-alignment-file
  (expand-file-name "~/storage/cascade-live/mission-list/missions.json")
  "Mission alignment projection written by Cascade Live's mission-list producer."
  :type 'file
  :group 'mojira-futon-alignment)

(defvar-local mojira-futon-alignment--rows nil)
(defvar-local mojira-futon-alignment--generated nil)

(defun mojira-futon-alignment--field (key row)
  (alist-get key row nil nil #'eq))

(defun mojira-futon-alignment--read ()
  (unless (file-readable-p mojira-futon-alignment-file)
    (user-error "Alignment projection is not readable: %s"
                mojira-futon-alignment-file))
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'symbol))
    (json-read-file mojira-futon-alignment-file)))

(defun mojira-futon-alignment--code (row)
  (let ((values (mojira-futon-alignment--field 'code row)))
    (if (and (listp values) (= (length values) 3))
        (format "%s/%s/%s" (nth 0 values) (nth 1 values) (nth 2 values))
      "—")))

(defun mojira-futon-alignment--entry (row)
  (let ((mission (or (mojira-futon-alignment--field 'mission row) "")))
    (list mission
          (vector
           (or (mojira-futon-alignment--field 'benefit row) "")
           mission
           (or (mojira-futon-alignment--field 'status row) "")
           (or (mojira-futon-alignment--field 'link row) "")
           (mojira-futon-alignment--code row)
           (or (mojira-futon-alignment--field 'reading row) "")))))

(defun mojira-futon-alignment-refresh ()
  "Reread the current Cascade Live mission alignment projection."
  (interactive)
  (let* ((data (mojira-futon-alignment--read))
         (rows (or (alist-get 'rows data) nil)))
    (setq mojira-futon-alignment--rows rows
          mojira-futon-alignment--generated (alist-get 'generated data)
          tabulated-list-entries (mapcar #'mojira-futon-alignment--entry rows)
          mode-line-process
          (list (format " · ※ f a · projection %s · %d rows · f/g refresh · RET source"
                        (or mojira-futon-alignment--generated "time unknown")
                        (length rows))))
    (tabulated-list-print t)))

(defun mojira-futon-alignment-open-source ()
  "Open the mission document for the row at point."
  (interactive)
  (let* ((id (tabulated-list-get-id))
         (row (seq-find (lambda (r)
                          (equal id (mojira-futon-alignment--field 'mission r)))
                        mojira-futon-alignment--rows))
         (path (and row (mojira-futon-alignment--field 'path row))))
    (if (and path (file-readable-p path))
        (find-file path)
      (user-error "No readable mission source for %s" (or id "this row")))))

(defvar mojira-futon-alignment-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "f") #'mojira-futon-alignment-refresh)
    (define-key map (kbd "g") #'mojira-futon-alignment-refresh)
    (define-key map (kbd "RET") #'mojira-futon-alignment-open-source)
    map))

(define-derived-mode mojira-futon-alignment-mode tabulated-list-mode "※ FUTON-align"
  "Read-only browser for benefit → mission → code alignment."
  (setq tabulated-list-format
        [("Benefit / capability" 42 t)
         ("Mission" 34 t)
         ("Doc" 8 t)
         ("Relation" 20 t)
         ("Code f/c/s" 12 t)
         ("Reading" 18 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;;###autoload
(defun mojira-futon-alignment ()
  "Open `※ f a', the FUTON layer-alignment browser."
  (interactive)
  (let ((buffer (get-buffer-create "*※ f a*")))
    (with-current-buffer buffer
      (mojira-futon-alignment-mode)
      (mojira-futon-alignment-refresh))
    (pop-to-buffer buffer)))

(provide 'mojira-futon-alignment)
;;; mojira-futon-alignment.el ends here
