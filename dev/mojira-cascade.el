;;; mojira-cascade.el --- Browse Cascade Live's generated graph -*- lexical-binding: t; -*-

(require 'json)
(require 'tabulated-list)
(require 'subr-x)

(defgroup mojira-cascade nil "Cascade Live dispatch browser." :group 'tools)

(defcustom mojira-cascade-manifest-file
  (expand-file-name "~/storage/cascade-live/cascade-live.dispatch.json")
  "Manifest emitted beside cascade-live.html by its generator."
  :type 'file :group 'mojira-cascade)

(defvar-local mojira-cascade--code nil)
(defvar-local mojira-cascade--data nil)

(defun mojira-cascade--read ()
  (unless (file-readable-p mojira-cascade-manifest-file)
    (user-error "Cascade dispatch manifest is not readable: %s" mojira-cascade-manifest-file))
  (let ((json-object-type 'alist) (json-array-type 'list) (json-key-type 'string))
    (json-read-file mojira-cascade-manifest-file)))

(defun mojira-cascade--get (key object) (alist-get key object nil nil #'string=))

(defun mojira-cascade-codes ()
  "Return every generated Cascade shortcode, including its facets."
  (when (file-readable-p mojira-cascade-manifest-file)
    (ignore-errors
      (let* ((data (mojira-cascade--read)) (paths (mojira-cascade--get "paths" data))
             (facets (mapcar #'car (mojira-cascade--get "facets" data)))
             (bases (cons "C" (mapcar #'car paths))) out)
        (dolist (base bases)
          (push base out)
          (when (assoc base paths)
            (dolist (facet facets) (push (concat base " " facet) out))))
        (delete-dups out)))))

(defun mojira-cascade-label (code)
  "Return a human-readable label for generated Cascade CODE."
  (let* ((data (ignore-errors (mojira-cascade--read)))
         (paths (and data (mojira-cascade--get "paths" data)))
         (nodes (and data (mojira-cascade--get "nodes" data)))
         (facet (and (string-match " \\([mceg]\\)\\'" code) (match-string 1 code)))
         (base (if facet (substring code 0 (match-beginning 0)) code))
         (id (cdr (assoc base paths))) (node (and id (cdr (assoc id nodes))))
         (facet-name (and facet (mojira-cascade--get facet (mojira-cascade--get "facets" data)))))
    (cond ((equal code "C") "Cascade Live")
          (node (concat (mojira-cascade--get "title" node)
                        (if facet-name (format " · %s" facet-name) "")))
          (t code))))

(defun mojira-cascade--row (n item)
  (let* ((text (or (mojira-cascade--get "text" item) ""))
         (pieces (mojira-cascade--get "pieces" item))
         (target (seq-some (lambda (piece) (mojira-cascade--get "target" piece)) pieces)))
    (list (number-to-string n)
          (vector (number-to-string n) (if target "relation" "record") text (or target "")))))

(defun mojira-cascade--entries (data code)
  (let* ((paths (mojira-cascade--get "paths" data))
         (nodes (mojira-cascade--get "nodes" data))
         (facet (and (string-match " \\([mceg]\\)\\'" code) (match-string 1 code)))
         (base (if facet (substring code 0 (match-beginning 0)) code))
         (id (cdr (assoc base paths))) (node (and id (cdr (assoc id nodes)))))
    (cond
     ((equal code "C")
      (cl-loop for path in paths when (= (length (split-string (car path))) 2)
               collect (list (car path) (vector (car path) "layer" (mojira-cascade-label (car path)) (cdr path)))))
     ((not node) (user-error "No Cascade node for ※ %s" code))
     (facet
      (let* ((field (mojira-cascade--get facet (mojira-cascade--get "facets" data)))
             (items (or (mojira-cascade--get field node) nil)))
        (if (equal field "sources")
            (cl-loop for item in items for n from 1 collect
                     (list (number-to-string n) (vector (number-to-string n) "source" item "")))
          (cl-loop for item in items for n from 1 collect (mojira-cascade--row n item)))))
     (t
      (let* ((prefix (concat base " "))
             (children
              (cl-loop for path in paths
                       when (and (string-prefix-p prefix (car path))
                                 (= (length (split-string (car path)))
                                    (1+ (length (split-string base)))))
                       collect (list (car path) (vector (car path) "child" (mojira-cascade-label (car path)) (cdr path))))))
        (or children
            (cl-loop for facet in '("m" "c" "e" "g")
                     for facet-code = (concat base " " facet)
                     collect (list facet-code
                                   (vector facet-code "facet" (mojira-cascade-label facet-code) id)))))))))

(defun mojira-cascade-refresh ()
  (interactive)
  (setq mojira-cascade--data (mojira-cascade--read)
        tabulated-list-entries (mojira-cascade--entries mojira-cascade--data mojira-cascade--code))
  (setq header-line-format
        (format " %s — generated %s — source %s"
                (mojira-cascade-label mojira-cascade--code)
                (or (mojira-cascade--get "generated_at" mojira-cascade--data) "?")
                (or (mojira-cascade--get "source" mojira-cascade--data) "?")))
  (tabulated-list-print t))

(define-derived-mode mojira-cascade-mode tabulated-list-mode "※ Cascade"
  "Browse the graph emitted by Cascade Live."
  (setq tabulated-list-format [("Code" 18 t) ("Kind" 10 t) ("Title / record" 60 t) ("Target" 24 t)]
        tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun mojira-cascade-open (code)
  "Open generated Cascade shortcode CODE."
  (interactive "sCascade code: ")
  (let ((buffer (get-buffer-create (format "*※ %s*" code))))
    (pop-to-buffer buffer)
    (mojira-cascade-mode)
    (setq mojira-cascade--code code)
    (mojira-cascade-refresh)))

(provide 'mojira-cascade)
;;; mojira-cascade.el ends here
