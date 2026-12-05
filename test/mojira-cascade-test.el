;;; mojira-cascade-test.el --- Tests for generated Cascade dispatch -*- lexical-binding: t; -*-

(require 'ert)
(load-file (expand-file-name "../dev/mojira-cascade.el"
                             (file-name-directory (or load-file-name buffer-file-name))))
(load-file (expand-file-name "../dev/mojira-dispatch.el"
                             (file-name-directory (or load-file-name buffer-file-name))))

(defconst mojira-cascade-test-json
  "{\"schema\":\"cascade-dispatch/v1\",\"generated_at\":1,\"source\":\"cascade-live.html\",\"paths\":{\"C f\":\"futon\",\"C f w\":\"step-PERCEIVE\"},\"nodes\":{\"futon\":{\"title\":\"FUTON\"},\"step-PERCEIVE\":{\"title\":\"Notice\",\"missions\":[],\"sources\":[\"harness-map.json\"],\"evidence\":[],\"gaps\":[{\"text\":\"No mission relation\",\"gap\":true}]}},\"facets\":{\"m\":\"missions\",\"c\":\"sources\",\"e\":\"evidence\",\"g\":\"gaps\"}}")

(defmacro mojira-cascade-test-with-manifest (&rest body)
  `(let ((file (make-temp-file "cascade-dispatch-" nil ".json")))
     (unwind-protect
         (progn (with-temp-file file (insert mojira-cascade-test-json))
                (let ((mojira-cascade-manifest-file file)) ,@body))
       (delete-file file))))

(ert-deftest mojira-cascade-codes-and-labels-come-from-manifest ()
  (mojira-cascade-test-with-manifest
   (should (member "C f w" (mojira-cascade-codes)))
   (should (member "C f w g" (mojira-cascade-codes)))
   (should-not (member "C f watch" (mojira-cascade-codes)))
   (should (equal "Notice" (mojira-cascade-label "C f w")))
   (should (equal "Notice · gaps" (mojira-cascade-label "C f w g")))))

(ert-deftest mojira-cascade-w-opens-facets-and-gap ()
  (mojira-cascade-test-with-manifest
   (let ((data (mojira-cascade--read)))
     (should (= 4 (length (mojira-cascade--entries data "C f w"))))
     (should (equal "No mission relation"
                    (aref (cadr (car (mojira-cascade--entries data "C f w g"))) 2))))))

(ert-deftest mojira-dispatch-routes-generated-cascade-code ()
  (mojira-cascade-test-with-manifest
   (let (opened)
     (cl-letf (((symbol-function 'mojira-cascade-open) (lambda (code) (setq opened code))))
       (mojira-dispatch "C f w")
       (should (equal opened "C f w"))))))

(provide 'mojira-cascade-test)
;;; mojira-cascade-test.el ends here
