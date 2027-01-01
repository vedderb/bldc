;; A custom value bound directly to a global must make image-save abort (return nil).
;; A second save, after removing the offending binding, must succeed.

(defun main () (if first-failed (print "SUCCESS") (print "FAILURE")))

(define bad (f-open "/dev/null" "w"))
(define r1 (image-save))
(undefine 'bad)
(define first-failed (eq r1 nil))

(image-save)
