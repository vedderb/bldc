;; A custom value nested in a global must make image-save abort (return nil).
;; A second save, after removing the offending binding, must succeed.

(defun main () (if first-failed (print "SUCCESS") (print "FAILURE")))

(define bad (list 1 (f-open "/dev/null" "w") 2))
(define r1 (image-save))
(undefine 'bad)
(define first-failed (eq r1 nil))

(image-save)
