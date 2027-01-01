;; A defrag-memory value nested in a global must make image-save abort (return nil).
;; A second save, after removing the offending bindings, must succeed.

(defun main () (if first-failed (print "SUCCESS") (print "FAILURE")))

(define dm (dm-create 1000))
(define bad (list 1 (dm-alloc dm 10) 2))
(define r1 (image-save))
(undefine 'bad)
(undefine 'dm)
(define first-failed (eq r1 nil))

(image-save)
