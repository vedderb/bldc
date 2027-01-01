
(defun f (x) (let ((hidden 1)) x))
(defun g () (let ((lim 10)) (match (f 5) ((? a) (> a 100) 'big) ((? b) (+ b lim)))))

(define a 'outer)

(if (and (= (g) 15)
         (eq (match 5 ((? a) (> a 100) 'big) (_ a)) 'outer))
    (print "SUCCESS")
    (print "FAILURE"))
