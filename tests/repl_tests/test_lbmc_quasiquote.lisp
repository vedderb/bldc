; Functions with quasiquotation. lbmc does not expand it as the reader
; does, so run_compiled_tests.sh leaves them interpreted; compiled, ` and
; ,b would be read as symbols.

(def b '(+ 1 2))
(defun f (x) (eval `(+ x ,b)))
(defun g (xs) `(a ,@xs b))
(defun h (n) (+ n 1))

(if (and (eq (f 1) 4)
         (eq (g '(1 2)) '(a 1 2 b))
         (eq (h 1) 2))
    (print "SUCCESS")
    (print "FAILURE"))
