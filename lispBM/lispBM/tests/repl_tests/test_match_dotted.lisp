; match with a pattern after a dot, as in (ok . _), compiled by lbmc

(defun unwrap (r)
  (match r
    ((ok . _) (cdr r))
    ((some . (? x)) x)
    ((a b . (c)) 'abc)
    (_ 'other)))

(defun run () (list (unwrap '(ok . 5)) (unwrap '(ok 1 2)) (unwrap '(some . 3)) (unwrap '(some))
                    (unwrap '(a b c)) (unwrap '(a b c d)) (unwrap 'ok) (unwrap nil)))

(if (eq (run) '(5 (1 2) 3 nil abc other other other))
    (print "SUCCESS")
    (print "FAILURE"))
