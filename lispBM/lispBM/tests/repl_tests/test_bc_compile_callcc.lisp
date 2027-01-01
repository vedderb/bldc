; call-cc captured while bytecode frames are on the stack: re-entering
; the continuation resumes the compiled code, escaping leaves it.

(define kk nil)
(define grab (lambda (x) (call-cc (lambda (k) { (setq kk k) x }))))
(defun inc-grab (x) (+ (grab x) 1))
(define inc-grab (bc-compile inc-grab))

(define cnt 0)
(define res (progn
              (var v (inc-grab 5))
              (setq cnt (+ cnt 1))
              (if (< cnt 3) (kk (* v 10)) v)))

(define grab (lambda (x) (kk 42)))
(define esc (call-cc (lambda (k) { (setq kk k) (inc-grab 5) })))

(if (and (eq (type-of inc-grab) 'type-bytecode) (eq res 611) (eq esc 42))
    (print "SUCCESS")
    (print "FAILURE"))
