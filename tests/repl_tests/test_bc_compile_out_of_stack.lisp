; repl-args: -M 32768
; bc-compile: bytecode that runs out of stack stops with out_of_stack, whichever
; push reaches the end of the stack. Each function runs in threads with every
; stack size in a range, so that the end falls on each push of its recursion.
; The wide functions push more than the verifier allows (115), so they run in
; the checked VM.

(defun rec (n) (+ 1 (rec (+ n 1))))
; Created with eval so that they stay interpreted closures even when this file
; is itself compiled with lbmc (run_compiled_tests.sh).
(define via (eval '(lambda (n) (+ 1 (rec-via (+ n 1))))))
(defun rec-via (n) (+ 1 (via n)))
(define w-via (eval '(lambda (n) (wide-via (+ n 1)))))

(defun wide (call) {
       (var e (list call))
       (looprange i 0 120 (setq e (cons 'n e)))
       (list 'lambda '(n) (cons 'list e))
       })

(define rec      (bc-compile rec))
(define rec-via  (bc-compile rec-via))
(define wide-rec (bc-compile (eval (wide '(wide-rec (+ n 1))))))
(define wide-via (bc-compile (eval (wide '(w-via n)))))

(define compiled
  (and (eq (type-of rec) 'type-bytecode) (eq (type-of rec-via) 'type-bytecode)
       (eq (type-of wide-rec) 'type-bytecode) (eq (type-of wide-via) 'type-bytecode)))

(defun run (f size) {
       (spawn-trap size f 0)
       (recv ((exit-error (? t) (? e)) e)
             ((exit-ok (? t) (? v)) 'exit-ok))
       })

; The errors of all runs, each once.
(defun sweep (f from to) {
       (var res nil)
       (loopfor s from (< s to) (+ s 1) {
                (var r (run f s))
                (if (not (member r res)) (setq res (cons r res)))
                })
       res })

(if (and compiled
         (eq (sweep rec 20 200) '(out_of_stack))
         (eq (sweep rec-via 20 200) '(out_of_stack))
         (eq (sweep wide-rec 20 400) '(out_of_stack))
         (eq (sweep wide-via 20 400) '(out_of_stack)))
    (print "SUCCESS")
    (print "FAILURE"))
