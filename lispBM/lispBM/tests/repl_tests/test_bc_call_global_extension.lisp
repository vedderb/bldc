; Calls to extensions in functions that are interpreted here and compiled
; by run_compiled_tests.sh. lbmc there does not know the extensions, so
; their calls are CALL_GLOBAL, which the VM calls directly when not in tail
; position: results, errors raised by the extension and blocking.

(def buf (bufcreate 16))

(defun fill-sum (n) {
        (var s 0)
        (looprange i 0 n (bufset-u8 buf i (* i 3)))
        (looprange i 0 n (setq s (+ s (bufget-u8 buf i))))
        s
})

; In tail position the extension is still applied in the evaluator
(defun tail-get (i) (bufget-u8 buf i))

(defun bad-get () (+ 1 (bufget-u8 buf 100)))

(def m (mutex-create))

; mutex-lock blocks until the main thread unlocks m
(defun locked-add (a b) {
        (mutex-lock m)
        (var r (+ a b))
        (mutex-unlock m)
        r
})

(defun worker (p) (send p (locked-add 2 3)))

(mutex-lock m)
(spawn worker (self))
(sleep 0.1)
(mutex-unlock m)
(define blocked-res (recv-to 2.0 ((? x) x) (timeout 'timeout)))

(if (and (= (fill-sum 16) 360)
         (= (tail-get 5) 15)
         (eq (trap (bad-get)) '(exit-error eval_error))
         (= blocked-res 5))
    (print "SUCCESS")
    (print "FAILURE"))
