; repl-args: -M 131072
; Regression tests for bytecode VM safety fixes: built-in symbols past
; the end of their table and stray app-cont forms, deep apply into
; bytecode, curr_env across bytecode calls, and atomic pairing in the
; verifier.

; --- Special forms past SPECIAL_FORMS_END (0x118) and SYM_APP_CONT (0x111) ---
(define sf-end      (trap (apply (u2sym 0x119u) '(1))))
(define sf-max      (trap (apply (u2sym 0x1FFu) '(1))))
(define sf-app-cont (trap (apply (u2sym 0x111u) '(1))))
(define sf-eval     (trap (eval (list (u2sym 0x1FFu) 1))))
(define app-cont-eval (trap (eval (list (str2sym "[appcont]")))))
; Called from bytecode, through lbm_eval_apply_stacked
(defun call-it (f) (f 1))
(define call-it (bc-compile call-it))
(define sf-stacked (trap (call-it (u2sym 0x1FFu))))
(define sf-ok (and (eq sf-end        '(exit-error eval_error))
                   (eq sf-max        '(exit-error eval_error))
                   (eq sf-app-cont   '(exit-error eval_error))
                   (eq sf-eval       '(exit-error eval_error))
                   (eq app-cont-eval '(exit-error eval_error))
                   (eq (type-of call-it) 'type-bytecode)
                   (eq sf-stacked    '(exit-error eval_error))))

; --- Extension, fundamental and apply-fun symbols past their tables ---
(define big-ext    (trap ((u2sym 0x1FFFFu) 1)))
(define big-fund   (trap ((u2sym 0x2FFFFu) 1)))
(define big-appfun (trap (apply (u2sym 0x3FFFFu) '(1))))
(define tbl-ok (and (eq big-ext    '(exit-error eval_error))
                    (eq big-fund   '(exit-error eval_error))
                    (eq big-appfun '(exit-error eval_error))))

; --- Deep apply into bytecode ---
; Entering the VM from apply nested it on the C stack once per level.
; That overflows the eval thread in the -O0 coverage build; at -O2 the
; calls become sibling calls and the old code passes too.
(defun app-tail (n) (if (= n 0) 42 (apply app-tail (list (- n 1)))))
(defun app-rec  (n) (if (= n 0) 0 (+ 1 (apply app-rec (list (- n 1))))))
(define app-tail (bc-compile app-tail))
(define app-rec  (bc-compile app-rec))
(define app-tail-res (let ((me (self))) {
  (spawn 5000 (fn () (send me (app-tail 400))))
  (recv ((? v) v))
}))
(define app-rec-res (let ((me (self))) {
  (spawn 5000 (fn () (send me (app-rec 300))))
  (recv ((? v) v))
}))
(define app-ok (and (eq (type-of app-tail) 'type-bytecode)
                    (eq (type-of app-rec)  'type-bytecode)
                    (= app-tail-res 42)
                    (= app-rec-res 300)))

; --- The caller's local environment must not reach eval called from bytecode ---
(defun call1 (f a) (f a))
(define call1 (bc-compile call1))
(define env-leak-res (let ((secret 99)) (trap (call1 eval 'secret))))
(define env-ok (and (eq (type-of call1) 'type-bytecode)
                    (eq env-leak-res '(exit-error variable_not_bound))))

; --- Verifier rejects unpaired ATOMIC_BEGIN (38) / ATOMIC_END (39) ---
(define atom-open  (trap (bytecode [9 0 0 0 8 0 3 0 38 1 55] nil)))
(define atom-close (trap (bytecode [9 0 0 0 8 0 3 0 39 1 55] nil)))
; GET_LOCAL 0 (16 0), JMP_NIL +1 (33 1 0), ATOMIC_BEGIN (38), PUSH_NIL (1),
; RETURN (55): the two paths reach PUSH_NIL in and out of the atomic block.
(define atom-branch (trap (bytecode [9 1 1 0 8 0 8 0 16 0 33 1 0 38 1 55] nil)))
(define atom-ok (and (eq atom-open   '(exit-error eval_error))
                     (eq atom-close  '(exit-error eval_error))
                     (eq atom-branch '(exit-error eval_error))))

(if (and sf-ok tbl-ok app-ok env-ok atom-ok)
    (print "SUCCESS")
    (print "FAILURE"))
