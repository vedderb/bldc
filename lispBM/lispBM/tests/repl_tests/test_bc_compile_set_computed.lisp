; bc-compile: set and setvar with a computed symbol set globals, as in the
; interpreter, also when an interpreted caller has a local of that name.
; A function that quotes the name of one of its locals is left to the interpreter.

(define v0 0)
(define v1 0)
(define v2 0)

(defun set-ix (i x) (set (ix '(v0 v1 v2) i) x))
(defun setvar-sym (s x) (setvar s (* x 2)))
(defun caller () (let ((v1 5)) { (set-ix 1 7) v1 }))
(defun set-local (x) { (var a 0) (set (car '(a)) x) a })

(defun run () {
  (set-ix 0 1)
  (setvar-sym 'v2 3)
  (list (caller) v0 v1 v2 (set-local 9))
})

(define interpreted (run))
(setq v0 0) (setq v1 0) (setq v2 0)

(define set-ix     (bc-compile set-ix))
(define setvar-sym (bc-compile setvar-sym))
(define set-local  (bc-compile set-local))

(define compiled
  (and (eq (type-of set-ix) 'type-bytecode) (eq (type-of setvar-sym) 'type-bytecode) (eq (car set-local) 'closure)))

(if (and compiled
         (eq interpreted '(5 1 7 6 9))
         (eq (run) interpreted))
    (print "SUCCESS")
    (print "FAILURE"))
