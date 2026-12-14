; repl-args: -M 32768
; The bytecode VM caches global binding cells. Extensions that remove or
; replace them while compiled code runs, without leaving the VM, must not
; leave a stale binding in the cache.

(define gv 42)
(define gw 43)

(defun in-bucket (s l)
  (cond ((eq l nil) nil)
        ((eq (car (car l)) s) t)
        (t (in-bucket s (cdr l)))))

(defun find-ix (s) {
       (var r nil)
       (looprange i 0 256 (if (and (not r) (in-bucket s (env-get i))) (setq r i)))
       r })

(define ix-v (find-ix 'gv))
(define ix-w (find-ix 'gw))

; With another binding in front of gv in its bucket, env-drop unlinks gv
; in place instead of returning a new head.
(define n 0)
(loopwhile (eq (car (car (env-get ix-v))) 'gv) {
           (eval (list 'define (str2sym (str-merge "pad" (str-from-n n))) n))
           (setq n (+ n 1)) })

(defun drop-v () {
       (var a gv)
       (env-drop 'gv (env-get ix-v))
       (list a (trap gv)) })

(defun clear-w () {
       (var a gw)
       (env-set ix-w nil)
       (list a (trap gw)) })

(define drop-v (bc-compile drop-v))
(define clear-w (bc-compile clear-w))

(if (and (eq (type-of drop-v) 'type-bytecode)
         (eq (type-of clear-w) 'type-bytecode)
         (eq (drop-v) '(42 (exit-error variable_not_bound)))
         (eq (clear-w) '(43 (exit-error variable_not_bound))))
    (print "SUCCESS")
    (print "FAILURE"))
