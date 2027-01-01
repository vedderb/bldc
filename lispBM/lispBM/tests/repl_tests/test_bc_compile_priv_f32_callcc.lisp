; bc-compile: a private f32 accumulator (FBOX_LOCAL + in-place FMA_LC_LOCAL)
; must not let an escaped value change when a continuation captured before
; the in-place updates is re-entered: the continuation holds a copy of the
; locals, so the returned value has to be a fresh box (FCOPY_LOCAL).

(define fbits-buf (bufcreate 4))
(defun fbits (f) {
  (bufset-f32 fbits-buf 0 f)
  (bufget-u32 fbits-buf 0)
})

(define kk nil)
(define grab (lambda () (call-cc (lambda (k) (setq kk k)))))

(defun acc-cc () {
  (var x 0.0f32)
  (grab)
  (looprange i 0 3 (setq x (+ (* x 2.0f32) 1.0f32)))
  x
})

(defun madd-cc (a) {
  (var s 0.5f32)
  (grab)
  (looprange i 0 3 (setq s (+ s (* a 0.25f32))))
  (list s)
})

(define v-saved nil)
(defun void-cc () {
  (looprange r 0 1 {
    (var x 0.0f32)
    (grab)
    (looprange i 0 3 (setq x (+ (* x 2.0f32) 1.0f32)))
    (setq v-saved (cons x v-saved))
  })
  nil
})

(define acc-cc (bc-compile acc-cc))
(define madd-cc (bc-compile madd-cc))
(define void-cc (bc-compile void-cc))

(define first-res nil)
(define first-bits nil)
(define n-entries 0)
(define last-res (progn
                   (var v (acc-cc))
                   (setq n-entries (+ n-entries 1))
                   (if (= n-entries 1) {
                       (setq first-res v)
                       (setq first-bits (fbits v))
                       })
                   (if (< n-entries 3) (kk nil) v)))

(define m-first nil)
(define m-bits nil)
(define m-entries 0)
(define m-last (progn
                 (var v (madd-cc 3.0f32))
                 (setq m-entries (+ m-entries 1))
                 (if (= m-entries 1) {
                     (setq m-first v)
                     (setq m-bits (fbits (car v)))
                     })
                 (if (< m-entries 3) (kk nil) v)))

(define v-entries 0)
(define v-first-bits nil)
(define v-first-box nil)
(progn
  (void-cc)
  (setq v-entries (+ v-entries 1))
  (if (= v-entries 1) {
      (setq v-first-box (car v-saved))
      (setq v-first-bits (fbits v-first-box))
      })
  (if (< v-entries 3) (kk nil) nil))

(if (and (eq (type-of acc-cc) 'type-bytecode)
         (eq (type-of madd-cc) 'type-bytecode)
         (eq (type-of void-cc) 'type-bytecode)
         (= n-entries 3)
         (= m-entries 3)
         (= v-entries 3)
         (= (fbits first-res) first-bits)
         (= first-bits (fbits 7.0f32))
         (= (fbits (car m-first)) m-bits)
         (= m-bits (fbits 2.75f32))
         (= (fbits v-first-box) v-first-bits)
         (= v-first-bits (fbits 7.0f32)))
    (print "SUCCESS")
    (progn
      (print (list n-entries (fbits first-res) first-bits last-res))
      (print (list m-entries (fbits (car m-first)) m-bits m-last))
      (print (list v-entries (fbits v-first-box) v-first-bits))
      (print "FAILURE")))
