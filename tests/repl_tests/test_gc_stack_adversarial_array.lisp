;; Array counterpart to test_gc_stack_adversarial.lisp /
;; test_gc_stack_adversarial_circular.lisp: instead of a car-leaning
;; cons structure, this builds a chain of nested single-element lisp
;; arrays (mkarray), each containing the next as its only element.
;;
;; Marking a lisp array pushes the array itself back onto the GC mark
;; stack as bookkeeping before descending into its next unvisited
;; element (see lbm_gc_mark_phase's LBM_TYPE_LISPARRAY case in
;; src/heap.c), so a chain of nested arrays this deep exhausts the
;; same fixed-size GC mark stack (GC_STACK_SIZE in repl/repl.c) that
;; the cons-based adversarial tests target - just via array bookkeeping
;; pushes instead of cons cdr pushes.
;;
;; Unlike the original cons-based tests, this one is expected to
;; SUCCEED: the GC mark stack now falls back to the Deutsch-Schorr-Waite
;; pointer-reversal marker (lbm_gc_mark_phase_ptr_rev /
;; lbm_ptr_rev_trav) when a push fails, both for the cons cdr case and
;; for this array bookkeeping case, so a stack-exhausting nested-array
;; structure now marks and GCs correctly instead of hitting
;; lbm_critical_error(). This test exists to guard that fallback path
;; specifically for arrays, since the cons and array paths were fixed
;; separately.
(define n 300)
(define top (mkarray 1))
(define cur top)
(loop ((i 0) (cur top)) (< i n) {
  (define nxt (mkarray 1))
  (setix cur 0 nxt)
  (setq cur nxt)
  (setq i (+ i 1))
})

(gc)

(print "SUCCESS")
