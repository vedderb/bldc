; repl-args: -M 32768
; An extension that is registered pure does not make a loop in RAM
; check its bytecode again after each call: the loop runs about as fast
; as the same loop in flash, which is never checked again.

(defun st-loop (n) {
  (var s 0) (var a 1)
  (loopfor i 0 (< i n) (+ i 1) {
    (setq a (+ (* a 3) (mod i 7)))
    (if (> a 100000) (setq a (- a 99991)))
    (if (> (systime) 0) (setq s (+ s 1)))
    (setq s (+ s (mod a 3)))
  })
  s
})
(define st-loop (bc-compile st-loop))
(define ram-loop st-loop)
(define flash-loop (list 'bytecode (ix st-loop 1) (ix st-loop 2) (ix st-loop 3)))
(move-to-flash flash-loop)

(defun best (f) {
  (var b 1000000.0)
  (looprange k 0 5 {
    (var t0 (systime))
    (f 20000)
    (var dt (secs-since t0))
    (if (< dt b) (setq b dt))
  })
  b
})

(define t-ram (best ram-loop))
(define t-flash (best flash-loop))
(define ratio (/ t-ram t-flash))
(print (list (ram-loop 1000) (flash-loop 1000) t-ram t-flash ratio))

(if (and (= (ram-loop 1000) (flash-loop 1000))
         (< ratio 2.0))
    (print "SUCCESS")
    (print "FAILURE"))
