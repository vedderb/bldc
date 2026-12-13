; Compiled shl, shr, bitwise-and, bitwise-or, bitwise-xor and bitwise-not:
; i28 fast paths, i28 wrap-around, other number types through the
; fundamentals and type errors. Each compiled function is checked against
; the interpreted original, one set of arguments at a time.

(defun bl (a b) (list (bitwise-and a b) (bitwise-or a b) (bitwise-xor a b)))
(defun sh (a n) (list (shl a n) (shr a n)))
(defun sr (a n) (shr a n))
(defun bn (a) (bitwise-not a))
; One byte of the CRC that VESC packets use
(defun crc (c x) {
        (setq c (bitwise-xor c (shl x 8)))
        (looprange b 0 8
                (setq c (bitwise-and 0xFFFF
                        (if (> (bitwise-and c 0x8000) 0) (bitwise-xor (shl c 1) 0x1021) (shl c 1)))))
        c
})
(defun crc-of (f n) {
        (var c 0)
        (looprange i 0 n (setq c (f c i)))
        c
})

(define bl-ref bl)
(define sh-ref sh)
(define sr-ref sr)
(define bn-ref bn)
(define crc-ref crc)

(define bl (bc-compile bl))
(define sh (bc-compile sh))
(define sr (bc-compile sr))
(define bn (bc-compile bn))
(define crc (bc-compile crc))

(define vals (list 0 1 -1 5 -7 255 134217727 -134217728 3u32 0xFFFFFFFFu32 -3i64 5u64 \#a))
; Left shifts of negative values are left out, as they are undefined in C
(define pos-vals (list 0 1 5 255 134217727 3u32 0xFFFFFFFFu32 5u64 \#a))
(define counts (list 0 1 3 8 27 2u32))

(define mismatches 0)
(defun miss () (setq mismatches (+ mismatches 1)))
(loopforeach a vals (loopforeach b vals (if (eq (bl a b) (bl-ref a b)) nil (miss))))
(loopforeach a pos-vals (loopforeach n counts (if (eq (sh a n) (sh-ref a n)) nil (miss))))
(loopforeach a vals (loopforeach n counts (if (eq (sr a n) (sr-ref a n)) nil (miss))))
(loopforeach a vals (if (eq (bn a) (bn-ref a)) nil (miss)))

(if (and (eq (type-of bl) 'type-bytecode) (eq (type-of sh) 'type-bytecode) (eq (type-of sr) 'type-bytecode)
         (eq (type-of bn) 'type-bytecode) (eq (type-of crc) 'type-bytecode)
         (= mismatches 0)
         (= (crc-of crc 256) (crc-of crc-ref 256))
         (= (crc-of crc 256) 32341)
         (eq (car (sh 134217727 1)) (shl 134217727 1)) ; wraps on 32-bit
         (eq (trap (bl 1.5 1)) (trap (bl-ref 1.5 1)))  ; type errors as interpreted
         (eq (trap (bn 1.5)) (trap (bn-ref 1.5))))
    (print "SUCCESS")
    (print "FAILURE"))
