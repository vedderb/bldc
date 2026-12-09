; bufget-i32 gives all 32 bits. On 32-bit it gave only the low 28 bits,
; as values were encoded as i. Values that fit an i are still i.

(def b (bufcreate 4))

(defun round-trip (x) {
        (bufset-i32 b 0 x)
        (bufget-i32 b 0)
})

(defun round-trip-le (x) {
        (bufset-i32 b 0 x 'little-endian)
        (bufget-i32 b 0 'little-endian)
})

; Around the limits of 28 and 32 bits
(def xs (list 0 1 -1 134217727 -134217728 134217728i32 -134217729i32
              305419896i32 2147483647i32 -2147483648i32))

(if (and (foldl (lambda (acc x) (and acc (= (round-trip x) x) (= (round-trip-le x) x))) t xs)
         (progn (bufset-u32 b 0 0x7fffffffu32) (= (bufget-i32 b 0) 2147483647i32))
         (eq (type-of (round-trip 1000)) 'type-i))
    (print "SUCCESS")
    (print "FAILURE"))
