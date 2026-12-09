; bufget and bufset with indices that, converted to u32, are close to its
; maximum. index + size - 1 wrapped around for those on 32-bit, so they
; passed the bounds check and accessed bytes before the array.

(def b (bufcreate 8))

(def getters (list bufget-u8 bufget-i8 bufget-u16 bufget-i16 bufget-u24
                   bufget-u32 bufget-i32 bufget-f32))
(def setters (list bufset-u8 bufset-i8 bufset-u16 bufset-i16 bufset-u24
                   bufset-u32 bufset-i32 bufset-f32))

(defun range-error (f args) (eq (trap (apply f args)) '(exit-error eval_error)))

(defun all (f xs) (foldl (lambda (acc x) (and acc (f x))) t xs))

(def bad-idxs (list -1 -2 -3 8 100))

(if (and (all (lambda (f) (all (lambda (i) (range-error f (list b i))) bad-idxs)) getters)
         (all (lambda (f) (all (lambda (i) (range-error f (list b i 1))) bad-idxs)) setters)
         ; The last index where each size fits
         (eq (bufget-u16 b 6) 0)
         (eq (bufset-u32 b 4 1) t)
         (range-error bufget-u16 (list b 7))
         (range-error bufset-u32 (list b 5 1)))
    (print "SUCCESS")
    (print "FAILURE"))
