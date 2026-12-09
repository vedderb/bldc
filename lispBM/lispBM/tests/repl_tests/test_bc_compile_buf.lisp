; bufget and bufset that the compiler inlines, against the extensions
; themselves (called through apply, which is never inlined): every type,
; edge values, flash arrays, the forms that are not inlined and the cases
; where the VM must fall back to the extension.

(def b (bufcreate 8))
(def fb [1 2 3 255 128 0x7f 0xff 0xfe])

(defun get-u8 (a i) (bufget-u8 a i))
(defun get-i8 (a i) (bufget-i8 a i))
(defun get-u16 (a i) (bufget-u16 a i))
(defun get-i16 (a i) (bufget-i16 a i))
(defun set-u8 (a i v) (bufset-u8 a i v))
(defun set-i8 (a i v) (bufset-i8 a i v))
(defun set-u16 (a i v) (bufset-u16 a i v))
(defun set-i16 (a i v) (bufset-i16 a i v))
(defun get-f32 (a i) (bufget-f32 a i))
(defun set-f32 (a i v) (bufset-f32 a i v))
(defun get-u16-le (a i) (bufget-u16 a i 'little-endian))
(defun set-u16-le (a i v) (bufset-u16 a i v 'little-endian))
; In a non-tail position, as in loops
(defun sum-u8 (a n) {
        (var s 0)
        (looprange i 0 n (setq s (+ s (bufget-u8 a i))))
        s
})

(defun same (f ext args) (eq (trap (apply f args)) (trap (apply ext args))))

(def getters (list (cons get-u8 bufget-u8) (cons get-i8 bufget-i8)
                   (cons get-u16 bufget-u16) (cons get-i16 bufget-i16)
                   (cons get-f32 bufget-f32)))
(def setters (list (cons set-u8 bufset-u8) (cons set-i8 bufset-i8)
                   (cons set-u16 bufset-u16) (cons set-i16 bufset-i16)
                   (cons set-f32 bufset-f32)))

; Indices in range, at the end, out of range and not integers. Not negative:
; the extensions read and write before the array for those on 32-bit.
(def idxs (list 0 1 6 7 8 100 2.0 'a))

; Floats where the extensions' frexpf/ldexpf conversion differs from the
; IEEE bits: subnormals, below 1.5e-38, -0.0, infinities and NaN
(defun halve (x n) (if (= n 0) x (halve (/ x 2.0) (- n 1))))
(def fbits (bufcreate 4))
(bufset-u32 fbits 0 0x7f800000u32)
(def inf (bufget-f32 fbits 0))
(def fvals (list 1.5 -2.25 0.0 (* -1.0 0.0) (halve 1.0 125) (halve 1.0 126) (halve -1.0 126)
                 (halve 1.0 130) (halve 1.0 149) inf (- 0.0 inf) (sqrt -1.0) 3.4e38))

(def vals (append (list 0 1 127 128 255 256 -1 -128 -129 32767 32768 65535 65536 -32768) fvals))

; Bit patterns read as f32: zeros, subnormals, the smallest normal, normal
; numbers, the largest finite, infinities and NaNs
(def fpat (bufcreate 52))
(looprange i 0 13
           (bufset-u32 fpat (* i 4)
                       (ix (list 0 0x80000000u32 1 0x80000001u32 0x007fffff 0x00800000
                                 0x3f800000 0xbfc00000u32 0x7f7fffff 0x7f800000
                                 0xff800000u32 0x7fc00000 0x7f800001)
                           i)))

(defun check-f32-gets ()
  (foldl (lambda (acc i) (and acc (same get-f32 bufget-f32 (list fpat (* i 4)))))
         t (range 13)))

(defun check-gets (a)
  (foldl (lambda (acc fe)
           (and acc (foldl (lambda (acc i) (and acc (same (car fe) (cdr fe) (list a i)))) t idxs)))
         t getters))

; Result and buffer contents after calling f on b, starting from zeros
(defun set-res (f i v) {
        (bufclear b)
        (var r (trap (f b i v)))
        (list r (bufget-u32 b 0) (bufget-u32 b 4))
})

(defun check-sets ()
  (foldl (lambda (acc fe)
           (and acc
                (foldl (lambda (acc i)
                         (and acc (foldl (lambda (acc v)
                                           (and acc (eq (set-res (car fe) i v) (set-res (cdr fe) i v))))
                                         t vals)))
                       t idxs)))
         t setters))

(bufclear b)
(looprange i 0 8 (bufset-u8 b i (* i 37)))

(if (and (check-gets b)
         (check-gets fb)
         (check-gets 'not-an-array)
         (check-sets)
         (check-f32-gets)
         (same set-u8 bufset-u8 (list fb 0 1))    ; flash arrays are read only
         (same get-u16-le bufget-u16 (list fb 2 'little-endian))
         (progn (set-u16-le b 0 0x1234) (= (bufget-u8 b 0) 0x34))
         (= (sum-u8 fb 8) (+ 1 2 3 255 128 0x7f 0xff 0xfe)))
    (print "SUCCESS")
    (print "FAILURE"))
