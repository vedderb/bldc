
;; An array literal is read into a block of 16 words that is doubled
;; each time it is full. Read literals with one element less than what
;; fits in the block, exactly what fits, and one more.

;; Fill buf from start with num bytes that are src over and over again.
(defun repeat (buf start num src size)
  (loopwhile (> num 0) {
             (var n (if (< num size) num size))
             (bufcpy buf start src 0 n)
             (setq start (+ start n))
             (setq num (- num n))
             }))

;; The text of a literal with n elements that are 0 to 9 over and over again.
(defun literal-text (n open close) {
       (var len (- (buflen open) 1))
       (var txt (bufcreate (+ len (* 2 n) (buflen close))))
       (bufcpy txt 0 open 0 len)
       (repeat txt len (* 2 n) "0 1 2 3 4 5 6 7 8 9 " 20)
       (bufcpy txt (+ len (* 2 n)) close 0 (buflen close))
       txt
       })

(defun read-bytes (n) {
       (var expected (bufcreate n))
       (repeat expected 0 n [0 1 2 3 4 5 6 7 8 9] 10)
       (eq (read (literal-text n "[" "]")) expected)
       })

(defun read-values (n) {
       (var expected (mkarray n))
       (looprange i 0 n (setix expected i (mod i 10)))
       (eq (read (literal-text n "[| " "|]")) expected)
       })

(defun around (f n)
  (and (f (- n 1)) (f n) (f (+ n 1))))

(check (and (around read-bytes 2)
            (around read-bytes (word-size))
            (around read-bytes (* 16 (word-size)))
            (around read-bytes (* 32 (word-size)))
            (around read-bytes (* 64 (word-size)))
            (around read-bytes (* 256 (word-size)))
            (around read-values 2)
            (around read-values 16)
            (around read-values 32)
            (around read-values 64)
            (around read-values 256)))
