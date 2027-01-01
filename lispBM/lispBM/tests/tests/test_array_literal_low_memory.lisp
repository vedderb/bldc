
;; Literals that use most of the free memory, and more than there is.

;; A literal with n elements that are 0 to 9 over and over again.
(defun literal-text (n) {
       (var txt (bufcreate (+ 3 (* 2 n) 3)))
       (bufcpy txt 0 "[| " 0 3)
       (looprange i 0 (/ n 10)
                  (bufcpy txt (+ 3 (* 20 i)) "0 1 2 3 4 5 6 7 8 9 " 0 20))
       (bufcpy txt (+ 3 (* 2 n)) "|]" 0 3)
       txt
       })

(defun read-ok (txt n) {
       (var res (trap (read txt)))
       (and (eq (car res) 'exit-ok)
            (= (length (ix res 1)) n)
            (= (ix (ix res 1) 511) 1)
            (= (ix (ix res 1) (- n 1)) 9))
       })

(def n 900)
(def txt (literal-text n))
(def filler nil)

(gc)

;; Leave 500 words of garbage right after a free block that is large
;; enough for the first part of the literal, and hardly anything else.
(def first-part (bufcreate (* 540 (word-size))))
(def garbage (bufcreate (* 500 (word-size))))
(def in-use (bufcreate (* 40 (word-size))))
(loopwhile (> (mem-longest-free) 60)
           (setq filler (cons (bufcreate (* 50 (word-size))) filler)))
(def first-part nil)
(gc)
(def garbage nil)

(def ok-after-gc (read-ok txt n))

;; Now there is no room for it
(gc)
(def in-the-way (bufcreate (* 540 (word-size))))
(def too-large '(exit-error out_of_memory))
(def ok-too-large (eq (trap (read txt)) too-large))

;; and no memory is lost when it does not fit. The context keeps the
;; channel of the first failed read, so compare with after that one.
(gc)
(def free-before (mem-num-free))
(looprange i 0 3
           (if (not-eq (trap (read txt)) too-large) (setq ok-too-large nil)))
(gc)
(def ok-free (= (mem-num-free) free-before))
(def in-the-way nil)
(def filler nil)
(gc)

;; It fits again.
(def ok-again (read-ok txt n))

(check (and ok-after-gc ok-too-large ok-free ok-again))
