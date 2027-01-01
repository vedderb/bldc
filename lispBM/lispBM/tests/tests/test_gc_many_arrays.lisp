
;; The GC frees many small arrays in a row. All of the memory they had
;; must be there for one large array after that.

(define arrs (mkarray 150))

(defun fill ()
  (looprange i 0 150 (setix arrs i (bufcreate (+ 1 (mod i 30))))))

(gc)
(define free-before (mem-num-free))
(define longest-before (mem-longest-free))

(define ok t)
(looprange n 0 10 {
           (fill)
           (if (>= (mem-num-free) free-before) (setq ok nil))
           (looprange i 0 150 (setix arrs i nil))
           (gc)
           (if (not (= (mem-num-free) free-before)) (setq ok nil))
           (if (not (= (mem-longest-free) longest-before)) (setq ok nil))
           (var large (bufcreate (* (word-size) (- longest-before 10))))
           (if (not (= (buflen large) (* (word-size) (- longest-before 10)))) (setq ok nil))
           (setq large nil)
           (gc)
           })

(check ok)
