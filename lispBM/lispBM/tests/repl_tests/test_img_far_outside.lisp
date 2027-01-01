; Drawing with huge or infinite numbers has to end quickly, and what is in the image
; has to be right.

(define w 60)
(define h 40)
(define far 2000000000)
(define inf (* 1.0e38 1.0e38))

(defun same (a b)
  (let ((res t))
    (progn
      (loopfor y 0 (< y h) (+ y 1)
        (loopfor x 0 (< x w) (+ x 1)
          (if (not-eq (img-getpix a x y) (img-getpix b x y)) (setq res nil))))
      res)))

(defun draw (f)
  (let ((img (img-buffer 'indexed4 w h)))
    (progn (f img) img)))

(define ok t)
(defun test (name a b)
  (if (not (same (draw a) (draw b)))
      (progn (print "Wrong: " name) (setq ok nil))))

(define nothing (lambda (i) nil))
(define all (lambda (i) (img-clear i 1)))

; First, as the pattern of dotted lines continues in the next one. The resolution is
; limited to 65535.
(test "arc resolution"
  (lambda (i) (img-arc i 30 20 15 0 90 1 '(dotted 1 0) (list 'resolution far)))
  (lambda (i) (img-arc i 30 20 15 0 90 1 '(dotted 1 0) '(resolution 65535))))

(test "line"
  (lambda (i) (img-line i 0 0 far far 1))
  (lambda (i) (img-line i 0 0 70 70 1)))
(test "line from both sides"
  (lambda (i) (img-line i -1000000 10 1000000 10 1))
  (lambda (i) (img-line i 0 10 70 10 1)))
(test "line that misses"
  (lambda (i) (img-line i far 0 far far 1))
  nothing)
(test "thick line"
  (lambda (i) (img-line i 10 10 20 20 1 (list 'thickness far)))
  all)
(test "dotted thick line"
  (lambda (i) (img-line i 10 10 20 20 1 (list 'thickness far) '(dotted 3 3)))
  all)
(test "rectangle"
  (lambda (i) (img-rectangle i 5 5 far far 1))
  (lambda (i) (img-rectangle i 5 5 200 200 1)))
(test "rectangle around"
  (lambda (i) (img-rectangle i -10 -10 far far 1))
  nothing)
(test "thick rectangle"
  (lambda (i) (img-rectangle i 5 5 far far 1 (list 'thickness far)))
  (lambda (i) (img-rectangle i 5 5 200 200 1 '(filled))))
(test "filled rectangle"
  (lambda (i) (img-rectangle i 0 0 far far 1 '(filled)))
  all)
(test "filled rectangle from outside"
  (lambda (i) (img-rectangle i -60000 -60000 60020 60010 1 '(filled)))
  (lambda (i) (img-rectangle i 0 0 20 10 1 '(filled))))
(test "filled rectangle from far outside"
  (lambda (i) (img-rectangle i -100000 -1000000 200000 1000010 1 '(filled)))
  (lambda (i) (img-rectangle i 0 0 60 10 1 '(filled))))
(test "rounded rectangle"
  (lambda (i) (img-rectangle i 5 5 far far 1 '(rounded 10)))
  (lambda (i) (img-rectangle i 5 5 200 200 1 '(rounded 10))))
(test "filled rounded rectangle"
  (lambda (i) (img-rectangle i 5 5 far far 1 '(filled) '(rounded 10)))
  (lambda (i) (img-rectangle i 5 5 200 200 1 '(filled) '(rounded 10))))
(test "circle"
  (lambda (i) (img-circle i 30 20 far 1))
  nothing)
(test "thick circle"
  (lambda (i) (img-circle i 30 20 far 1 '(thickness 5)))
  nothing)
(test "filled circle"
  (lambda (i) (img-circle i 30 20 far 1 '(filled)))
  all)
(test "circle far away"
  (lambda (i) (img-circle i far far 50 1 '(filled)))
  nothing)
(test "triangle"
  (lambda (i) (img-triangle i 0 0 100000 0 0 100000 1 '(filled)))
  all)
(test "arc radius"
  (lambda (i) (img-arc i 30 20 far 0 90 1))
  nothing)
(test "sector radius"
  (lambda (i) (img-circle-sector i 30 20 far 0 90 1 '(filled)))
  (lambda (i) (img-circle-sector i 30 20 200 0 90 1 '(filled))))

; Text and blits
(define src (img-buffer 'indexed2 10 8))
(img-circle src 5 4 3 1)

(test "text with a huge magnification"
  (lambda (i) (img-text i 30 20 1 0 "Hi" '(magnify 100000)))
  (lambda (i) (img-text i 30 20 1 0 "Hi" '(magnify 1000))))
(test "text up with a huge magnification"
  (lambda (i) (img-text i 30 20 1 0 "Hi" '(magnify 2000000000) 'up))
  (lambda (i) (img-text i 30 20 1 0 "Hi" '(magnify 1000) 'up)))
(test "blit with a huge clip"
  (lambda (i) (img-blit i src 20 10 -1 '(clip -1000000 -1000000 2000000 2000000)))
  (lambda (i) (img-blit i src 20 10 -1)))
(test "tiled blit with a huge clip"
  (lambda (i) (img-blit i src 3 2 -1 '(tile) '(clip 10 5 1000000 1000000)))
  (lambda (i) (img-blit i src 3 2 -1 '(tile) '(clip 10 5 50 35))))
(test "scaled blit with a huge clip"
  (lambda (i) (img-blit i src 3 2 -1 '(scale 2.5) '(clip 0 -2000000000 1000000 2000000030)))
  (lambda (i) (img-blit i src 3 2 -1 '(scale 2.5) '(clip 0 0 60 30))))
(test "rotated blit with a huge clip"
  (lambda (i) (img-blit i src 30 10 -1 '(rotate 5 4 30) '(scale 3) '(clip -1000000 -1000000 2000000 2000000)))
  (lambda (i) (img-blit i src 30 10 -1 '(rotate 5 4 30) '(scale 3) '(clip 0 0 60 40))))

; A thousand turns and 90 degrees: 45 degrees is on the arc, 225 degrees is not
(define arc (draw (lambda (i) (img-arc i 30 20 15 0 360090 1 '(thickness 4)))))
(if (or (= (img-getpix arc 39 29) 0) (!= (img-getpix arc 21 11) 0)) (setq ok nil))

; These only have to end
(draw (lambda (i) (progn
  (img-arc i 30 20 15 0 1.0e10 1 '(thickness 4))
  (img-arc i 30 20 15 0 inf 1)
  (img-circle-sector i 30 20 15 (- inf) 30 1)
  (img-circle-segment i 30 20 15 inf (- inf inf) 1 '(filled))
  (img-line i far 20000 100 -30000 1 (list 'thickness far))
  (img-triangle i 0 -2147483648i32 8388608 2147483647i32 50 50 1 '(filled)))))

; Positions do not start over after 16 bits
(test "pixel"
  (lambda (i) (progn (img-setpix i 65536 0 1) (img-setpix i 0 -65536 1)))
  nothing)
(if (!= (img-getpix (draw all) 65536 0) 0) (setq ok nil))

(if ok (print "SUCCESS") (print "FAILURE"))
