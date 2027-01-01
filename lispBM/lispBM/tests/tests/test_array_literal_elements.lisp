
;; The elements of these literals need memory of their own while the
;; literal is read, so it cannot always grow in place.

(define a [| "s0" [0 1 2] (0 a) 0.5 "s1" [1 2 3] (1 b) 1.5
             "s2" [2 3 4] (2 c) 2.5 "s3" [3 4 5] (3 d) 3.5
             "s4" [4 5 6] (4 e) 4.5 "s5" [5 6 7] (5 f) 5.5
             "s6" [6 7 8] (6 g) 6.5 "s7" [7 8 9] (7 h) 7.5
             "a longer string than the ones before" [| |] nil [] 100u32 |])

(define a-ok (and (= (length a) 37)
                  (eq (ix a 0) "s0")
                  (eq (ix a 1) [0 1 2])
                  (eq (ix a 2) '(0 a))
                  (= (ix a 3) 0.5)
                  (eq (ix a 15) 3.5)
                  (eq (ix a 16) "s4")
                  (eq (ix a 17) [4 5 6])
                  (eq (ix a 30) '(7 h))
                  (= (ix a 31) 7.5)
                  (eq (ix a 32) "a longer string than the ones before")
                  (= (length (ix a 33)) 0)
                  (eq (ix a 34) nil)
                  (= (buflen (ix a 35)) 0)
                  (= (ix a 36) 100u32)))

;; Both the outer and the inner literals grow.
(define b [| [| 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 |]
             [| 0 [| 1 [| 2 [| 3 4 |] 5 |] 6 |] 7 |]
             1 2 3 4 5 6 7 8 9 10 11 12
             [| 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
                [| 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 "inner" |]
                17 |]
             [0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24
              25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45
              46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64 65 66
              67 68 69 70 71 72 73 74 75 76 77 78 79 80 81 82 83 84 85 86 87
              88 89 90 91 92 93 94 95 96 97 98 99 100 101 102 103 104 105 106
              107 108 109 110 111 112 113 114 115 116 117 118 119 120 121 122
              123 124 125 126 127 128 129]
             "last" |])

(gc)

(define b-ok (and (= (length b) 17)
                  (= (length (ix b 0)) 18)
                  (= (ix (ix b 0) 0) 0)
                  (= (ix (ix b 0) 15) 15)
                  (= (ix (ix b 0) 17) 17)
                  (= (ix (ix (ix (ix b 1) 1) 1) 0) 2)
                  (eq (ix (ix (ix b 1) 1) 1) [| 2 [| 3 4 |] 5 |])
                  (= (ix b 13) 12)
                  (= (length (ix b 14)) 18)
                  (eq (ix (ix (ix b 14) 16) 16) "inner")
                  (= (ix (ix b 14) 17) 17)
                  (= (buflen (ix b 15)) 130)
                  (= (bufget-u8 (ix b 15) 63) 63)
                  (= (bufget-u8 (ix b 15) 64) 64)
                  (= (bufget-u8 (ix b 15) 129) 129)
                  (eq (ix b 16) "last")))

(check (and a-ok b-ok))
