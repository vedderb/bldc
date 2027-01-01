; Integer literals without a suffix that do not fit an i keep their value
; in the smallest boxed type that holds it. They were truncated to the
; bits of an i (28 on 32-bit, 56 on 64-bit). Literals beyond 64 bits are
; read errors.

(defun all (xs) (foldl (lambda (acc x) (and acc x)) t xs))

(if (all (list
          ; Limits of i on 32-bit, and values that fit an i stay i
          (= 134217727 134217727i32) (eq (type-of 134217727) 'type-i)
          (= -134217728 -134217728i32) (eq (type-of -134217728) 'type-i)
          (= 134217728 134217728i32)
          (= -134217729 -134217729i32)
          (= 305419896 305419896i32)
          (= 0x12345678 305419896i32)
          ; i32, then u32
          (= 0x7FFFFFFF 2147483647i32)
          (= -2147483648 -2147483648i32)
          (= 0xFFFFFFFF 4294967295u32)
          (= 0xEDB88320 3988292384u32)
          (= (bitwise-and 0x12345678 0xFFFF) 0x5678)
          ; i64, then u64
          (= 5000000000 5000000000i64)
          (= -2147483649 -2147483649i64)
          (= 0x7FFFFFFFFFFFFFFF 9223372036854775807i64)
          (= -9223372036854775808 -9223372036854775808i64)
          (= 0xFFFFFFFFFFFFFFFF 18446744073709551615u64)
          ; Beyond 64 bits
          (eq (trap (read "18446744073709551616")) '(exit-error read_error))
          (eq (trap (read "0x10000000000000000")) '(exit-error read_error))
          (eq (trap (read "-9223372036854775809")) '(exit-error read_error))))
    (print "SUCCESS")
    (print "FAILURE"))
