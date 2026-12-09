; Integer literals in functions, which run_compiled_tests.sh compiles with
; lbmc, against the same literals read by the reader at top level. lbmc
; must give the value the reader gives, also where the reader promotes an
; unsuffixed literal to a boxed type or reads it as a u64.

(defun lits () (list 134217727 -134217728 134217728 -134217729 305419896
                     0x7FFFFFFF -2147483648 0xFFFFFFFF 5000000000
                     0x7FFFFFFFFFFFFFFF -9223372036854775808
                     0x8000000000000000 0xFFFFFFFFFFFFFFFF
                     1u 4294967295u32 -1i32 -1i64 18446744073709551615u64
                     123456789012345678901234.5))

(def expected (list 134217727 -134217728 134217728 -134217729 305419896
                    0x7FFFFFFF -2147483648 0xFFFFFFFF 5000000000
                    0x7FFFFFFFFFFFFFFF -9223372036854775808
                    0x8000000000000000 0xFFFFFFFFFFFFFFFF
                    1u 4294967295u32 -1i32 -1i64 18446744073709551615u64
                    123456789012345678901234.5))

(if (and (eq (lits) expected)
         (eq (type-of (ix (lits) 12)) 'type-u64))
    (print "SUCCESS")
    (print "FAILURE"))
