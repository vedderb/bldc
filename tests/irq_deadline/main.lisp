; Test of the deadline of the motor control interrupt and of the fault handler. Every test
; except a short ext-busy resets the board. Run make here first, then upload this file and
; run the tests from the REPL. They also work with the motor off.
;
; Use a current-limited supply when the motor runs, as firmware without the deadline leaves
; the bridge on for up to 33 ms.
;
; The PPM pin is high from the start of the test until the reset, for a scope. Set the app to
; one that does not use PPM.
;
; (test-limit)     Longer and longer until the reset. The last number is the limit in us, which
;                  is 200 less the time that the control loop takes.
; (ext-busy 50000) Stuck. crash_diag: Motor control interrupt stuck at pc. The loop reads the timer
;                  of the firmware, so mostly pc is there and lr is in this library.
; (ext-crash)      crash_diag: Registers, with bfar d0000000
; (ext-overflow)   The motor stops within 200 us. crash_diag can show garbage registers, or only the
;                  IWDG reset flag, as the registers are read from the overflowed stack.
;
; After three crashes in a row scripts do not start at boot until the next normal reboot.

(import "irq_deadline.bin" 'lib)
(load-native-lib lib)

(defun test-limit () (loopfor us 100 (< us 300) (+ us 5) {
        (print us)
        (sleep 0.1) ; Let the number out before the reset
        (ext-busy us)
        (sleep 0.1)
}))
