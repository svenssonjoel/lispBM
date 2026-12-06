; Compiled code looks up globals at run time: redefining a callee takes
; effect. Mutating a compiled function's code gives an error, not a
; crash.

(hide-trapped-error)

(defun helper (x) (+ x 1))
(defun caller (x) (* (helper x) 2))
(define caller (bc-compile caller))
(define r1 (caller 1))
(defun helper (x) (+ x 100))
(define r2 (caller 1))

(defun victim (x) { (setcar (cdr victim) [1 0 0 0 0 0 2 0 1 55]) (gc) (+ x 1) })
(define victim (bc-compile victim))
(define r3 (trap (victim 1)))
(define r4 (victim 1))   ; the replaced code: PUSH_NIL RETURN (code length 2)

(if (and (eq (car caller) 'bytecode) (eq r1 4) (eq r2 202)
         (eq r3 '(exit-error eval_error)) (eq r4 nil))
    (print "SUCCESS")
    (print "FAILURE"))
