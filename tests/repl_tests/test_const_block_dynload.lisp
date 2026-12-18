; Dynamically loading a symbol (here defun and defmacro, used for the
; first time in this program) reads its definition with a reader of its
; own. That reader must not turn off the constant mode of the enclosing
; @const-start block, so the defined values end up in the constant heap.

@const-start

(defun d1 (x) (+ x 1))

(defmacro m1 (x) `(+ ,x 2))

(define v1 (lambda (x) (+ x 3)))

@const-end

(defun r1 (x) x)

(if (and (constant? d1)
         (constant? m1)
         (constant? v1)
         (not (constant? r1))
         (= (d1 1) 2)
         (= (m1 1) 3)
         (= (v1 1) 4))
    (print "SUCCESS")
    (print "FAILURE"))
