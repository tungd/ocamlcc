; Numerical fragment of Bounds.Certificate. Variables range over mathematical
; integers. Signed wrapping is defined by reduction modulo the payload width.
(set-logic QF_LIA)
(declare-const native Bool)
; TARGET
(define-fun half () Int (ite native 4611686018427387904 1073741824))
(define-fun low () Int (- half))
(define-fun high () Int (- half 1))
(define-fun machine ((x Int)) Bool (and (<= low x) (<= x high)))
(define-fun wrap ((x Int)) Int
  (- (ite native (mod (+ x half) 9223372036854775808)
                 (mod (+ x half) 2147483648)) half))
(declare-const x Int)
(declare-const y Int)
(declare-const len Int)
(assert (and (machine x) (machine y) (machine len) (>= len 0)))

; An offset path must establish that the mathematical addition equals the
; signed wrapping operation before using the forward and reverse edges.
(push 1)
(declare-const amount Int)
(assert (and (>= amount 0) (<= amount half)))
(assert (distinct (wrap (+ x amount)) (+ x amount)))
(push 1)
(assert (<= x (- high amount)))
(check-sat) ; proof offset-upper
(pop 1)
(check-sat) ; witness offset-upper
(pop 1)

(push 1)
(declare-const delta Int)
(assert (and (>= delta low) (< delta 0)))
(assert (distinct (wrap (+ x delta)) (+ x delta)))
(push 1)
(assert (<= (- x) (- delta low)))
(check-sat) ; proof offset-lower
(pop 1)
(check-sat) ; witness offset-lower
(pop 1)

; The zero vertex gives range axioms for arbitrary machine terms, with
; a tighter lower bound for lengths. The mutation assumes any x is a length.
(push 1)
(assert (not (and (<= (- x) half) (<= x high) (<= (- len) 0) (<= len high))))
(check-sat) ; proof ranges
(pop 1)
(push 1)
(assert (not (<= (- x) 0)))
(check-sat) ; witness ranges
(pop 1)

; In the relation d + left - (s + right) <= bound, move the constant
; offsets to the right. Reversing the subtraction proves a wrong edge.
(define-fun min64 () Int (- 9223372036854775808))
(define-fun max64 () Int 9223372036854775807)
(define-fun signed64 ((v Int)) Bool (and (<= min64 v) (<= v max64)))
(push 1)
(declare-const left Int)
(declare-const right Int)
(declare-const bound Int)
(assert (and (machine left) (machine right)))
(define-fun holds () Bool (<= (- (+ x left) (+ y right)) bound))
(push 1)
(assert (not (and (signed64 (- right left))
                  (= holds (<= (- x y) (+ bound (- right left)))))))
(check-sat) ; proof normalize
(pop 1)
(assert (not (= holds (<= (- x y) (+ bound (- left right))))))
(check-sat) ; witness normalize
(pop 1)

; The validator disallows a signed overflow of its 64-bit path accumulator.
(declare-const a Int)
(declare-const b Int)
(assert (and (signed64 a) (signed64 b)))
(define-fun add-ok () Bool
  (and (=> (> b 0) (<= a (- max64 b)))
       (=> (< b 0) (>= a (- min64 b)))))
(push 1)
(assert (not (= add-ok (signed64 (+ a b)))))
(check-sat) ; proof checked-add
(pop 1)
(push 1)
(assert (and (>= b 0) (not (signed64 (+ a b)))))
(check-sat) ; witness checked-add
(pop 1)

; Inductive step for paths. The zero-length path is reflexivity.
(push 1)
(declare-const z Int)
(assert (and (machine z) (<= (- y x) a) (<= (- z y) b) add-ok))
(push 1)
(assert (not (<= (- z x) (+ a b))))
(check-sat) ; proof path
(pop 1)
(assert (not (<= (- z x) b)))
(check-sat) ; witness path
(pop 1)

; Codegen_ctx.compile_bounds_guarded and compile_bytes_slice_bounds_guarded.
; Model unsigned comparison on the 64-bit register or 32-bit host word.
; Both accesses perform the same read/store if checked execution succeeds.
; 'oob' is the exceptional exit unique to a checked access.
(declare-const width Int)
(assert (or (= width 1) (= width 2) (= width 4) (= width 8)))
(define-fun unsigned-x () Int
  (ite (>= x 0) x (+ x (ite native 18446744073709551616 4294967296))))
(define-fun oob () Bool
  (not (ite (= width 1) (< unsigned-x len)
        (and (>= len width) (< unsigned-x (- len (- width 1)))))))
(define-fun lower () Bool (<= (- x) 0))
(define-fun upper () Bool (<= (- x len) (- width)))
(push 1)
(assert (not (= (and lower upper) (not oob))))
(check-sat) ; proof checked-access
(pop 1)
(push 1)
; Testing just the first byte can bypass the exception for the last byte.
(assert (and lower (< x len) oob))
(check-sat) ; witness checked-access
(pop 1)

; Full next-element guard and its off-by-one mutation on either target.
(push 1)
(assert (and (>= x 0) (not (and (<= 0 (wrap (+ x 1))) (< (wrap (+ x 1)) len)))))
(push 1)
(assert (< x (wrap (- len 1))))
(check-sat) ; proof next-element
(pop 1)
(assert (< (wrap (+ x 1)) len))
(check-sat) ; witness next-element
(pop 1)
