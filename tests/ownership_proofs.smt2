; Inductive steps for one arbitrary mortal object. Each pair asks for a
; violation, first in the proposed rule and then in a faulty alternative.
(set-logic QF_LIA)
(define-fun bit ((p Bool)) Int (ite p 1 0))
(declare-const outside Int)
(assert (>= outside 0))

; Arc_analysis.atom_operands, Arc_pass.prepare_consumed
; One source name supplies n owned positions. A borrowed name has a
; backing owner, which must survive even if the name is dead afterwards.
(push 1)
(declare-const n Int)
(declare-const borrowed Bool)
(declare-const live Bool)
(declare-const borrowed-also Bool)
(assert (> n 0))
(define-fun balanced ((retains Int)) Bool
  (and (>= retains 0)
       (= (+ outside 1 retains)
          (+ outside n (bit (or borrowed live borrowed-also))))))
(push 1)
(assert (not (balanced (ite (or borrowed live borrowed-also) n (- n 1)))))
(check-sat) ; proof transfer
(pop 1)
; Transfer a borrowed capture as if the function owned it.
(assert (not (balanced (ite (or live borrowed-also) n (- n 1)))))
(check-sat) ; witness transfer
(pop 1)

; Codegen_expr.Field followed by SetField Pointer. The projected value is
; stored back in the same field. Final balance alone misses a transient
; loss of the last owner between release and retain.
(push 1)
(define-fun start () Int (+ outside 1))
(define-fun safe-store ((early Int) (late Int)) Bool
  (let ((after-release (- (+ start early) 1)))
    (and (> after-release 0) (= (+ after-release late) start))))
(push 1)
(assert (not (safe-store 1 0)))
(check-sat) ; proof alias-store
(pop 1)
(assert (not (safe-store 0 1)))
(check-sat) ; witness alias-store
(pop 1)
