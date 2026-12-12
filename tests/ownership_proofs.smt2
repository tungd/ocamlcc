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

; arc_drop_reuse consumes one root. Track a second, distinct object
; referenced by k fields of the dropped block and by other unrelated roots.
(push 1)
(declare-const owners Int)
(declare-const k Int)
(assert (and (> owners 0) (>= k 0)))
(define-fun after-drop () Int (- owners 1))
(define-fun can-retire ((token Bool)) Bool
  (let ((child-rc (- (+ outside k) (ite token k 0))))
    (and (= token (= after-drop 0))
         (= child-rc (+ outside (ite (> after-drop 0) k 0))))))
(push 1)
(assert (not (can-retire (= owners 1))))
(check-sat) ; proof drop-reuse
(pop 1)
; Give out the storage token despite one surviving alias.
(assert (not (can-retire (<= owners 2))))
(check-sat) ; witness drop-reuse
(pop 1)

; arc_alloc_reuse_or. 0 means no token, -1 means a large allocation,
; otherwise the capacity in bytes names the slab class. The requested
; total includes the header. Distinct non-null tokens own disjoint slots.
(push 1)
(declare-const primary Int)
(declare-const fallback Int)
(declare-const requested Int)
(declare-const total Int)
(assert (and (>= primary (- 1)) (>= fallback (- 1)) (>= total 16)
             (or (= requested (- 1)) (>= requested total))))
(define-fun fits ((slot Int)) Bool (and (> slot 0) (= slot requested)))
(define-fun safe-alloc ((take-p Bool) (take-f Bool) (free-p Bool) (free-f Bool)) Bool
  (and (= (+ (bit take-p) (bit free-p)) (bit (distinct primary 0)))
       (= (+ (bit take-f) (bit free-f)) (bit (distinct fallback 0)))
       (<= (+ (bit take-p) (bit take-f)) 1)
       (=> take-p (>= primary total))
       (=> take-f (>= fallback total))))
(define-fun alloc ((use-p Bool)) Bool
  (safe-alloc use-p (and (not use-p) (fits fallback))
              (and (not use-p) (distinct primary 0))
              (and (or use-p (not (fits fallback))) (distinct fallback 0))))
(push 1)
(assert (not (alloc (fits primary))))
(check-sat) ; proof alloc-reuse
(pop 1)
; Class equality alone incorrectly reuses large blocks.
(assert (not (alloc (= primary requested))))
(check-sat) ; witness alloc-reuse
(pop 1)

; Arc_pass.unwind_cleanup. Counts are for disjoint source slots, which
; may all alias one object. The exception has already been transferred.
(push 1)
(declare-const locals Int)
(declare-const frame-borrows Int)
(declare-const muts Int)
(declare-const saved-vars Int)
(declare-const saved-muts Int)
(declare-const in-exn Bool)
(assert (and (>= locals 0) (>= frame-borrows 0) (>= muts 0)
             (<= 0 saved-vars (+ locals frame-borrows)) (<= 0 saved-muts muts)))
(define-fun unwinds ((drop-vars Int) (drop-muts Int)) Bool
  (let ((initial (+ outside locals frame-borrows muts (bit in-exn))))
    (and (>= drop-vars 0) (>= drop-muts 0)
         (= (- initial drop-vars drop-muts)
            (+ outside saved-vars saved-muts (bit in-exn))))))
(push 1)
(assert (not (unwinds (- (+ locals frame-borrows) saved-vars) (- muts saved-muts))))
(check-sat) ; proof unwind
(pop 1)
; Treat a same-frame borrow as if it belonged to the caller.
(assert (not (unwinds (- locals saved-vars) (- muts saved-muts))))
(check-sat) ; witness unwind
(pop 1)

; Arc_pass.emit_shadowed_call, Arc_views.rewrite_reuse, fiber_free_buffers.
; Count value entries pointing at this object, and non-null reuse tokens.
; On return pop the batch without releasing entries, including on error.
; On abandonment the runtime drains both stacks instead of returning.
(push 1)
(declare-const values Int)
(declare-const tokens Int)
(declare-const abandon Bool)
(declare-const error Bool)
(assert (and (>= values 0) (>= tokens 0)))
(define-fun shadows ((popped Int) (freed Int) (released Int)) Bool
  (and (= (- (+ outside values) released) (+ outside (ite abandon 0 values)))
       (= (- tokens popped (ite abandon freed 0)) 0)
       (= (- tokens freed) (ite (or error abandon) 0 tokens))))
(define-fun finish ((pop-error Int)) Bool
  (shadows (ite abandon 0 (ite error pop-error tokens))
           (ite (or abandon error) tokens 0) (ite abandon values 0)))
(push 1)
(assert (not (finish tokens)))
(check-sat) ; proof shadow
(pop 1)
; Forget to pop token shadows on the exceptional return.
(assert (not (finish 0)))
(check-sat) ; witness shadow
(pop 1)

; Anf.NativeCcall and Arc_analysis.call_can_suspend. A live argument owner
; remains with the caller. A native result alias must bring a new owner.
(push 1)
(declare-const registered Bool)
(declare-const yields Bool)
(declare-const nosuspend Bool)
(declare-const noalloc Bool)
(declare-const switches Bool)
(declare-const raises Bool)
(declare-const alias Bool)
(assert (=> switches (ite registered yields (not nosuspend))))
(assert (=> raises (not noalloc)))
(assert (=> raises (not alias)))
(define-fun protect () Bool (ite registered yields (not nosuspend)))
(define-fun safe-native ((shadow Bool) (check-exn Bool) (retain Bool)) Bool
  (and (=> switches shadow)
       (=> raises check-exn)
       (= (- (+ outside 1 (bit retain)) 1) (+ outside (bit alias)))))
(push 1)
(assert (not (safe-native protect (not noalloc) alias)))
(check-sat) ; proof native
(pop 1)
; Incorrectly infer nosuspend from noalloc.
(assert (not (safe-native (and protect (not noalloc)) (not noalloc) alias)))
(check-sat) ; witness native
(pop 1)
