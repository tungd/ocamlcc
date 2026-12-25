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

; Arc_pass and val_compare can compare two signed tagged words directly.
; Entering this path skips the runtime's structural comparison and both
; releases. An even, nonzero word may own a heap reference.
(push 1)
(declare-const a Int)
(declare-const b Int)
(define-fun word ((v Int)) Bool
  (and (<= (- 9223372036854775808) v) (<= v 9223372036854775807) (not (= v 0))))
(assert (and (word a) (word b)))
(define-fun immediate ((v Int)) Bool (= (mod v 2) 1))
(define-fun order ((x Int) (y Int)) Int (- (bit (> x y)) (bit (< x y))))
(define-fun safe-compare ((fast Bool)) Bool
  (=> fast
    (and (= (+ (bit (not (immediate a))) (bit (not (immediate b)))) 0)
         (= (order a b) (order (div a 2) (div b 2))))))
(push 1)
(assert (not (safe-compare (and (immediate a) (immediate b)))))
(check-sat) ; proof immediate-comparison
(pop 1)
; Testing either tag instead of both can skip a required release.
(assert (not (safe-compare (or (immediate a) (immediate b)))))
(check-sat) ; witness immediate-comparison
(pop 1)

; Arc_pass.transform_view: the record is a backing owner for a projected
; child. A branch may consume n copies and keep reading the view. Retain
; those copies before the last record reference can release its fields.
(push 1)
(declare-const copies Int)
(declare-const aliases Int)
(declare-const other-records Int)
(declare-const record-live Bool)
(declare-const view-live Bool)
(assert (and (>= copies 0) (> aliases 0) (>= other-records 0)))
(define-fun survives ((keep Bool)) Bool (or keep (> other-records 0)))
(define-fun safe-projection ((keep Bool)) Bool
  (let ((before-drop (+ outside aliases copies)))
    (let ((after-drop (- before-drop (ite (survives keep) 0 aliases))))
      (and (=> view-live (survives keep))
           (=> (or view-live (> copies 0)) (> after-drop 0))
           (= after-drop (+ outside copies
              (ite (survives (or record-live view-live)) aliases 0)))))))
(push 1)
(assert (not (safe-projection (or record-live view-live))))
(check-sat) ; proof immutable-projection
(pop 1)
; Forget the view's owner at a branch or call.
(assert (not (safe-projection record-live)))
(check-sat) ; witness immutable-projection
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

; Codegen_expr.take_fields and arc_take_fields. An arbitrary child can
; have aliases in both the selected prefix and the remaining fields.
; A weak upgrade between the uniqueness check and drop is possible only
; for a registered target. The slow path retains before dropping.
(push 1)
(declare-const prefix Int)
(declare-const suffix Int)
(declare-const parent-others Int)
(declare-const weak-target Bool)
(declare-const upgrade Bool)
(assert (and (>= prefix 0) (>= suffix 0) (>= parent-others 0)
             (=> upgrade weak-target)))
(define-fun dying () Bool (and (= parent-others 0) (not upgrade)))
(define-fun correct-transfer ((move Bool)) Bool
  (let ((initial (+ outside prefix suffix))
        (kept (ite dying 0 (+ prefix suffix)))
        (retained (ite move 0 prefix))
        (released (ite dying (+ suffix (ite move 0 prefix)) 0)))
    (and (= (- (+ initial retained) released) (+ outside kept prefix))
         (=> move dying))))
(push 1)
(assert (not (correct-transfer (and (= parent-others 0) (not weak-target)))))
(check-sat) ; proof take-fields
(pop 1)
; Looking at just the reference count can race a weak upgrade.
(assert (not (correct-transfer (= parent-others 0))))
(check-sat) ; witness take-fields
(pop 1)

; Arc_analysis.Descent. One inductive step, assuming the
; parent remains rooted by the owning frame. A mutable edge can be
; overwritten while another frame runs. A returned child gets an owner.
(push 1)
(declare-const stable Bool)
(declare-const overwritten Bool)
(declare-const return-child Bool)
(declare-const keep-parent Bool)
(assert (=> stable (not overwritten)))
(define-fun safe-link ((lend Bool)) Bool
  (let ((during (+ outside (bit (not overwritten)) (bit (not lend)))))
    (and (> during 0)
         (= (- (+ during (bit return-child))
               (bit (not lend)) (bit (and (not overwritten) (not keep-parent))))
            (+ outside (bit return-child) (bit (and keep-parent (not overwritten))))))))
(push 1)
(assert (not (safe-link stable)))
(check-sat) ; proof borrowed-descent
(pop 1)
; Borrow through a mutable field without retaining the old child.
(assert (not (safe-link true)))
(check-sat) ; witness borrowed-descent
(pop 1)

; Slab mark location. Distinct 16-byte-aligned header addresses in a
; 64 KiB page must not select the same bit of the same 64-bit word.
(push 1)
(declare-const left Int)
(declare-const right Int)
(define-fun aligned-slot ((offset Int)) Bool
  (and (>= offset 0) (< offset 65536) (= (mod offset 16) 0)))
(assert (and (aligned-slot left) (aligned-slot right) (distinct left right)))
(assert (= (div left 1024) (div right 1024)))
(push 1)
(assert (= (mod (div left 16) 64) (mod (div right 16) 64)))
(check-sat) ; proof slab-root-index
(pop 1)
; Truncating the bit index to five bits aliases half the word.
(assert (= (mod (div left 16) 32) (mod (div right 16) 32)))
(check-sat) ; witness slab-root-index
(pop 1)

; arc_mutator_enter and collect_cycles. Consider one entrant that has
; not left yet and one trial that has not reopened the gate. In the
; sequentially consistent order the entrant can miss the closed gate
; only before close, and the trial can miss this entrant only before
; publish. Can both proceed while the other is in its critical section?
(push 1)
(declare-const publish Int)
(declare-const check-gate Int)
(declare-const close-gate Int)
(declare-const count-mutators Int)
(assert (< close-gate count-mutators))
(assert (< check-gate close-gate))
(assert (< count-mutators publish))
(push 1)
(assert (< publish check-gate))
(check-sat) ; proof mutator-entry
(pop 1)
; Skip the gate recheck after publishing entry.
(assert (< check-gate publish))
(check-sat) ; witness mutator-entry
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

; Arc_pass.can_use_entry and emit_shadowed_call. A suspending borrowed
; worker has no independent owner. The backing reference is either live
; after the call or held by a surrounding loop/join in this frame.
(push 1)
(declare-const local-owner Bool)
(declare-const same-frame Bool)
(declare-const live-after Bool)
(declare-const tail-result Bool)
(declare-const abandoned Bool)
(declare-const thrown Bool)
(declare-const saved-by-handler Bool)
(assert (not (and same-frame local-owner)))
(assert (or same-frame (and local-owner live-after)))
(assert (=> tail-result (not same-frame)))
(define-fun remaining () Bool (and local-owner live-after))
(define-fun pure-tail () Bool (and tail-result (not remaining)))
(define-fun balanced-worker ((worker-yields Bool)) Bool
  (let ((shadow (and worker-yields (not pure-tail)
                     (or remaining same-frame))))
    (let ((drain (bit (and abandoned shadow)))
          (unwind (bit (and (not abandoned) thrown (not saved-by-handler)))))
      (= (- (+ outside 1) drain unwind)
         (+ outside (bit (and (not abandoned)
                              (or (not thrown) saved-by-handler))))))))
(push 1)
(assert (not (balanced-worker true)))
(check-sat) ; proof suspended-borrow
(pop 1)
; Lose the original function's suspension effect when adding its worker.
(assert (not (balanced-worker false)))
(check-sat) ; witness suspended-borrow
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
