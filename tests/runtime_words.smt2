; The runner inserts definitions and definedness predicates from typed C.
; Each property compares the implementation to an independent word spec.
(set-logic QF_BV)
; C HELPERS

; A shadow stack slot holds one uint64_t. Compare the requested byte
; count in 68 bits so neither addition nor conversion to bytes can wrap.
(push 1)
(declare-const used (_ BitVec 64))
(declare-const extra (_ BitVec 64))
(define-fun max-size () (_ BitVec 64) #xffffffffffffffff)
(define-fun slots-fit ((n (_ BitVec 64))) Bool (= ((_ extract 63 61) n) #b000))
(define-fun wanted () (_ BitVec 68)
  (concat (bvadd ((_ zero_extend 1) used) ((_ zero_extend 1) extra)) #b000))
(define-fun needed () (_ BitVec 64) (shadow_required used extra))
(assert (slots-fit used))
(push 1)
(assert (not (and (shadow_required_ok used extra)
                  (ite (bvugt wanted ((_ zero_extend 4) max-size))
                       (= needed max-size)
                       (and (slots-fit needed) (= (concat #b0 needed #b000) wanted))))))
(check-sat) ; proof native-shadow-reserve
(pop 1)
(push 1)
; Checking the size after adding the two lengths can admit a wrapped sum.
(assert (and (slots-fit (bvadd used extra)) (= needed max-size)))
(check-sat) ; witness native-shadow-reserve
(pop 1)

; Growth starts at 16 KiB, doubles while representable and switches to
; the exact request at the last step. While below the request, every step
; increases capacity and decreases the number of missing slots.
(declare-const slots (_ BitVec 64))
(define-fun next () (_ BitVec 64) (shadow_grow slots needed))
(assert (and (distinct needed max-size) (bvule used slots)
             (or (= slots (_ bv0 64)) (bvult slots needed))))
(push 1)
(assert (not (and (shadow_grow_ok slots needed) (slots-fit next) (bvugt next slots)
                  (=> (bvult next needed) (bvult (bvsub needed next) (bvsub needed slots)))
                  (ite (= slots (_ bv0 64))
                       (= (concat next #b000) (_ bv16384 67))
                       (ite (= ((_ extract 63 60) slots) #x0)
                            (= next (bvshl slots (_ bv1 64))) (= next needed))))))
(check-sat) ; proof native-shadow-growth
(pop 1)
; Unconditional doubling can wrap the byte count passed to pal_page_alloc.
(assert (not (slots-fit (bvadd slots slots))))
(check-sat) ; witness native-shadow-growth
(pop 1)

; Native ARC and arc-unix agree on every signed 63-bit immediate. The
; descriptor conversion must also preserve every C int, including -errno.
(declare-const payload (_ BitVec 63))
(declare-const fd (_ BitVec 32))
(define-fun wide () (_ BitVec 64) ((_ sign_extend 1) payload))
(define-fun tagged () (_ BitVec 64) (concat payload #b1))
(define-fun fd64 () (_ BitVec 64) ((_ sign_extend 32) fd))
(push 1)
(assert (not (and (tag_int_ok wide) (integer_ok wide)
                  (= (tag_int wide) tagged) (= (integer wide) tagged)
                  (= (bvashr tagged (_ bv1 64)) wide)
                  (integer_ok fd64) (number_ok (integer fd64))
                  (= (number (integer fd64)) fd))))
(check-sat) ; proof native-tagging
(pop 1)
(push 1)
(assert (distinct (bvlshr tagged (_ bv1 64)) wide))
(check-sat) ; witness native-tagging
(pop 1)

; The stat and seek guards must accept exactly those signed host offsets
; that can be tagged and decoded without losing a bit.
(declare-const offset (_ BitVec 64))
(define-fun round-trip () Bool (= (bvashr (integer offset) (_ bv1 64)) offset))
(push 1)
(assert (not (and (ocaml_int_fits_ok offset) (integer_ok offset)
                  (= (ocaml_int_fits offset) (ite round-trip (_ bv1 32) (_ bv0 32))))))
(check-sat) ; proof unix-file-offset
(pop 1)
(push 1)
; Checking only the upper bound would also admit INT64_MIN.
(assert (and (bvsle offset #x3fffffffffffffff) (not round-trip)))
(check-sat) ; witness unix-file-offset
(pop 1)

; Unix.check_transfer validates the slice before passing its nonnegative offset
; and length to read/write. A syscall returns a count up to the request, or
; -1 and a positive C errno. On success errno is unrestricted.
(declare-const count (_ BitVec 64))
(declare-const error (_ BitVec 32))
(define-fun failed () Bool (= count #xffffffffffffffff))
(define-fun status () (_ BitVec 64) (io_result count error))
(define-fun decoded () (_ BitVec 64) (bvashr status (_ bv1 64)))
(push 1)
(assert (bvsge wide (_ bv0 64)))
(assert (ite failed (bvsgt error (_ bv0 32)) (bvule count wide)))
(push 1)
(assert (not (and (transfer_size_ok tagged) (= (transfer_size tagged) wide)
                  (io_result_ok count error) (= ((_ extract 0 0) status) #b1)
                  (= (bvslt decoded (_ bv0 64)) failed)
                  (ite failed (= (bvneg decoded) ((_ sign_extend 32) error))
                              (= decoded count)))))
(check-sat) ; proof unix-transfer
(pop 1)
; Decoding a byte count through number would narrow it to a descriptor.
(assert (and (not failed) (distinct ((_ sign_extend 32) (number tagged)) wide)))
(check-sat) ; witness unix-transfer
(pop 1)

; Open can return descriptor zero. The OCaml guard must distinguish all
; successful C descriptors from all error results before taking ownership.
(define-fun open-status () (_ BitVec 64) (io_result fd64 error))
(define-fun open-value () (_ BitVec 64) (bvashr open-status (_ bv1 64)))
(define-fun open-failed () Bool (= fd #xffffffff))
(push 1)
(assert (ite open-failed (bvsgt error (_ bv0 32)) (bvsge fd (_ bv0 32))))
(push 1)
(assert (not (and (io_result_ok fd64 error) (= ((_ extract 0 0) open-status) #b1)
                  (= (bvslt open-value (_ bv0 64)) open-failed)
                  (ite open-failed (= (bvneg open-value) ((_ sign_extend 32) error))
                       (and (number_ok open-status) (= (number open-status) fd))))))
(check-sat) ; proof unix-open
(pop 1)
(assert (distinct (bvsle open-value (_ bv0 64)) open-failed))
(check-sat) ; witness unix-open
(pop 1)

; checked_bytes_slice and ba_channel_range call slice_in_bounds with signed
; offsets/counts and unsigned capacities. The specification adds in 65 bits.
(declare-const pos (_ BitVec 64))
(declare-const len (_ BitVec 64))
(declare-const cap (_ BitVec 64))
(define-fun nonnegative () Bool (and (bvsge pos (_ bv0 64)) (bvsge len (_ bv0 64))))
(define-fun fits () Bool
  (and nonnegative (bvule (bvadd ((_ zero_extend 1) pos) ((_ zero_extend 1) len))
                          ((_ zero_extend 1) cap))))
(push 1)
(assert (not (and (slice_in_bounds_ok pos len cap) (= (= (slice_in_bounds pos len cap) #b1) fits))))
(check-sat) ; proof native-slice
(pop 1)
(push 1)
; Drop the offset guard before unsigned subtraction.
(assert (and nonnegative (bvule len (bvsub cap pos)) (not fits)))
(check-sat) ; witness native-slice
(pop 1)

; Raw arrays may receive pointers through the C API. Mark them for
; scanning exactly when a whole word fits and the caller omitted a scan.
(declare-const tag (_ BitVec 16))
(declare-const scan (_ BitVec 16))
(declare-const bytes (_ BitVec 32))
(define-fun mark () Bool (and (= tag (_ bv245 16)) (bvuge bytes (_ bv8 32)) (= scan #x0000)))
(push 1)
(assert (not (and (raw_scan_fields_ok tag scan bytes)
                  (= (raw_scan_fields tag scan bytes) (ite mark #x0001 scan)))))
(check-sat) ; proof native-array-scan
(pop 1)
(push 1)
; Leaving the scan count unchanged can hide a pointer in a word-sized slot.
(assert (distinct scan (ite mark #x0001 scan)))
(check-sat) ; witness native-array-scan
(pop 1)

; A payload smaller than 32768 whole words has a spare bit, regardless of
; its tag. A weak hint cannot change the number of fields that get scanned.
(define-fun spare () Bool (bvult (bvlshr bytes (_ bv3 32)) (_ bv32768 32)))
(define-fun scan-low () (_ BitVec 16) (concat #b0 ((_ extract 14 0) scan)))
(push 1)
(assert (not (and (arc_scan_bit_available_ok bytes)
                  (= (arc_scan_bit_available bytes) (ite spare (_ bv1 32) (_ bv0 32)))
                  (arc_decode_scan_ok bytes scan)
                  (= (arc_decode_scan bytes scan) (ite spare scan-low scan)))))
(check-sat) ; proof native-weak-scan
(pop 1)
(push 1)
; Clearing the bit unconditionally loses a real field count at the boundary.
(assert (and (= bytes (_ bv262144 32)) (= scan #x8000)
             (distinct scan-low (arc_decode_scan bytes scan))))
(check-sat) ; witness native-weak-scan
(pop 1)

; Count exactly the whole words occupied by the two-word ARC header plus
; the payload, with less than one word of rounding. Widen before scaling.
(define-fun occupied () (_ BitVec 67) (bvadd ((_ zero_extend 35) bytes) (_ bv16 67)))
(define-fun covers-block ((words (_ BitVec 64))) Bool
  (let ((rounded (concat words #b000)))
    (and (bvuge rounded occupied) (bvult (bvsub rounded occupied) (_ bv8 67)))))
(push 1)
(assert (not (and (reachable_block_words_ok bytes)
                  (covers-block (reachable_block_words bytes)))))
(check-sat) ; proof native-reachable-words
(pop 1)
(push 1)
; Narrowing before the ceiling addition loses the top partial word.
(define-fun narrow-words () (_ BitVec 32)
  (bvadd (_ bv2 32) (bvlshr (bvadd bytes (_ bv7 32)) (_ bv3 32))))
(assert (not (covers-block ((_ zero_extend 32) narrow-words))))
(check-sat) ; witness native-reachable-words
(pop 1)

; The representation test alone cannot establish pointer provenance.
; Every immediate and the null sentinel are excluded. Of all 16-bit tags,
; the leaf test skips weak references, strings, floats, flat float arrays
; and custom payloads. Lazy blocks use tags above 255 and must be visited.
(declare-const word (_ BitVec 64))
(define-fun pointer-bits () Bool
  (and (distinct word (_ bv0 64)) (= ((_ extract 0 0) word) #b0)))
(define-fun leaf () Bool
  (or (= tag (_ bv249 16)) (and (bvuge tag (_ bv252 16)) (bvule tag (_ bv255 16)))))
(push 1)
(assert (not (and (is_heap_ptr_ok word) (is_unscanned_leaf_tag_ok tag)
                  (= (is_heap_ptr word) (ite pointer-bits (_ bv1 32) (_ bv0 32)))
                  (= (is_unscanned_leaf_tag tag) (ite leaf (_ bv1 32) (_ bv0 32))))))
(check-sat) ; proof native-tracing
(pop 1)
(push 1)
(assert (and (= tag (_ bv256 16)) (bvuge tag (_ bv252 16)) (not leaf)))
(check-sat) ; witness native-tracing
(pop 1)

; Before narrowing a byte size, the allocation guards must reserve the
; 16-byte header and, for strings, a terminating zero. Four extra bits
; make 8 * UINT64_MAX + 16 representable in the reference calculation.
(declare-const length (_ BitVec 64))
(define-fun elements () (_ BitVec 68) ((_ zero_extend 4) length))
(define-fun too-large ((payload-bytes (_ BitVec 68))) Bool
  (bvugt (bvadd payload-bytes (_ bv16 68)) (_ bv4294967295 68)))
(push 1)
(assert (not (and (arc_alloc_bytes_reject_ok length) (arc_alloc_array_reject_ok length)
                  (= (distinct (arc_alloc_bytes_reject length) (_ bv0 32))
                     (too-large (bvadd elements (_ bv1 68))))
                  (= (distinct (arc_alloc_array_reject length) (_ bv0 32))
                     (too-large (bvmul elements (_ bv8 68)))))))
(check-sat) ; proof native-allocation-length
(pop 1)
(push 1)
; Reserving only the header would lose the final string terminator.
(assert (and (not (too-large elements)) (too-large (bvadd elements (_ bv1 68)))))
(check-sat) ; witness native-allocation-length
(pop 1)

; Use the allocator's actual class capacities. For every uint32_t total
; including the header, choose the first fitting class or the large marker.
; Checking an arbitrary alternative covers all earlier classes, including
; every class when the answer is UINT32_MAX (the representation of -1).
(declare-const alternative (_ BitVec 32))
(define-fun chosen () (_ BitVec 32) (size_class_for bytes))
(define-fun suitable ((i (_ BitVec 32))) Bool
  (and (bvult i num_classes) (bvule bytes (k_class_sizes i))))
(define-fun first-fit ((i (_ BitVec 32))) Bool
  (and (or (= i #xffffffff) (suitable i))
       (=> (bvult alternative i) (not (suitable alternative)))))
(push 1)
(assert (not (and (size_class_for_ok bytes) (first-fit chosen))))
(check-sat) ; proof native-slab-class
(pop 1)
(push 1)
; Rounding down a total just above a class boundary can underallocate.
(assert (and (bvugt bytes (_ bv16 32)) (bvule bytes (_ bv256 32))
             (not (first-fit (size_class_for (bvand bytes #xfffffff0))))))
(check-sat) ; witness native-slab-class
(pop 1)

; The large-object path must round up to the least 16 KiB multiple.
; A 32-bit total can need a 33-bit rounded mapping.
(define-fun total () (_ BitVec 64) ((_ zero_extend 32) bytes))
(define-fun page-fit ((rounded (_ BitVec 64))) Bool
  (and (bvuge rounded total) (bvult (bvsub rounded total) (_ bv16384 64))
       (= ((_ extract 13 0) rounded) (_ bv0 14))))
(push 1)
(assert (not (and (align_up_large_ok bytes) (page-fit (align_up_large bytes)))))
(check-sat) ; proof native-page-rounding
(pop 1)
(push 1)
(assert (not (page-fit ((_ zero_extend 32) ((_ extract 31 0) (align_up_large bytes))))))
(check-sat) ; witness native-page-rounding
(pop 1)

; ARM embedded words contain a signed 31-bit payload above bit zero.
(declare-const raw (_ BitVec 32))
(declare-const x (_ BitVec 31))
(declare-const y (_ BitVec 31))
(define-fun pack ((v (_ BitVec 31))) (_ BitVec 32) (concat v #b1))
(define-fun a () (_ BitVec 32) (pack x))
(define-fun b () (_ BitVec 32) (pack y))
(define-fun signed31 () (_ BitVec 32) ((_ sign_extend 1) ((_ extract 30 0) raw)))
(push 1)
(assert (not (and (ocamlcc_embedded_fits_int_ok raw)
                  (= (= (ocamlcc_embedded_fits_int raw) #b1) (= raw signed31))
                  (ocamlcc_embedded_int_ok raw)
                  (= (ocamlcc_embedded_int raw) (pack ((_ extract 30 0) raw)))
                  (ocamlcc_embedded_to_int_ok a)
                  (= (ocamlcc_embedded_to_int a) ((_ sign_extend 1) x))
                  (ocamlcc_embedded_isint_ok raw)
                  (= (ocamlcc_embedded_isint raw) (pack (bvand ((_ extract 30 0) raw) (_ bv1 31)))))))
(check-sat) ; proof embedded-immediate
(pop 1)
(push 1)
(assert (distinct (ocamlcc_embedded_to_int a) ((_ zero_extend 1) x)))
(check-sat) ; witness embedded-immediate
(pop 1)

(push 1)
(assert (not (and (ocamlcc_embedded_add_ok a b) (ocamlcc_embedded_sub_ok a b)
                  (ocamlcc_embedded_mul_ok a b) (ocamlcc_embedded_neg_ok a)
                  (ocamlcc_embedded_offset_ok a raw)
                  (= (ocamlcc_embedded_add a b) (pack (bvadd x y)))
                  (= (ocamlcc_embedded_sub a b) (pack (bvsub x y)))
                  (= (ocamlcc_embedded_mul a b) (pack (bvmul x y)))
                  (= (ocamlcc_embedded_neg a) (pack (bvneg x)))
                  (= (ocamlcc_embedded_offset a raw) (pack (bvadd x ((_ extract 30 0) raw)))))))
(check-sat) ; proof embedded-arithmetic
(pop 1)
(push 1)
(assert (distinct (bvadd a b) (pack (bvadd x y))))
(check-sat) ; witness embedded-arithmetic
(pop 1)

; Trapping is part of the interface. Division of min_int by -1 fits the
; signed C intermediate, then wraps when packed back into 31 bits.
; Check decoding separately in this conjunction to share the two wide
; division terms with the implementation during bit-vector rewriting.
(define-fun sx () (_ BitVec 32) (ocamlcc_embedded_to_int a))
(define-fun sy () (_ BitVec 32) (ocamlcc_embedded_to_int b))
(define-fun divisor-zero () Bool (= y (_ bv0 31)))
(push 1)
(assert (not (and (= sx ((_ sign_extend 1) x)) (= sy ((_ sign_extend 1) y))
                  (ocamlcc_embedded_div_ok a b) (ocamlcc_embedded_mod_ok a b)
                  (= (ocamlcc_embedded_div_trap a b) divisor-zero)
                  (= (ocamlcc_embedded_mod_trap a b) divisor-zero)
                  (=> (not divisor-zero)
                      (and (= (ocamlcc_embedded_div a b)
                              (pack ((_ extract 30 0) (bvsdiv sx sy))))
                           (= (ocamlcc_embedded_mod a b)
                              (pack ((_ extract 30 0) (bvsrem sx sy)))))))))
(check-sat) ; proof embedded-division
(pop 1)
(push 1)
; Comparing the tagged divisor itself to zero misses a zero payload.
(assert (distinct (= b (_ bv0 32)) divisor-zero))
(check-sat) ; witness embedded-division
(pop 1)

(push 1)
(assert (not (and (ocamlcc_embedded_and_ok a b) (ocamlcc_embedded_or_ok a b)
                  (ocamlcc_embedded_xor_ok a b) (ocamlcc_embedded_not_ok a)
                  (= (ocamlcc_embedded_and a b) (pack (bvand x y)))
                  (= (ocamlcc_embedded_or a b) (pack (bvor x y)))
                  (= (ocamlcc_embedded_xor a b) (pack (bvxor x y)))
                  (= (ocamlcc_embedded_not a) (ite (= x (_ bv0 31)) #x00000003 #x00000001)))))
(check-sat) ; proof embedded-bitwise
(pop 1)
(push 1)
(assert (distinct (bvxor a b) (pack (bvxor x y))))
(check-sat) ; witness embedded-bitwise
(pop 1)

; The embedded runtime masks the count to five bits before shifting.
(define-fun shift () (_ BitVec 31) (bvand y (_ bv31 31)))
(push 1)
(assert (not (and (ocamlcc_embedded_lsl_ok a b) (ocamlcc_embedded_lsr_ok a b)
                  (ocamlcc_embedded_asr_ok a b)
                  (= (ocamlcc_embedded_lsl a b) (pack (bvshl x shift)))
                  (= (ocamlcc_embedded_lsr a b) (pack (bvlshr x shift)))
                  (= (ocamlcc_embedded_asr a b) (pack (bvashr x shift))))))
(check-sat) ; proof embedded-shifts
(pop 1)
(push 1)
(assert (distinct (ocamlcc_embedded_asr a b) (pack (bvlshr x shift))))
(check-sat) ; witness embedded-shifts
(pop 1)

; [isout] compares unsigned bounds, unlike signed compare_ints.
(push 1)
(assert (not (and (ocamlcc_embedded_compare_ints_ok a b) (ocamlcc_embedded_isout_ok a b)
                  (= (ocamlcc_embedded_compare_ints a b)
                     (ite (bvslt x y) #xffffffff (ite (= x y) #x00000001 #x00000003)))
                  (= (ocamlcc_embedded_isout a b) (ite (bvult x y) #x00000003 #x00000001)))))
(check-sat) ; proof embedded-order
(pop 1)
(push 1)
(assert (distinct (bvult x y) (bvslt x y)))
(check-sat) ; witness embedded-order
(pop 1)
