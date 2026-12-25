; Local induction obligations over arbitrary capacities, indices and contents.
; Use mathematical integers for the specification. OCaml index additions
; either wrap explicitly (concat) or must be proved to stay in range.
(set-logic QF_AUFLIA)
(declare-const native Bool)
; TARGET
(define-fun limit () Int (ite native 4611686018427387904 1073741824))
(define-fun size ((n Int)) Bool (and (<= 0 n) (< n limit)))
(define-fun fits ((p Int) (n Int) (cap Int)) Bool
  (and (size cap) (<= 0 p) (<= 0 n) (<= (+ p n) cap)))
(define-fun bit ((b Bool)) Int (ite b 1 0))

; CamlinternalBulkOps.array_append / array_concat.measure. Two nonnegative
; lengths can cross the sign bit once. The saved seed denotes a nonempty array
; iff the mathematical total so far is positive, including leading empties.
(push 1)
(declare-const total Int)
(declare-const len Int)
(declare-const seeded Bool)
(assert (and (size total) (size len) (= seeded (> total 0))))
(define-fun sum () Int (+ total len))
(define-fun next () Int (ite (< sum limit) sum (- sum (* 2 limit))))
(define-fun accept-length ((reject Bool) (seed Bool)) Bool
  (and (= reject (not (size sum)))
       (=> (not reject)
           (and (= next sum) (= seed (> next 0))
                (fits 0 total next) (fits total len next)))))
(push 1)
(assert (not (accept-length (< next total) (or seeded (and (= total 0) (> len 0))))))
(check-sat) ; proof concat-length
(pop 1)
; A non-strict check rejects a trailing empty array.
(assert (not (accept-length (<= next total) (or seeded (> len 0)))))
(check-sat) ; witness concat-length
(pop 1)

; CamlinternalChannel.read_buffered and Lwt_io.read_some after fill.
; Consume precisely the postconditions proved for CamlinternalSlice.take.
(push 1)
(declare-const cap Int)
(declare-const maxbuf Int)
(declare-const cur Int)
(declare-const available-end Int)
(declare-const pos Int)
(declare-const len Int)
(declare-const n Int)
(assert (and (fits pos len cap) (size maxbuf) (<= 0 cur available-end maxbuf)))
(assert (and (<= 0 n len) (<= (+ cur n) available-end)
             (or (= n len) (= (+ cur n) available-end))))
(define-fun cursor-safe ((next Int)) Bool
  (and (fits cur n maxbuf) (fits pos n cap)
       (size next) (= (- next cur) n) (<= next available-end)
       (= (= n 0) (or (= len 0) (= cur available-end)))))
(push 1)
(assert (not (cursor-safe (+ cur n))))
(check-sat) ; proof buffered-read
(pop 1)
(assert (not (cursor-safe (+ cur len))))
(check-sat) ; witness buffered-read
(pop 1)

; Lwt_io.read_into and read_into_exactly must validate the whole request
; before even the first fill. A clipped copy might fit an invalid request.
(push 1)
(declare-const pos Int)
(declare-const len Int)
(declare-const cap Int)
(declare-const available Int)
(assert (and (size cap) (size available) (<= (- limit) pos) (< pos limit)
             (<= (- limit) len) (< len limit)))
(define-fun clipped () Int (ite (< len available) len available))
(define-fun valid-request ((checked Int)) Bool
  (and (<= 0 pos) (<= 0 checked) (<= pos (- cap checked))))
(define-fun read-policy ((checked Int)) Bool
  (let ((accept (valid-request checked)))
    (and (= accept (fits pos len cap))
         (= (and accept (distinct len 0)) (and (fits pos len cap) (> len 0)))
         (=> accept (and (fits pos clipped cap)
                         (fits (+ pos clipped) (- len clipped) cap))))))
(push 1)
(assert (not (read-policy len)))
(check-sat) ; proof validate-before-refill
(pop 1)
(assert (and (> clipped 0) (not (read-policy clipped))))
(check-sat) ; witness validate-before-refill
(pop 1)

; CamlinternalMarshal.from_channel. A single growth is enough to accommodate
; a complete chunk, including the shorter final chunk. Use only the proved
; postconditions for take and grow, parameterized over positive chunk sizes.
(push 1)
(declare-const total Int)
(declare-const cap Int)
(declare-const chunk Int)
(declare-const pos Int)
(declare-const want Int)
(declare-const grown Int)
(assert (and (size total) (size chunk) (> chunk 0) (<= 0 pos cap total) (< pos total)
             (or (= cap total) (>= cap chunk))))
(assert (and (<= 0 want chunk) (<= (+ pos want) total)
             (or (= want chunk) (= (+ pos want) total))))
(assert (and (<= cap grown total) (<= (- grown cap) cap)
             (or (= grown total) (= (- grown cap) cap))))
(define-fun enough-space ((resize Bool)) Bool
  (let ((next (ite resize grown cap)) (end (+ pos want)))
    (and (fits 0 pos next) (fits pos want next) (< pos end) (size end)
         (<= cap next total) (or (= next total) (>= next chunk))
         (< (- total end) (- total pos)))))
(push 1)
(assert (not (enough-space (> (+ pos want) cap))))
(check-sat) ; proof marshal-refill
(pop 1)
; Looking only at the current cursor misses a chunk crossing the end.
(assert (not (enough-space (> pos cap))))
(check-sat) ; witness marshal-refill
(pop 1)

; Exact reads (Lwt_io, CamlinternalMarshal) and complete writes (Lwt_io,
; ocamlcc_raw_fd_write). The descriptor may fail, return zero or transfer
; a positive prefix. No fairness or eventual OS response is assumed.
(push 1)
(declare-const cap Int)
(declare-const start Int)
(declare-const request Int)
(declare-const pos Int)
(declare-const left Int)
(declare-const n Int)
(assert (fits start request cap))
(define-fun invariant ((p Int) (k Int)) Bool
  (and (fits p k cap) (<= start p) (= (+ p k) (+ start request))))
(define-fun correct-step ((repeat Bool)) Bool
  (and (invariant start request)
       (=> (and (invariant pos left) (= left 0)) (= pos (+ start request)))
       (=> (and (invariant pos left) (> left 0) (<= n left))
           (and (= repeat (> n 0))
                (=> repeat
                    (and (fits pos n cap) (invariant (+ pos n) (- left n))
                         (size (+ pos n)) (size (- left n)) (< (- left n) left)
                         (= (- (+ start request) (+ pos n)) (- left n))))))))
(push 1)
(assert (not (correct-step (> n 0))))
(check-sat) ; proof transfer-progress
(pop 1)
; Retrying a zero-byte write would leave both cursors unchanged.
(assert (and (= n 0) (not (correct-step (>= n 0)))))
(check-sat) ; witness transfer-progress
(pop 1)

; ocamlcc_bulk_array_blit: source and destination are the same array only
; when alias is true. After k iterations each written cell holds its value
; from the source snapshot. The rest still holds the old destination.
; Instantiate the invariant at an arbitrary observation j and the next read.
(push 1)
(declare-const src (Array Int Int))
(declare-const dst (Array Int Int))
(declare-const current (Array Int Int))
(declare-const alias Bool)
(declare-const s Int)
(declare-const d Int)
(declare-const slen Int)
(declare-const dlen Int)
(declare-const n Int)
(declare-const k Int)
(declare-const j Int)
(assert (and (fits s n slen) (fits d n dlen) (<= 0 k n)
             (=> alias (and (= src dst) (= slen dlen)))))
(define-fun cell ((back Bool) (done Int) (at Int)) Int
  (let ((i (- at d)))
    (ite (ite back (and (<= (- n done) i) (< i n)) (and (<= 0 i) (< i done)))
         (select src (+ s i)) (select dst at))))
(define-fun preserves-copy ((back Bool)) Bool
  (let ((i (ite back (- n 1 k) k)))
    (let ((read (+ s i)) (write (+ d i)))
      (let ((word (ite alias (select current read) (select src read))))
        (and (= (cell back 0 j) (select dst j))
             (= (cell back n j)
                (ite (and (<= d j) (< j (+ d n))) (select src (+ s (- j d))) (select dst j)))
             (=> (or (= n 0) (and alias (= s d))) (= (cell back n j) (select dst j)))
             (=> (< k n) (and (fits read 1 slen) (fits write 1 dlen) (size (+ k 1))))
             (=> (and (< k n) (= (select current j) (cell back k j))
                      (= (select current read) (cell back k read)))
                 (and (= word (select src read))
                      (= (select (store current write word) j) (cell back (+ k 1) j)))))))))
(push 1)
(assert (not (preserves-copy (and alias (> d s)))))
(check-sat) ; proof overlapping-array-blit
(pop 1)
; With right overlap, always moving forward can read an overwritten field.
(assert (not (preserves-copy false)))
(check-sat) ; witness overlapping-array-blit
(pop 1)

; array_replace_borrowed. Count one arbitrary mortal child and allow old
; and incoming to coincide. A borrowed distinct input has a backing owner.
(push 1)
(declare-const old Int)
(declare-const incoming Int)
(declare-const child Int)
(declare-const outside Int)
(assert (>= outside 0))
(assert (=> (and (= incoming child) (distinct old incoming)) (> outside 0)))
(define-fun before () Int (+ outside (bit (= old child))))
(define-fun balanced ((retain Bool)) Bool
  (let ((held (+ before (bit (and retain (= incoming child))))))
    (and (=> (= incoming child) (> before 0))
         (= (ite (= old incoming) before (- held (bit (= old child))))
            (+ outside (bit (= incoming child)))))))
(push 1)
(assert (not (balanced true)))
(check-sat) ; proof borrowed-element
(pop 1)
(assert (not (balanced false)))
(check-sat) ; witness borrowed-element
(pop 1)

; Embedded release_children_iter. Pending counts unprocessed outgoing edges
; of retired blocks. Active counts edges still in live blocks. Moving all
; k outgoing edges of a new retiree onto the worklist preserves the number
; of outstanding decrements except for the single edge just processed.
; The child may have several incoming edges on the pending list.
(push 1)
(declare-const slots Int)
(declare-const live Int)
(declare-const pending Int)
(declare-const active Int)
(declare-const k Int)
(declare-const refs Int)
(declare-const incoming Int)
(declare-const index Int)
(assert (and (<= 1 live slots) (< slots 65535) (<= 1 refs 65534)
             (<= 0 index) (< index slots)
             (<= 1 incoming pending) (<= incoming refs) (<= 0 k active)))
(define-fun release-step ((retire Bool)) Bool
  (let ((moved (ite retire k 0)) (next-live (- live (bit retire))))
    (let ((work (+ (- pending 1) moved)) (edges (- active moved)))
      (and (= retire (= (- refs 1) 0)) (<= 0 next-live slots)
           (<= 0 (- incoming 1) (- refs 1)) (<= (- incoming 1) work)
           (=> retire (and (= incoming 1) (< index 65535)))
           (<= 0 work) (<= 0 edges) (= (+ work edges) (- (+ pending active) 1))))))
(push 1)
(assert (not (release-step (= refs 1))))
(check-sat) ; proof embedded-release
(pop 1)
(assert (and (> incoming 1) (not (release-step (<= refs 2)))))
(check-sat) ; witness embedded-release
(pop 1)

; Domain.DLS.slots. A key created in another domain can jump over many
; indices. Growth must leave room for that key and preserve every old cell.
(push 1)
(declare-const len Int)
(declare-const key Int)
(declare-const cap Int)
(declare-const doubled Int)
(declare-const old (Array Int Int))
(declare-const cell Int)
(declare-const value Int)
(assert (and (size len) (size cap) (<= len key) (< key cap)))
; Postconditions of CamlinternalSlice.grow.
(assert (and (<= len doubled) (<= doubled cap) (<= (- doubled len) len)
             (or (= doubled cap) (= (- doubled len) len))))
(define-fun grown ((capacity Int)) Bool
  (and (fits 0 len capacity) (fits key 1 capacity)
       (<= capacity cap) (size (+ key 1))
       (=> (and (<= 0 cell) (< cell len))
           (= (select (store old key value) cell) (select old cell)))))
(push 1)
(assert (not (grown (ite (< doubled (+ key 1)) (+ key 1) doubled))))
(check-sat) ; proof domain-slot-growth
(pop 1)
; Doubling alone misses a distant key.
(assert (and (> len 0) (not (grown doubled))))
(check-sat) ; witness domain-slot-growth
(pop 1)

; Buffered output. Under the per-channel lock, committed bytes plus the
; cursor increase by the full write. With a full buffer, flush first
; and either write directly or start the next buffer at zero.
(push 1)
(declare-const cur Int)
(declare-const len Int)
(declare-const cap Int)
(declare-const unbuffered Bool)
(assert (and (size cap) (> cap 0) (fits 0 cur cap) (size len) (> len 0)))
(define-fun append () Bool (and (not unbuffered) (fits cur len cap)))
(define-fun direct () Bool (or unbuffered (>= len cap)))
(define-fun delta () Int (ite append 0 (+ cur (ite direct len 0))))
(define-fun cursor () Int (ite append (+ cur len) (ite direct 0 len)))
(define-fun preserves ((next Int)) Bool
  (and (fits 0 next cap) (= (+ delta next) (+ cur len))
       (=> unbuffered (= next 0))))
(push 1)
(assert (not (preserves cursor)))
(check-sat) ; proof channel-output
(pop 1)
; Resetting the cursor to the new length on append loses the old prefix.
(assert (and append (> cur 0) (not (preserves len))))
(check-sat) ; witness channel-output
(pop 1)
