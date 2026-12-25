; Scalar helpers called by the nghttp2 and LSQUIC connectors.
(set-logic QF_BV)
; C HELPERS
(define-sort U64 () (_ BitVec 64))
(define-sort U32 () (_ BitVec 32))
(define-sort U8 () (_ BitVec 8))
(define-sort Wide () (_ BitVec 66))
(define-fun wide ((x U64)) Wide ((_ zero_extend 2) x))
(define-fun flag ((test Bool)) U32 (ite test (_ bv1 32) (_ bv0 32)))
(define-fun zero () U64 (_ bv0 64))
(define-fun invalid () U64 #xffffffffffffffff)
(declare-const used U64)
(declare-const name U64)
(declare-const value U64)
(declare-const limit U32)
(define-fun budget () U64 ((_ zero_extend 32) limit))

; Addition is mathematical here. Three size_t values and the RFC 9113
; per-field cost fit in 66 bits, even if every input is SIZE_MAX.
(define-fun fields () Wide (bvadd (wide used) (wide name) (wide value)))
(define-fun charged () Wide (bvadd fields (_ bv32 66)))
(define-fun h2-total () U64 (h2_header_total used name value limit))
(push 1)
(assert (not (and (h2_header_total_ok used name value limit)
                  (ite (bvule charged (wide budget))
                       (= (wide h2-total) charged)
                       (= h2-total zero)))))
(check-sat) ; proof h2-header-budget
(pop 1)
(push 1)
; Charging in a native word can make an oversized field appear to fit.
(assert (and (bvugt charged (wide budget)) (bvule ((_ extract 63 0) charged) budget)
             (distinct ((_ extract 63 0) charged) zero)))
(check-sat) ; witness h2-header-budget
(pop 1)

; Copy at most the available space and 24-bit DATA limit. Either the chunk
; is drained, the destination is full or we have the longest legal frame.
(declare-const offset U64)
(declare-const length U64)
(declare-const capacity U64)
(define-fun max-data () U64 (_ bv16777215 64))
(define-fun taken () U64 (h2_read_size offset length capacity))
(define-fun after () Wide (bvadd (wide offset) (wide taken)))
(push 1)
(assert (not (and (h2_read_size_ok offset length capacity)
                  (ite (bvugt offset length) (= taken invalid)
                    (and (bvule taken capacity) (bvule taken max-data)
                         (bvule after (wide length))
                         (or (= after (wide length)) (= taken capacity) (= taken max-data))
                         (= (= taken zero) (or (= offset length) (= capacity zero))))))))
(check-sat) ; proof h2-read-size
(pop 1)
(push 1)
(assert (and (bvult offset length) (bvule capacity max-data) (bvugt capacity taken)))
(check-sat) ; witness h2-read-size
(pop 1)

; Check the no-copy callback independently, even for unexpected lengths.
(declare-const data U64)
(define-fun fits () Bool
  (and (bvule data max-data) (bvule (bvadd (wide offset) (wide data)) (wide length))))
(push 1)
(assert (not (and (h2_frame_fits_ok offset length data)
                  (= (h2_frame_fits offset length data) (flag fits)))))
(check-sat) ; proof h2-frame-range
(pop 1)
(push 1)
; Comparing with length - offset alone lets an invalid offset underflow.
(assert (and (bvule data max-data) (bvule data (bvsub length offset)) (not fits)))
(check-sat) ; witness h2-frame-range
(pop 1)

; For any writev prefix, queue the exact unsent suffix of the 9-byte
; header and DATA. For an arbitrary index into that suffix, reconstruct
; the absolute frame position from the two buffers used by queue_pending.
(declare-const written U64)
(declare-const index U64)
(define-fun header () U64 (_ bv9 64))
(define-fun frame () U64 (bvadd header data))
(define-fun left () U64 (h2_header_left written))
(define-fun skip () U64 (h2_data_skip written))
(define-fun tail () U64 (bvadd left (bvsub data skip)))
(define-fun position () U64
  (ite (bvult index left)
       (bvadd (bvsub header left) index)
       (bvadd header skip (bvsub index left))))
(push 1)
(assert (and (bvule data max-data) (bvule written frame) (bvult index frame)))
(push 1)
(assert (not (and (h2_header_left_ok written) (h2_data_skip_ok written)
                  (bvule left header) (bvule skip data)
                  (= tail (bvsub frame written))
                  (=> (bvult index (bvsub frame written))
                      (and (= position (bvadd written index))
                           (= (bvult index left) (bvult (bvadd written index) header))
                           (bvult (bvadd written index) frame))))))
(check-sat) ; proof h2-short-write
(pop 1)
(push 1)
; Treating a short header write as a completed header loses bytes.
(assert (and (bvult written header) (distinct (bvsub data skip) tail)))
(check-sat) ; witness h2-short-write
(pop 1)
(pop 1)

; LSXPACK reserves a field slot and space for each decoded name and value.
; prepare and add_field use the same check with value = 0.
(declare-const count U32)
(define-fun room () Bool
  (and (bvult count (_ bv96 32)) (bvule fields (_ bv32768 66))))
(push 1)
(assert (not (and (h3_field_fits_ok count used name value)
                  (= (h3_field_fits count used name value) (flag room)))))
(check-sat) ; proof h3-header-budget
(pop 1)
(push 1)
; Adding untrusted lengths before checking space can wrap.
(assert (and (bvult count (_ bv96 32)) (bvule used (_ bv32768 64))
             (bvule (bvadd name value) (bvsub (_ bv32768 64) used)) (not room)))
(check-sat) ; witness h3-header-budget
(pop 1)

; The scheduler polls immediately for overdue events. Otherwise it rounds
; up to the first millisecond that covers the tick, up to 200 ms.
(declare-const us U32)
(define-fun delay () U32 (h3_delay_ms us))
(define-fun micros () U32 (bvmul delay (_ bv1000 32)))
(push 1)
(assert (not (and (h3_delay_ms_ok us) (bvule delay (_ bv200 32))
                  (ite (bvsle us (_ bv0 32)) (= delay (_ bv0 32))
                    (ite (bvugt us (_ bv200000 32)) (= delay (_ bv200 32))
                      (and (bvuge micros us) (bvult (bvsub micros us) (_ bv1000 32))))))))
(check-sat) ; proof h3-tick-delay
(pop 1)
(push 1)
; Truncating a positive sub-millisecond tick causes immediate polling.
(assert (and (bvugt us (_ bv0 32)) (bvult us (_ bv1000 32))
             (distinct (bvudiv us (_ bv1000 32)) delay)))
(check-sat) ; witness h3-tick-delay
(pop 1)

; RFC 9000 §16 reserves the leading bits for the width. Non-minimal
; encodings are valid here. Only our four-byte heartbeat gets echoed.
(declare-const first U8)
(declare-const size U64)
(define-fun width () U64
  (ite (bvult first #x40) (_ bv1 64)
    (ite (bvult first #x80) (_ bv2 64) (ite (bvult first #xc0) (_ bv4 64) (_ bv8 64)))))
(define-fun prefix () U64 (h3_ping_prefix first size))
(push 1)
(assert (not (and (h3_ping_prefix_ok first size)
                  (= prefix (ite (= size (bvadd width (_ bv4 64))) width zero))
                  (=> (distinct prefix zero)
                      (and (bvult prefix size) (bvule size (_ bv12 64)))))))
(check-sat) ; proof h3-heartbeat-prefix
(pop 1)
(push 1)
; A range check alone would accept a truncated prefix.
(assert (and (bvuge size (_ bv5 64)) (bvult size width) (= prefix zero)))
(check-sat) ; witness h3-heartbeat-prefix
(pop 1)

; At most six complete octets follow the six payload bits before the
; final octet. Every append preserves the high bits and adds exactly eight.
(declare-const high (_ BitVec 54))
(declare-const low U8)
(define-fun acc () U64 ((_ zero_extend 10) high))
(define-fun appended () U64 (concat #b00 high low))
(push 1)
(assert (not (and (h3_append_octet_ok acc low) (= (h3_append_octet acc low) appended))))
(check-sat) ; proof h3-prefix-step
(pop 1)
(push 1)
(assert (distinct (bvor (bvshl acc (_ bv7 64)) ((_ zero_extend 56) low)) appended))
(check-sat) ; witness h3-prefix-step
(pop 1)

; A Quarter Stream ID denotes a client bidirectional request stream. Reject
; any value whose exact product by four is outside 62 bits (RFC 9297 §2.1).
(declare-const quarter U64)
(define-fun product () Wide (concat quarter #b00))
(define-fun request () U64 (h3_request_id quarter))
(push 1)
(assert (not (and (h3_request_id_ok quarter)
                  (ite (bvult product (_ bv4611686018427387904 66))
                       (= (wide request) product)
                       (= request invalid)))))
(check-sat) ; proof h3-request-stream
(pop 1)
(push 1)
; Decoding all 62 payload bits as a valid Quarter Stream ID is too lax.
(assert (and (bvult quarter (_ bv4611686018427387904 64))
             (distinct (bvshl quarter (_ bv2 64)) request)))
(check-sat) ; witness h3-request-stream
(pop 1)

; All datagrams, including zero bytes, truncated prefixes, and non-minimal
; encodings. The high byte of packet is p[0]. Any bytes beyond size are
; arbitrary. The definedness check requires every load to be in range.
(declare-const packet U64)
(define-fun tag () (_ BitVec 2) ((_ extract 63 62) packet))
(define-fun bytes () U64 (bvshl (_ bv1 64) ((_ zero_extend 62) tag)))
(define-fun payload () U64
  (ite (= tag #b00) ((_ zero_extend 58) ((_ extract 61 56) packet))
  (ite (= tag #b01) ((_ zero_extend 50) ((_ extract 61 48) packet))
  (ite (= tag #b10) ((_ zero_extend 34) ((_ extract 61 32) packet))
                    ((_ zero_extend 2) ((_ extract 61 0) packet))))))
(define-fun heartbeat () Bool
  (and (= size (bvadd bytes (_ bv4 64))) (= ((_ extract 63 60) payload) #x0)))
(define-fun decoded () U64 (h3_ping_id packet size))
(push 1)
(assert (not (and (h3_ping_id_ok packet size)
                  (= decoded (ite heartbeat (concat ((_ extract 61 0) payload) #b00) invalid)))))
(check-sat) ; proof h3-heartbeat-id
(pop 1)
(push 1)
; Stopping the loop one byte early can select a different session.
(assert (and heartbeat (= tag #b11)
             (distinct decoded (bvshl (bvlshr payload (_ bv8 64)) (_ bv2 64)))))
(check-sat) ; witness h3-heartbeat-id
(pop 1)
