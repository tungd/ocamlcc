; From the revision pinned by the webs-http3 native build, plus the
; heartbeat width predicate from the connector that consumes the bytes.
(set-logic QF_BV)
; C HELPERS
(define-sort U64 () (_ BitVec 64))
(declare-const x U64)

; A QUIC packet number fits exactly when its two high bits are clear.
(define-fun fits () Bool (= ((_ extract 63 62) x) #b00))
(push 1)
(assert (not (and (is_valid_packno_ok x)
                  (= (is_valid_packno x) (ite fits (_ bv1 32) (_ bv0 32))))))
(check-sat) ; proof lsquic-packet-number
(pop 1)
(push 1)
; Checking only the sign bit admits packet numbers above 2^62 - 1.
(assert (and (bvsge x (_ bv0 64)) (not fits)))
(check-sat) ; witness lsquic-packet-number
(pop 1)

; RFC 9000 §16. Check the prefix tag and the smallest possible encoding
; against independent high-bit tests for each payload width.
(define-fun small () Bool (= ((_ extract 63 6) x) (_ bv0 58)))
(define-fun medium () Bool (= ((_ extract 63 14) x) (_ bv0 50)))
(define-fun large () Bool (= ((_ extract 63 30) x) (_ bv0 34)))
(define-fun tag () U64 (vint_val2bits x))
(define-fun width () U64 (vint_size x))
(push 1)
(assert fits)
(push 1)
(assert (not (and (vint_val2bits_ok x) (vint_size_ok x)
                  (= tag (ite small (_ bv0 64) (ite medium (_ bv1 64)
                           (ite large (_ bv2 64) (_ bv3 64)))))
                  (= width (ite small (_ bv1 64) (ite medium (_ bv2 64)
                             (ite large (_ bv4 64) (_ bv8 64))))))))
(check-sat) ; proof lsquic-varint-width
(pop 1)
(push 1)
; An inclusive single-byte threshold incorrectly encodes 64 in six bits.
(assert (distinct (ite (bvule x (_ bv64 64)) (_ bv1 64) width) width))
(check-sat) ; witness lsquic-varint-width
(pop 1)
(pop 1)

; Any of the four tags may appear, even for a non-minimal encoding.
(declare-const code (_ BitVec 2))
(declare-const payload (_ BitVec 6))
(define-fun bits () U64 ((_ zero_extend 62) code))
(define-fun encoded () (_ BitVec 8) (concat code payload))
(define-fun size () U64 (bvshl (_ bv1 64) bits))
(define-fun shift () U64 (vint_bits2shift bits))
(push 1)
(assert (not (and (vint_bits2shift_ok bits)
                  (= (bvadd shift (_ bv2 64)) (bvmul size (_ bv8 64)))
                  (bvule shift (_ bv62 64))
                  (h3_ping_prefix_ok encoded (bvadd size (_ bv4 64)))
                  (= (h3_ping_prefix encoded (bvadd size (_ bv4 64))) size))))
(check-sat) ; proof lsquic-heartbeat-width
(pop 1)
(push 1)
; Treating all bits as payload leaves no room for the length prefix.
(assert (bvuge (bvmul size (_ bv8 64)) (_ bv64 64)))
(check-sat) ; witness lsquic-heartbeat-width
(pop 1)

; Compare the word prepared by LSQUIC's vint_write with the connector's
; full decoder. Model the subsequent network-order byte copy by placing
; the low size bytes at the top of a 64-bit string, with an arbitrary tail.
; The width may be non-minimal as long as the payload fits.
(declare-const tail U64)
(define-fun packed () U64 (vint_write_word x bits size))
(define-fun unused () U64 (bvsub (_ bv64 64) (bvmul size (_ bv8 64))))
(define-fun network ((word U64)) U64
  (bvor (bvshl word unused) (bvand tail (bvsub (bvshl (_ bv1 64) unused) (_ bv1 64)))))
(define-fun n () U64 (bvadd size (_ bv4 64)))
(define-fun stream () U64
  (ite (= ((_ extract 63 60) x) #x0) (concat ((_ extract 61 0) x) #b00) #xffffffffffffffff))
(push 1)
(assert (= (bvlshr x shift) (_ bv0 64)))
(push 1)
(assert (not (and (vint_bits2shift_ok bits) (vint_write_word_ok x bits size)
                  (= (bvlshr packed shift) bits)
                  (= (bvand packed (bvsub (bvshl (_ bv1 64) shift) (_ bv1 64))) x)
                  (h3_ping_id_ok (network packed) n)
                  (= (h3_ping_id (network packed) n) stream))))
(check-sat) ; proof lsquic-heartbeat-roundtrip
(pop 1)
; Omitting the width bits breaks even a valid multibyte request ID.
(assert (and (distinct bits (_ bv0 64)) (distinct stream #xffffffffffffffff)
             (distinct (h3_ping_id (network x) n) stream)))
(check-sat) ; witness lsquic-heartbeat-roundtrip
(pop 1)
