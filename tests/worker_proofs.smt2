; Single transitions in the domain, fiber and ocpkg protocols. Each check
; assumes a valid starting state and serial execution of the stated step.
(set-logic QF_LIA)
(define-fun bit ((p Bool)) Int (ite p 1 0))

; Domain.Index. The free list and live domains partition [0, peak).
; Watch one arbitrary live index. A returned slot never aliases it.
(push 1)
(declare-const live Int)
(declare-const free Int)
(declare-const head Int)
(declare-const watch Int)
(define-fun peak () Int (+ live free))
(assert (and (> live 0) (>= free 0) (<= 0 watch) (< watch peak)))
(assert (=> (> free 0) (and (< 0 head) (< head peak) (distinct head watch))))
(define-fun fresh () Int (ite (= free 0) live head))
(define-fun after-free () Int (ite (= free 0) 0 (- free 1)))
(define-fun after-peak () Int (+ live 1 after-free))
(define-fun valid-index ((i Int)) Bool
  (and (< 0 i) (< i after-peak) (distinct i watch)
       (= after-peak (ite (> free 0) peak (+ peak 1)))))
(push 1)
(assert (not (valid-index fresh)))
(check-sat) ; proof domain-index
(pop 1)
; Using the live count despite a free slot can collide with a live domain.
(assert (and (> live 1) (> free 0) (= live watch) (not (valid-index live))))
(check-sat) ; witness domain-index
(pop 1)

; runtime/fiber.c. Track one mortal object that may be referenced by
; the scheduler, the old DLS root and the new DLS root simultaneously.
(push 1)
(declare-const scheduler Bool)
(declare-const old Bool)
(declare-const incoming Bool)
(declare-const outside Int)
(assert (>= outside 0))
(define-fun initial () Int (+ outside (bit scheduler) (bit old)))
(assert (=> incoming (> initial 0)))
(define-fun replace-root ((retain-first Bool)) Bool
  (let ((retained (bit incoming)) (released (bit old)))
    (let ((during (ite retain-first (+ initial retained) (- initial released)))
          (after (- (+ initial retained) released)))
      (and (=> incoming (> during 0))
           (= after (+ outside (bit scheduler) (bit incoming)))
           ; Detach and release both roots at thread exit.
           (= (- after (bit scheduler) (bit incoming)) outside)))))
(push 1)
(assert (not (replace-root true)))
(check-sat) ; proof thread-root
(pop 1)
; Releasing before retaining can retire the very object being installed.
(assert (not (replace-root false)))
(check-sat) ; witness thread-root
(pop 1)

; Fiber.Deadline on native OCaml. Times are monotonic nanoseconds. Check
; saturation before the multiplication, choosing the earlier timer, and
; ceiling the remaining interval to milliseconds for the poller.
(push 1)
(define-fun max-ns () Int 4611686018427387903)
(define-fun max-ms () Int 2147483647)
(declare-const start Int)
(declare-const ms Int)
(declare-const now Int)
(declare-const other Int)
(assert (and (<= 0 start now max-ns) (<= 0 ms max-ns) (<= 0 other max-ns)))
(define-fun fits () Bool (<= ms (div (- max-ns start) 1000000)))
(define-fun requested () Int (+ start (* ms 1000000)))
(define-fun deadline () Int (ite fits requested max-ns))
(define-fun earliest () Int (ite (<= deadline other) deadline other))
(define-fun left () Int (- earliest now))
(define-fun ceil-ms () Int (+ 1 (div (- left 1) 1000000)))
(define-fun timeout () Int
  (ite (<= left 0) 0 (ite (> ceil-ms max-ms) max-ms ceil-ms)))
(define-fun correct-poll ((delay Int)) Bool
  (and (= fits (<= requested max-ns))
       (<= start deadline max-ns)
       (=> fits (<= (* ms 1000000) max-ns))
       (<= 0 delay max-ms)
       (= (= delay 0) (or (<= deadline now) (<= other now)))
       (=> (> delay 0)
           (and (< (* (- delay 1) 1000000) left)
                (or (= delay max-ms) (<= left (* delay 1000000)))))))
(push 1)
(assert (not (correct-poll timeout)))
(check-sat) ; proof fiber-poll-delay
(pop 1)
; Truncation can report zero before the first of the timers is due.
(assert (and (< 0 left 1000000) (not (correct-poll (div left 1000000)))))
(check-sat) ; witness fiber-poll-delay
(pop 1)

; Pkg_parallel.run_dag. The caller of a nested pool may already own one
; slot. One child may borrow it. All others must read a token from the pipe.
(push 1)
(declare-const jobs Int)
(declare-const other Int)
(declare-const available Int)
(declare-const owned Int)
(declare-const held Bool)
(declare-const busy Bool)
(assert (and (> jobs 1) (>= other 0) (>= available 0) (>= owned 0) (=> busy held)
             (= jobs (+ other available owned (bit held)))))
(define-fun borrow () Bool (and held (not busy)))
(define-fun take-pipe () Bool (and (not borrow) (> available 0)))
(define-fun reserved () Bool (or borrow take-pipe))
(define-fun left () Int (- available (bit take-pipe)))
(define-fun active () Int (+ owned (bit take-pipe) (bit (or busy borrow))))
(define-fun schedule ((give-back Bool)) Bool
  (and (>= left 0) (<= active jobs)
       (= active (+ owned (bit busy) (bit reserved)))
       (= (+ active other left (bit (and held (not (or busy borrow))))) jobs)
       ; A failed spawn or a reaped worker returns just its own slot.
       (= (+ left (bit (and take-pipe give-back))) available)
       (= (and (or busy borrow) (not (and give-back borrow))) busy)))
(push 1)
(assert (not (schedule true)))
(check-sat) ; proof ocpkg-worker-slots
(pop 1)
; A pipe-creation failure used to strand the acquired token.
(assert (and take-pipe (not (schedule false))))
(check-sat) ; witness ocpkg-worker-slots
(pop 1)

; Pkg_parallel.send_frame and drain_frames. Model the four octets read by
; get_int32_be, signed extension to Int64 and masking before narrowing. The
; buffer capacity may be any valid string limit on either target.
(push 1)
(declare-const a Int)
(declare-const b Int)
(declare-const c Int)
(declare-const d Int)
(declare-const cap Int)
(declare-const avail Int)
(assert (and (<= 0 a 255) (<= 0 b 255) (<= 0 c 255) (<= 0 d 255)
             (<= 4 avail cap 4611686018427387903)))
(define-fun word () Int (+ (* 16777216 a) (* 65536 b) (* 256 c) d))
(define-fun signed () Int (ite (>= a 128) (- word 4294967296) word))
(define-fun unsigned () Int (mod signed 4294967296))
(define-fun frame ((len Int)) Bool
  (let ((fits (<= len (- cap 4))) (complete (<= 4 (- avail len))))
    (and (= fits (<= (+ 4 word) cap))
         (=> fits (and (= len word) (<= 0 len (- cap 4))
                       (= complete (<= (+ 4 word) avail))))
         ; A successful advance leaves precisely the unconsumed suffix.
         (=> (and fits complete)
             (and (<= 4 (+ 4 len) avail) (= (- avail (+ 4 len)) (- avail 4 word)))))))
(push 1)
(assert (not (frame unsigned)))
(check-sat) ; proof ocpkg-frame-length
(pop 1)
; Narrowing to a 31-bit OCaml int first can turn a huge wire length into
; a small, positive and apparently complete frame.
(define-fun narrow () Int (mod signed 2147483648))
(assert (and (< cap 1073741824) (> narrow 0) (<= (+ 4 narrow) avail)
             (> word cap) (not (frame narrow))))
(check-sat) ; witness ocpkg-frame-length
(pop 1)
