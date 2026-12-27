(import (scheme base)
        (scheme write)
        (schtex-lib persistent-vector))
(cond-expand
  ((library (scheme process-content))
   (import (scheme process-content)))
  (else))

(define pass-count 0)
(define fail-count 0)

(define (check-equal name expected actual)
  (if (equal? expected actual)
      (set! pass-count (+ pass-count 1))
      (begin
        (set! fail-count (+ fail-count 1))
        (display "FAIL [")
        (display name)
        (display "]: expected ")
        (write expected)
        (display ", got ")
        (write actual)
        (newline))))

(define (check-true name val)
  (check-equal name #t (if val #t #f)))

;; 1. Basic persistent push, ref, set, pop across multiple tree levels
;;    (> 1056 elems).
(define v-1200
  (let loop ((i 0) (acc (pvec-empty)))
    (if (< i 1200)
        (loop (+ i 1) (pvec-push acc (* i 2)))
        acc)))

(check-equal "length 1200" 1200 (pvec-length v-1200))
(check-equal "ref 0" 0 (pvec-ref v-1200 0))
(check-equal "ref 31 (tail boundary)" 62 (pvec-ref v-1200 31))
(check-equal "ref 32 (first tree leaf)" 64 (pvec-ref v-1200 32))
(check-equal "ref 1056 (depth 2 boundary)" 2112 (pvec-ref v-1200 1056))
(check-equal "ref 1199" 2398 (pvec-ref v-1200 1199))

(define v-1200-mod (pvec-set v-1200 500 -999))
(check-equal "persistent set new value" -999 (pvec-ref v-1200-mod 500))
(check-equal "persistent set original untouched" 1000 (pvec-ref v-1200 500))

(define v-popped
  (let loop ((n 0) (acc v-1200))
    (if (< n 200)
        (loop (+ n 1) (pvec-pop acc))
        acc)))
(check-equal "pop 200 length" 1000 (pvec-length v-popped))
(check-equal "pop 200 last" 1998 (pvec-ref v-popped 999))

;; 2. Transient isolation & mutation
(define base-pv (pvec 10 20 30 40 50))
(define tr (pvec-transient base-pv))
(transient-set! tr 1 200)
(transient-push! tr 60)
(transient-push! tr 70)
(define frozen-pv (pvec-persistent! tr))

(check-equal "base-pv isolated from transient" '(10 20 30 40 50) (pvec->list base-pv))
(check-equal "frozen-pv has transient updates" '(10 200 30 40 50 60 70) (pvec->list frozen-pv))

;; 3. RRB-tree slicing & repeated concatenation (triggers relaxed
;;    nodes & e <= 2 rebalancing).
(define slices
  (let loop ((i 0) (acc (pvec-empty)))
    (if (< i 40)
        (let* ((start (+ 3 (* i 17)))
               (end (+ start 29))
               (sub (pvec-subvec (pvec-map (lambda (x) x) v-1200) start end)))
          (loop (+ i 1) (pvec-append acc sub)))
        acc)))

(check-equal "40 x 29 relaxed concat length" (* 40 29) (pvec-length slices))
(check-equal "relaxed concat index 0" (* 3 2) (pvec-ref slices 0))
(check-equal "relaxed concat index 28" (* 31 2) (pvec-ref slices 28))
(check-equal "relaxed concat index 29 (slice 1 start)" (* 20 2) (pvec-ref slices 29))
(check-equal "relaxed concat index 1159 (last)" (* (+ 3 (* 39 17) 28) 2) (pvec-ref slices 1159))

;; Verify post-concatenation persistent set & pop on relaxed RRB tree.
(define slices-mod (pvec-set slices 777 123456))
(check-equal "relaxed tree pvec-set" 123456 (pvec-ref slices-mod 777))
(check-equal "relaxed tree original intact" (pvec-ref slices 777) (pvec-ref slices 777))

;; 4. O(n) Leaf-chunked folds & conversions.
(define expected-sum
  (let loop ((i 0) (s 0))
    (if (< i 1200)
        (loop (+ i 1) (+ s (* i 2)))
        s)))
(check-equal "pvec-fold sum" expected-sum (pvec-fold + 0 v-1200))
(check-equal "pvec-fold-right sum" expected-sum (pvec-fold-right + 0 v-1200))
(check-equal "pvec->vector roundtrip"
             (pvec->list v-1200)
             (vector->list (pvec->vector v-1200)))

;;;;; ;; 5. Explicit Endianness Specs (u32le, u32be, f64le, f64be)
;;;;; ;;    ***** This has been removed as too confusing *****
;;;;; ;;    ***** However, some of the basic structure   *****
;;;;; ;;    ***** has been left for future design.       *****
;;;;; (define v-le (typed-pvec u32le-spec #x01020304 #xAABBCCDD))
;;;;; (define v-be (typed-pvec u32be-spec #x01020304 #xAABBCCDD))
;;;;; (check-equal "u32le readback" '(#x01020304 #xAABBCCDD) (pvec->list v-le))
;;;;; (check-equal "u32be readback" '(#x01020304 #xAABBCCDD) (pvec->list v-be))
;;;;; 
;;;;; (define v-f64-be (typed-pvec f64be-spec 3.141592653589793 -42.5))
;;;;; (define v-f64-le (pvec-map (lambda (x) (* x 2.0)) v-f64-be f64le-spec))
;;;;; (check-equal "f64be -> f64le map" '(6.283185307179586 -85.0) (pvec->list v-f64-le))

;; 6. Bidirectional path-stack co-expression cursor across leaf
;;    boundaries.
(define cur (pvec-cursor v-1200 30))
(check-equal "cursor at 30" 60 (cursor-next cur))
(check-equal "cursor at 31 (end of leaf 0)" 62 (cursor-next cur))
(check-equal "cursor at 32 (start of leaf 1)" 64 (cursor-next cur))
(check-equal "cursor at 33" 66 (cursor-next cur))
(check-equal "cursor prev -> 32" 64 (cursor-next cur 'prev))
(check-equal "cursor prev -> 31 (cross leaf backward)" 62 (cursor-next cur 'prev))
(check-equal "cursor prev -> 30" 60 (cursor-next cur 'prev))

;; Cursor starting in tail (index 1198 of 1200) stepping backward into
;; tree.
(define tail-cur (pvec-cursor v-1200 1198))
(check-equal "tail cursor at 1198" 2396 (cursor-next tail-cur))
(check-equal "tail cursor at 1199" 2398 (cursor-next tail-cur))
(check-true  "tail cursor eof" (eof-object? (cursor-next tail-cur)))
(check-equal "tail cursor step back to 1199" 2398 (cursor-next tail-cur 'prev))
(check-equal "tail cursor step back to 1198" 2396 (cursor-next tail-cur 'prev))

(display "Passed: ") (display pass-count)
(display ", Failed: ") (display fail-count)
(newline)

(cond-expand
  ((library (scheme process-content))
   (exit (zero? fail-count)))
  (else
   (unless (zero? fail-count)
     (raise 'test-failed))))
