;; Copyright © 2026 Barry Schwartz
;;
;; Permission is hereby granted, free of charge, to any person
;; obtaining a copy of this software and associated documentation
;; files (the "Software"), to deal in the Software without
;; restriction, including without limitation the rights to use, copy,
;; modify, merge, publish, distribute, sublicense, and/or sell copies
;; of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions: The above
;; copyright notice and this permission notice shall be included in
;; all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
;; EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
;; MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
;; NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS
;; BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN
;; ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
;; CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

(define-library (schtex-lib persistent-vector)

  ;;
  ;; RRB tree persistent vectors.
  ;;
  
  (export
   ;; Constructors & predicates
   pvec?
   make-pvec
   pvec
   pvec-empty
   pvec-empty?

   ;; Core persistent operations
   pvec-length
   pvec-ref
   pvec-set
   pvec-push
   pvec-pop
   pvec-append
   pvec-subvec

   ;; Transients (batch mutation)
   pvec-transient
   transient?
   pvec-persistent!
   transient-ref
   transient-set!
   transient-push!
   transient-pop!

   ;; O(n) Leaf-chunked SRFI-133 style sequence operations &
   ;; conversions.
   pvec-fold
   pvec-fold-right
   pvec-map
   pvec-for-each
   pvec-find
   pvec-any
   pvec-every
   pvec->vector
   vector->pvec
   pvec->list
   list->pvec

   ;; Bidirectional two-call/cc co-expression cursor.
   pvec-cursor
   cursor-next

   ;; Support for SRFI-42 (schtex-lib eager-comprehension).
   pvec-ec
   :pvec
   )

  (import (scheme base)
          (scheme case-lambda)
          (scheme write)
          (schtex-lib eager-comprehension))
  (cond-expand
    ((library (scheme bitwise))
     (import (only (scheme bitwise)
                   bitwise-and arithmetic-shift)))
    ((library (srfi 151))
     (import (only (srfi 151)
                   bitwise-and arithmetic-shift)))
    ((library (srfi 60))
     (import (only (srfi 60)
                   bitwise-and arithmetic-shift)))
    (else
     (begin
       (define slib:error
         (let ((error error))
           (lambda args
             (let ((port (current-error-port)))
               (display "Error: " port)
               (for-each (lambda (x)
                           (display #\space port)
                           (write x port))
                         args)
               (error "")))))
       ;;;; "logical.scm", bit access and operations for integers for Scheme
;;; Copyright (C) 1991, 1993, 2001, 2003, 2005 Aubrey Jaffer
;
;Permission to copy this software, to modify it, to redistribute it,
;to distribute modified versions, and to use it for any purpose is
;granted, subject to the following restrictions and understandings.
;
;1.  Any copy made of this software must include this copyright notice
;in full.
;
;2.  I have made no warranty or representation that the operation of
;this software will be error-free, and I am under no obligation to
;provide any services, by way of maintenance, update, or otherwise.
;
;3.  In conjunction with products arising from the use of this
;material, there shall be no use of my name in any advertising,
;promotional, or sales literature without prior written consent in
;each case.

(define logical:boole-xor
 '#(#(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)
    #(1 0 3 2 5 4 7 6 9 8 11 10 13 12 15 14)
    #(2 3 0 1 6 7 4 5 10 11 8 9 14 15 12 13)
    #(3 2 1 0 7 6 5 4 11 10 9 8 15 14 13 12)
    #(4 5 6 7 0 1 2 3 12 13 14 15 8 9 10 11)
    #(5 4 7 6 1 0 3 2 13 12 15 14 9 8 11 10)
    #(6 7 4 5 2 3 0 1 14 15 12 13 10 11 8 9)
    #(7 6 5 4 3 2 1 0 15 14 13 12 11 10 9 8)
    #(8 9 10 11 12 13 14 15 0 1 2 3 4 5 6 7)
    #(9 8 11 10 13 12 15 14 1 0 3 2 5 4 7 6)
    #(10 11 8 9 14 15 12 13 2 3 0 1 6 7 4 5)
    #(11 10 9 8 15 14 13 12 3 2 1 0 7 6 5 4)
    #(12 13 14 15 8 9 10 11 4 5 6 7 0 1 2 3)
    #(13 12 15 14 9 8 11 10 5 4 7 6 1 0 3 2)
    #(14 15 12 13 10 11 8 9 6 7 4 5 2 3 0 1)
    #(15 14 13 12 11 10 9 8 7 6 5 4 3 2 1 0)))

(define logical:boole-and
 '#(#(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)
    #(0 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1)
    #(0 0 2 2 0 0 2 2 0 0 2 2 0 0 2 2)
    #(0 1 2 3 0 1 2 3 0 1 2 3 0 1 2 3)
    #(0 0 0 0 4 4 4 4 0 0 0 0 4 4 4 4)
    #(0 1 0 1 4 5 4 5 0 1 0 1 4 5 4 5)
    #(0 0 2 2 4 4 6 6 0 0 2 2 4 4 6 6)
    #(0 1 2 3 4 5 6 7 0 1 2 3 4 5 6 7)
    #(0 0 0 0 0 0 0 0 8 8 8 8 8 8 8 8)
    #(0 1 0 1 0 1 0 1 8 9 8 9 8 9 8 9)
    #(0 0 2 2 0 0 2 2 8 8 10 10 8 8 10 10)
    #(0 1 2 3 0 1 2 3 8 9 10 11 8 9 10 11)
    #(0 0 0 0 4 4 4 4 8 8 8 8 12 12 12 12)
    #(0 1 0 1 4 5 4 5 8 9 8 9 12 13 12 13)
    #(0 0 2 2 4 4 6 6 8 8 10 10 12 12 14 14)
    #(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))

(define (logical:ash-4 x)
  (if (negative? x)
      (+ -1 (quotient (+ 1 x) 16))
      (quotient x 16)))

(define (logical:reduce op4 ident)
  (lambda args
    (do ((res ident (op4 res (car rgs) 1 0))
	 (rgs args (cdr rgs)))
	((null? rgs) res))))

;@
(define logand
  (letrec
      ((lgand
	(lambda (n2 n1 scl acc)
	  (cond ((= n1 n2) (+ acc (* scl n1)))
		((zero? n2) acc)
		((zero? n1) acc)
		(else (lgand (logical:ash-4 n2)
			     (logical:ash-4 n1)
			     (* 16 scl)
			     (+ (* (vector-ref (vector-ref logical:boole-and
							   (modulo n1 16))
					       (modulo n2 16))
				   scl)
				acc)))))))
    (logical:reduce lgand -1)))
;@
(define logior
  (letrec
      ((lgior
	(lambda (n2 n1 scl acc)
	  (cond ((= n1 n2) (+ acc (* scl n1)))
		((zero? n2) (+ acc (* scl n1)))
		((zero? n1) (+ acc (* scl n2)))
		(else (lgior (logical:ash-4 n2)
			     (logical:ash-4 n1)
			     (* 16 scl)
			     (+ (* (- 15 (vector-ref
					  (vector-ref logical:boole-and
						      (- 15 (modulo n1 16)))
					  (- 15 (modulo n2 16))))
				   scl)
				acc)))))))
    (logical:reduce lgior 0)))
;@
(define logxor
  (letrec
      ((lgxor
	(lambda (n2 n1 scl acc)
	  (cond ((= n1 n2) acc)
		((zero? n2) (+ acc (* scl n1)))
		((zero? n1) (+ acc (* scl n2)))
		(else (lgxor (logical:ash-4 n2)
			     (logical:ash-4 n1)
			     (* 16 scl)
			     (+ (* (vector-ref (vector-ref logical:boole-xor
							   (modulo n1 16))
					       (modulo n2 16))
				   scl)
				acc)))))))
    (logical:reduce lgxor 0)))
;@
(define (lognot n) (- -1 n))
;@
(define (logtest n1 n2)
  (not (zero? (logand n1 n2))))
;@
(define (logbit? index n)
  (logtest (expt 2 index) n))
;@
(define (copy-bit index to bool)
  (if bool
      (logior to (arithmetic-shift 1 index))
      (logand to (lognot (arithmetic-shift 1 index)))))
;@
(define (bitwise-if mask n0 n1)
  (logior (logand mask n0)
	  (logand (lognot mask) n1)))
;@
(define (bit-field n start end)
  (logand (lognot (ash -1 (- end start)))
	  (arithmetic-shift n (- start))))
;@
(define (copy-bit-field to from start end)
  (bitwise-if (arithmetic-shift (lognot (ash -1 (- end start))) start)
	      (arithmetic-shift from start)
	      to))
;@
(define (rotate-bit-field n count start end)
  (define width (- end start))
  (set! count (modulo count width))
  (let ((mask (lognot (ash -1 width))))
    (define zn (logand mask (arithmetic-shift n (- start))))
    (logior (arithmetic-shift
	     (logior (logand mask (arithmetic-shift zn count))
		     (arithmetic-shift zn (- count width)))
	     start)
	    (logand (lognot (ash mask start)) n))))
;@
(define (arithmetic-shift n count)
  (if (negative? count)
      (let ((k (expt 2 (- count))))
	(if (negative? n)
	    (+ -1 (quotient (+ 1 n) k))
	    (quotient n k)))
      (* (expt 2 count) n)))
;@
(define integer-length
  (letrec ((intlen (lambda (n tot)
		     (case n
		       ((0 -1) (+ 0 tot))
		       ((1 -2) (+ 1 tot))
		       ((2 3 -3 -4) (+ 2 tot))
		       ((4 5 6 7 -5 -6 -7 -8) (+ 3 tot))
		       (else (intlen (logical:ash-4 n) (+ 4 tot)))))))
    (lambda (n) (intlen n 0))))
;@
(define bitwise-bit-count
  (letrec ((logcnt (lambda (n tot)
		     (if (zero? n)
			 tot
			 (logcnt (quotient n 16)
				 (+ (vector-ref
				     '#(0 1 1 2 1 2 2 3 1 2 2 3 2 3 3 4)
				     (modulo n 16))
				    tot))))))
    (lambda (n)
      (cond ((negative? n) (lognot (logcnt (lognot n) 0)))
	    ((positive? n) (logcnt n 0))
	    (else 0)))))
;@
(define (logcount n)
  (cond ((negative? n) (bitwise-bit-count (lognot n)))
	(else (bitwise-bit-count n))))
;@
(define (log2-binary-factors n)
  (+ -1 (integer-length (logand n (- n)))))

(define (bit-reverse k n)
  (do ((m (if (negative? n) (lognot n) n) (arithmetic-shift m -1))
       (k (+ -1 k) (+ -1 k))
       (rvs 0 (logior (arithmetic-shift rvs 1) (logand 1 m))))
      ((negative? k) (if (negative? n) (lognot rvs) rvs))))
;@
(define (reverse-bit-field n start end)
  (define width (- end start))
  (let ((mask (lognot (ash -1 width))))
    (define zn (logand mask (arithmetic-shift n (- start))))
    (logior (arithmetic-shift (bit-reverse width zn) start)
	    (logand (lognot (ash mask start)) n))))
;@
(define (integer->list k . len)
  (if (negative? k) (slib:error 'integer->list 'negative? k))
  (if (null? len)
      (do ((k k (arithmetic-shift k -1))
	   (lst '() (cons (odd? k) lst)))
	  ((<= k 0) lst))
      (do ((idx (+ -1 (car len)) (+ -1 idx))
	   (k k (arithmetic-shift k -1))
	   (lst '() (cons (odd? k) lst)))
	  ((negative? idx) lst))))
;@
(define (list->integer bools)
  (do ((bs bools (cdr bs))
       (acc 0 (+ acc acc (if (car bs) 1 0))))
      ((null? bs) acc)))
(define (booleans->integer . bools)
  (list->integer bools))

;;;;@ SRFI-60 aliases
(define ash arithmetic-shift)
(define bitwise-ior logior)
(define bitwise-xor logxor)
(define bitwise-and logand)
(define bitwise-not lognot)
(define bit-count logcount)
(define bit-set?   logbit?)
(define any-bits-set? logtest)
(define first-set-bit log2-binary-factors)
(define bitwise-merge bitwise-if)
;;;(provide 'srfi-60)

;;; Legacy
;;(define (logical:rotate k count len) (rotate-bit-field k count 0 len))
;;(define (logical:ones deg) (lognot (ash -1 deg)))
;;(define integer-expt expt)		; legacy name

       )))

  (begin

    (define get-prev
      (case-lambda
        ((sizes slot)
         (if (zero? slot)
           0
           (vector-ref sizes (- slot 1))))
        ((sizes slot lvl)
         (if sizes
           (get-prev sizes slot)
           (* slot (arithmetic-shift 1 lvl))))))

    (define (direction-is-prev? dir)
      (or (eq? dir 'prev)
          (eq? dir 'previous)
          (and (exact-integer? dir) (= dir 1))))

    (define (direction-is-next? dir)
      (or (eq? dir 'next)
          (and (exact-integer? dir) (= dir 1))))

    (define (nonzero expr)
      (and (not (zero? expr)) expr))

    (define identity
      (case-lambda
        ((x) x)
        (x* (values x*))))

;;;---------------------------------------------------------------------
;;;
;;; Persistent vectors.
;;;

    ;; ------------------------------------------------------------
    ;; Constants
    ;; ------------------------------------------------------------

    (define-syntax %bits (syntax-rules () ((%bits) 5)))
    (define-syntax %width (syntax-rules () ((%width) 32)))
    (define-syntax %mask (syntax-rules () ((%mask) 31)))
    (define-syntax %max-relaxed-extras
      (syntax-rules () ((%max-relaxed-extras) 2)))

    ;; ------------------------------------------------------------
    ;; Leaf Storage Descriptors (Boxed & Bytevector-Backed)
    ;; ------------------------------------------------------------

    (define-record-type <pvec-spec>
      (%make-pvec-spec elem-bytes make-leaf leaf-length
                       leaf-ref leaf-set! leaf-copy)
      pvec-spec?
      (elem-bytes  spec-elem-bytes)
      (make-leaf   spec-make-leaf)
      (leaf-length spec-leaf-length)
      (leaf-ref    spec-leaf-ref)
      (leaf-set!   spec-leaf-set!)
      (leaf-copy   spec-leaf-copy))

    (define (%%make-pvec-spec elem-bytes make-leaf leaf-length
                              leaf-ref leaf-set! leaf-copy)
      (%make-pvec-spec elem-bytes make-leaf
                       (lambda (v)
                         (if (vector? v)
                           (leaf-length v)
                           (leaf-length (node-children v))))
                       (lambda (v i)
                         (if (vector? v)
                           (leaf-ref v i)
                           (leaf-ref (node-children v) i)))
                       (lambda (v i x)
                         (if (vector? v)
                           (leaf-set! v i x)
                           (leaf-set! (node-children v) i x)))
                       (case-lambda
                         ((v)
                          (if (vector? v)
                            (leaf-copy v)
                            (leaf-copy (node-children v))))
                         ((v start)
                          (if (vector? v)
                            (leaf-copy v start)
                            (leaf-copy (node-children v)
                                       start)))
                         ((v start end)
                          (if (vector? v)
                            (leaf-copy v start end)
                            (leaf-copy (node-children v)
                                       start end))))))

    (define object-spec
      (%%make-pvec-spec 0 make-vector vector-length
                        vector-ref vector-set! vector-copy))

    ;; ------------------------------------------------------------
    ;; Internal Node & Vector Records
    ;; ------------------------------------------------------------

    (define-record-type <node>
      (%make-node edit sizes children)
      node?
      (edit node-edit set-node-edit!)
      (sizes node-sizes set-node-sizes!)
      (children node-children set-node-children!))

    (define-record-type <pvec>
      (%make-pvec spec count shift root tail)
      pvec?
      (spec pvec-spec)
      (count pvec-length)
      (shift pvec-shift)
      (root pvec-root)
      (tail pvec-tail))

    (define-record-type <transient>
      (%make-transient spec edit count shift root tail)
      transient?
      (spec transient-spec)
      (edit transient-edit)
      (count transient-count set-transient-count!)
      (shift transient-shift set-transient-shift!)
      (root transient-root set-transient-root!)
      (tail transient-tail set-transient-tail!))

    (define (edit-active? edit)
      (and (pair? edit) (car edit)))

    (define (same-edit? a b)
      (and (edit-active? a) (eq? a b)))

    (define (make-leaf spec n init)
      ((spec-make-leaf spec) n init))

    (define (leaf-len spec leaf)
      ((spec-leaf-length spec) leaf))

    (define (leaf-ref spec leaf idx)
      ((spec-leaf-ref spec) leaf idx))

    (define (leaf-set! spec leaf idx val)
      ((spec-leaf-set! spec) leaf idx val))

    (define leaf-copy
      (case-lambda
        ((spec leaf)
         ((spec-leaf-copy spec) leaf))
        ((spec leaf start)
         ((spec-leaf-copy spec) leaf start))
        ((spec leaf start end)
         ((spec-leaf-copy spec) leaf start end))))

    (define (leaf-append-one spec leaf val)
      (let* ((len (leaf-len spec leaf))
             (out (make-leaf spec (+ len 1) #f)))
        (let loop ((i 0))
          (cond
            ((< i len)
             (leaf-set! spec out i (leaf-ref spec leaf i))
             (loop (+ i 1)))
            (else
             (leaf-set! spec out len val)
             out)))))

    (define (%pvec-empty spec)
      (%make-pvec spec 0 (%bits) #f (make-leaf spec 0 #f)))

    (define (pvec-empty)
      (%pvec-empty object-spec))

    (define (pvec-empty? pv)
      (zero? (pvec-length pv)))

    ;; ------------------------------------------------------------
    ;; Tree Size & Indexing Helpers (Regular + Relaxed RRB)
    ;; ------------------------------------------------------------

    (define (subtree-size spec level node)
      (if (not node)
        0
        (let ((sizes (node-sizes node)))
          (if sizes
            (vector-ref sizes (- (vector-length sizes) 1))
            (if (= level 0)
              (leaf-len spec (node-children node))
              (let* ((ch (node-children node))
                     (k (vector-length ch)))
                (if (= k 0)
                  0
                  (+ (* (- k 1) (arithmetic-shift 1 level))
                     (subtree-size spec (- level (%bits))
                                   (vector-ref ch (- k 1)))))))))))

    (define (find-relaxed-slot sizes idx)
      (let loop ((lo 0)
                 (hi (- (vector-length sizes) 1)))
        (if (= lo hi)
          lo
          (let ((mid (arithmetic-shift (+ lo hi) -1)))
            (if (< idx (vector-ref sizes mid))
              (loop lo mid)
              (loop (+ mid 1) hi))))))

    (define (leaf-and-offset spec shift root tail tree-len idx)
      (if (<= tree-len idx)
        (values tail (- idx tree-len))
        (let loop ((node root)
                   (lvl shift)
                   (rem idx))
          (if (zero? lvl)
            (values (node-children node) rem)
            (let ((sizes (node-sizes node))
                  (ch (node-children node)))
              (if sizes
                (let* ((slot (find-relaxed-slot sizes rem))
                       (prev (get-prev sizes slot)))
                  (loop (vector-ref ch slot) (- lvl (%bits))
                        (- rem prev)))
                (let* ((slot (bitwise-and
                              (arithmetic-shift rem (- lvl)) (%mask)))
                       (step (arithmetic-shift 1 lvl)))
                  (loop (vector-ref ch slot) (- lvl (%bits))
                        (- rem (* slot step))))))))))

    (define (pvec-ref pv idx)
      (let ((count (pvec-length pv)))
        (if (or (< idx 0) (<= count idx))
          (error "pvec-ref: index out of range" idx)
          (let* ((spec (pvec-spec pv))
                 (tail (pvec-tail pv))
                 (tree-len (- count (leaf-len spec tail))))
            (let-values (((leaf off)
                          (leaf-and-offset spec (pvec-shift pv)
                                           (pvec-root pv) tail
                                           tree-len idx)))
              (leaf-ref spec leaf off))))))

    ;; ------------------------------------------------------------
    ;; Node Cloning & Update (Persistent + Transient)
    ;; ------------------------------------------------------------

    (define (ensure-editable edit node)
      (if (same-edit? edit (node-edit node))
        node
        (%make-node
         edit
         (and (node-sizes node) (vector-copy (node-sizes node)))
         (if (node-children node)
           (if (vector? (node-children node))
             (vector-copy (node-children node))
             (node-children node))
           #f))))

    (define (assoc-in-tree spec edit lvl node rem val)
      (let ((n (ensure-editable edit node)))
        (if (zero? lvl)
          (let ((leaf (if (same-edit? edit (node-edit node))
                        (node-children n)
                        (leaf-copy spec (node-children n)))))
            (leaf-set! spec leaf rem val)
            (set-node-children! n leaf)
            n)
          (let* ((sizes (node-sizes n))
                 (ch (node-children n))
                 (slot (if sizes
                         (find-relaxed-slot sizes rem)
                         (bitwise-and
                          (arithmetic-shift rem (- lvl)) (%mask))))
                 (sub-rem (- rem (get-prev sizes slot lvl))))
            (vector-set! ch slot (assoc-in-tree spec edit
                                                (- lvl (%bits))
                                                (vector-ref ch slot)
                                                sub-rem val))
            n))))

    (define (pvec-set pv idx val)
      (let ((count (pvec-length pv)))
        (if (or (negative? idx) (<= count idx))
          (error "pvec-set: index out of range" idx)
          (let* ((spec (pvec-spec pv))
                 (tail (pvec-tail pv))
                 (tree-len (- count (leaf-len spec tail))))
            (if (<= tree-len idx)
              (let ((new-tail (leaf-copy spec tail)))
                (leaf-set! spec new-tail (- idx tree-len) val)
                (%make-pvec spec count (pvec-shift pv)
                            (pvec-root pv) new-tail))
              (%make-pvec spec count (pvec-shift pv)
                          (assoc-in-tree spec #f (pvec-shift pv)
                                         (pvec-root pv) idx val)
                          tail))))))

    ;; ------------------------------------------------------------
    ;; Push & Pop (Supporting Both Regular & Relaxed Trees)
    ;; ------------------------------------------------------------

    (define (new-path edit lvl leaf)
      (let loop ((l 0)
                 (cur (%make-node edit #f leaf)))
        (if (= l lvl)
          cur
          (loop (+ l (%bits)) (%make-node edit #f (vector cur))))))

    (define (compute-sizes spec lvl children)
      (let* ((k (vector-length children))
             (sizes (make-vector k 0))
             (accum 0))
        (do-ec (:range i 0 k)
          (begin
            (set! accum
              (+ accum (subtree-size spec (- lvl (%bits))
                                     (vector-ref children i))))
            (vector-set! sizes i accum)))
        sizes))

    (define (node-right-full? spec lvl node)
      (if (= lvl 0)
        (= (leaf-len spec (node-children node)) (%width))
        (let* ((ch (node-children node))
               (k (vector-length ch)))
          (and (= k (%width))
               (node-right-full? spec (- lvl (%bits))
                                 (vector-ref ch (- k 1)))))))

    (define (push-tail-node spec edit lvl parent tail-leaf)
      (let* ((p (ensure-editable edit parent))
             (ch (node-children p))
             (k (vector-length ch))
             (last-idx (- k 1)))
        (if (= lvl (%bits))
          (let ((new-ch (vector-append
                         ch (vector (%make-node edit #f tail-leaf)))))
            (set-node-children! p new-ch)
            (when (node-sizes p)
              (set-node-sizes! p (compute-sizes spec lvl new-ch)))
            p)
          (let ((last-child (vector-ref ch last-idx)))
            (if (not (node-right-full? spec (- lvl (%bits)) last-child))
              (begin
                (vector-set! ch last-idx
                             (push-tail-node spec edit (- lvl (%bits))
                                             last-child tail-leaf))
                (when (node-sizes p)
                  (set-node-sizes! p (compute-sizes spec lvl ch)))
                p)
              (let ((new-ch (vector-append
                             ch (vector (new-path edit (- lvl (%bits))
                                                  tail-leaf)))))
                (set-node-children! p new-ch)
                (when (node-sizes p)
                  (set-node-sizes! p (compute-sizes spec lvl new-ch)))
                p))))))

    (define (push-full-tail-into-tree spec edit shift root tail-leaf)
      (if (not root)
        (values (%bits) (new-path edit (%bits) tail-leaf))
        (if (node-right-full? spec shift root)
          (let* ((new-shift (+ shift (%bits)))
                 (right-branch (new-path edit shift tail-leaf))
                 (new-ch (vector root right-branch))
                 (sizes (if (node-sizes root)
                          (compute-sizes spec new-shift new-ch)
                          #f)))
            (values new-shift (%make-node edit sizes new-ch)))
          (values shift (push-tail-node spec edit shift root
                                        tail-leaf)))))

    (define (pvec-push pv val)
      (let* ((spec (pvec-spec pv))
             (count (pvec-length pv))
             (tail (pvec-tail pv))
             (tlen (leaf-len spec tail)))
        (if (< tlen (%width))
          (%make-pvec spec (+ count 1)
                      (pvec-shift pv) (pvec-root pv)
                      (leaf-append-one spec tail val))
          (let-values (((new-shift new-root)
                        (push-full-tail-into-tree
                         spec #f (pvec-shift pv)
                         (pvec-root pv) tail)))
            (%make-pvec spec (+ count 1) new-shift new-root
                        (make-leaf spec 1 val))))))

    (define (pop-rightmost-leaf spec edit lvl node)
      (let* ((ch (node-children node))
             (k (vector-length ch))
             (last-idx (- k 1))
             (last-child (vector-ref ch last-idx)))

        (define (pop-rightmost-when-lvl=bits)
          (let ((popped (node-children last-child)))
            (if (= k 1)
              (values #f popped)
              (let* ((n (ensure-editable edit node))
                     (new-ch (vector-copy ch 0 last-idx)))
                (set-node-children! n new-ch)
                (when (node-sizes n)
                  (set-node-sizes!
                   n (vector-copy (node-sizes n) 0 last-idx)))
                (values n popped)))))

        (define (pop-rightmost-when-lvl/=bits)
          (let-values (((new-child popped)
                        (pop-rightmost-leaf
                         spec edit (- lvl (%bits)) last-child)))
            (if (not new-child)
              (if (= k 1)
                (values #f popped)
                (let* ((n (ensure-editable edit node))
                       (new-ch (vector-copy ch 0 last-idx)))
                  (set-node-children! n new-ch)
                  (when (node-sizes n)
                    (set-node-sizes! n (vector-copy (node-sizes n)
                                                    0 last-idx)))
                  (values n popped)))
              (let* ((n (ensure-editable edit node))
                     (nch (node-children n)))
                (vector-set! nch last-idx new-child)
                (when (node-sizes n)
                  (set-node-sizes! n (compute-sizes spec lvl nch)))
                (values n popped)))))

        (if (= lvl (%bits))
          (pop-rightmost-when-lvl=bits)
          (pop-rightmost-when-lvl/=bits))))

    (define (collapse-root shift root)
      (let loop ((s shift)
                 (r root))
        (if (and r (< (%bits) s)
                 (= (vector-length (node-children r)) 1))
          (loop (- s (%bits)) (vector-ref (node-children r) 0))
          (values s r))))

    (define (pvec-pop pv)
      (let ((count (pvec-length pv)))
        (cond
          ((zero? count) (error "pvec-pop: empty vector"))
          ((= count 1) (%pvec-empty (pvec-spec pv)))
          (else
           (let* ((spec (pvec-spec pv))
                  (tail (pvec-tail pv))
                  (tlen (leaf-len spec tail)))
             (if (< 1 tlen)
               (%make-pvec spec (- count 1)
                           (pvec-shift pv) (pvec-root pv)
                           (leaf-copy spec tail 0 (- tlen 1)))
               (let*-values
                   (((new-root new-tail)
                     (pop-rightmost-leaf spec #f (pvec-shift pv)
                                         (pvec-root pv)))
                    ((final-shift final-root)
                     (collapse-root (pvec-shift pv) new-root)))
                 (%make-pvec spec (- count 1) final-shift final-root
                             new-tail))))))))

    ;; ------------------------------------------------------------
    ;; Transients (O(1) Turn-In / Freeze, In-Place Batch Mutation)
    ;; ------------------------------------------------------------

    (define (pvec-transient pv)
      (let* ((spec (pvec-spec pv))
             (edit (list #t))
             (tail-buf (make-leaf spec (%width) #f))
             (tail (pvec-tail pv))
             (tlen (leaf-len spec tail)))
        (let loop ((i 0))
          (if (< i tlen)
            (begin
              (leaf-set! spec tail-buf i (leaf-ref spec tail i))
              (loop (+ i 1)))
            (%make-transient
             spec edit (pvec-length pv) (pvec-shift pv)
             (and (pvec-root pv)
                  (ensure-editable edit (pvec-root pv)))
             tail-buf)))))

    (define (check-transient! tr who)
      (unless (and (transient? tr)
                   (edit-active? (transient-edit tr)))
        (error "transient is no longer active" who)))

    (define (pvec-persistent! tr)
      (check-transient! tr 'pvec-persistent!)
      (set-car! (transient-edit tr) #f)
      (let* ((spec (transient-spec tr))
             (count (transient-count tr))
             (tlen
              (if (zero? count)
                0
                (cond
                  ((nonzero (bitwise-and count (%mask))) => identity)
                  (else (%width)))))
             (trimmed-tail (leaf-copy spec (transient-tail tr)
                                      0 tlen)))
        (%make-pvec spec count (transient-shift tr)
                    (transient-root tr) trimmed-tail)))

    (define (transient-tail-len tr)
      (cond
        ((nonzero (transient-count tr)) =>
         (lambda (count)
           (cond
             ((nonzero (bitwise-and count (%mask))) => identity)
             (else (%width)))))
        (else 0)))

    (define (transient-ref tr idx)
      (check-transient! tr 'transient-ref)
      (let ((count (transient-count tr)))
        (if (or (negative? idx) (<= count idx))
          (error "transient-ref: index out of range" idx)
          (let* ((spec (transient-spec tr))
                 (tlen (transient-tail-len tr))
                 (tree-len (- count tlen)))
            (let-values
                (((leaf off)
                  (leaf-and-offset spec (transient-shift tr)
                                   (transient-root tr)
                                   (transient-tail tr)
                                   tree-len idx)))
              (leaf-ref spec leaf off))))))

    (define (transient-set! tr idx val)
      (check-transient! tr 'transient-set!)
      (let ((count (transient-count tr)))
        (if (or (negative? idx) (<= count idx))
          (error "transient-set!: index out of range" idx)
          (let* ((spec (transient-spec tr))
                 (edit (transient-edit tr))
                 (tlen (transient-tail-len tr))
                 (tree-len (- count tlen)))
            (if (<= tree-len idx)
              (leaf-set! spec (transient-tail tr)
                         (- idx tree-len) val)
              (set-transient-root! tr (assoc-in-tree
                                       spec edit
                                       (transient-shift tr)
                                       (transient-root tr)
                                       idx val)))
            tr))))

    (define (transient-push! tr val)
      (check-transient! tr 'transient-push!)
      (let* ((spec (transient-spec tr))
             (edit (transient-edit tr))
             (count (transient-count tr))
             (tlen (transient-tail-len tr))
             (tail (transient-tail tr)))
        (cond
          ((< tlen (%width))
           (leaf-set! spec tail tlen val)
           (set-transient-count! tr (+ count 1))
           tr)
          (else
           (let*-values
               (((committed-leaf) (leaf-copy spec tail 0 (%width)))
                ((new-shift new-root) (push-full-tail-into-tree
                                       spec edit (transient-shift tr)
                                       (transient-root tr)
                                       committed-leaf))
                ((new-tail) (make-leaf spec (%width) #f)))
             (leaf-set! spec new-tail 0 val)
             (set-transient-shift! tr new-shift)
             (set-transient-root! tr new-root)
             (set-transient-tail! tr new-tail)
             (set-transient-count! tr (+ count 1))
             tr)))))

    (define (transient-pop! tr)
      (check-transient! tr 'transient-pop!)
      (let ((count (transient-count tr)))
        (cond
          ((zero? count)
           (error "transient-pop!: empty transient"))
          ((= count 1)
           (set-transient-count! tr 0)
           (set-transient-shift! tr (%bits))
           (set-transient-root! tr #f)
           tr)
          (else
           (let* ((spec (transient-spec tr))
                  (edit (transient-edit tr))
                  (tlen (transient-tail-len tr)))
             (cond
               ((< 1 tlen)
                (set-transient-count! tr (- count 1))
                tr)
               (else
                (let*-values
                    (((new-root popped-leaf)
                      (pop-rightmost-leaf spec edit (transient-shift tr)
                                          (transient-root tr)))
                     ((final-shift final-root)
                      (collapse-root (transient-shift tr) new-root))
                     ((new-tail) (make-leaf spec (%width) #f)))
                  (do-ec (:range i 0 (%width))
                    (leaf-set! spec new-tail i
                               (leaf-ref spec popped-leaf i)))
                  (set-transient-shift! tr final-shift)
                  (set-transient-root! tr final-root)
                  (set-transient-tail! tr new-tail)
                  (set-transient-count! tr (- count 1))
                  tr))))))))

    ;; ------------------------------------------------------------
    ;; RRB-Tree Concatenation with Stucki et al. e <= 2 Rebalancing
    ;; ------------------------------------------------------------

    (define (flush-tail-to-tree pv)
      (let* ((spec (pvec-spec pv))
             (tail (pvec-tail pv))
             (tlen (leaf-len spec tail)))
        (if (zero? tlen)
          (values (pvec-shift pv) (pvec-root pv))
          (push-full-tail-into-tree spec #f (pvec-shift pv)
                                    (pvec-root pv) tail))))

    (define (merge-leaf-nodes spec leaf-nodes)
      ;;
      ;; Redistribute elements across leaf nodes, so all leaf nodes,
      ;; except possibly the last, have (%width) items.
      ;;
      (let* ((n (vector-length leaf-nodes))
             (total-elems
              (let ((accum 0))
                (do-ec (:range i 0 n)
                  (let ((leaf (vector-ref leaf-nodes i)))
                    (set! accum (+ accum (leaf-len spec leaf)))))
                accum))
             (out-count (quotient (+ total-elems (- (%width) 1))
                                  (%width)))
             (out (make-vector out-count #f)))
        (let loop ((src-idx 0)
                   (src-off 0)
                   (dst-idx 0)
                   (dst-off 0)
                   (cur-dst (make-leaf spec (min (%width) total-elems)
                                       #f))
                   (rem total-elems))
          (if (zero? rem)
            out
            (let* ((src-leaf (node-children
                              (vector-ref leaf-nodes src-idx)))
                   (src-len (leaf-len spec src-leaf))
                   (dst-len (leaf-len spec cur-dst))
                   (take-n (min (- src-len src-off)
                                (- dst-len dst-off))))
              (do-ec (:range k 0 take-n)
                (leaf-set! spec cur-dst (+ dst-off k)
                           (leaf-ref spec src-leaf (+ src-off k))))
              (let ((next-src-off (+ src-off take-n))
                    (next-dst-off (+ dst-off take-n))
                    (next-rem (- rem take-n)))
                (let ((next-src-idx (if (= next-src-off src-len)
                                      (+ src-idx 1)
                                      src-idx))
                      (adj-src-off (if (= next-src-off src-len)
                                     0
                                     next-src-off)))
                  (if (= next-dst-off dst-len)
                    (begin
                      (vector-set! out dst-idx
                                   (%make-node #f #f cur-dst))
                      (if (= next-rem 0)
                        out
                        (loop next-src-idx adj-src-off (+ dst-idx 1) 0
                              (make-leaf spec (min (%width) next-rem)
                                         #f)
                              next-rem)))
                    (loop next-src-idx adj-src-off dst-idx next-dst-off
                          cur-dst next-rem)))))))))

    (define (redistribute-internal-nodes spec child-lvl subnodes)
      ;; Pack child-lvl nodes into (%width)-sized parent nodes at
      ;; (+ child-lvl (%bits))
      (let* ((total (vector-length subnodes))
             (out-count (quotient (+ total (- (%width) 1)) (%width)))
             (out (make-vector out-count #f))
             (parent-lvl (+ child-lvl (%bits))))
        (do-ec (:range p 0 out-count)
          (let* ((start (* p (%width)))
                 (end (min total (+ start (%width))))
                 (slice (vector-copy subnodes start end)))
            (vector-set! out p
                         (%make-node #f (compute-sizes
                                         spec parent-lvl slice)
                                     slice))))
        out))

    (define (rebalance-children spec lvl left-nodes right-nodes)
      ;;
      ;; Enforces Stucki et al. search-step invariant:
      ;;
      ;;   e = k - ceil(total_grandkids / (%width)) <= 2
      ;;
      (let* ((all (vector-append left-nodes right-nodes))
             (k (vector-length all))
             (child-lvl (- lvl (%bits))))
        (let* ((total-grandkids
                (let ((accum 0))
                  (do-ec (nested (:range i 0 k)
                                 (:let c (vector-ref all i)))
                    (set! accum
                      (+ accum (if (zero? child-lvl)
                                 (leaf-len spec (node-children c))
                                 (vector-length (node-children c))))))
                  accum))
               (optimal-k (quotient (+ total-grandkids
                                       (- (%width) 1)) (%width)))
               (extras (- k optimal-k)))
          (if (<= extras (%max-relaxed-extras))
            (redistribute-internal-nodes spec child-lvl all)
            (let ((packed-children
                   (if (zero? child-lvl)
                     (merge-leaf-nodes spec all)
                     (let* ((flat (make-vector total-grandkids #f)))
                       (let outer ((i 0)
                                   (pos 0))
                         (if (< i k)
                           (let* ((ch (node-children
                                       (vector-ref all i)))
                                  (clen (vector-length ch)))
                             (vector-copy! flat pos ch 0 clen)
                             (outer (+ i 1) (+ pos clen)))
                           (redistribute-internal-nodes
                            spec (- child-lvl (%bits)) flat)))))))
              (redistribute-internal-nodes
               spec child-lvl packed-children))))))

    (define (concat-subtrees spec l-lvl l-node r-lvl r-node)
      (cond
        ((< l-lvl r-lvl)
         (let* ((r-ch (node-children r-node))
                (first-r (vector-ref r-ch 0))
                (rest-r (vector-copy r-ch 1))
                (merged (concat-subtrees spec l-lvl l-node
                                         (- r-lvl (%bits)) first-r)))
           (rebalance-children spec r-lvl merged rest-r)))
        ((< r-lvl l-lvl)
         (let* ((l-ch (node-children l-node))
                (last-idx (- (vector-length l-ch) 1))
                (init-l (vector-copy l-ch 0 last-idx))
                (last-l (vector-ref l-ch last-idx))
                (merged (concat-subtrees spec (- l-lvl (%bits))
                                         last-l r-lvl r-node)))
           (rebalance-children spec l-lvl init-l merged)))
        ((= l-lvl 0)
         (merge-leaf-nodes spec (vector l-node r-node)))
        (else
         (let* ((l-ch (node-children l-node))
                (r-ch (node-children r-node))
                (l-last (- (vector-length l-ch) 1))
                (init-l (vector-copy l-ch 0 l-last))
                (rest-r (vector-copy r-ch 1))
                (merged (concat-subtrees spec
                                         (- l-lvl (%bits))
                                         (vector-ref l-ch l-last)
                                         (- r-lvl (%bits))
                                         (vector-ref r-ch 0))))
           (rebalance-children spec l-lvl init-l
                               (vector-append merged rest-r))))))

    (define (pvec-append2 pv1 pv2)
      (unless (eq? (pvec-spec pv1) (pvec-spec pv2))
        (error "pvec-append: incompatible element storage specs"))
      (let ((n1 (pvec-length pv1))
            (n2 (pvec-length pv2)))
        (cond
          ((zero? n1) pv2)
          ((zero? n2) pv1)
          ((<= n2
               (leaf-len (pvec-spec pv2) (pvec-tail pv2))
               (%width))
           (let ((spec (pvec-spec pv1))
                 (tail2 (pvec-tail pv2))
                 (accum pv1))
             (do-ec (:range i 0 n2)
               (set! accum
                 (pvec-push accum (leaf-ref spec tail2 i))))
             accum))
          (else
           (let-values (((s1 r1) (flush-tail-to-tree pv1)))
             (let* ((spec (pvec-spec pv1))
                    (s2 (pvec-shift pv2))
                    (r2 (pvec-root pv2))
                    (top-nodes (concat-subtrees spec s1 r1 s2 r2))
                    (base-shift (max s1 s2)))
               (if (= (vector-length top-nodes) 1)
                 (%make-pvec spec (+ n1 n2) base-shift
                             (vector-ref top-nodes 0)
                             (pvec-tail pv2))
                 (let* ((new-shift (+ base-shift (%bits)))
                        (new-root (%make-node
                                   #f (compute-sizes spec new-shift
                                                     top-nodes)
                                   top-nodes)))
                   (%make-pvec spec (+ n1 n2) new-shift new-root
                               (pvec-tail pv2))))))))))

    (define (pvec-append . pvs)
      (if (null? pvs)
        (pvec-empty)
        (let loop ((accum (car pvs))
                   (rest (cdr pvs)))
          (if (null? rest)
            accum
            (loop (pvec-append2 accum (car rest)) (cdr rest))))))

    (define (slice-tree-right spec lvl node end-idx)
      (if (zero? lvl)
        (%make-node #f #f (leaf-copy spec (node-children node)
                                     0 end-idx))
        (let* ((sizes (node-sizes node))
               (ch (node-children node))
               (slot (if sizes
                       (find-relaxed-slot sizes (- end-idx 1))
                       (bitwise-and (arithmetic-shift
                                     (- end-idx 1) (- lvl)) (%mask))))
               (prev (if sizes
                       (if (zero? slot)
                         0
                         (vector-ref sizes (- slot 1)))
                       (* slot (arithmetic-shift 1 lvl))))
               (sub-end (- end-idx prev))
               (new-last (slice-tree-right spec (- lvl (%bits))
                                           (vector-ref ch slot)
                                           sub-end))
               (new-ch (make-vector (+ slot 1))))
          (do-ec (:range i 0 slot)
            (vector-set! new-ch i (vector-ref ch i)))
          (vector-set! new-ch slot new-last)
          (%make-node #f (and sizes (compute-sizes spec lvl new-ch))
                      new-ch))))

    (define (slice-tree-left spec lvl node start-idx)
      (if (zero? lvl)
        (%make-node #f #f (leaf-copy spec (node-children node)
                                     start-idx))
        (let* ((sizes (node-sizes node))
               (ch (node-children node))
               (k (vector-length ch))
               (slot (if sizes
                       (find-relaxed-slot sizes start-idx)
                       (bitwise-and (arithmetic-shift
                                     start-idx (- lvl)) (%mask))))
               (prev (get-prev sizes slot lvl))
               (sub-start (- start-idx prev))
               (new-first (slice-tree-left spec (- lvl (%bits))
                                           (vector-ref ch slot)
                                           sub-start))
               (new-k (- k slot))
               (new-ch (make-vector new-k)))
          (vector-set! new-ch 0 new-first)
          (do-ec (:range i 1 new-k)
            (vector-set! new-ch i (vector-ref ch (+ slot i))))
          (%make-node #f (compute-sizes spec lvl new-ch) new-ch))))

    (define pvec-subvec
      (case-lambda
        ((pv start) (pvec-subvec pv start (pvec-length pv)))
        ((pv start end)
         (let ((len (pvec-length pv))
               (spec (pvec-spec pv)))
           (when (or (negative? start)
                     (< end start)
                     (< len end))
             (error "pvec-subvec: invalid slice bounds"
                    start end len))
           (cond
             ((= start end) (%pvec-empty spec))
             ((and (zero? start)
                   (= end len))
              pv)
             (else
              (let-values (((shift root)
                            (flush-tail-to-tree pv)))
                (let* ((r-trimmed (if (= end len)
                                    root
                                    (slice-tree-right
                                     spec shift root end)))
                       (lr-trimmed (if (zero? start)
                                     r-trimmed
                                     (slice-tree-left
                                      spec shift r-trimmed start))))
                  (let*-values
                      (((c-shift c-root)
                        (collapse-root shift lr-trimmed))
                       ((final-root new-tail)
                        (pop-rightmost-leaf spec #f c-shift c-root))
                       ((f-shift f-root)
                        (collapse-root c-shift final-root)))
                    (%make-pvec spec (- end start) f-shift f-root
                                new-tail))))))))))

    ;; ------------------------------------------------------------
    ;; O(n) Leaf-Chunked Traversal & Sequence Procedures
    ;; ------------------------------------------------------------

    (define (fold-tree-leaves-left spec lvl node proc accum)
      (if (not node)
        accum
        (if (zero? lvl)
          (proc (node-children node) accum)
          (let* ((ch (node-children node))
                 (n (vector-length ch))
                 (st accum))
            (do-ec (:range i 0 n)
              (set! st (fold-tree-leaves-left
                        spec (- lvl (%bits)) (vector-ref ch i)
                        proc st)))
            st))))

    (define (fold-tree-leaves-right spec lvl node proc accum)
      (if (not node)
        accum
        (if (zero? lvl)
          (proc (node-children node) accum)
          (let* ((ch (node-children node))
                 (n (vector-length ch))
                 (n-1 (- n 1))
                 (st accum))
            (do-ec (nested (:range j 0 n)
                           (:let i (- n-1 j)))
              (set! st (fold-tree-leaves-right
                        spec (- lvl (%bits)) (vector-ref ch i)
                        proc st)))
            st))))

    (define (pvec-fold proc knil pv)
      (let* ((spec (pvec-spec pv))
             (leaf-folder
              (lambda (leaf accum)
                (let ((n (leaf-len spec leaf))
                      (st accum))
                  (do-ec (:range i 0 n)
                    (set! st (proc st (leaf-ref spec leaf i))))
                  st))))
        (let ((tree-accum
               (fold-tree-leaves-left spec (pvec-shift pv)
                                      (pvec-root pv)
                                      leaf-folder knil)))
          (leaf-folder (pvec-tail pv) tree-accum))))

    (define (pvec-fold-right proc knil pv)
      (let* ((spec (pvec-spec pv))
             (leaf-folder
              (lambda (leaf accum)
                (let* ((n (leaf-len spec leaf))
                       (n-1 (- n 1))
                       (st accum))
                  (do-ec (nested (:range j 0 n)
                                 (:let i (- n-1 j)))
                    (set! st (proc (leaf-ref spec leaf i) st)))
                  st))))
        (let ((tail-accum (leaf-folder (pvec-tail pv) knil)))
          (fold-tree-leaves-right spec (pvec-shift pv)
                                  (pvec-root pv) leaf-folder
                                  tail-accum))))

    (define (%pvec-map proc pv out-spec)
      (let* ((tr (pvec-transient (%pvec-empty out-spec)))
             (kons (lambda (_accum x)
                     (transient-push! tr (proc x)) #f)))
        (pvec-fold kons #f pv)
        (pvec-persistent! tr)))

    (define (pvec-map proc pv)
      (%pvec-map proc pv object-spec))

    (define (pvec-for-each proc pv)
      (define (kons _accum x)
        (proc x)
        #f)
      (pvec-fold kons #f pv)
      (if #f #f))

    (define (pvec-find pred pv)
      (call/cc
       (lambda (return)
         (define (kons _accum x)
           (when (pred x) (return x))
           #f)
         (pvec-fold kons #f pv))))

    (define (pvec-any pred pv)
      (call/cc
       (lambda (return)
         (define (kons _accum x)
           (let ((res (pred x)))
             (when res (return res))
             #f))
         (pvec-fold kons #f pv))))

    (define (pvec-every pred pv)
      (call/cc
       (lambda (return)
         (pvec-fold (lambda (_accum x)
                      (let ((res (pred x)))
                        (if res res (return #f))))
                    #t pv))))

    (define (pvec->vector pv)
      (let* ((len (pvec-length pv))
             (out (make-vector len))
             (kons (lambda (idx x)
                     (vector-set! out idx x)
                     (+ idx 1))))
        (pvec-fold kons 0 pv)
        out))

    (define vector->pvec
      (case-lambda
        ((vec) (vector->pvec vec object-spec))
        ((vec spec)
         (let ((len (vector-length vec))
               (tr (pvec-transient (%pvec-empty spec))))
           (do-ec (:range i 0 len)
             (transient-push! tr (vector-ref vec i)))
           (pvec-persistent! tr)))))

    (define (pvec->list pv)
      (pvec-fold-right cons '() pv))

    (define list->pvec
      (case-lambda
        ((lst) (list->pvec lst object-spec))
        ((lst spec)
         (let ((tr (pvec-transient (%pvec-empty spec))))
           (do-ec (:list x lst)
             (transient-push! tr x))
           (pvec-persistent! tr)))))

    (define make-pvec
      (case-lambda
        ((k) (make-typed-pvec object-spec k #f))
        ((k fill) (make-typed-pvec object-spec k fill))))

    (define make-typed-pvec
      ;;
      ;; Support for homogeneously typed persistent vectors, should we
      ;; add them later.
      ;;
      (case-lambda
        ((spec k) (make-typed-pvec spec k #f))
        ((spec k fill)
         (let ((tr (pvec-transient (%pvec-empty spec))))
           (do-ec (:range i 0 k)
             (transient-push! tr fill))
           (pvec-persistent! tr)))))

    (define (pvec . args)
      (list->pvec args))

    ;; --------------------------------------------------------------
    ;; Bidirectional Two-call/cc Co-Expression Cursor (O(log n) init)
    ;; --------------------------------------------------------------

    (define (initial-tree-path shift root tail tree-len idx)
      ;;
      ;; Returns (values leaf off path-stack) where path-stack is
      ;; ((parent-node . slot) ... (root . slot)) or 'tail when in
      ;; tail.
      ;;
      (if (<= tree-len idx)
        (values tail (- idx tree-len) 'tail)
        (let loop ((node root)
                   (lvl shift)
                   (rem idx)
                   (stack '()))
          (if (zero? lvl)
            (values (node-children node) rem stack)
            (let ((sizes (node-sizes node))
                  (ch (node-children node)))
              (if sizes
                (let* ((slot (find-relaxed-slot sizes rem))
                       (prev (get-prev sizes slot)))
                  (loop (vector-ref ch slot)
                        (- lvl (%bits))
                        (- rem prev)
                        `((,node . ,slot) . ,stack)))
                (let* ((slot (bitwise-and
                              (arithmetic-shift rem (- lvl))
                              (%mask)))
                       (step (arithmetic-shift 1 lvl)))
                  (loop (vector-ref ch slot)
                        (- lvl (%bits))
                        (- rem (* slot step))
                        `((,node . ,slot) . ,stack)))))))))

    (define (descend-leftmost node lvl stack)
      (if (= lvl 0)
        (values (node-children node) stack)
        (let ((ch (node-children node)))
          (descend-leftmost (vector-ref ch 0) (- lvl (%bits))
                            `((,node . 0) . ,stack)))))

    (define (descend-rightmost node lvl stack)
      (if (= lvl 0)
        (values (node-children node) stack)
        (let* ((ch (node-children node))
               (last (- (vector-length ch) 1)))
          (descend-rightmost (vector-ref ch last) (- lvl (%bits))
                             `((,node . ,last) . ,stack)))))

    (define (step-leaf-next root shift tail tree-len stack)
      ;; Returns (values next-leaf next-stack) or (values #f #f) at
      ;; end.
      (if (eq? stack 'tail)
        (values #f #f)
        (let climb ((st stack)
                    (lvl (%bits)))
          (if (null? st)
            ;; checked by caller via tail len --
            (if (< tree-len (+ tree-len (leaf-len #f tail)))
              (values tail 'tail)
              (values #f #f))
            (let* ((frame (car st))
                   (node (car frame))
                   (slot (cdr frame))
                   (ch (node-children node))
                   (next-slot (+ slot 1)))
              (if (< next-slot (vector-length ch))
                (descend-leftmost (vector-ref ch next-slot)
                                  (- lvl (%bits))
                                  `((,node . ,next-slot)
                                    . ,(cdr st)))
                (climb (cdr st) (+ lvl (%bits)))))))))

    (define (step-leaf-prev root shift stack)
      (if (eq? stack 'tail)
        (if root
          (descend-rightmost root shift '())
          (values #f #f))
        (let climb ((st stack)
                    (lvl (%bits)))
          (if (null? st)
            (values #f #f)
            (let* ((frame (car st))
                   (node (car frame))
                   (slot (cdr frame)))
              (if (< 0 slot)
                (let ((prev-slot (- slot 1)))
                  (descend-rightmost (vector-ref (node-children node)
                                                 prev-slot)
                                     (- lvl (%bits))
                                     `((,node . ,prev-slot)
                                       . ,(cdr st))))
                (climb (cdr st) (+ lvl (%bits)))))))))

    (define pvec-cursor
      (case-lambda
        ((pv) (pvec-cursor pv 0))
        ((pv start)
         (let* ((total (pvec-length pv))
                (root (pvec-root pv))
                (shift (pvec-shift pv))
                (tail (pvec-tail pv))
                (tlen (vector-length tail))
                (tree-len (- total tlen))
                (resume-k #f)
                (yield-k #f))

           (define (suspend val)
             (call/cc
              (lambda (k)
                (set! resume-k k)
                (yield-k val))))

           (define (advance-leaf st)
             (if (eq? st 'tail)
               (values #f #f)
               (let climb ((s st)
                           (lvl (%bits)))
                 (if (null? s)
                   (if (negative? tlen)
                     (values tail 'tail)
                     (values #f #f))
                   (let* ((frame (car s))
                          (node (car frame))
                          (slot (cdr frame))
                          (ch (node-children node))
                          (next-slot (+ slot 1)))
                     (if (< next-slot (vector-length ch))
                       (descend-leftmost (vector-ref ch next-slot)
                                         (- lvl (%bits))
                                         `((,node . ,next-slot)
                                           . ,(cdr s)))
                       (climb (cdr s) (+ lvl (%bits)))))))))

           (define (step-forward lf off st)
             (let ((llen (vector-length lf)))
               (if (< (+ off 1) llen)
                 (values lf (+ off 1) st)
                 (let-values (((next-lf next-st)
                               (advance-leaf st)))
                   (if next-lf
                     (values next-lf 0 next-st)
                     (values #f #f 'eof))))))

           (define (step-backward lf off st)
             (if (< 0 off)
               (values lf (- off 1) st)
               (let-values (((prev-lf prev-st)
                             (step-leaf-prev root shift st)))
                 (if prev-lf
                   (values prev-lf
                           (- (vector-length prev-lf) 1)
                           prev-st)
                   (values #f #f 'bof)))))

           (define (driver dir)
             (define (suspend-forever _dir)
               (suspend-forever (suspend (eof-object))))
             (if (or (= total 0)
                     (< start 0)
                     (<= total start))
               (suspend-forever dir)
               (let-values (((init-leaf init-off init-stack)
                             (initial-tree-path shift root tail
                                                tree-len start)))
                 ;;
                 ;; Position one step before start on 'next, or one
                 ;; step after on 'prev
                 ;;
                 (let loop ((lf init-leaf)
                            (off init-off)
                            (st init-stack))

                   (define bof-loop
                     (case-lambda
                       (() (bof-loop (suspend (eof-object))))
                       ((d2) (if (eq? d2 'prev)
                               (bof-loop (suspend (eof-object)))
                               (loop lf off st)))))

                   (define eof-loop
                     (case-lambda
                       (() (eof-loop (suspend (eof-object))))
                       ((d2) (if (eq? d2 'prev)
                               (loop lf off st)
                               (eof-loop (suspend (eof-object)))))))

                   (let* ((val (vector-ref lf off))
                          (next-dir (suspend val)))
                     (cond
                       ((direction-is-prev? next-dir)
                        (let-values (((plf poff pst)
                                      (step-backward lf off st)))
                          (if plf
                            (loop plf poff pst)
                            (bof-loop))))
                       ((direction-is-next? next-dir)
                        (let-values (((nlf noff nst)
                                      (step-forward lf off st)))
                          (if nlf
                            (loop nlf noff nst)
                            (eof-loop))))
                       (else
                        (error "pvec-cursor: expected a direction:"
                               next-dir))))))))

           (define (pvec-cursor-main dir)
             (call/cc
              (lambda (yk)
                (set! yield-k yk)
                (if resume-k
                  (resume-k dir)
                  (driver dir)))))

           (case-lambda
             (() (pvec-cursor-main 'next))
             ((dir) (pvec-cursor-main dir)))))))

    (define cursor-next
      (case-lambda
        ((cur) (cur 'next))
        ((cur dir) (cur dir))))

;;;---------------------------------------------------------------------
;;;
;;; SRFI-42 (schtex-lib eager-comprehension) support for persistent
;;; vectors.
;;;

    (define-syntax pvec-ec
      (syntax-rules ()
        ((pvec-ec etc1 etc ...)
         (let ((tr (pvec-transient (pvec-empty)))
               (kons (lambda (elem transient)
                       (transient-push! transient elem)
                       transient)))
           (pvec-persistent! (fold-ec tr etc1 etc ... kons))))))

    (define-syntax :pvec
      (syntax-rules (index)
        ((:pvec cc var (index i) arg ...)
         (:parallel cc (:pvec var arg ...) (:integers i)) )
        ((:pvec cc var arg1 arg2 arg ...)
         (:pvec cc var (append arg1 arg2 arg ...)) )
        ((:pvec cc var arg)
         (:do cc
              (let ((p (pvec-cursor arg 0))))
              ((var (cursor-next p)))
              (not (eof-object? var))
              (let ())
              #t
              ((cursor-next p)) ))))

;;;---------------------------------------------------------------------

    ))
