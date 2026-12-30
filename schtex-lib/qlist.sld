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

(define-library (schtex-lib qlist)

;;;---------------------------------------------------------------------
;;;
;;; Lists with tail pointers. These are lists with efficient adjoining
;;; of elements to the tail, and efficient concatenation.
;;;
;;; The name “qlist” refers to the potential use of such a list as a
;;; queue that is also a stack at one end.
;;;

;;;
;;; Constructor.
;;;
  (export qlist-cons! ;; Accepts multiple elements, like cons*
          qlist-cons  ;; Accepts multiple elements, like cons*
          qlist-xcons! qlist-xcons
          qlist make-qlist qlist-tabulate
          qlist-copy qlist-iota)

;;;
;;; Container conversion.
;;;
   (export list->qlist qlist->list
           list-copy->qlist qlist->list-copy)

;;;
;;; Predicate.
;;;
   (export qlist?
           ;; qlist? can mean either a proper OR a dotted qlist.
           ;; (Circular qlists are not a thing, because a qlist must
           ;; have a last cdr.)
           ;;
           qlist-pair?
           qlist-not-pair?
           qlist-null? ;; Based on null?
           null-qlist? ;; Based on null-list?
           proper-qlist? dotted-qlist?
           qlist=)

;;;
;;; Selector.
;;;
   (export qlist-car qlist-cdr
           qlist-caar qlist-cadr qlist-cdar qlist-cddr
           qlist-caaar qlist-caadr qlist-cadar qlist-caddr
           qlist-cdaar qlist-cdadr qlist-cddar qlist-cdddr
           qlist-caaaar qlist-caaadr qlist-caadar qlist-caaddr
           qlist-cadaar qlist-cadadr qlist-caddar qlist-cadddr
           qlist-cdaaar qlist-cdaadr qlist-cdadar qlist-cdaddr
           qlist-cddaar qlist-cddadr qlist-cdddar qlist-cddddr
           qlist-ref qlist-first qlist-second qlist-third
           qlist-fourth qlist-fifth qlist-sixth qlist-seventh
           qlist-eighth qlist-ninth qlist-tenth qlist-car+cdr
           qlist-take qlist-drop qlist-take-right qlist-drop-right
           qlist-take! qlist-drop! qlist-take-right! qlist-drop-right!
           qlist-split-at qlist-split-at! qlist-last qlist-last-pair)

;;;
;;; Miscellaneous: length, append, concatenate, reverse, zip, count.
;;;
   (export qlist-length
           qlist-append qlist-append!
           qlist-concatenate qlist-concatenate!)

;;;
;;; Primitive side effect.
;;;
   (export qlist-set-car! qlist-set-cdr!
           qlist-set!)

;;;---------------------------------------------------------------------

  (import (scheme base)
          (scheme case-lambda)
          (schtex-lib list)
          (schtex-lib assume))

;;;---------------------------------------------------------------------

  (begin

    ;;(define-syntax unspecified-value
    ;;  (syntax-rules ()
    ;;    ((unspecified-value)
    ;;     (if #f #f))))

    (define-record-type <qlist>
      (%make-qlist p)
      qlist?
      ;;
      ;; The car points to the last pair, the cdr to the first pair.
      ;;
      (p %p))

    (define-syntax %phead
      (syntax-rules ()
        ((¶ qlst)
         (cdr (%p qlst)))))

    (define-syntax %ptail
      (syntax-rules ()
        ((¶ qlst)
         (car (%p qlst)))))

    (define-syntax %set-phead!
      (syntax-rules ()
        ((¶ qlst lst)
         (set-cdr! (%p qlst) lst))))

    (define-syntax %set-ptail!
      (syntax-rules ()
        ((¶ qlst lst)
         (set-car! (%p qlst) lst))))

    (define-syntax %set-to-null!
      (syntax-rules ()
        ((¶ qlst)
         (begin
           (%set-phead! qlst '())
           (%set-ptail! qlst (%p qlst))))))

    (define-syntax %apply-proc
      (syntax-rules ()
        ((¶ proc)
         (lambda (qlst)
           (proc (%phead qlst))))))

    (define-syntax %pair-copy
      (syntax-rules ()
        ((¶ pair)
         (let-values (((kar kdr) (car+cdr pair)))
           `(,kar . ,kdr)))))

    (define qlist-cons!
      ;;
      ;; This serves the role of cons* as well.
      ;;
      (case-lambda
        ((elem qlst)
         (%set-phead! qlst (cons elem (%phead qlst)))
         qlst)
        ((elem1 elem2 . rest)
         (qlist-cons! elem1 (apply qlist-cons! elem2 rest)))))

    (define qlist-cons
      ;;
      ;; This serves the role of cons* as well.
      ;;
      (case-lambda
        ((elem qlst)
         (qlist-cons! elem (%make-qlist (%pair-copy (%p qlst)))))
        ((elem1 elem2 qlst)
         (qlist-cons! elem1 (qlist-cons elem2 qlst)))
        ((elem1 elem2 elem3 . rest)
         (qlist-cons elem1 (apply qlist-cons elem2 elem3 rest)))))

    (define (qlist-xcons! qlst elem)
      (qlist-cons! elem qlst))

    (define (qlist-xcons qlst elem)
      (qlist-cons elem qlst))

    (define qlist
      (case-lambda
        (() ;; Fast path.
         (let ((qlst (%make-qlist (cons #f '()))))
           (%set-ptail! qlst (%p qlst))
           qlst))
        (lst (list->qlist lst))))

    (define make-qlist
      (case-lambda
        ((k) (list->qlist (make-list k)))
        ((k fill) (list->qlist (make-list k fill)))))

    (define (qlist-tabulate n init-proc)
      (list->qlist (list-tabulate n init-proc)))

    (define (qlist-copy qlst)
      (list-copy->qlist (%phead qlst)))

    (define qlist-iota
      (case-lambda
        ((count) (list->qlist (iota count)))
        ((count start) (list->qlist (iota count start)))
        ((count start step) (list->qlist (iota count start step)))))

    (define (list-copy->qlist lst)
      (list->qlist (list-copy lst)))

    (define (list->qlist lst)
      (let ((p (cons #f lst)))
        (set-car! p (last-pair p))
        (%make-qlist p)))

    (define (qlist->list qlst)
      (%phead qlst))

    (define qlist->list-copy (%apply-proc list-copy))

    (define proper-qlist? (%apply-proc proper-list?))
    (define dotted-qlist? (%apply-proc dotted-list?))
    (define qlist-null? (%apply-proc null?))
    (define null-qlist? (%apply-proc null-list?))
    (define qlist-pair? (%apply-proc pair?))
    (define qlist-not-pair? (%apply-proc not-pair?))

    (define (qlist= elt= . qlst*)
      (apply list= elt= (map! qlist->list qlst*)))

    (define qlist-car (%apply-proc car))
    (define qlist-cdr (%apply-proc cdr))
    (define qlist-caar (%apply-proc caar))
    (define qlist-cadr (%apply-proc cadr))
    (define qlist-cdar (%apply-proc cdar))
    (define qlist-cddr (%apply-proc cddr))
    (define qlist-caaar (%apply-proc caaar))
    (define qlist-caadr (%apply-proc caadr))
    (define qlist-cadar (%apply-proc cadar))
    (define qlist-caddr (%apply-proc caddr))
    (define qlist-cdaar (%apply-proc cdaar))
    (define qlist-cdadr (%apply-proc cdadr))
    (define qlist-cddar (%apply-proc cddar))
    (define qlist-cdddr (%apply-proc cdddr))
    (define qlist-caaaar (%apply-proc caaaar))
    (define qlist-caaadr (%apply-proc caaadr))
    (define qlist-caadar (%apply-proc caadar))
    (define qlist-caaddr (%apply-proc caaddr))
    (define qlist-cadaar (%apply-proc cadaar))
    (define qlist-cadadr (%apply-proc cadadr))
    (define qlist-caddar (%apply-proc caddar))
    (define qlist-cadddr (%apply-proc cadddr))
    (define qlist-cdaaar (%apply-proc cdaaar))
    (define qlist-cdaadr (%apply-proc cdaadr))
    (define qlist-cdadar (%apply-proc cdadar))
    (define qlist-cdaddr (%apply-proc cdaddr))
    (define qlist-cddaar (%apply-proc cddaar))
    (define qlist-cddadr (%apply-proc cddadr))
    (define qlist-cdddar (%apply-proc cdddar))
    (define qlist-cddddr (%apply-proc cddddr))

    (define (qlist-ref qlst i)
      (list-ref (%phead qlst) i))

    (define qlist-first (%apply-proc first))
    (define qlist-second (%apply-proc second))
    (define qlist-third (%apply-proc third))
    (define qlist-fourth (%apply-proc fourth))
    (define qlist-fifth (%apply-proc fifth))
    (define qlist-sixth (%apply-proc sixth))
    (define qlist-seventh (%apply-proc seventh))
    (define qlist-eighth (%apply-proc eighth))
    (define qlist-ninth (%apply-proc ninth))
    (define qlist-tenth (%apply-proc tenth))
    (define qlist-car+cdr (%apply-proc car+cdr))

    (define (qlist-take qlst i)
      (list->qlist (take (%phead qlst) i)))

    (define (qlist-drop qlst i)
      (list->qlist (drop (%phead qlst) i)))

    (define (qlist-take-right qlst i)
      (list->qlist (take-right (%phead qlst) i)))

    (define (qlist-drop-right qlst i)
      (list->qlist (drop-right (%phead qlst) i)))

    (define (qlist-take! qlst i)
      (let ((phead (%phead qlst)))
        (%set-to-null! qlst)
        (list->qlist (take! phead i))))

    (define (qlist-drop! qlst i)
      ;;
      ;; Avoid finding a new last pair.
      ;;
      (let ((phead (drop (%phead qlst) i)))
        (%set-phead! qlst phead)
        (when (null? phead)
          (%set-ptail! qlst (%p qlst)))
        qlst))

    (define (qlist-take-right! qlst i)
      ;;
      ;; Avoid finding a new last pair.
      ;;
      (let ((phead (take-right (%phead qlst) i)))
        (%set-phead! qlst phead)
        (when (null? phead)
          (%set-ptail! qlst (%p qlst)))
        qlst))

    (define (qlist-drop-right! qlst i)
      (let ((phead (%phead qlst)))
        (%set-to-null! qlst)
        (list->qlist (drop-right! phead i))))

    (define (qlist-split-at qlst i)
      (let-values (((x y) (split-at (%phead qlst) i)))
        (values (list->qlist x) (list->qlist y))))

    (define (qlist-split-at! qlst i)
      (let-values (((x y) (split-at! (%phead qlst) i)))
        (%set-to-null! qlst)
        (values (list->qlist x) (list->qlist y))))

    (define (qlist-last qlst)
      (let ((ptail (%ptail qlst)))
        (assume (not (eq? ptail (%p qlst)))
          "qlist-last: qlist must not be null")
        (car ptail)))

    (define (qlist-last-pair qlst)
      (let ((ptail (%ptail qlst)))
        (assume (not (eq? ptail (%p qlst)))
          "qlist-last-pair: qlist must not be null")
        (list->qlist ptail)))

    (define qlist-length (%apply-proc length))

    (define qlist-append
      (case-lambda
        (() (qlist))
        ((qlst) qlst)
        ((qlst1 qlst2)
         (list->qlist (append (%phead qlst1) (%phead qlst2))))
        ((qlst1 qlst2 qlst3 . qlst*)
         (qlist-append (qlist-append qlst1 qlst2)
                       (apply qlist-append qlst3 qlst*)))))

    (define qlist-append!
      (case-lambda
        (() (qlist))
        ((qlst) qlst)
        ((qlst1 qlst2)
         (let ((ptail1 (%ptail qlst1))
               (phead2 (%phead qlst2))
               (ptail2 (%ptail qlst2)))
           (set-cdr! ptail1 phead2)
           (unless (eq? ptail2 (%p qlst2))
             (%set-ptail! qlst1 ptail2)
             (%set-to-null! qlst2))
           qlst1))
        ((qlst1 qlst2 qlst3 . qlst*)
         (qlist-append! (qlist-append! qlst1 qlst2)
                        (apply qlist-append! qlst3 qlst*)))))

    (define (qlist-concatenate obj)
      (if (qlist? obj)
        (qlist-concatenate (qlist->list obj))
        (cond
          ((null-list? obj)
           (qlist))
          ((null-list? (cdr obj))
           (first obj))
          ((null-list? (cddr obj))
           (qlist-append (first obj) (second obj)))
          (else
           (let loop ((accum (qlist-append (first obj) (second obj)))
                      (qlst* (cddr obj)))
             (if (null-list? qlst*)
               accum
               (let-values (((qlst qlst*) (car+cdr qlst*)))
                 (loop (qlist-append accum qlst) qlst*))))))))

    (define (qlist-concatenate! obj)
      (if (qlist? obj)
        (qlist-concatenate! (qlist->list obj))
        (cond
          ((null-list? obj)
           (qlist))
          ((null-list? (cdr obj))
           (first obj))
          ((null-list? (cddr obj))
           (qlist-append! (first obj) (second obj)))
          (else
           (let loop ((accum (qlist-append! (first obj) (second obj)))
                      (qlst* (cddr obj)))
             (if (null-list? qlst*)
               accum
               (let-values (((qlst qlst*) (car+cdr qlst*)))
                 (loop (qlist-append! accum qlst) qlst*))))))))

    (define (qlist-set-car! qlst obj)
      (set-car! (%phead qlst) obj))

    (define (qlist-set-cdr! qlst obj)
      (set-cdr! (%phead qlst) obj))

    (define (qlist-set! qlst k obj)
      (list-set! (%phead qlst) k obj))

    ))
