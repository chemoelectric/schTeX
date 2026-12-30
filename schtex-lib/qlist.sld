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
;;; Miscellaneous: length, append, concatenate, reverse, zip, count.
;;;
  (export qlist-length)

;;;---------------------------------------------------------------------

  (import (scheme base)
          (scheme case-lambda)
          (schtex-lib list)
          ;;(schtex-lib assume)
          )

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

    (define-syntax %append-list!
      (syntax-rules ()
        ((¶ qlst lst)
         (let ((ptail (%ptail qlst)))
           (set-cdr! ptail lst)
           (set-car! (%p qlst) (cdr ptail))))))

    (define-syntax %adjoin!
      (syntax-rules ()
        ((¶ qlst elem)
         (%append-list! qlst (cons elem '())))))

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

    (define (qlist . lst)
      (list->qlist lst))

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

    (define qlist-length (%apply-proc length))

    ))
