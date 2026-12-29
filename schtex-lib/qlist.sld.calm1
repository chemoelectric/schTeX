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

  ;;
  ;; Lists with tail pointers. These are lists with efficient
  ;; adjoining of elements to the tail, and efficient concatenation.
  ;;
  ;; The name “qlist” refers to the potential use of such a list as a
  ;; queue that is also a stack at one end.
  ;;

  (export qlist? qlist make-qlist
          list->qlist list->qlist!
          qlist->list qlist->list-copy)

  (import (scheme base)
          (scheme case-lambda)
          (scheme cxr)
          (only (srfi 1)
                last-pair proper-list?)
          (schtex-lib assume))

  (begin

    ;;(define-syntax unspecified-value
    ;;  (syntax-rules ()
    ;;    ((unspecified-value)
    ;;     (if #f #f))))

    (define-record-type <qlist>
      (%make-qlist p q)
      qlist?
      (p %p-ref %p-set!)
      (q %q-ref %q-set!))

    (define (qlist . lst)
      (list->qlist! lst))

    (define make-qlist
      (case-lambda
        ((k) (list->qlist! (make-list k)))
        ((k fill) (list->qlist! (make-list k fill)))))

    (define (list->qlist lst)
      (list->qlist! (list-copy lst)))

    (define (list->qlist! lst)
      ;;
      ;; This procedure does not modify the original list, but puts
      ;; the list into a situation to be modified. Thus it gets a !
      ;; symbol in its name.
      ;;
      ;;(assume (proper-list? lst)
      ;;  "list->qlist! expected a proper list:" lst)
      (let ((p (cons #f lst)))
        (%make-qlist p (last-pair p))))

    (define (qlist->list qlst)
      (cdr (%p-ref qlst)))

    (define (qlist->list-copy qlst)
      (list-copy (cdr (%p-ref qlst))))

    ))
