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
;;;---------------------------------------------------------------------
;;;
;;; The continuations interface of Marc Feeley’s paper, ‘A Better API
;;; for First-Class Continuations’,
;;; http://www.iro.umontreal.ca/~feeley/papers/FeeleySW01.pdf
;;; https://web.archive.org/web/20250701033312/http://www.iro.umontreal.ca/~feeley/papers/FeeleySW01.pdf
;;;
;;; See also SRFI-226: Control Features.
;;;
;;; For CHICKEN Scheme, which has first-class continuations natively,
;;; this library reëxports the interface.
;;;
;;;---------------------------------------------------------------------

(define-library (schtex-lib continuation-capture)

  (export continuation?
          continuation-capture
          continuation-graft
          continuation-return)
  (export continuation->procedure
          current-continuation
          goto-continuation
          continuation-capture-call-with-values)

  (import (scheme base)
          (scheme case-lambda))
  (cond-expand
    (chicken (import (chicken continuation)))
    (else))

  (begin

    (cond-expand
      (chicken (if #f #f))
      (else
       (define-record-type <continuation>
         (%%make-continuation proc)
         continuation?
         (proc %%continuation-proc))

       (define (continuation-capture receiver)
         ((call/cc (lambda (proc)
                     (receiver (%%make-continuation proc))))))

       (define (continuation-graft cc thunk)
         ((%%continuation-proc cc) thunk))

       (define continuation-return
         (case-lambda
           ((cc returned-value)
            (let ((retval (lambda () returned-value)))
              (continuation-graft cc retval)))
           ((cc . returned-values)
            (let ((retvals (lambda () (apply values returned-values))))
              (continuation-graft cc retvals))))) ))

;;;---------------------------------------------------------------------
;;;
;;; Derived procedures.
;;;

    (define (continuation->procedure cc)
      ;; What is happening here is ‘wrap-continuation-in-procedure’,
      ;; but a primitive implementation might not use a wrapper.
      (lambda args
        (continuation-graft cc (lambda () (apply values args)))))

    (define current-continuation
      ;;
      ;; Returns a snapshot of the current continuation into itself.
      ;; You can use this thus:
      ;;
      ;;  (let ((cc (current-continuation)))
      ;;    (if (continuation? cc)
      ;;      (begin (do-stuff) (continuation-return cc result))
      ;;      (use-result cc)))
      ;;
      ;; This is like doing:
      ;;
      ;;  (let ((result (continuation-capture
      ;;                  (lambda (cc)
      ;;                    (do-stuff)
      ;;                    (continuation-return cc result)))))
      ;;    (use-result result))
      ;;
      (case-lambda
        (() (continuation-capture
             (lambda (cc) (continuation-graft cc (lambda () cc)))))
        (args
         ;;
         ;; Let the capture also return some arguments, to be
         ;; structurally in parallel to a goto-continuation with
         ;; arguments.
         ;;
         (continuation-capture
          (lambda (cc)
            (let ((args^ (lambda () (apply values cc args))))
              (continuation-graft cc args^)))))))

    (define goto-continuation
      ;;
      ;; Return to the captured continuation. Also provide that
      ;; captured continuation as a return value, so it can be used
      ;; again.
      ;;
      (case-lambda
        ((cc) (continuation-return cc cc))
        ((cc . args)
         (let ((args^ (lambda () (apply values cc args))))
           (continuation-graft cc args^)))))

    (define (continuation-capture-call-with-values
             continuation-receiver
             values-receiver)
      ;;
      ;; Use continuation-capture-call-with-values similarly to
      ;; call-with-values:
      ;;
      ;;   (continuation-capture-call-with-values
      ;;       (lambda (cc) ...)
      ;;     (lambda results ...))
      ;;
      (call-with-values
          (lambda () (continuation-capture continuation-receiver))
        values-receiver))

    ))
