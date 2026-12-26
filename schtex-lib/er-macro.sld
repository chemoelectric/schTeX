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

(define-library (schtex-lib er-macro)

  ;;
  ;; A uniform interface to er-macro-transformer
  ;;
  ;; (source-location form) returns the source location in
  ;;
  ;;    `(,file ,line)
  ;;
  ;; format, or returns #f if this information be unavailable.
  ;;

  (export er-macro-transformer
          ir-macro-transformer
          identifier?
          strip-syntax
          source-location)

  (import (scheme base))

  (cond-expand
    (chibi
     (import (only (chibi)
                   er-macro-transformer
                   identifier?
                   pair-source)
             (rename (chibi)
                     (strip-syntactic-closures strip-syntax))))
    (gauche
     (export :info-alist)
     (import (only (gauche base)
                   er-macro-transformer
                   identifier?
                   debug-source-info)
             (rename (gauche base)
                     (unwrap-syntax strip-syntax))
             (only (gauche keyword)
                   :info-alist)))
    (sagittarius
     (import (only (sagittarius)
                   er-macro-transformer)
             (rename (sagittarius)
                     (variable? identifier?)
                     (unwrap-syntax strip-syntax)))))

  (begin

    (cond-expand
      (chibi
       (begin
         (define (source-location form)
           (let* ((unwrapped (strip-syntax form))
                  (info (and (pair? unwrapped)
                             (pair-source unwrapped))))
             (and (pair? info)
                  `(,(car info) ,(cdr info)))))))
      (gauche
       (begin
         (define (source-location form)
           (let ((info (debug-source-info form)))
             (and (pair? info)
                  `(,(car info) ,(cadr info)))))))
      (sagittarius
       (begin
         (define (source-location form)
           #f))))

    (define-record-type <injected>
      (inject expr)
      injected?
      (expr injected-expr))

    (define (collect-input-ids x accum)
      (cond
        ((pair? x)
         (collect-input-ids
          (cdr x)
          (collect-input-ids (car x) accum)))
        ((vector? x)
         (let ((result accum)
               (n (vector-length x)))
           (do ((i 0 (+ i 1)))
               ((= i n))
             (collect-input-ids (vector-ref x i) result))
           result))
        ((identifier? x) `(,x . ,accum))
        (else accum)))

    (define (valid-atom? x)
      (or (null? x)
          (boolean? x)
          (number? x)
          (string? x)
          (char? x)
          (bytevector? x)))

    (define (ir-rewrite x rename input-ids)
      (cond
        ((injected? x)
         (let ((inner (injected-expr x)))
           (when (injected? inner)
             (error "nested inject in macro output" x))
           inner))
        ((pair? x)
         (cons (ir-rewrite (car x) rename input-ids)
               (ir-rewrite (cdr x) rename input-ids)))
        ((vector? x)
         (let* ((n (vector-length x))
                (v (make-vector n)))
           (let loop ((i 0))
             (if (= i n)
               v
               (begin
                 (vector-set! v i
                              (ir-rewrite (vector-ref x i)
                                          rename
                                          input-ids))
                 (loop (+ i 1)))))))
        ((identifier? x)
         (if (memq x input-ids)
           x
           (rename x)))
        ((valid-atom? x)
         x)
        (else
         (error "non-datum object in macro output" x))))
    
    (define-syntax ir-macro-transformer
      (syntax-rules ()
        ((ir-macro-transformer proc)
         (er-macro-transformer
          (lambda (form rename compare)
            (let ((input-ids (collect-input-ids form '())))
              (ir-rewrite (proc form inject compare)
                          rename
                          input-ids)))))))

    ))
