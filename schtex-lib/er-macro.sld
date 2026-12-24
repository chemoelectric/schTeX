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
  ;; format.
  ;;

  (export er-macro-transformer
          identifier?
          identifier->symbol
          identifier=?
          strip-syntax
          source-location)

  (cond-expand
    (gauche (export :info-alist))
    (else))

  (import (scheme base))

  (cond-expand
    (chicken
     (import (only (chicken syntax)
                   er-macro-transformer
                   strip-syntax
                   get-line-number)))
    (chibi
     (import (only (chibi)
                   er-macro-transformer
                   identifier?
                   identifier->symbol
                   strip-syntactic-closures
                   pair-source)))
    (gauche
     (import (only (gauche base)
                   er-macro-transformer
                   identifier?
                   identifier->symbol
                   unwrap-syntax
                   debug-source-info)
             (only (gauche keyword)
                   :info-alist)))
    (sagittarius
     (import (only (sagittarius)
                   er-macro-transformer
                   identifier?
                   identifier->symbol
                   unwrap-syntax
                   debug-source-info))))

  (begin

    (cond-expand

      (chicken
       (begin

         (define (identifier? x)
           (symbol? x))

         (define (identifier->symbol x)
           (strip-syntax x))

         (define (identifier=? compare a b)
           (compare a b))

         (define (source-location form)
           (let ((info (and (pair? form)
                            (get-line-number form))))
             (and
              (string? info)
              (let loop ((i (- (string-length info) 1)))
                (cond
                  ((= i -1) #f)
                  ((char=? (string-ref info i) #\:)
                   (let ((file (substring info 0 i))
                         (line (string->number
                                (string-copy
                                 info (+ i 1)
                                 (string-length info)))))
                     (and line `(,file ,line))))
                  (else (loop (- i 1))))))))))

      (chibi
       (begin

         (define (strip-syntax form)
           (strip-syntactic-closures form))

         (define (identifier=? compare a b)
           (compare a b))

         (define (source-location form)
           (let* ((unwrapped (strip-syntactic-closures form))
                  (info (and (pair? unwrapped)
                             (pair-source unwrapped))))
             (and (pair? info)
                  `(,(car info) ,(cdr info)))))))

      (gauche
       (begin

         (define (strip-syntax form)
           (unwrap-syntax form))

         (define (identifier=? compare a b)
           (compare a b))

         (define (source-location form)
           (let ((info (debug-source-info form)))
             (and (pair? info)
                  `(,(car info) ,(cadr info)))))))

      (sagittarius
       (begin

         (define (strip-syntax form)
           (unwrap-syntax form))

         (define (identifier=? compare a b)
           (compare a b))

         (define (source-location form)
           (let ((info (debug-source-info form)))
             (and (pair? info)
                  `(,(car info) ,(cdr info)))))))

      )))
