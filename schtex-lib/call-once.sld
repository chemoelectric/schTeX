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

(define-library (schtex-lib call-once)

  (export make-once-thunk
          define-once)

  (import (scheme base)
          (scheme cxr))

  (cond-expand
    (chicken (import (only (chicken syntax)
                           er-macro-transformer)))
    (chibi (import (only (chibi)
                         er-macro-transformer
                         identifier?)))
    (gauche (import (only (gauche base)
                          er-macro-transformer
                          identifier?)
                    (srfi 18)
                    (gauche atomic)))
    (sagittarius (import (only (sagittarius)
                               er-macro-transformer
                               identifier?)
                         (srfi 18))) )
  (begin

    (cond-expand

      ((or chicken chibi)

       (cond-expand
         (chicken (begin (define (id? x) (symbol? x))))
         (chibi (begin (define (id? x) (identifier? x))) ))

       (define (make-once-thunk thunk)
         (letrec ((fn
                   (lambda ()
                     (let ((v (thunk)))
                       (set! fn (lambda () v))
                       v))))
           (lambda () (fn))))

       (define-syntax define-once
         (er-macro-transformer
          (lambda (form rename compare)
            (unless (and (pair? (cdr form))
                         (pair? (cddr form))
                         (null? (cdddr form))
                         (id? (cadr form)))
              (error
               "invalid define-once syntax; expected \
                (define-once name expr)" form))
            (let ((name (cadr form))
                  (expr (caddr form))
                  (%define (rename 'define))
                  (%let (rename 'let))
                  (%set! (rename 'set!))
                  (%lambda (rename 'lambda)))
              `(,%define
                ,name
                (,%lambda
                 () (,%let ((v ,expr))
                           (,%set! ,name (,%lambda () v))
                           v))))))) )

      (gauche

       (define (make-once-thunk thunk)
         (let* ((mtx (make-mutex 'call-once))
                (box (make-atomic-box #f))
                (init
                 (lambda ()
                   (dynamic-wind
                     (lambda () (mutex-lock! mtx))
                     (lambda ()
                       (or (atomic-box-ref box)
                           (let* ((v (thunk))
                                  (fast (lambda () v)))
                             (atomic-box-set! box fast)
                             fast)))
                     (lambda () (mutex-unlock! mtx))))))
           (lambda ()
             (let ((fast (atomic-box-ref box)))
               (if fast
                 (fast)
                 ((init)))))))

       (define-syntax define-once
         (er-macro-transformer
          (lambda (form rename compare)
            (unless (and (pair? (cdr form))
                         (pair? (cddr form))
                         (null? (cdddr form))
                         (identifier? (cadr form)))
              (error
               "invalid define-once syntax; expected \
                (define-once name expr)" form))
            (let ((name (cadr form))
                  (expr (caddr form))
                  (%define (rename 'define))
                  (%make-once-thunk (rename 'make-once-thunk))
                  (%lambda (rename 'lambda)))
              `(,%define
                ,name
                (,%make-once-thunk (,%lambda () ,expr))))))) )

      (sagittarius

       (define (make-once-thunk thunk)
         (let* ((mtx (make-mutex 'call-once))
                (init-fn #f)
                (fn #f))
           (set! init-fn
             (lambda ()
               (dynamic-wind
                 (lambda () (mutex-lock! mtx))
                 (lambda ()
                   (when (eq? fn init-fn)
                     (let ((v (thunk)))
                       (set! fn (lambda () v))))
                   (fn))
                 (lambda () (mutex-unlock! mtx)))))
           (set! fn init-fn)
           (lambda () (fn))))

       (define-syntax define-once
         (er-macro-transformer
          (lambda (form rename compare)
            (unless (and (pair? (cdr form))
                         (pair? (cddr form))
                         (null? (cdddr form))
                         (identifier? (cadr form)))
              (error
               "invalid define-once syntax; expected \
                (define-once name expr)" form))
            (let ((name (cadr form))
                  (expr (caddr form))
                  (%define (rename 'define))
                  (%let (rename 'let))
                  (%set! (rename 'set!))
                  (%lambda (rename 'lambda))
                  (%make-mutex (rename 'make-mutex))
                  (%dynamic-wind (rename 'dynamic-wind))
                  (%mutex-lock! (rename 'mutex-lock!))
                  (%mutex-unlock! (rename 'mutex-unlock!))
                  (%eq? (rename 'eq?))
                  (%when (rename 'when)))
              `(,%define
                ,name
                (,%let
                 ((mtx (,%make-mutex 'call-once))
                  (init-fn #f))
                 (,%set! init-fn
                         (,%lambda
                          ()
                          (,%dynamic-wind
                           (,%lambda () (,%mutex-lock! mtx))
                           (,%lambda
                            () (,%when
                                (,%eq? ,name init-fn)
                                (,%let ((v ,expr))
                                       (,%set! ,name (,%lambda () v))))
                            (,name))
                           (,%lambda () (,%mutex-unlock! mtx)))))
                 init-fn)))))) ))

    ))
