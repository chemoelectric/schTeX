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

(define-library (schtex-lib icon-macro)

;;;---------------------------------------------------------------------
;;;
;;; Macros via methods resembling an Icon string-scanning environment.
;;;
;;;---------------------------------------------------------------------

  ;; Macro transformers and scanning environments.
  (export icon-macro icon-macro-transformer im-scan-with im-scan)

  ;; Force failure.
  (export im-fail!)

  ;; The current subject of scanning.
  (export im-subject-ref im-subject-set!)

  ;; The current position.
  (export im-pos-ref im-pos-set!)

  ;; Position testing.
  (export im-pos)

  ;; Scanning over positions.
  (export im-values im-move im-tab)

  ;; Matchers.
  (export im-literal im-identifier im-?)

  ;; Index translators.
  (export im-icon-index->offset
          im-offset->icon-index)

  ;; Injecting identifiers “unhygienically.”
  (export im-inject)

  ;; Tests.
  (export im-identifier=? im-bound-identifier=?)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 1) proper-list? reverse!)
          (schtex-lib box)
          (schtex-lib er-macro))
  (cond-expand
    (gauche (import (only (gauche keyword) :info-alist)))
    (else))
  (cond-expand
    (gauche (export :info-alist))
    (else))

  (begin

    (define im-&subject (make-parameter (box '#())))

    (define (im-subject-ref) (unbox (im-&subject)))

    (define (im-subject-set! subj)
      (unless (vector? subj)
        (error "im-subject-set!: expected a vector:" subj))
      (set-box! (im-&subject) subj))

    (define im-&pos (make-parameter (box 1)))

    (define (im-pos-ref) (unbox (im-&pos)))

    (define (im-pos-set! pos)
      (unless (exact-integer? pos)
        (error "im-pos-set!: expected an exact integer:" pos))
      (set-box! (im-&pos) pos))

    (define im-&fail (make-parameter (box eof-object)))

    (define (im-fail-set! thunk)
      (unless (procedure? thunk)
        (error "im-fail-set!: expected a thunk:" thunk))
      (set-box! (im-&fail) thunk))

    (define (im-fail!) ((unbox (im-&fail))))

    (define im-&inject
      (make-parameter
       (lambda (id)
         (error "must be in an icon-macro definition"))))

    (define-syntax im-inject
      (syntax-rules ()
        ((im-inject sym)
         ((im-&inject) sym))))

    (define im-&compare
      (make-parameter
       (lambda (a b)
         (error "must be in an icon-macro definition"))))

    (define-syntax im-identifier=?
      (syntax-rules ()
        ((im-identifier=? a b)
         ((im-&compare) a b))))

    (define im-bound-identifier=? bound-identifier=?)

    (define (im-icon-index->offset n)
      (lambda (i)
        ;;
        ;; Resolves an Icon index “i” into a 0-based offset “g” in [0,
        ;; n]. Calls (im-fail!) if “i” is out of range.
        ;;
        ;; Icon indices run 1 upto n+1 and equivalently from -n upto
        ;; 0. Thus you can use either n+1 or 0 to refer to
        ;; one-past-the-end. It is idiomatic in Icon to use 0 for this.
        ;;
        (let* ((g (if (< i 1) (+ n i) (- i 1))))
          (if (<= 0 g n) g (im-fail!)))))

    (define (im-offset->icon-index g)
      ;;
      ;; Convert a 0-based offset to an Icon index in the canonical
      ;; (greater-valued) interval.
      ;;
      (+ g 1))

    (define-syntax icon-macro
      (syntax-rules ()
        ((icon-macro form1 form2 ...)
         (icon-macro-transformer
          (lambda () form1 form2 ...)))))

    (define-syntax icon-macro-transformer
      (syntax-rules ()
        ((icon-macro-transformer thunk)
         (ir-macro-transformer
          (lambda (form inject compare)
            (unless (pair? form)
              (error "expected compound macro form" form))
            (let ((subj (list->vector (cdr form))))
              (parameterize
                  ((im-&subject (box subj))
                   (im-&pos (box 1))
                   (im-&fail (box (make-failure-handler form)))
                   (im-&inject inject)
                   (im-&compare compare))
                (thunk))))))))

    (define (make-failure-handler form)
      (lambda ()
        (let ((loc (source-location form)))
          (if (not loc)
            (error "syntax error in form:" form)
            (let ((file (car loc))
                  (line (cadr loc)))
              (cond
                ((number? line)
                 (error (string-append
                         "syntax error near or after "
                         file ":"
                         (number->string line))))
                ((string? line)
                 (error (string-append
                         "syntax error near or after "
                         file ":" line)))
                (else
                 (error (string-append
                         "syntax error within " file
                         " at:") form))))))))

    (define-syntax im-scan-with
      (syntax-rules ()
        ((im-scan-with thunk)
         (syntax-rules ()
           ((subform)
            ;;
            ;; Nested scanning: descends into “subform” with fresh
            ;; im-&subject and im-&pos.
            ;;
            (if (not (proper-list? subform))
              (im-fail!)
              (parameterize ((im-&subject (box (list->vector subform)))
                             (im-&pos (box 1)))
                (thunk))))))))

    (define-syntax im-scan
      (syntax-rules ()
        ((im-scan subform form1 form2 ...)
         (let-syntax
             ((scan-with (im-scan-with (lambda () form1 form2 ...))))
           (scan-with subform)))))

    (define (im-pos i)
      ;;
      ;; Icon pos(i): Test if current position is equivalent to “i”.
      ;; Returns the canonical (greater-valued) position on match, or
      ;; fails.
      ;;
      (let* ((n (vector-length (im-subject-ref)))
             (i->o (im-icon-index->offset n))
             (target-g (i->o i))
             (cur-g (i->o (im-pos-ref))))
        (if (= cur-g target-g)
          (im-offset->icon-index cur-g)
          (im-fail!))))

    (define (im-move k)
      ;;
      ;; Icon move(k): moves im-&pos by signed offset “k”. Returns the
      ;; slice of elements crossed, or fails.
      ;;
      (let* ((s (im-subject-ref))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (cur-g (i->o (im-pos-ref)))
             (next-g (+ cur-g k)))
        (if (not (<= 0 next-g n))
          (im-fail!)
          (begin
            (im-pos-set! (im-offset->icon-index next-g))
            (let ((lo (min cur-g next-g))
                  (hi (max cur-g next-g)))
              (let loop ((idx lo)
                         (accum '()))
                (if (= idx hi)
                  (reverse! accum)
                  (loop (+ idx 1)
                        `(,(vector-ref s idx) . ,accum)))))))))

    (define (im-values i)
      ;;
      ;; Like (move i), but returns the slice as multiple values, or
      ;; else fails (by returning “i” copies of the failure object).
      ;;
      (let ((slice (im-move i)))
        (if slice
          (apply values slice)
          (apply values (make-list i (im-fail!))))))

    (define (im-tab i)
      ;;
      ;; Icon tab(i): moves im-&pos to generalized Icon index “i” and
      ;; returns the slice between old im-&pos and “i”, or fails.
      ;;
      (let* ((n (vector-length (im-subject-ref)))
             (i->o (im-icon-index->offset n))
             (cur-g (i->o (im-pos-ref)))
             (target-g (i->o i)))
        (im-move (- target-g cur-g))))

    (define (im-literal sym)
      ;;
      ;; Hygienic literal identifier match. Advances im-&pos by 1 or
      ;; fails.
      ;;
      (let* ((s (im-subject-ref))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-pos-ref))))
        (if (and (< g n)
                 (let ((el (vector-ref s g)))
                   (and (identifier? el)
                        (im-identifier=? el sym))))
          (begin
            (im-pos-set! (im-offset->icon-index (+ g 1)))
            (vector-ref s g))
          (im-fail!))))

    (define (im-identifier)
      ;;
      ;; Matches any identifier and advances im-&pos by 1, or fails.
      ;;
      (let* ((s (im-subject-ref))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-pos-ref))))
        (if (and (< g n)
                 (identifier? (vector-ref s g)))
          (begin
            (im-pos-set! (im-offset->icon-index (+ g 1)))
            (vector-ref s g))
          (im-fail!))))

    (define (im-? pred?)
      ;;
      ;; Matches an element whose unwrapped datum satisfies
      ;; compile-time predicate “pred?”, or fails.
      ;;
      (let* ((s (im-subject-ref))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-pos-ref))))
        (if (and (< g n)
                 (pred? (unwrap-syntax (vector-ref s g))))
          (begin
            (im-pos-set! (im-offset->icon-index (+ g 1)))
            (vector-ref s g))
          (im-fail!))))

    ))
