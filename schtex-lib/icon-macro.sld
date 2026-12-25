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
;;; Hygienic macros via methods resembling an Icon string-scanning
;;; environment.
;;;
;;;---------------------------------------------------------------------

  ;; Macro transformers and scanning environments.
  (export icon-macro icon-macro-transformer im-scan-with im-scan)

  ;; Parameters.
  (export im-&form im-&subject im-&pos im-&index-origin)

  ;; Position changers.
  (export im-pos im-move im-tab)

  ;; Matchers.
  (export im-literal im-identifier im-?)

  ;; Index translators.
  (export im-icon-index->offset
          im-offset->icon-index)

  (export identifier?)

  (import (scheme base)
          (scheme case-lambda)
          (only (srfi 1) proper-list? reverse!)
          (schtex-lib fixnum))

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

  (import (scheme write));;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  (begin
  
    (define im-&index-origin
      (make-parameter
       1 (lambda (origin)
           (unless (fixnum? origin)
             (error "im-&index-origin must be a fixnum" origin))
           origin)))

    (define im-&subject
      (make-parameter
       '#() (lambda (subj)
              (unless (vector? subj)
                (error "im-&subject must be a vector" subj))
              subj)))

    (define im-&pos
      (make-parameter
       1 (lambda (pos)
           (unless (fixnum? pos)
             (error "im-&pos must be a fixnum" pos))
           pos)))

    (define im-&fail (make-parameter #f))
    (define im-&form (make-parameter #f))
    (define im-&rename (make-parameter #f))
    (define im-&compare (make-parameter #f))

    (define (fail!)
      ((im-&fail)))

    (define (im-icon-index->offset n)
      (lambda (i)
        ;;
        ;; Resolves an arbitrary generalized Icon index “i” into a
        ;; 0-based offset “g” in [0, n]. Calls (fail!) if “i” is out of
        ;; range.
        ;;
        (let* ((base (im-&index-origin))
               (g (if (fx<? i base)
                    (fx+ (fx+ n 1) (fx- i base))
                    (fx- i base))))
          (if (fx<=? 0 g n)
            g
            (fail!)))))

    (define (im-offset->icon-index g)
      ;;
      ;; Convert a 0-based offset to an Icon index in the canonical
      ;; (greater-valued) interval.
      ;;
      (fx+ (im-&index-origin) g))

    (define (icon-macro-transformer thunk)
      (er-macro-transformer
       (lambda (form rename compare)
         (unless (pair? form)
           (error "expected compound macro form" form))
         (let ((subj (list->vector (cdr form))))
           (parameterize
               ((im-&subject subj)
                (im-&pos (im-&index-origin))
                (im-&fail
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
                (im-&form form)
                (im-&rename rename)
                (im-&compare compare))
             (thunk))))))

    (define-syntax icon-macro
      (syntax-rules ()
        ((icon-macro form1 form2 ...)
         (icon-macro-transformer
          (lambda () form1 form2 ...)))))

    (define (im-scan-with thunk)
      (lambda (subform)
        ;;
        ;; Nested scanning: descends into “subform” with fresh
        ;; im-&subject and im-&pos.
        ;;
        (unless (proper-list? subform)
          (fail!))
        (parameterize ((im-&subject (list->vector subform))
                       (im-&pos (im-&index-origin)))
          (thunk))))

    (define-syntax im-scan
      (syntax-rules ()
        ((im-scan subform form1 form2 ...)
         ((im-scan-with (lambda () form1 form2 ...)) subform))))

    (define (im-pos i)
      ;;
      ;; Icon pos(i): accepts both positive and negative end-relative
      ;; positions. Returns the canonical (greater-valued) position on
      ;; match, or fails.
      ;;
      (let* ((n (vector-length (im-&subject)))
             (i->o (im-icon-index->offset n))
             (target-g (i->o i))
             (cur-g (i->o (im-&pos))))
        (if (fx=? cur-g target-g)
          (im-offset->icon-index cur-g)
          (fail!))))

    (define (im-move k)
      ;;
      ;; Icon move(k): moves im-&pos by signed offset “k”. Returns the
      ;; slice of elements crossed, or fails.
      ;;
      (let* ((s (im-&subject))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (cur-g (i->o (im-&pos)))
             (next-g (fx+ cur-g k)))
        (unless (fx<=? 0 next-g n)
          (fail!))
        (im-&pos (im-offset->icon-index next-g))
        (let ((lo (fxmin cur-g next-g))
              (hi (fxmax cur-g next-g)))
          (let loop ((idx lo)
                     (accum '()))
            (if (fx=? idx hi)
              (reverse! accum)
              (loop (+ idx 1)
                    `(,(vector-ref s idx) . ,accum)))))))

    (define (im-tab i)
      ;;
      ;; Icon tab(i): moves im-&pos to generalized Icon index “i” and
      ;; returns the slice between old im-&pos and “i”, or fails.
      ;;
      (let* ((n (vector-length (im-&subject)))
             (i->o (im-icon-index->offset n))
             (cur-g (i->o (im-&pos)))
             (target-g (i->o i)))
        (im-move (fx- target-g cur-g))))

    (define (im-literal sym)
      ;;
      ;; Hygienic literal identifier match. Advances im-&pos by 1 or
      ;; fails.
      ;;
      (let* ((s (im-&subject))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-&pos))))
        (if (and (fx<? g n)
                 (let ((el (vector-ref s g)))
                   (and (identifier? el)
                        ((im-&compare) el ((im-&rename) sym)))))
          (begin
            (im-&pos (im-offset->icon-index (fx+ g 1)))
            (vector-ref s g))
          (fail!))))

    (define (im-identifier)
      ;;
      ;; Matches any identifier and advances im-&pos by 1, or fails.
      ;;
      (let* ((s (im-&subject))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-&pos))))
        (if (and (fx<? g n)
                 (identifier? (vector-ref s g)))
          (begin
            (im-&pos (im-offset->icon-index (fx+ g 1)))
            (vector-ref s g))
          (fail!))))

    (define (im-? pred?)
      ;;
      ;; Matches an element whose stripped datum satisfies
      ;; compile-time predicate “pred?”, or fails.
      ;;
      (let* ((s (im-&subject))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-&pos))))
        (if (and (fx<? g n)
                 (pred? (strip-syntax (vector-ref s g))))
          (begin
            (im-&pos (im-offset->icon-index (fx+ g 1)))
            (vector-ref s g))
          (fail!))))

;;;;;    (define (im-bal)
;;;;;      ;;
;;;;;      ;; Icon bal(): matches a single balanced S-expression element
;;;;;      ;; and advances im-&pos by 1, or fails.
;;;;;      ;;
;;;;;      (let* ((s (im-&subject))
;;;;;             (n (vector-length s))
;;;;;             (i->o (im-icon-index->offset n))
;;;;;             (g (i->o (im-&pos))))
;;;;;        (if (fx<? g n)
;;;;;          (begin
;;;;;            (im-&pos (im-offset->icon-index (fx+ g 1)))
;;;;;            (vector-ref s g))
;;;;;          (fail!))))

    ))
