(define-library (schtex-lib icon-macro-transformer)

  ;; Macro transformers and scanning environments.
  (export icon-macro-transformer im-scan)

  ;; Parameters.
  (export im-&subject im-&pos im-&index-base)

  ;; Position changers.
  (export im-pos im-move im-tab im-bal)

  ;; Matchers.
  (export im-literal im-identifier im-?)

  ;; Index translators.
  (export im-icon-index->offset
          im-offset->icon-index)

  (import (scheme base)
          (only (srfi 1) reverse!)
          (srfi 143)
          (schtex-lib er-macro))

  (import (scheme write));;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  (begin

    (define im-&index-base
      (make-parameter
       1 (lambda (base)
           (unless (fixnum? base)
             (error "im-&index-base must be a fixnum" base))
           base)))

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
    (define im-&form (make-parameter #f)) ;; FIXME: MAKE THE ORIGINAL FORM AVAILABLE.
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
        (let* ((base (im-&index-base))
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
      (fx+ (im-&index-base) g))

    (define (icon-macro-transformer thunk)
      ;;
      ;; A macro transformer for Icon-style scanning of forms.
      ;;
      (er-macro-transformer
       (lambda (form rename compare)
         (unless (pair? form)
           (error "expected compound macro form" form))
         (let ((subj (list->vector (cdr form))))
           (parameterize
               ((im-&subject subj)
                (im-&pos (im-&index-base))
                (im-&fail (lambda ()
                            (error "macro scan failed" form)))
                (im-&form form)
                (im-&rename rename)
                (im-&compare compare))
             (thunk))))))

    (define (im-scan subform thunk)
      ;;
      ;; Nested scanning: descends into “subform” with fresh
      ;; im-&subject and im-&pos.
      ;;
      (unless (list? subform)
        (fail!))
      (parameterize ((im-&subject (list->vector subform))
                     (im-&pos (im-&index-base)))
        (thunk)))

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
        (unless (fx<=? 0 g n)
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

    (define (im-bal)
      ;;
      ;; Icon bal(): matches a single balanced S-expression element
      ;; and advances im-&pos by 1, or fails.
      ;;
      (let* ((s (im-&subject))
             (n (vector-length s))
             (i->o (im-icon-index->offset n))
             (g (i->o (im-&pos))))
        (if (fx<? g n)
          (begin
            (im-&pos (im-offset->icon-index (fx+ g 1)))
            (vector-ref s g))
          (fail!))))

    ))
