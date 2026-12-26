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

(define-library (schtex-lib param)

  (export define-fxparam
          make-fxparam
          fxparam?
          fxparam-ref
          fxparam-set!
          fxparamize)

  (export define-strparam
          make-strparam
          strparam?
          strparam-ref
          strparam-set!
          strparamize)

  (export mem-max
          mem-min
          buf-size
          error-line
          half-error-line
          max-print-line
          stack-size
          max-in-open
          font-max
          font-mem-size
          param-size
          nest-size
          max-strings
          string-vacancies
          pool-size
          save-size
          trie-size
          trie-op-size
          dvi-buf-size
          file-name-size
          pool-name)

  (export mem-bot
          mem-top
          font-base
          hash-size
          hash-prime
          hyph-size)

  (export bad)

  (import (scheme base)
          (schtex-lib fixnum)
          (schtex-lib assume))

  (begin

;;;---------------------------------------------------------------------
;;;
;;; Thread-unsafe dynamic parameters for fixnums.
;;;

    (define-record-type <fxparam>
      (%make-fxparam value)
      fxparam?
      (value fxparam-ref %fxparam-set!))

    (define (make-fxparam value)
      (assume (fixnum? value) "make-fxparam: not a fixnum:" value)
      (%make-fxparam value))

    (define bad (make-fxparam 0))

    (define (fxparam-set! param value)
      (assume (fixnum? value))
      (%fxparam-set! param value)
      (let ((badness (check-badness)))
        (assume (fixnum? badness))
        (%fxparam-set! bad badness)))

    (define-syntax fxparamize
      (syntax-rules ()
        ((¶ ((name value) ...) . body)
         (fxparamize-aux () ((name value) ...) body))))

    (define-syntax fxparamize-aux
      (syntax-rules ()
        ((¶ ((name value nm old-value new-value) ...) () body)
         (let ((nm name) ...)
           (let ((old-value (fxparam-ref nm))
                 ...
                 (new-value value)
                 ...)
             (dynamic-wind
               (lambda ()
                 (begin
                   (begin
                     (assume (fixnum? new-value)
                       "fxparamize: not a fixnum:" new-value)
                     (%fxparam-set! name new-value))
                   ...)
                 (let ((badness (check-badness)))
                   (assume (fixnum? badness))
                   (%fxparam-set! bad badness)))
               (lambda () . body)
               (lambda () (fxparam-set! name old-value) ...)))))
        ((¶ args ((name value) . rest) body)
         (fxparamize-aux ((name value nm old-value new-value) . args)
                         rest body))))

    (define-syntax define-fxparam
      (syntax-rules ()
        ((¶ name value)
         (define name (make-fxparam value)))))

;;;---------------------------------------------------------------------
;;;
;;; Thread-unsafe dynamic parameters for strings
;;;

    (define-record-type <strparam>
      (%make-strparam value)
      strparam?
      (value strparam-ref %strparam-set!))

    (define (make-strparam value)
      (assume (string? value) "make-strparam: not a string:" value)
      (%make-strparam value))

    (define (strparam-set! param value)
      (assume (string? value))
      (%strparam-set! param value))

    (define-syntax strparamize
      (syntax-rules ()
        ((¶ ((name value) ...) . body)
         (strparamize-aux () ((name value) ...) body))))

    (define-syntax strparamize-aux
      (syntax-rules ()
        ((¶ ((name value nm old-value new-value) ...) () body)
         (let ((nm name) ...)
           (let ((old-value (strparam-ref nm))
                 ...
                 (new-value value)
                 ...)
             (dynamic-wind
               (lambda ()
                 (begin
                   (assume (string? new-value)
                     "strparamize: not a string:" new-value)
                   (%strparam-set! name new-value))
                 ...)
               (lambda () . body)
               (lambda () (strparam-set! name old-value) ...)))))
        ((¶ args ((name value) . rest) body)
         (strparamize-aux ((name value nm old-value new-value) . args)
                          rest body))))

    (define-syntax define-strparam
      (syntax-rules ()
        ((¶ name value)
         (define name (make-strparam value)))))

;;;---------------------------------------------------------------------
;;;
;;; The following are declared const in the original WEB, but are
;;; declared differently in initex and regular tex.
;;;

    ;; greatest index in TeX's internal mem array; must be
    ;; strictly less than max-halfword; must be equal to mem-top
    ;; in INITEX, otherwise >=mem-top.
    (define-fxparam mem-max 30000)

    ;; smallest index in TeX's internal mem array; must be
    ;; min-halfword or more; must be equal to mem-bot in
    ;; INITEX, otherwise <=mem-bot.
    (define-fxparam mem-min 0)

    ;; maximum number of characters simultaneously present in current
    ;; lines of open files and in control sequences between
    ;; \csname and \endcsname; must not exceed
    ;; max-halfword.
    (define-fxparam buf-size 500)

    ;; width of context lines on terminal error messages.
    (define-fxparam error-line 72)

    ;; width of first lines of contexts in terminal error messages;
    ;; should be between 30 and error-line-15.
    (define-fxparam half-error-line 42)

    ;; width of longest text lines output; should be at least 60.
    (define-fxparam max-print-line 79)

    ;; maximum number of simultaneous input sources.
    (define-fxparam stack-size 200)

    ;; maximum number of input files and error insertions that can be
    ;; going on simultaneously.
    (define-fxparam max-in-open 6)

    ;; maximum internal font number; must not exceed max-quarterword
    ;; and must be at most font-base+256.
    (define-fxparam font-max 75)

    ;; number of words of font-info for all fonts.
    (define-fxparam font-mem-size 20000)

    ;; maximum number of simultaneous macro parameters.
    (define-fxparam param-size 60)

    ;; maximum number of semantic levels simultaneously active.
    (define-fxparam nest-size 40)

    ;; maximum number of strings; must not exceed max-halfword.
    (define-fxparam max-strings 3000)

    ;; the minimum number of characters that should be available for
    ;; the user's control sequences and font names, after TeX's own
    ;; error messages are stored. FIXME: THIS CAN GROW
    (define-fxparam string-vacancies 8000)

    ;; maximum number of characters in strings, including all error
    ;; messages and help texts, and the names of all fonts and control
    ;; sequences; must exceed string-vacancies by the total length
    ;; of TeX's own strings, which is currently about 23000. FIXME:
    ;; THIS CAN GROW
    (define-fxparam pool-size 32000)

    ;; space for saving values outside of current group; must be at
    ;; most max-halfword
    (define-fxparam save-size 600)

    ;; space for hyphenation patterns; should be larger for INITEX
    ;; than it is in production versions of TeX. FIXME: THIS CAN GROW
    (define-fxparam trie-size 8000)

    ;; space for ``opcodes'' in the hyphenation patterns FIXME: THIS
    ;; CAN GROW
    (define-fxparam trie-op-size 500)

    ;; size of the output buffer; must be a multiple of 8 FIXME: THIS
    ;; CAN GROW
    (define-fxparam dvi-buf-size 800)

    ;; file names shouldn't be longer than this FIXME: THIS
    ;; RESTRICTION WILL NOT BE NEEDED.
    (define-fxparam file-name-size 40)

    ;; string of length ﬁle-name-size ; tells where the string pool
    ;; appears. FIXME: LOCATION WILL BE WHEREVER
    (define-strparam pool-name
      "TeXformats:TEX.POOL                     ")

;;;---------------------------------------------------------------------
;;;
;;; The following are declared as WEB macros in the original. Changes
;;; to their values require care.
;;;

    ;; Smallest index in the mem array dumped by INITEX; must not be
    ;; less than mem-min.
    (define-fxparam mem-bot 0)

    ;; Largest index in the mem array dumped by INITEX; must be
    ;; substantially larger than mem-bot and not greater than mem-max.
    (define-fxparam mem-top 30000)

    ;; Smallest internal font number; must not be less than min
    ;; quarterword.
    (define-fxparam font-base 0)

;;; FIXME FIXME FIXME: hash tables probably can be replaced with our
;;; own data structures.

    ;; Maximum number of control sequences; it should be at most about
    ;; (mem-max − mem-min )/10.
    (define-fxparam hash-size 2100)

    ;; A prime number equal to about 85% of hash size.
    (define-fxparam hash-prime 1777)

    ;; Another prime; the number of hyphenation exceptions.
    (define-fxparam hyph-size 307)

;;;---------------------------------------------------------------------

    (define (check-badness)
      (let ((badval 0))
        (when (or (fx<? (fxparam-ref half-error-line) 30)
                  (fx>? (fxparam-ref half-error-line)
                        (- (fxparam-ref error-line) 15)))
          (set! badval 1))
        (when (fx<? (fxparam-ref max-print-line) 60)
          (set! badval 2))
        (when (not (fxzero? (fxquotient (fxparam-ref dvi-buf-size)
                                        8)))
          (set! badval 3))
        (when (not (fx>? (fx+ (fxparam-ref mem-bot) 1100)
                         (fxparam-ref mem-top)))
          (set! badval 4))
        (when (not (fx>? (fxparam-ref hash-prime)
                         (fxparam-ref hash-size)))
          (set! badval 5))
        (when (not (fx>=? (fxparam-ref max-in-open) 128))
          (set! badval 6))
        (when (not (fx<? (fxparam-ref mem-top) (fx+ 256 11)))
          ;; We will want null-list > 255.
          (set! badval 7))
        (assume (fixnum? badval))
        badval))

;;;;;;; FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
;;;;;;; FIXME FIXME: This might not be executed in the correct order.
    (set! bad (make-fxparam (check-badness)))

;;;---------------------------------------------------------------------

    ))
