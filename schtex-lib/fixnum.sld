;; Copyright (C) 2026  Barry Schwartz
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

(define-library (schtex-lib fixnum)

  ;;
  ;; SRFI-143
  ;;

  (export fx-width fx-greatest fx-least
          fixnum? fx=? fx<? fx<=? fx>? fx>=?
          fxzero? fxpositive? fxnegative? fxodd? fxeven?
          fxmax fxmin
          fx+ fx- fxneg fx* fxquotient
          fxremainder fxabs fxsquare fxsqrt
          fxnot fxand fxior fxxor fxarithmetic-shift
          fxarithmetic-shift-left fxarithmetic-shift-right
          fxbit-count fxlength fxif fxbit-set?
          fxcopy-bit fxfirst-set-bit
          fxbit-field fxbit-field-rotate fxbit-field-reverse
          fx+/carry fx-/carry fx*/carry)

  (import (scheme base))

  (cond-expand
    ((library (scheme fixnum)) (import (scheme fixnum)))
    ((library (srfi 143)) (import (srfi 143)))
    ((library (srfi :143)) (import (srfi :143)))
;;;;;    (expand-unsyntax
;;;;;     (begin
;;;;;       (define fixnum? '#("@fixnum?@"))
;;;;;
;;;;;       (define fx-width '#("@fx-width@"))
;;;;;       (define fx-greatest '#("@fx-greatest@"))
;;;;;       (define fx-least '#("@fx-least@"))
;;;;;
;;;;;       (define (fx=? . i*) '#("@fx=?@"))
;;;;;       (define (fx<? . i*) '#("@fx<?@"))
;;;;;       (define (fx<=? . i*) '#("@fx<=?@"))
;;;;;       (define (fx>? . i*) '#("@fx>?@"))
;;;;;       (define (fx>=? . i*) '#("@fx>=?@"))
;;;;;       (define (fxzero? i) '#("@fxzero?@"))
;;;;;       (define (fxnegative? i) '#("@fxnegative?@"))
;;;;;       (define (fxpositive? i) '#("@fxpositive?@"))
;;;;;       (define (fxodd? i) '#("@fxodd?@"))
;;;;;       (define (fxeven? i) '#("@fxeven?@"))
;;;;;       (define (fxmax i . j*) '#("@fxmax@"))
;;;;;       (define (fxmin i . j*) '#("@fxmin@"))
;;;;;
;;;;;       (define (fx+ i j) '#("@fx+@"))
;;;;;       (define (fx- i j) '#("@fx-@"))
;;;;;       (define (fxneg i) '#("@fxneg@"))
;;;;;       (define (fx* i j) '#("@fx*@"))
;;;;;       (define (fxquotient i j) '#("@fxquotient@"))
;;;;;       (define (fxremainder i j) '#("@fxremainder@"))
;;;;;       (define (fxabs i) '#("@fxabs@"))
;;;;;       (define (fxsquare i) '#("@fxsquare@"))
;;;;;       (define (fxsqrt i) '#("@fxsqrt@"))
;;;;;
;;;;;       (define (fxnot i) '#("@fxnot@"))
;;;;;       (define (fxand . i*) '#("@fxand@"))
;;;;;       (define (fxior . i*) '#("@fxior@"))
;;;;;       (define (fxxor . i*) '#("@fxxor@"))
;;;;;
;;;;;       (define (fxarithmetic-shift i c)
;;;;;         '#("@fxarithmetic-shift@"))
;;;;;       (define (fxarithmetic-shift-left i c)
;;;;;         '#("@fxarithmetic-shift-left@"))
;;;;;       (define (fxarithmetic-shift-right i c)
;;;;;         '#("@fxarithmetic-shift-right@"))
;;;;;
;;;;;       (define (fxbit-count i) '#("@fxbit-count@"))
;;;;;       (define (fxlength i) '#("@fxlength@"))
;;;;;       (define (fxif mask i j) '#("@fxif@"))
;;;;;       (define (fxbit-set? index i) '#("@fxbit-set?@"))
;;;;;       (define (fxcopy-bit index i boolean) '#("@fxcopy-bit@"))
;;;;;       (define (fxfirst-set-bit i) '#("@fxfirst-set-bit@"))
;;;;;
;;;;;       (define (fxbit-field i start end)
;;;;;         '#("@fxbit-field@"))
;;;;;       (define (fxbit-field-rotate i count start end)
;;;;;         '#("@fxbit-field-rotate@"))
;;;;;       (define (fxbit-field-reverse i start end)
;;;;;         '#("@fxbit-field-reverse@"))
;;;;;
;;;;;       (define (fx+/carry i j k) '#("@fx+/carry@"))
;;;;;       (define (fx-/carry i j k) '#("@fx-/carry@"))
;;;;;       (define (fx*/carry i j k) '#("@fx*/carry@"))
;;;;;       ))
    (unsyntax-chicken
     ;;
     ;; Support for expand-unsyntax targeting CHICKEN.
     ;;
     )
    (unsyntax-gambit
     ;;
     ;; Support for expand-unsyntax here.
     ;;
     )))
