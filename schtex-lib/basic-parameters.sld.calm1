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

(define-library (schtex-lib basic-parameters)

  (export mem_max
          mem_min
          buf_size
          error_line
          half_error_line
          max_print_line
          stack_size
          max_in_open
          font_max
          font_mem_size
          param_size
          nest_size
          max_strings
          string_vacancies
          pool_size
          save_size
          trie_size
          trie_op_size
          dvi_buf_size
          file_name_size
          pool_name)

  (import (scheme base)
          (srfi 143)
          (schtex-lib assume))

  (begin

;;;---------------------------------------------------------------------
;;;
;;; R⁷RS requires of a parameter made with (make-parameter ...) that
;;; it be settable by (parameterize ...), but not that you be able to
;;; do (parameter-object new-value). However, CHICKEN, Gauche,
;;; Sagittarius, Chibi, and Unsyntax all let you do that, and this is
;;; sufficient. (So does Gambit, and ports of this code to Gambit seem
;;; likely to be made.)
;;;
;;; In any case, an alternative implementation can always be made.
;;;
;;;---------------------------------------------------------------------

    (define-syntax fxparam
      (syntax-rules ()
        ((¶ name value)
         (define name (make-parameter
                       value
                       (lambda (v)
                         (assume (fixnum? v) "not a fixnum:" v)))))))

;;;---------------------------------------------------------------------
;;;
;;; The following are declared const in the original WEB, but are
;;; declared differently in initex and regular tex.
;;;

    ;; greatest index in \TeX's internal |mem| array; must be
    ;; strictly less than |max_halfword|; must be equal to |mem_top|
    ;; in \.{INITEX}, otherwise |>=mem_top|.
    (fxparam mem_max 30000)

    ;; smallest index in \TeX's internal |mem| array; must be
    ;; |min_halfword| or more; must be equal to |mem_bot| in
    ;; \.{INITEX}, otherwise |<=mem_bot|.
    (fxparam mem_min 0)

    ;; maximum number of characters simultaneously present in current
    ;; lines of open files and in control sequences between
    ;; \.{\\csname} and \.{\\endcsname}; must not exceed
    ;; |max_halfword|.
    (fxparam buf_size 500)

    ;; width of context lines on terminal error messages.
    (fxparam error_line 72)

    ;; width of first lines of contexts in terminal error messages;
    ;; should be between 30 and |error_line-15|.
    (fxparam half_error_line 42)

    ;; width of longest text lines output; should be at least 60.
    (fxparam max_print_line 79)

    ;; maximum number of simultaneous input sources.
    (fxparam stack_size 200)

    ;; maximum number of input files and error insertions that can be
    ;; going on simultaneously.
    (fxparam max_in_open 6)

    ;; maximum internal font number; must not exceed |max_quarterword|
    ;; and must be at most |font_base+256|.
    (fxparam font_max 75)

    ;; number of words of |font_info| for all fonts.
    (fxparam font_mem_size 20000)

    ;; maximum number of simultaneous macro parameters.
    (fxparam param_size 60)

    ;; maximum number of semantic levels simultaneously active.
    (fxparam nest_size 40)

    ;; maximum number of strings; must not exceed |max_halfword|.
    (fxparam max_strings 3000)

    ;; the minimum number of characters that should be available for
    ;; the user's control sequences and font names, after \TeX's own
    ;; error messages are stored. FIXME: THIS CAN GROW
    (fxparam string_vacancies 8000)

    ;; maximum number of characters in strings, including all error
    ;; messages and help texts, and the names of all fonts and control
    ;; sequences; must exceed |string_vacancies| by the total length
    ;; of \TeX's own strings, which is currently about 23000. FIXME:
    ;; THIS CAN GROW
    (fxparam pool_size 32000)

    ;; space for saving values outside of current group; must be at
    ;; most |max_halfword|
    (fxparam save_size 600)

    ;; space for hyphenation patterns; should be larger for INITEX
    ;; than it is in production versions of \TeX. FIXME: THIS CAN GROW
    (fxparam trie_size 8000)

    ;; space for ``opcodes'' in the hyphenation patterns FIXME: THIS
    ;; CAN GROW
    (fxparam trie_op_size 500)

    ;; size of the output buffer; must be a multiple of 8 FIXME: THIS
    ;; CAN GROW
    (fxparam dvi_buf_size 800)

    ;; file names shouldn't be longer than this FIXME: THIS
    ;; RESTRICTION WILL NOT BE NEEDED.
    (fxparam file_name_size 40)

    ;; string of length ﬁle_name_size ; tells where the string pool
    ;; appears. FIXME: LOCATION WILL BE WHEREVER
    (define pool_name
      (make-parameter
       "TeXformats:TEX.POOL                     "))

;;;---------------------------------------------------------------------
;;;
;;; The following are declared as WEB macros in the original. Changes
;;; to their values require care.
;;;

    ;; Smallest index in the mem array dumped by INITEX; must not be
    ;; less than mem_min.
    (fxparam mem_bot 0)

    ;; Largest index in the mem array dumped by INITEX; must be
    ;; substantially larger than mem_bot and not greater than mem_max.
    (fxparam mem_top 30000)

    ;; Smallest internal font number; must not be less than min
    ;; quarterword.
    (fxparam font_base 0)

;;; FIXME FIXME FIXME: hash tables probably can be replaced with our
;;; own data structures.

    ;; Maximum number of control sequences; it should be at most about
    ;; (mem_max − mem_min )/10.
    (fxparam hash_size 2100)

    ;; A prime number equal to about 85% of hash size.
    (fxparam hash_prime 1777)

    ;; Another prime; the number of hyphenation exceptions.
    (fxparam hyph_size 307)

;;;---------------------------------------------------------------------

    ))
