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

(define-library (schtex-lib basics)

  (export make-global-constant
          global-constant?
          global-constant-ref
          global-constant-set!
          mem_max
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

  (import (scheme base))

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

    ;; greatest index in \TeX's internal |mem| array; must be
    ;; strictly less than |max_halfword|; must be equal to |mem_top|
    ;; in \.{INITEX}, otherwise |>=mem_top|.
    (define mem_max (make-parameter 30000))

    ;; smallest index in \TeX's internal |mem| array; must be
    ;; |min_halfword| or more; must be equal to |mem_bot| in
    ;; \.{INITEX}, otherwise |<=mem_bot|.
    (define mem_min (make-parameter 0))

    ;; maximum number of characters simultaneously present in current
    ;; lines of open files and in control sequences between
    ;; \.{\\csname} and \.{\\endcsname}; must not exceed
    ;; |max_halfword|.
    (define buf_size (make-parameter 500))

    ;; width of context lines on terminal error messages.
    (define error_line (make-parameter 72))

    ;; width of first lines of contexts in terminal error messages;
    ;; should be between 30 and |error_line-15|.
    (define half_error_line (make-parameter 42))

    ;; width of longest text lines output; should be at least 60.
    (define max_print_line (make-parameter 79))

    ;; maximum number of simultaneous input sources.
    (define stack_size (make-parameter 200))

    ;; maximum number of input files and error insertions that can be
    ;; going on simultaneously.
    (define max_in_open (make-parameter 6))

    ;; maximum internal font number; must not exceed |max_quarterword|
    ;; and must be at most |font_base+256|.
    (define font_max (make-parameter 75))

    ;; number of words of |font_info| for all fonts.
    (define font_mem_size (make-parameter 20000))

    ;; maximum number of simultaneous macro parameters.
    (define param_size (make-parameter 60))

    ;; maximum number of semantic levels simultaneously active.
    (define nest_size (make-parameter 40))

    ;; maximum number of strings; must not exceed |max_halfword|.
    (define max_strings (make-parameter 3000))

    ;; the minimum number of characters that should be available for
    ;; the user's control sequences and font names, after \TeX's own
    ;; error messages are stored. FIXME: THIS CAN GROW
    (define string_vacancies (make-parameter 8000))

    ;; maximum number of characters in strings, including all error
    ;; messages and help texts, and the names of all fonts and control
    ;; sequences; must exceed |string_vacancies| by the total length
    ;; of \TeX's own strings, which is currently about 23000. FIXME:
    ;; THIS CAN GROW
    (define pool_size (make-parameter 32000))

    ;; space for saving values outside of current group; must be at
    ;; most |max_halfword|
    (define save_size (make-parameter 600))

    ;; space for hyphenation patterns; should be larger for INITEX
    ;; than it is in production versions of \TeX. FIXME: THIS CAN GROW
    (define trie_size (make-parameter 8000))

    ;; space for ``opcodes'' in the hyphenation patterns FIXME: THIS
    ;; CAN GROW
    (define trie_op_size (make-parameter 500))

    ;; size of the output buffer; must be a multiple of 8 FIXME: THIS
    ;; CAN GROW
    (define dvi_buf_size (make-parameter 800))

    ;; file names shouldn't be longer than this FIXME: THIS
    ;; RESTRICTION WILL NOT BE NEEDED.
    (define file_name_size (make-parameter 40))

    ;; string of length ﬁle_name_size ; tells where the string pool
    ;; appears. FIXME: LOCATION WILL BE WHEREVER
    (define pool_name
      (make-parameter
       "TeXformats:TEX.POOL                     "))

;;;---------------------------------------------------------------------

    ))
