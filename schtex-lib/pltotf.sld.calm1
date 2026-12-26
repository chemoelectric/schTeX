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

(define-library (schtex-lib pltotf)

  (export get-line xord);;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  (import (scheme base)
          (schtex-lib fixnum)
          (schtex-lib box)
          (schtex-lib assume)
          (schtex-lib uc-string)
          (schtex-lib combinators))

  (begin

    (define invalid-code #o177)

    (define xord
      ;;
      ;; (xord ch)
      ;;
      ;; Return the internal code corresponding to a code point. The
      ;; internal code will be some ASCII character. The input ch may
      ;; be either a char or an integer. The return value will be a
      ;; fixnum between 0 and #o177.
      ;;
      (let* ((arr (make-bytevector 128 invalid-code))
             (arrset! (lambda (left right)
                        (let ((lft (char->integer left))
                              (rgt (char->integer right)))
                          (bytevector-u8-set! arr lft rgt)))))
        (arrset! #\space #\space)
        (arrset! #\! #\!)
        (arrset! #\" #\")
        (arrset! #\# #\#)
        (arrset! #\$ #\$)
        (arrset! #\% #\%)
        (arrset! #\& #\&)
        (arrset! #\' #\')
        (arrset! #\( #\()
        (arrset! #\) #\))
        (arrset! #\* #\*)
        (arrset! #\+ #\+)
        (arrset! #\, #\,)
        (arrset! #\- #\-)
        (arrset! #\. #\.)
        (arrset! #\/ #\/)
        (arrset! #\0 #\0)
        (arrset! #\1 #\1)
        (arrset! #\2 #\2)
        (arrset! #\3 #\3)
        (arrset! #\4 #\4)
        (arrset! #\5 #\5)
        (arrset! #\6 #\6)
        (arrset! #\7 #\7)
        (arrset! #\8 #\8)
        (arrset! #\9 #\9)
        (arrset! #\: #\:)
        (arrset! #\; #\;)
        (arrset! #\< #\<)
        (arrset! #\= #\=)
        (arrset! #\> #\>)
        (arrset! #\? #\?)
        (arrset! #\@ #\@)
        (arrset! #\A #\A)
        (arrset! #\B #\B)
        (arrset! #\C #\C)
        (arrset! #\D #\D)
        (arrset! #\E #\E)
        (arrset! #\F #\F)
        (arrset! #\G #\G)
        (arrset! #\H #\H)
        (arrset! #\I #\I)
        (arrset! #\J #\J)
        (arrset! #\K #\K)
        (arrset! #\L #\L)
        (arrset! #\M #\M)
        (arrset! #\N #\N)
        (arrset! #\O #\O)
        (arrset! #\P #\P)
        (arrset! #\Q #\Q)
        (arrset! #\R #\R)
        (arrset! #\S #\S)
        (arrset! #\T #\T)
        (arrset! #\U #\U)
        (arrset! #\V #\V)
        (arrset! #\W #\W)
        (arrset! #\X #\X)
        (arrset! #\Y #\Y)
        (arrset! #\Z #\Z)
        (arrset! #\[ #\[)
        (arrset! #\\ #\\)
        (arrset! #\] #\])
        (arrset! #\^ #\^)
        (arrset! #\_ #\_)
        (arrset! #\` #\`)
        (arrset! #\a #\a)
        (arrset! #\b #\b)
        (arrset! #\c #\c)
        (arrset! #\d #\d)
        (arrset! #\e #\e)
        (arrset! #\f #\f)
        (arrset! #\g #\g)
        (arrset! #\h #\h)
        (arrset! #\i #\i)
        (arrset! #\j #\j)
        (arrset! #\k #\k)
        (arrset! #\l #\l)
        (arrset! #\m #\m)
        (arrset! #\n #\n)
        (arrset! #\o #\o)
        (arrset! #\p #\p)
        (arrset! #\q #\q)
        (arrset! #\r #\r)
        (arrset! #\s #\s)
        (arrset! #\t #\t)
        (arrset! #\u #\u)
        (arrset! #\v #\v)
        (arrset! #\w #\w)
        (arrset! #\x #\x)
        (arrset! #\y #\y)
        (arrset! #\z #\z)
        (arrset! #\{ #\{)
        (arrset! #\| #\|)
        (arrset! #\} #\})
        (arrset! #\~ #\~)
        (lambda (ch)
          (let ((i ch)
                (result invalid-code))
            (bind*
              (do-if ((char? ch) (((σ~>* ch) char->integer) =: i))
                     ((exact-integer? ch) (values)))
              (do-if ((<= 0 i 127)
                      (((σ~>* arr i) bytevector-u8-ref) =: result))
                     ((negative? i) (values))
                     ((<= 128 i) (values))))
            result))))

    (define line (box 0)) ;;;;;;;;; FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME FIXME
    (define good-indent (box 0))
    (define indent (box 0))
    (define level (box 0))

    (define (get-line port)
      ;;
      ;; Return a normalized Unicode line with trailing whitespace
      ;; trimmed. Or else return an eof object.
      ;;
      (let ((result #f))
        (bind*
          ((values (read-line)) => str)
          (((σ~>* str) eof-object?) => eof?)
          (do-if
            (eof? ((values str) =: result))
            ((not eof?)
             (((σ~>* str)
               string->uc-string
               uc-string-normalize-nfc
               uc-string-trim-right) =: result))))
        result))

 ))
