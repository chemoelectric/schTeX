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

(define-library (schtex-lib bytevector)

  (export
   ;;
   ;; (endian) will be our notation for preferred endianness. This
   ;; notation is especially useful, given that the last time I tried
   ;; to use the Gauche (scheme bytevector) library the ...-native-...
   ;; procedures were not working as I expected.
   ;;
   endian)

  (export endianness native-endianness

          bytevector? make-bytevector bytevector-length
          bytevector=? r6rs:bytevector-copy! bytevector-copy

          bytevector-u8-ref bytevector-s8-ref
          bytevector-u8-set! bytevector-s8-set!
          bytevector->u8-list u8-list->bytevector

          bytevector-uint-ref bytevector-sint-ref
          bytevector-uint-set! bytevector-sint-set!
          bytevector->uint-list bytevector->sint-list
          uint-list->bytevector sint-list->bytevector

          bytevector-u16-ref bytevector-s16-ref
          bytevector-u16-native-ref bytevector-s16-native-ref
          bytevector-u16-set! bytevector-s16-set!
          bytevector-u16-native-set! bytevector-s16-native-set!

          bytevector-u32-ref bytevector-s32-ref
          bytevector-u32-native-ref bytevector-s32-native-ref
          bytevector-u32-set! bytevector-s32-set!
          bytevector-u32-native-set! bytevector-s32-native-set!

          bytevector-u64-ref bytevector-s64-ref
          bytevector-u64-native-ref bytevector-s64-native-ref
          bytevector-u64-set! bytevector-s64-set!
          bytevector-u64-native-set! bytevector-s64-native-set!

          bytevector-ieee-single-native-ref
          bytevector-ieee-single-ref
          bytevector-ieee-double-native-ref
          bytevector-ieee-double-ref
          bytevector-ieee-single-native-set!
          bytevector-ieee-single-set!
          bytevector-ieee-double-native-set!
          bytevector-ieee-double-set!

          string->utf8 string->utf16 string->utf32
          utf8->string utf16->string utf32->string)

  (import (scheme base))
  (cond-expand
    ((library (scheme bytevector))
     (import (rename (scheme bytevector)
                     (bytevector-copy! r6rs:bytevector-copy!))))
    ((library (rnrs bytevectors))
     (import (rename (rnrs bytevectors)
                     (bytevector-copy! r6rs:bytevector-copy!))))
    (chicken (import (r6rs bytevectors)))
    (gambit
     ;; You can get the (r6rs bytevectors) implementation from Snow.
     ;; For instance:
     ;;
     ;;   snow-chibi install --implementations=gambit r6rs.bytevectors
     ;;
     (import (rename (r6rs bytevectors)
                     (bytevector-copy! r6rs:bytevector-copy!)))))

  (begin

    ;;
    ;; Set (endian) to a preferred endianness.
    ;;
    (cond-expand
      ((or little-endian x86_64 x86-64)
       (define-syntax endian
         (syntax-rules () ((endian) 'little))))
      (big-endian
       (define-syntax endian
         (syntax-rules () ((endian) 'big))))
      (else
       (define-syntax endian
         (syntax-rules () ((endian) (native-endianness))))))

    ))
