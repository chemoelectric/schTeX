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

(define-library (schtex-lib division)

  ;;
  ;; SRFI-141 (scheme division)
  ;;

  (export floor/ floor-quotient floor-remainder
          ceiling/ ceiling-quotient ceiling-remainder
          truncate/ truncate-quotient truncate-remainder
          round/ round-quotient round-remainder
          euclidean/ euclidean-quotient euclidean-remainder
          balanced/ balanced-quotient balanced-remainder)

  (import (scheme base))
  (cond-expand
    ((library (scheme division))
     (import (except (scheme division)
                     floor/ floor-quotient floor-remainder
                     truncate/ truncate-quotient truncate-remainder)))
    ((library (srfi 141))
     (import (except (srfi 141)
                     floor/ floor-quotient floor-remainder
                     truncate/ truncate-quotient truncate-remainder)))
    ((library (srfi :141 integer-division))
     (import (except (srfi :141 integer-division)
                     floor/ floor-quotient floor-remainder
                     truncate/ truncate-quotient truncate-remainder)))
    ((library (srfi :141))
     (import (except (srfi :141)
                     floor/ floor-quotient floor-remainder
                     truncate/ truncate-quotient truncate-remainder)))
    (else
     (begin

       (define (ceiling/ n d)
         (let-values (((q r) (floor/ (- n) d)))
           (values (- q) (- r))))

       (define (ceiling-quotient n d)
         (let-values (((q _) (ceiling/ n d)))
           q))

       (define (ceiling-remainder n d)
         (let-values (((_ r) (ceiling/ n d)))
           r))

       (define (round/ n d)
         (let-values (((q r) (floor/ n d)))
           (let ((abs-2r (* 2 (abs r)))
                 (abs-d (abs d)))
             (cond ((or (< abs-2r abs-d)
                        (and (= abs-2r abs-d)
                             (even? q)))
                    (values q r))
                   ((negative? d)
                    (values (- q 1) (+ r d)))
                   (else
                    (values (+ q 1) (- r d)))))))

       (define (round-quotient n d)
         (let-values (((q _) (round/ n d)))
           q))

       (define (round-remainder n d)
         (let-values (((_ r) (round/ n d)))
           r))

       (define (euclidean/ n d)
         (let-values (((q r) (truncate/ n d)))
           (cond
             ((not (negative? r))
              (values q r))
             ((positive? d)
              (values (- q 1) (+ r d)))
             (else
              (values (+ q 1) (- r d))))))

       (define (euclidean-quotient n d)
         (let-values (((q _) (euclidean/ n d)))
           q))

       (define (euclidean-remainder n d)
         (let-values (((_ r) (euclidean/ n d)))
           r))

       (define (balanced/ n d)
         (let-values (((q r) (euclidean/ n d)))
           (cond
             ((< (+ r r) (abs d))
              (values q r))
             ((positive? d)
              (values (+ q 1) (- r d)))
             (else
              (values (- q 1) (+ r d))))))
       
       (define (balanced-quotient n d)
         (let-values (((q _) (balanced/ n d)))
           q))

       (define (balanced-remainder n d)
         (let-values (((_ r) (balanced/ n d)))
           r))

       ))))

