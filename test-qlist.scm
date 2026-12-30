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

;;;---------------------------------------------------------------------

(import (scheme base)
        (schtex-lib qlist)
        (schtex-lib format))
(cond-expand
  ((library (scheme process-context))
   (import (scheme process-context)))
  (else))

(define successes 0)
(define failures 0)

(define-syntax test-assert
  (syntax-rules ()
    ((¶ description asserted)
     (let ((a ((lambda () asserted))))
       (if a
         (set! successes (+ successes 1))
         (begin
           (set! failures (+ failures 1))
           (format #t "failed: ~a~%" description)))))
    ((¶ asserted)
     (test-assert 'asserted asserted))))

;;;---------------------------------------------------------------------

(test-assert (zero? (qlist-length (qlist))))
(test-assert (qlist-null? (qlist)))
(test-assert (equal? '() (qlist->list (qlist))))
(test-assert (equal? '() (qlist->list-copy (qlist))))

(test-assert (= 5 (qlist-length (qlist 1 2 3 4 5))))
(test-assert (not (qlist-null? (qlist 1 2 3 4 5))))
(test-assert (equal? '(1 2 3 4 5) (qlist->list (qlist 1 2 3 4 5))))
(test-assert (equal? '(1 2 3 4 5) (qlist->list-copy (qlist 1 2 3 4 5))))

(let* ((lst (list 1 2 3 4 5))
       (qlst (list->qlist lst)))
  (test-assert (eq? lst (qlist->list qlst)))
  (test-assert (not (eq? lst (qlist->list-copy qlst))))
  (test-assert (equal? lst (qlist->list qlst)))
  (test-assert (equal? lst (qlist->list-copy qlst))))

(let* ((lst (list 1 2 3 4 5))
       (qlst (list-copy->qlist lst)))
  (test-assert (not (eq? lst (qlist->list qlst))))
  (test-assert (not (eq? lst (qlist->list-copy qlst))))
  (test-assert (equal? lst (qlist->list qlst)))
  (test-assert (equal? lst (qlist->list-copy qlst))))

(test-assert (eq? '() (qlist->list (make-qlist 0))))
(test-assert (equal? '(6 6 6 6 6) (qlist->list (make-qlist 5 6))))
(test-assert (= 5 (qlist-length (make-qlist 5))))

(let* ((q (qlist))
       (r (qlist-cons! 'a 'b 'c q))
       (s (qlist-cons! 1 2 3 q)))
  (test-assert (equal? '(1 2 3 a b c) (qlist->list q)))
  (test-assert (equal? '(1 2 3 a b c) (qlist->list r)))
  (test-assert (equal? '(1 2 3 a b c) (qlist->list s))))

(let* ((q (qlist))
       (r (qlist-cons 'a 'b 'c q))
       (s (qlist-cons 1 2 3 q))
       (t (qlist-cons 1 2 3 r)))
  (test-assert (equal? '() (qlist->list q)))
  (test-assert (equal? '(a b c) (qlist->list r)))
  (test-assert (equal? '(1 2 3) (qlist->list s)))
  (test-assert (equal? '(1 2 3 a b c) (qlist->list t))))

(let* ((q (qlist))
       (r (qlist-xcons! q 'c))
       (s (qlist-xcons! q 3)))
  (test-assert (equal? '(3 c) (qlist->list q)))
  (test-assert (equal? '(3 c) (qlist->list r)))
  (test-assert (equal? '(3 c) (qlist->list s))))

(let* ((q (qlist))
       (r (qlist-xcons q 'c))
       (s (qlist-xcons q 3))
       (t (qlist-xcons r 3)))
  (test-assert (equal? '() (qlist->list q)))
  (test-assert (equal? '(c) (qlist->list r)))
  (test-assert (equal? '(3) (qlist->list s)))
  (test-assert (equal? '(3 c) (qlist->list t))))

(test-assert (equal? '(0 1 2 3)
                     (qlist->list (qlist-tabulate 4 values))))

(let* ((q (qlist 1 2 3 4 5))
       (r (qlist-copy q)))
  (test-assert (not (eq? (qlist->list q) (qlist->list r))))
  (test-assert (equal? (qlist->list q) (qlist->list r)))
  (test-assert (equal? '(1 2 3 4 5) (qlist->list q)))
  (test-assert (equal? '(1 2 3 4 5) (qlist->list r))))

(test-assert (equal? '(0 1 2 3 4) (qlist->list (qlist-iota 5))))
(test-assert (equal? '(2 3 4 5 6) (qlist->list (qlist-iota 5 2))))
(test-assert (equal? '(-1 -2 -3 -4 -5)
                     (qlist->list (qlist-iota 5 -1 -1))))

(test-assert (proper-qlist? (qlist)))
(test-assert (not (dotted-qlist? (qlist))))
(test-assert (proper-qlist? (qlist 1 2 3 4 5)))
(test-assert (not (dotted-qlist? (qlist 1 2 3 4 5))))

(test-assert (not (proper-qlist? (list->qlist 5))))
(test-assert (dotted-qlist? (list->qlist 5)))
(test-assert (not (proper-qlist? (list->qlist '(1 2 3 4 . 5)))))
(test-assert (dotted-qlist? (list->qlist '(1 2 3 4 . 5))))

(test-assert (qlist-null? (qlist)))
(test-assert (not (qlist-null? (qlist 1 2 3 4 5))))
(test-assert (null-qlist? (qlist)))
(test-assert (not (null-qlist? (qlist 1 2 3 4 5))))
(test-assert (not (qlist-pair? (qlist))))
(test-assert (qlist-pair? (qlist 1 2 3 4 5)))
(test-assert (qlist-not-pair? (qlist)))
(test-assert (not (qlist-not-pair? (qlist 1 2 3 4 5))))

(test-assert (qlist= eq?))
(test-assert (qlist= eq? (qlist 'a)))
(test-assert (qlist= = (qlist 1 2 3) (qlist 1 2 3) (qlist 1 2 3)))
(test-assert (not (qlist= = (qlist 1 2 3) (qlist 1 2 3) (qlist 1 2))))
(test-assert (not (qlist= = (qlist 1 2 3) (qlist 1 2.1 3))))

;;;---------------------------------------------------------------------

(format #t "~5@a success~%\
            ~5@a failure~%"
        successes failures)

(cond-expand
  ((library (scheme process-context))
   (exit (zero? failures)))
  (else
   (unless (zero? failures)
     (raise 'test-failed))))

;;;---------------------------------------------------------------------
