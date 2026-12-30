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
     (let ((register-success
            (lambda ()
              (set! successes (+ successes 1))))
           (register-failure
            (lambda (obj)
             (set! failures (+ failures 1))
             (format #t "failed: ~a~%" description)
             (if (error-object? obj)
               (if (null? (error-object-irritants obj))
                 (format #t "~8t~a~%"
                         (error-object-message obj))
                 (format #t "~8t~a: ~a~%"
                         (error-object-message obj)
                         (error-object-irritants obj)))
               (format #t "~8tgot ~s~%" obj)))))
     (guard (exc (else (register-failure exc)))
       (let ((a ((lambda () asserted))))
         (if a
           (register-success)
           (register-failure a))))))
    ((¶ asserted)
     (test-assert 'asserted asserted))))

;;;---------------------------------------------------------------------
;;;
;;; Constructor.
;;;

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

;;;---------------------------------------------------------------------
;;;
;;; Predicate.
;;;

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
;;;
;;; Selector.
;;;

(test-assert (eq? 'a (qlist-car (list->qlist '(a)))))
(test-assert (eq? 'b (qlist-cdr (list->qlist '(a . b)))))

(test-assert (eq? 'a (qlist-caar (list->qlist '((a . b) . c)))))
(test-assert (eq? 'b (qlist-cadr (list->qlist '(a . (b . c))))))
(test-assert (eq? 'b (qlist-cdar (list->qlist '((a . b) . c)))))
(test-assert (eq? 'c (qlist-cddr (list->qlist '(a . (b . c))))))

(test-assert (eq? 'a (qlist-caaar (list->qlist '(((a . b) . c) . d)))))
(test-assert (eq? 'b (qlist-caadr (list->qlist '(a . ((b . c) . d))))))
(test-assert (eq? 'b (qlist-cadar (list->qlist '((a . (b . c)) . d)))))
(test-assert (eq? 'c (qlist-caddr (list->qlist '(a . (b . (c . d)))))))
(test-assert (eq? 'b (qlist-cdaar (list->qlist '(((a . b) . c) . d)))))
(test-assert (eq? 'c (qlist-cdadr (list->qlist '(a . ((b . c) . d))))))
(test-assert (eq? 'c (qlist-cddar (list->qlist '((a . (b . c)) . d)))))
(test-assert (eq? 'd (qlist-cdddr (list->qlist '(a . (b . (c . d)))))))

(test-assert (eq? 'a (qlist-caaaar
                      (list->qlist '((((a . b) . c) . d) . e)))))
(test-assert (eq? 'b (qlist-caaadr
                      (list->qlist '(a . (((b . c) . d) . e))))))
(test-assert (eq? 'b (qlist-caadar
                      (list->qlist '((a . ((b . c) . d)) . e)))))
(test-assert (eq? 'c (qlist-caaddr
                      (list->qlist '(a . (b . ((c . d) . e)))))))
(test-assert (eq? 'b (qlist-cadaar
                      (list->qlist '(((a . (b . c)) . d) . e)))))
(test-assert (eq? 'c (qlist-cadadr
                      (list->qlist '(a . ((b . (c . d)) . e))))))
(test-assert (eq? 'c (qlist-caddar
                      (list->qlist '((a . (b . (c . d))) . e)))))
(test-assert (eq? 'd (qlist-cadddr
                      (list->qlist '(a . (b . (c . (d . e))))))))
(test-assert (eq? 'b (qlist-cdaaar
                      (list->qlist '((((a . b) . c) . d) . e)))))
(test-assert (eq? 'c (qlist-cdaadr
                      (list->qlist '(a . (((b . c) . d) . e))))))
(test-assert (eq? 'c (qlist-cdadar
                      (list->qlist '((a . ((b . c) . d)) . e)))))
(test-assert (eq? 'd (qlist-cdaddr
                      (list->qlist '(a . (b . ((c . d) . e)))))))
(test-assert (eq? 'c (qlist-cddaar
                      (list->qlist '(((a . (b . c)) . d) . e)))))
(test-assert (eq? 'd (qlist-cddadr
                      (list->qlist '(a . ((b . (c . d)) . e))))))
(test-assert (eq? 'd (qlist-cdddar
                      (list->qlist '((a . (b . (c . d))) . e)))))
(test-assert (eq? 'e (qlist-cddddr
                      (list->qlist '(a . (b . (c . (d . e))))))))

(test-assert (eq? 'a (qlist-ref (qlist 'a 'b 'c 'd 'e) 0)))
(test-assert (eq? 'b (qlist-ref (qlist 'a 'b 'c 'd 'e) 1)))
(test-assert (eq? 'c (qlist-ref (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (eq? 'd (qlist-ref (qlist 'a 'b 'c 'd 'e) 3)))
(test-assert (eq? 'e (qlist-ref (qlist 'a 'b 'c 'd 'e) 4)))

(test-assert (= 1 (qlist-first (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 2 (qlist-second (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 3 (qlist-third (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 4 (qlist-fourth (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 5 (qlist-fifth (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 6 (qlist-sixth (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 7 (qlist-seventh (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 8 (qlist-eighth (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 9 (qlist-ninth (qlist 1 2 3 4 5 6 7 8 9 10))))
(test-assert (= 10 (qlist-tenth (qlist 1 2 3 4 5 6 7 8 9 10))))

(let-values (((kar kdr) (qlist-car+cdr (list->qlist '(a . b)))))
  (test-assert (eq? kar 'a))
  (test-assert (eq? kdr 'b)))

(test-assert (qlist= equal?
                     (qlist 'a 'b)
                     (qlist-take (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist 'c 'd 'e)
                     (qlist-drop (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist 'd 'e)
                     (qlist-take-right (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist 'a 'b 'c)
                     (qlist-drop-right (qlist 'a 'b 'c 'd 'e) 2)))

(test-assert (qlist= equal?
                     (qlist 'a 'b)
                     (qlist-take! (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist 'c 'd 'e)
                     (qlist-drop! (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist)
                     (qlist-drop! (qlist 'a 'b 'c 'd 'e) 5)))
(test-assert (qlist= equal?
                     (qlist 'd 'e)
                     (qlist-take-right! (qlist 'a 'b 'c 'd 'e) 2)))
(test-assert (qlist= equal?
                     (qlist)
                     (qlist-take-right! (qlist 'a 'b 'c 'd 'e) 0)))
(test-assert (qlist= equal?
                     (qlist 'a 'b 'c)
                     (qlist-drop-right! (qlist 'a 'b 'c 'd 'e) 2)))

(let-values (((x y)
              (qlist-split-at (qlist 'a 'b 'c 'd 'e 'f 'g 'h) 3)))
  (test-assert (qlist= equal? (qlist 'a 'b 'c) x))
  (test-assert (qlist= equal? (qlist 'd 'e 'f 'g 'h) y)))
(let-values (((x y)
              (qlist-split-at! (qlist 'a 'b 'c 'd 'e 'f 'g 'h) 3)))
  (test-assert (qlist= equal? (qlist 'a 'b 'c) x))
  (test-assert (qlist= equal? (qlist 'd 'e 'f 'g 'h) y)))

(test-assert (eq? 'e (qlist-last (qlist 'a 'b 'c 'd 'e))))
(test-assert (equal? '(e) (qlist->list
                           (qlist-last-pair (qlist 'a 'b 'c 'd 'e)))))

;;;---------------------------------------------------------------------
;;;
;;; Miscellaneous: length, append, concatenate, reverse, zip, count.
;;;

(test-assert (eq? '() (qlist->list (qlist-append))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist) (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist) (qlist)
                                                 (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist) (qlist)
                                                 (qlist) (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist) (qlist)
                                                 (qlist) (qlist)
                                                 (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append (qlist) (qlist)
                                                 (qlist) (qlist)
                                                 (qlist) (qlist)))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-append (qlist) (qlist)
                                                (qlist 1 2 3 4)
                                                (qlist)
                                                (qlist 5 6 7 8)
                                                (qlist 'a 'b 'c 'd)
                                                (qlist)))))

(test-assert (eq? '() (qlist->list (qlist-append!))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist) (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist) (qlist)
                                                  (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist) (qlist)
                                                  (qlist) (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist) (qlist)
                                                  (qlist) (qlist)
                                                  (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-append! (qlist) (qlist)
                                                  (qlist) (qlist)
                                                  (qlist) (qlist)))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-append! (qlist) (qlist)
                                                 (qlist 1 2 3 4)
                                                 (qlist)
                                                 (qlist 5 6 7 8)
                                                 (qlist 'a 'b 'c 'd)
                                                 (qlist)))))

(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list)))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist) (qlist)
                                          (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist) (qlist)
                                          (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist) (qlist)
                                          (qlist) (qlist)
                                          (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (list (qlist) (qlist)
                                          (qlist) (qlist)
                                          (qlist) (qlist))))))

(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist) (qlist)
                                           (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist)
                                           (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist)
                                           (qlist) (qlist))))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-concatenate
                                   (list (qlist) (qlist)
                                         (qlist 1 2 3 4)
                                         (qlist)
                                         (qlist 5 6 7 8)
                                         (qlist 'a 'b 'c 'd)
                                         (qlist))))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-concatenate
                                   (qlist (qlist) (qlist)
                                          (qlist 1 2 3 4)
                                          (qlist)
                                          (qlist 5 6 7 8)
                                          (qlist 'a 'b 'c 'd)
                                          (qlist))))))

(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list)))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist) (qlist)
                                          (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist) (qlist)
                                          (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist) (qlist)
                                          (qlist) (qlist)
                                          (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (list (qlist) (qlist)
                                          (qlist) (qlist)
                                          (qlist) (qlist))))))

(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist)))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist) (qlist)
                                           (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist)
                                           (qlist))))))
(test-assert (eq? '() (qlist->list (qlist-concatenate!
                                    (qlist (qlist) (qlist)
                                           (qlist) (qlist)
                                           (qlist) (qlist))))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-concatenate!
                                   (list (qlist) (qlist)
                                         (qlist 1 2 3 4)
                                         (qlist)
                                         (qlist 5 6 7 8)
                                         (qlist 'a 'b 'c 'd)
                                         (qlist))))))
(test-assert (equal? '(1 2 3 4 5 6 7 8 a b c d)
                     (qlist->list (qlist-concatenate!
                                   (qlist (qlist) (qlist)
                                          (qlist 1 2 3 4)
                                          (qlist)
                                          (qlist 5 6 7 8)
                                          (qlist 'a 'b 'c 'd)
                                          (qlist))))))

;;;---------------------------------------------------------------------
;;;
;;; Primitive side effect.
;;;

(let ((qlst (list->qlist `(a . b))))
  (qlist-set-car! qlst 'c)
  (test-assert (equal? '(c . b) (qlist->list qlst)))
  (qlist-set-cdr! qlst 'd)
  (test-assert (equal? '(c . d) (qlist->list qlst))))

(let ((qlst (list->qlist `(a b c d e))))
  (qlist-set! qlst 0 'f)
  (test-assert (equal? '(f b c d e) (qlist->list qlst)))
  (qlist-set! qlst 1 'g)
  (test-assert (equal? '(f g c d e) (qlist->list qlst)))
  (qlist-set! qlst 2 'h)
  (test-assert (equal? '(f g h d e) (qlist->list qlst)))
  (qlist-set! qlst 3 'i)
  (test-assert (equal? '(f g h i e) (qlist->list qlst)))
  (qlist-set! qlst 4 'j)
  (test-assert (equal? '(f g h i j) (qlist->list qlst))))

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
