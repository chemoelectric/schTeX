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

(define-library (schtex-lib combinators)

  (export λ
          thrush λ~> lambda~>
          thrush+ ~>
          thrush* ~>*
          thrush-and λand~> lambda-and~>
          thrush+-and and~>
          thrush*-and and~>*

          thrush-syntax λσ~>
          thrush+-syntax σ~>
          thrush*-syntax σ~>*

          join wind-pre wind-post wind
          join* wind-pre* wind-post* wind*

          cps uncps
          λcps~> lambda-cps~>
          cps~>*

          define-cps-syntax define-cpsσ
          define-uncps-syntax define-uncpsσ
          cps-syntax cpsσ
          uncps-syntax uncpsσ
          lambda-cps-syntax~> λcpsσ~>
          cps-syntax~>* cpsσ~>*

          expand-thrush*-syntax expandσ~>*
          expand-cps-syntax~>* expand-cpsσ~>*
          bind*

          lambda-if λif

          alternatives cps-alternatives

          !from !fxfrom !list !iset !read
          $fxfrom)

  (import (scheme base)
          (only (srfi 1)
                car+cdr cons* every iota list-index null-list?)
          (srfi 143)
          (only (srfi 158) gappend)
          (schtex-lib assume) ;; SRFI-145
          (schtex-lib iset)   ;; SRFI-217
          (schtex-lib continuation-capture)
          (schtex-lib random-fixnum))
  
  (begin

;;;---------------------------------------------------------------------

    (define random-fixnum (make-random-fixnum))
    (define random-integer (make-random-integer random-fixnum))
    (define vector-shuffle! (make-vector-shuffle! random-integer))

    (define-syntax unspecified-value
      (syntax-rules ()
        ((unspecified-value)
         (if #f #f))))

;;;---------------------------------------------------------------------

    (define-syntax λ
      ;;
      ;; As long as one is using Greek letters and Racket idioms, it
      ;; seems convenient to include the Greek letter lambda as a
      ;; synonym.
      ;;
      (syntax-rules ()
        ((λ args . body)
         (lambda args . body))))
    
;;;---------------------------------------------------------------------

    (define (thrush-maker custom)
      ;;
      ;; Creates ‘point-free’ combinators known to Racket programmers.
      ;;
      ;; It is hoped this implementation is reëntrant.
      ;;
      (lambda (proc . proc*)
        (lambda val*
          (define (loop proc* val*)
            (if (null-list? proc*)
              (apply values val*)
              (let-values (((proc proc*) (car+cdr proc*)))
                (custom loop proc proc* val*))))
          (custom loop proc proc* val*))))

    (define thrush
      ;;
      ;; A ‘point-free’ combinator known to Racket programmers.
      ;;
      ;; (thrush f g h) returns a procedure whose data flow is
      ;; input-values => f => g => h => output-values
      ;;
      ;; One may wish to use this along with SRFI-26 (pipchix
      ;; general-purpose cut).
      ;;
      (thrush-maker
       (lambda (loop proc proc* val*)
         (let-values ((val* (apply proc val*)))
           (loop proc* val*)))))

    (define λ~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush)

    (define lambda~>
      ;;
      ;; A synonym without Greek script.
      ;;
      thrush)

    (define thrush+
      ;;
      ;; A combinator known to Racket programmers. It is also a
      ;; generalization of the CHICKEN Scheme ‘clojurian’ combinators.
      ;;
      ;; One may wish to use this along with SRFI-26 (cut and cute).
      ;;
      (lambda (val . proc*)
        (if (pair? proc*)
          ((apply thrush proc*) val)
          val)))

    (define ~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush+)

    (define thrush*
      ;;
      ;; Another Racket combinator. One can write
      ;;
      ;;   ((thrush* 1 2 3) proc1 proc2 proc3)
      ;;
      ;; instead of
      ;;
      ;;   ((thrush proc1 proc2 proc3) 1 2 3)
      ;;
      ;; or
      ;;
      (lambda val*
        (lambda proc*
          (call-with-values
              (lambda () (apply values val*))
            (apply thrush proc*)))))

    (define ~>*
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush*)

    (define thrush-and
      ;;
      ;; Short-circuiting thrush. Stops and returns #f as soon as any
      ;; procedure returns the single value #f.
      ;;
      (let ((short-circuit? (lambda (val*)
                              (and (pair? val*)
                                   (null? (cdr val*))
                                   (not (car val*))))))
        (thrush-maker
         (lambda (loop proc proc* val*)
           (and (not (short-circuit? val*))
                (let-values ((val* (apply proc val*)))
                  (loop proc* val*)))))))

    (define λand~>
      ;;
      ;; Racket’s synonym.
      ;;
      thrush-and)

    (define lambda-and~>
      ;;
      ;; A synonym without Greek script.
      ;;
      thrush-and)

    (define thrush+-and
      ;;
      ;; Short-circuiting thrush+
      ;;
      (lambda (val . proc*)
        (if (pair? proc*)
          ((apply thrush-and proc*) val)
          val)))

    (define and~>
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush+-and)

    (define thrush*-and
      ;;
      ;; Short-circuiting thrush*
      ;;
      (lambda val*
        (lambda proc*
          (call-with-values
              (lambda () (apply values val*))
            (apply thrush-and proc*)))))

    (define and~>*
      ;;
      ;; A synonym known to Racket programmers.
      ;;
      thrush*-and)

;;;-------------------------------------------------------------------

    (define-syntax thrush-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush’ combinator:
      ;;
      ;;   (let-syntax ((macro (thrush-syntax f1 f2 f3 ...)))
      ;;     (macro val1 val2 val3 ...))
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ . val*) (thrush-syntax-aux f* val*))))))

    (define-syntax λσ~>
      ;;
      ;; A synonym for thrush-syntax
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ . val*) (thrush-syntax-aux f* val*))))))

    (define-syntax thrush-syntax-aux
      (syntax-rules ()
        ((¶ (f) val*)
         (f . val*))
        ((¶ (f . f*) val*)
         (thrush-syntax-aux f* ((f . val*))))))

    (define-syntax thrush+-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush+’ combinator:
      ;;
      ;;   (thrush+-syntax val f1 f2 f3 ...)
      ;;
      (syntax-rules () ((¶ val . f*) (let-syntax ((macro (thrush-syntax . f*))) (macro val)))))

    (define-syntax σ~>
      ;;
      ;; A synonym for thrush+-syntax
      ;;
      (syntax-rules () ((¶ val . f*) (let-syntax ((macro (thrush-syntax . f*))) (macro val)))))

    (define-syntax thrush*-syntax
      ;;
      ;; A syntactic equivalent of the ‘thrush*’ combinator:
      ;;
      ;;   (let-syntax ((macro (thrush*-syntax val1 val2 val3 ...)))
      ;;     (macro f1 f2 f3 ...))
      ;;
      (syntax-rules () ((¶ . val*) (syntax-rules () ((µ f . f*) (thrush-syntax-aux (f . f*) val*))))))

    (define-syntax σ~>*
      ;;
      ;; A synonym for thrush*-syntax
      ;;
      (syntax-rules () ((¶ . val*) (syntax-rules () ((µ f . f*) (thrush-syntax-aux (f . f*) val*))))))

;;;-------------------------------------------------------------------

    (define (join proc . proc*)
      ;;
      ;; Join one-to-one procedures in parallel to make an n-to-n
      ;; procedure. This combinator may be familiar to Racket programmers.
      ;;
      (lambda (x . x*)
        (apply values
               (cons (proc x)
                     (let recurs ((proc* proc*)
                                  (x* x*))
                       (if (pair? proc*)
                         (cons ((car proc*) (car x*))
                               (recurs (cdr proc*) (cdr x*)))
                         '()))))))

    (define (wind-pre f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. Values
      ;; first go through a ‘join’ of the g and then are passed to f.
      ;;
      (let ((proc (apply join (cons g g*))))
        (wind-inner-outer proc f)))

    (define (wind-post f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. The output
      ;; values of f are passed through the ‘join’ of the g.
      ;;
      (let ((proc (apply join (cons g g*))))
        (wind-inner-outer f proc)))

    (define (wind f g . g*)
      ;;
      ;; This combinator may be familiar to Racket programmers. It
      ;; combines ‘wind-pre’ and ‘wind-post’. Values go through the ‘join’
      ;; of the g, then through f, then they go through the ‘join’ of the
      ;; h.
      ;;
      (let ((pre (apply wind-pre (cons* f g g*))))
        (lambda (h . h*)
          (apply wind-post (cons* pre h h*)))))

    (define (join* proc)
      ;;
      ;; Apply a procedure to multiple values. This combinator may be
      ;; familiar to Racket programmers.
      ;;
      (lambda (x . x*)
        (apply values
               (cons (proc x)
                     (let recurs ((x* x*))
                       (if (pair? x*)
                         (cons (proc (car x*))
                               (recurs (cdr x*)))
                         '()))))))

    (define (wind-pre* f g)
      ;;
      ;; wind-pre for join*
      ;;
      (let ((proc (join* g)))
        (wind-inner-outer proc f)))

    (define (wind-post* f g)
      ;;
      ;; wind-post for join*
      ;;
      (let ((proc (join* g)))
        (wind-inner-outer f proc)))

    (define (wind* f g h)
      ;;
      ;; wind for join*
      ;;
      (let ((pre (wind-pre* f g)))
        (wind-post* pre h)))

    (define (wind-inner-outer inner outer)
      (lambda (x . x*)
        (call-with-values
            (lambda () (apply inner (cons x x*)))
          outer)))

;;;-------------------------------------------------------------------

    (define (cps proc)
      ;;
      ;; Return a continuation-passing style variant of a procedure:
      ;;
      ;;     ((cps proc) k . arg*) --> (k (proc . arg*))
      ;;
      (lambda (k . arg*)
        (call-with-values (lambda () (apply proc arg*)) k)))

    (define uncps
      ;;
      ;; Return an ordinary variant of a continuation-passing style
      ;; procedure:
      ;;
      ;;     ((uncps proc) . arg*) --> (proc identity . arg*)
      ;;
      (let ((identity (lambda x* (apply values x*))))
        (lambda (proc)
          (lambda arg*
            (apply proc (cons identity arg*))))))

    (define (λcps~> proc . proc*)
      ;;
      ;; (λcps~> f g h ...) links a chain of continuation-passing style
      ;; procedures.
      ;;
      ;; λcps~> is proof that continuation-passing style and the thrush
      ;; combinator are equivalent to each other.
      ;;
      (let ((f* (map uncps (cons proc proc*))))
        (cps (apply thrush f*))))

    (define lambda-cps~>
      ;;
      ;; A synonym.
      ;;
      λcps~>)

    (define (cps~>* k . val*)
      ;;
      ;; A continuation-passing style equivalent of the thrush*
      ;; combinator:
      ;;
      ;;    ((cps~>* k val1 val2 ...) proc1 proc2 ...)
      ;;
      ;;      where proc1, proc2, etc., are cps procedures.
      ;;
      (let ((local~>* (apply thrush* val*)))
        (lambda proc*
          (let ((f* (map uncps proc*)))
            (call-with-values (lambda () (apply local~>* f*)) k)))))

;;;-------------------------------------------------------------------

    (define-syntax define-cps-syntax
      ;;
      ;; Define a continuation-passing style macro. Start from an ordinary
      ;; macro or procedure f:
      ;;
      ;;     (define-cps-syntax cps-macro f) ==>
      ;;
      ;;           (cps-macro k . arg*) --> (k (f . arg*))
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((µ k . t*) (k (f . t*))))))))

    (define-syntax define-cpsσ
      ;;
      ;; A synonym for define-cps-syntax
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((µ k . t*) (k (f . t*))))))))

    (define-syntax define-uncps-syntax
      ;;
      ;; Define an ordinary macro from a continuation-passing style macro
      ;; or procedure f.
      ;;
      ;;     (define-uncps-syntax uncps-macro f) ==>
      ;;
      ;;           (uncps-macro . arg*) --> (f identity . arg*))
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*))))))))

    (define-syntax define-uncpsσ
      ;;
      ;; A synonym for define-uncps-syntax
      ;;
      (syntax-rules () ((¶ name f) (define-syntax name (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*))))))))

    (define-syntax cps-syntax
      ;;
      ;; Create a macro that is in functional continuation-passing style.
      ;; Start from an ordinary macro or procedure f:
      ;;
      ;;     (let-syntax ((cps-macro (cps-syntax f)))
      ;;       (cps-macro k . arg*))      -->     (k (f . arg*))
      ;;
      ;; This is likely not to work if f is a macro, however, if the macro
      ;; is not already expanded and the call to cps-syntax is within the
      ;; macro definition.
      ;;
      (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*)))))))

    (define-syntax cpsσ ;; A synonym for cps-syntax
      (syntax-rules () ((¶ f) (syntax-rules () ((µ k . t*) (k (f . t*)))))))

    (define-syntax uncps-syntax
      ;;
      ;; Create an ordinary macro from a macro that is in functional
      ;; continuation-passing style.
      ;;
      ;;     (let-syntax ((uncps-syntax-fact (uncps-syntax cps-macro)))
      ;;       (uncps-macro . args*))
      ;;
      (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*)))))))

    (define-syntax uncpsσ ;; A synonym for uncps-syntax
      (syntax-rules () ((¶ f) (syntax-rules () ((µ . t*) (let-syntax ((identity (syntax-rules () ((ι τ) τ)))) (f identity . t*)))))))

    (define-syntax lambda-cps-syntax~>
      ;;
      ;; A syntactic analog of λcps~>
      ;;
      ;; The f* may be both macros and procedures.
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ k . val*) (lambda-cps-syntax~>-aux f* k val*))))))

    (define-syntax λcpsσ~>
      ;;
      ;; A synonym for lambda-cps-syntax~>
      ;;
      (syntax-rules () ((¶ . f*) (syntax-rules () ((µ k . val*) (lambda-cps-syntax~>-aux f* k val*))))))

    (define-syntax cps-syntax~>*
      ;;
      ;; A syntactic analog of cps~>*
      ;;
      (syntax-rules () ((¶ k . val*) (syntax-rules () ((µ f . f*) (lambda-cps-syntax~>-aux (f . f*) k val*))))))

    (define-syntax cpsσ~>*
      ;;
      ;; A synonym for cps-syntax~>*
      ;;
      (syntax-rules () ((¶ k . val*) (syntax-rules () ((µ f . f*) (lambda-cps-syntax~>-aux (f . f*) k val*))))))

    (define-syntax lambda-cps-syntax~>-aux
      ;;
      ;; This implementation ignores the usual presentation of
      ;; continuation-passing style. Instead we use equivalence of CPS
      ;; to the thrush combinator. The result, you may notice, is
      ;; essentially the same as the usual presentation that is full
      ;; of nested lambdas. One merely need merge the identity
      ;; procedures more fully with the procedures they wrap (or use
      ;; identity macros, if possible).
      ;;
      ;; This result was not by design. It is one of those things that
      ;; works out when we ignore the complicated stuff too often
      ;; presented to us, and instead seek for ourselves a much
      ;; simpler explanation. I was surprised and very pleased to see
      ;; such simplicity, though it should have been obvious if facts
      ;; had been presented properly. Both the thrush and
      ;; continuation-passing style are merely lining up procedures
      ;; and passing the output value of one as the input to the next.
      ;; The big nests of lambdas, you can see here, arise naturally
      ;; as consequence of treating an identity procedure (or macro)
      ;; as a kind of ‘standard continuation’ that couples procedures.
      ;;
      ;; A corollary is that ‘concatenative’ languages such as Forth
      ;; also are equivalent to continuation-passing style. Indeed,
      ;; the foregoing discussion shows that subroutine-threaded Forth
      ;; code requires no call stack. It is obvious that tail calls
      ;; can be optimized, and such tail-call optimization is easily
      ;; done. But also, where necessary, continuations can be passed
      ;; on an operand stack and used as ‘gotos’.
      ;;
      ;; Imagine, for instance, a ‘word’ comprising several calls to
      ;; other ‘words’ in sequence. The final call is optimized to a
      ;; jump. But what of the others? Normally they would be compiled
      ;; to ‘call’ instructions. But what if, instead, a return
      ;; address is pushed to an operand stack and a ‘jump’
      ;; instruction is compiled? Then the pushed return address is a
      ;; continuation, and the code is now in continuation-passing
      ;; style.
      ;;
      ;; But suppose we view the ordinary Forth call stack as being a
      ;; second operand stack, specially for continuations. Then the
      ;; Forth code was in continuation-passing style all along!
      ;; Except now we start to think of doing more interesting things
      ;; with the call stack than we might have thought of before.
      ;;
      ;; This is all that continuation-passing style is. There is no
      ;; great mystery or ugliness to it. Continuation-passing in
      ;; Scheme is explicit passing of return addresses as if they
      ;; were ordinary procedures. This works because Scheme requires
      ;; tail calls be proper.
      ;;
      ;; Now suppose we put an identity procedure at the front of each
      ;; continuation. Except perhaps for execution speed, etc., this
      ;; changes nothing. Then we regroup. We move each of the
      ;; identity procedures to the back of the calling procedure. We
      ;; have just turned continuation-passing style into the thrush
      ;; combinator. Indeed, I think this is a theoretical definition
      ;; of the thrush combinator.
      ;;
      ;; Therefore, where it is more convenient, we can implement
      ;; continuation-passing as the thrush combinator, and vice
      ;; versa.
      ;;
      ;; And so on.
      ;;
      (syntax-rules ()
        ((¶ () k val*)
         (k . val*))
        ((¶ (f . f*) k val*)
         (lambda-cps-syntax~>-aux
          f* k ((f (lambda v* (apply values v*)) . val*))))))

;;;-------------------------------------------------------------------

    (define-syntax expand-thrush*-syntax
      (syntax-rules (thrush*-syntax σ~>*)

        ((¶ ((thrush*-syntax a ...) b ...))
         (let-syntax ((tmp (thrush*-syntax a ...)))
           (tmp b ...)))

        ((¶ ((σ~>* a ...) b ...))
         (let-syntax ((tmp (σ~>* a ...)))
           (tmp b ...)))

        ((¶ (other b ...))
         (other b ...))

        ))

    (define-syntax expandσ~>*
      (syntax-rules ()
        ((¶ (a ...))
         (expand-thrush*-syntax (a ...)))))

    (define-syntax expand-cps-syntax~>*
      (syntax-rules (lambda-cps-syntax~>
                     λcpsσ~> cps-syntax~>* cpsσ~>*)

        ((¶ ((cps-syntax~>* k a ...) b ...))
         (let-syntax ((tmp (cps-syntax~>* k a ...)))
           (expand-cps-syntax~>*-aux (tmp) (b ...))))

        ((¶ ((cpsσ~>* k a ...) b ...))
         (let-syntax ((tmp (cpsσ~>* k a ...)))
           (expand-cps-syntax~>*-aux (tmp) (b ...))))

        ((¶ (other b ...))
         (expand-cps-syntax~>*-aux (other) (b ...)))
        ))

    (define-syntax expand-cps-syntax~>*-aux
      (syntax-rules (cps-syntax cpsσ lambda-cps-syntax~> λcpsσ~>)

        ((¶ (op a ...) ())
         (op a ...))

        ((¶ (op a ...) ((cps-syntax obj) b ...))
         (let-syntax ((tmp (cps-syntax obj)))
           (expand-cps-syntax~>*-aux
            (op a ... tmp) (b ...))))

        ((¶ (op a ...) ((cpsσ obj) b ...))
         (let-syntax ((tmp (cpsσ obj)))
           (expand-cps-syntax~>*-aux
            (op a ... tmp) (b ...))))

        ((¶ (op a ...) ((lambda-cps-syntax~> b ...) c ...))
         (expand-cps-syntax~>*-aux
          (op a ...) (b ... c ...)))

        ((¶ (op a ...) ((λcpsσ~> b ...) c ...))
         (expand-cps-syntax~>*-aux
          (op a ...) (b ... c ...)))

        ((¶ (op a ...) (other b ...))
         (expand-cps-syntax~>*-aux (op a ... other) (b ...)))
        ))

    (define-syntax expand-cpsσ~>*
      (syntax-rules ()
        ((¶ (a ...))
         (expand-cps-syntax~>* (a ...)))))

    (define-syntax bind*
      (syntax-rules ()
        ((¶)
         (unspecified-value))
        ((¶ rule)
         (bind*-rule (bind*-dispatch bind* ()) rule))
        ((¶ rule rule* ...)
         (bind*-rule (bind*-dispatch bind* (rule* ...)) rule))))

    (define-syntax too-many-values-for-assign
      (syntax-rules ()
        ((¶) "bind*: too many values for =: assignment")))

    (define-syntax bind*-rule
      (syntax-rules (=>
                     =:
                     thrush*-syntax σ~>* cps-syntax~>* cpsσ~>*
                     values label goto nested begin § else
                     do-if do-while
                     do-for join
                     do-case element-of ∈)

        ((¶ (k ...) (((thrush*-syntax a ...) b ...) => name ...))
         ;;
         ;; A synonym for σ~>*
         ;;
         ;; The following will bind x to -1/6:
         ;;
         ;;   (((thrush*-syntax 1 2 3) + - /) => x)
         ;;
         ;; The following, using SRFI-1, will bind x to "a" and y to
         ;; "b":
         ;;
         ;;   (((thrush*-syntax '("a" . "b")) car+cdr) => x y)
         ;;
         (k ... bind*-σ~>* ((a ...) (b ...) (name ...))))

        ((¶ (k ...) (((σ~>* a ...) b ...) => name ...))
         ;;
         ;; A synonym for thrush*-syntax
         ;;
         ;; The following will bind x to -1/6:
         ;;
         ;;   (((σ~>* 1 2 3) + - /) => x)
         ;;
         ;; The following, using SRFI-1, will bind x to "a" and y to
         ;; "b":
         ;;
         ;;   (((σ~>* '("a" . "b")) car+cdr) => x y)
         ;;
         (k ... bind*-σ~>* ((a ...) (b ...) (name ...))))

        ((¶ (k ...) (((cps-syntax~>* a ...) b ...) => name ...))
         ;;
         ;; A synonym for cpsσ~>*
         ;;
         ;; Like thrush*-syntax, but for continuation-passing style
         ;; instead of thrush combination.
         ;;
         ;; (This implementation of continuation-passing style does
         ;; not support multiple-valued procedures. This is so there
         ;; may be a better chance of macros working in place of
         ;; procedures.)
         ;;
         ;; The following will bind x to -1/6:
         ;;
         ;;   (((cps-syntax~>* 1 2 3) (cps +) (cps -) (cps /)) => x)
         ;;
         ;; So will this:
         ;;
         ;;   (((cps-syntax~>* 1 2 3)
         ;;     (cps-syntax +) (cps-syntax -) (cps-syntax /)) => x)
         ;;
         (k ... bind*-cpsσ~>* ((a ...) (b ...) (name ...))))

        ((¶ (k ...) (((cpsσ~>* a ...) b ...) => name ...))
         ;;
         ;; A synonym for cps-syntax~>*
         ;;
         ;; Like σ~>* but for continuation-passing style instead of
         ;; thrush combination.
         ;;
         ;; (This implementation of continuation-passing style does
         ;; not support multiple-valued procedures. This is so there
         ;; may be a better chance of macros working in place of
         ;; procedures.)
         ;;
         ;; The following will bind x to -1/6:
         ;;
         ;;   (((cpsσ~>* 1 2 3) (cps +) (cps -) (cps /)) => x)
         ;;
         ;; So will this:
         ;;
         ;;   (((cpsσ~>* 1 2 3) (cpsσ +) (cpsσ -) (cpsσ /)) => x)
         ;;
         (k ... bind*-cpsσ~>* ((a ...) (b ...) (name ...))))

        ;;
        ;; Assignment versions of the above.
        ;;
        ((¶ (k ...) (((thrush*-syntax a ...) b ...) =: name ...))
         (k ... bind*-σ~>*-assign ((a ...) (b ...) (name ...))))
        ((¶ (k ...) (((σ~>* a ...) b ...) =: name ...))
         (k ... bind*-σ~>*-assign ((a ...) (b ...) (name ...))))
        ((¶ (k ...) (((cps-syntax~>* a ...) b ...) =: name ...))
         (k ... bind*-cpsσ~>*-assign ((a ...) (b ...) (name ...))))
        ((¶ (k ...) (((cpsσ~>* a ...) b ...) =: name ...))
         (k ... bind*-cpsσ~>*-assign ((a ...) (b ...) (name ...))))

        ((¶ (k ...) ((values a ...) => name ...))
         ;;
         ;; Bind the values a ... to name ...
         ;;
         ;; A shorthand for ((lambda () (values a ...)) => name ...)
         ;;
         (k ... bind*-values ((a ...) (name ...))))

        ((¶ (k ...) ((values a ...) =: name ...))
         ;;
         ;; Assign the values a ... to name ...
         ;;
         ;; A shorthand for ((lambda () (values a ...)) =: name ...)
         ;;
         (k ... bind*-values-assign ((a ...) (name ...))))

        ((¶ (k ...) (values a ...))
         ;;
         ;; Return values. If there are rules following it, then this
         ;; becomes a shorthand for (begin (values (a ...)))
         ;;
         (k ... bind*-values-return (a ...)))

        ((¶ (k ...) (label cc))
         (k ... bind*-label (cc () ())))
        ((¶ (k ...) ((label cc a ...) => name ...))
         ;;
         ;; Capture a first-class continuation cc and assign the
         ;; arguments a ... to name ...
         ;;
         ;; A subsequent (goto cc b ...) will jump to the
         ;; label and assign b ... to name ...
         ;;
         (k ... bind*-label (cc (a ...) (name ...))))

        ((¶ (k ...) (goto cc arg ...))
         ;;
         ;; So you do not have to say
         ;;
         ;;    (begin (goto-continuation arg ...))
         ;;
         (k ... bind*-goto (cc arg ...)))

        ((¶ (k ...) (begin form ...))
         ;;
         ;; (begin form ...) like in SRFI-42, allowing arbitrary
         ;; Scheme code. You may put (define ...) definitions at the
         ;; beginning.
         ;;
         (k ... bind*-begin (form ...)))

        ((¶ (k ...) (§ form ...))
         ;;
         ;; (§ form ...) is a synonym for (begin form ...)
         ;;
         (k ... bind*-begin (form ...)))

        ((¶ (k ...) (do-if (pred1 rule1 rule1* ...)
                           (pred2 rule2 rule2* ...)
                           ...))
         ;;
         ;; Nondeterministic branching. Branches return an unspecified
         ;; value.
         ;;
         (k ... bind*-do-if ((pred1 rule1 rule1* ...)
                             (pred2 rule2 rule2* ...)
                             ...)))

        ((¶ (k ...) (do-while (pred1 rule1 rule1* ...) ...))
         ;;
         ;; Nondeterministic looping. Branches return an unspecified
         ;; value.
         ;;
         (k ... bind*-do-while ((pred1 rule1 rule1* ...) ...)))

        ((¶ (k ...) (do-for (generator generator* ... => name)
                      rule rule* ...))
         ;;
         ;; SRFI-158 generators. Obtain or make a generator and then
         ;; use it. Loop until an end of file object is returned.
         ;;
         (k ... bind*-do-for
            (((generator generator* ...) (name)) (rule rule* ...))))

        ((¶ (k ...) (do-for (join
                             (generator1 generator1* ... => name1)
                             (generator2 generator2* ... => name2)
                             ...)
                      rule rule* ...))
         ;;
         ;; Parallel generators.
         ;;
         (k ... bind*-do-for-join
            ((((generator1 generator1* ...) (name1))
              ((generator2 generator2* ...) (name2))
              ...)
             (rule rule* ...))))

        ((¶ (k ...) (do-case (element element-of domain)
                      ((case1a case2a ...) rule1a rule2a ...)
                      ((case1b case2b ...) rule1b rule2b ...)
                      ...
                      (else rule1else rule2else ...)))
         ;;
         ;; A fastidious case construct. The cases must be mutually
         ;; exclusive and within the domain.
         ;;
         (k ... bind*-do-case
            ((element)
             (domain)
             (((case1a case2a ...) (rule1a rule2a ...))
              ((case1b case2b ...) (rule1b rule2b ...))
              ...)
             #t
             (rule1else rule2else ...))))

        ((¶ (k ...) (do-case (element ∈ domain)
                      ((case1a case2a ...) rule1a rule2a ...)
                      ((case1b case2b ...) rule1b rule2b ...)
                      ...
                      (else rule1else rule2else ...)))
         ;;
         ;; A synonym.
         ;;
         (bind*-rule
          (k ...) (do-case (element element-of domain)
                    ((case1a case2a ...) rule1a rule2a ...)
                    ((case1b case2b ...) rule1b rule2b ...)
                    ...
                    (else rule1else rule2else ...))))

        ((¶ (k ...) (do-case (element element-of domain)
                      ((case1a case2a ...) rule1a rule2a ...)
                      ((case1b case2b ...) rule1b rule2b ...)
                      ...))
         ;;
         ;; A fastidious case construct. The entire domain must be
         ;; covered by mutually exclusive cases. The cases must all be
         ;; within the domain.
         ;;
         (k ... bind*-do-case
            ((element)
             (domain)
             (((case1a case2a ...) (rule1a rule2a ...))
              ((case1b case2b ...) (rule1b rule2b ...))
              ...)
             #f
             (#f))))

        ((¶ (k ...) (do-case (element ∈ domain)
                      ((case1a case2a ...) rule1a rule2a ...)
                      ((case1b case2b ...) rule1b rule2b ...)
                      ...))
         ;;
         ;; A synonym.
         ;;
         (bind*-rule
          (k ...) (do-case (element element-of domain)
                    ((case1a case2a ...) rule1a rule2a ...)
                    ((case1b case2b ...) rule1b rule2b ...)
                    ...)))

        ((¶ (k ...) (nested))
         (k ... bind*-nested ()))
        ((¶ (k ...) (nested rule))
         (k ... bind*-nested (rule)))
        ((¶ (k ...) (nested rule rule* ...))
         ;;
         ;; SRFI-42-like nesting of rules.
         ;;
         (k ... bind*-nested (rule rule* ...)))

        ((¶ (k ...) (other => name ...))
         ;;
         ;; General binding. For example:
         ;;
         ;;   ((lambda () (values 3 4 5)) => x y z)
         ;;
         (k ... bind*-other (other (name ...))))

        ((¶ (k ...) (other =: name ...))
         ;;
         ;; General assignment. For example:
         ;;
         ;;   ((lambda () (values 3 4 5)) =: x y z)
         ;;
         (k ... bind*-other-assign (other (name ...))))

        ((¶ (k ...) anything-else)
         ;;
         ;; A general interface for extensions.
         ;;
         (k ... bind*-anything-else (anything-else)))

        ((¶ (k ...))
         ;;
         ;; This case might not be possible within R⁷RS syntax. I am
         ;; not sure.
         ;;
         (k ... bind*-nothing ()))

        ))

    (define-syntax bind*-dispatch
      (syntax-rules ()
        ((_ bind* rules* rule-handler rule-data)
         (rule-handler bind* rule-data rules*))))

    (define-syntax bind*-σ~>*
      (syntax-rules ()
        ((_ bind* ((a ...) (b ...) (name ...)) (rules ...))
         (let-values (((name ...) (expandσ~>* ((σ~>* a ...) b ...))))
           (unspecified-value)
           (bind* rules ...)))))

    (define-syntax bind*-σ~>*-assign
      (syntax-rules ()
        ((_ bind* ((a ...) (b ...) (name ...)) (rules ...))
         (let-values ((temp* (expandσ~>* ((σ~>* a ...) b ...))))
           (unspecified-value)
           (begin (set! name (car temp*))
                  (set! temp* (cdr temp*)))
           ...
           (assume (null? temp*) (too-many-values-for-assign))
           (bind* rules ...)))))

    (define-syntax bind*-cpsσ~>*
      (syntax-rules ()
        ((_ bind* ((a ...) (b ...) (name ...)) (rules ...))
         (let-values
             (((name ...)
               (call/cc
                (lambda (k1)                  
                  (expand-cpsσ~>* ((cpsσ~>* k1 a ...) b ...))))))
           (unspecified-value)
           (bind* rules ...)))))

    (define-syntax bind*-cpsσ~>*-assign
      (syntax-rules ()
        ((_ bind* ((a ...) (b ...) (name ...)) (rules ...))
         (let-values
             ((temp* (call/cc
                      (lambda (k1)
                        (expand-cpsσ~>* ((cpsσ~>* k1 a ...) b ...))))))
           (unspecified-value)
           (begin (set! name (car temp*))
                  (set! temp* (cdr temp*)))
           ...
           (assume (null? temp*) (too-many-values-for-assign))
           (bind* rules ...)))))

    (define-syntax bind*-values
      (syntax-rules ()
        ((_ bind* ((a ...) (name ...)) (rules ...))
         (let-values (((name ...) (values a ...)))
           (unspecified-value)
           (bind* rules ...)))))

    (define-syntax bind*-values-assign
      (syntax-rules ()
        ((_ bind* ((a ...) (name ...)) (rules ...))
         (let-values ((temp* (values a ...)))
           (unspecified-value)
           (begin (set! name (car temp*))
                  (set! temp* (cdr temp*)))
           ...
           (assume (null? temp*) (too-many-values-for-assign))
           (bind* rules ...)))))

    (define-syntax bind*-values-return
      (syntax-rules (begin)
        ((_ bind* (a ...) ())
         (let ()
           (unspecified-value)
           (values a ...)))
        ((_ bind* (a ...) (rules ...))
         (let ()
           (unspecified-value)
           (bind* (begin (values a ...)) rules ...)))))

    (define-syntax bind*-label
      (syntax-rules (=> σ~>*)
        ((_ bind* (cc (a ...) (name ...)) (rules ...))
         (bind* (((σ~>* a ...) current-continuation) => cc name ...)
                rules ...))))

    (define-syntax bind*-goto
      (syntax-rules (begin)
        ((_ bind* (cc arg ...) ())
         (goto-continuation cc arg ...))
        ((_ bind* (cc arg ...) (rules ...))
         (bind* (begin (goto-continuation cc arg ...)) rules ...))))

    (define-syntax bind*-begin
      (syntax-rules ()
        ((_ bind* (form ...) (rules ...))
         (begin (begin (unspecified-value) form ...)
                (bind* rules ...)))))

    #;(define-syntax bind*-do-if
      (syntax-rules (begin)
        ((_ bind* ((pred1 rule1 rule1* ...)
                   (pred2 rule2 rule2* ...)
                   ...)
            (rules ...))
         (let ((n #f)
               (case-order #f))
           (unless n
             ;;
             ;; This is not meant to be thread-safe. Write a
             ;; thread-safe implementation if you need one, but I do
             ;; not believe there is a standard way to do so in R⁷RS.
             ;;
             ;; The order in which the do-if clauses are tested will
             ;; be different on each run of the program.
             ;;
             (set! n (length '((pred1 rule1 rule1* ...)
                               (pred2 rule2 rule2* ...)
                               ...)))
             (set! case-order (list->vector (iota (+ n 1))))
             (vector-shuffle! case-order 0 n))
           (call/cc
            (lambda (leave)
              (let loop ((i 0))
                (let ((j (vector-ref case-order i)))
                  (if (= j n)
                    (error "do-if with no guard satisfied")
                    (let ((k 0))
                      (cond ((and (= j k) pred1)
                             (bind* rule1 rule1* ...)
                             (leave (unspecified-value)))
                            (else (set! k (+ k 1))))
                      (cond ((and (= j k) pred2)
                             (bind* rule2 rule2* ...)
                             (leave (unspecified-value)))
                            (else (set! k (+ k 1))))
                      ...)))
                (loop (+ i 1)))))
           (bind* rules ...)))))

  (define-syntax bind*-do-if
    (syntax-rules (begin)
      ((_ bind* ((pred1 rule1 rule1* ...)
                 (pred2 rule2 rule2* ...)
                 ...)
          (rules ...))
       (let ((n #f)
             (case-order #f))
         (unless n
           ;;
           ;; This is not meant to be thread-safe. Write a
           ;; thread-safe implementation if you need one, but I do
           ;; not believe there is a standard way to do so in R⁷RS.
           ;;
           ;; The order in which the do-if clauses are tested will
           ;; be different on each run of the program.
           ;;
           (set! n (length '((pred1 rule1 rule1* ...)
                             (pred2 rule2 rule2* ...)
                             ...)))
           (set! case-order (list->vector (iota (+ n 1))))
           (vector-shuffle! case-order 0 n))

         (let ((predicates (vector pred1 pred2 ... #t))
               (clauses (vector
                         (lambda () (bind* rule1 rule1* ...))
                         (lambda () (bind* rule2 rule2* ...))
                         ...
                         (lambda () (error "do-if with no guard \
                                            satisfied")))))
           (let loop ((i 0))
             (let ((j (vector-ref case-order i)))
               (if (vector-ref predicates j)
                 ((vector-ref clauses j))
                 (loop (+ i 1)))))
           (bind* rules ...))))))

    (define-syntax bind*-do-while
      (syntax-rules (begin)
        ((_ bind* ((pred1 rule1 rule1* ...) ...) (rules ...))
         (let ((n #f)
               (case-order #f))
           (unless n
             ;;
             ;; This is not meant to be thread-safe. Write a
             ;; thread-safe implementation if you need one, but I do
             ;; not believe there is a standard way to do so in R⁷RS.
             ;;
             ;; The order in which the do-while clauses are tested
             ;; will be different on each run of the program.
             ;;
             (set! n (length '((pred1 rule1 rule1* ...) ...)))
             (set! case-order (list->vector (iota (+ n 1))))
             (vector-shuffle! case-order 0 n))
           (call/cc
            (lambda (leave)
              (let loop ((i 0))
                (let ((j (vector-ref case-order i)))
                  (if (= j n)
                    (leave (unspecified-value))
                    (let ((k 0))
                      (cond ((and (= j k) pred1)
                             (bind* rule1 rule1* ...)
                             (set! i -1))
                            (else (set! k (+ k 1))))
                      ...)))
                (loop (+ i 1)))))
           (bind* rules ...)))))
    
    (define-syntax bind*-do-for
      (syntax-rules (begin)
        ((_ bind* (((generator generator* ...) (name))
                   (rule rule* ...))
            (rules ...))
         (let ((gen (if (zero? (length '(generator* ...)))
                      generator
                      (let-values
                          ((generator-list
                            (values generator generator* ...)))
                        (apply gappend generator-list)))))
           (let loop ((leave #f))
             (unless leave
               (let ((name (gen)))
                 (if (eof-object? name)
                   (loop #t)
                   (bind* rule rule* ... (begin (loop #f)))))))
           (bind* rules ...)))))

    (define-syntax bind*-do-for-join
      (syntax-rules (begin)
        ((_ bind* ((((generator1 generator1* ...) (name1))
                    ((generator2 generator2* ...) (name2))
                    ...)
                   (rule rule* ...))
            (rules ...))
         (let ((gen1 (if (zero? (length '(generator1* ...)))
                       generator1
                       (let-values
                           ((generator-list
                             (values generator1 generator1* ...)))
                         (apply gappend generator-list))))
               (gen2 (if (zero? (length '(generator2* ...)))
                       generator2
                       (let-values
                           ((generator-list
                             (values generator2 generator2* ...)))
                         (apply gappend generator-list))))
               ...)
           (let loop ((leave #f))
             (unless leave
               (let ((name1 (gen1))
                     (name2 (gen2))
                     ...)
                 (if (or (eof-object? name1)
                         (eof-object? name2)
                         ...)
                   (loop #t)
                   (bind* rule rule* ... (begin (loop #f)))))))
           (bind* rules ...)))))

    (define-syntax bind*-do-case
      (syntax-rules ()
        ((_ bind* ((element)
                   (domain)
                   (((case1a case2a ...) (rule1a rule2a ...))
                    ((case1b case2b ...) (rule1b rule2b ...))
                    ...)
                   has-else?
                   (rule1else rule2else ...))
            (rules ...))
         (let ((elem element)
               (dom domain))
           (if (and (fixnum? elem) (iset? dom))
             (bind*-do-case-fixnum-iset
              bind* ((elem) (dom)
                     (((case1a case2a ...) (rule1a rule2a ...))
                      ((case1b case2b ...) (rule1b rule2b ...))
                      ...)
                     has-else?
                     (rule1else rule2else ...))
              (rules ...))
             (error "types not supported by do-case"))))))

    (define-syntax bind*-do-case-fixnum-iset
      (syntax-rules ()
        ((_ bind* ((elem)
                   (dom)
                   (((case1a case2a ...) (rule1a rule2a ...))
                    ((case1b case2b ...) (rule1b rule2b ...))
                    ...)
                   has-else?
                   (rule1else rule2else ...))
            (rules ...))
         (let ()

           (define (new-iset lst)
             (let ((set (iset)))
               (for-each
                (lambda (x)
                  (cond
                    ((fixnum? x)
                     (set! set (iset-adjoin! set x)))
                    ((iset? x)
                     (set! set (iset-union! set x)))
                    (else
                     (error "do-case: wrong type:" x))))
                lst)
               set))

           (define (test-element)
             (unless (iset-contains? dom elem)
               (error "do-case: element is not in the domain")))

           (define (test-cases cases)
             (unless (every (lambda (s) (iset<=? s dom)) cases)
               (error "do-case: a case is not in the domain"))
             (unless (iset-empty? (apply iset-intersection cases))
               (error "do-case: some cases are not \
                       mutually exclusive")))

           (define (test-if-else-redundant diff)
             (when (iset-empty? diff)
               (error "do-case: else clause is redundant")))

           (define (test-if-domain-not-covered diff)
             (unless (iset-empty? diff)
               (error "do-case: the domain is not covered")))

           (define (test-coverage diff)
             (if has-else?
               (test-if-else-redundant diff)
               (test-if-domain-not-covered diff)))

           (test-element)
           (let* ((cases (list (new-iset (list case1a case2a ...))
                               (new-iset (list case1b case2b ...))
                               ...))
                  (diff (apply iset-difference dom cases)))
             (test-cases cases)
             (test-coverage diff)
             (call/cc
              (lambda (leave)
                (let ((index (list-index (lambda (set)
                                           (iset-contains? set elem))
                                         cases)))
                  (cond (index (begin (when (fxzero? index)
                                        (bind* rule1a rule2a ...)
                                        (leave (unspecified-value)))
                                      (set! index (fx- index 1)))
                               (begin (when (fxzero? index)
                                        (bind* rule1b rule2b ...)
                                        (leave (unspecified-value)))
                                      (set! index (fx- index 1)))
                               ...)
                        (else (bind* rule1else rule2else ...)
                              (unspecified-value))))))
             (bind* rules ...))))))

    (define-syntax bind*-nested
      (syntax-rules ()
        ((_ bind* () (rules ...))
         (bind* rules ...))
        ((_ bind* (rule) (rules ...))
         (bind* rule rules ...))
        ((_ bind* (rule rule* ...) (rules ...))
         (bind* rule (nested rule* ...) rules ...))))

    (define-syntax bind*-other
      (syntax-rules ()
        ((_ bind* (other (name ...)) (rules ...))
         (let-values (((name ...) (other)))
           (bind* rules ...)))))

    (define-syntax bind*-other-assign
      (syntax-rules ()
        ((_ bind* (other (name ...)) (rules ...))
         (let-values ((temp* (other)))
           (begin (set! name (car temp*))
                  (set! temp* (cdr temp*)))
           ...
           (assume (null? temp*) (too-many-values-for-assign))
           (bind* rules ...)))))

    (define-syntax bind*-anything-else
      (syntax-rules ()
        ((_ bind* (anything-else) (rules ...))
         (anything-else bind* (bind* rules ...)))))

    (define-syntax bind*-nothing
      (syntax-rules ()
        ((_ bind* () (rules ...))
         (bind* rules ...))))

    (define-syntax !from
      ;;
      ;; Syntax to make a range generator. It is only by steps of 1 or
      ;; -1 so the test can be a disciplined equals, rather than an
      ;; undisciplined < or >
      ;;
      ;; Examples:
      ;;
      ;;   (do-for ((!from 1 upto 9) => i) ...)
      ;;   (do-for ((!from 9 downto 1) => i) ...)
      ;;
      ;; The numbers must be exact integers.
      ;;
      (syntax-rules (upto downto)
        ((_ start upto end)
         (let ()
           (unless (and (exact-integer? start) (exact-integer? end)
                        (<= start (+ end 1)))
             (error "!from range is not exact integers \
                     or is in the wrong order"))
           (let ((istart start)
                 (ifinish (+ end 1)))
             (lambda ()
               (if (= istart ifinish)
                 (eof-object)
                 (let ((result istart))
                   (set! istart (+ istart 1))
                   result))))))
        ((_ start downto end)
         (let ()
           (unless (and (exact-integer? start) (exact-integer? end)
                        (<= (- end 1) start))
             (error "!from range is not exact integers \
                     or is in the wrong order"))
           (let ((istart start)
                 (ifinish (- end 1)))
             (lambda ()
               (if (= istart ifinish)
                 (eof-object)
                 (let ((result istart))
                   (set! istart (- istart 1))
                   result))))))))

    (define-syntax !fxfrom
      ;;
      ;; Syntax to make a range generator. It is only by steps of 1 or
      ;; -1 so the test can be a disciplined equals, rather than an
      ;; undisciplined < or >
      ;;
      ;; Examples:
      ;;
      ;;   (do-for ((!fxfrom 1 upto 9) => i) ...)
      ;;   (do-for ((!fxfrom 9 downto 1) => i) ...)
      ;;
      ;; The numbers must be fixnums.
      ;;
      (syntax-rules (upto downto)
        ((_ start upto end)
         (let ()
           (unless (and (fixnum? start) (fixnum? end)
                        (fx<=? start (fx+ end 1)))
             (error "!fxfrom range is not fixnums \
                     or is in the wrong order"))
           (let ((istart start)
                 (ifinish (fx+ end 1)))
             (lambda ()
               (if (fx=? istart ifinish)
                 (eof-object)
                 (let ((result istart))
                   (set! istart (fx+ istart 1))
                   result))))))
        ((_ start downto end)
         (let ()
           (unless (and (fixnum? start) (fixnum? end)
                        (fx<=? (fx- end 1) start))
             (error "!fxfrom range is not fixnums \
                     or is in the wrong order"))
           (let ((istart start)
                 (ifinish (fx- end 1)))
             (lambda ()
               (if (fx=? istart ifinish)
                 (eof-object)
                 (let ((result istart))
                   (set! istart (fx- istart 1))
                   result))))))))

    (define-syntax !list
      ;;
      ;; Syntax to make a list generator. Multiple lists are gone
      ;; through in order, as in SRFI-42’s :list generator.
      ;;
      (syntax-rules ()
        ((_ list1 list2 ...)
         (let ((lst list1)
               (lst* (list list2 ...)))
           (lambda ()
             (let loop ()
               (if (pair? lst)
                 (let ((result (car lst)))
                   (set! lst (cdr lst))
                   result)
                 (if (pair? lst*)
                   (begin
                     (set! lst (car lst*))
                     (set! lst* (cdr lst*))
                     (loop))
                   (eof-object)))))))))

    (define-syntax !iset
      ;;
      ;; Syntax to make a generator from one or more SRFI-217 iset.
      ;;
      (syntax-rules ()
        ((_ iset1)
         (let ((iset iset1)
               (caller #f)
               (resumption-point #f))
           (let ((proc (lambda (i)
                         (call/cc
                          (lambda (ξ)
                            (set! resumption-point ξ)
                            (caller i))))))
             (lambda ()
               (call/cc
                (lambda (ε)
                  (set! caller ε)
                  (if resumption-point
                    (resumption-point (unspecified-value))
                    (begin
                      (iset-for-each proc iset)
                      (set! resumption-point
                        (lambda _ (caller (eof-object))))
                      (caller (eof-object))))))))))
        ((_ iset1 iset2 ...)
         (let ((lst (list (!iset iset1) (!iset iset2) ...))
               (done? #f))
           (lambda ()
             (if done?
               (eof-object)
               (let loop ((i ((car lst))))
                 (if (not (eof-object? i))
                   i
                   (begin
                     (set! lst (cdr lst))
                     (if (pair? lst)
                       (loop ((car lst)))
                       (begin
                         (set! done? #t)
                         (eof-object))))))))))))

    (define-syntax !read
      ;;
      ;; Syntax to make a port input generator.
      ;;
      ;; Example:
      ;;
      ;;   (do-for ((!read (current-input-port) with read) => form)
      ;;      (write form))
      ;;
      (syntax-rules (with)
        ((_ port with reader)
         (let ((obj #f))
           (lambda ()
             (if (eof-object? obj)
               obj
               (begin
                 (set! obj (reader port))
                 obj)))))))

    (define-syntax $fxfrom
      ;;
      ;; Syntax to make a range iset.
      ;;
      (syntax-rules (upto downto)
        ((_ start upto end)
         (let ()
           (assume (fixnum? start))
           (assume (fixnum? end))
           (assume (fx<=? start end))
           (make-range-iset start (fx+ end 1))))
        ((_ start downto end)
         (let ()
           (assume (fixnum? start))
           (assume (fixnum? end))
           (assume (fx<=? end start))
           (make-range-iset end (fx+ start 1))))))

;;;-------------------------------------------------------------------
;;;
;;; Branching for continuation-passing style.
;;;

    (define-syntax lambda-if
      (syntax-rules () ((¶ kt kf) (lambda (x) (if x kt kf)))))

    (define-syntax λif
      (syntax-rules () ((¶ kt kf) (lambda (x) (if x kt kf)))))

;;;-------------------------------------------------------------------

    (define-syntax alternatives
      ;;
      ;; An analog of Icon’s ‘|’ and ‘every’ operators.
      ;;
      ;; For example,
      ;;
      ;;     (define write-args
      ;;       (lambda args
      ;;         (write args)
      ;;         (newline)))
      ;;
      ;;     (alternatives
      ;;      (1 2 3 4 5)
      ;;      (λcps~> (cps +) (cps write-args))
      ;;      (λcps~> (cps -) (cps write-args))
      ;;      (λcps~> (cps *) (cps write-args))
      ;;      (λcps~> (cps /) (cps write-args)))
      ;;
      ;; with output
      ;;
      ;;     (15)
      ;;     (-13)
      ;;     (120)
      ;;     (1/120)
      ;;
      (syntax-rules ()
        ((¶ arg* f1 ...)
         (let ()
           (define-syntax call-f
             (syntax-rules ()
               ((µ f . a*)
                (call/cc
                 (lambda (k^)
                   (f k^ . a*))))))
           (unspecified-value)
           (call-f f1 . arg*)
           ...))))

    (define-cps-syntax cps-alternatives
      alternatives)

;;;---------------------------------------------------------------------

    ))

;;; local variables:
;;; coding: utf-8
;;; end:
