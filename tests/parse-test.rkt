#lang racket
;; tests/parse-test.rkt — Yohann's tests for parse.rkt.
;; Parse small source strings and check the exact AST, locations included.
;; Columns start at 0 and lines at 1, the same as examples/sample-asts.rkt.

(require rackunit
         "../common.rkt"
         "../parse.rkt"
         "../examples/sample-asts.rkt")

;; parse-str : string -> ast
;; Read the first form of `src` with line counting on, then parse it.
(define (parse-str src)
  (define in (open-input-string src))
  (port-count-lines! in)
  (parse-exp (read-syntax 'test in)))

;; parse-src-file : string -> (listof ast)
;; Write `src` to a temp file and run parse-file on it.
(define (parse-src-file src)
  (define path (make-temporary-file "parse-test-~a.rkt"))
  (dynamic-wind
   void
   (lambda ()
     (with-output-to-file path #:exists 'truncate (lambda () (display src)))
     (parse-file path))
   (lambda () (delete-file path))))

(define (parse-fails? src)
  (with-handlers ([exn:fail:parse? (lambda (e) #t)])
    (parse-str src)
    #f))

;; parse-error-of : (-> any) -> (or exn:fail:parse #f)
;; Run thunk and return the parse error it raised, or #f if it did not raise one.
(define (parse-error-of thunk)
  (with-handlers ([exn:fail:parse? values])
    (thunk)
    #f))

;; --- atoms -----------------------------------------------------------------

(check-equal? (parse-str "42") (ast-lit 42 '(1 0)) "a number is an ast-lit")
(check-equal? (parse-str "\"hi\"") (ast-lit "hi" '(1 0)) "a string is an ast-lit")
(check-equal? (parse-str "#t") (ast-lit #t '(1 0)) "a boolean is an ast-lit")
(check-equal? (parse-str "x") (ast-var 'x '(1 0)) "a symbol is an ast-var")
(check-equal? (parse-str "'(1 2)") (ast-lit '(1 2) '(1 0)) "quoted data is an ast-lit")
(check-equal? (parse-str "'sym") (ast-lit 'sym '(1 0)) "a quoted symbol is a literal, not a var")

;; --- core forms match the hand-built fixtures exactly -----------------------

(check-equal? (parse-str "(if x #t #f)") ex-if-true-false)
(check-equal? (parse-str "(define y 5)") ex-unused-define)
(check-equal? (parse-str "(f 1 2 3)") ex-call-f)
(check-equal? (parse-str "(lambda (x) (g x))") ex-eta-lambda)
(check-equal? (parse-str "(h z)") ex-unbound-use)
(check-equal? (parse-str "(lambda (x) (display x) x)") ex-multi-body-lambda
              "a two-expression body becomes one ast-begin")

(check-equal? (parse-str "(λ (x) x)")
              (ast-lambda '(x) (ast-var 'x '(1 7)) '(1 0))
              "λ works like lambda")

(check-equal? (parse-str "(begin 1 2)")
              (ast-begin (list (ast-lit 1 '(1 7)) (ast-lit 2 '(1 9))) '(1 0)))

;; --- define shorthand desugars to define + lambda (scope's arity needs this) --

(check-equal? (parse-str "(define (f x y) x)")
              (ast-define 'f
                          (ast-lambda '(x y) (ast-var 'x '(1 16)) '(1 0))
                          '(1 0)))

(check-equal? (parse-str "(define (f) (display 1) 2)")
              (ast-define 'f
                          (ast-lambda '()
                                      (ast-begin
                                       (list (ast-call (ast-var 'display '(1 13))
                                                       (list (ast-lit 1 '(1 21)))
                                                       '(1 12))
                                             (ast-lit 2 '(1 24)))
                                       '(1 12))
                                      '(1 0))
                          '(1 0)))

;; --- locations on later lines --------------------------------------------------

(check-equal? (parse-str "(f\n  x)")
              (ast-call (ast-var 'f '(1 1)) (list (ast-var 'x '(2 2))) '(1 0)))

;; --- whole files -----------------------------------------------------------------

(check-equal? (parse-src-file "(define y 5)\n(if x #t #f)\n") ex-program
              "a file without #lang")

(check-equal? (parse-src-file "#lang racket\n(require racket/list)\n(provide f)\n(define (f x) x)\n")
              (list (ast-define 'f (ast-lambda '(x) (ast-var 'x '(4 14)) '(4 0)) '(4 0)))
              "#lang racket file: module unwrapped, require/provide skipped")

(check-equal? (parse-src-file "#lang racket\n(define x 1)\n(module+ test (f x))\n")
              (list (ast-define 'x (ast-lit 1 '(2 10)) '(2 0)))
              "module+ test submodules are skipped")

;; --- bad or not-yet-supported syntax raises exn:fail:parse -------------------

(check-true (parse-fails? "(if x)") "if without an else branch")
(check-true (parse-fails? "(lambda (x))") "lambda without a body")
(check-true (parse-fails? "(define)") "empty define")
(check-true (parse-fails? "()") "empty application")
(check-true (parse-fails? "(lambda args args)") "rest args have no node yet")
(check-true (parse-fails? "(case x [(1) 2])") "case has no desugaring yet")
(check-true (parse-fails? "(set! x 1)") "set! has no node yet")

;; =============================================================================
;; Desugaring (#3)
;; Each derived form is checked against the exact core tree it should become.
;; All nodes a desugaring builds carry the loc of the original form, (1 0) here.
;; =============================================================================

(define L '(1 0))

;; --- let: an immediately applied lambda (the shape scope.rkt looks for) -------

(check-equal? (parse-str "(let ([x 1]) x)")
              (ast-call (ast-lambda '(x) (ast-var 'x '(1 13)) L)
                        (list (ast-lit 1 '(1 9)))
                        L)
              "let => ((lambda (x) x) 1)")

(check-equal? (parse-str "(let ([x 1] [y 2]) x y)")
              (ast-call (ast-lambda '(x y)
                                    (ast-begin (list (ast-var 'x '(1 19))
                                                     (ast-var 'y '(1 21)))
                                               '(1 19))
                                    L)
                        (list (ast-lit 1 '(1 9)) (ast-lit 2 '(1 15)))
                        L)
              "two bindings and a two-expression body")

(check-equal? (parse-str "(let () 5)")
              (ast-call (ast-lambda '() (ast-lit 5 '(1 8)) L) '() L)
              "let with no bindings")

;; --- named let: a letrec of the loop function, then one call -------------------

(check-equal? (parse-str "(let loop ([i 0]) (loop i))")
              (ast-call (ast-lambda '()
                                    (ast-begin
                                     (list (ast-define 'loop
                                                       (ast-lambda '(i)
                                                                   (ast-call (ast-var 'loop '(1 19))
                                                                             (list (ast-var 'i '(1 24)))
                                                                             '(1 18))
                                                                   L)
                                                       L)
                                           (ast-call (ast-var 'loop L)
                                                     (list (ast-lit 0 '(1 14)))
                                                     L))
                                     L)
                                    L)
                        '()
                        L)
              "named let => ((lambda () (define loop (lambda (i) ...)) (loop 0)))")

;; --- let*: nested lets -----------------------------------------------------------

(check-equal? (parse-str "(let* ([x 1] [y x]) y)")
              (ast-call (ast-lambda '(x)
                                    (ast-call (ast-lambda '(y) (ast-var 'y '(1 20)) L)
                                              (list (ast-var 'x '(1 16)))
                                              L)
                                    L)
                        (list (ast-lit 1 '(1 10)))
                        L)
              "let* => (let ([x 1]) (let ([y x]) y))")

(check-equal? (parse-str "(let* () 5)")
              (ast-call (ast-lambda '() (ast-lit 5 '(1 9)) L) '() L)
              "let* with no bindings")

;; --- letrec: a lambda whose body is an ast-begin of defines --------------------

(check-equal? (parse-str "(letrec ([f g] [g f]) f)")
              (ast-call (ast-lambda '()
                                    (ast-begin (list (ast-define 'f (ast-var 'g '(1 12)) '(1 9))
                                                     (ast-define 'g (ast-var 'f '(1 18)) '(1 15))
                                                     (ast-var 'f '(1 22)))
                                               L)
                                    L)
                        '()
                        L)
              "letrec => ((lambda () (define f g) (define g f) f))")

(check-equal? (parse-str "(letrec* ([f 1]) f)")
              (parse-str "(letrec  ([f 1]) f)")
              "letrec* desugars the same way as letrec")

;; --- cond ------------------------------------------------------------------------

(check-equal? (parse-str "(cond [a 1] [else 2])")
              (ast-if (ast-var 'a '(1 7)) (ast-lit 1 '(1 9)) (ast-lit 2 '(1 18)) '(1 6))
              "cond => nested if, else is the last branch")

(check-equal? (parse-str "(cond [a 1] [b 2])")
              (ast-if (ast-var 'a '(1 7))
                      (ast-lit 1 '(1 9))
                      (ast-if (ast-var 'b '(1 13)) (ast-lit 2 '(1 15)) (ast-lit (void) L) '(1 12))
                      '(1 6))
              "cond with no else gives (void) when nothing matches")

(check-equal? (parse-str "(cond [a (f) 1])")
              (ast-if (ast-var 'a '(1 7))
                      (ast-begin (list (ast-call (ast-var 'f '(1 10)) '() '(1 9))
                                       (ast-lit 1 '(1 13)))
                                 '(1 9))
                      (ast-lit (void) L)
                      '(1 6))
              "a clause with two expressions uses ast-begin")

;; [test] binds the test to a temp so it runs once
(check-match (parse-str "(cond [(f x)] [else 2])")
             (ast-call (ast-lambda (list t)
                                   (ast-if (ast-var t1 _) (ast-var t2 _) (ast-lit 2 _) _)
                                   _)
                       (list (ast-call (ast-var 'f _) _ _))
                       _)
             (and (eq? t t1) (eq? t t2)))

;; [test => f] calls f on the test's value
(check-match (parse-str "(cond [(f x) => g])")
             (ast-call (ast-lambda (list t)
                                   (ast-if (ast-var t1 _)
                                           (ast-call (ast-var 'g _) (list (ast-var t2 _)) _)
                                           (ast-lit (? void?) _)
                                           _)
                                   _)
                       (list (ast-call (ast-var 'f _) _ _))
                       _)
             (and (eq? t t1) (eq? t t2)))

(check-true (parse-fails? "(cond [else 1] [a 2])") "else must be last")
(check-true (parse-fails? "(cond x)") "a clause must be a list")

;; --- when / unless -----------------------------------------------------------------

(check-equal? (parse-str "(when a (f) 1)")
              (ast-if (ast-var 'a '(1 6))
                      (ast-begin (list (ast-call (ast-var 'f '(1 9)) '() '(1 8))
                                       (ast-lit 1 '(1 12)))
                                 '(1 8))
                      (ast-lit (void) L)
                      L)
              "when => (if a (begin ...) (void))")

(check-equal? (parse-str "(unless a 1)")
              (ast-if (ast-var 'a '(1 8)) (ast-lit (void) L) (ast-lit 1 '(1 10)) L)
              "unless => (if a (void) ...)")

(check-true (parse-fails? "(when a)") "when needs a body")

;; --- and / or ----------------------------------------------------------------------

(check-equal? (parse-str "(and)") (ast-lit #t L))
(check-equal? (parse-str "(and a)") (ast-var 'a '(1 5)))
(check-equal? (parse-str "(and a b)")
              (ast-if (ast-var 'a '(1 5)) (ast-var 'b '(1 7)) (ast-lit #f L) L)
              "and => (if a b #f)")

(check-equal? (parse-str "(or)") (ast-lit #f L))
(check-equal? (parse-str "(or a)") (ast-var 'a '(1 4)))
;; or => (let ([tmp a]) (if tmp tmp b))
(check-match (parse-str "(or a b)")
             (ast-call (ast-lambda (list t)
                                   (ast-if (ast-var t1 _) (ast-var t2 _) (ast-var 'b '(1 6)) _)
                                   _)
                       (list (ast-var 'a '(1 4)))
                       _)
             (and (eq? t t1) (eq? t t2)))

(check-false (equal? (parse-str "(or a b)") (parse-str "(or a b)"))
             "each or gets a fresh temp name, so temps can never shadow each other")

;; --- a whole file that uses them, so the parser can run on real homework --------

(check-not-exn
 (lambda ()
   (parse-src-file
    (string-append
     "#lang racket\n"
     "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))\n"
     "(define (sum lst) (let loop ([l lst] [acc 0])\n"
     "  (cond [(null? l) acc] [else (loop (cdr l) (+ acc (car l)))])))\n"
     "(define (grade s) (cond [(and (>= s 90) (<= s 100)) 'A] [(or (< s 0) (> s 100)) 'bad] [else 'other]))\n"
     "(let* ([a 1] [b (+ a 1)]) (when (> b a) (displayln b)))\n")))
 "a realistic file with let, named let, cond, and, or, when parses")

;; =============================================================================
;; Parse errors with location (#4)
;; =============================================================================

;; the bad form's own loc, and a message that starts with line:col
(let ([e (parse-error-of (lambda () (parse-str "(if x)")))])
  (check-true (exn:fail:parse? e) "(if x) raises a parse error")
  (check-equal? (exn:fail:parse-loc e) '(1 0))
  (check-true (string-prefix? (exn-message e) "1:0: if expects"))
  (check-true (string-contains? (exn-message e) "in: (if x)")
              "the message shows the bad form"))

;; a bad form nested inside a good one points at the inner form, not the outer
(let ([e (parse-error-of (lambda () (parse-str "(define (f)\n  (if x))")))])
  (check-equal? (exn:fail:parse-loc e) '(2 2) "points at the (if x) on line 2"))

(let ([e (parse-error-of (lambda () (parse-str "(let ([x 1] [2 y]) x)")))])
  (check-equal? (exn:fail:parse-loc e) '(1 12) "points at the bad [2 y] binding"))

(let ([e (parse-error-of (lambda () (parse-str "(cond [a 1] [else 2] [b 3])")))])
  (check-equal? (exn:fail:parse-loc e) '(1 12) "points at the else clause that is not last"))

;; text the reader cannot read at all (a missing close paren) is a parse error too
(let ([e (parse-error-of (lambda () (parse-src-file "#lang racket\n(define x 1)\n(define (f y)\n  (+ y 1)\n")))])
  (check-true (exn:fail:parse? e) "a missing ) is a parse error, not a crash")
  (check-true (list? (exn:fail:parse-loc e)) "and it has a location"))

;; parse errors are exn:fail, so main.rkt's (with-handlers ([exn:fail? ...])) catches them
(check-true (exn:fail? (parse-error-of (lambda () (parse-str "(lambda (x))")))))

;; the good case: valid code raises nothing
(check-false (parse-error-of (lambda () (parse-str "(if x 1 2)"))))
(check-false (parse-error-of (lambda () (parse-src-file "#lang racket\n(define (f y) (+ y 1))\n"))))

;; =============================================================================
;; Splicing begin at the top level and in bodies
;; A (begin ...) in a sequence is flattened into it, like Racket does, so its
;; defines are ordinary top-level / internal defines that scope.rkt binds.
;; =============================================================================

(check-equal? (parse-src-file "(begin (define a 1) (define b 2))\n(+ a b)\n")
              (list (ast-define 'a (ast-lit 1 '(1 17)) '(1 7))
                    (ast-define 'b (ast-lit 2 '(1 30)) '(1 20))
                    (ast-call (ast-var '+ '(2 1))
                              (list (ast-var 'a '(2 3)) (ast-var 'b '(2 5)))
                              '(2 0)))
              "a top-level begin is spliced into the file's forms")

(check-equal? (length (parse-src-file "(begin (begin (define a 1)) (begin))\na\n"))
              2
              "nested and empty top-level begins splice too")

(check-equal? (parse-str "(lambda () (begin (define a 1) a))")
              (ast-lambda '()
                          (ast-begin (list (ast-define 'a (ast-lit 1 '(1 28)) '(1 18))
                                           (ast-var 'a '(1 31)))
                                     '(1 18))
                          '(1 0))
              "a begin directly in a body is spliced into the body")

(check-equal? (parse-str "(if c (begin a b) d)")
              (ast-if (ast-var 'c '(1 4))
                      (ast-begin (list (ast-var 'a '(1 13)) (ast-var 'b '(1 15))) '(1 6))
                      (ast-var 'd '(1 18))
                      '(1 0))
              "a begin used as an expression stays an ast-begin")

(check-true (parse-fails? "(lambda () (begin))") "a body that splices to nothing has no body")

;; --- for loops (#24): a for is the let that binds its loop variables ---------

;; (for ([x xs]) x) => ((lambda (x) x) xs), located at the clause
(check-equal? (parse-str "(for ([x xs]) x)")
              (ast-call (ast-lambda '(x) (ast-var 'x '(1 14)) '(1 6))
                        (list (ast-var 'xs '(1 9)))
                        '(1 6)))

;; plain for: both sequences are outside the lambda (one let)
(check-match (parse-str "(for/list ([x xs] [y ys]) (+ x y))")
             (ast-call (ast-lambda '(x y) (ast-call (ast-var '+ _) _ _) _)
                       (list (ast-var 'xs _) (ast-var 'ys _))
                       _))

;; for*: one let per clause, so the second sequence sees x
(check-match (parse-str "(for*/list ([x xs] [y x]) y)")
             (ast-call (ast-lambda '(x)
                                   (ast-call (ast-lambda '(y) (ast-var 'y _) _)
                                             (list (ast-var 'x _))
                                             _)
                                   _)
                       (list (ast-var 'xs _))
                       _))

;; a #:when guard runs inside the loop variables bound so far
(check-match (parse-str "(for ([x xs] #:when (odd? x)) x)")
             (ast-call (ast-lambda '(x)
                                   (ast-begin (list (ast-call (ast-var 'odd? _) (list (ast-var 'x _)) _)
                                                    (ast-var 'x _))
                                              _)
                                   _)
                       (list (ast-var 'xs _))
                       _))

;; [(k v) seq] binds both names; the extra name gets a placeholder argument
(check-match (parse-str "(for ([(k v) h]) v)")
             (ast-call (ast-lambda '(k v) (ast-var 'v _) _)
                       (list (ast-var 'h _) (ast-lit #f _))
                       _))

;; for/fold binds its accumulators around the loop; #:result sees them
(check-match (parse-str "(for/fold ([acc 0] #:result acc) ([x xs]) (+ acc x))")
             (ast-call (ast-lambda '(acc)
                                   (ast-begin (list (ast-call (ast-lambda '(x) _ _)
                                                              (list (ast-var 'xs _))
                                                              _)
                                                    (ast-var 'acc _))
                                              _)
                                   _)
                       (list (ast-lit 0 _))
                       _))

(check-true (parse-fails? "(for (x) x)") "a for clause must be [name sequence]")
(check-true (parse-fails? "(for ([x xs]))") "a for needs a body")

;; --- match (#24): each clause is a let of its pattern variables --------------

(check-equal? (parse-str "(match e [(list a b) a] [_ 0])")
              (ast-begin (list (ast-var 'e '(1 7))
                               (ast-call (ast-lambda '(a b) (ast-var 'a '(1 21)) '(1 9))
                                         (list (ast-lit #f '(1 9)) (ast-lit #f '(1 9)))
                                         '(1 9))
                               (ast-lit 0 '(1 27)))
                         '(1 0)))

;; expressions in a pattern are checked outside the clause; ... binds nothing
(check-match (parse-str "(match e [(? number? n) n] [(app f (list xs ...)) xs])")
             (ast-begin (list (ast-var 'e _)
                              (ast-var 'number? _)
                              (ast-call (ast-lambda '(n) _ _) _ _)
                              (ast-var 'f _)
                              (ast-call (ast-lambda '(xs) _ _) _ _))
                        _))

;; quasipatterns bind only the unquoted names; quoted symbols are literals
(check-match (parse-str "(match e [`(lambda (,x) ,body) body] ['done 1])")
             (ast-begin (list (ast-var 'e _)
                              (ast-call (ast-lambda '(x body) (ast-var 'body _) _) _ _)
                              (ast-lit 1 _))
                        _))

;; a #:when guard sees the pattern variables
(check-match (parse-str "(match e [(cons a d) #:when (null? d) a])")
             (ast-begin (list (ast-var 'e _)
                              (ast-call (ast-lambda '(a d)
                                                    (ast-begin (list (ast-call (ast-var 'null? _) _ _)
                                                                     (ast-var 'a _))
                                                               _)
                                                    _)
                                        _ _))
                        _))

(check-true (parse-fails? "(match)") "match needs an expression")
(check-true (parse-fails? "(match e [x])") "a match clause needs a body")
