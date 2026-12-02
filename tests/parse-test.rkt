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
  (with-handlers ([exn:fail:syntax? (lambda (e) #t)])
    (parse-str src)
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

;; --- bad or not-yet-supported syntax fails with a syntax error ----------------
;; (#4 replaces these with the linter's own located parse error.)

(check-true (parse-fails? "(if x)") "if without an else branch")
(check-true (parse-fails? "(lambda (x))") "lambda without a body")
(check-true (parse-fails? "(define)") "empty define")
(check-true (parse-fails? "()") "empty application")
(check-true (parse-fails? "(lambda args args)") "rest args have no node yet")
(check-true (parse-fails? "(let ([x 1]) x)") "let waits for the desugaring in #3")
(check-true (parse-fails? "(cond [else 1])") "cond waits for the desugaring in #3")
