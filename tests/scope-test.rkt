#lang racket
;; tests/scope-test.rkt: Ryan's tests for scope.rkt.
;;
;; The trees are built by hand (small helpers below) or taken from
;; examples/sample-asts.rkt, so these run without parse.rkt. Each check has a
;; case that warns and a case that does not.

(require rackunit
         "../common.rkt"
         "../scope.rkt"
         "../examples/sample-asts.rkt")

;; ---- helpers: short constructors, the loc is fixed unless a test cares ----
(define loc '(1 0))
(define (v n [l loc])      (ast-var n l))
(define (n k)              (ast-lit k loc))
(define (call f . args)    (ast-call f args loc))
(define (lam params body)  (ast-lambda params body loc))
(define (seq . es)         (ast-begin es loc))
(define (def name value [l loc]) (ast-define name value l))
;; (let ([x e] ...) body) as the parser desugars it
(define (let1 x e body [l loc]) (ast-call (ast-lambda (list x) body loc) (list e) l))

(define (ids program) (map diagnostic-rule-id (check-scope program)))
(define (msgs program) (map diagnostic-message (check-scope program)))

;; ---- general ----
(check-equal? (check-scope '()) '() "empty program has no diagnostics")
(check-equal? (check-scope ex-program)
              (list (diagnostic 'unbound-var 'warning "x is unbound" '(2 4))
                    (diagnostic 'unused-var 'warning "y is defined but never used" '(1 0)))
              "the sample program: x unbound, y unused")
(check-equal? (check-scope (list ex-multi-body-lambda)) '()
              "display is a builtin and x is used, so nothing to report")

;; ---- unbound-var ----
(check-equal? (check-scope (list ex-unbound-use))
              (list (diagnostic 'unbound-var 'warning "h is unbound" '(1 1))
                    (diagnostic 'unbound-var 'warning "z is unbound" '(1 3)))
              "both h and z are free in (h z)")
(check-equal? (ids (list (call (v '+) (n 1) (n 2)))) '()
              "builtin + is not unbound")
(check-equal? (ids (list (def 'a (n 1)) (call (v 'list) (v 'a)))) '()
              "a top-level define is in scope")
(check-equal? (ids (list (def 'f (lam '() (call (v 'g))))
                         (def 'g (lam '() (n 1)))
                         (call (v 'f))))
              '()
              "forward reference to a later top-level define is fine")
(check-equal? (ids (list (def 'loop (lam '(k) (call (v 'loop) (v 'k))))
                         (call (v 'loop) (n 1))))
              '()
              "a define sees itself (recursion)")
(check-equal? (ids (list (lam '(x) (v 'y)))) '(unbound-var)
              "y is not a param of the lambda, so it is unbound")
(check-equal? (ids (list (call (lam '(x) (v 'x)) (n 1)) (v 'x))) '(unbound-var)
              "a param is not visible outside its lambda")
(check-equal? (ids (list (lam '(f) (seq (def 'h (lam '() (v 'h))) (call (v 'h))))))
              '()
              "an internal define is bound in its body and sees itself")
(check-equal? (ids (list (lam '() (seq (call (v 'later)) (def 'later (lam '() (n 1)))))))
              '()
              "internal defines are all bound before the body runs (letrec*)")

;; ---- unused-var ----
(check-equal? (check-scope (list ex-unused-define))
              (list (diagnostic 'unused-var 'warning "y is defined but never used" '(1 0)))
              "the sample unused define is reported at the define")
(check-equal? (ids (list (def 'y (n 5)) (call (v 'display) (v 'y)))) '()
              "a used top-level define is not reported")
(check-equal? (ids (list (def 'loop (lam '(k) (call (v 'loop) (v 'k))))))
              '(unused-var)
              "a reference inside its own value does not count")
(check-equal? (ids (list (def '_scratch (n 1)) (def 'main (lam '() (n 2))))) '()
              "_names and main are exempt")
(check-equal? (ids (list (def 'a (n 1)) (def 'a (n 2)))) '(unused-var)
              "a name defined twice and never used is reported once")
(check-equal? (ids (list (lam '() (seq (def 'tmp (n 1)) (n 2))))) '(unused-var)
              "an unused internal define warns")
(check-equal? (ids (list (lam '() (seq (def 'tmp (n 1)) (v 'tmp))))) '()
              "a used internal define does not warn")
(check-equal? (msgs (list (let1 'x (n 1) (n 2))))
              '("x is defined but never used")
              "let-style param never used warns")
(check-equal? (ids (list (let1 'x (n 1) (v 'x)))) '()
              "let-style param that is used does not warn")
(check-equal? (ids (list (lam '(x) (n 1)))) '()
              "an unused param of an ordinary lambda is not reported")
(check-equal? (ids (list (let1 '_ (n 1) (n 2)))) '()
              "a let-style param starting with _ is exempt")
(check-equal? (ids (list (let1 'x (n 1) (lam '(y) (v 'x))))) '()
              "a use inside a nested lambda counts as a use (closure)")
(check-equal? (ids (list (def 'g (n 1)) (def 'f (lam '() (v 'g))) (call (v 'f)))) '()
              "a top-level define used only inside a function body counts")

;; ---- shadowing ----
(check-equal? (msgs (list (lam '(x) (lam '(x) (v 'x)))))
              '("x shadows an outer binding of x")
              "a nested lambda param with the same name shadows")
(check-equal? (ids (list (lam '(x) (v 'x)) (lam '(x) (v 'x)))) '()
              "sibling lambdas reusing a name do not shadow")
(check-equal? (ids (list (def 'x (n 1)) (lam '(x) (v 'x)) (v 'x))) '(shadowing)
              "a param that hides a top-level define shadows")
(check-equal? (ids (list (lam '(list) (v 'list)))) '()
              "shadowing a builtin is not reported")
(check-equal? (ids (list (lam '(x) (seq (def 'x (n 2)) (v 'x))))) '(shadowing)
              "an internal define that hides a param shadows")
(check-equal? (check-scope (list (lam '(x) (let1 'x (n 1) (v 'x) '(3 4)))))
              (list (diagnostic 'shadowing 'warning "x shadows an outer binding of x" '(3 4)))
              "a let-style binding is reported at the call")
(check-equal? (ids (list (lam '(_) (lam '(_) (n 1))))) '()
              "a bare _ never counts as shadowing")
(check-equal? (ids (list (def 'a (n 1)) (def 'a (n 2)) (v 'a))) '()
              "defining a top-level name twice is not shadowing")
