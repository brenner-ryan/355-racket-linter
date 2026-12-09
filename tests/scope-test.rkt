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
              (list (diagnostic 'unbound-var 'warning "x is unbound" '(2 4)))
              "the sample program: x unbound, y unused (top-level unused not reported)")
(check-equal? (check-scope (list ex-multi-body-lambda)) '()
              "display is a builtin and x is used, so nothing to report")

;; ---- unbound-var ----
(check-equal? (check-scope (list ex-unbound-use))
              (list (diagnostic 'unbound-var 'warning "h is unbound" '(1 1))
                    (diagnostic 'unbound-var 'warning "z is unbound" '(1 3)))
              "both h and z are free in (h z)")
(check-equal? (ids (list (call (v '+) (n 1) (n 2)))) '()
              "builtin + is not unbound")
(check-equal? (ids (list (call (v 'exn:fail?) (n 1)))) '()
              "exn:fail? builtin is not unbound")
(check-equal? (ids (list (call (v 'exn:break?) (n 1)))) '()
              "exn:break? builtin is not unbound")
(check-equal? (ids (list (call (v 'check-equal?) (n 1) (n 1))
                         (call (v 'test-case) (n "t") (call (v 'check-true) (n #t)))))
              '()
              "rackunit names are builtins, since the parser skips (require rackunit) (#24)")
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

;; ---- explicit builtin checks (issue #16, #18) ----
(check-equal? (ids (list (call (v 'sqr) (n 2)))) '()
              "sqr is a builtin")
(check-equal? (ids (list (call (v 'cons?) (n 1)))) '()
              "cons? is a builtin")
(check-equal? (ids (list (call (v 'symbol=?) (n 1) (n 2)))) '()
              "symbol=? is a builtin")
(check-equal? (ids (list (call (v 'string-append*) (n "a") (n "b")))) '()
              "string-append* is a builtin")
(check-equal? (ids (list (call (v 'exn:fail?) (n 1)))) '()
              "exn:fail? is a builtin")
(check-equal? (ids (list (call (v 'with-handlers) (v 'handlers) (v 'body)))) '(unbound-var unbound-var)
              "with-handlers is a builtin; only its args are unbound")
(check-equal? (ids (list (call (v 'parameterize) (v 'bindings) (v 'body)))) '(unbound-var unbound-var)
              "parameterize is a builtin; only its args are unbound")

;; ---- unused-var ----
(check-equal? (check-scope (list ex-unused-define))
              '()
              "the sample unused define (top-level) is not reported")
(check-equal? (ids (list (def 'y (n 5)) (call (v 'display) (v 'y)))) '()
              "a used top-level define is not reported")
(check-equal? (ids (list (def 'loop (lam '(k) (call (v 'loop) (v 'k))))))
              '()
              "a reference inside its own value does not count (top-level)")
(check-equal? (ids (list (def '_scratch (n 1)) (def 'main (lam '() (n 2))))) '()
              "_names and main are exempt")
(check-equal? (ids (list (def 'a (n 1)) (def 'a (n 2)))) '()
              "a name defined twice and never used is not reported (top-level)")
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

;; ---- top-level program with provide + module+ test (no unused warnings) ----
(check-equal? (ids (list (def 'exported-fn (lam '(x) (v 'x))) (def 'unused-internal (n 1))))
              '()
              "top-level provide-style program: no unused warnings for top-level defines")

;; ---- internal define still warns unused ----
(check-equal? (ids (list (lam '() (seq (def 'internal-unused (n 1)) (n 2))))) '(unused-var)
              "internal define still warns unused")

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
              "a let-style binding with different init shadows")
(check-equal? (ids (list (lam '(_ ) (lam '(_ ) (n 1))))) '()
              "a bare _ never counts as shadowing")
(check-equal? (ids (list (def 'a (n 1)) (def 'a (n 2)) (v 'a))) '()
              "defining a top-level name twice is not shadowing")

;; ---- shadowing: same-name init (Yohann c) ----
(check-equal? (ids (list (lam '(xs) (let1 'xs (v 'xs) (v 'xs))))) '()
              "let-style binding with same-name init (xs xs) does not shadow")
(check-equal? (ids (list (lam '(x) (let1 'x (v 'x) (v 'x))))) '()
              "let-style binding with same-name init (x x) does not shadow")
(check-equal? (ids (list (lam '(outer) (let1 'inner (v 'outer) (v 'inner))))) '()
              "let-style binding with different-name init does not shadow outer")
(check-equal? (check-scope (list (lam '(xs) (let1 'xs (n 1) (v 'xs) '(3 4)))))
              (list (diagnostic 'shadowing 'warning "xs shadows an outer binding of xs" '(3 4)))
              "let-style binding with different init (1) under outer xs still warns")

;; ---- named-let shadowing and unused (issue #355) ----
;; The parser desugars (let loop ([xs xs]) body) to:
;; (define outer (lambda (xs) ((lambda () (begin (define loop (lambda (xs) body)) (loop xs))))))
;; The inner lambda param 'xs' shadows outer 'xs' but init is the outer 'xs', so no shadow warning.
;; The internal define 'loop' is used by the call (loop xs), so no unused warning.
(define (named-let-ast)
  (define loc '(1 0))
  (define (v n [l loc]) (ast-var n l))
  (define (n k) (ast-lit k loc))
  (define (call f . args) (ast-call f args loc))
  (define (lam params body) (ast-lambda params body loc))
  (define (seq . es) (ast-begin es loc))
  (define (def name value [l loc]) (ast-define name value l))
  ;; loop body: (if (cons? xs) (loop (cdr xs)) 0) simplified to just use loop and xs
  (define loop-body (seq (call (v 'loop) (call (v 'cdr) (v 'xs))) (n 0)))
  (define loop-lambda (lam '(xs) loop-body))
  (define middle-body (seq (def 'loop loop-lambda) (call (v 'loop) (v 'xs))))
  (define middle-lambda (lam '() middle-body))
  (define outer-lambda (lam '(xs) (call middle-lambda)))
  (def 'outer outer-lambda))

(check-equal? (check-scope (list (named-let-ast))) '()
              "named-let [xs xs]: no shadow warning for inner xs, no unused warning for loop")

;; Plain let control case: (let ([xs 1]) ...) under outer xs should still warn
(check-equal? (check-scope (list (lam '(xs) (let1 'xs (n 1) (v 'xs) '(3 4)))))
              (list (diagnostic 'shadowing 'warning "xs shadows an outer binding of xs" '(3 4)))
              "plain let with different init (1) under outer xs still warns")

;; ---- duplicate params ----
(check-equal? (ids (list (lam '(x x) (v 'x)))) '(duplicate-param)
              "duplicate param x is reported")
(check-equal? (ids (list (lam '(x y x) (v 'x)))) '(duplicate-param)
              "the second x is a duplicate")
(check-equal? (filter (lambda (r) (eq? r 'duplicate-param)) (ids (list (def 'g (lam '(y y) (v 'y))))))
              '(duplicate-param)
              "duplicate params in a define's lambda are reported")

;; ---- arity-mismatch ----
;; only the arity diagnostics, for tests where other checks also fire
(define (arity-ids program)
  (filter (lambda (r) (eq? r 'arity-mismatch)) (ids program)))

(define def-f2 (def 'f (lam '(a b) (call (v '+) (v 'a) (v 'b)))))

(check-equal? (check-scope (list def-f2 ex-call-f))
              (list (diagnostic 'arity-mismatch 'warning
                                "f expects 2 arguments but got 3" '(1 0)))
              "ex-call-f passes 3 args to a 2-param f, reported at the call")
(check-equal? (ids (list def-f2 (call (v 'f) (n 1) (n 2)))) '()
              "right number of args is fine")
(check-equal? (msgs (list (def 'one (lam '(a) (v 'a))) (call (v 'one))))
              '("one expects 1 argument but got 0")
              "singular wording for one param")
(check-equal? (ids (list (call (v 'f) (n 1) (n 2) (n 3)) def-f2)) '(arity-mismatch)
              "a call before the define is still checked")
(check-equal? (arity-ids (list def-f2 (lam '(f) (call (v 'f) (n 1))))) '()
              "a param named f hides the define, so no arity is known")
(check-equal? (arity-ids (list def-f2
                               (lam '() (seq (def 'f (n 1)) (call (v 'f) (n 1))))))
              '()
              "an internal define of f hides it, arity not reported")
(check-equal? (ids (list def-f2 (def 'f (lam '(a) (v 'a))) (call (v 'f) (n 1))))
              '()
              "a name defined twice has unknown arity")
(check-equal? (ids (list (call (v 'map) (v 'car)))) '()
              "builtins are never reported")
(check-equal? (ids (list (lam '(g) (call (v 'g) (n 1) (n 2))))) '()
              "calling a param is never reported")
(check-equal? (ids (list (lam '() (seq (def 'h (lam '(a) (v 'a)))
                                        (call (v 'h) (n 1) (n 2))))))
              '(arity-mismatch)
              "an internal function define is checked too")
(check-equal? (msgs (list (call (lam '(a b) (call (v '+) (v 'a) (v 'b))) (n 1))))
              '("anonymous lambda expects 2 arguments but got 1")
              "a call on a literal lambda compares args with params")
(check-equal? (ids (list (call (lam '(a) (v 'a)) (n 1)))) '()
              "a literal lambda called correctly is fine")
(check-equal? (ids (list (def 'f (lam '(a) (v 'a)))
                          (call (v 'f) (call (v 'f) (n 1) (n 2)))))
              '(arity-mismatch)
              "an inner bad call is reported once")

;; ---- sample fixture ----
(check-equal? (msgs (list ex-eta-lambda)) '("g is unbound")
              "ex-eta-lambda: x is used, its callee g is unbound, the param is not reported")

;; ---- unused-var: mutual recursion ----
(define (ev-od) ; ev? and od? call each other
  (list (def 'ev? (lam '(k) (call (v 'od?) (v 'k))) '(1 0))
        (def 'od? (lam '(k) (call (v 'ev?) (v 'k))) '(2 0))))
(check-equal? (ids (ev-od)) '()
              "two defines that only call each other are not unused (top-level)")
(check-equal? (ids (append (ev-od) (list (call (v 'ev?) (n 1))))) '()
              "a top-level call to one of them makes both used")
(check-equal? (ids (append (ev-od) (list (def 'main (lam '() (call (v 'od?) (n 1)))))))
              '()
              "main reaches them, so both are used")
(check-equal? (ids (list (def 'helper (lam '() (n 1)) '(1 0))
                          (def 'dead (lam '() (call (v 'helper))) '(2 0))))
              '()
              "a helper only called by an unused define is not unused (top-level)")
