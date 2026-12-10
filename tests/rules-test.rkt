#lang racket
;; tests/rules-test.rkt — Eni's tests for rules.rkt.
;;
;; Uses the hand-built trees in examples/sample-asts.rkt. One warn + one no-warn
;; per rule. Uncomment as run-rules and the rules come to life.

(require rackunit
         "../common.rkt"
         "../rules.rkt"
         "../examples/sample-asts.rkt")

;extra examples not in sample-asts.rkt
; source: (if x #f #t)
(define ex-if-false-true
  (ast-if (ast-var 'x '(1 4)) (ast-lit #f '(1 6)) (ast-lit #t '(1 9)) '(1 0)))

; source: (not (not x))
(define ex-not-not
  (ast-call (ast-var 'not '(1 1))
            (list (ast-call (ast-var 'not '(1 6)) (list (ast-var 'x '(1 10))) '(1 5)))
            '(1 0)))

; source: (not x)  <- only one not, should NOT warn
(define ex-single-not
  (ast-call (ast-var 'not '(1 1)) (list (ast-var 'x '(1 5))) '(1 0)))

; source: (if x 5 5)
(define ex-redundant-if
  (ast-if (ast-var 'x '(1 4)) (ast-lit 5 '(1 6)) (ast-lit 5 '(1 8)) '(1 0)))

; source: (if #t a b)
(define ex-constant-if
  (ast-if (ast-lit #t '(1 4)) (ast-var 'a '(1 7)) (ast-var 'b '(1 9)) '(1 0)))

(check-equal? (run-rules '() ex-program) '()
              "no rules should give no warnings")

(check-equal? (length (run-rules all-rules ex-program)) 1
              "ex-program has one style problem, the if on line 2")

; source: (map (lambda (x) (g x)) xs)   <- lambda passed as an argument, should warn
(define ex-map-eta
  (ast-call (ast-var 'map '(1 1))
            (list ex-eta-lambda (ast-var 'xs '(1 25)))
            '(1 0)))

; source: (let ([x 5]) (g x))  <- parser turns it into ((lambda (x) (g x)) 5), should NOT warn
(define ex-let-call
  (ast-call ex-eta-lambda
            (list (ast-lit 5 '(1 9)))
            '(1 0)))

; source: (define (loop x) (loop x))   <- recursion, should NOT warn
(define ex-recursive-define
  (ast-define 'loop
              (ast-lambda '(x) (ast-call (ast-var 'loop '(1 21)) (list (ast-var 'x '(1 26))) '(1 20)) '(1 8))
              '(1 0)))

; source: (define (wrap y) (add1 y))   <- one-argument helper, should NOT warn
(define ex-helper-define
  (ast-define 'wrap
              (ast-lambda '(y) (ast-call (ast-var 'add1 '(1 18)) (list (ast-var 'y '(1 23))) '(1 17)) '(1 8))
              '(1 0)))

; source: (map (lambda (x) (x x)) xs)   <- calls its own parameter, should NOT warn
(define ex-self-apply
  (ast-call (ast-var 'map '(1 1))
            (list (ast-lambda '(x) (ast-call (ast-var 'x '(1 18)) (list (ast-var 'x '(1 20))) '(1 17)) '(1 5))
                  (ast-var 'xs '(1 24)))
            '(1 0)))
; source: (not x y)   <- ~ takes 1, given 2
(define ex-not-two-args
  (ast-call (ast-var 'not '(1 1)) (list (ast-var 'x '(1 5)) (ast-var 'y '(1 7))) '(1 0)))

; source: (cons 1)    <- cons takes 2, given 1
(define ex-cons-one-arg
  (ast-call (ast-var 'cons '(1 1)) (list (ast-lit 1 '(1 6))) '(1 0)))

; source: (define (g car) (car 1 2))   <- car is the parameter here, should NOT warn
(define ex-car-param
  (ast-define 'g
              (ast-lambda '(car) (ast-call (ast-var 'car '(1 17)) (list (ast-lit 1 '(1 21)) (ast-lit 2 '(1 23))) '(1 16)) '(1 8))
              '(1 0)))

; source: (let ([cdr list]) (cdr lst lst))   <- parser gives ((lambda (cdr) (cdr lst lst)) list), should NOT warn
(define ex-cdr-let
  (ast-call (ast-lambda '(cdr) (ast-call (ast-var 'cdr '(1 19)) (list (ast-var 'lst '(1 23)) (ast-var 'lst '(1 27))) '(1 18)) '(1 0))
            (list (ast-var 'list '(1 12)))
            '(1 0)))

; source: (define (null? a b) (and a b))  then  (null? 1 2)   <- user's own null? takes 2, should NOT warn
(define ex-own-null
  (list (ast-define 'null?
                    (ast-lambda '(a b) (ast-call (ast-var 'and '(1 21)) (list (ast-var 'a '(1 25)) (ast-var 'b '(1 27))) '(1 20)) '(1 8))
                    '(1 0))
        (ast-call (ast-var 'null? '(2 1)) (list (ast-lit 1 '(2 7)) (ast-lit 2 '(2 9))) '(2 0))))

;helper function : it checks if run-rules flag this tree with the rule id
(define(flagged? rule-id tree)
  (for/or ([d (run-rules all-rules (list tree))])
  (eq? (diagnostic-rule-id d) rule-id)))

(test-case "rule 1: if-true-false / if-false-true"
  (check-true  (flagged? 'if-true-false ex-if-true-false))
  (check-false (flagged? 'if-true-false ex-if-false-true))
  (check-true  (flagged? 'if-false-true ex-if-false-true))
  (check-false (flagged? 'if-false-true ex-if-true-false)))

(test-case "rule 2: not-not -> value"
   (check-true (flagged? 'not-not ex-not-not)
               "(not(not x)) should be flagged as simplifiable to x")
     (check-false (flagged? 'not-not ex-single-not)
                "(not x) should not be flagged"))

(test-case "rule 3: redundant-if"
  (check-true  (flagged? 'redundant-if ex-redundant-if))
  (check-false (flagged? 'redundant-if ex-if-true-false)))

(test-case "rule 4: redundant-lambda"
  (check-true  (flagged? 'redundant-lambda ex-map-eta))
  (check-false (flagged? 'redundant-lambda ex-let-call))
  (check-false (flagged? 'redundant-lambda ex-recursive-define))
  (check-false (flagged? 'redundant-lambda ex-helper-define))
  (check-false (flagged? 'redundant-lambda ex-self-apply))
  (check-equal? (map diagnostic-message (run-rules all-rules (list ex-map-eta)))
                '("(lambda (x) (g x)) can be simplified to g")))

(test-case "rule 5: constant-if"
  (check-true  (flagged? 'constant-if ex-constant-if))
  (check-false (flagged? 'constant-if ex-if-true-false)))

(test-case "rule 6: builtin-arity"
  (check-true  (flagged? 'builtin-arity ex-not-two-args))
  (check-true  (flagged? 'builtin-arity ex-cons-one-arg))
  (check-false (flagged? 'builtin-arity ex-single-not))
  (check-false (flagged? 'builtin-arity ex-call-f))
  (check-false (flagged? 'builtin-arity ex-car-param))
  (check-false (flagged? 'builtin-arity ex-cdr-let))
  (check-equal? (run-rules all-rules ex-own-null) '())
  (check-equal? (map diagnostic-message (run-rules all-rules (list ex-not-two-args)))
                '("not expects 1 argument(s), given 2")))