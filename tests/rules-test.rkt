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

;helper function : it checks if run-rules flag this tree with the rule id
(define(flagged? rule-id tree)
  (for/or ([d (run-rules all-rules (list tree))])
  (eq? (diagnostic-rule-id d) rule-id)))

(check-equal? (run-rules '() ex-program) '()
              "no rules should give no warnings")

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
  (check-true  (flagged? 'redundant-lambda ex-eta-lambda))
  (check-false (flagged? 'redundant-lambda ex-multi-body-lambda)))

(test-case "rule 5: constant-if"
  (check-true  (flagged? 'constant-if ex-constant-if))
  (check-false (flagged? 'constant-if ex-if-true-false)))