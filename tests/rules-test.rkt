#lang racket
;; tests/rules-test.rkt — Eni's tests for rules.rkt.
;;
;; These will use the hand-built trees in examples/sample-asts.rkt, which arrive
;; with the shared structs in PR #1. Until then the real imports are commented
;; out so the suite stays green on main. Restore them in your first rules PR.
;;
;; (require rackunit
;;          "../common.rkt"
;;          "../rules.rkt"
;;          "../examples/sample-asts.rkt")
;;
;; (check-true
;;  (for/or ([d (run-rules all-rules (list ex-if-true-false))])
;;    (eq? (diagnostic-rule-id d) 'if-true-false))
;;  "(if x #t #f) should be flagged as simplifiable to x")

(void)
