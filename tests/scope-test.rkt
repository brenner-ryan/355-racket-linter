#lang racket
;; tests/scope-test.rkt — Ryan's tests for scope.rkt.
;;
;; These will use the hand-built trees in examples/sample-asts.rkt, which arrive
;; with the shared structs in PR #1. Until then the real imports are commented
;; out so the suite stays green on main. Restore them in your first scope PR.
;;
;; (require rackunit
;;          "../common.rkt"
;;          "../scope.rkt"
;;          "../examples/sample-asts.rkt")
;;
;; Example of the shape your tests will take once check-scope works:
;;
;; (check-true
;;  (for/or ([d (check-scope (list ex-unbound-use))])
;;    (eq? (diagnostic-rule-id d) 'unbound-var))
;;  "z in (h z) should be reported as unbound")
;;
;; (check-equal?
;;  (check-scope '())
;;  '()
;;  "empty program has no diagnostics")

(void) ; placeholder so the file runs clean before any tests are written
