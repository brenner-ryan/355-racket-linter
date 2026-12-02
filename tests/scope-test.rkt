#lang racket
;; tests/scope-test.rkt — Ryan's tests for scope.rkt.
;;
;; These use the hand-built trees in examples/sample-asts.rkt, so they run today
;; without parse.rkt. Each check wants one case that WARNS and one that does not.
;; They are commented out until check-scope is built — uncomment as you go.

(require rackunit
         "../common.rkt"
         "../scope.rkt"
         "../examples/sample-asts.rkt")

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
