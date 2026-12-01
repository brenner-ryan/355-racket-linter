#lang racket
;; tests/main-test.rkt — Drew's tests for main.rkt reporting.
;; Check formatting, sort order, and exit behavior once they are built.

(require rackunit
         "../common.rkt")

;; (check-equal?
;;  (format-diagnostic (diagnostic 'unbound-var 'warning "x is unbound" '(12 4)))
;;  "input.rkt:12:4: warning: x is unbound  [unbound-var]")

(void)
