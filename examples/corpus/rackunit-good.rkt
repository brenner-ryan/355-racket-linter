#lang racket
;; rackunit names (check-equal?, test-case, ...) are not unbound.
(require rackunit)

(define (double x) (* 2 x))

(check-equal? (double 2) 4)
(check-true (even? (double 3)))
(test-case "double" (check-false (odd? (double 1))))
