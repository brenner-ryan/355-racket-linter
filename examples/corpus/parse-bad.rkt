#lang racket
;; parse error: an if needs a test, a then branch and an else branch.
(define (f x) (if x))
(f 1)
