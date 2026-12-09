#lang racket
;; for: loop variables and accumulators are bound in the body; for* nests.
(define (sum-all xs)
  (for/fold ([acc 0]) ([x xs])
    (+ acc x)))

(define (pairs xs)
  (for*/list ([x xs] [y x])
    y))

(sum-all '(1 2))
(pairs '((1)))
