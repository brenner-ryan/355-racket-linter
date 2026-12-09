#lang racket
;; for: total is unbound, acc is never used, a plain for cannot see x in [y x].
(define (sum-all xs)
  (for/fold ([acc 0]) ([x xs])
    (+ total x)))

(define (pairs xs)
  (for/list ([x xs] [y x])
    y))

(sum-all '(1 2))
(pairs '((1)))
