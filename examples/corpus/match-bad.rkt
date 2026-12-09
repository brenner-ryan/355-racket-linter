#lang racket
;; match: c is unbound in a clause, strng? is a typo, h and s are never used.
(define (area shape)
  (match shape
    [(list 'rect w h) (* w c)]
    [(? strng? s) 0]
    [_ 0]))

(area '(rect 2 3))
