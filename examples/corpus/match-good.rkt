#lang racket
;; match: pattern variables are bound in their clause, guards included.
(define (area shape)
  (match shape
    [(list 'rect w h) (* w h)]
    [(list 'circle r) #:when (positive? r) (* 3 r r)]
    [`(square ,s) (* s s)]
    [_ 0]))

(area '(rect 2 3))
