#lang racket
;; arity-mismatch: square takes one argument but is called with two.
(define (square n)
  (* n n))

(square 3 4)
