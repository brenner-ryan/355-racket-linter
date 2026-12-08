#lang racket
;; The inner lambda uses a different name, so nothing is hidden.
(define (make-adder x)
  (lambda (y) (+ x y)))

(make-adder 5)
