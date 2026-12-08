#lang racket
;; shadowing: the inner lambda's x hides the outer x.
(define (make-adder x)
  (lambda (x) (+ x 1)))

(make-adder 5)
