#lang racket
;; unused-var: tax-rate is defined but nothing reads it.
(define tax-rate 0.08)

(define (total price)
  (* price 2))

(total 10)
