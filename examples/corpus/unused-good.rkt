#lang racket
;; tax-rate is used inside total, so nothing is unused.
(define tax-rate 0.08)

(define (total price)
  (* price (+ 1 tax-rate)))

(total 10)
