#lang racket
;; unused-var: tax-rate is defined inside total but nothing reads it.
;; (Internal on purpose: unused top-level defines are not reported, see #21.)
(define (total price)
  (define tax-rate 0.08)
  (* price 2))

(total 10)
