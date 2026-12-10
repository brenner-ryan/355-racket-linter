#lang racket
;; Every warning the linter knows, once each. Input for demo.rkt.

(define (square x) (* x x))

(define (area r)
  (let ([pi 3.14])
    (* pi (square r))))

(define (scale square factor)
  (define unused 0)
  (* square factor))

(define (pair a a) (list a a))

(define (positive? n) (if (> n 0) #t #f))
(define (negative? n) (if (< n 0) #f #t))
(define (pick b) (if #t b 0))
(define (same b) (if b 1 1))
(define (truthy b) (not (not b)))

(define (total xs)
  (for/fold ([sum 0]) ([x xs])
    (+ sum x)))

(define (describe v)
  (match v
    [(list a b) (+ a b)]
    [n (* n totl)]))

(map (lambda (y) (add1 y)) (list 1 2))
(area 2 3)
(car (list 1) 2)
