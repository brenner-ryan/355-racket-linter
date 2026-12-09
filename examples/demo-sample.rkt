#lang racket
;; A small program with a few mistakes, for demo.rkt.

(define (square x) (* x x))

(define (sum-squares lst)
  (if (null? lst)
      0
      (+ (square (car lst)) (sum-squares (cdr lst)))))

(define (average a b)
  (/ (+ a b) 2))

(define (area r)
  (let ([pi 3.14])
    (* pi (square r))))

(define (scale square factor)
  (define unused 0)
  (* square factor))

(define (positive? n)
  (if (> n 0) #t #f))

(define (apply-twice f x)
  (f (f x)))

(apply-twice (lambda (y) (add1 y)) 5)
(scale 2 3)
(positive? 4)

(average 1 2 3)
(display (sum-squares (list 1 2 3)))
(display totl)
(area 2)
