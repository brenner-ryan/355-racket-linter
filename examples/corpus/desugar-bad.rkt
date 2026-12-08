#lang racket
;; The parser rewrites let, cond and named let into lambdas and ifs
;; (see parse.rkt). These checks must still point at the original code.

;; shadowing through let: the let's n hides the parameter n.
(define (bump n)
  (let ([n (+ n 1)])
    n))

;; unbound inside a cond branch.
(define (sign x)
  (cond [(> x 0) 'positive]
        [(< x 0) negativ]
        [else 'zero]))

;; arity through a named let: loop takes one argument, called with two.
(define (count-down k)
  (let loop ([i k])
    (if (= i 0)
        'done
        (loop (- i 1) i))))

(bump 1)
(sign 2)
(count-down 3)
