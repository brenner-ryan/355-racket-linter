#lang racket
;; Fixed versions of desugar-bad.rkt: let, cond and named let used correctly.

(define (bump n)
  (let ([m (+ n 1)])
    m))

(define (sign x)
  (cond [(> x 0) 'positive]
        [(< x 0) 'negative]
        [else 'zero]))

(define (count-down k)
  (let loop ([i k])
    (if (= i 0)
        'done
        (loop (- i 1)))))

(bump 1)
(sign 2)
(count-down 3)
