#lang racket
;; unbound-var: the parameter is r, but the body says radius.
(define (area r)
  (* pi radius r))

(area 2)
