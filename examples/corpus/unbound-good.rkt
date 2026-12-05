#lang racket
;; Every name is a parameter, a define, or a builtin.
(define (area r)
  (* pi r r))

(area 2)
