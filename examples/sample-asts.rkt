#lang racket
;; sample-asts.rkt — hand-built example ASTs.
;;
;; These are trees written out BY HAND in the common.rkt struct shapes, so that
;; Eni (rules.rkt) and Ryan (scope.rkt) can run their checks on real input today,
;; without waiting on Yohann's parser and without each building their own trees.
;;
;; When Yohann's parse.rkt can produce trees from real .rkt files, these stay
;; useful as small, known fixtures for tests.
;;
;; Each tree below also shows the Racket source it represents, in a comment.

(require "../common.rkt")

(provide (all-defined-out))

;; source:  (if x #t #f)        <- a style smell: this is just `x`
(define ex-if-true-false
  (ast-if (ast-var 'x '(1 4))
          (ast-lit #t '(1 6))
          (ast-lit #f '(1 9))
          '(1 0)))

;; source:  (define y 5)        <- y is defined but (here) never used
(define ex-unused-define
  (ast-define 'y (ast-lit 5 '(1 10)) '(1 0)))

;; source:  (f 1 2 3)           <- a call; arity depends on how f was defined
(define ex-call-f
  (ast-call (ast-var 'f '(1 1))
            (list (ast-lit 1 '(1 3))
                  (ast-lit 2 '(1 5))
                  (ast-lit 3 '(1 7)))
            '(1 0)))

;; source:  (lambda (x) (g x))  <- a style smell: this is just `g` (eta-reduce)
(define ex-eta-lambda
  (ast-lambda '(x)
              (ast-call (ast-var 'g '(1 13))
                        (list (ast-var 'x '(1 15)))
                        '(1 12))
              '(1 0)))

;; source:  (h z)               <- uses z, which is never defined (unbound)
(define ex-unbound-use
  (ast-call (ast-var 'h '(1 1))
            (list (ast-var 'z '(1 3)))
            '(1 0)))

;; source:  (lambda (x) (display x) x)   <- a multi-expression body
;; Two expressions in the body, so they are wrapped in one ast-begin.
(define ex-multi-body-lambda
  (ast-lambda '(x)
              (ast-begin
               (list (ast-call (ast-var 'display '(1 13))
                               (list (ast-var 'x '(1 21)))
                               '(1 12))
                     (ast-var 'x '(1 24)))
               '(1 12))
              '(1 0)))

;; a whole tiny "file": a list of top-level forms, the way parse-file will
;; eventually return (listof ast). The two forms sit on separate lines, so the
;; second one is rebuilt at line 2 rather than reusing the line-1 fixtures above.
;;   (define y 5)      <- line 1
;;   (if x #t #f)      <- line 2
(define ex-program
  (list (ast-define 'y (ast-lit 5 '(1 10)) '(1 0))
        (ast-if (ast-var 'x '(2 4))
                (ast-lit #t '(2 6))
                (ast-lit #f '(2 9))
                '(2 0))))
