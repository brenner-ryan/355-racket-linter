#lang racket
;; tests/parse-test.rkt — Yohann's tests for parse.rkt.
;; Once parse-exp works, parse a small source form and check the AST shape.

(require rackunit
         "../common.rkt"
         "../parse.rkt")

;; (check-equal?
;;  (parse-exp #'42)
;;  (ast-lit 42 ...)
;;  "a number parses to an ast-lit")

(void)
