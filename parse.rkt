#lang racket
;; parse.rkt — reader and parser.  OWNER: Yohann
;;
;; Turns a Racket source file into the AST defined in common.rkt.
;;
;; Build order (from the proposal):
;;   1. read-syntax the file so every form keeps its line/column
;;   2. a recursive match that turns each S-expression into a common.rkt struct
;;   3. desugar let / cond / when into the core forms
;;   4. bad syntax (e.g. (if x)) raises a parse error WITH its location
;;
;; The AST structs you produce already live in common.rkt — build against those.
;; Changing a struct's shape is a group-reviewed PR.

(require "common.rkt")

(provide parse-file
         parse-exp)

;; parse-file : path -> (listof ast)
;; Read a .rkt file and return its top-level forms as AST nodes.
(define (parse-file path)
  (error 'parse-file "not implemented yet — Yohann (parse.rkt)"))

;; parse-exp : syntax -> ast
;; Turn one read-syntax datum into one AST node. Helpful to expose for tests.
(define (parse-exp stx)
  (error 'parse-exp "not implemented yet — Yohann (parse.rkt)"))
