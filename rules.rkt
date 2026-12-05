#lang racket
;; rules.rkt — rule engine and style rules.  OWNER: Eni
;;
;; Finds style problems in the AST. Three pieces:
;;
;;   run-rules     walk the whole AST; at each node apply every rule in a list.
;;                 Built with higher-order functions (each rule is a function).
;;                 Adding a rule must never change the engine.
;;   define-rule   a macro so a new rule is "pattern + message", not a full
;;                 hand-written function. (Your place to use macros / hygiene.)
;;   the rules     (if x #t #f) -> x,  (if x #f #t) -> (not x),
;;                 (not (not x)) -> x,  an if whose branches are identical,
;;                 (lambda (x) (f x)) -> f, and friends. Each rule needs one
;;                 example that warns and one that doesn't.
;;
;; Boundary with Ryan (scope.rkt): Ryan owns variables and calls, you own style.
;;
;; Develop against examples/sample-asts.rkt today, before parse.rkt works.

(require "common.rkt")

(provide run-rules)

;; A rule is a function: ast-node -> (listof diagnostic)

;; ---------------------------------------------------------------------------
;; ast-children : ast -> (listof ast)
;; Give back the boxes directly under this box.
;; ---------------------------------------------------------------------------
(define (ast-children node)
  (match node
    [(ast-var _ _)             '()]                   ; var: leaf, no children
    [(ast-lit _ _)             '()]                   ; lit: leaf, no children
    [(ast-call fn args _)      (cons fn args)]        ; call: the fn + every argument
    [(ast-if test thn els _)   (list test thn els)]   ; if: the test + 2 results (then, else)
    [(ast-lambda _ body _)     (list body)]           ; lambda: just its body (params are names, not boxes)
    [(ast-begin exprs _)       exprs]                 ; begin: all its exprs (already a list)
    [(ast-define _ value _)    (list value)]))        ; define: just its value (name is a symbol, not a box)

;; ---------------------------------------------------------------------------
;; run-rules : (listof rule) (listof ast) -> (listof diagnostic)
;; Apply every rule at every node of every top-level form.
;; ---------------------------------------------------------------------------

(define (all_nodes node)
  (cons node(append_map all_nodes(ast_children node))))

(define (run-rules rules program)
  (error 'run-rules "not implemented yet — Eni (rules.rkt)"))

