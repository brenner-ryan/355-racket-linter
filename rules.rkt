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

(provide run-rules Rule-list)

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


(define (all-nodes node)
  (cons node(append-map all-nodes(ast-children node))))

;; ---------------------------------------------------------------------------
;; run-rules : (listof rule) (listof ast) -> (listof diagnostic)
;; Apply every rule at every node of every top-level form.
;; check-node : ast -> (listof diagnostic)
;; Try every rule on one node and join their warnings.
;; every node from every tree in the program, in one flat list
;; check each node, join all warnings into one list
;; ---------------------------------------------------------------------------
(define (run-rules rules program)
(define (check-node node)
  (append-map (lambda (rule) (rule node)) rules))
  (define nodes-to-check(append-map all-nodes program))
  (append-map check-node nodes-to-check))

; Rule 1: if true false 
; (if x #t #f)  ->  x
(define (rule-if-true-false node)
  (match node[(ast-if _ (ast-lit #t _) (ast-lit #f _) loc)
              (list (diagnostic 'if-true-false 'warning "(if x #t #f) can be simplified to x" loc))]
    [_ '()]))

; Rule 2: (if x #f #t)-> not x 
(define (rule-if-false-true node)
  (match node[(ast-if _ (ast-lit #f _) (ast-lit #t _) loc)
              (list (diagnostic 'if-false-true 'warning "(if x #f #t) can be simplified to (not x)" loc))]
    [_ '()]))
;adding list of rules
(define Rule-list
  (list rule-if-true-false
        rule-if-false-true))