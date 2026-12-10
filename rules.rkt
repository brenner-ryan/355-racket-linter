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

(provide run-rules all-rules)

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
;; Current-program
;;with this func the whole progran is being checked, run rules set it that means a rule that needs to see
; the program can read it
;; it starts empty which makes a run called by itself still works.
;; ---------------------------------------------------------------------------
(define current-program(make-parameter '()))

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
  ; let any rule see the whole program while it runs 
  (parameterize ([current-program program])
    (append-map check-node nodes-to-check)))

;; ---------------------------------------------------------------------------
;; define-rule : a macro that builds a rule from name + id + pattern + message.
;; a loc named inside the pattern and a loc written by the macro are
;; different names in racket, so the macro gets the location with node-loc instead.
;; ---------------------------------------------------------------------------
; helper for define-rule: get the loc of any box
(define (node-loc node)
  (match node
    [(ast-var _ loc)        loc]
    [(ast-lit _ loc)        loc]
    [(ast-call _ _ loc)     loc]
    [(ast-if _ _ _ loc)     loc]
    [(ast-lambda _ _ loc)   loc]
    [(ast-begin _ loc)      loc]
    [(ast-define _ _ loc)   loc]))

(define-syntax define-rule
  (syntax-rules ()
    [(define-rule name id pattern #:when condition message)
     (define (name node)
       (match node
         [pattern #:when condition
                  (list (diagnostic id 'warning message (node-loc node)))]
         [_ '()]))]
    [(define-rule name id pattern message)
     (define (name node)
       (match node
         [pattern (list (diagnostic id 'warning message (node-loc node)))]
         [_ '()]))]))

; Rule 1: if true false and false true
; (if x #t #f)  ->  x and (if x #f #t)-> not x
(define (rule-bool node)
  (match node[(ast-if _ (ast-lit #t _) (ast-lit #f _) loc)
              (list (diagnostic 'if-true-false 'warning "(if x #t #f) can be simplified to x" loc))]
    [(ast-if _ (ast-lit #f _) (ast-lit #t _) loc)
     (list (diagnostic 'if-false-true 'warning "(if x #f #t) can be simplified to (not x)" loc))]
    [_ '()]))

;rule 2 : (not(not x)) -> x
(define-rule rule-not-not 'not-not
  (ast-call (ast-var 'not _) (list (ast-call (ast-var 'not _) (list _) _)) _)
  "(not (not x)) can be simplified to x")


; rule 3 : (if x y y) -> y
; an if whose then and else branches are the same, so the if is redundant
; helper for rule 3: two leaves the same, ignoring loc?
(define (same-leaf? a b)
  (match* (a b)
    [((ast-var x _) (ast-var y _)) (eq? x y)]
    [((ast-lit x _) (ast-lit y _)) (equal? x y)]
    [(x y) #f]))

(define-rule rule-redundant-if 'redundant-if
  (ast-if _ thn els _)
  #:when (same-leaf? thn els)
  "(if x y y) can be simplified to y")

; helper for rule 4: does this one node look like (lambda (x) (g x))?
; g must be a variable that is not parameter itself , so that means (lambda (x) (x x)) is skipped 
(define (eta-lambda node)
  (match node
    [(ast-lambda (list p)
                (ast-call (ast-var f _) (list(ast-var a _)) _)
                loc)
                #:when (and (eq? p a) (not (eq? f p)))
    (list (diagnostic 'redundant-lambda 'warning (format "(lambda (~a) (~a ~a)) can be simplified to ~a" p f p f) loc ))]
[_ '()]))

; rule 4 : (lambda (x) (g x)) -> g
; it looks at a node's children, so it knows where each lambda sits 
; a lambda that only passes its parameter straight to another function is redundant(eta);
; just use the function itself
(define (rule-lambda node)
  (define kids
    (match node
      [(ast-call fn args _) args]          ; skip fn: ((lambda (x) ...) 5) is a let
      [(ast-define _ _ _) '()]             ; skip define value: (define (f x) ...) is a function
      [_ (ast-children node)]))
  (append-map eta-lambda kids))
  
; additional rule
; rule 5: checks if the if's test was written as a fixed value, either #t or #f
; (if #t a b) -> a  and  (if #f a b) -> b
(define (rule-constant-if node)
  (match node
    [(ast-if (ast-lit #t _) a b loc)
     (list (diagnostic 'constant-if 'warning "(if #t a b) can be simplified to a" loc ))]
    [(ast-if (ast-lit #f _) a b loc)
     (list(diagnostic 'constant-if 'warning "(if #f a b) can be simplified to b" loc))]
    [_ '()]))

; helper for rule 6: built-in functions and how many arguments each one takes
(define builtin-arity
  (hash 'not   1
        'car   1
        'cdr   1
        'cons  2
        'null? 1))

; helper for rule 6: every name the program defines itself
; (define names and lambda params; a let is a lambda after the parser rewrites it)
(define (bound-names program)
  (append-map (lambda (node)
                (match node
                  [(ast-define name _ _)    (list name)]
                  [(ast-lambda params _ _)  params]
                  [_ '()]))
              (append-map all-nodes program)))

; This asks if it is a known built-in called with the wrong number of arguments
; a name the program defines itself is skipped, because it is not the built-in anymore
(define (wrong-arity? name args)
  (define expected (hash-ref builtin-arity name #f))   ; #f if not a built-in we know
  (and expected
       (not (member name (bound-names (current-program))))
       (not (= (length args) expected))))

; rule 6 : builtin-arity
; a call to a built-in with the wrong number of arguments for instance (not x y)
(define (rule-builtin-arity node)
  (match node
    [(ast-call (ast-var name _) args loc)
     #:when (wrong-arity? name args)
     (list (diagnostic 'builtin-arity 'error
                       (format "~a expects ~a argument(s), given ~a"
                               name (hash-ref builtin-arity name) (length args))
                       loc))]
    [_ '()]))

;adding list of rules
(define all-rules
  (list rule-bool
        rule-not-not
        rule-redundant-if
        rule-lambda
        rule-constant-if
        rule-builtin-arity))