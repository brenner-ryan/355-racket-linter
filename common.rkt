#lang racket
;; common.rkt — shared types every module depends on.
;;
;; This is the STARTING SHAPE of the AST and the warning type. It is a first cut
;; so everyone has real types to build against from day one. It is NOT final:
;; any change to these structs goes through a reviewed pull request with the
;; group, because every other module imports from here.
;;
;; Owner of the parser that *produces* these trees: Yohann (parse.rkt).
;; These definitions are shared; the parser is not.

(provide
 ;; AST node structs
 (struct-out ast-var)
 (struct-out ast-lit)
 (struct-out ast-call)
 (struct-out ast-if)
 (struct-out ast-lambda)
 (struct-out ast-begin)
 (struct-out ast-define)
 ;; the one warning type every checker returns
 (struct-out diagnostic))

;; ---------------------------------------------------------------------------
;; AST nodes
;;
;; Every node carries `loc`, either a two-element (list line column) or #f,
;; so the CLI can print warnings like file.rkt:12:4: warning: ...
;; Parsers must extract line and column from the syntax object before building
;; AST nodes; hand-built trees use the same list representation.
;; ---------------------------------------------------------------------------

;; a variable reference, e.g.  x
(struct ast-var (name loc) #:transparent)

;; a literal, e.g.  42  "hi"  #t
(struct ast-lit (value loc) #:transparent)

;; a function call: `fn` is an AST node, `args` is a list of AST nodes
;; e.g.  (f 1 2)
(struct ast-call (fn args loc) #:transparent)

;; an if expression: (if test then else)
(struct ast-if (test then else loc) #:transparent)

;; a lambda: `params` is a list of symbols, `body` is a single AST node.
;; A Racket body can hold more than one expression, e.g.
;;   (lambda (x) (display x) x)
;; The parser keeps `body` a single node by this rule:
;;   - one expression  -> that expression node directly
;;   - two or more     -> wrap them in one ast-begin (see below)
;; so every form with a body (lambda, and desugared let/cond/when) has exactly
;; one body child and walkers recurse once. e.g.  (lambda (x) x)
(struct ast-lambda (params body loc) #:transparent)

;; a sequence of expressions evaluated in order, the value being the last.
;; This is how a multi-expression body is represented (see ast-lambda). `exprs`
;; is a non-empty list of AST nodes.  e.g.  (begin (display x) x)
(struct ast-begin (exprs loc) #:transparent)

;; a top-level define: (define name value)
;; function defines like (define (f x) ...) are desugared by the parser into
;; (define f (lambda (x) ...)), so we only need this one shape here.
(struct ast-define (name value loc) #:transparent)

;; ---------------------------------------------------------------------------
;; Diagnostic — the single warning type every module returns.
;;
;;   rule-id   a short symbol identifying the check, e.g. 'unbound-var
;;   severity  'warning or 'error
;;   message   human-readable string
;;   loc       source location (same kind as the AST `loc` above)
;; ---------------------------------------------------------------------------
(struct diagnostic (rule-id severity message loc) #:transparent)
