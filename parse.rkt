#lang racket
;; parse.rkt — reader and parser.  OWNER: Yohann
;;
;; Turns a Racket source file into the AST defined in common.rkt.
;;
;; Build order (from the proposal):
;;   1. read-syntax the file so every form keeps its line/column      <- done (#2)
;;   2. a recursive match that turns each S-expression into a common.rkt struct
;;                                                                     <- done (#2)
;;   3. desugar let / cond / when into the core forms                  <- #3
;;   4. bad syntax (e.g. (if x)) raises a parse error WITH its location <- #4
;;
;; The AST structs you produce already live in common.rkt — build against those.
;; Changing a struct's shape is a group-reviewed PR.
;;
;; Class ideas: this is the "reader" half of an interpreter. read-syntax gives us
;; S-expressions (with source locations attached), and parse-exp is a recursive
;; function with one case per special form of the core grammar:
;;
;;   e ::= x | literal | (quote d) | (if e e e) | (lambda (x ...) e ...+)
;;       | (begin e ...+) | (define x e) | (define (f x ...) e ...+) | (e e ...)

(require "common.rkt")

(provide parse-file
         parse-exp)

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

;; parse-file : path -> (listof ast)
;; Read a .rkt file and return its top-level forms as AST nodes.
;; Works with or without a `#lang racket` line. require / provide / module+
;; forms are skipped, since they are not expressions the checks look at.
(define (parse-file path)
  (append-map parse-top (read-top-forms path)))

;; read-top-forms : path -> (listof syntax)
;; Every top-level form in the file, each still carrying its line and column.
(define (read-top-forms path)
  (call-with-input-file path
    (lambda (in)
      (port-count-lines! in)                 ; so syntax-line/column are set
      (parameterize ([read-accept-reader #t] ; allow a `#lang` line
                     [read-accept-lang #t])
        (let loop ([acc '()])
          (define stx (read-syntax path in))
          (if (eof-object? stx)
              (append-map unwrap-module (reverse acc))
              (loop (cons stx acc))))))))

;; unwrap-module : syntax -> (listof syntax)
;; A `#lang racket` file reads as ONE form:
;;   (module name racket (#%module-begin form ...))
;; We want the forms inside it. A file without #lang is already a list of forms.
(define (unwrap-module stx)
  (match (syntax->list stx)
    [(list (app syntax-e 'module) _name _lang body ...)
     (match body
       [(list mb) #:when (module-begin? mb) (rest (syntax->list mb))]
       [_ body])]
    [_ (list stx)]))

(define (module-begin? stx)
  (define l (syntax->list stx))
  (and l (pair? l) (eq? (syntax-e (first l)) '#%module-begin)))

;; ---------------------------------------------------------------------------
;; Parsing
;; ---------------------------------------------------------------------------

;; loc-of : syntax -> loc
;; The common.rkt location: (list line column), or #f if the reader had none.
(define (loc-of stx)
  (define line (syntax-line stx))
  (define col (syntax-column stx))
  (and line col (list line col)))

;; Top-level forms that are not expressions, so they make no AST node.
(define skipped-top-forms '(require provide module+ module*))

;; parse-top : syntax -> (listof ast)
;; A top-level form gives zero nodes (skipped) or one node.
(define (parse-top stx)
  (if (memq (head-symbol stx) skipped-top-forms)
      '()
      (list (parse-exp stx))))

;; Forms that need desugaring (#3) or have no node in common.rkt yet. Parsing
;; them as ordinary calls would make the scope checks report `let`, `and` and
;; friends as unbound, so for now we stop with a clear message instead.
(define not-yet-supported
  '(let let* letrec letrec* let-values let*-values define-values
    cond case when unless and or do
    set! quasiquote unquote
    struct define-struct match match-define
    for for/list for/fold for* for*/list))

;; parse-exp : syntax -> ast
;; Turn one read-syntax datum into one AST node.
(define (parse-exp stx)
  (define loc (loc-of stx))
  (define e (syntax-e stx))
  (cond
    [(symbol? e) (ast-var e loc)]
    [(null? e) (bad stx "empty application ()")]
    [(pair? e)
     (define parts (syntax->list stx))
     (unless parts (bad stx "improper list (dotted pair) used as an expression"))
     (parse-form stx (first parts) (rest parts) loc)]
    ;; numbers, strings, booleans, chars, keywords, vectors, ...
    [else (ast-lit (syntax->datum stx) loc)]))

;; parse-form : syntax syntax (listof syntax) loc -> ast
;; A parenthesized form: a special form if its head is a keyword we know,
;; otherwise a function call.
(define (parse-form stx head args loc)
  (define kw (syntax-e head))
  (case kw
    [(quote)
     (match args
       [(list d) (ast-lit (syntax->datum d) loc)]
       [_ (bad stx "quote expects exactly one datum")])]

    [(if)
     (match args
       [(list c t f) (ast-if (parse-exp c) (parse-exp t) (parse-exp f) loc)]
       [_ (bad stx "if expects a test, a then branch and an else branch")])]

    [(lambda λ)
     (match args
       [(list params body ..1)
        (ast-lambda (parse-params params) (parse-body stx body) loc)]
       [_ (bad stx "lambda expects a parameter list and a body")])]

    [(begin)
     (match args
       [(list) (bad stx "begin expects at least one expression")]
       [_ (ast-begin (map parse-exp args) loc)])]

    [(define)
     (parse-define stx args loc)]

    [else
     (if (memq kw not-yet-supported)
         (bad stx (format "~a is not supported by the parser yet" kw))
         (ast-call (parse-exp head) (map parse-exp args) loc))]))

;; parse-define : syntax (listof syntax) loc -> ast
;;   (define x e)                -> (ast-define x e)
;;   (define (f x ...) body ...) -> (ast-define f (ast-lambda (x ...) body))
;; The second shape is desugared here so scope.rkt's arity check can see the
;; parameter count on every function define.
(define (parse-define stx args loc)
  (match args
    [(list target value)
     #:when (symbol? (syntax-e target))
     (ast-define (syntax-e target) (parse-exp value) loc)]
    [(list target body ..1)
     #:when (pair? (syntax-e target))
     (define sig (syntax->list target))
     (unless sig (bad target "rest arguments (x . rest) are not supported yet"))
     (define name (first sig))
     (unless (symbol? (syntax-e name))
       (bad target "curried define ((f a) b) is not supported yet"))
     (ast-define (syntax-e name)
                 (ast-lambda (parse-param-list target (rest sig))
                             (parse-body stx body)
                             loc)
                 loc)]
    [_ (bad stx "define expects a name and a value, or (name param ...) and a body")]))

;; parse-params : syntax -> (listof symbol)
;; The parameter list of a lambda. A bare symbol (lambda args ...) or a dotted
;; list (lambda (x . rest) ...) is a rest argument, which common.rkt cannot hold.
(define (parse-params params)
  (define l (syntax->list params))
  (unless l (bad params "rest arguments are not supported yet"))
  (parse-param-list params l))

(define (parse-param-list where ps)
  (for/list ([p (in-list ps)])
    (unless (symbol? (syntax-e p))
      (bad p "a parameter must be a name (optional and keyword args are not supported yet)"))
    (syntax-e p)))

;; parse-body : syntax (listof syntax) -> ast
;; The ast-begin rule from common.rkt: one expression is that node directly;
;; two or more are wrapped in one ast-begin located at the first expression.
(define (parse-body where body)
  (match body
    [(list) (bad where "expected a body")]
    [(list one) (parse-exp one)]
    [_ (ast-begin (map parse-exp body) (loc-of (first body)))]))

;; head-symbol : syntax -> (or symbol #f)
(define (head-symbol stx)
  (define l (syntax->list stx))
  (and l (pair? l) (symbol? (syntax-e (first l))) (syntax-e (first l))))

;; bad : syntax string -> never
;; Stop on syntax we cannot turn into an AST. raise-syntax-error carries the
;; source location. Issue #4 turns this into the linter's own parse error.
(define (bad stx msg)
  (raise-syntax-error 'parse msg stx))
