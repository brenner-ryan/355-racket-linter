#lang racket
;; parse.rkt — reader and parser.  OWNER: Yohann
;;
;; Turns a Racket source file into the AST defined in common.rkt.
;;
;; Build order (from the proposal):
;;   1. read-syntax the file so every form keeps its line/column      <- done (#2)
;;   2. a recursive match that turns each S-expression into a common.rkt struct
;;                                                                     <- done (#2)
;;   3. desugar let / cond / when into the core forms                  <- done (#3)
;;   4. bad syntax (e.g. (if x)) raises a parse error WITH its location <- done (#4)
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
;;
;; Everything else we accept is "derived syntax": it is rewritten (desugared)
;; into the forms above, the same trick our interpreters in class used, so
;; scope.rkt and rules.rkt only ever see the small core language:
;;
;;   (let ([x e] ...) body)         => ((lambda (x ...) body) e ...)
;;   (let loop ([x e] ...) body)    => ((lambda () (define loop (lambda (x ...) body))
;;                                                 (loop e ...)))
;;   (let* ([x e] [y e2]) body)     => (let ([x e]) (let ([y e2]) body))
;;   (letrec ([f e] ...) body)      => ((lambda () (define f e) ... body))
;;   (cond [t e ...] ... [else e])  => (if t (begin e ...) ... e)
;;   (when t e ...)                 => (if t (begin e ...) (void))
;;   (unless t e ...)               => (if t (void) (begin e ...))
;;   (and a b ...)                  => (if a (and b ...) #f)
;;   (or a b ...)                   => (let ([tmp a]) (if tmp tmp (or b ...)))
;;   (for ([x xs] [y ys]) body)     => (let ([x xs] [y ys]) body)
;;   (for* ([x xs] [y ys]) body)    => (let ([x xs]) (let ([y ys]) body))
;;   (for/fold ([acc a]) cls body)  => (let ([acc a]) (for cls body))
;;   (match e [pat body] ...)       => (begin e (let ([v #f] ...) body) ...)
;;                                     where v ... are pat's pattern variables
;;
;; The let shapes are exactly what scope.rkt looks for (see PR #13): a let is
;; an immediately applied lambda, and a letrec is a lambda whose body is an
;; ast-begin of ast-defines.

(require "common.rkt")

(provide parse-file
         parse-exp
         (struct-out exn:fail:parse))

;; ---------------------------------------------------------------------------
;; Parse errors (#4)
;;
;; Anything the parser cannot turn into an AST raises exn:fail:parse instead
;; of crashing with some internal Racket error:
;;
;;   message  "line:col: what went wrong\n  in: (the bad form)"
;;   loc      the same (list line column) as an AST node's loc, or #f
;;
;; It is a kind of exn:fail, so main.rkt's existing (with-handlers ([exn:fail?
;; ...])) already catches it and moves on to the next file. A caller that wants
;; the position by itself (to print file:line:col) can read exn:fail:parse-loc.
;; ---------------------------------------------------------------------------

(struct exn:fail:parse exn:fail (loc) #:transparent)

;; raise-parse-error : loc string [any] -> never
;; `form` is the offending S-expression, shown after the message when given.
(define (raise-parse-error loc msg [form #f])
  (define where (if loc (format "~a:~a: " (first loc) (second loc)) ""))
  (define in (if form (format "\n  in: ~s" form) ""))
  (raise (exn:fail:parse (string-append where msg in)
                         (current-continuation-marks)
                         loc)))

;; bad : syntax string -> never
;; Every "this is not valid syntax" check in the parser goes through here, so
;; each one reports the location of the exact form that was wrong.
(define (bad stx msg)
  (raise-parse-error (loc-of stx) msg (syntax->datum stx)))

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

;; parse-file : path -> (listof ast)
;; Read a .rkt file and return its top-level forms as AST nodes.
;; Works with or without a `#lang racket` line. require / provide / module+
;; forms are skipped, since they are not expressions the checks look at.
;; Raises exn:fail:parse, with a location, on bad syntax or unreadable text.
(define (parse-file path)
  (append-map parse-top (splice-begins (read-top-forms path))))

;; splice-begins : (listof syntax) -> (listof syntax)
;; At the top level and in a body, Racket "splices" a (begin form ...): its
;; forms act as if they were written directly in the surrounding sequence. So
;;   (begin (define a 1) (define b 2))
;;   (+ a b)
;; defines a and b for the whole file. We flatten those begins (nested ones
;; too) before parsing, so their defines are seen as ordinary top-level or body
;; defines and scope.rkt binds them. A begin used as an expression, like
;; (if c (begin a b) d), is not in a sequence and stays an ast-begin.
(define (splice-begins forms)
  (append-map (lambda (f)
                (if (eq? (head-symbol f) 'begin)
                    (splice-begins (rest (syntax->list f)))
                    (list f)))
              forms))

;; read-top-forms : path -> (listof syntax)
;; Every top-level form in the file, each still carrying its line and column.
(define (read-top-forms path)
  (call-with-input-file path
    (lambda (in)
      (port-count-lines! in)                 ; so syntax-line/column are set
      (parameterize ([read-accept-reader #t] ; allow a `#lang` line
                     [read-accept-lang #t])
        ;; Text that is not even an S-expression, like a missing `)`, fails in
        ;; the reader. Turn that into a parse error at the spot the reader names.
        (with-handlers ([exn:fail:read? read-error->parse-error])
          (let loop ([acc '()])
            (define stx (read-syntax path in))
            (if (eof-object? stx)
                (append-map unwrap-module (reverse acc))
                (loop (cons stx acc)))))))))

;; read-error->parse-error : exn:fail:read -> never
;; The reader's message already explains the problem; we add our loc to it.
(define (read-error->parse-error e)
  (define locs (exn:fail:read-srclocs e))
  (define loc
    (match locs
      [(cons (srcloc _ line col _ _) _) #:when (and line col) (list line col)]
      [_ #f]))
  (raise-parse-error loc (exn-message e)))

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

;; Forms we cannot turn into the common.rkt AST yet. Parsing them as ordinary
;; calls would make the scope checks report `case`, `set!` and friends as
;; unbound, so we stop with a clear message instead.
(define not-yet-supported
  '(let-values let*-values define-values
    case do
    set! quasiquote unquote
    struct define-struct match-define))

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

    ;; derived forms, desugared into the core (see the table at the top)
    [(let) (parse-let stx args loc)]
    [(let*) (parse-let* stx args loc)]
    [(letrec letrec*) (parse-letrec stx args loc)]
    [(cond) (parse-cond stx args loc)]
    [(when unless) (parse-when-unless kw stx args loc)]
    [(and) (parse-and args loc)]
    [(or) (parse-or args loc)]

    [(match) (parse-match stx args loc)]

    [else
     (cond
       [(memq kw not-yet-supported)
        (bad stx (format "~a is not supported by the parser yet" kw))]
       [(for-form? kw) (parse-for stx kw args loc)]
       [else (ast-call (parse-exp head) (map parse-exp args) loc)])]))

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

;; ---------------------------------------------------------------------------
;; Desugaring: derived forms -> core forms
;;
;; Every node a desugaring builds gets the loc of the form it came from, so a
;; warning about a let still points at that let in the source.
;; ---------------------------------------------------------------------------

;; parse-binding : syntax -> (values symbol syntax)
;; One [name expr] pair from a let, let* or letrec.
(define (parse-binding b)
  (match (syntax->list b)
    [(list x e) #:when (symbol? (syntax-e x)) (values (syntax-e x) e)]
    [_ (bad b "a binding must look like [name expr]")]))

;; binding-list : syntax -> (listof syntax)
;; The ([x e] ...) part of a let, as a list of binding forms.
(define (binding-list bs)
  (or (syntax->list bs)
      (bad bs "expected a list of bindings like ([x 1] [y 2])")))

;; parse-let : syntax (listof syntax) loc -> ast
;; (let ([x e] ...) body) is a lambda applied right away:
;;   ((lambda (x ...) body) e ...)
;; The e's are outside the lambda, so they cannot see x (that is what makes
;; let different from let*). A named let is handled by parse-named-let.
(define (parse-let stx args loc)
  (match args
    [(list name bs body ..1)
     #:when (symbol? (syntax-e name))
     (parse-named-let stx (syntax-e name) bs body loc)]
    [(list bs body ..1)
     (define-values (xs es) (for/lists (xs es) ([b (binding-list bs)])
                              (parse-binding b)))
     (ast-call (ast-lambda xs (parse-body stx body) loc)
               (map parse-exp es)
               loc)]
    [_ (bad stx "let expects bindings and a body")]))

;; parse-named-let : syntax symbol syntax (listof syntax) loc -> ast
;; (let loop ([x e] ...) body) defines a local recursive function and calls it
;; once. That is a letrec of `loop` followed by a call:
;;   ((lambda () (define loop (lambda (x ...) body)) (loop e ...)))
;; The recursion inside `body` refers back to `loop`, which is why it needs the
;; letrec shape instead of a plain let.
(define (parse-named-let stx name bs body loc)
  (define-values (xs es) (for/lists (xs es) ([b (binding-list bs)])
                           (parse-binding b)))
  (define loop-fn (ast-define name (ast-lambda xs (parse-body stx body) loc) loc))
  (define first-call (ast-call (ast-var name loc) (map parse-exp es) loc))
  (ast-call (ast-lambda '() (ast-begin (list loop-fn first-call) loc) loc)
            '()
            loc))

;; parse-let* : syntax (listof syntax) loc -> ast
;; (let* ([x e1] [y e2]) body) is one let per binding, nested, so each binding
;; can see the ones before it:
;;   (let ([x e1]) (let ([y e2]) body))
(define (parse-let* stx args loc)
  (match args
    [(list bs body ..1)
     (define (nest bindings)
       (match bindings
         ['() (parse-body stx body)]
         [(cons b more)
          (define-values (x e) (parse-binding b))
          (ast-call (ast-lambda (list x) (nest more) loc)
                    (list (parse-exp e))
                    loc)]))
     (define all (binding-list bs))
     (if (null? all)
         ;; (let* () body) is just (let () body)
         (ast-call (ast-lambda '() (parse-body stx body) loc) '() loc)
         (nest all))]
    [_ (bad stx "let* expects bindings and a body")]))

;; parse-letrec : syntax (listof syntax) loc -> ast
;; (letrec ([f e] ...) body) lets every e see every f, for mutual recursion.
;; Internal defines already work that way in scope.rkt, so:
;;   ((lambda () (define f e) ... body ...))
;; letrec* is the same, since internal defines run in order.
(define (parse-letrec stx args loc)
  (match args
    [(list bs body ..1)
     (define defs
       (for/list ([b (binding-list bs)])
         (define-values (f e) (parse-binding b))
         (ast-define f (parse-exp e) (loc-of b))))
     (ast-call (ast-lambda '() (ast-begin (append defs (map parse-exp (splice-begins body))) loc) loc)
               '()
               loc)]
    [_ (bad stx "letrec expects bindings and a body")]))

;; with-temp : symbol ast loc (ast-var -> ast) -> ast
;; (let ([tmp init]) (make-body tmp)) with a fresh name that can never clash
;; with (or shadow) a name in the user's program. `or` and `cond`'s [test]
;; clause need this so they do not evaluate the test twice, which would also
;; make scope.rkt report any warning in the test twice.
(define (with-temp prefix init loc make-body)
  (define tmp (gensym prefix))
  (ast-call (ast-lambda (list tmp) (make-body (ast-var tmp loc)) loc)
            (list init)
            loc))

;; void-lit : loc -> ast
;; What a one-armed when/unless or a cond with no else gives when nothing runs.
(define (void-lit loc) (ast-lit (void) loc))

;; parse-cond : syntax (listof syntax) loc -> ast
;; Each clause becomes one if, nested in order:
;;   (cond [t1 e1 ...] [t2 e2 ...] [else e3 ...])
;;   => (if t1 (begin e1 ...) (if t2 (begin e2 ...) (begin e3 ...)))
;; Two less common clause shapes:
;;   [t]       gives t's own value:  (let ([tmp t]) (if tmp tmp rest))
;;   [t => f]  passes t's value to f: (let ([tmp t]) (if tmp (f tmp) rest))
(define (parse-cond stx clauses loc)
  (let loop ([clauses clauses])
    (match clauses
      ['() (void-lit loc)]                 ; no clause matched and no else
      [(cons c more)
       (define cloc (loc-of c))
       (define parts (syntax->list c))
       (unless (and parts (pair? parts))
         (bad c "a cond clause must look like [test expr ...]"))
       (define test (first parts))
       (define rhs (rest parts))
       (cond
         [(eq? (syntax-e test) 'else)
          (unless (null? more) (bad c "else must be the last cond clause"))
          (parse-body c rhs)]
         [(null? rhs)
          (with-temp 'cond (parse-exp test) cloc
            (lambda (tmp) (ast-if tmp tmp (loop more) cloc)))]
         [(eq? (syntax-e (first rhs)) '=>)
          (match rhs
            [(list _ f)
             (with-temp 'cond (parse-exp test) cloc
               (lambda (tmp)
                 (ast-if tmp (ast-call (parse-exp f) (list tmp) cloc) (loop more) cloc)))]
            [_ (bad c "=> in a cond clause needs exactly one function after it")])]
         [else
          (ast-if (parse-exp test) (parse-body c rhs) (loop more) cloc)])])))

;; parse-when-unless : symbol syntax (listof syntax) loc -> ast
;;   (when t e ...)   => (if t (begin e ...) (void))
;;   (unless t e ...) => (if t (void) (begin e ...))
(define (parse-when-unless kw stx args loc)
  (match args
    [(list test body ..1)
     (define t (parse-exp test))
     (define b (parse-body stx body))
     (if (eq? kw 'when)
         (ast-if t b (void-lit loc) loc)
         (ast-if t (void-lit loc) b loc))]
    [_ (bad stx (format "~a expects a test and a body" kw))]))

;; parse-and : (listof syntax) loc -> ast
;;   (and)         => #t
;;   (and a)       => a
;;   (and a b ...) => (if a (and b ...) #f)
(define (parse-and args loc)
  (match args
    ['() (ast-lit #t loc)]
    [(list a) (parse-exp a)]
    [(cons a more) (ast-if (parse-exp a) (parse-and more loc) (ast-lit #f loc) loc)]))

;; parse-or : (listof syntax) loc -> ast
;;   (or)         => #f
;;   (or a)       => a
;;   (or a b ...) => (let ([tmp a]) (if tmp tmp (or b ...)))
;; `or` returns a's value itself (not just #t), so a is bound to a temp
;; instead of being copied into both the test and the then branch.
(define (parse-or args loc)
  (match args
    ['() (ast-lit #f loc)]
    [(list a) (parse-exp a)]
    [(cons a more)
     (with-temp 'or (parse-exp a) loc
       (lambda (tmp) (ast-if tmp tmp (parse-or more loc) loc)))]))

;; ---------------------------------------------------------------------------
;; for loops
;;
;; The checks only care about scope, not about looping, so a for is the let
;; that binds its loop variables around the body:
;;   (for ([x xs] [y ys]) body)   => ((lambda (x y) body) xs ys)
;; The sequences are outside the lambda, so they cannot see x or y, which is
;; how a plain `for` behaves. for* (and anything after a #:when / #:unless
;; guard) nests one let per clause, so later clauses see earlier ones. A guard
;; runs inside the variables bound so far, so it is put in front of the rest:
;;   (for ([x xs] #:when (odd? x) [y ys]) body)
;;     => (let ([x xs]) (begin (odd? x) (let ([y ys]) body)))
;; for/fold and for*/fold bind their accumulators around the whole loop:
;;   (for/fold ([acc a] #:result r) cls body) => (let ([acc a]) (for cls body) r)
;; Every for/... variant (for/list, for/sum, for/and, ...) has the same scope,
;; so they share this code. As with let, an unused loop variable is reported;
;; name it _ (or _x) to say it is ignored on purpose.
;; ---------------------------------------------------------------------------

;; for-form? : symbol -> boolean
(define (for-form? kw)
  (and (symbol? kw)
       (regexp-match? #rx"^for[*]?(/[^/]+)?$" (symbol->string kw))))

(define (fold-form? kw)
  (memq kw '(for/fold for*/fold for/foldr for*/foldr)))

(define (kw-stx? s) (keyword? (syntax-e s)))

;; parse-for : syntax symbol (listof syntax) loc -> ast
(define (parse-for stx kw args loc)
  (define star? (regexp-match? #rx"^for[*]" (symbol->string kw)))
  (define fold? (fold-form? kw))
  (when (and fold? (null? args))
    (bad stx (format "~a expects accumulators, clauses and a body" kw)))
  (define accs (and fold? (first args)))
  ;; options before the clauses, like (for/vector #:length n (clauses) body)
  (define-values (opts rest-args) (split-leading-options (if fold? (rest args) args)))
  (match rest-args
    [(list clauses body ..1)
     (define loop
       (parse-for-clauses star? (clause-list clauses)
                          (lambda () (parse-body stx (drop-keywords body)))))
     (define looped (if accs (parse-fold-accs accs loop loc) loop))
     (if (null? opts)
         looped
         (ast-begin (append (map parse-exp opts) (list looped)) loc))]
    [_ (bad stx (format "~a expects a list of clauses and a body" kw))]))

;; split-leading-options : (listof syntax) -> (values (listof syntax) (listof syntax))
;; Peel #:keyword expr pairs off the front; returns the exprs and what is left.
(define (split-leading-options args)
  (let loop ([args args] [opts '()])
    (match args
      [(list* k e more) #:when (kw-stx? k) (loop more (cons e opts))]
      [_ (values (reverse opts) args)])))

;; drop-keywords : (listof syntax) -> (listof syntax)
;; A body may hold #:break / #:final guards; keep their expressions, drop the
;; keywords themselves.
(define (drop-keywords forms)
  (filter (lambda (f) (not (kw-stx? f))) forms))

(define (clause-list cs)
  (or (syntax->list cs)
      (bad cs "expected a list of for clauses like ([x lst])")))

;; parse-for-clauses : boolean (listof syntax) (-> ast) -> ast
;; Build the nested lets for the clauses, with (inner) as the innermost body.
(define (parse-for-clauses star? clauses inner)
  (let nest ([cs clauses])
    (match cs
      ['() (inner)]
      [(list* k guard more) #:when (kw-stx? k)
       (ast-begin (list (parse-exp guard) (nest more)) (loc-of guard))]
      [(list k) #:when (kw-stx? k)
       (bad k (format "~a needs an expression after it" (syntax-e k)))]
      [_
       ;; a run of [id seq] clauses: one for for*, all up to the next guard for for
       (define-values (run more)
         (if star?
             (values (list (first cs)) (rest cs))
             (splitf-at cs (lambda (c) (not (kw-stx? c))))))
       (define-values (ids inits) (for-clause-bindings run))
       (ast-call (ast-lambda ids (nest more) (loc-of (first run)))
                 inits
                 (loc-of (first run)))])))

;; for-clause-bindings : (listof syntax) -> (values (listof symbol) (listof ast))
;; [x seq] binds x to seq. [(k v) seq] binds both names; the lambda needs one
;; argument per name, so the extra names get a placeholder #f.
(define (for-clause-bindings clauses)
  (for/fold ([ids '()] [inits '()] #:result (values (reverse ids) (reverse inits)))
            ([c (in-list clauses)])
    (match (syntax->list c)
      [(list x seq) #:when (symbol? (syntax-e x))
       (values (cons (syntax-e x) ids) (cons (parse-exp seq) inits))]
      [(list xs seq) #:when (syntax->list xs)
       (define names (parse-param-list xs (syntax->list xs)))
       (when (null? names) (bad c "a for clause needs at least one name"))
       (define placeholders (for/list ([_ (in-list (rest names))]) (ast-lit #f (loc-of c))))
       (values (append (reverse names) ids)
               (append (reverse (cons (parse-exp seq) placeholders)) inits))]
      [_ (bad c "a for clause must look like [name sequence]")])))

;; parse-fold-accs : syntax ast loc -> ast
;; ([acc init] ... maybe #:result r) around the loop:
;;   ((lambda (acc ...) loop r) init ...)
(define (parse-fold-accs accs loop loc)
  (define parts (or (syntax->list accs)
                    (bad accs "expected accumulators like ([acc 0])")))
  (define-values (bindings tail) (splitf-at parts (lambda (p) (not (kw-stx? p)))))
  (define result
    (match tail
      ['() '()]
      [(list* _k r _) (list (parse-exp r))]
      [_ (bad accs "#:result needs an expression")]))
  (define-values (xs es) (for/lists (xs es) ([b (in-list bindings)])
                           (parse-binding b)))
  (ast-call (ast-lambda xs
                        (if (null? result) loop (ast-begin (cons loop result) loc))
                        loc)
            (map parse-exp es)
            loc))

;; ---------------------------------------------------------------------------
;; match
;;
;; Each clause binds its pattern variables around its body, so a clause is a
;; let of those variables. The value they get does not matter to the checks,
;; so it is a placeholder #f:
;;   (match e [(list a b) body] [_ other])
;;     => (begin e ((lambda (a b) body) #f #f) other)
;; Expressions inside a pattern, like the predicate in (? number? n) or the
;; function in (app f v), are checked in the scope around the match. A
;; #:when guard is part of its clause's body, so it sees the pattern variables.
;; Like let, an unused pattern variable is reported; use _ for "ignored".
;; ---------------------------------------------------------------------------

;; parse-match : syntax (listof syntax) loc -> ast
(define (parse-match stx args loc)
  (match args
    [(list e clauses ...)
     (define clause-asts (append-map parse-match-clause clauses))
     (ast-begin (cons (parse-exp e) clause-asts) loc)]
    [_ (bad stx "match expects an expression and clauses")]))

;; parse-match-clause : syntax -> (listof ast)
;; The expressions from the pattern, then the clause itself.
(define (parse-match-clause c)
  (define parts (syntax->list c))
  (unless (and parts (>= (length parts) 2))
    (bad c "a match clause must look like [pattern body ...]"))
  (define-values (vars refs) (pattern-bindings (first parts)))
  ;; [pat (=> fail) body ...] also binds fail
  (define-values (extra body)
    (match (rest parts)
      [(cons arrow more)
       #:when (match (syntax->list arrow)
                [(list a id) (and (eq? (syntax-e a) '=>) (symbol? (syntax-e id)))]
                [_ #f])
       (values (list (syntax-e (second (syntax->list arrow)))) more)]
      [b (values '() b)]))
  (define all-vars (remove-duplicates (append vars extra)))
  (define clause-loc (loc-of c))
  (define body-ast (parse-body c (drop-keywords body)))
  (append (map parse-exp refs)
          (list (if (null? all-vars)
                    body-ast
                    (ast-call (ast-lambda all-vars body-ast clause-loc)
                              (for/list ([_ (in-list all-vars)]) (ast-lit #f clause-loc))
                              clause-loc)))))

;; pattern-bindings : syntax -> (values (listof symbol) (listof syntax))
;; The names a match pattern binds, and the expressions inside it.
(define (pattern-bindings pat)
  (define vars '())
  (define refs '())
  (define (bind! s) (set! vars (cons (syntax-e s) vars)))
  (define (ref! s) (set! refs (cons s refs)))
  ;; _ binds nothing; ... ___ ..k __k are repetition markers
  (define (not-a-var? sym)
    (or (memq sym '(_ ... ___))
        (regexp-match? #rx"^(\\.\\.|__)[0-9]+$" (symbol->string sym))))
  (define (walk p)
    (define e (syntax-e p))
    (define l (syntax->list p))
    (cond
      [(symbol? e) (unless (not-a-var? e) (bind! p))]
      [(and l (pair? l))
       (define args (rest l))
       (case (syntax-e (first l))
         [(quote) (void)]
         [(quasiquote) (for-each qwalk args)]
         [(? app) (unless (null? args) (ref! (first args)) (for-each walk (rest args)))]
         [(==) (unless (null? args) (ref! (first args)))]
         [(regexp pregexp) (unless (null? args) (for-each walk (rest args)))]
         [(struct*) (for ([f (in-list (if (null? args) '() (rest args)))])
                      (match (syntax->list f)
                        [(list _field fp) (walk fp)]
                        [_ (void)]))]
         ;; list, list*, cons, vector, and, or, not, list-rest, a struct name, ...
         [else (for-each walk args)])]
      [else (void)]))                   ; a literal: number, string, #t, '(), ...
  (define (qwalk q)
    (define l (syntax->list q))
    (cond
      [(and l (pair? l) (memq (syntax-e (first l)) '(unquote unquote-splicing)))
       (for-each walk (rest l))]
      [l (for-each qwalk l)]
      [else (void)]))
  (walk pat)
  (values (reverse vars) (reverse refs)))

;; ---------------------------------------------------------------------------
;; Parameters and bodies
;; ---------------------------------------------------------------------------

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
;; A (begin ...) written directly in the body is spliced first (see
;; splice-begins), so a define inside it is an ordinary internal define.
(define (parse-body where body-forms)
  (match (splice-begins body-forms)
    [(list) (bad where "expected a body")]
    [(list one) (parse-exp one)]
    [body (ast-begin (map parse-exp body) (loc-of (first body)))]))

;; head-symbol : syntax -> (or symbol #f)
(define (head-symbol stx)
  (define l (syntax->list stx))
  (and l (pair? l) (symbol? (syntax-e (first l))) (syntax-e (first l))))
