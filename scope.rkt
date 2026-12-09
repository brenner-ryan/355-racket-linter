#lang racket
;; scope.rkt: scope and binding analysis.  OWNER: Ryan
;;
;; Walks the AST carrying an environment (the names in scope), the same idea as
;; the environment-based interpreters from class, and returns a list of
;; diagnostics. Four checks, one per task:
;;
;;   unbound   a name is used that was never defined
;;   unused    a name is defined but never used
;;   shadow    an inner name hides an outer one with the same name
;;   arity     a function is called with the wrong NUMBER of arguments
;;             (record each define's param count, check every call site)
;;
;; Boundary with Eni (rules.rkt): you own variables and calls, Eni owns style,
;; so you don't both report the same thing.
;;
;; The walk (shared by all checks)
;;   The environment is an immutable hash from a name to a `binding` record.
;;   Entering a lambda builds a new hash that extends the old one, so the outer
;;   environment is untouched when the walk comes back out. That is lexical
;;   (static) scoping: what a name means depends on where it sits in the text,
;;   not on when the code runs. Bodies (the top level, and a lambda body that is
;;   an ast-begin) pre-bind all of their defines before walking any form, like
;;   letrec*, so a function can call one defined later in the same body.
;;
;;   A `binding` has a mutable `used?` flag. Looking a name up sets it. A nested
;;   lambda looks names up in the environment it was written in, so a use inside
;;   it marks the outer binding. This is closure capture: the inner function
;;   keeps its outer variables alive, so such a use counts.
;;
;; Rule ids (used by main's --disable): unbound-var unused-var shadowing
;; arity-mismatch.
;;
;; You can develop against examples/sample-asts.rkt today, before parse.rkt works.

(require "common.rkt")

(provide check-scope
         scope-trace)

;; ---------------------------------------------------------------------------
;; Bindings and the environment
;; ---------------------------------------------------------------------------

;; A name introduced by a define or a lambda parameter.
;;   loc     where to report a problem with this binding
;;   used?   set when a lookup finds it
;;   arity   param count if the name is bound to a lambda by a define, else #f
;;   def?    #t for a define (as opposed to a lambda param)
;;   refs    for a define: the other defines its value mentions (call-graph edges)
;;   lambda-params: for a define whose value is a lambda, the list of param symbols
;;   tentative-shadow-warnings: for a define whose value is a lambda, tentative shadowing warnings for params
(struct binding (name loc [used? #:mutable] [arity #:mutable]
                      [def? #:auto #:mutable] [refs #:auto #:mutable]
                      [lambda-params #:auto #:mutable]
                      [tentative-shadow-warnings #:auto #:mutable])
  #:auto-value #f)

;; extend : env (listof binding) -> env
;; A new environment with the bindings added; the old one is not changed.
(define (extend env bindings)
  (for/fold ([e env]) ([b (in-list bindings)])
    (hash-set e (binding-name b) b)))

;; A fixed set of known names, so that (display x) or (check-equal? a b) is not
;; unbound. Built by querying each library's exports (all phases, value and
;; syntax names). This is deterministic for a given Racket version.
;; racket: the language every file uses.
;; rackunit: nearly every 355 file has (require rackunit) for its tests (#24).
;;   The parser does not report a file's requires yet, so other libraries'
;;   names can still show as unbound.
(define builtin-libraries '(racket rackunit))

(define (library-names lib)
  (dynamic-require lib #f)
  (define-values (vals syms) (module->exports lib))
  (define (extract-names exports)
    (apply append
           (map (lambda (phase-group)
                  (map (lambda (e) (car e)) (cdr phase-group)))
                exports)))
  (append (extract-names vals) (extract-names syms)))

(define racket-builtins
  (apply seteq (append-map library-names builtin-libraries)))

;; ---------------------------------------------------------------------------
;; Helpers for building diagnostics and bindings
;; ---------------------------------------------------------------------------

;; warn : symbol loc string any ... -> diagnostic
(define (warn rule loc fmt . args)
  (diagnostic rule 'warning (apply format fmt args) loc))

;; lambda-arity : ast -> (or number #f)
;; The param count when the value is a lambda; #f for anything else.
(define (lambda-arity value)
  (and (ast-lambda? value) (length (ast-lambda-params value))))

;; define-bindings : (listof ast-define) -> (listof binding)
;; One binding per distinct name, in order of first definition. A name defined
;; twice keeps its first loc and loses its arity, since we cannot tell which
;; definition a call will reach.
(define (define-bindings defs)
  (define (add acc d)
    (match-define (ast-define name value loc) d)
    (define old (findf (lambda (b) (eq? (binding-name b) name)) acc))
    (cond [old (set-binding-arity! old #f) acc]
          [else (let ([nb (binding name loc #f (lambda-arity value))])
                  (set-binding-def?! nb #t)
                  (cons nb acc))]))
  (reverse (for/fold ([acc '()]) ([d (in-list defs)]) (add acc d))))

;; ---------------------------------------------------------------------------
;; The walk
;; ---------------------------------------------------------------------------

;; check-scope : (listof ast) -> (listof diagnostic)
;; Run all the binding checks over a parsed program.
;; The top level is one body: every top-level define is visible program-wide.
(define (check-scope program)
  (define tops (define-bindings (filter ast-define? program)))
  (define env (extend (hasheq) tops))
  (define groups (box '()))
  (parameterize ([pending groups])
    (define ds (walk-forms program env))
    ;; Top-level defines stash their params' shadowing warnings on the binding
    ;; (same as internal defines), to be cancelled at a call site where the
    ;; param is passed the outer binding. Collect whatever survived the walk.
    (define late (append (collect-tentative-shadow-warnings tops)
                         (resolve-unused (reverse (unbox groups)))))
    (trace! 'finish #f late)
    (append ds late)))

;; ---------------------------------------------------------------------------
;; Tracing (for demo.rkt)
;; scope-trace : (or #f (symbol (or ast #f) any -> void))
;; When set, the walk calls it as it goes:
;;   'enter  node  names-in-scope   before a node is checked
;;   'leave  node  diagnostics      after it, with every diagnostic from it and
;;                                  below (a caller can tell new ones by eq?)
;;   'finish #f    diagnostics      the ones only known at the end (unused,
;;                                  surviving shadowing)
;; Off (#f) by default, and it never changes what check-scope returns.
;; ---------------------------------------------------------------------------
(define scope-trace (make-parameter #f))

(define (trace! event node payload)
  (define t (scope-trace))
  (when t (t event node payload)))

;; walk : ast env -> (listof diagnostic)
(define (walk node env)
  (trace! 'enter node (hash-keys env))
  (define ds (walk-node node env))
  (trace! 'leave node ds)
  ds)

(define (walk-node node env)
  (match node
    [(ast-var name loc)        (walk-var name loc env)]
    [(ast-lit _ _)             '()]
    [(ast-call fn args loc)    (walk-call fn args loc env)]
    [(ast-if test then else _) (walk-all (list test then else) env)]
    [(ast-lambda params body loc) (walk-lambda params body loc env #f)]
    [(ast-begin exprs _)       (walk-all exprs env)]
    ;; a define that is not directly in a body binds nothing; just walk its value
    [(ast-define _ value _)    (walk value env)]))

;; walk-all : (listof ast) env -> (listof diagnostic)
(define (walk-all nodes env)
  (append-map (lambda (n) (walk n env)) nodes))

;; walk-forms : (listof ast) env -> (listof diagnostic)
;; Walk the forms of a body whose defines are already in env.
(define (walk-forms forms env)
  (append-map (lambda (f)
                (match f
                  [(ast-define name value _)
                   (trace! 'enter f (hash-keys env))
                   (define ds (walk-define (hash-ref env name) value env))
                   (trace! 'leave f ds)
                   ds]
                  [_ (walk f env)]))
              forms))

;; cancel-tentative-shadow-warnings : binding (listof ast) env -> void
;; When a define with lambda params is called, check if any arg is an ast-var
;; with the same name as the param at that position, referring to an outer binding.
;; If so, remove the tentative shadowing warning for that param.
(define (cancel-tentative-shadow-warnings define-binding args env)
  (define tentative (binding-tentative-shadow-warnings define-binding))
  (when (and tentative (not (null? tentative)))
    (define lambda-params (binding-lambda-params define-binding))
    (define remaining
      (for/list ([diag (in-list tentative)])
        (define msg (diagnostic-message diag))
        (define param-name (string->symbol (car (regexp-match #rx"^([^ ]+)" msg))))
        (define param-idx (for/first ([p (in-list lambda-params)] [i (in-naturals)] #:when (eq? p param-name)) i))
        (define should-cancel
          (and param-idx
               (< param-idx (length args))
               (let ([arg (list-ref args param-idx)])
                 (and (ast-var? arg)
                      (eq? (ast-var-name arg) param-name)
                      (hash-has-key? env param-name)))))
        (if should-cancel
            #f
            diag)))
    (set-binding-tentative-shadow-warnings! define-binding (filter identity remaining))))

;; collect-tentative-shadow-warnings : (listof binding) -> (listof diagnostic)
;; Collect any remaining tentative shadowing warnings from the given define bindings.
(define (collect-tentative-shadow-warnings dbinds)
  (apply append (filter (lambda (x) (not (eq? x #f))) (map (lambda (b) (binding-tentative-shadow-warnings b)) dbinds))))

;; current-owner : the define whose value is being walked, or #f at the top level
;; or inside a let-style lambda that is not in any define.
(define current-owner (make-parameter #f))

;; walk-define : binding ast env -> (listof diagnostic)
;; A define sees its own name, so recursion works. Uses of other defines from
;; inside this value are recorded as call-graph edges, not as uses (see
;; unused-var below), so the owner is set while the value is walked.
(define (walk-define b value env)
  (parameterize ([current-owner b])
    (define ds (walk value env))
    (when (ast-lambda? value)
      (set-binding-lambda-params! b (ast-lambda-params value)))
    ds))

;; note-use! : binding -> void
;; A mention of a define from inside another define is an edge in the call
;; graph; a mention of itself is ignored. Anything else is a real use.
(define (note-use! b)
  (define owner (current-owner))
  (cond [(and (binding-def? b) owner)
         (unless (eq? owner b)
           (set-binding-refs! owner (cons b (or (binding-refs owner) '()))))]
        [else (set-binding-used?! b #t)]))

;; ---------------------------------------------------------------------------
;; unbound-var
;;
;; A variable reference with no binding is a free variable of the whole program:
;; nothing in the surrounding lexical scopes defines it. We look the name up in
;; the environment built from the enclosing lambdas and the top-level defines.
;; If that fails and it is not a builtin, the program would raise "unbound
;; identifier" when run, and we say so without running it.
;; Top-level defines are all in the environment from the start, so a function
;; may refer to one defined further down the file (it only runs later).
;; ---------------------------------------------------------------------------

;; walk-var : symbol loc env -> (listof diagnostic)
(define (walk-var name loc env)
  (define b (hash-ref env name #f))
  (cond [b (note-use! b) '()]
        [(set-member? racket-builtins name) '()]
        [else (list (warn 'unbound-var loc "~a is unbound" name))]))

;; walk-call : ast (listof ast) loc env -> (listof diagnostic)
;; (let ([x 1]) body) is the call ((lambda (x) body) 1). The arguments are
;; walked in the outer environment, the lambda in an extended one.
(define (walk-call fn args loc env)
  (define arity-ds (arity-diagnostics fn args loc env))
  (match fn
    [(ast-lambda params body _)
     (append arity-ds
             (walk-all args env)
             (walk-lambda params body loc env #t args))]
    [(ast-var name _)
     (define b (hash-ref env name #f))
     (when (and b (binding-def? b) (binding-lambda-params b))
       (cancel-tentative-shadow-warnings b args env))
     (append arity-ds (walk fn env) (walk-all args env))]
    [_ (append arity-ds (walk fn env) (walk-all args env))]))

;; walk-lambda : (listof symbol) ast loc env boolean (or (listof ast) #f) -> (listof diagnostic)
;; `bloc` is the loc of whatever binds the params: the lambda, or for a
;; let-style lambda the call. `let?` means the lambda is applied right away.
;; `inits` is the list of init expressions for let-style bindings (parallel to params).
(define (walk-lambda params body bloc env let? [inits #f])
  (define forms (if (ast-begin? body) (ast-begin-exprs body) (list body)))
  (define pbinds (for/list ([p (in-list params)]) (binding p bloc #f #f)))
  (define dbinds (define-bindings (filter ast-define? forms)))
  (define with-params (extend env pbinds))
  (define inner (extend with-params dbinds))
  (define owner (current-owner))
  (define pbind-diags
    (if (and owner (binding-def? owner) (not let?))
        (let ([tentative (shadow-diagnostics pbinds env inits)])
          (when (not (null? tentative))
            (set-binding-tentative-shadow-warnings! owner tentative))
          '())
        (shadow-diagnostics pbinds env inits)))
  (append pbind-diags
          (shadow-diagnostics dbinds with-params)
          (duplicate-param-diagnostics params bloc)
          (parameterize ([current-owner #f])
            (walk-forms forms inner))
          (collect-tentative-shadow-warnings dbinds)
          ;; Dedupe param bindings by name before the unused check: a duplicate
          ;; param (e.g. (lambda (a a) ...)) makes two bindings with one name,
          ;; and only the one actually in scope (the last) can be marked used.
          ;; The duplicate is reported by duplicate-param-diagnostics, so don't
          ;; also flag it as unused. Keep the last binding per name, matching
          ;; what `extend` put in the environment.
          (unused-diagnostics (append (if let? (dedupe-bindings-by-name pbinds) '()) dbinds) '())))

;; dedupe-bindings-by-name : (listof binding) -> (listof binding)
;; Keep one binding per name, the last occurrence, which is the one `extend`
;; leaves in the environment (so it is the one a use can mark).
(define (dedupe-bindings-by-name bindings)
  (define last-by-name
    (for/fold ([h (hasheq)]) ([b (in-list bindings)])
      (hash-set h (binding-name b) b)))
  (for/list ([b (in-list bindings)] #:when (eq? b (hash-ref last-by-name (binding-name b))))
    b))

;; ---------------------------------------------------------------------------
;; unused-var
;;
;; A binding that no lookup ever reached is never used. Which bindings we ask
;; about:
;;   - top-level and internal defines
;;   - the params of a let-style lambda (an immediately applied lambda, which is
;;     what the parser makes out of `let`). The programmer wrote that name just
;;     to use it, so an unused one is a mistake.
;;   - NOT the params of an ordinary lambda: a callback often has to accept
;;     arguments it ignores, as in (map (lambda (x) 1) lst).
;; Names starting with _ are exempt, and so is a top-level `main`, which is an
;; entry point that nothing in the file calls.
;; Closures matter here: a use inside a nested lambda marks the outer binding,
;; because the nested lambda looks the name up in the environment it captured.
;; ---------------------------------------------------------------------------

;; Mutual recursion: a define counts as used only if it is reachable from
;; something that runs: a top-level expression, `main`, a _name, a let binding's
;; body. Defines that only call each other are dead as a group, so both warn.
;; While walking, a mention of a define from inside another define is recorded
;; as an edge (note-use!). Once the whole program is walked, resolve-unused
;; follows the edges from every root.

;; pending : box of (listof (cons (listof binding) (listof symbol))), or #f
(define pending (make-parameter #f))

;; unused-diagnostics : (listof binding) (listof symbol) -> '()
;; Register a group of bindings to be checked once the walk is done. Returns no
;; diagnostics now; resolve-unused produces them at the end.
(define (unused-diagnostics bindings exempt)
  (set-box! (pending) (cons (cons bindings exempt) (unbox (pending))))
  '())

(define (root? b exempt)
  (or (binding-used? b)
      (memq (binding-name b) exempt)
      (string-prefix? (symbol->string (binding-name b)) "_")))

;; resolve-unused : (listof (cons (listof binding) (listof symbol))) -> (listof diagnostic)
(define (resolve-unused groups)
  (define queue
    (for*/list ([g (in-list groups)] [b (in-list (car g))] #:when (root? b (cdr g))) b))
  (let loop ([q queue])
    (unless (null? q)
      (define fresh
        (for/list ([r (in-list (or (binding-refs (car q)) '()))]
                   #:unless (binding-used? r))
          (set-binding-used?! r #t)
          r))
      (loop (append (cdr q) fresh))))
  (for*/list ([g (in-list groups)]
              [b (in-list (car g))]
              #:unless (root? b (cdr g)))
    (warn 'unused-var (binding-loc b)
          "~a is defined but never used" (binding-name b))))

;; ---------------------------------------------------------------------------
;; shadowing
;;
;; A new binding shadows an outer one when the name is already in the
;; environment at the point where the new binding is made. Lexical scoping
;; says the inner name wins inside its scope, so the outer variable becomes
;; unreachable there, which is usually a slip. The check is made against the
;; environment as it was before the new binding was added.
;;   - Params and internal defines are checked; the outer binding must be a
;;     user one (a param, an internal define or a top-level define).
;;   - Shadowing a builtin is not reported: (lambda (list) ...) is common.
;;   - Sibling scopes are not shadowing. Two separate lambdas that both take x
;;     never meet, because each environment is extended from the same outer one
;;     and the extension is dropped when the walk leaves the lambda.
;;   - A bare _ is not reported, it means "ignored".
;; A top-level name defined twice is a redefinition, not shadowing, and is not
;; handled here since top-level bindings are never checked against themselves.
;; ---------------------------------------------------------------------------

;; shadow-diagnostics : (listof binding) env (or (listof ast) #f) -> (listof diagnostic)
;; `outer` is the environment before these bindings were added.
;; `inits` is a list of init expressions parallel to bindings (for let-style bindings).
;; When an init is a variable reference with the same name as the binding, no warning.
(define (shadow-diagnostics bindings outer [inits #f])
  (for/list ([b (in-list bindings)]
             [init (in-list (or inits (make-list (length bindings) #f)))]
             #:when (hash-has-key? outer (binding-name b))
             #:unless (eq? (binding-name b) '_)
             #:unless (and init (ast-var? init)
                           (eq? (ast-var-name init) (binding-name b))))
    (warn 'shadowing (binding-loc b)
          "~a shadows an outer binding of ~a" (binding-name b) (binding-name b))))

;; duplicate-param-diagnostics : (listof symbol) loc -> (listof diagnostic)
;; Report any duplicate names in the param list. Racket rejects a lambda with
;; duplicate formals outright, so this is an 'error, not a 'warning.
(define (duplicate-param-diagnostics params loc)
  (define seen '())
  (append-map (lambda (p)
                (cond [(memq p seen)
                       (list (diagnostic 'duplicate-param 'error
                                         (format "~a is a duplicate parameter name" p)
                                         loc))]
                      [else (set! seen (cons p seen)) '()]))
              params))
;; ---------------------------------------------------------------------------
;; arity-mismatch
;;
;; Calling a procedure with the wrong number of arguments is an error at call
;; time in Racket. When the callee is a name we can resolve to a lambda, the
;; mismatch is visible from the text alone, so this is a static version of that
;; runtime check.
;;   - A define whose value is a lambda records its param count in its binding
;;     (a name defined twice records none, see define-bindings).
;;   - At a call whose fn is a variable, resolve the name through the
;;     environment. This is why scoping matters here: if a local param or
;;     define hides the function, the lookup finds that binding instead, which
;;     has no arity, and nothing is reported. Calling the wrong function by
;;     mistake would be worse than staying quiet.
;;   - A call whose fn is a lambda written in place (the shape of `let`)
;;     compares args against that lambda's params directly.
;;   - Builtins, params and other higher-order values have no known arity, so
;;     they are never reported.
;; ---------------------------------------------------------------------------

;; arity-diagnostics : ast (listof ast) loc env -> (listof diagnostic)
(define (arity-diagnostics fn args loc env)
  (define-values (name expected)
    (match fn
      [(ast-lambda params _ _) (values "anonymous lambda" (length params))]
      [(ast-var name _)
       (define b (hash-ref env name #f))
       (values name (and b (binding-arity b)))]
      [_ (values #f #f)]))
  (if (and expected (not (= expected (length args))))
      (list (warn 'arity-mismatch loc "~a expects ~a ~a but got ~a"
                  name expected (if (= expected 1) "argument" "arguments")
                  (length args)))
      '()))
