#lang racket
;; main.rkt — command-line driver and reporting.  OWNER: Drew
;;
;; Connects every module into one working linter:
;;   1. parse each file          (Yohann:  parse-file)
;;   2. run the scope checks      (Ryan:    check-scope)
;;   3. run the style rules       (Eni:     run-rules)
;;   4. collect all diagnostics, sort by location, print compiler-style:
;;        file.rkt:12:4: warning: <message>  [rule-id]
;;   5. exit non-zero when there are warnings, so it works in scripts
;;
;; Configuration: --disable <rule-id> turns a rule off; repeat it to turn off
;; several. It filters the diagnostics by rule-id (see filter-disabled), so it
;; works for Ryan's scope checks and Eni's style rules alike.
;;
;; Exit codes:  0 = no diagnostics,  1 = diagnostics reported,
;;              2 = a file could not be linted (parse error, crash in a module).
;; A failure in one file is reported and the remaining files are still linted,
;; so the pipeline runs end to end even while some modules are stubs. A parse
;; error is printed at its location:  file.rkt:3:14: error: <message>
;;
;; Module boundaries are checked with contracts (see "Contracts" below): if a
;; module hands main the wrong kind of value, the error names that module.

(require racket/cmdline
         racket/contract
         "common.rkt"
         "parse.rkt"
         "scope.rkt"
         "rules.rkt")

(provide format-diagnostic
         diagnostic<?
         sort-diagnostics
         filter-disabled
         format-error
         lint-program
         lint-file
         run-files
         exit-code
         default-rules)

;; The rule list handed to run-rules.
;; TODO: replace with Eni's exported rule list (e.g. all-rules) once rules.rkt
;; provides one. Until then no style rules run.
(define default-rules '())

;; ---------------------------------------------------------------------------
;; Contracts at the module boundaries
;;
;; A contract is a check on the values that cross between two modules. Each
;; teammate's function is wrapped with `contract`, naming two parties:
;;   - the module that wrote the function (it promises the RESULT), and
;;   - main.rkt, which calls it (it promises the ARGUMENTS).
;; If a value breaks the contract, Racket raises an error that blames the
;; party at fault, e.g. "blaming: scope.rkt (Ryan)" when check-scope returns
;; something that is not a list of diagnostics. Without this the bad value
;; would travel on and crash later somewhere unrelated, like in the sort.
;;
;; The AST check is shallow (is the top node an AST struct?), so it costs
;; little; the diagnostic check looks at every field, since main prints them.
;; ---------------------------------------------------------------------------

(define ast/c
  (or/c ast-var? ast-lit? ast-call? ast-if? ast-lambda? ast-begin? ast-define?))

(define loc/c
  (or/c #f (list/c exact-positive-integer? exact-nonnegative-integer?)))

(define diagnostic/c
  (struct/c diagnostic symbol? (or/c 'warning 'error) string? loc/c))

(define parse-file/c  (-> path-string? (listof ast/c)))
(define check-scope/c (-> (listof ast/c) (listof diagnostic/c)))
(define run-rules/c   (-> (listof procedure?) (listof ast/c) (listof diagnostic/c)))

;; with-contract : contract procedure string -> procedure
;; `owner` is the module blamed when the function returns a bad value.
(define (with-contract ctc f owner)
  (contract ctc f owner "main.rkt"))

(define checked-parse-file (with-contract parse-file/c parse-file "parse.rkt (Yohann)"))

;; ---------------------------------------------------------------------------
;; Reporting
;; ---------------------------------------------------------------------------

;; format-diagnostic : (or path string) diagnostic -> string
;; "file:line:col: severity: message  [rule-id]"; with no location, "file: ...".
(define (format-diagnostic file d)
  (define where
    (match (diagnostic-loc d)
      [(list line col) (format "~a:~a:~a" file line col)]
      [_ (format "~a" file)]))
  (format "~a: ~a: ~a  [~a]"
          where
          (diagnostic-severity d)
          (diagnostic-message d)
          (diagnostic-rule-id d)))

;; diagnostic<? : diagnostic diagnostic -> boolean
;; Order by line, then column. Diagnostics without a location sort last.
(define (diagnostic<? a b)
  (match* ((diagnostic-loc a) (diagnostic-loc b))
    [((list la ca) (list lb cb)) (or (< la lb) (and (= la lb) (< ca cb)))]
    [((list _ _) _) #t]
    [(_ _) #f]))

;; sort-diagnostics : (listof diagnostic) -> (listof diagnostic)
;; Stable, so diagnostics at the same location keep their reported order.
(define (sort-diagnostics ds)
  (sort ds diagnostic<?))

;; filter-disabled : (listof symbol) (listof diagnostic) -> (listof diagnostic)
;; Drop every diagnostic whose rule-id was turned off with --disable. Filtering
;; the diagnostics (not the rule list) means one flag works the same for scope
;; checks and style rules: anything with a rule-id can be disabled.
(define (filter-disabled disabled ds)
  (filter (λ (d) (not (memq (diagnostic-rule-id d) disabled))) ds))

;; format-error : (or path string) exn -> string
;; How a file that could not be linted is reported. A parse error carries its
;; location, so it is printed like a warning: "file:line:col: error: ...".
;; Anything else (a crash in a module, a contract violation) has no location.
(define (format-error file e)
  (match e
    [(exn:fail:parse msg _ (list line col))
     (format "~a:~a:~a: error: ~a" file line col (strip-loc-prefix msg line col))]
    [_ (format "~a: error: ~a" file (exn-message e))]))

;; strip-loc-prefix : string int int -> string
;; parse.rkt starts its messages with "line:col: ", and the reader's own
;; messages repeat it after the path ("2:0: C:/x/f.rkt:2:0: read-syntax: ...").
;; Both are dropped, since format-error already prints the location up front.
(define (strip-loc-prefix msg line col)
  (define lc (format "~a:~a: " line col))
  (define rest (if (string-prefix? msg lc) (substring msg (string-length lc)) msg))
  (match (regexp-match-positions (regexp (string-append "^[^\n]*?:" (regexp-quote lc))) rest)
    [(list (cons _ end)) (substring rest end)]
    [_ rest]))

;; exit-code : (listof diagnostic) -> (or 0 1)
(define (exit-code ds)
  (if (null? ds) 0 1))

;; ---------------------------------------------------------------------------
;; Pipeline
;; ---------------------------------------------------------------------------

;; lint-program : (listof ast) [(listof rule)] -> (listof diagnostic)
;; Scope checks + style rules over an already-parsed program, sorted.
;; #:scope / #:style default to the real checkers; tests pass fakes.
(define (lint-program program [rules default-rules]
                      #:scope [scope check-scope]
                      #:style [style run-rules])
  ;; With no rules there is nothing for the style pass to do, so it is not
  ;; called. Same result as running zero rules, and it lets the linter run
  ;; end to end while rules.rkt is still a stub.
  (define checked-scope (with-contract check-scope/c scope "scope.rkt (Ryan)"))
  (define checked-style (with-contract run-rules/c style "rules.rkt (Eni)"))
  (sort-diagnostics
   (append (checked-scope program)
           (if (null? rules) '() (checked-style rules program)))))

;; lint-file : path [(listof rule)] -> (listof diagnostic)
(define (lint-file path [rules default-rules])
  (lint-program (checked-parse-file path) rules))

;; run-file : (or path string) (path -> (listof diagnostic)) (listof symbol)
;;            -> (values exit-code (listof diagnostic))
;; Lint one file, drop disabled rule ids, and print the rest to stdout. A file
;; that fails (exn:fail) is reported to stderr and gives exit code 2. Also
;; returns every diagnostic BEFORE filtering, so run-files can tell which
;; --disable ids matched something.
(define (run-file file lint disabled)
  (with-handlers ([exn:fail?
                   (λ (e)
                     (eprintf "~a\n" (format-error file e))
                     (values 2 '()))])
    (define all (lint file))
    (define ds (filter-disabled disabled all))
    (for ([d (in-list ds)])
      (displayln (format-diagnostic file d)))
    (values (exit-code ds) all)))

;; run-files : (listof path) [#:lint (path -> (listof diagnostic))]
;;             [#:disabled (listof symbol)] -> exit code
;; Lint each file in order without stopping at a failure, and return the worst
;; exit code, so a file whose warnings were all disabled counts as 0.
;; A --disable id that matched no warning in any file is probably a typo
;; (--disable unused for unused-var), so it gets a note on stderr.
(define (run-files files #:lint [lint lint-file] #:disabled [disabled '()])
  (define-values (worst reported)
    (for/fold ([worst 0] [reported '()]) ([file (in-list files)])
      (define-values (code all) (run-file file lint disabled))
      (values (max worst code) (append (map diagnostic-rule-id all) reported))))
  (flush-output)                        ; so the notes come after the warnings
  (for ([id (in-list (remove-duplicates disabled))]
        #:unless (memq id reported))
    (eprintf "linter: note: --disable ~a matched no warnings; check the rule id spelling\n" id))
  worst)

;; ---------------------------------------------------------------------------
;; Entry point
;; ---------------------------------------------------------------------------

(module+ main
  (define disabled '())
  (command-line
   #:program "linter"
   #:multi
   [("--disable") rule-id
                  "Turn off one rule by id, e.g. --disable unused-var (repeatable)"
                  (set! disabled (cons (string->symbol rule-id) disabled))]
   #:args files
   (when (null? files)
     (eprintf "linter: no input files\n")
     (exit 2))
   (exit (run-files files #:disabled disabled))))
