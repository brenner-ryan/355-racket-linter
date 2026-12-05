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
;; so the pipeline runs end to end even while some modules are stubs.

(require racket/cmdline
         "common.rkt"
         "parse.rkt"
         "scope.rkt"
         "rules.rkt")

(provide format-diagnostic
         diagnostic<?
         sort-diagnostics
         filter-disabled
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
  (sort-diagnostics
   (append (scope program)
           (if (null? rules) '() (style rules program)))))

;; lint-file : path [(listof rule)] -> (listof diagnostic)
(define (lint-file path [rules default-rules])
  (lint-program (parse-file path) rules))

;; run-files : (listof path) [#:lint (path -> (listof diagnostic))]
;;             [#:disabled (listof symbol)] -> exit code
;; Lint each file in order, drop disabled rule ids, print the rest to stdout,
;; and report a file that fails (exn:fail) to stderr without stopping. Returns
;; the worst exit code, so a file whose warnings were all disabled counts as 0.
(define (run-files files #:lint [lint lint-file] #:disabled [disabled '()])
  (for/fold ([worst 0]) ([file (in-list files)])
    (with-handlers ([exn:fail?
                     (λ (e)
                       (eprintf "~a: error: ~a\n" file (exn-message e))
                       2)])
      (define ds (filter-disabled disabled (lint file)))
      (for ([d (in-list ds)])
        (displayln (format-diagnostic file d)))
      (max worst (exit-code ds)))))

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
