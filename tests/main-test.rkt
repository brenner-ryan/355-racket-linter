#lang racket
;; tests/main-test.rkt — Drew's tests for main.rkt reporting.
;; Formatting, sort order, exit behavior, parse errors, and contracts.

(require rackunit
         "../common.rkt"
         "../parse.rkt"
         "../main.rkt")

;; --- format-diagnostic -----------------------------------------------------

(check-equal?
 (format-diagnostic "input.rkt" (diagnostic 'unbound-var 'warning "x is unbound" '(12 4)))
 "input.rkt:12:4: warning: x is unbound  [unbound-var]")

(check-equal?
 (format-diagnostic "input.rkt" (diagnostic 'parse-error 'error "bad if" '(3 0)))
 "input.rkt:3:0: error: bad if  [parse-error]"
 "severity is printed as given, not hard-coded to warning")

(check-equal?
 (format-diagnostic "input.rkt" (diagnostic 'unused-var 'warning "y is unused" #f))
 "input.rkt: warning: y is unused  [unused-var]"
 "no location prints just the file")

(check-equal?
 (format-diagnostic (string->path "dir/a.rkt") (diagnostic 'r 'warning "m" '(1 2)))
 "dir/a.rkt:1:2: warning: m  [r]"
 "accepts a path as well as a string")

;; --- sorting -----------------------------------------------------------------

(define (d line col [id 'r])
  (diagnostic id 'warning "m" (and line (list line col))))

(check-equal?
 (map diagnostic-loc
      (sort-diagnostics (list (d 10 2) (d #f #f) (d 2 9) (d 10 1) (d 2 0))))
 (list '(2 0) '(2 9) '(10 1) '(10 2) #f)
 "line then column; no-location last")

(check-equal?
 (map diagnostic-rule-id
      (sort-diagnostics (list (d 5 5 'first) (d 1 1 'early) (d 5 5 'second))))
 '(early first second)
 "same location keeps reported order (stable)")

(check-false (diagnostic<? (d #f #f) (d 1 1)))
(check-false (diagnostic<? (d #f #f) (d #f #f)))
(check-true  (diagnostic<? (d 1 1) (d #f #f)))

(check-equal? (sort-diagnostics '()) '())

;; --- exit code -----------------------------------------------------------

(check-equal? (exit-code '()) 0)
(check-equal? (exit-code (list (d 1 1))) 1)

;; --- lint-program: merges scope + style results, then sorts ----------------

(let ([out (lint-program '() (list (λ (node) '()))
                         #:scope (λ (prog) (list (d 9 0 'scope-late) (d 1 0 'scope-early)))
                         #:style (λ (rules prog) (list (d 5 0 'style-mid) (d #f #f 'style-noloc))))])
  (check-equal? (map diagnostic-rule-id out)
                '(scope-early style-mid scope-late style-noloc)
                "both sources kept, merged in location order"))

(check-equal? (lint-program '() #:scope (λ (p) '()) #:style (λ (r p) '())) '())

(check-equal? (lint-program '() '()
                            #:scope (λ (p) '())
                            #:style (λ (r p) (error 'run-rules "not implemented yet")))
              '()
              "with no rules the style pass is skipped, so a stub run-rules can't crash it")

;; --- filter-disabled -----------------------------------------------------------

(let ([ds (list (d 1 0 'unbound-var) (d 2 0 'unused-var) (d 3 0 'unbound-var))])
  (check-equal? (filter-disabled '() ds) ds "nothing disabled keeps everything")
  (check-equal? (map diagnostic-rule-id (filter-disabled '(unbound-var) ds))
                '(unused-var)
                "drops every diagnostic with a disabled id")
  (check-equal? (filter-disabled '(unbound-var unused-var) ds) '()
                "several ids can be disabled at once")
  (check-equal? (filter-disabled '(no-such-rule) ds) ds
                "an id nothing reports changes nothing"))

;; --- lint-program end to end, with Ryan's real check-scope -------------------
;;   (define (f)        <- line 1
;;     (define y 5)     <- line 2: y is never used
;;     (if x #t #f))    <- line 3: x is never defined
;;   (f)                <- line 4
;; y is an internal define on purpose: unused top-level defines are not
;; reported (#19, decided in #21), but unused internal ones always are.
;; The rule list is '() on purpose too: this checks the scope half only, so it
;; stays true once Eni's rules are switched on (they would also flag the if).

(define pipeline-program
  (list (ast-define 'f
                    (ast-lambda '()
                                (ast-begin (list (ast-define 'y (ast-lit 5 '(2 12)) '(2 2))
                                                 (ast-if (ast-var 'x '(3 6))
                                                         (ast-lit #t '(3 8))
                                                         (ast-lit #f '(3 11))
                                                         '(3 2)))
                                           '(1 0))
                                '(1 0))
                    '(1 0))
        (ast-call (ast-var 'f '(4 1)) '() '(4 0))))

(check-equal? (map (λ (d) (format-diagnostic "prog" d)) (lint-program pipeline-program '()))
              '("prog:2:2: warning: y is defined but never used  [unused-var]"
                "prog:3:6: warning: x is unbound  [unbound-var]")
              "the real pipeline finds both planted problems, in order")

;; --- default-rules: the style rules run without passing a rule list --------
;;   (if #t #t #f)   <- constant test, and (if x #t #f) is just x

(check-equal? (map diagnostic-rule-id
                   (lint-program (list (ast-if (ast-lit #t '(1 4))
                                               (ast-lit #t '(1 7))
                                               (ast-lit #f '(1 10))
                                               '(1 0)))))
              '(if-true-false constant-if)
              "lint-program runs Eni's all-rules by default")

;; --- run-files: printing, error isolation, exit code ------------------------

(define (fake-lint file)
  (match file
    ["bad.rkt"  (error 'parse-file "boom")]
    ["warn.rkt" (list (d 2 1 'b) (d 1 0 'a))]
    ["ok.rkt"   '()]))

(let* ([code #f]
       [err (open-output-string)]
       [out (with-output-to-string
              (λ () (parameterize ([current-error-port err])
                      (set! code (run-files '("ok.rkt" "warn.rkt") #:lint fake-lint)))))])
  (check-equal? out "warn.rkt:2:1: warning: m  [b]\nwarn.rkt:1:0: warning: m  [a]\n"
                "run-files prints what lint returns, in that order")
  (check-equal? code 1)
  (check-equal? (get-output-string err) ""))

(let* ([code #f]
       [err (open-output-string)]
       [out (with-output-to-string
              (λ () (parameterize ([current-error-port err])
                      (set! code (run-files '("bad.rkt" "warn.rkt") #:lint fake-lint)))))])
  (check-equal? code 2 "a failing file makes the exit code 2")
  (check-regexp-match #rx"^bad.rkt: error: parse-file: boom" (get-output-string err))
  (check-regexp-match #rx"warn.rkt:2:1" out "later files are still linted"))

(check-equal? (with-output-to-string (λ () (check-equal? (run-files '("ok.rkt") #:lint fake-lint) 0))) "")

;; --- run-files with --disable -------------------------------------------------

(let* ([code #f]
       [out (with-output-to-string
              (λ () (set! code (run-files '("warn.rkt") #:lint fake-lint #:disabled '(a)))))])
  (check-equal? out "warn.rkt:2:1: warning: m  [b]\n" "disabled id is not printed")
  (check-equal? code 1 "the remaining warning still sets exit 1"))

(let* ([code #f]
       [out (with-output-to-string
              (λ () (set! code (run-files '("warn.rkt") #:lint fake-lint #:disabled '(a b)))))])
  (check-equal? out "")
  (check-equal? code 0 "every warning disabled means a clean exit"))

;; a --disable id that matches nothing is probably a typo, so it gets a note
(let* ([err (open-output-string)]
       [out (with-output-to-string
              (λ () (parameterize ([current-error-port err])
                      (run-files '("warn.rkt") #:lint fake-lint #:disabled '(a unused)))))])
  (check-equal? out "warn.rkt:2:1: warning: m  [b]\n")
  (check-equal? (get-output-string err)
                "linter: note: --disable unused matched no warnings; check the rule id spelling\n"
                "only the id that matched nothing gets a note"))

;; --- format-error: parse errors are printed at their location ---------------

(define (parse-error msg loc)
  (exn:fail:parse msg (current-continuation-marks) loc))

(check-equal?
 (format-error "f.rkt" (parse-error "3:14: if expects a test\n  in: (if x)" '(3 14)))
 "f.rkt:3:14: error: if expects a test\n  in: (if x)"
 "the line:col prefix moves to the front, like a warning")

(check-equal?
 (format-error "f.rkt" (parse-error "2:0: C:/My Shiz/f.rkt:2:0: read-syntax: expected a `)`" '(2 0)))
 "f.rkt:2:0: error: read-syntax: expected a `)`"
 "a reader error's repeated path and location are dropped, even with spaces in the path")

(check-equal?
 (format-error "f.rkt" (parse-error "something odd" #f))
 "f.rkt: error: something odd"
 "a parse error with no location prints just the file")

(check-equal?
 (format-error "f.rkt" (exn:fail "boom" (current-continuation-marks)))
 "f.rkt: error: boom"
 "any other failure prints just the file")

;; --- contracts at the module boundaries ---------------------------------------
;; A checker that returns the wrong kind of value is blamed by name, instead of
;; crashing later somewhere unrelated (like the sort).

(check-exn #rx"blaming: scope.rkt \\(Ryan\\)"
           (λ () (lint-program '() '() #:scope (λ (p) (list "not a diagnostic"))))
           "check-scope returning a non-diagnostic blames scope.rkt")

(check-exn #rx"blaming: rules.rkt \\(Eni\\)"
           (λ () (lint-program '() (list (λ (node) '()))
                               #:scope (λ (p) '())
                               #:style (λ (r p) (list (diagnostic 'x 'warning "m" '(0 0))))))
           "a diagnostic at line 0 (lines start at 1) blames rules.rkt")

(check-exn #rx"blaming: main.rkt"
           (λ () (lint-program (list 'not-an-ast) '() #:scope (λ (p) '())))
           "main passing a non-AST to a checker blames main itself")

(check-exn #rx"blaming: main.rkt"
           (λ () (lint-program '() (list 'not-a-function)
                               #:scope (λ (p) '()) #:style (λ (r p) '())))
           "a rule list with a non-function in it blames main, which passed it")
