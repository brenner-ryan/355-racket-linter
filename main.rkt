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
;; Configuration: --disable <rule-id> turns a rule off (and optionally a .lintrc
;; file). Since Eni's rules are just functions in a list, disabling is a filter
;; over that list.
;;
;; This file is wired so the whole pipeline RUNS from day one, even while the
;; modules are stubs. As each module gets real, the output gets real.

(require racket/cmdline
         "common.rkt"
         "parse.rkt"
         "scope.rkt"
         "rules.rkt")

;; format-diagnostic : diagnostic -> string
(define (format-diagnostic d)
  (error 'format-diagnostic "not implemented yet — Drew (main.rkt)"))

;; lint-file : path -> (listof diagnostic)
(define (lint-file path)
  (error 'lint-file "not implemented yet — Drew (main.rkt)"))

;; entry point
(module+ main
  (command-line
   #:program "linter"
   #:args files
   (error 'main "not implemented yet — Drew (main.rkt)")))
