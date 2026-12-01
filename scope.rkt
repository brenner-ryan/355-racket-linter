#lang racket
;; scope.rkt — scope and binding analysis.  OWNER: Ryan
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
;; You can develop against examples/sample-asts.rkt today, before parse.rkt works.

(require "common.rkt")

(provide check-scope)

;; check-scope : (listof ast) -> (listof diagnostic)
;; Run all the binding checks over a parsed program.
(define (check-scope program)
  (error 'check-scope "not implemented yet — Ryan (scope.rkt)"))
