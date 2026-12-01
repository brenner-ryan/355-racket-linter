#lang racket
;; common.rkt — shared types every module depends on.
;;
;; STATUS: STUB. The real AST structs and the diagnostic struct land in the
;; first pull request (issue #1, "Define the shared AST + diagnostic types").
;; That PR is the worked example for the whole team: issue -> branch -> PR with
;; the template -> one review -> merge. Read it to see how we take a task here.
;;
;; Until then this file deliberately defines nothing. Every module imports from
;; here, so any change to these shapes is a group-reviewed PR.
;;
;; What PR #1 adds:
;;   - six AST node structs: ast-var, ast-lit, ast-call, ast-if, ast-lambda,
;;     ast-define, each carrying a source location
;;   - diagnostic: (struct diagnostic (rule-id severity message loc))

(provide) ; nothing yet — filled in by PR #1
