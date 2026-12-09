#lang racket
;; tests/corpus-test.rkt — Drew's golden-file harness.
;;
;; For every examples/corpus/NAME.rkt, run the whole linter on it (parse, scope,
;; rules) and check that what it prints matches examples/corpus/NAME.expected
;; exactly (Windows \r\n line endings in a .expected file are treated as \n).
;;
;; The output comes from main.rkt's own run-files, so it is exactly what
;; `racket main.rkt FILE` prints, warnings and errors (like a parse error) both.
;; The file name is printed without its directory, so the expected files don't
;; depend on where the repo is checked out.

(require rackunit
         racket/runtime-path
         "../main.rkt")

(define-runtime-path corpus-dir "../examples/corpus")

;; lint-output : path -> string
;; What `racket main.rkt FILE` prints for one file (stdout and stderr together),
;; with the bare file name in front of each line.
(define (lint-output path)
  (define name (path->string (file-name-from-path path)))
  (define out (open-output-string))
  (parameterize ([current-output-port out]
                 [current-error-port out])
    (run-files (list name) #:lint (λ (_) (lint-file path))))
  (get-output-string out))

(define cases
  (sort (for/list ([p (in-directory corpus-dir)]
                   #:when (path-has-extension? p #".rkt"))
          p)
        path<?))

(check-true (>= (length cases) 8) "the corpus has at least one good + bad file per scope check")

(for ([p (in-list cases)])
  (define expected (path-replace-extension p #".expected"))
  (test-case (path->string (file-name-from-path p))
    (check-true (file-exists? expected) "has a matching .expected file")
    (when (file-exists? expected)
      (check-equal? (lint-output p)
                    (string-replace (file->string expected) "\r\n" "\n")))))
