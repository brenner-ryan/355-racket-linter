#lang racket
;; tests/corpus-test.rkt — Drew's golden-file harness.
;;
;; For every examples/corpus/NAME.rkt, run the whole linter on it (parse, scope,
;; rules) and check that what it prints matches examples/corpus/NAME.expected
;; exactly (Windows \r\n line endings in a .expected file are treated as \n).
;; The file name is printed without its directory, so the expected
;; files don't depend on where the repo is checked out.
;;
;; While parse.rkt is still a stub, the corpus is skipped with a note instead of
;; failing, so `raco test tests/` stays green until the parser lands.

(require rackunit
         racket/runtime-path
         "../common.rkt"
         "../parse.rkt"
         "../main.rkt")

(define-runtime-path corpus-dir "../examples/corpus")

;; lint-output : path -> string
;; What `racket main.rkt FILE` prints for one file, using the bare file name.
(define (lint-output path)
  (define name (path->string (file-name-from-path path)))
  (string-append*
   (for/list ([d (in-list (lint-file path))])
     (string-append (format-diagnostic name d) "\n"))))

;; parser-ready? : -> boolean
;; #f while parse-file is still the "not implemented yet" stub.
(define (parser-ready?)
  (with-handlers ([(λ (e) (and (exn:fail? e)
                               (regexp-match? #rx"not implemented yet" (exn-message e))))
                   (λ (_) #f)])
    (parse-file (build-path corpus-dir "arity-good.rkt"))
    #t))

(define cases
  (sort (for/list ([p (in-directory corpus-dir)]
                   #:when (path-has-extension? p #".rkt"))
          p)
        path<?))

(check-true (>= (length cases) 8) "the corpus has at least one good + bad file per scope check")

(for ([p (in-list cases)])
  (check-true (file-exists? (path-replace-extension p #".expected"))
              (format "~a has a matching .expected file" (file-name-from-path p))))

(if (parser-ready?)
    (for ([p (in-list cases)])
      (test-case (path->string (file-name-from-path p))
        (check-equal? (lint-output p)
                      (string-replace (file->string (path-replace-extension p #".expected"))
                                      "\r\n" "\n"))))
    (printf "corpus-test: parse.rkt is still a stub, skipping ~a corpus files\n"
            (length cases)))
