#lang racket
;; demo.rkt — step through the linter on one file, in the terminal.
;;
;;   racket demo.rkt FILE.rkt              plays by itself, about half a minute
;;   racket demo.rkt --speed 2 FILE.rkt    twice as fast (0.5 = half speed)
;;
;; Everything shown is the real linter, nothing is canned:
;;   1. Source  — the file as written
;;   2. Tree    — what parse-file (parse.rkt) turns it into
;;   3. Walk    — check-scope (scope.rkt) walking that tree; each node lights up
;;                as the walker reaches it, and each warning appears the moment
;;                the walker produces it (through scope-trace)
;;   4. Rules   — the style rules main.rkt runs (default-rules), shown on the
;;                tree nodes they point at
;;   5. Report  — the same output as `racket main.rkt FILE.rkt`
;; So when a check or rule changes, the demo changes with it.

(require "common.rkt"
         "parse.rkt"
         "scope.rkt"
         (only-in "rules.rkt" run-rules)
         "main.rkt")

;; ---------------------------------------------------------------------------
;; Terminal
;; ---------------------------------------------------------------------------

(define tty? (terminal-port? (current-output-port)))
(define (esc code s) (if tty? (format "\e[~am~a\e[0m" code s) s))
(define (bold s) (esc "1" s))
(define (dim s) (esc "2" s))
(define (red s) (esc "31" s))
(define (yellow s) (esc "33" s))
(define (green s) (esc "32" s))
(define (cyan s) (esc "36" s))
(define (lit s) (esc "7" s))          ; reverse video: the current node
(define (clear!) (when tty? (display "\e[H\e[J")))

;; How long each kind of frame stays up, in seconds, before --speed.
(define speed (make-parameter 1))
(define screen-time 2.5)   ; source, tree, rules
(define step-time 0.06)    ; one node of the walk
(define found-time 1.4)    ; a warning just appeared

;; hold! : seconds -> void
(define (hold! secs)
  (flush-output)
  (when tty? (sleep (/ secs (speed)))))

(define (screen! title . body)
  (clear!)
  (displayln (bold (cyan (format "== ~a ==" title))))
  (newline)
  (for-each displayln body))

;; ---------------------------------------------------------------------------
;; The tree as lines
;; ---------------------------------------------------------------------------

;; children : ast -> (listof ast)
(define (children n)
  (match n
    [(ast-call fn args _) (cons fn args)]
    [(ast-if t c a _) (list t c a)]
    [(ast-lambda _ body _) (list body)]
    [(ast-begin es _) es]
    [(ast-define _ v _) (list v)]
    [_ '()]))

(define (where n)
  (match (and n (get-loc n))
    [(list l c) (dim (format "  ~a:~a" l c))]
    [_ ""]))

(define (get-loc n)
  (match n
    [(ast-var _ l) l] [(ast-lit _ l) l] [(ast-call _ _ l) l] [(ast-if _ _ _ l) l]
    [(ast-lambda _ _ l) l] [(ast-begin _ l) l] [(ast-define _ _ l) l] [_ #f]))

(define (label n)
  (match n
    [(ast-var x _) (format "var ~a" x)]
    [(ast-lit v _) (format "lit ~s" v)]
    [(ast-call _ args _) (format "call (~a arg~a)" (length args) (if (= 1 (length args)) "" "s"))]
    [(ast-if _ _ _ _) "if"]
    [(ast-lambda ps _ _) (format "lambda ~a" ps)]
    [(ast-begin es _) (format "begin (~a)" (length es))]
    [(ast-define x _ _) (format "define ~a" x)]))

;; flatten-tree : (listof ast) -> (listof (cons ast depth)), in walk order
(define (flatten-tree program)
  (let loop ([ns program] [d 0])
    (append-map (λ (n) (cons (cons n d) (loop (children n) (add1 d)))) ns)))

;; ---------------------------------------------------------------------------
;; Showing the tree with marks
;; ---------------------------------------------------------------------------

;; rows : flat tree, index of the current node or #f, hash node -> diagnostics
(define (tree-lines flat cur marks #:window [window #f])
  (define n (length flat))
  (define-values (lo hi)
    (if (and window cur (> n window))
        (let* ([lo (max 0 (- cur (quotient window 2)))]
               [hi (min n (+ lo window))])
          (values (max 0 (- hi window)) hi))
        (values 0 n)))
  (append
   (if (> lo 0) (list (dim (format "   ... ~a more above" lo))) '())
   (for/list ([row (in-list (take (drop flat lo) (- hi lo)))]
              [i (in-naturals lo)])
     (define node (car row))
     (define ds (hash-ref marks node '()))
     (define text (string-append (make-string (* 2 (cdr row)) #\space) (label node)))
     (define mark (if (null? ds) "" (red (format "  ! ~a" (string-join (map (λ (d) (symbol->string (diagnostic-rule-id d))) ds) ", ")))))
     (string-append (if (eqv? i cur) (yellow " > ") "   ")
                    (if (eqv? i cur) (lit text) text)
                    (where node) mark))
   (if (< hi n) (list (dim (format "   ... ~a more below" (- n hi)))) '())))

(define (source-line lines n)
  (match (and n (get-loc n))
    [(list l c) #:when (<= 1 l (vector-length lines))
     (list (dim (format "line ~a:" l))
           (format "  ~a" (vector-ref lines (sub1 l)))
           (string-append "  " (make-string (max 0 c) #\space) (yellow "^")))]
    [_ '()]))

(define (diag-lines file ds)
  (if (null? ds)
      (list (green "  none yet"))
      (for/list ([d (in-list (sort-diagnostics ds))])
        (string-append "  " (red (format-diagnostic file d))))))

;; attach : (listof diagnostic) flat -> hash node -> diagnostics
;; Put each diagnostic on the first tree node at its location.
(define (attach ds flat [h (hasheq)])
  (for/fold ([h h]) ([d (in-list ds)])
    (define node (for/first ([row (in-list flat)]
                             #:when (equal? (get-loc (car row)) (diagnostic-loc d)))
                   (car row)))
    (if node (hash-update h node (λ (old) (append old (list d))) '()) h)))

;; ---------------------------------------------------------------------------
;; The demo
;; ---------------------------------------------------------------------------

(define (run file)
  (define lines (list->vector (file->lines file)))
  (define file-name (path->string (file-name-from-path file)))

  ;; 1. Source
  (screen! (format "1/5  Source: ~a" file-name)
           (string-join (for/list ([l (in-vector lines)] [i (in-naturals 1)])
                          (format "~a  ~a" (dim (~r i #:min-width 3)) l))
                        "\n"))
  (hold! screen-time)

  ;; 2. Tree
  (define program
    (with-handlers ([exn:fail? (λ (e)
                                 (screen! "2/5  Parse" (red (exn-message e)) ""
                                          "The parser stopped here, so there is no tree to walk.")
                                 (exit 2))])
      (parse-file file)))
  (define flat (flatten-tree program))
  (define index (for/hasheq ([row (in-list flat)] [i (in-naturals)]) (values (car row) i)))
  (screen! (format "2/5  Tree (~a nodes from parse-file)" (length flat))
           (string-join (tree-lines flat #f (hasheq)) "\n"))
  (hold! screen-time)

  ;; 3. Walk: check-scope with the trace on
  (define seen (mutable-seteq))
  (define found '())          ; every scope diagnostic so far, in order
  (define marks (hasheq))
  (define step 0)
  (define (show! node title extra secs)
    (set! step (add1 step))
    (define i (hash-ref index node #f))
    (screen! (format "3/5  Scope walk, step ~a: ~a" step title)
             (string-join (tree-lines flat i marks #:window 18) "\n")
             ""
             (string-join (source-line lines node) "\n")
             extra
             ""
             (bold "warnings so far:")
             (string-join (diag-lines file-name found) "\n"))
    (hold! secs))
  (define (tracer event node payload)
    (match event
      ['enter
       (when (hash-ref index node #f)
         (define user (sort (map symbol->string payload) string<?))
         (show! node (label node)
                (dim (format "in scope: ~a" (if (null? user) "(only builtins)" (string-join user ", "))))
                step-time))]
      [(or 'leave 'finish)
       (define new (filter (λ (d) (not (set-member? seen d))) payload))
       (unless (null? new)
         (for ([d (in-list new)]) (set-add! seen d))
         (set! found (append found new))
         (set! marks (attach new flat marks))
         (show! (or node (and (pair? new) (for/first ([row flat] #:when (equal? (get-loc (car row)) (diagnostic-loc (car new)))) (car row))))
                (if (eq? event 'finish) "end of the walk: unused names" (format "found in ~a" (label node)))
                (string-join (for/list ([d (in-list new)]) (red (string-append "  + " (format-diagnostic file-name d)))) "\n")
                found-time))]))
  (define scope-ds (parameterize ([scope-trace tracer]) (check-scope program)))

  ;; 4. Rules
  (define rule-ds (if (null? default-rules) '() (run-rules default-rules program)))
  (screen! (format "4/5  Style rules (~a in main.rkt)" (length default-rules))
           (if (null? default-rules)
               (dim "main.rkt runs no style rules yet (default-rules is empty).")
               (string-join (tree-lines flat #f (attach rule-ds flat)) "\n"))
           ""
           (bold "style warnings:")
           (string-join (diag-lines file-name rule-ds) "\n"))
  (hold! (* 1.5 screen-time))

  ;; 5. Report: exactly what the linter prints
  (screen! "5/5  Report (racket main.rkt)" "")
  (define code (run-files (list file)))
  (newline)
  (displayln (dim (format "exit code ~a" code))))

(module+ main
  (command-line
   #:program "demo"
   #:once-each
   [("--speed") n "Play faster (2) or slower (0.5); default 1" (speed (string->number n))]
   #:args (file)
   (run file)))
