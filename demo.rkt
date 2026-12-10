#lang racket
;; demo.rkt — the whole linter on ONE terminal screen, on repeat.
;;
;;   racket demo.rkt FILE.rkt               plays, then starts over (Ctrl-C quits)
;;   racket demo.rkt --once FILE.rkt        plays once, then waits for Enter
;;   racket demo.rkt --speed 0.5 FILE.rkt   half speed
;;
;; Five steps, redrawn in place (needs about 120 x 46):
;;   1. parse   the tree grows one top-level form at a time, as parse.rkt reads
;;              them; each kind of sugar (let, for, match, ...) gets a callout
;;              showing what parse.rkt turns it into
;;   2. scope   check-scope walks the tree (through scope-trace), warnings live
;;   3. rules   the style rules from rules.rkt
;;   4. report  exactly what `racket main.rkt FILE` prints
;;   5. tests   every golden-file case in examples/corpus, then raco test tests/
;; Everything shown is computed by the real linter on every run; nothing is canned.

(require racket/runtime-path
         "common.rkt"
         "parse.rkt"
         "scope.rkt"
         (only-in "rules.rkt" run-rules)
         "main.rkt")

(define-runtime-path here ".")
(define-runtime-path corpus-dir "examples/corpus")

;; ---------------------------------------------------------------------------
;; Terminal
;; ---------------------------------------------------------------------------

(define speed (make-parameter 1))
(define grow-time 0.03)     ; one node appearing in the parse step
(define sugar-time 1.6)     ; a desugar callout
(define form-time 0.25)     ; a finished top-level form
(define step-time 0.07)     ; one node of the scope walk
(define rule-step-time 0.04) ; one node of the rules walk
(define found-time 1.3)     ; a warning just appeared
(define phase-time 2.0)     ; rules, report
(define restart-time 6)     ; final screen before the next loop

(define (hold! secs) (flush-output) (sleep (/ secs (speed))))

(define (term-size)
  (define (num s) (and s (string->number (string-trim s))))
  (define out
    (with-handlers ([exn:fail? (λ (_) "")])
      (with-output-to-string (λ () (system "stty size < /dev/tty 2>/dev/null")))))
  (match (string-split out)
    [(list r c) #:when (and (num r) (num c)) (values (num r) (num c))]
    [_ (values (or (num (getenv "LINES")) 45) (or (num (getenv "COLUMNS")) 120))]))

;; A line is a list of segments: (cons style string). Styles are ANSI codes.
(define (seg s [style #f]) (cons style s))
(define (fit line width)
  ;; cut to width visible characters, pad with spaces, then add the colors
  (define-values (out used)
    (for/fold ([out '()] [used 0]) ([sg (in-list line)])
      (define room (- width used))
      (if (<= room 0)
          (values out used)
          (let* ([s (cdr sg)] [s (if (> (string-length s) room) (substring s 0 room) s)])
            (values (cons (if (car sg) (format "\e[~am~a\e[0m" (car sg) s) s) out)
                    (+ used (string-length s)))))))
  (string-append (apply string-append (reverse out)) (make-string (max 0 (- width used)) #\space)))

;; ---------------------------------------------------------------------------
;; The tree
;; ---------------------------------------------------------------------------

(define (children n)
  (match n
    [(ast-call fn args _) (cons fn args)]
    [(ast-if t c a _) (list t c a)]
    [(ast-lambda _ body _) (list body)]
    [(ast-begin es _) es]
    [(ast-define _ v _) (list v)]
    [_ '()]))

(define (get-loc n)
  (match n
    [(ast-var _ l) l] [(ast-lit _ l) l] [(ast-call _ _ l) l] [(ast-if _ _ _ l) l]
    [(ast-lambda _ _ l) l] [(ast-begin _ l) l] [(ast-define _ _ l) l] [_ #f]))

(define (label n)
  (match n
    [(ast-var x _) (format "var ~a" x)]
    [(ast-lit v _) (if (void? v) "lit (void)" (format "lit ~s" v))]
    [(ast-call _ args _) (format "call (~a arg~a)" (length args) (if (= 1 (length args)) "" "s"))]
    [(ast-if _ _ _ _) "if"]
    [(ast-lambda ps _ _) (format "lambda ~a" ps)]
    [(ast-begin es _) (format "begin (~a)" (length es))]
    [(ast-define x _ _) (format "define ~a" x)]))

;; flatten : (listof ast) -> (listof (cons ast depth)), in walk order
(define (flatten-tree program [d0 0])
  (let loop ([ns program] [d d0])
    (append-map (λ (n) (cons (cons n d) (loop (children n) (add1 d)))) ns)))

;; ---------------------------------------------------------------------------
;; What parse.rkt reads: the top-level forms and the sugar inside them.
;; Read here only for line spans and callouts; the tree itself always comes
;; from parse-file.
;; ---------------------------------------------------------------------------

;; parse.rkt's own desugaring table (its file header), one line per keyword
(define sugar
  (hash 'let       "(let ([x e]) body)  =>  ((lambda (x) body) e)"
        'let*      "(let* ([x e] [y e2]) body)  =>  (let ([x e]) (let ([y e2]) body))"
        'letrec    "(letrec ([f e]) body)  =>  ((lambda () (define f e) body))"
        'cond      "(cond [t e] ... [else e])  =>  (if t e (if ... e))"
        'when      "(when t e ...)  =>  (if t (begin e ...) (void))"
        'unless    "(unless t e ...)  =>  (if t (void) (begin e ...))"
        'and       "(and a b)  =>  (if a b #f)"
        'or        "(or a b)  =>  (let ([tmp a]) (if tmp tmp b))"
        'for       "(for ([x xs]) body)  =>  ((lambda (x) body) xs)"
        'for*      "(for* ([x xs] [y ys]) body)  =>  nested lets"
        'for/list  "(for/list ([x xs]) body)  =>  ((lambda (x) body) xs)"
        'for/fold  "(for/fold ([acc a]) ([x xs]) body)  =>  (let ([acc a]) (for ([x xs]) body))"
        'match     "(match e [pat body] ...)  =>  (begin e (let ([pat-vars #f]) body) ...)"))

;; read-forms : path -> (listof syntax), skipping a #lang line
(define (read-forms path)
  (call-with-input-file path
    (λ (in)
      (port-count-lines! in)
      (when (regexp-match-peek #rx"^#lang" in) (read-line in))
      (with-handlers ([exn:fail? (λ (_) '())])
        (let loop ()
          (define s (read-syntax path in))
          (if (eof-object? s) '() (cons s (loop))))))))

(define (stx-walk stx f)
  (f stx)
  (define l (syntax->list stx))
  (when l (for-each (λ (s) (stx-walk s f)) l)))

;; last-line : syntax -> line number of the form's last piece
(define (last-line stx)
  (define m (or (syntax-line stx) 0))
  (stx-walk stx (λ (s) (set! m (max m (or (syntax-line s) 0)))))
  m)

;; sugar-sites : (listof syntax) -> hash loc -> keyword
(define (sugar-sites forms)
  (define h (make-hash))
  (for ([f (in-list forms)])
    (stx-walk f (λ (s)
                  (define l (syntax->list s))
                  (when (and l (pair? l) (identifier? (car l)) (hash-has-key? sugar (syntax-e (car l))))
                    (hash-ref! h (list (syntax-line s) (syntax-column s)) (syntax-e (car l)))))))
  h)

;; ---------------------------------------------------------------------------
;; Panels
;; ---------------------------------------------------------------------------

(define (window-start total focus height)
  (cond [(<= total height) 0]
        [(not focus) 0]
        [else (max 0 (min (- total height) (- focus (quotient height 2))))]))

;; state shared by the panels
;;   cur-node  the tree row marked >, or #f
;;   cur-lines (cons first last) source lines to highlight, or #f
;;   marks     node -> diagnostics      line-marks  line -> '(scope rule ...)
;;   shown     #f = whole tree, else the set of nodes parsed so far
(struct st (cur-node cur-lines marks line-marks shown) #:transparent)

(define (source-panel lines s height)
  (define n (vector-length lines))
  (define cur (st-cur-lines s))
  (define start (window-start n (and cur (sub1 (car cur))) height))
  (for/list ([i (in-range start (min n (+ start height)))])
    (define ln (add1 i))
    (define kinds (hash-ref (st-line-marks s) ln '()))
    (define gutter
      (cond [(memq 'scope kinds) (seg " ● " "1;31")]
            [(memq 'rule kinds) (seg " ● " "1;35")]
            [else (seg "   ")]))
    (define text (vector-ref lines i))
    (list gutter
          (seg (~r ln #:min-width 3) "2")
          (seg "  ")
          (if (and cur (<= (car cur) ln (cdr cur))) (seg text "7") (seg text)))))

(define (tree-panel flat s height)
  (define shown (st-shown s))
  (define rows (if shown (filter (λ (r) (set-member? shown (car r))) flat) flat))
  (define cur (and (st-cur-node s) (index-where rows (λ (r) (eq? (car r) (st-cur-node s))))))
  (define total (length rows))
  (define start (window-start total cur height))
  (for/list ([row (in-list (take (drop rows start) (min height (- total start))))]
             [i (in-naturals start)])
    (define node (car row))
    (define ds (hash-ref (st-marks s) node '()))
    (define here? (eqv? i cur))
    (append
     (list (if here? (seg " > " "1;33") (seg "   "))
           (seg (make-string (* 2 (cdr row)) #\space))
           (if here? (seg (label node) "7") (seg (label node))))
     (match (get-loc node)
       [(list l c) (list (seg (format "  ~a:~a" l c) "2"))]
       [_ '()])
     (for/list ([d (in-list ds)])
       (define rule? (memq (diagnostic-rule-id d) rule-ids))
       (seg (format "  ! ~a" (diagnostic-rule-id d)) (if rule? "1;35" "1;31"))))))

(define rule-ids '())   ; filled in once the rules have run
(define warn-rows 4)     ; set from the report size so the layout never jumps

;; ---------------------------------------------------------------------------
;; Drawing one frame: title, two panels, a bottom box, a status line
;; ---------------------------------------------------------------------------

(define (draw! #:title title #:status status
               #:left left #:left-title left-title #:left-width [want-w #f]
               #:right right #:right-title right-title
               #:bottom-title bottom-title #:bottom bottom)
  (define-values (rows cols) (term-size))
  (define panel-h (max 5 (- rows 1 1 1 1 warn-rows 1)))  ; title, headers, rule, bottom header, status
  (define left-w (min (or want-w 60) (quotient (* cols 55) 100)))
  (define right-w (max 10 (- cols left-w 3)))
  (define (row-of xs i) (if (< i (length xs)) (list-ref xs i) '()))
  (define L (left panel-h))
  (define R (right panel-h))
  (define out
    (append
     (list (fit (list (seg title "1;36")) cols)
           (string-append (fit left-title left-w) (fit (list (seg " │ ")) 3) (fit right-title right-w)))
     (for/list ([i (in-range panel-h)])
       (string-append (fit (row-of L i) left-w) (fit (list (seg " │ " "2")) 3) (fit (row-of R i) right-w)))
     (list (fit (list (seg (make-string cols #\─) "2")) cols)
           (fit (list (seg bottom-title "1")) cols))
     (for/list ([i (in-range (sub1 warn-rows))])
       (fit (if (< i (length bottom)) (list-ref bottom i) '()) cols))
     (list (fit status cols))))
  (display "\e[H")
  (display (string-join out "\n"))
  (display "\e[J")
  (flush-output))

;; ---------------------------------------------------------------------------
;; Steps 1-4: the pipeline on FILE
;; ---------------------------------------------------------------------------

(define (run-pipeline file)
  (define lines (list->vector (file->lines file)))
  (define file-name (path->string (file-name-from-path file)))
  (define program (parse-file file))
  (set! rule-ids '())
  (set! warn-rows (max 3 (min 10 (+ 2 (length (lint-file file))))))
  (define flat (flatten-tree program))
  (define src-w (+ 6 (for/fold ([m 0]) ([l (in-vector lines)]) (max m (string-length l)))))

  (define (node-at loc)
    (for/first ([row (in-list flat)] #:when (equal? (get-loc (car row)) loc)) (car row)))
  (define (line-of n) (match (and n (get-loc n)) [(list l _) (cons l l)] [_ #f]))

  (define marks (hasheq))
  (define line-marks (hash))
  (define found '())
  (define (add-marks! ds kind)
    (for ([d (in-list ds)])
      (define n (node-at (diagnostic-loc d)))
      (when n (set! marks (hash-update marks n (λ (o) (append o (list d))) '())))
      (match (diagnostic-loc d)
        [(list l _) (set! line-marks (hash-update line-marks l (λ (o) (cons kind o)) '()))]
        [_ (void)])))
  (define (warn-lines ds color)
    (for/list ([d (in-list (sort-diagnostics ds))])
      (list (seg "  ") (seg (format-diagnostic file-name d) color))))
  (define none-yet (list (list (seg "  none yet" "32"))))

  (define (frame! title status #:node [node #f] #:lines [cur-lines (line-of node)] #:shown [shown #f]
                  #:warn-title [wt "WARNINGS FOUND SO FAR"] #:warnings [ws (warn-lines found "31")])
    (define s (st node cur-lines marks line-marks shown))
    (draw! #:title title #:status status
           #:left (λ (h) (source-panel lines s h)) #:left-title (list (seg "SOURCE" "1")) #:left-width src-w
           #:right (λ (h) (tree-panel flat s h))
           #:right-title (if shown
                             (list (seg "PARSE TREE" "1") (seg "  (growing as parse.rkt reads)" "2"))
                             (list (seg "PARSE TREE" "1") (seg "  (scope walk: > = current node)" "2")))
           #:bottom-title wt #:bottom ws))

  ;; 1. parse: one top-level form at a time, the tree grows on the right
  (define forms (read-forms file))
  (define sites (sugar-sites forms))
  (define announced (mutable-seteq))
  (define shown (mutable-seteq))
  (define (span-of top)
    (match (get-loc top)
      [(list l _)
       (define f (for/first ([f (in-list forms)] #:when (eqv? (syntax-line f) l)) f))
       (cons l (if f (last-line f) l))]
      [_ #f]))
  (for ([top (in-list program)] [k (in-naturals 1)])
    (define span (span-of top))
    (define title (format "Racket linter · ~a · 1/5 parse (parse.rkt): form ~a of ~a"
                          file-name k (length program)))
    (for ([row (in-list (flatten-tree (list top)))])
      (define node (car row))
      (set-add! shown node)
      (define kw (hash-ref sites (get-loc node) #f))
      (cond
        [(and kw (not (set-member? announced kw)))
         (set-add! announced kw)
         (frame! title
                 (list (seg " desugar " "1;30;43") (seg "  ") (seg (hash-ref sugar kw) "1;33"))
                 #:node node #:lines span #:shown shown
                 #:warn-title "PARSE: read the file, turn sugar into the core forms" #:warnings none-yet)
         (hold! sugar-time)]
        [else
         (frame! title (list (seg " reading " "1") (seg (label node) "36"))
                 #:node node #:lines span #:shown shown
                 #:warn-title "PARSE: read the file, turn sugar into the core forms" #:warnings none-yet)
         (hold! grow-time)]))
    (hold! form-time))
  (frame! (format "Racket linter · ~a · 1/5 parse: ~a top-level forms, ~a nodes"
                  file-name (length program) (length flat))
          (list (seg " parse.rkt turned the file into the tree on the right; " "2")
                (seg (format "~a kinds of sugar rewritten" (set-count announced)) "1;33"))
          #:warn-title "PARSE: read the file, turn sugar into the core forms" #:warnings none-yet)
  (hold! phase-time)

  ;; 2. scope walk, live
  (define seen (mutable-seteq))
  (define (scope-status names extra)
    (append (list (seg " in scope: " "1"))
            (list (seg (if (null? names) "(only builtins)" (string-join (sort (map symbol->string names) string<?) ", ")) "36"))
            extra))
  (define last-scope '())
  (define (tracer event node payload)
    (match event
      ['enter
       (when (memq node (map car flat))
         (set! last-scope payload)
         (frame! (format "Racket linter · ~a · 2/5 scope walk (scope.rkt): ~a" file-name (label node))
                 (scope-status payload '()) #:node node
                 #:warnings (if (null? found) none-yet (warn-lines found "31")))
         (hold! step-time))]
      [(or 'leave 'finish)
       (define new (filter (λ (d) (not (set-member? seen d))) payload))
       (unless (null? new)
         (for ([d (in-list new)]) (set-add! seen d))
         (set! found (append found new))
         (add-marks! new 'scope)
         (define at (or node (node-at (diagnostic-loc (car new)))))
         (frame! (format "Racket linter · ~a · 2/5 scope walk: found ~a" file-name
                         (string-join (map (λ (d) (symbol->string (diagnostic-rule-id d))) new) ", "))
                 (scope-status last-scope
                               (list (seg "   + " "1;31")
                                     (seg (string-join (map (λ (d) (format-diagnostic file-name d)) new) "; ") "1;31")))
                 #:node at)
         (hold! found-time))]))
  (parameterize ([scope-trace tracer]) (check-scope program))

  ;; 3. style rules: rules.rkt's run-rules visits every node (same order as
  ;; the tree) and tries every rule on it. The warnings are run-rules' own; the
  ;; walk shows where each one comes from.
  (define rule-ds (if (null? default-rules) '() (run-rules default-rules program)))
  (set! rule-ids (remove-duplicates (map diagnostic-rule-id rule-ds)))
  (define rule-names
    (string-join (for/list ([r (in-list default-rules)])
                   (regexp-replace #rx"^rule-" (format "~a" (or (object-name r) "rule")) ""))
                 " · "))
  (define rules-found '())
  (define (both-warnings) (append (warn-lines found "31") (warn-lines rules-found "35")))
  (define rules-title (format "Racket linter · ~a · 3/5 style rules (rules.rkt): ~a rules on every node"
                              file-name (length default-rules)))
  (for ([row (in-list flat)])
    (define node (car row))
    (define hits (filter (λ (d) (eq? (node-at (diagnostic-loc d)) node)) rule-ds))
    (frame! rules-title
            (list (seg " checking " "1") (seg (label node) "36") (seg "  against: " "2") (seg rule-names "35"))
            #:node node #:warn-title "WARNINGS: scope (red) + style rules (magenta)" #:warnings (both-warnings))
    (hold! rule-step-time)
    (unless (null? hits)
      (set! rules-found (append rules-found hits))
      (add-marks! hits 'rule)
      (frame! (format "Racket linter · ~a · 3/5 style rules: ~a fired" file-name
                      (string-join (map (λ (d) (symbol->string (diagnostic-rule-id d))) hits) ", "))
              (list (seg "   + " "1;35")
                    (seg (string-join (map (λ (d) (format-diagnostic file-name d)) hits) "; ") "1;35"))
              #:node node #:warn-title "WARNINGS: scope (red) + style rules (magenta)" #:warnings (both-warnings))
      (hold! found-time)))
  (frame! (format "Racket linter · ~a · 3/5 style rules: ~a warnings from ~a rules" file-name
                  (length rule-ds) (length default-rules))
          (list (seg " red ● = scope (scope.rkt)   " "31") (seg "magenta ● = style rule (rules.rkt)" "35"))
          #:warn-title "WARNINGS: scope (red) + style rules (magenta)" #:warnings (both-warnings))
  (hold! phase-time)

  ;; 4. report: exactly what `racket main.rkt FILE` prints
  (define report (sort-diagnostics (lint-file file)))
  (define rel (if (path? file) (path->string file) file))
  (frame! (format "Racket linter · ~a · 4/5 report (main.rkt: same as racket main.rkt ~a)" file-name rel)
          (list (seg (format " ~a warnings · exit code ~a" (length report) (if (null? report) 0 1)) "1"))
          #:warn-title (format "REPORT: racket main.rkt ~a" rel)
          #:warnings (for/list ([d (in-list report)])
                       (list (seg "  ") (seg (format-diagnostic rel d)
                                             (if (memq (diagnostic-rule-id d) rule-ids) "35" "31")))))
  (hold! (* 1.5 phase-time)))

;; ---------------------------------------------------------------------------
;; Step 5: the tests (examples/corpus, the same check tests/corpus-test.rkt does)
;; ---------------------------------------------------------------------------

;; case-output : path (path -> diagnostics) -> (listof string)
;; What `racket main.rkt NAME` prints for one corpus file, line by line.
(define (case-output p lint)
  (define name (path->string (file-name-from-path p)))
  (define out (open-output-string))
  (parameterize ([current-output-port out] [current-error-port out])
    (run-files (list name) #:lint (λ (_) (lint p))))
  (string-split (get-output-string out) "\n"))

(define (expected-lines p)
  (string-split (string-replace (file->string (path-replace-extension p #".expected")) "\r\n" "\n") "\n"))


(define (run-tests)
  (define cases
    (sort (for/list ([p (in-directory corpus-dir)] #:when (path-has-extension? p #".rkt")) p) path<?))
  (define (name p) (path->string (file-name-from-path p)))
  (set! warn-rows 5)

  ;; raco test runs in the background while the close-up plays (~4 s)
  (define suite-out #f)
  (define suite
    (thread (λ ()
              (set! suite-out
                    (with-handlers ([exn:fail? (λ (e) (exn-message e))])
                      (parameterize ([current-directory here])
                        (with-output-to-string
                          (λ () (parameterize ([current-error-port (current-output-port)])
                                  (system "timeout 60 raco test tests/ 2>&1 | tail -1"))))))))))

  ;; one test up close: the buggy program, the warnings it must produce, the real run
  (define p (build-path corpus-dir "for-bad.rkt"))
  (define exp (expected-lines p))
  (define act (case-output p lint-file))
  (define (line-no l) (match (regexp-match #rx"^[^:]+:([0-9]+):" l) [(list _ n) (string->number n)] [_ #f]))
  (define (bare l) (regexp-replace #rx"^[^:]+\\.rkt:" l ""))
  (define (frame! status k #:banner [banner '()] #:bottom [bottom '()])
    (define shown (take act k))
    (define lit (and (> k 0) (line-no (last shown))))
    (define marked (filter-map line-no shown))
    (draw! #:title "Racket linter · 5/5 tests: a test = a buggy program + the exact warnings it must produce"
           #:status status
           #:left (λ (h)
                    (for/list ([l (in-list (file->lines p))] [i (in-naturals 1)] #:when (<= i h))
                      (list (if (memv i marked) (seg " ● " "1;31") (seg "   "))
                            (seg (~r i #:min-width 3) "2") (seg "  ")
                            (if (eqv? i lit) (seg l "7") (seg l)))))
           #:left-title (list (seg "examples/corpus/for-bad.rkt" "1") (seg "  (bugs planted on purpose)" "2"))
           #:left-width 62
           #:right (λ (h)
                     (append
                      (for/list ([l (in-list exp)])
                        (if (member l shown)
                            (list (seg "  ✓ " "1;32") (seg (bare l) "32"))
                            (list (seg "    ") (seg (bare l) "2"))))
                      (list '())
                      banner))
           #:right-title (list (seg "what the test expects" "1") (seg "  (for-bad.expected)" "2"))
           #:bottom-title "TESTS" #:bottom bottom))

  (frame! (list (seg " the test: run the linter on this file, compare with the saved warnings" "2")) 0)
  (hold! 1.5)
  (for ([k (in-range 1 (add1 (length act)))])
    (frame! (list (seg " linter says: " "1") (seg (bare (list-ref act (sub1 k))) "1;31")) k)
    (hold! 0.8))
  (define pass? (equal? act exp))
  (define banner
    (list (if pass?
              (list (seg "  exact match → test passes  " "1;30;42"))
              (list (seg "  output differs → test fails  " "1;37;41")))))
  (frame! (list (seg " every warning matched, line and column" (if pass? "1;32" "1;31"))) (length act) #:banner banner)
  (hold! 1.2)

  ;; the rest, counted: every corpus case, then the unit tests
  (define ok
    (for/fold ([ok 0]) ([c (in-list cases)] [i (in-naturals 1)])
      (define good? (equal? (case-output c lint-file) (expected-lines c)))
      (define ok2 (if good? (add1 ok) ok))
      (frame! (list (seg (format " checking ~a" (name c)) "2")) (length act) #:banner banner
              #:bottom (list (list (seg "  sample programs  " "1") (seg (format "~a / ~a match" ok2 i) (if (= ok2 i) "1;32" "1;31")))))
      (hold! 0.12)
      ok2))
  (sync/timeout 30 suite)
  (define last-line (string-trim (or suite-out "raco test did not finish")))
  (frame! (list (seg " the same checks run on every pull request" "2")) (length act) #:banner banner
          #:bottom (list (list (seg "  sample programs  " "1") (seg (format "~a / ~a match" ok (length cases)) (if (= ok (length cases)) "1;32" "1;31")))
                         (list (seg "  unit tests       " "1") (seg last-line (if (regexp-match? #rx"passed" last-line) "1;32" "1;31")))))
  (hold! 3.0))

;; ---------------------------------------------------------------------------

(module+ main
  (define once? (make-parameter #f))
  (command-line
   #:program "demo"
   #:once-each
   [("--speed") n "Play faster (2) or slower (0.5); default 1" (speed (string->number n))]
   [("--once") "Play once and wait for Enter instead of repeating" (once? #t)]
   #:args (file)
   (display "\e[?1049h\e[?25l")          ; alternate screen, hide cursor
   (with-handlers ([exn:break? void])    ; Ctrl-C: quit quietly
     (dynamic-wind
      void
      (λ ()
        (let loop ()
          (run-pipeline file)
          (run-tests)
          (cond [(once?) (void (read-line))]
                [else (hold! restart-time) (loop)])))
      (λ () (display "\e[?25h\e[?1049l") (flush-output))))))
