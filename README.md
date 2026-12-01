# Static Analyzer in Racket

A static analyzer (a linter) for Racket/Scheme code, written in Racket. You give
it a source file and, without running the code, it looks for bugs and style
problems and prints warnings with line and column numbers, like ESLint or Clippy.

For example it catches a variable that is never defined, a function called with
the wrong number of arguments, a `let` binding that is never used, or
`(if x #t #f)` where you could just write `x`.

## Why this project

A linter is basically an interpreter that reads code instead of running it, so it
exercises much of CptS 355: S-expressions and parsing, desugaring, scope and
environments, closures, recursion and tail calls, higher-order functions, and
macros. The final report explains how each check connects to those ideas.

## How it fits together

A source file flows through four modules:

```
file.rkt
   │   parse.rkt   read-syntax + desugar  →  AST (common.rkt structs)
   ▼
  AST ├─ scope.rkt   names & calls  →  diagnostics
      └─ rules.rkt   style rules    →  diagnostics
   │
   ▼  main.rkt   collect, sort by location, print
file.rkt:12:4: warning: x is unbound  [unbound-var]
```

Every warning is a `diagnostic` struct and carries a source location, both
defined in `common.rkt`, which every module imports.

## Modules and owners

| File | What it does | Owner |
|---|---|---|
| `parse.rkt` | reader + AST + desugaring | Yohann |
| `scope.rkt` | unbound / unused / shadowing / arity | Ryan |
| `rules.rkt` | rule engine, `define-rule` macro, style rules | Eni |
| `main.rkt` + `tests/` | CLI, reporting, tests, examples | Drew |
| `common.rkt` | shared AST + diagnostic types (group-reviewed) | shared |

## Team

- Yohann Sharma — `parse.rkt`
- Ryan Brenner — `scope.rkt`
- Eni Akinola — `rules.rkt`
- Drew Ramsay — `main.rkt` + tests

## Setup

New here? See [GETTING_STARTED.md](GETTING_STARTED.md).

```bash
git clone <repo-url>
cd 355-racket-linter
raco test tests/        # run the test suite
```

You need Racket (`racket` and `raco` on your PATH).

## Stretch goal

Dead-code detection with a small Datalog-style analysis of which functions call
which: a function that is never reachable from an entry point is dead.
