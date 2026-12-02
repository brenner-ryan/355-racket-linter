# Getting started

This repo is a skeleton. The shared types are real; every module is a stub that
raises "not implemented yet" until someone builds it. Your job is to turn your
module's stubs into real code.

## 1. Set up (5 minutes)

You need Racket (`racket` and `raco` on your PATH) and Git.

```bash
git clone <repo-url>
cd 355-racket-linter
raco test tests/
```

The tests run clean (they are placeholders) — that is the starting point.

## 2. The one thing to understand first

`common.rkt` holds the shared types everybody depends on:

- the **AST** structs — `ast-var`, `ast-lit`, `ast-call`, `ast-if`,
  `ast-lambda`, `ast-begin`, `ast-define`. This is the shape of a parsed
  program. (`ast-begin` holds a multi-expression body — see `common.rkt`.)
- the **`diagnostic`** struct — the single warning type every checker returns.

These are already defined so you can start today. **Any change to a struct in
`common.rkt` is a reviewed pull request with the whole group**, because every
module imports from it.

You do **not** have to wait for the parser. `examples/sample-asts.rkt` has
hand-built ASTs (real trees in the `common.rkt` shape) so the scope checks and
the rule engine have real input to run on right now.

## 3. Find your module

| You are | Your file | Your tests |
|---|---|---|
| Yohann | `parse.rkt` | `tests/parse-test.rkt` |
| Ryan | `scope.rkt` | `tests/scope-test.rkt` |
| Eni | `rules.rkt` | `tests/rules-test.rkt` |
| Drew | `main.rkt` | `tests/main-test.rkt` |

Open your file — the header comment says what to build and in what order. Open
your issue (`gh issue list`, `gh issue view <n>`) for the piece you are taking.

## 4. Build

1. `git switch -c feature/<short-name>` — a branch per task.
2. Replace the `error "not implemented yet"` lines with real code.
3. Uncomment and extend your test file; `raco test tests/` until it passes.
4. Push, open a pull request, write `Closes #<issue number>`, get one review.

## 5. The two boundaries not to cross

- **Shared types:** change `common.rkt` only in its own small PR the group approves.
- **Scope vs. style:** Ryan owns variables and calls, Eni owns style, so the same
  problem is not reported twice. Settle any overlap between you two.
