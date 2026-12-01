# AGENTS.md — rules for any AI coding agent (and any person) on this repo

Four people work here, each maybe with their own AI agent. Keep to these.

1. **Read before you write.** Your module's file header says what to build and in
   what order. Read your issue and `GETTING_STARTED.md` first.
2. **Stay in your module.** Build inside your own file (`parse.rkt`, `scope.rkt`,
   `rules.rkt`, or `main.rkt` + tests). Do not edit a teammate's module.
3. **`common.rkt` is shared and frozen.** Changing an AST or `diagnostic` struct is
   a separate PR the whole group approves. Never change it quietly as a side effect.
4. **Plan, then build.** Say back what the task asks and which test proves it done,
   before editing. A small choice inside your own task is yours.
5. **Proof is the test output.** `raco test tests/` passing is the proof, not the
   agent saying it is done.
6. **Note AI use in the PR.** Which tool, what it did, what you checked yourself.
