# Contributing

## Branching
- `main` stays working — it should always run `raco test tests/` clean.
- Branch off `main`: `feature/<short-description>` or `fix/<short-description>`.
- One branch per task/issue.

## Pull requests
- Keep each PR to one task.
- Say what changed and why. Put `Closes #<issue number>` in the description.
- At least one teammate reviews before merge.
- `raco test tests/` must pass.

## The shared types rule
Any change to a struct in `common.rkt` (the AST or `diagnostic`) goes in its own
small PR that the whole group approves. Every module imports from it, so an
unreviewed change there breaks everyone.

## Commit messages
Short, imperative subject lines ("Add unbound-variable check", not "Added ...").

## Issues
Use the template in `.github/ISSUE_TEMPLATE/`. One task per issue, assigned to one owner.
