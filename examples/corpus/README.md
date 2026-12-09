# Example corpus

Real `.rkt` files the linter is run on by `tests/corpus-test.rkt`. Each
`name.rkt` sits next to `name.expected`: the exact lines the linter should print
for it, with the bare file name in front. An empty `.expected` means the file
must lint clean. Errors count too: `parse-bad.expected` holds the located
parse error the linter prints for it.

Convention: one `<check>-bad.rkt` that triggers a check and one
`<check>-good.rkt` that is the fixed version and must not warn.

To add a case: write the `.rkt`, run `racket main.rkt examples/corpus/<file>`,
check the output by hand, then save it (with the directory part of the path
removed) as the `.expected`.
