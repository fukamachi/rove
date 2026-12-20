# Snapshots

## matches (value string-literal)

`matches` compares a value with a snapshot, a string literal that holds the
expected text. It compares a string as written and uses the printed text
for other values. A mismatch shows the expected and actual text.

Start with an empty literal (`""`) to record a new snapshot. To change it, see
[Updating snapshots](#updating-snapshots).

```common-lisp
(deftest response-snapshot
  (ok (matches (list :status 200) "(:STATUS 200)")))
```

## Updating snapshots

On SBCL, Rove can rewrite the literal in the test source when you change
the expected value.

Run the tests with `--update-snapshots`, or bind `rove:*update-snapshots*` to true around
`rove:run`, `rove:run-suite` or `rove:run-test`.

```
$ rove --update-snapshots tests.asd
```

```common-lisp
;; before: the values changed, so both assertions fail
(ok (matches (list :status 201) "(:STATUS 200)"))
(ok (equal (+ 1 1) 3))

;; after the update run
(ok (matches (list :status 201) "(:STATUS 201)"))
(ok (equal (+ 1 1) 2))
```

Rove rewrites a failing `matches` and a failing `equal`, `equalp`, `string=`, `=`, `eql` or `eq`
that compares a value with one literal. Recompile the file to use the new literal.

Snapshot rewriting needs source locations from SBCL’s `compile-file`. When Rove cannot
rewrite a literal, the assertion stays failed and the file does not change.

- Comments and line breaks inside a rewritten literal are lost.
- Printed values can differ between Lisp implementations.
- Rewriting reads the source with the standard readtable, so it can fail on a form that uses custom reader syntax.
