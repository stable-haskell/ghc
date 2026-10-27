# GOAL29 fresh-source acceptance fixtures in `fixtures-fresh-hello` (Source106 outcome 4 of 4)

Checked-in external `Main.hs` sources for
`../test_native_fresh_hello_acceptance.py`.
The acceptance test COPIES these files into owned tmp dirs OUTSIDE the
checkout and compiles ONLY the copies via the installed
`jvm-unknown-java25-ghc` driver path. Fixtures are NEVER compiled in place.

| Fixture | Staged as | Expected run outcome |
|---|---|---|
| `Hello.hs` | `Main.hs` | stdout `Hello JVM!\n` (11 B), empty stderr, exit 0 |
| `HelloChanged.hs` | `Main.hs` (rebuild) | stdout `Hello Again!\n` (13 B), empty stderr, exit 0 |
| `Salutation.hs` + `MainWithHelper.hs` | `Salutation.hs` + `Main.hs` | stdout `Hello Helper!\n` (14 B), empty stderr, exit 0; helper used via renamed qualifier, executed action is `NOINLINE` |
| `Args.hs` | `Main.hs`, argv `alpha beta` | stdout `alpha\nbeta\n` (11 B), empty stderr, exit 0 |
| `ExitCode.hs` | `Main.hs` | exit 3, empty stdout, empty stderr |
| `BadSyntax.hs` | `Main.hs` (failed fresh) | compile fails nonzero; no JAR, no `.building` partial, no `*.staging-*`, no owned-TMPDIR scratch |
| `BadImport.hs` | `Main.hs` (failed rebuild) | recompile fails nonzero; prior artifact bytes preserved and still run |
| `MainWithDupHelper.hs` + `Salutation.hs` + `SalutationDup.hs` | `Main.hs` + `Salutation.hs` + `SalutationDup.hs` (leg 08) | frontend file/module mismatch refusal naming `SalutationDup` (never the identity-gate wording); no JAR, no partials, no owned-TMPDIR scratch |
| `MainWithHelper.hs` + `SalutationWithEntry.hs` | `Main.hs` + `Salutation.hs` (leg 09) | ACCEPTED: helper `main` is not the `:Main.main` root; exact `Hello Helper!\n`, empty stderr, exit 0 |
| `MainWithoutEntry.hs` | `Main.hs` (leg 10) | missing-entry refusal; no JAR, no partials, no owned-TMPDIR scratch |
| `MainIncomplete.hs` | `Main.hs` (leg 11) | incomplete-module refusal (entry type without its binding); no JAR, no partials, no owned-TMPDIR scratch |
| `MainWithHelper.hs` staged alone | `Main.hs` (leg 12, no `Salutation.hs` sibling) | missing-helper-source refusal; no JAR, no partials, no owned-TMPDIR scratch |

Execution boundary: all execution legs are UNRUN in the authoring shell
and owed to the admitted heavy window owned by Root. The stated
functional-milestone bar is fresh build/install -> exact `Hello JVM!`
newline; it is NOT declared met here. Production-Python exclusion is
covered by the C70e51 exact-bound control in
`../test_native_no_python_pipeline.py` (referenced, not duplicated);
metadata pruning and the optional `--prune` route stay out of scope.
