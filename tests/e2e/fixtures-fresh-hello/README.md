# GOAL29 fresh-source acceptance fixtures (Source106 outcome 4 of 4)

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

Execution boundary: all execution legs are UNRUN in the authoring shell
and owed to the admitted heavy window owned by Root. The stated
functional-milestone bar is fresh build/install -> exact `Hello JVM!`
newline; it is NOT declared met here. Production-Python exclusion is
covered by the C70e51 exact-bound control in
`../test_native_no_python_pipeline.py` (referenced, not duplicated);
metadata pruning and the optional `--prune` route stay out of scope.
