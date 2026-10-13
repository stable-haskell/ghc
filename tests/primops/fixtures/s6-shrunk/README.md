# s6-shrunk retained bytes (Goal 0024, S6 JVM leg)

Pinned inputs for `ghcjvm.compiler.S6JvmLegCheck` (hash-pinned in the
check; no FE or native rerun). The S6 JVM-leg integration commit
copied exactly these files from `/tmp/s6-shrunk/`:

- `fe-O0/Main.jstg.json` (`edf751e2…f7d93`, 28867 B) — retained FE export, O0
- `fe-O0/RefVoidField.jstg.json` (`a7592aa4…a0ab5b`, 32878 B)
- `fe-O1/Main.jstg.json` (`e035cf6b…891219`) — retained FE export, O1
- `fe-O1/RefVoidField.jstg.json` (`5c43b77d…ac7068`)
- `native-O0.out` (`5edf71a3…d5a69`, 19 B: `1 3 -1 35 -33 85 6`)
- `native-O0.err` (empty; pins empty stderr)

Native O0/O1 outputs are byte-identical (same sha), so O0 alone is the
expected-bytes oracle. O0 proves the S6 admission shape (regression
pin); O1 carries execution with counter 6. Rendering stays Java-side
(`itos` refused); full `--io` of `Main.main` stays blocked on
ghc-internal members (separate program-completeness question, not S6).

The check prefers this slot and falls back to `/tmp/s6-shrunk/`,
hash-pinned either way. Build products/logs from the original capture
(`native-O*/`, `ghc-O*/`, `*.log`, binaries) are NOT committed.
