# SPDX-License-Identifier: Apache-2.0
# fixtures-source103-literal-branch: lane-C (Source103) literal-IO-branch program.
#
# A case on integer literals selecting string literals, printed via IO.
# Hand-verified expected stdout (no execution performed here; Root's
# window runs the staged leg):
#
#   pick 0 -> "zero"
#   pick 1 -> "one"
#   pick 7 -> "many"
#
# Expected bytes: b"zero\none\nmany\n" (each `putStrLn` adds one newline).
#
# Fresh originals: this lane stages a skip-is-not-acceptance leg that
# compiles THIS file via the installed executable-JAR driver, copies
# ONLY the jar elsewhere, and runs `java -jar` in a clean environment.
# The leg is UNRUN in a source-only window; a skip is NOT acceptance
# (skip is not acceptance). Fixture discipline: fresh originals are
# compiled from THESE bytes; no cached jar may substitute.
# Exact stdout, empty runtime stderr, exit 0, no stray files.
