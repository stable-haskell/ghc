# SPDX-License-Identifier: Apache-2.0
# fixtures-source103-result-case: lane-C (Source103) result-case program.
#
# A NOINLINE worker called by Main with a branched body; Main prints the
# computed results. Hand-verified expected stdout (no execution performed
# here; Root's window runs the staged leg):
#
#   classify 41  -> 1
#   classify -7  -> -1
#   classify 0   -> 0
#
# Expected bytes: b"1\n-1\n0\n" (each `print` adds one newline).
#
# Fresh originals: this lane stages a skip-is-not-acceptance leg that
# compiles THIS file via the installed executable-JAR driver, copies
# ONLY the jar elsewhere, and runs `java -jar` in a clean environment.
# The leg is UNRUN in a source-only window; a skip is NOT acceptance
# (skip is not acceptance). Fixture discipline: fresh originals are
# compiled from THESE bytes; no cached jar may substitute.
# Exact stdout, empty runtime stderr, exit 0, no stray files.
