<!-- SPDX-License-Identifier: Apache-2.0 -->
# CODEGEN-FAILCLOSED integrate record (8488dae3 tip-exact, supersedes 6eb55b03)

- Verdict: `coord/verdicts/CODEGEN-FAILCLOSED-8488dae3.md`
  (INTEGRATE-WITH-FOLLOW-UPS).
- Merge: tip-exact onto `3270a2e6` (clean merge-tree, no conflicts;
  Codegen.java + CompilerAbiCheck.java auto-merged).
- Gate on merged tree: `make compiler-test` rc 0 (531 `ok`) after
  jar rebuild (STOPGAP offline-fallback notices only, as usual).
- CF-3 count recorded as 86 per the verdict (supersedes the 91 in
  the fix READY). CF8-1 relayed to the running void-arity WP
  (HIGH, before HELLO needs it). CF8-2 per-binding reason checks
  follow-up.
