<!-- SPDX-License-Identifier: Apache-2.0 -->
# HELLO-DATATAG integrate record (89466cd8 tip-exact, supersedes 41272d83)

- Verdict: `coord/verdicts/HELLO-DATATAG-89466cd8.md`
  (INTEGRATE-WITH-FOLLOW-UPS; merge-tree clean vs 534dc34a).
- Merge: `a38a0d02` onto `534dc34a` (--no-ff, tip-exact objects).
- DT-9 (governor Makefile commit `ab01ed86`): `tag` appended to all four
  `conformance-check` feature lines (validate/census/check-native/check-jvm;
  tag cases carry `jvm_entry`) + `##` comment union.
- DT-9 proof (this tree, post-merge): see `dt-9-validate.log`,
  `dt-9-census.log` — validated 17 cases; census `tag: cases=17 shapes=16`;
  rc 0.
- DTF-2 deferred (LOW): thunk-argument case with two live words at -O1 not
  reachable today; revisit if GHC's strictness changes.
- Order (DTF-1): S2b re-cuts on top of this master and moves the dataToTag
  handler as its 7th family, re-checking M3 after the move.
