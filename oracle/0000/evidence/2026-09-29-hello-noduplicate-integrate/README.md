<!-- SPDX-License-Identifier: Apache-2.0 -->
# HELLO-NODUPLICATE integrate record (7e038a55 tip-exact, first to 385)

- Verdict: `coord/verdicts/HELLO-NODUPLICATE-7e038a55.md`
  (INTEGRATE-WITH-FOLLOW-UPS).
- Merge: tip-exact onto `0327fe0e` (clean merge-tree, no conflicts).
- Gate on merged tree: `make primops-check` rc 0 (67 OK, 385 names
  exact, byte-identical regen, PASS) — AFTER rebuilding jars; the
  first run showed 8 failures, all the new noDup tests refusing
  with "primop noDuplicate# is not supported" from STALE
  pre-merge jars (false red, X0 precedent; rebuilt green).
- ND-1: HELLO-PLUSADDR fix tip re-pins 385→386 per the verdict
  list (Primops digest/registration/method, PIN_DIGEST, seven
  silent pins, skeleton 380→379, recomputed combined digest).
  Relayed to the running PLUSADDR-fix writer.
- Coverage gap recorded: in-thunk `noDuplicate#` + multi-fiber
  race differential owed in the `fork#` batch. ND-3/ND-4 owned
  by R3-4/W7-3.
