<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 — draft completion record

**Draft.** Two acceptance criteria are open (AC4, AC10). This document is
not signable until both close. Every field is derived from the tree; a field
with no artifact behind it says "pending", never a plausible sentence.

- **Outcome:** pending — AC4 and AC10 open
- **Prerequisite commits/artifacts verified:** Goal 0001 and Goal 0003
  complete; Goal 0003 closed with three PARTIALs, each by explicit
  invalidating revision, at a 16/17 gate stated honestly rather than re-rolled
- **Initial active-goal commit:** `d6b6c01d` "Activate Goal 0004 in a
  dedicated commit"
- **Commits:** 33 on `master` from `d6b6c01d` through `8260f1f6` at the
  time of drafting
- **Final commit:** pending
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0004-INTERFACE-MAP.md`,
  `GOAL-0004-NAMING-AND-LINK-MANIFEST.md`, `GOAL-0004-LAYOUT-DECISIONS.md`;
  IR/block ABI frozen in `GOAL-0004-JVM-IR-AND-BLOCK-ABI.md`
- **Delegated runs, branches, budgets, and integration verdicts:** 13
  branches under `agent/0004-*` — `lowering`, `naming-manifest`, `emitter`,
  `verify`, `split`, `adversarial`, `ac1`, `repair1`..`repair5`,
  `estimator`. Every one integrated by governor re-run in the main checkout,
  never on the delegate's report. Two writers plus one read-only reviewer,
  one heavy build at a time, per `docs/operations/RESOURCE-BUDGETS.md`
- **Independent reviewer and findings:** three review rounds. Step 8's
  review returned AC10 NOT MET with nine HIGHs, all closed across five repair
  rounds. Two further reviews then ran on **different axes** — JVM
  (classfile/verifier/classloader/naming) and security (trust boundaries,
  sandboxing) — and returned five more HIGHs between them, **with no overlap
  in either direction**. Running a single reviewer would have found at most
  three of the five. All five are fixed; a third review, of the fixes
  themselves, is in flight and decides AC10
- **Exact commands and results:** `make ready` rc=0 at `0a7f68a6`, 155
  backend tests, 0 failures. Individual controls are recorded per criterion
  in `oracle/0004/AC-STATUS.md`
- **Positive/negative/regression/differential/stress tests:** pending final
  count
- **Oracle/profile/source/artifact hashes:** frozen profile `"ab"*64`;
  `MANIFEST.json` / `SHA256SUMS` regenerated per commit
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** fourteen HIGHs found and closed
  across the goal. No permanent regression. Seven MEDIUMs from the security
  review are dispositioned in `evidence/2026-09-07-medium-disposition/`: four
  fixed, one deferred to the next repair round (M1), one graded BOUND with a
  stated re-grade trigger (M4), and one recorded as a Goal 0005 entry
  condition (M6 — the loader guards classes, not the loader, which goes live
  the moment cross-module calls are emitted)
- **Architecture/security/licensing decisions:** ADR 0009 bounds the backend
  to a corpus-derived alphabet; R4.1's seven admitted forms were deliberately
  NOT widened when `1.5#` (Float#) and `5##` (Word#) were found unhandled —
  they refuse by name instead, because widening the alphabet is a governor
  decision and a later goal's work
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** every determinism and soak claim is a bound, not
  a proof — N=20 gives ~3/20, and the estimator's ~40 forms give ~3/40. The
  minimum estimator code margin is 11 bytes. All evidence is macOS/APFS on
  one JDK; no other platform was exercised. Twelve of the corpus bundle's
  fifteen exports are refused by named rule rather than compiled
- **Detached clean-checkout result:** `make backend-tests` rc=0, 160 tests,
  **0 skipped**, from a bare clone detached at `e8d1ac45` with no `.cache/`
  and no build products. `make check` rc=2 there, at
  `test_real_evidence_passes`: `patches/ghc/sentinel/build/` is a gitignored
  build product a clean clone cannot have, and the test fails closed rather
  than reading an absent artifact as a compile. An environment prerequisite,
  not a 0004 regression. See `evidence/2026-09-07-detached-clean-checkout/`
- **Next permitted goal or remediation:** Goal 0005 (strict end-to-end
  subset), blocked until AC4 and AC10 close

## What a reader must not infer

Twelve of the fifteen exports of the valid v1 corpus bundle are refused by a
named rule rather than compiled. The green suite therefore covers three
exports end to end. This is ADR 0009's corpus-bounded scope working as
specified — but a test count is not coverage, and this record will not be
signed with a sentence that lets it read as one.

Every "N=20" in this goal bounds a rate at ~3/20. None of them establishes
zero.
