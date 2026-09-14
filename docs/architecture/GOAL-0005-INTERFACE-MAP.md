<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — interface and path map

Reconciliation gate step 5, written at `5d8d716d` on 2026-09-14, before activation.
It maps the goal's wording, written before Goal 0022 existed, onto the route
Goal 0022 built, and fixes paths, owners and guards. It changes no acceptance
criterion. `docs/testing/GOAL-0005-FREEZE.md` fixes the bar.

## 1. The goal's words, on the Goal 0022 route

Goal 0005 was written on 2026-08-20 for the JSTG v1 adapter and the Goal 0004
Python backend. Its dependency revision (2026-09-14) says Goal 0022 builds what
this goal widens.

| Goal 0005 says | On this route it means |
|---|---|
| "pinned GHC frontend" | `ghc-jvm-frontend` (`frontend/`, `make frontend`), built on the Goal 0020 oracle's own GHC library (ADR 0010) |
| "validated JSTG" | JSTG v2 documents (`docs/spec/JSTG-V2.md`) accepted by `jstg2` |
| "JVM backend", "strict lowering" | the Java compiler `jvm/compiler/` (ADR 0011); the Python backend `backend/` stays frozen (ADR 0011 item 5) |
| "runtime launcher" | the dispatcher kernel and launcher `jvm/rts/` (ADR 0012) |
| "`ghc-jvm` end-to-end compile command" | `scripts/ghc_jvm.py build` (USAGE.md), widened by this goal |
| "verifier" | the compiler's `ClassFile.verify` on emission, `Loader.check` before definition, and `-Xverify:all` runs |
| "profile manifests" | `profiles/initial-profile.json` (schema v2) and the link manifests the compiler writes |
| "native normalized results" | the identity normalizer: byte-for-byte comparison (freeze §7.1) |
| "bounded sandbox" | not on this route yet (section 4) |

## 2. Inputs this goal reads, and how each may change

| Interface | Where | Change rule |
|---|---|---|
| Oracle GHC | `artifacts/native-ghc/manifest.json` (`/nix/store/yvg3dxx4…-ghc-jvm-native-oracle-9.14`) | never; never rebuilt |
| JSTG v2 | `docs/spec/JSTG-V2.md` (pin `e26a485492b80030`), `schemas/jstg-v2.schema.json` | a spec change is its own pinned commit before the code that needs it |
| Validator | `jstg2/` | changed only by an author other than the compiler's (Goal 0022 AC4), in an isolated worktree |
| RTS ABI | `jvm/rts/src/ghcjvm/rts/Abi.java`, `profiles/initial-profile.json` | a profile update with its test; an ADR 0012 change is a separately reviewed amendment |
| Goal 0022 corpus and outputs | `oracle/0022/corpus/**`, `oracle/0022/expected/**` | never; read as regression inputs |
| Goal 0004 sandbox profile | `backend/tests/test_sandbox.py` (`_sandbox_profile`) | never; read as the measured starting point for section 4 |

## 3. Paths this goal adds or widens

| Path | Content | Author | Gate |
|---|---|---|---|
| `docs/testing/GOAL-0005-FREEZE.md` | the bar | governor | pinned; before activation |
| `goals/0005-strict-end-to-end-subset.md` | the goal | governor | pinned with the freeze; re-pinned at activation and completion with criteria byte-identical |
| `oracle/0005/corpus/`, `oracle/0005/expected/` | programs, `ARGS`/`EXPECT`/`CATEGORY`, native outputs | governor only | freeze §7.4 order test |
| `oracle/0005/AC-STATUS.md`, `oracle/0005/evidence/` | acceptance status, measurements, review records | governor | — |
| `scripts/goal0005_expected.py` | oracle capture and check | governor | `goal0005-tests` |
| `scripts/goal0005_classify.py`, `scripts/goal0005_audit.py` | classifier (freeze §7.5) and lazy-semantics audit (§7.8) | governor | committed with controls before the first program; source paths under freeze §5 |
| `jvm/compiler/src/ghcjvm/compiler/` | lowering and refusal for the frozen subset | governor, or a leased writer for one feature group | `make jvm`, `make e2e`, `goal0005-tests` |
| `jvm/rts/src/ghcjvm/rts/` | launcher and linker changes the subset needs | governor | `make jvm`, SelfCheck |
| `frontend/` | effective-flag refusal (freeze §11) | governor | `make frontend`; AC2 transparency still holds |
| `jstg2/`, `schemas/jstg-v2.schema.json` | only if the spec changes | a writer other than the compiler's author | `make jstg2-tests` |
| `scripts/ghc_jvm.py` | timeout phase, differential run, reproduction bundles | governor | `make e2e`, `goal0005-tests` |
| `scripts/jvm_sandbox.py` | sandbox profile and launch function | governor | `goal0005-tests`, planted probes |
| `tests/goal0005/` | differential, negative, classifier, audit, order and sandbox suites | governor | new `goal0005-tests` target in `check` and `CHECKS` |
| `tests/goal0005/heavy/` | determinism builds and 1,000,000-depth stress | governor | new `goal0005-heavy` target, outside `check`; results in `oracle/0005/evidence/` |
| `USAGE.md`, `Makefile` | new commands, exit statuses, targets | governor | — |
| `tests/foundation/test_normative_documents_frozen.py` | pins for this map, the freeze and the goal | governor | same commit as each pinned document |

**Authorship departure, recorded.** The goal's decomposition names a Writer A
for the corpus and differential harness in oracle-owned paths. Freeze §7.7
makes the corpus, expected outputs and classifier governor-only, as
`ORACLE-POLICY.md` requires for protected expected results; the governor
therefore writes the harness too. A delegated writer may take one compiler
feature group (Writer B). This departure belongs in the completion record.

## 4. Gaps this goal must close that Goal 0022 did not

- **Sandbox.** Goal 0004 measured a deny-default `sandbox-exec` profile only
  inside its own test; its launch never sandboxed, and Goal 0022's launcher
  runs unsandboxed. Freeze §8.
- **Local known functions.** Non-tail local recursion is a let-bound closure
  that the compiler refuses today. Freeze §7.6 fixes how it is lowered within
  ADR 0012.
- **Representations.** Float#, narrow integer representations and unboxed sums
  with non-pointer slots are not admitted today (`Admission.java`,
  `Primops.java`).
- **R2.** A cross-module constructor that survives `-O1` (goal context).
- **Inherited findings.** Freeze §11.

## 5. Guards new work must meet

As Goal 0022's map, section 4: SPDX headers; no test after `__main__`; every
tracked file in `MANIFEST.json`; pinned documents re-pinned in the same commit;
`check` and `CHECKS` agree; no build products tracked; goal status consistent.
In addition: no tracked `.json` that is not JSON; no edit of Java sources or
tests while a gate runs; and the `Goal-0005-Category:` commit trailer of
freeze §7.4.

## 6. Surfaces this goal does not change

`backend/**`, `patches/ghc/**`, `docs/spec/JSTG-V1.md`, `oracle/0001/**` to
`oracle/0004/**`, `oracle/0021/**`, `oracle/0022/**`, `artifacts/native-ghc/**`,
`nix/native-ghc.nix` and its helpers, and accepted ADRs (an amendment is a
separate reviewed commit).

## 7. Periodic review

At `5d8d716d` there are 12 commits since `review-1222`. The 50-commit review falls
due during this goal; it is planned at 45.
