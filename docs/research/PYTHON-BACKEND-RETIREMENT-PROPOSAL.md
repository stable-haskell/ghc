<!-- SPDX-License-Identifier: Apache-2.0 -->
# Proposal: retire the Goal 0004 Python backend

- **Status:** proposal for the operator. Nothing is retired by this document.
- **Authority:** ADR 0011 item 5; Goal 0022 deliverable "Python-backend
  retirement proposal".
- **Date:** 2026-09-14, at commit `329f8d65`.

## Rule

ADR 0011 item 5: the Python backend is frozen and stays gated until Goal 0022
completes. Before any of its tests is retired, the Java compiler re-establishes
each property that still applies with its own tests. Each retirement is a test
change and needs operator approval.

## Inventory

`backend/` holds 39 Python files (9,901 lines). `make backend-tests` runs 23
test modules under `backend/tests/`, with 262 test functions.

"Java coverage" names the tests at `329f8d65` that establish the property for
the Java compiler and runtime, or says there are none.

| Module | Tests | Property | Still applies? | Java coverage |
|---|---:|---|---|---|
| test_admission_is_the_only_path | 2 | lowering only after admission | yes | none structural; Codegen runs only on admitted bindings |
| test_admit | 12 | unadmitted input cannot be lowered | yes | N01-N05 (`tests/e2e/test_execution.py`); R1Refused, R1Unreached (`tests/e2e/test_compiler_regressions.py`) |
| test_adversarial_corpus | 10 | size, identifier, link and profile adversaries | yes | link: N7 tampered manifests (`test_execution.py`); profile: `tests/e2e/test_profile.py`; size and identifiers: none |
| test_corpus_lower | 2 | every v1 golden export lowers | no: v1 bundles have no bodies | — |
| test_determinism | 2 | class bytes identical across N builds | yes | one program, two builds (`test_execution.py`) |
| test_emit | 13 | Class-File API emission, verifier, no `<clinit>` | yes | loader verification before definition; `-Xverify:all` runs (`test_execution.py`); `<clinit>` refusal (`ghcjvm.rts.SelfCheck`) |
| test_execute | 31 | launched programs observe values | yes | S01-S10 at -O0 and -O1 (`test_execution.py`) |
| test_identity_agree | 2 | name parser and loader agree | yes | none: identities are JSON, not names |
| test_identity_binding | 3 | acceptor admits every produced identity | yes | `jstg2/` over real documents; no reader-validator agreement test |
| test_join_termination | 6 | join body fall-through | yes | S09; R2JoinLoop (`test_compiler_regressions.py`) |
| test_ldc_agree | 1 | planner and emitter agree on `ldc` | no: one emitter | — |
| test_loader_door | 3 | classes enter only through `Loader.check` | yes | `SelfCheck` loader checks; no "only door" test |
| test_lower | 56 | closed alphabet, slots, local joins, no `<clinit>` | yes | partial, through the execution suite |
| test_manifest | 17 | link manifest missing, duplicate, profile | yes | missing identity, arity, representation (N7) |
| test_module_class | 7 | one class per module, a method per block | yes | implicit in the bytecode scans (`test_execution.py`) |
| test_names | 12 | name mapping total, injective, reversible | yes | none |
| test_sandbox | 25 | generated code has no credentials or network | yes | loader confinement only; no process sandbox |
| test_slot_identity | 3 | distinct parameters in distinct slots | yes | S05, S08 by value only |
| test_soak | 3 | class loader unload over N generations | yes | none |
| test_split | 44 | oversized functions are split or refused | yes | **none** |
| test_split_determinism | 1 | split output is deterministic | yes | **none** |
| test_terminates_agree | 2 | planner and emitter agree on termination | no: one emitter | — |
| test_verify | 5 | verification precedes execution | yes | `Loader.check` verifies before definition |

## Unmet prerequisites

Before any module whose property still applies is retired, the Java compiler
needs its own tests for:

1. method-size and constant-pool limits, with a deterministic, named refusal
   before emission (docs/operations/REVIEW-CHECKLIST.md, "Bytecode/JVM"). Today
   an oversized method surfaces as `class emission failed` from the Class-File
   API;
2. the identity-to-class-name mapping: total, injective, reversible;
3. class loader unload over repeated generations;
4. process sandboxing of generated code: no credentials, network or inherited
   environment;
5. determinism over N clean builds of the whole corpus, not one program.

## Proposed sequence

1. With approval, retire now `test_corpus_lower`, `test_ldc_agree` and
   `test_terminates_agree`, whose properties do not apply to one emitter
   reading JSTG v2.
2. Retire each remaining module only in the commit that adds its Java
   replacement, naming the replacement test in the commit message.
3. After the last module is retired, delete `backend/` and
   `make backend-tests` in one commit, with approval.
