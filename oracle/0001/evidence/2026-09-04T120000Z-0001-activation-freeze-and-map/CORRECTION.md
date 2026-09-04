<!-- SPDX-License-Identifier: Apache-2.0 -->
# Correction — this package's FREEZE-CRITERIA.md is superseded in part

Recorded 2026-09-04, after this package was committed at `eac9801`.

`FREEZE-CRITERIA.md` in this directory was written WITHOUT consulting
`docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` ("Goal 0001 experiment contract
(frozen)") or `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md`, both of which
already existed, were already frozen, and are governor-owned.

That produced a second, partially conflicting source of truth for the very
values a freeze exists to fix — the outcome a freeze is supposed to prevent.

## The conflicts

| | already frozen in the contract | what this package said |
|---|---|---|
| direct-call fuel | **64** | "PIN-FROM-INVENTORY", a rule derived from JDK stack parameters |
| seeds | reachability 20260820, classfile 20260821, storage 20260822 | "recorded at activation" |
| verdicts | PASS / PASS-WITH-BOUND / FAIL-IMPLEMENTATION / FAIL-ARCHITECTURE / UNRESOLVED | PASS / FAIL / "null" |
| E7 repeat count | not set by the contract | N = 30, presented as a pinned threshold |

## Resolution

`docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` WINS on every overlap. The
current working copy at `agent-scratch/goal-0001/FREEZE-CRITERIA.md` carries a
section 5 stating this and withdrawing the conflicting items. Read that section
before relying on sections 1-4 of the copy in this directory.

Nothing in this package's threshold or verdict text may be cited as authority.

## What remains valid here

The method rules R1-R7 (particularly R2: N draws bound a rate at ~3/N and never
establish zero; and R7: every assertion negative-controlled), the falsifiable
questions E1-E8, and section 4's account of what was not frozen. Those are
additive and are not stated anywhere else.

Section 4.1 has since been discharged: the oracle corpus was captured and frozen
on 2026-09-04, recorded at
`oracle/0001/evidence/2026-09-04T190000Z-0001-oracle-corpus-capture/`.

The measured JDK facts in section 1 (Temurin 25.0.3+9 LTS, ThreadStackSize 2048,
StackShadowPages 20, StackReservedPages 1) remain accurate provenance. They
simply do not set the fuel bound. 64 does.
