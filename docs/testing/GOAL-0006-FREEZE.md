<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — freeze

Written before activation at reconciliation pin `3f66d620` (Goal 0005 complete
at `ea5fd3f9`). Does not change Goal 0005 freeze criteria until a §14
invalidating revision is explicitly accepted.

Memory-order authority: ADR 0013
(`docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md`), accepted
2026-09-18 by the operator (D1), with litmus seeds/N frozen in that acceptance
commit. Scratchpad drafts are not authority.

## 1. Scope

Call-by-need closure entry; update/sharing; indirections; PAP under/over
saturation; recursive/cyclic closure environments; black-hole owner/waiter
(with deterministic harness); RTS-owned CAF registry without `<clinit>`
evaluation. Matches `goals/0006-lazy-closures-paps-blackholes-cafs.md`
acceptance criteria and non-goals (no full async delivery; no multi-capability
scheduler; no weak/HRP; no call-site perf specialization beyond correctness).

## 2. Closure kinds (Info.kind / heap family)

| Kind | Abi int | Heap object (to build) | Notes |
|---|---|---|---|
| FUNCTION | existing | Code/Info blocks | Already shipped |
| CONSTRUCTOR | existing | `Con` family | Already shipped |
| JOIN / RETURN_POINT / STOP | existing | frames / Stop | Already shipped |
| THUNK | 6 | thunk object + env | updatable / single-entry / selector / function-thunk as profile requires |
| PAP | 7 | PAP + captured args | immutable payload after construction |
| BLACKHOLE | 8 | BH overlay / state on thunk | owner + waiter structure |
| INDIRECTION | 9 | indirection cell | monotone forward to value |

No new Abi kind numbers without an ADR amending `Abi.java`.

## 3. Thunk / BH state machine

Only these states (architecture plan §7.2; no separate COMPLETED):

```text
UNEVALUATED
  --CAS claim--> BLACKHOLE(owner)
  --external update--> INDIRECTION(value)

BLACKHOLE(owner)
  --successful evaluation--> INDIRECTION(value)
  --failure policy--> reverted or exception state (profile/ADR)
  --contending enter--> waiter registration + block

INDIRECTION(value)
  --enter--> short-cut and enter/return value
```

Every transition requires positive coverage and injected-failure/race coverage
(goal AC). Selector-thunk shortening uses the indirection-forwarding protocol
(first entrant overwrites with selected field/indirection).

## 4. Field mutability

| Object | Mutable fields | Immutable after publish |
|---|---|---|
| Thunk | state cell; payload/env slots until publish | Info pointer; shape |
| Black hole | owner token; waiter structure | — |
| Indirection | single forward reference (CAS/getAndSet) | — |
| CAF registry cell | same protocol as thunk | registry map structure (RTS-owned) |
| PAP | none after construction | args, reps, arity, fun |
| Fiber (0006) | existing stack/registers plain | confinement — ADR 0013 |
| UPDATE / APPLY frames | frame payload on explicit stack | frame shape descriptors |

**INV-STACK-002/003:** update and apply state live on the explicit Haskell stack
(`Fiber`), never only in Java locals/frames at a semantic safe point. Explicit
UPDATE frame is required before interruptible work (RTS-SEMANTICS §5).

## 5. Memory order

Authoritative table: ADR 0013 (accepted). Litmus seeds and N for L1–L5 are
frozen there (master seed `0x00060013`, N = 1 000). Corpus program seeds/N are
frozen at the first `oracle/0006/corpus` commit separately.

## 6. Profile / ABI pins (unchanged unless Goal 0005 §14)

- `profiles/initial-profile.json` (jvm64, jdk-25)
- ADR 0012 dispatcher ABI; `Abi.JSTG_ABI` / `Abi.RTS_ABI`
- JSTG v2: **no contract amendment** required. Thunk-ness =
  `kind:"closure" ∧ args=[]`; `update` and `ccs` as emitted.

## 7. Oracle / corpus policy

### 7.1 New Goal 0006 corpus (governor-owned once activated)

- `oracle/0006/corpus/` and `oracle/0006/expected/` (to create).
- ≥100 lazy/application differential cases including `seq`/bottom where safely
  observable.
- Rates carry N and a bound.

### 7.2 Goal 0005 N01/N02 (requires §14 before arm flips)

Flipping Admission arms that change N01/N02 diagnostics requires an explicit
Goal 0005 freeze §14 revision that, **in the same commit set**, updates:

- `oracle/0005/corpus/N01*/EXPECT`, `N02*/EXPECT` and `oracle/0005/expected/**`
  as needed;
- classifier/audit controls under freeze §7.8 (`scripts/goal0005_audit.py` and
  related) so admitting still-out-of-scope forms continues to fail audit.

Until that revision, do not flip those arms.

### 7.3 Hello, Haskell (milestone; not a Goal 0006 AC)

Propose as a positive case in the first freeze that covers all of its forms
(CAF, function value, Addr#/string if required, IO entry / Handle/stdout,
foreign write). Until then it stays out of the positive corpus. Non-blocking
for Goal 0006 ACs.

## 8. Protected paths during Goal 0006

ADRs; profile; JSTG v2 contract (unless §14-rev); `oracle/0005/**` EXPECT and
expected until §14; Abi kind/status numbering; no `<clinit>` evaluation of
Haskell state; goal acceptance criteria.

## 9. Decision criteria

- Met only by executable evidence (test IDs, hashes, logs).
- No test/oracle/threshold weakened after observing failure.
- Critical/high review findings block completion unless an expiring,
  evidence-backed waiver the goal allows is operator-accepted.

## 10. Activation prerequisites

1. Reconciliation evidence committed (`3f66d620` or successor). — met
2. This freeze + interface map committed after review with 0 CRITICAL/HIGH. — met
   (`84d4803f`)
3. **D1:** operator accepts ADR 0013 (Status accepted, litmus seeds/N recorded).
   — met in the ADR acceptance commit
4. Dedicated activation commit only after (1)–(3).

Carried open items (Python-backend retirement, primop target-defined edges, F4
attribution, d9c intermittent, clean-clone 19/21, Goal 0022 test-ordering
repair) do **not** block activation.

## 11. Normative pin

This freeze and `goals/0006-lazy-closures-paps-blackholes-cafs.md` are pinned in
`tests/foundation/test_normative_documents_frozen.py`. Re-pin on activation and
completion with acceptance criteria byte-identical.
