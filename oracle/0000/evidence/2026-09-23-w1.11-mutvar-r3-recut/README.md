<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.11-r3-recut MutVar# — MX-1 re-cut onto W1.12 master

Tip frozen at READY (see REVIEW-QUEUE). Base `d8275181` (current master with
W1.12 array). Parent tip `4dd65e4e` is **not** integrated (protocol 3a).

## MX-1 re-cut

`git log master..tip` is W1.11-only (corpus → RTS → Spec → wire → mutants →
evidence). CasDistinct MW-2 strengthening is folded into the corpus commit
(MX-3). The r2 evidence directory is **not** carried (MX-2); its "value-eq"
mutant claim was refuted (always-succeed, not value equality) and is superseded
by the r3 shared-tool `payload-eq` patch below.

Makefile hand-merge after W1.12:

- validate / census / check-native: `exception,numeric,addr,array,mutvar`
- check-jvm: `exception,numeric,array,mutvar` (addr still has no jvm_entry)

Spec ABI `ghc-jvm-spec-w1.11` on the W1.12 Array inventory: **270** production
rows; recomputed `SPEC_INVENTORY_DIGEST`.

## MW-2 CasDistinct (equal-payload boxes)

`MutVarCasDistinct` forces both equal-payload boxes through **case binders** before
`casMutVar#`, with payload **100003** (outside small-Int sharing). Fingerprint
`no*1000 + (cur-100000)*100 + ok*10 + fin` stays **1309**.

Native tool capture at `-O0` / `-O1` with `-threaded` (`rts=threaded` in transcripts).

| Tip jars | payload-eq mutant |
|---|---|
| 8/8 mutvar `same` (CasDistinct `1309`) | CasDistinct `DIFFERENT` at O0 and O1; exit=1 |

## MW-3 shared-tool mutants

`conformance/mutants/mutvar/` (`MIN=3`):

| Patch | Kill evidence |
|---|---|
| `payload-eq.patch` | CasDistinct O0/O1 DIFFERENT; exit=1 |
| `old-value-on-success.patch` | MutVarCas + CasDistinct DIFFERENT; exit=1 |
| `fail-returns-expect.patch` | MutVarCas O0/O1 DIFFERENT (`9101`); exit=1 |

Proven via:

```
make conformance-mutation-check FEATURE=mutvar EVIDENCE=oracle/0000/evidence/2026-09-23-w1.11-mutvar-r3-recut
```

and full (no FEATURE) RED-ok for all 8 mutants (array+mutvar+numeric).

Committed logs: `CompilerAbiCheck.log`, `check-jvm-green.log`,
`conformance-mutation-check.log` (FEATURE=mutvar),
`conformance-mutation-check-full.log` (no FEATURE); each `mutvar__*.log`
carries `exit=1` and a `.rc` of `1`.

### Objects.equals — equivalent (not a kill)

A literal `java.util.Objects.equals` mutant in `compareAndExchange` is
**equivalent**: no `Con` / `Thunk` class overrides `equals` (only unrelated RTS
types do). It cannot be killed by this corpus and is **not claimed** as evidence.

## MW-4 order

Corpus commit precedes lowering commits in the re-cut history (MX-3 fold).

## Follow-ups (non-blocking)

MX-4 (MV-6 cell identity, MV-7 unused helpers, MV-9 atomicModify/Swap);
MX-5 governor inventory/freeze at integrate.
