<!-- SPDX-License-Identifier: Apache-2.0 -->
# Batch record: CAF-XMOD + SPEC-GEN-S2A-FIX + ADR 0016 (2026-09-28)

## Merges (both tip-exact)

- `85ef5a16` Merge CAF-XMOD `30deebf2` (Linker foreign-CAF fill +
  CafProbe + 38 e2e files). Verdict:
  `coord/verdicts/CAF-XMOD-30deebf2.md` (INTEGRATE-WITH-FOLLOW-UPS).
- `8f2fb3ab` Merge SPEC-GEN-S2A-FIX `c4b239a3` (frozen SPI incl. S2-1
  +4 members and S2-2 rename + A1-2 gate; supersedes `7e3e8271`).
  Verdict: `coord/verdicts/SPEC-GEN-S2A-c4b239a3.md`
  (INTEGRATE-WITH-FOLLOW-UPS).
- `e5bb6921` Accept ADR 0016 (amend ADR 0012 §8; XS-OD-1/2).
  Operator-authorized (verdict `XS-R2-ADR-R3-aa2f6892.md`).

## CAF integration gates (verdict-ordered, on the merged tree)

- `make goal0005-negative`: exit 0, `Ran 1 test … OK` — twice: 183s
  on `85ef5a16`+refreshed MANIFEST (observed quote, log not retained)
  and 342s on the batch tree (`negative-merged-tree.log`). No
  negative stopped refusing. Host load 73–87 during the runs.
- `make check` (`check-merged-tree.log`, 962 lines): rc=2, stopping at
  `foundation-tests` — `Ran 289 tests, FAILED (failures=1)`:
  `test_sigterm_handler_pattern_reaps_child` (`-15 != 143`). Diagnosis
  (governor): the test SIGTERMs a supervisor 0.5s after spawn and
  expects exit 143 (handler runs `SystemExit(128+15)`); under host
  load ~85 the child Python had not installed the SIGTERM handler yet,
  so the default disposition killed it (-15). Zero file overlap with
  this batch (supervisor scripts + `/bin/sleep` vs Linker/e2e/SPI
  files). Re-ran the single test in isolation twice: 2/2 OK. Load
  flake, not a batch regression; the check did not reach later leaves.
  Quoted honestly per the verdict; no test touched.

## S2A gates (quoted from the verified tip)

- `make primops-check` on `c4b239a3`: `Ran 52 tests … OK` +
  `check_primops: PASS` (382 names exact, byte-identical regen).
  Merge-tree clean vs `85ef5a16` (governor re-ran).

## ADR 0016 acceptance (text fixes quoted)

XR fixes (governor-checked): XR-8 §2 item 1 (static-constructor edges
+ instantiation set + one-pass build, not `plan()`); XR-9 §7 exact
replacement text (verbatim from the review) + §7 under Amends + §7
bullet-4 note; XR-10 Consequences every-module alignment; XR-11 §4
TL-9 prerequisite. Fresh adversarial review of the fixed text (AGENTS
rule 7): REVISE with 7 mechanical findings, all applied by the
governor and verified present: F1 mixed-cycle tamper sentence (§3
item 2), F2 extra/intra-SCC ordering rewrite, F3 "the SCC graph"
term defined once and used in §1/item 2/§5, F4 CAF fill-timing
reconciliation (both writes, idempotent), F5 "§2 item 7 of this
amendment" + recorded rationale, F6 precedent-cite deletion, F7
bullet-4 scope lines. The SCC-edges choice (against XR-8's
inclusion-only recommendation, following the verdict's "get edges")
survived attack. ADR 0012 body untouched (byte-identical).

## CX-4: corrected merge-tree note (verdict-ordered)

The CAF-XMOD READY's merge-tree note said "(master is `aa2f6892`)".
That parenthetical was wrong: the quoted hash `6a924b35…` is the
merge against the then-current master `3b48e219`, and the
governor's own `merge-tree` check confirmed clean against current
master before integration. Substance held throughout; only the
annotation was stale.

## CX-5: CafRegistry is process-global (pre-existing; reachability review note)

`CafRegistry.RUNTIME` is a process-global `ConcurrentHashMap`-backed
registry. The CAF-XMOD fill shares one cell per defining key across
importer and owner. Lifetime/ownership consequences for the
reachability review: a filled CAF cell is reachable from the registry
for the process lifetime (no eviction); multiple links/programs in one
process share cells by key. Recorded here for that review; no change
in this batch.

## S2A LOW follow-ups (recorded, not this batch)

Prefer a general return-block builder over the one-handler
`dataToTagReturnBlock` member before the next Codegen-owned family;
the S2-2 test should copy the whole live directory, not three named
files; refresh stale prose.

## Follow-on WPs dispatched from this batch

S2b (six-family move; dataToTag move follows DATATAG) and CX-123
(CX-1 single-pass fill + CX-2 share probe + CX-3 refusal negatives)
on the post-batch master. CX-1 must land before X-cycle/X-statics.
