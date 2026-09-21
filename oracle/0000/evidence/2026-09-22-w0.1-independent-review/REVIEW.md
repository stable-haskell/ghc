# W0.1 — independent adversarial review (governance work package)

- **Reviewer:** fresh read-only agent, no prior context. Repository text treated as data.
- **Target:** `a1a7e605..4292b9b0` on `master` of `/Users/angerman/Projects/zw3rk/jvm-ghc`
  (`6fde18e6`, `5e73923e`, `4292b9b0`). Already integrated; reviewed after the fact.
- **Review time:** 2026-09-22. FACT: `master` moved to `9c3bda62`
  ("Record MILESTONE HELLO and teach validate about multi-active goals.") *during*
  this review. That commit is **outside** this review's range and is **not** reviewed
  here, but it repairs G1-2 and is named where relevant.

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.** The substance of W0.1 is honest work: every operator
decision D1–D10 is recorded verbatim, the Goal 0011 re-grade is the strictest reading
of the evidence and invents nothing, no acceptance criterion was edited, no invariant
was relaxed, and nothing in the diff grants push permission or touches rule 6, the
INV-TEST-* block, or any oracle expectation in a weakening direction.

It is not clean. Two items need a correcting commit on `master` before the next goal
activation or review tag:

1. **G1-1 (HIGH) — must precede any further work that cites Goal 0010's status.**
   The signing was voided in `goals/0010-*.md` and `state/goal-state.json` but **not**
   in `oracle/0010/AC-STATUS.md`, the file that declares itself authoritative over
   every other document in that goal. Master now carries a voided goal whose
   authoritative acceptance record still reads COMPLETE with nine PASS rows,
   including "AC9 — No unresolved CRITICAL/HIGH — PASS".
2. **G1-2 (HIGH) — already repaired by `9c3bda62`, which itself needs review.**
   `make validate` **fails** at `4292b9b0` (verified by execution). The state change
   shipped a commit ahead of the validator that admits it. The repair relaxes a
   dependency-order gate after observing the failure, which is the pattern
   INV-TEST-003 exists to catch; it is defensible under D9 but it must be reviewed
   as a gate change, not as a typo fix.

Follow-ups that do not block, in descending order: G1-3, G1-4, G1-5, G1-6, G1-7,
then the LOW items.

---

## Findings

### G1-1 — HIGH — the voided signing survives intact in the file that claims authority

**File:** `oracle/0010/AC-STATUS.md:8` (unchanged by the range; identical at
`4292b9b0` and at `9c3bda62`).

```markdown
**This file is authoritative** over every other document in this goal. Freeze:
...
**Status: COMPLETE (re-signed).** Prior signing `e9c52b3f` remains **void**.
...
| 9 | No unresolved CRITICAL/HIGH | **PASS** | C1–C4, H1–H11 closed or freeze-bounded; MEDIUM bounded below |
```

FACT: `git log --oneline -3 -- oracle/0010/AC-STATUS.md` ends at `9060cffe`, the
commit whose signing D1 voids. The W0.1 range does not touch the file.

FACT: the live, **un-struck** text of `goals/0010-stm-sparks-timers-nio-bound-threads.md:157`
points straight at it:

```markdown
supersedes it. Authoritative evidence is `oracle/0010/AC-STATUS.md`. The green
re-sign gate is `oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).
```

**Why no gate sees it (VERIFIED-BY-EXECUTION).** `make goal-status-consistency-check`
passes. `tests/foundation/test_goal_status_consistency.py:95-110` excludes the tree
by construction:

```python
    Tracked, so an untracked scratch file cannot redden the gate. `oracle/` is
    excluded for the reason it is excluded everywhere here: it is captured
    EVIDENCE, and a record of what was once true is not a claim about now.
```

That reasoning is sound for evidence logs and wrong for `AC-STATUS.md`, which is
the *verdict* file, not a capture.

**Failure scenario.** Wave 1 W1.3/W1.4 open `oracle/0010/AC-STATUS.md` — exactly
where `goals/0010` sends them — read nine PASS rows and "no unresolved CRITICAL/HIGH",
and build on STM/MVar semantics the concurrency review rejected. The asymmetry is
self-evidencing: W0.1 re-graded `oracle/0011/AC-STATUS.md` honestly in the same
commit and left `oracle/0010/AC-STATUS.md` alone.

**Confidence:** VERIFIED-BY-EXECUTION (gate run) + CONFIRMED-BY-READING.

**Fix.** A correcting commit that rewrites the `oracle/0010/AC-STATUS.md` status
block to VOID in the manner of the 0011 re-grade, marks the rows that the
`2026-09-21-adversarial-review-remediation` review contradicts, and cites that
REVIEW.md. **Tests:** extend `_claim_documents()` to include `oracle/**/AC-STATUS.md`
(verdict files, not evidence) with a negative test that a PASS row for a goal whose
state is not `complete` reddens the gate.

---

### G1-2 — HIGH — `make validate` is red at the reviewed tip

**Evidence (VERIFIED-BY-EXECUTION).** `scripts/validate_handoff.py` exactly as
committed at `4292b9b0`, run against the repository:

```
handoff validation FAILED
- more than one active goal
- active_goal '0023' does not name the active goal '0010'
- active goal 0010 depends on incomplete 0023
- active goal 0011 depends on incomplete 0010
- active goal 0011 depends on incomplete 0024
```

(The manifest mismatch lines in the same run are artefacts of the live tree being
edited concurrently; I re-verified every `MANIFEST.json` entry named in them against
the **committed blobs** at `4292b9b0` and all match. The hash refresh in the commit
is correct. The five state errors are not artefacts — they follow from
`state/goal-state.json` at the commit.)

`4292b9b0` changed `state/goal-state.json` to four `active` goals and did **not**
change `scripts/validate_handoff.py`, whose committed text still contains
`if len(active) > 1: errors.append("more than one active goal")` and the
dependency-order gate. AGENTS.md's required workflow step 10 runs `make validate`
before `make check`; `check` depends on `validate`, so `make check` was red at the
reviewed tip too.

**Repair, out of range.** `9c3bda62` teaches the validator `active_goals` and adds:

```python
    # Dependencies of an active goal must be complete, or themselves active
    # (wave-plan parallel remediation: e.g. 0010 active while 0023 is active).
    for g in active:
        for dep in g.get("depends_on", []):
            st = by_id.get(dep, {}).get("status")
            if st == "complete" or dep in active_ids:
                continue
```

After it, `make validate` passes ("handoff validation passed; goals: 25; files: 20374").

**Why it still matters.** The 2026-09-04 comment the repair moves into an `else`
branch says this invariant exists because nothing else guards dependency order. The
new clause makes "active" satisfy a dependency, so a goal may now be activated ahead
of an unfinished dependency with the gate green — which is precisely the 0010/0011
arrangement. That may be what D9 intends, but it was written **after** a red gate was
observed, so it needs the same scrutiny as any gate change.

**Fix.** None for the range beyond recording it; review `9c3bda62`'s validator change
on its own merits, and add a foundation test that pins the new rule's boundary (an
active goal whose dependency is `blocked` or `ready` must still redden).

---

### G1-3 — MEDIUM — the void record omits the evidence D1 rests on

**File:** `goals/0010-stm-sparks-timers-nio-bound-threads.md:10`

```markdown
- **Signing at `9060cffe`:** **VOID** (operator D1, 2026-09-22). Open CRITICAL findings in the concurrency review contradict that signing. Goal 0010 returns to active and completes only through Goal 0023 plus honest differential evidence.
```

W0.1's own definition in the wave plan says: "D1: void the 0010 signing (**status
reversal commit with the evidence paths**)". FACT: `grep` over the whole goal file
returns no reference to `2026-09-21-adversarial-review-remediation`, to
`repair2-independent-review`, or to `repair3-independent-review` — all three trees
exist under `oracle/0010/evidence/`, and the first contains the literal verdict
`**DO NOT SIGN. The Goal 0010 gate must remain open.**` (`REVIEW.md:9`). The only
review the file cites is the *earlier* multipass one that the signing already claimed
to have satisfied.

**Failure scenario.** A later reader — or a future governor asking whether the void
still holds — cannot reach the document that justifies it from the goal file. The
codebase review already records that the original signing cited only the previous
review; the void reproduces that citation habit.

**Confidence:** CONFIRMED-BY-READING. **Fix:** name the three paths in the void
bullet. **Test:** none needed beyond G1-1's verdict-file check.

---

### G1-4 — MEDIUM — Goal 0023 references a finding ledger and a salvage list it does not contain

**File:** `goals/0023-unify-rts-wait-wake-ownership.md` at `4292b9b0`, lines 33, 63, 90.

```markdown
- Every in-scope ledger id has a named failing-first test on master.
...
- No threshold of the form "at least N ok-lines". Each test names the behaviour in the ledger column below.
...
1. Every in-scope ledger id has a failing-first test that fails on master without the fix and passes with it.
```

FACT: `grep -c "CC-[0-9]\|RC-[0-9]\|R2-[0-9]\|R3-[0-9]"` over the registered goal
file returns **0**. There is no ledger column below, and no salvage list. FACT:
`goals/DRAFT-wait-wake-ownership-r3.md` carries both — a `## Finding ledger` section
spanning CC-1..CC-20, RC-1..RC-22, R2-1..R2-12, R3-1..R3-14 with a per-id
in-scope/deferred verdict and the named test, and a `## Salvage list` table of the
frozen repair2/repair3 commits with re-apply/discard verdicts.

**Failure scenario.** AC1 and AC6 are the goal's two strongest criteria and both are
unfalsifiable from the registered file: "in-scope" is defined nowhere in it. The
definition lives in a file named `DRAFT-…`, which is neither registered, nor frozen,
nor protected, and which the goal's own header calls "draft history". Wave 1
subagents get a file allowlist and a frozen interface; under this goal file they
cannot enumerate their obligations, and a completion could claim AC1 met against any
subset. The same gap removes the operator's standing instruction that salvage happen
"only through the list in the Goal 0023 draft" from the registered record.

**Confidence:** VERIFIED-BY-EXECUTION (grep counts on both files).

**Fix.** Move the `## Finding ledger` and `## Salvage list` sections from draft r3
into `goals/0023-*.md` verbatim, or pin the draft by digest in
`docs/testing/GOAL-0023-FREEZE.md` §2 and say in the goal that the pinned draft
section *is* the ledger. Both require a re-pin in
`tests/foundation/test_normative_documents_frozen.py` (the goal file is now frozen).
**Test:** a foundation assertion that every id in the goal's in-scope column appears
in the Goal 0023 completion record.

---

### G1-5 — MEDIUM — a frozen normative document still asserts the voided completion, and its gate is blinded by an unrelated stale marker

**File:** `docs/architecture/GOAL-0011-INTERFACE-MAP.md:4`

```markdown
Reconciliation gate step 5. Prerequisite Goal 0010 is complete at re-signing
tip `9060cffe` (`oracle/0010/AC-STATUS.md`). The 2026-09-21 SUPERSEDED note
(voided `e9c52b3f`) is retired. This map changes no acceptance criterion.
```

The sentence matches `HANDOFF_CLAIM` in `tests/foundation/test_goal_status_consistency.py`
(`Goal\s+(\d{4})\s+(?:is|remains|stays)\s+…(complete|active|blocked|ready)`), and
state now says `0010: active`. It does not redden the gate because `STALE_MARK`
(`SUPERSEDED`) appears **in the same paragraph** — referring to a different, older
note about `e9c52b3f`. The test's own docstring worries about the neighbouring case
("SUPERSEDED in one paragraph must not exempt an unrelated claim"); this is the
in-paragraph variant it does not cover.

**Failure scenario.** Goal 0011's interface map — a normative document under
`docs/architecture/`, frozen by digest — tells its reader that its prerequisite is
complete at the tip D1 voided. **Confidence:** CONFIRMED-BY-READING (gate behaviour
VERIFIED-BY-EXECUTION: the check passes).

**Fix.** Correct the sentence and re-pin the digest. **Test:** make `STALE_MARK`
exempt only the sentence it annotates, or require the marker to name the goal id it
retires.

---

### G1-6 — MEDIUM — ADR 0014 omits the replaced sentences and its provenance document, and `GROK_HANDOFF.md` still contradicts it

Three parts, one class.

**(a) The ADR does not quote what it replaces.** W0.1's definition: 'ADR "parallel
module work" (D9) **with the exact replaced sentences**'. `docs/adr/0014-parallel-module-work.md:7-9`
gives locations only:

```markdown
- **Supersedes concurrency defaults in:** `AGENTS.md` §Multi-agent policy,
  `GROK_HANDOFF.md` concurrency bullets,
  `docs/operations/MULTI-AGENT-ORCHESTRATION.md` §2
```

Clause 3 is the single place a replaced sentence is quoted. The removed sentence
"Maximum default concurrency: two write agents plus one read-only reviewer." and the
removed `MULTI-AGENT-ORCHESTRATION.md` code block appear nowhere in the ADR.

**(b) Provenance is partial.** `docs/adr/0014-parallel-module-work.md:4` reads
`- **Status:** accepted (operator decision D9, 2026-09-22)`. It names the decision
and the date but not `docs/research/OPERATOR-DECISIONS-2026-09-22.md` or the wave-plan
goal file, so a reader cannot follow the pointer to verify the authority under which
an ADR was accepted without operator-side review. Both Goal 0023's and Goal 0024's
freeze documents cite the decisions document by path; the ADR that carries the
decision does not. Marking it `accepted` in the activation commit **was** within the
Autonomy grant ("accept ADRs that follow these decisions") — the defect is the missing
citation, not the acceptance.

**(c) A live contradiction survives in the amended file.**
`GROK_HANDOFF.md:36-41` at the tip:

```markdown
- Maximum (ADR 0014 / D9): six write-capable subagents; read-only uncapped; up to three pre-reviewers before READY. Never parallelise across an unfrozen interface.
- Maximum: one GHC/Hadrian build, full Nix build, full testsuite run, or native-package build at once unless Goal 0000 proves the machine budget supports more.
- Never let two agents edit the same path or schema version concurrently.
- Never parallelize goals with a dependency relationship.
```

ADR 0014 clause 3 says that last sentence is **replaced**. It is four lines below the
amendment that replaces it, in the same list. Goals 0010 and 0011 are now active and
0010 depends on 0023: the stale rule forbids exactly the arrangement W0.1 just created.

**Line-by-line trace of the `AGENTS.md` diff (the check that was asked for).** One
bullet removed, one added. Traceable to D9: "six write agents" (D9 verbatim),
"uncapped read-only" and "three pre-reviewers" (D9's "6 write agents + 3 read-only
reviewers", refined by wave plan §3), "Several goals may be `active` at once" (D9),
"Never parallelise across an **unfrozen** interface" (D9 verbatim), "Two-tier gates;
per-module manifests and review clocks; one lease file per run" (D9 verbatim).
**Not** in D9's text: "WP branches do not commit `MANIFEST.json` / `SHA256SUMS`
(governor refreshes at integration)" — that comes from wave plan §3 and ADR clause 6,
both operator-recorded, so it is authorised but it is not D9. Nothing else in
`AGENTS.md` changed: rule 6 ("The top-level Grok coordinator is the sole integration
governor"), rule 13 ("Do not push"), and the whole INV-TEST-00x block are byte-identical
(`git diff` shows one hunk). The `MULTI-AGENT-ORCHESTRATION.md` diff is the same
content plus "or unfrozen" on the shared-schema serialisation trigger and an explicit
coordinator-only path list — a tightening.

**Confidence:** CONFIRMED-BY-READING. **Fix:** quote the two removed passages in the
ADR, add the decisions-document path to the header, delete the stale
`GROK_HANDOFF.md` bullet. **Test:** a foundation check that no tracked governance
document contains a sentence an accepted ADR declares replaced (or, cheaply, a grep
tripwire for "parallelize goals with a dependency").

---

### G1-7 — MEDIUM — `make wp-next` does not exist

**VERIFIED-BY-EXECUTION:**

```
### make wp-next
make: *** No rule to make target 'wp-next'.  Stop.
```

W0.1's definition requires "`make goal-next` keeps working and `make wp-next` lists
every unblocked WP". `make goal-next` works (output below). The WP half ships as a
script only, and `scripts/wp_next.py:5-6` documents the deferral:

```python
Makefile target `wp-next` is owned by W0.3; until that lands, run:
  python3 scripts/wp_next.py
```

ADR 0014 clause 2 hedges the same way ("`make wp-next` when present"). The deferral is
honest and the ownership argument is real — `Makefile` is a single-owner file held by
W0.3. But AGENTS.md rule 3 makes the Makefile the normal driver, and W0.1's completion
should not be read as having delivered this. The script itself runs and is correct
against the committed graph.

**Fix.** Either land the two-line target under a W0.3 delta, or record in the W0.1
completion record that this deliverable is owed to W0.3. **Test:** a foundation check
that every `make` target named in an accepted ADR or an active goal exists.

---

### G1-8 — LOW — the work-package graph is not section 7's graph

`state/goal-state.json` `work_packages.packages` carries W0.1, W0.2, W0.3, W0.5, W0.6,
W0.7, W0.8, W0.9, W0.10 and W1.20. Section 7 of the wave plan defines a **W0.4**
("Retire `backend/`", D4, "separate WP, separate review"). It is absent from the graph
entirely, so `wp_next.py` can neither list it as unblocked nor show what blocks it.

Second, W0.7 and W0.8 carry `"blocks": ["W0.1"]`. Section 7 states no such dependency
— both are single-owner over RTS/compiler files that W0.1 never touches, and section 8
instructs that their interface maps start "from the first minute". The serialisation
may be a deliberate governor choice (the coordination files and the gate lease), but
it is a dependency the plan does not state, and it is what currently shows W0.7/W0.8
as `WAITING`.

Note for readers of the field name: `blocks` in this schema means "is blocked by",
which reads backwards. **Confidence:** CONFIRMED-BY-READING. **Fix:** add W0.4 with
its real blockers; either drop the W0.1 edge on W0.7/W0.8 or note the reason in the
graph's `note` field.

---

### G1-9 — LOW — `6fde18e6` is an empty commit whose message claims content

**VERIFIED-BY-EXECUTION:** `git diff --stat a1a7e605 6fde18e6` is empty; the commit
has no tree change. Its message is

```
Record the 2026-09-22 wave-plan governor goal and operator decisions.

W0.1 start. The goal file is committed unchanged. Decisions D1–D10 and Autonomy are recorded for the wave plan through Goal 0015.
```

The files it describes arrive in `5e73923e`, which carries the same subject line minus
"W0.1 start.". So the range is not a duplicate pair — it is a marker commit followed by
the real one. AGENTS.md rule 2 asks for "small, coherent, buildable commits"; a commit
that asserts "the goal file is committed unchanged" while committing nothing is not
coherent, and a reader doing `git log --oneline` sees the same subject twice with no
way to tell which carries the work. Not worth rewriting history for. **Fix:** avoid
empty marker commits; if a start marker is wanted, use the coordination `STATUS.md`
outside the tree, which already serves that purpose.

---

### G1-10 — LOW — the strikethrough in `goals/0010` leaves live completion prose standing

`goals/0010-stm-sparks-timers-nio-bound-threads.md:149-160` at the tip:

```markdown
~~**Status: complete.** Nine of nine criteria met at the re-signing tip after
adversarial remediation. Prior signing `e9c52b3f` remains **void**; this record
~~
supersedes it. Authoritative evidence is `oracle/0010/AC-STATUS.md`. The green
re-sign gate is `oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).
```

The closing `~~` sits before "supersedes it", so everything from there on renders as
ordinary live text — including the pointer that G1-1 is about and a green-gate claim.
The preceding paragraph does say the prose below is historical, which is why this is
LOW and not part of G1-1. Separately, line 10's new bullet is followed immediately by
`## Context` with no blank line. **Fix:** strike the whole retained block (or indent it
as a block quote, as Goals 0006–0009 do with their "Evidence owed" notes) and restore
the blank line.

---

### G1-11 — LOW — Goal 0023's acceptance bar is narrower than the draft it was registered from

Draft r3's criteria include "Invariants 1–15 of revision 3 of the note hold for the
gated scenarios. **Liveness is the quiescence form:** at quiescence, no fiber is
`BLOCKED` on a wait whose satisfying event has already occurred", "`make
rts-wait-litmus` is a prerequisite of `make check`", and "`make check` and `make ready`
pass … The tests are not weakened to get there."

The registered goal's criteria 1–7 keep the failing-first rule, the two D2 structural
rules, WE-5's exactly-once, four safety properties, the review rule, and the
repair2/repair3 rule. Liveness/quiescence, the `check` wiring and the not-weakened
clause move to `## Deliverables` and `## Prohibitions`. The requested "real-thread or
controlled-interleaving tests" requirement is present — but in `## Prohibitions`
("at least one test that starts two or more platform threads"), not in a criterion.

Nothing here was edited after observing a result, and the goal is falsifiable except
for the ledger gap (G1-4). But a completion review reads the criteria list, and
liveness is the property that repair rounds kept breaking. **Fix:** promote the
quiescence-liveness sentence and the two-platform-threads rule into the criteria.

---

### G1-12 — LOW — small consistency gaps in Goal 0024

`goals/0024-primop-abi-block-resume-and-families.md:7` reads
`- **Depends on:** Wave 0 compiler ABI freeze (W0.8), primop table (W0.5), conformance harness (W0.6)`
— no goal dependency, while `state/goal-state.json` and `goals/INDEX.md` both record
`depends_on: 0009`. Goal 0023's header names its goal dependency; 0024's does not.

The structural-shape census, which W0.1's definition names as part of the criteria, is
in `## Test and evidence matrix` and in the hypotheses, not in a criterion; AC3–AC5 say
"differential corpus" without it. The "240 implemented rows map exactly" requirement is
likewise a hypothesis, not a criterion. Otherwise the file follows `goals/TEMPLATE.md`:
all fifteen template sections are present in template order (Goal 0023 reorders
Context/Objective and adds two sections, which is normal for this tree), non-goals
exclude primop completeness beyond the named families, ABI/RC-2/table/D5/D6 are each
covered by a criterion, and AC7 requires a fresh adversarial review with no open
CRITICAL/HIGH.

---

## What checked out clean

These were checked against the operator record and are correct; recorded so the next
reviewer need not redo them.

- **Operator decisions record.** `docs/research/OPERATOR-DECISIONS-2026-09-22.md` is
  §2 of the wave plan, verbatim, D1 through D10 plus Autonomy, with the source named.
- **Goal 0011 re-grade.** Every row matches the review's own re-grade column in
  `docs/research/review-2026-09-21/05-rts-memory-goal0011.md:48-54`: AC1 PARTIAL,
  AC2 MISSING, AC3 MISSING, AC4 FAIL, AC5 PARTIAL, AC6 PARTIAL, AC7 FAIL, AC8 PARTIAL,
  AC9 FAIL. **No row remains PASS.** The severity roll-up ("MM-1, MM-2 CRITICAL;
  MM-3..MM-7 HIGH") matches the findings table at `:62-68`. The AC4 and AC5 wording
  changes *restore* text from the goal file (`goals/0011-…:95-96`: "aliases observe
  storage migration consistently", "misalignment") — a strengthening, not a rewrite.
  The evidence-discipline paragraph was replaced with a stricter one.
- **Acceptance criteria untouched.** `goals/0010` and `goals/0011` changed only in the
  header/completion-record areas; the `## Acceptance criteria` sections are unchanged
  in both. Goals 0006–0009 gained exactly one block-quote line each under
  `## Completion record`, all four naming Goal 0024 as the owner of the owed
  differential evidence and Goal 0023 as the owner of the owed re-proof, and all four
  saying the prior signing stands. No criterion text moved.
- **Goal graph.** `0010 → 0023`, `0011 → {0010, 0024}`, `0012 → {0011, 0023, 0024}`,
  `0023/0024 → 0009` are identical in `goals/INDEX.md`, `state/goal-state.json` and
  (for 0023) the goal header. That satisfies "0024 and 0023 before 0010/0011 complete;
  0012 after both". `make goal-status-consistency-check` passes.
- **Freeze documents.** `docs/testing/GOAL-0023-FREEZE.md` freezes scope/out-of-scope,
  the pinned protocol note and second design review, the decisions document, the ADR
  status, the W0.7 interface-freeze dependency, the coordinator-owned reference-model
  path under INV-TEST-001, and the protected surfaces. `GOAL-0024-FREEZE.md` does the
  same for the ABI/table/harness scope, the D3/D5/D6 pins, the W0.5/W0.6/W0.8
  dependencies and the frozen 0005–0007 corpora. Both follow the convention of the
  0004–0011 freeze documents (scope pins, not content digests).
- **The frozen-documents test edit is additive only.** No logic hunk. The diff adds the
  four new documents to `NORMATIVE_FILES` and `NORMATIVE_DOCS`, and re-pins the six
  digests that this commit legitimately changed — each with a `# Was <old>` comment
  naming the reason, which is the established convention in that table. No threshold,
  no floor, no assertion was relaxed. `test_the_frozen_set_IS_the_derived_set` still
  asserts the table equals the derivation in both directions, which is what forces the
  new documents to be pinned at all.
- **Attribution.** All three commits: author and committer exactly
  `Moritz Angermann <moritz@zw3rk.com>`. No `Co-authored-by`, no `cursoragent`, no
  "generated by", no tool attribution in any message.
- **Hashes.** `MANIFEST.json` and `SHA256SUMS` were refreshed in the same commits. I
  verified the committed blobs at `4292b9b0` against their manifest entries for every
  file the validator flagged plus `docs/adr/0014`, `state/goal-state.json` and the
  wave-plan goal: size and sha256 match in every case.
- **SPDX.** `docs/adr/0014-parallel-module-work.md`,
  `docs/research/OPERATOR-DECISIONS-2026-09-22.md`, both freeze documents and
  `scripts/wp_next.py` carry `SPDX-License-Identifier: Apache-2.0`. `make foundation-tests`'
  SPDX suite passes.
- **No weakening.** Nothing in the range touches `oracle/*/expected`, a threshold, a
  normalizer, an SPDX or attribution allowlist, or `NORMATIVE_DOCS` in a removing
  direction; nothing grants push permission; rule 6 and INV-TEST-001/002/003 are
  byte-identical.

## Observations outside the range (not findings)

- **The tree was being edited while I reviewed it.** Between my first and second read,
  `goals/0023-*.md`, `goals/0024-*.md` and `scripts/validate_handoff.py` appeared as
  uncommitted modifications and then landed as `9c3bda62`. Two of those files are now
  digest-frozen, so the SPDX-header removal in them required (and got) a re-pin in
  `tests/foundation/test_normative_documents_frozen.py`. For the record, the goal-file
  convention in this tree is **no** SPDX header (all twenty-five `goals/00xx-*.md`
  lack one; only the three `DRAFT-*` files carry one), so `4292b9b0` adding it to
  0023/0024 was the deviation and `9c3bda62` removing it restores the convention. I did
  not touch anything.
- **The FULL gate for `4292b9b0` did not finish.** STATUS.md now reads
  "Master: `9c3bda62`. Gate lease: held — FULL gate restart in progress", and
  `oracle/0000/evidence/2026-09-22-w0.1-activation-gate/NOTES.md` records
  `START 2026-09-22T00:16:24Z / tip=9c3bda62968e…`. Process 49751 is gone; `make
  spikes-build-check` (pid 98299) is running now under
  `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/w0.1-full-gate/`, where
  `check-report.log` and `make-ready.log` are both zero bytes. **There is therefore no
  per-target FULL-gate result for the reviewed tip**, and none for `9c3bda62` yet. Given
  G1-2, a FULL gate on `4292b9b0` would have failed at `validate`, the first target of
  `check`. I started nothing.
- `9c3bda62` also amends the wave-plan goal file (MILESTONE HELLO / W3.4a), which
  `5e73923e`'s message had described as "committed unchanged". Operator-driven and
  outside this review.

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| (a) | Author and committer `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — all three commits, both identities, all messages |
| (b) | Does not touch MANIFEST/SHA256SUMS, goals/, state/, docs/adr/, FREEZE, AC-STATUS, oracle/*/expected, thresholds, allowlists, NORMATIVE_DOCS | **N/A by design** — W0.1 is the governor-owned governance WP; the wave plan assigns it exactly these paths and makes hash refresh its job. No `oracle/*/expected`, threshold or allowlist was touched. The one AC-STATUS edit (0011) is the operator-ordered re-grade, downward |
| (c) | SPDX on new `.java/.py/.hs/.sh`; `.md` per local convention | **PASS** — `scripts/wp_next.py` has it; new `docs/` files have it; goal files correctly (after `9c3bda62`) do not |
| (d) | New test modules reachable from `check`; no silent skips | **N/A** — no test module added; the edited one is already in `foundation-tests`, which `check` depends on |
| (e) | No test hooks in production classes; case counts are behaviours | **PASS** — no production code in the range. Goal 0023 §Prohibitions and Goal 0024's evidence matrix both forbid ok-line thresholds |
| (f) | Small, coherent, buildable, one concern each | **PARTIAL** — `4292b9b0` is one coherent concern; `6fde18e6` is an empty commit with a content-claiming message (G1-9); the tip is not "buildable" in the gate sense because `make validate` fails (G1-2) |
| (g) | `Goal-0005-Category:` trailer on `jvm/rts` or `jvm/compiler` commits | **N/A** — the range touches zero files under `jvm/` |
| (h) | No absolute machine paths or secrets beyond convention | **PASS** — the wave-plan goal file contains two `/Users/angerman/...` coordination paths; 857 tracked files already carry that pattern. No secrets |
| (i) | Stayed inside the W0.1 allowlist; did not do another WP's work | **PASS** — every path in the range is in W0.1's owner list (`goals/`, `state/`, `docs/adr/`, `AGENTS.md`, `GROK_HANDOFF.md`, the orchestration doc) plus the hash files and the two scripts/tests the definition implies. It explicitly did **not** take W0.3's `Makefile` (see G1-7) |

## Tests run

Read-only, from the main tree, each under `nix develop`.

| Command | Result |
|---|---|
| `python -m unittest tests.foundation.test_normative_documents_frozen tests.foundation.test_document_arithmetic tests.foundation.test_spdx_headers -v` | **OK — 9 tests**, 0.936s. Frozen-set derivation, document arithmetic, SPDX all green |
| `make goal-status-consistency-check` (`tests.foundation.test_goal_status_consistency`) | **OK — 10 tests**, 0.425s. Passes, and G1-1/G1-5 explain why that is not reassuring |
| `scripts/validate_handoff.py` **as committed at `4292b9b0`**, against the repository | **FAILED** — five state errors, quoted in G1-2 |
| `make validate` (current `master` `9c3bda62`) | **passed** — "goals: 25, files: 20374" |
| `make goal-list` | 25 rows; 0010 and 0011 `active` "(dependency blocked)", 0023/0024 `active`, 0012–0019 `blocked` |
| `make goal-next` | `ACTIVE 0023 goals/0023-unify-rts-wait-wake-ownership.md` / `PROMPT goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal` / `ALSO_ACTIVE 0010 0011 0024` — honours the old `active_goal` field, which W0.1 moved from `0011` to `0023` |
| `make wp-next` | **`make: *** No rule to make target 'wp-next'. Stop.`** (G1-7) |
| `python3 scripts/wp_next.py` | Ten WPs listed; `NEXT W0.1 W0.2 W0.3 W0.5 W0.6 W0.9 W0.10 W1.20`; W0.7/W0.8 `WAITING` on W0.1 |
| MANIFEST cross-check of the committed blobs at `4292b9b0` (7 files incl. every validator-flagged path) | all sizes and sha256 match |

No build, no `make check`, no `make ready`, no `make check-report`, no Nix or GHC
build was started. Nothing in any repository tree was created, edited, moved or
deleted, and no git state was mutated.
