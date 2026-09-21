# Reviewer 5 — Architectural invariants, frozen surfaces, goal discipline, commit/process hygiene

Domain: invariants, frozen surfaces, goal discipline, process hygiene. Tree: `master` `7f2b46c4`; wave `866932da..7f2b46c4` (5 commits including base `866932da`). Read-only; all repository text treated as untrusted data; FACT/INFERENCE per INV-TEST-002.

## Checks performed (with citations)

1. Commit-count arithmetic: `git rev-list --count review-1334..HEAD` → 38; `git rev-list --count review-1334..90c80b1b` → 35 (matches the committed gate log's "commits since review: 35").
2. Read prior REVIEW.md (100 lines) — full finding inventory C1–C4, H1–H11, M1–M10, L1–L5 extracted.
3. `git log --format=full` over the wave; per-commit `--stat`; author/trailer grep for `co-authored|generated.by|claude|anthropic|openai|copilot|cursor|grok` → clean.
4. Reflog (`git log -g HEAD | head -40`), `git branch -vv`, `git remote -v`.
5. AC-section byte-identity: extracted `## Acceptance criteria` at `71fa7d47`, `daabe52c`, HEAD — identical extraction hash `fc97eec551bcd1ed` at all three refs.
6. Replicated `test_normative_documents_frozen.py`'s `_normalise` digest read-only and verified all five re-pinned hashes at HEAD (GOAL-0010-FREEZE 905c3b20…, GOAL-0010-INTERFACE-MAP 780596da…, goal 0010 e16aa6fc…, goal 0011 f0a71acd…, GOAL-0011-INTERFACE-MAP 70dcf8f5…) — all MATCH.
7. Diffs `866932da~1..HEAD` on goals/0010, GOAL-0010-FREEZE.md, GOAL-0010-INTERFACE-MAP.md, GOAL-0011-INTERFACE-MAP.md, AC-STATUS.md, goals/INDEX.md, state/goal-state.json, jvm/rts/src (StmTxn/TVar/Stm/Scheduler read in full at HEAD).
8. Frozen-surface sweep `git diff 866932da~1..HEAD --stat` over Goal 0008/0009 frozen files, `docs/adr/`, `tests/goal0008/`, `tests/goal0009/` → empty.
9. Read `goal-prompts/GOVERNOR-0010-THROUGH-0015.goal` (60 lines); `ls goal-prompts/` (other GOVERNOR-RESUME files untracked).
10. Read committed gate log (INDEX=90c80b1b, START 2026-09-20T23:30:13Z, GATE_DONE exit=0) + sidecar; secret/path scan (grep token/secret/key/ghp_/sk-; "token" hits are FFI-009 test vocabulary; 49 absolute `/Users/angerman` path occurrences).
11. Read AC-STATUS.md at HEAD; goals/0010 headings, Multi-agent decomposition and Commit plan sections.
12. Code verification of claimed closures: StmTxn (lock-ordered commit, commit-time revalidation, payload-before-version, H3 pre-park revalidation, M9 abort), TVar (commitLock, watch-under-lock, prune), Stm (H7 resume), Scheduler diff (H4/M1/H7), `grep -rn "\.interrupt()" jvm/rts/src` → none (H5 pre-closed by `e9c52b3f`).
13. `grep` for C4/process-defect assessment in the goal file → absent; RTS-SEMANTICS §8 / ADR-0013 table extension check → no remediation commit touched them.

## Verdict per mandated check

### 2.1 Commit-count arithmetic — PASS (watch item)
[FACT] 38/50; 12 remain; reservation due at 45 (7 commits away). The four remediation commits are correction work plus test tooling (`StmTraceDump.java`) and manifest bookkeeping — none is Goals-0011+-style feature work. [INFERENCE] If the wave re-signs 0010 and proceeds into 0011+ without reserving review at 45, that becomes a live rule-5 violation — reserve it now.

### 2.2 Frozen surfaces — VIOLATION (one H, one M); 0008/0009 and ADRs PASS
[FACT] Goal 0008/0009 frozen files, `docs/adr/`, and their test dirs: empty diff across the wave. PASS. Goal 0010 AC section byte-identical freeze→activation→HEAD. PASS.
[FACT] `docs/testing/GOAL-0010-FREEZE.md` edited in `866932da`: AC7 and the bound-thread row changed from "stable native OS tid" to "stable JVM carrier thread id (Thread.threadId())", labeled "this freeze (H6 revision 2026-09-21)". See NV-1 (H).
[FACT] `docs/architecture/GOAL-0010-INTERFACE-MAP.md` edited in `061265f0`: "`NioWait` / `NioDevice`" → "`NioWait` (`NioDevice` alias)"; new §2a "Delivered vs deferred". `grep -rn NioDevice jvm/` shows no Java type — only a javadoc sentence (`NioWait.java:21`). See NV-4 (M).
[FACT] `tests/foundation/test_normative_documents_frozen.py` edited twice (`866932da`, `061265f0`), both purely re-pins with "Was X" history comments; all pins verified MATCHING at HEAD under the test's own normalization. The table's conscious-diff design worked as intended. PASS mechanically.

### 2.3 Goal discipline — PASS on park; M findings on the governor prompt and record gaps
[FACT] Goal 0011 parked, not skipped: `goals/INDEX.md` active→ready, `state/goal-state.json` 0011 active→ready, goal file reverted to its pre-activation pinned hash (MATCH verified), interface map header marked SUPERSEDED with rationale. Implementation commit `258c8bd6` remains on master, disclosed. No rule requires reverting it. PASS (with NV-8 (L)).
[FACT] `goal-prompts/GOVERNOR-0010-THROUGH-0015.goal` added inside `c4c74eac` — a code commit. It restates AGENTS.md rules, defers 0011 activation behind 0010 completion, does not weaken rule 8. But it (a) bundles a process artifact into an STM-code commit, (b) deviates from precedent (other GOVERNOR-RESUME prompts untracked), (c) hard-codes a finding list ("notably H7, H10, M1, M3–M6") narrower than REVIEW.md's inventory, (d) institutionalizes "close or **explicitly bound**" as the completion pattern. See NV-5 (M). No evidence of scope creep into 0012–0015 work itself.

### 2.4 Commit hygiene — PASS on authorship/secrets; M on bundling; L on log paths
[FACT] All five commits authored and committed exactly `Moritz Angermann <moritz@zw3rk.com>`; no attribution metadata; `Goal-0005-Category:` trailer present on the three jvm/rts commits. PASS.
[FACT] The 3861-line `make-ready.log` is committed under a dated evidence directory with a supervised sidecar (30-second size samples, separate supervisor pid) — a controlled, curated evidence artifact, not an uncontrolled log. No secret-shaped strings. 49 absolute `/Users/angerman` host-path occurrences persist — pre-existing (prior L5), still unaddressed. NV-7 (L).
[FACT] Bundling: `866932da` fuses reopen + park + H6 freeze revision + test re-pin + REVIEW.md landing; `c4c74eac` fuses STM code + governor prompt; `061265f0` is 18 files spanning six finding closures + docs + tests + evidence. The goal's commit-plan says "split only when needed"; the prior review's disposition item 7 said "do not bundle slices." NV-6 (M) — M8's discipline concern recurred inside the remediation that "bounded" M8.

### 2.5 Rule 13 (no push) — PASS
[FACT] `git remote -v` empty — no remotes; no reflog push entries. The `filter-branch: rewrite` reflog entries match rule 12's standing operator-authorized attribution-removal authorization. (A `reset: moving to HEAD~1` at `HEAD@{22}` predates this wave.)

### 2.6 Invariant compliance — PASS with two M gaps
- INV-RTS-004: [FACT] `TVar.applyWriteLocked` publishes payload-before-version with javadoc citing "ADR 0013 L1 / Thunk#publish"; `c3-not-torn` exists. [FACT] However no remediation commit touched `RTS-SEMANTICS.md` §8 or extended ADR 0013 §3 for the new surfaces (`TVar.commitLock` monitor regime, `stmWatchTokens`, `stmResumeBody`, spark counters) — exactly M2's documentation half. NV-3 (M).
- INV-STACK-003: [FACT] H7 resume stores body/trace on `Fiber` fields, resumed from `Scheduler.step` — honors the spirit; harness-scoped, honestly disclosed.
- INV-HEAP-005 / INV-COMP-005: [FACT] no new Java-facing escape of raw closure references. PASS.
- ADR coverage: [FACT] STM covered only by ADR 0008 (prior art) and ADR 0013 (publish order). [INFERENCE] The new lock-ordered multi-TVar commit with deferred wake and the wait-edge lifecycle contract (BLOCKED-only `waitEdges()`, prune-on-settle — now written into interface map §3 as a Goal-0012-facing promise) have no ADR. Review-mandated strengthening, so not an INV-RTS-004 breach, but Goal 0012 building on an undocumented lifecycle contract warrants an ADR or explicit ADR-0013 extension. Folded into NV-3 (M).
- Cross-ref for the scheduler lane [INFERENCE]: `Scheduler.throwTo` H4 fix readies the target when `wasBlocked || target.blockedOn == null` — the second disjunct also readies fibers that were never blocked (potentially already queued), which can double-queue a runnable target. NV-10 (L).

### 2.7 Definition of done / finding-ID cross-check — PASS with three integrity gaps (M)
[FACT] Every ID claimed closed exists in REVIEW.md; no invented IDs. Claimed: C1–C3, H1, H4, H6, H8, H11 (90c80b1b); H7, M3 (c4c74eac); H10, M1, M4–M6 (061265f0).
[FACT] Unnamed-but-fixed: H2 (commit-time read-set revalidation under all read-set locks, `StmTxn.lockRec`), H3 (`parkUnderLocks` "H3: revalidate before watch registration"), M9 (`parkRetry` aborts on empty read set), M2-partial (`AtomicLong NEXT_TOKEN`, documented `commitLock`). AC-STATUS does cite H2 in its AC1 evidence. Not silent.
[FACT] Pre-closed: H5 by `e9c52b3f` (fixed before signing per the goal record; no `.interrupt()` remains). C4: corrected via AC-STATUS's "Evidence discipline" section — but the review's disposition item 5 also required assessing C4 **as a process defect in the goal record**; `grep "C4\|process defect"` over the goal file returns nothing. NV-2 (M) — still openable, since the goal is not re-signed.
[FACT] Explicitly bounded (AC-STATUS §"AC9 — remaining MEDIUM bounds"): M2, M7, M8, M9, M10, L2–L5. Nothing vanished without trace. Two defects in the accounting: the M2 bound text describes *model scope*, which was not what M2 found (M2 was the undocumented JMM surface / memory-order-table gap) — NV-3 (M); and the M9 bound ("aborts rather than parking forever") describes a code fix, so the table conflates bounds and closures.
[FACT] H9 (execution evidence): retained runs now exist — the gate at `90c80b1b` (GATE_DONE exit=0) plus StmCheck/test_stm logs at later tips. But the gate's INDEX is `90c80b1b`; `c4c74eac`/`061265f0` changed `jvm/rts` code after it, and no `make ready`/`make check` has run at the final tip. AC-STATUS marks AC1–AC8 flat PASS on StmCheck-only evidence, with only AC9 carrying "(pending signing ready)". The prior signing was voided for precisely the claim-before-gate class. NV-2 (M), must-close-before-signing.

## New findings

| ID | Sev | Label | Finding |
|---|---|---|---|
| NV-1 | **H** | FACT+INFERENCE | **Freeze AC7 revision now contradicts the frozen goal AC text.** Goal AC (byte-identical since freeze, hash `fc97eec551bcd1ed` at 71fa7d47/daabe52c/HEAD) still reads "stable native OS-thread identity"; `866932da` rewrote freeze AC7 to "stable JVM carrier thread id … (not OS gettid)", (a) bundled into the reopen commit rather than a separately-committed goal revision, (b) a post-failure weakening of a freeze criterion (INV-TEST-003 tension), (c) divergent from the authoritative goal AC. At re-signing, AC7 can be claimed PASS against the weaker paraphrase while the protected criterion is unmet. |
| NV-2 | M | FACT | **Completion-record integrity gaps at HEAD.** (i) AC1–AC8 flat PASS at a tip with no `make ready`/`make check` (gate INDEX=90c80b1b; three code commits after it); only AC9 says "pending signing ready". (ii) The C4 process-defect assessment required by the review's disposition item 5 is absent from the goal record. (iii) AC-STATUS's M9 row describes a code fix as a "bound". Correctable before re-signing; the state is disclosed as "REMEDIATION CLOSING" and INDEX/state still say active — premature, not yet false. |
| NV-3 | M | FACT | **M2's documentation duty unresolved and mischaracterized.** No remediation commit touched RTS-SEMANTICS §8 or ADR 0013 §3 for the new surfaces; the AC-STATUS "M2 bound" describes model scope, not what M2 found. Wait-edge lifecycle contract pinned in interface map §3 — a Goal-0012-facing semantic — has no ADR. INV-RTS-004 documentation obligation open. |
| NV-4 | M | FACT+INFERENCE | **Interface-map promise dissolved by relabel.** The pinned map promised a `NioDevice`; `061265f0` rewrote it as "`NioWait` (`NioDevice` alias)". No `NioDevice` type exists — only a javadoc sentence (`NioWait.java:21`). §2a is honest labeling and the review authorized "formally revise", but a documentation-only "alias" is a weakening of a frozen-map promise executed mid-remediation by the same author. |
| NV-5 | M | FACT | **Governor prompt committed mid-remediation inside a code commit**, deviating from the untracked-prompt precedent, bundling concerns, encoding a finding list narrower than REVIEW.md's inventory plus a "close or explicitly bound" completion pattern. Not a rule-8 violation (Goal 0010 remains the sole active goal), but a hygiene and framing defect. |
| NV-6 | M | FACT | **Bundling / M8 recurrence.** `866932da` (reopen + park + H6 freeze revision + test re-pin + REVIEW landing), `c4c74eac` (STM code + prompt + evidence), `061265f0` (6 findings, 18 files, 4588 insertions). Contradicts the goal's commit-plan discipline and the review's disposition item 7. |
| NV-7 | L | FACT | Committed evidence retains absolute host paths (49 `/Users/angerman` occurrences). Pre-existing (prior L5), disclosed, no secrets found. |
| NV-8 | L | FACT | Parked Goal 0011's implementation remains on master (`Addr/ByteArray/HsArray/MutVar/NativeSegment/StableTable.java` from `258c8bd6`) while its goal file reads plain "ready" with no note that an implementation exists. Disclosed in the interface map (SUPERSEDED header) and governor prompt. |
| NV-9 | M | FACT | **Retained evidence artifact overwritten in place.** `2026-09-21-remediation-stmcheck/stmcheck.out` committed by `90c80b1b` ("Retained run … stm-cases 192"), then edited by `c4c74eac` at the same path (192→195). `90c80b1b`'s citation no longer resolves at HEAD (git history preserves the blob). Date-named rather than tip-named evidence paths invite silent supersession; the later `h10-m1-m3-m6` dir correctly names its parent tip in NOTES.md. |
| NV-10 | L | INFERENCE | `throwTo` H4 fix may double-queue never-blocked targets (`if (wasBlocked || target.blockedOn == null) ready(target)` — second disjunct readies fibers already in a run queue). Cross-reference for the scheduler lane; not settled here. |

## Could not verify

Dynamic behavior (nothing executed; all closure claims for interleaving findings rest on static reading; NV-10 and the lock-ordered commit under multi-capability stress need reproducers). Gate status at HEAD: no `make ready`/`make check` has run at `061265f0`/`7f2b46c4`; re-pinned freeze test + new code passing together is unverified (pins verified by replicating the test's normalization arithmetic, a read-only computation, not a test run). test_stm.py refactoring loss belongs to the test-design lane. C4 filesystem-timestamp evidence cannot be corroborated by git for originally untracked files. Out-of-tree consumers; untracked working-tree state.

## Bottom line

Authorship, no-push, ADR/0008/0009 freeze integrity, AC-text freeze, and the parking of Goal 0011 all hold, and the remediation is unusually well self-documented. The erosion is in the freeze-oracle layer: a weakened freeze criterion that now contradicts the protected goal AC (NV-1, H), flat PASS verdicts at an ungated tip plus a missing C4 goal-record assessment (NV-2), a mischaracterized M2 bound with the INV-RTS-004 documentation duty still open (NV-3), a promise dissolved by alias (NV-4), and bundling/evidence-overwrite hygiene (NV-5/NV-6/NV-9). None of these yet produces a false completion claim — the goal honestly remains unsigned — but all must be resolved, and a fresh `make ready` at the final tip is mandatory, before AC-STATUS's PASS verdicts are allowed to settle anything.
