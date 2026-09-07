<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 — acceptance criteria status

Everything below is derived from the tree at `e000a8b7`, not from commit
prose. Each row names the artifact that settles it. Where a row says
PASS-WITH-BOUND, the bound is stated; N non-observations bound a rate at
~3/N and never establish zero.

No row is open at the time of writing. A row is not
satisfied by source presence or by an agent's report.

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | consumes only validated JSTG; rejects unvalidated/feature-mismatched | PASS-WITH-BOUND | `admit/admit.py`; `test_admit.py`, `test_admission_is_the_only_path.py`. **Bound**: no STG body is read from the bundle — it carries digests, and every body in the suite is hand-transcribed (declared at `admit.py:28-30`) |
| 2 | byte-identical across repeated clean builds | PASS-WITH-BOUND | `test_determinism.py`, N=20, ~3/20; control evidence below |
| 3 | every emitted class passes library verification and `-Xverify:all` | PASS | `runtime/Loader.java`; `test_verify.py` incl. planted-unverified refusal |
| 4 | adversarial oversized input split/sharded without overflow | PASS-WITH-BOUND | estimator audited over ~40 forms (~3/40), two pool under-estimates fixed; the peel is now a loop and `check_plan` refuses a non-final shard ending on a non-terminating case. No stranding at ncase 1/2/3/5 |
| 5 | cross-module symbols deterministic; precise diagnostics | PASS-WITH-BOUND | `test_manifest.py` (missing/duplicate/profile/casefold, 17 tests), `test_names.py`. **Manifest-level only**: the corpus's one cross-module export refuses, nothing emitted references another generated class |
| 6 | no mutable Haskell CAF/evaluation state in `<clinit>` | PASS | `Loader.clinitKind` walks the real Code attribute, admits only RETURN/NOP; behavioural control in `test_emit.py` (`PlantClinitCaf` -> `refused=clinit`); `test_lower.py` holds only the type-level check |
| 7 | JVM IR testable independently of bytecode-library objects | PASS | `test_lower.py` imports only `lowering.*` and `naming.*` |
| 8 | classloader soak reveals no unbounded loader/registry leak | PASS-WITH-BOUND | `test_soak.py`, N=20, ~3/20, with an in-suite planted-leak positive control |
| 9 | generated-code execution sandboxable; inherits no credentials | PASS-WITH-BOUND | `test_sandbox.py`, **24** tests. Env: 17 allowlisted names plus `LC_*`, with a control that fails when the allowlist or a prefix grows. Files: a 13-rule deny-default profile in which every allow is load-bearing by drop-one. **Bounds**: macOS-only; `file-read-metadata` unfiltered (filtering it SIGSEGVs the JVM, rc=-11); **MEDIUM-R** — the write allow covers `cp/` and the `.sb` profiles, so a child can subvert a *later* launch (declared, not closed); hard-link aliasing from outside; the order guard is textual; a nix Temurin JDK layout is assumed; `Launch` itself is not sandboxed |
| 10 | no unresolved critical/high finding | PASS-WITH-BOUND | **four Fable reviews; the fourth found no HIGH in the code.** HIGH-A, HIGH-H, MEDIUM-J, HIGH-M all closed with failing mutation controls. Bound: ~3/437 over the fourth review's sweep, plus each round's own N. Repair 14 (write-bounding) and repair 15 (MEDIUM-N/O) are **not** covered by that verdict and need their own review |

## AC2 — the bound, stated exactly

0 variations in N=20 clean builds bounds the variation rate at ~3/20. The
dimensions varied are cwd, `TMPDIR`, and `PYTHONHASHSEED`. **Not varied and
therefore not bounded:** wall-clock date, hostname, user name, filesystem
ordering, JDK build, locale beyond `LC_*`.

The instrument was put under a mutation control on 2026-09-07 rather than
trusted. Single-site controls survive because method order is fixed twice
independently; the two-site control gives 10 variations in 20 builds. See
`evidence/2026-09-07-ac2-determinism-control/`.

## AC9 — what the allowlist does not do

The child environment is an allowlist of 17 names, so a credential must be
named in the allowlist to pass. This bounds **environment** inheritance. It
is not a network control: the `sandbox-exec` profile is the only thing
restricting sockets, and it is macOS-only. Off macOS the wrapper errors
rather than skipping, which is the correct failure direction, but it means
AC9's evidence is macOS-only. JDK 25 has no SecurityManager, so there is no
in-process confinement to fall back on.

## The scope AC1 and AC3 actually cover

Twelve of the fifteen exports of the valid v1 corpus bundle are **refused**,
not compiled, because their forms are outside R4.1's seven admitted ones.
That is ADR 0009's corpus-bounded scope working as specified, not a defect.
It does mean the green suite covers three exports end to end, and no reader
of a test count should infer bundle-wide coverage. `test_corpus_lower.py`
walks all fifteen and asserts the split: 3 lower, 12 refuse by a named rule,
0 crash.

## AC4 — what the audit found and what it leaves open

`estimate_pool` under-counted two encodings the emitter genuinely produces:
`ldc2_w` CASE tags (two pool entries each) and `ldc CONSTANT_Integer` slot
indices past the `sipush` range. At 23 tags the estimate was 72 against an
actual 73; a 300-arg jump over high slots was short by 567. Either lets the
planner pack a shard that overflows at emit time, which is exactly what AC4
forbids. Both are fixed from the encodings and both controls were observed
failing. See `evidence/2026-09-07-ac4-estimator-bound/`.

The verdict is PASS-WITH-BOUND, not PASS: ~40 enumerated forms bound the
defect rate at ~3/40. The minimum code margin is 11 bytes, at `RETURN 0` —
thin enough that a later change could erase it without any test noticing.

## AC10 — where it stands

Two independent reviews on different axes returned five HIGHs between them.
Running one reviewer would have found at most three; neither axis subsumes
the other, and neither found the other's findings.

**JVM axis, both fixed at `1c6c1990`:** a case-fold class collision that
silently swaps compiled code between two legal Haskell module names, and an
unbounded `methods_count`. Both fixed by refusing, not by adding capability.

**Security axis, repair 7 in flight:** the F7 credential control cannot fail;
`Case.bound` is discarded on the branching path and returns a wrong value;
`_terminates` breaks the shard chain silently.

The security review also returned 7 MEDIUMs. Three of them — a forgeable
`Admitted` token, an export check that ignores `status`, and a `Loader` that
guards classes rather than the loader — are governor-owned questions about
the admission and loading boundaries rather than local bugs, and are recorded
in the review evidence for disposition.

## Reviewing the fixes was worth more than the fixes

The third review looked only at the five repairs and found two HIGHs in
them — one where the repair reproduced the exact defect class it was closing
(the F7 control's new assertion restates the filter's own predicate using the
same constant, so growing the allowlist leaves the suite green), and one
where the peel handles a single trailing fall-through case but not two.

It also caught a governor error: `236b1fc3` graded that residual BOUND on a
structural argument that assumed at most one such case, supported by a sweep
that never placed more than one. That retraction is recorded in
`evidence/2026-09-08-fix-review/`.

Three fixes were verified sound, including the riskiest — `Case.bound`
changed lowering semantics, and determinism survives because `alias()` never
calls `alloc()`, leaving the slot bank's allocation order unperturbed.

The lesson for the completion record: a repair round needs its own review.
Seven HIGHs have now been found in this goal, and two of them existed only
because of fixes for the other five.

## The deliverables beside the criteria

Goal 0004's **Deliverables** list names seven items. Five have no code in the
tree and were dispositioned nowhere until Fable's review pointed at them: the
**dispatcher**, the **info/shape table**, the **fiber result-bank skeleton**,
the **minimized failure bundle**, and the **disassembler**.

This ledger tracked the ten acceptance criteria and stopped looking at the
list beside them. The criteria are what the goal says decide completion, but
a deliverable that is absent and unmentioned is not thereby out of scope —
it is untracked, which is worse, because nothing forces a decision about it.

Disposition, so each is now a decision rather than an omission:

| deliverable | state | disposition |
|---|---|---|
| JVM IR, lowering, class layout, emitter | present | AC1–AC7 |
| symbol/link manifest and diagnostics | present | AC5 |
| deterministic splitting/sharding | present | AC4 |
| verification pipeline | present | AC3 |
| **dispatcher and block-method ABI statuses** | absent | the ABI freeze specifies it; `ir.py` declares the shape uncovered. No AC tests it. **Goal 0005**, which is the first goal whose semantics need dispatch |
| **info/shape table, fiber result banks** | partial — `Bank` exists, no info/shape registration | AC6 covers the `<clinit>` constraint on it; registration itself is **Goal 0005/0006** work |
| **lowered-IR/class dump and minimized failure bundle** | absent | a diagnostic aid, not a correctness surface. `inspect_sizes` and `javap` covered every investigation in this goal. **Deferred with no dependant**, and recorded so a later goal can claim it rather than rediscover the gap |

Two of these — the dispatcher and info/shape registration — are entry
conditions for Goal 0005 alongside the loader gap, not silent carry-over.

## Repair-introduced defects, counted

Four of this goal's defects were introduced by repairs for other defects, and
a fifth by a review-driven consolidation:

| introduced by | defect |
|---|---|
| repair 7 (`Case.bound`) | a fresh binder colliding with an alt's unbox binder began refusing (LOW-E, deliberate, kept) |
| repair 7 (`_terminates`) | left the Java twin unrepaired — became Fable's HIGH-A |
| repair 8 (credential control) | replaced a vacuous control with a suffix enumeration that missed `VAULT_SECRET_ID` |
| repair 10 (sandbox paths) | HIGH-H: an enumeration of four paths with two vacuous controls, aimed by the wrong home |
| the twin consolidation | MEDIUM-J: a per-binding invariant applied to a whole class, refusing a legitimate module layout |
| the governor's join rule (`2a302950`) | HIGH-M: the rule guarded `check_plan` while `emit_block` walked past it, so the block the test refuses emitted and ran wrong |

This is the number worth carrying into Goal 0005. The defect rate in *fixes*
is not lower than in the original code, and in this goal it was not obviously
lower at all. Two mechanisms caught these, and neither was the test suite
passing: an adversarial review that read only the repairs, and a mutation
control run against the specific claim a fix made.

The governor's own share is recorded rather than attributed elsewhere: the
`Emit.java` DENY lists that let HIGH-A survive two rounds were mine, the
consolidation that caused MEDIUM-J was mine, and the "the rule generalises"
and "the planner and its checker no longer both have to be right" claims were
mine and both wrong.

## Declared: two instrument gaps from review 4

Freeze §2 requires an undeclared gap to be declared or closed. Both are being
closed in repair 15; until it lands they are declared here.

* **`jump_targets` nesting.** Removing the `OpCase` descent from the
  iterative `jump_targets` leaves the whole suite green. Nothing exercises a
  JUMP nested inside a CASE alt. The failure is loud
  (`IllegalArgumentException: unknown join k`), so the artifact is sound —
  but repair 13 rewrote that function and left it unwatched.
* **The `/Users` deny is inert.** Deleting it fails only a string-presence
  assertion; a real path reads `fail` with or without it, because
  deny-by-default already covers it. It defends only against a future allow,
  and an allow appended *after* it is caught by nothing — which is the
  plausible change, since AC9's bound already names a non-nix JDK under
  `$HOME`.

## What is not covered by any completion verdict

Review 4's clean-code finding is pinned at `107e8eda`. **Repair 14** (write
bounding, `19743294`) and **repair 15** land after it and are not covered.
This goal's own record says a repair round needs its own review, and that
applies to the repairs that follow a clean verdict as much as to the ones
before it.
