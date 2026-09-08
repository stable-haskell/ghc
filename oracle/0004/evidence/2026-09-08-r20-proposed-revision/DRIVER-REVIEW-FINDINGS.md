<!-- SPDX-License-Identifier: Apache-2.0 -->
# The driver cannot produce a trustworthy verdict — six HIGH

First depth review of `run_bounded.py` (832 lines), the largest artifact never
examined at this level. Findings marked **[verified]** were checked by me
against source, or measured on this machine.

**Bottom line: do not approve the budget revision yet.** The one sequence that
can report PASS does so on exit codes alone; the two sequences that carry
sensitivity evidence cannot report PASS at all.

---

## HIGH 1 — the mutation control can never be satisfied. **[verified by measurement.]**

`_verbose_ok` requires the pass on one line:
`^{name} \([^)]*\) \.\.\. ok$`. But `unittest -v` uses
`TextTestResult.getDescription`, which returns
`'\n'.join((str(test), doc_first_line))` when the method **has a docstring** —
and `GREEN_TEST` has one (`backend/tests/test_sandbox.py:948`), which the mr
patch does not touch.

Measured on this machine, for a test with that exact docstring:

    'test_profile_does_not_allow_slash_or_all_tmpdir (__main__.T.test_...)'
    'Allow-/ is how /var/folders stayed readable. It must not return. ... ok'
    _verbose_ok regex matches: False

So a cleanly passing green control classifies as `ok-names-another-test`,
`CONTROL_CONTRACT` demands `"ok"`, the run is voided, and **sequences B and C
cannot return 0 under any circumstances.** The only path carrying real
sensitivity evidence is dead, and it fails through the same channel as a
genuine control breach — an operator would burn the authorised run to learn
nothing.

**Why my own tests missed it.** `driver-selftest/test_classify.py` has 17
cases, several covering exactly this branch. Every fixture used
`f"{G} (m.C.{G}) ... ok"` — the form unittest emits only when there is **no
docstring**. The suite encoded my assumption about the output format rather
than the format. That is the defect class this project has hit fifteen times:
a test restating its own premise.

The obvious loosening is also wrong: a substring search for `... ok` would
match the *docstring* line of any test, reopening the "a pass must be THIS
test's pass" hole the code exists to close. The predicate has to handle the
two-line form.

## HIGH 2 — sequence A reaches PASS on an exit code alone. **[verified.]**

The mutation control is gated on `seq in ("B", "C")`, so for sequence A the
entire basis for `return 0` is `step.rc == 0` and `step.state == "completed"`.
**[verified]** `suite-{tag}` appears only at `:736`, `:740`, `:743`, `:745` —
the 600s log is written and **never parsed**. No `Ran N tests`, no count, no
skip check.

Reachable wrong-PASS states: a collection of **zero tests** prints `OK` and
exits 0; a fully `@unittest.skip`ped module exits 0. `classify` treats skips
as non-passes for the control, but the suite path has no such rule.

## HIGH 3 — the patch is never verified to have changed anything.

`apply_patch` checks `git apply --check` then `git apply`. Neither establishes
that the tree changed: a zero-byte patch, or one whose hunks are all context,
exits 0 from both. Nothing afterwards diffs the export, hashes a touched file,
or records `--numstat`.

**Combined with HIGH 2: sequence A can report PASS for a run in which no
patch content was applied and no test was executed.**

Related: the driver pins module names, test names and the mutation string as
constants, but pins **no expected patch digest** — it hashes whatever the argv
pointed at. The evidence cannot show the *approved* patch was the one
verified, only that some patch was, self-consistently.

## HIGH 4 — the AUTHORIZED gate does not do what the docstring claims. **[verified.]**

The docstring says it refuses to start "unless an `AUTHORIZED` file exists in
the output directory naming the approved revision". **[verified]** the code
reads `args.out.parent / "AUTHORIZED"` — the *parent* — and `auth.read_text()`
is used at exactly one place, `:709`, where it is copied into the manifest and
**never compared to anything**: not the revision, not the sequence, not the
commit, not the patch digests.

One approval therefore authorises every sibling attempt directory, for any
sequence, any commit, any patches, unlimited times. The file is never
consumed, though this repo's own convention elsewhere is `AUTHORIZED.consumed`.

## HIGH 5 — `Registry._persist` runs outside the lock; a stale-clean ledger is reachable.

`add` and `drop` mutate under the lock and call `_persist()` **after releasing
it**, from both the main thread and the `Reaper` thread, writing a **fixed**
temp path. Interleaving: the Reaper serializes `{}` after dropping B; the main
thread adds A and publishes `{A}`; the Reaper then replaces it with the stale
`{}`. The ledger now says no live groups while A is alive — and if the
controller is KILLed there, the external reaper reads CLEAN. That is verbatim
the outcome the class comment calls "worse than no ledger at all", and nothing
enters `publish_failures` because nothing failed.

Same window also yields a torn write (both threads truncating the same temp
path) and a `RuntimeError: dictionary changed size during iteration`, which is
**not** an `OSError` and so escapes the handler, killing the Reaper thread
mid-loop.

## HIGH 6 — sequence C is over-committed against its own budget. **[verified.]**

Admission is per-step, never per-plan. Sum of `need_s` for C:
30 + (120+120+60+60+600) + (120+120+60+60+600) + 300 + 300 = **2550s** against
`TOTAL_BUDGET_S = 2400`. Over by 150s. A run whose steps approach their
allowances is admitted all the way to `suite-mr` and refused at the first
control test — 35 minutes spent, verdict VOID.

Also: `CLEANUP_BUDGET_S` is not reserved out of the aggregate, and
`hard.rearm` *extends* past the deadline; and `reap_group`'s post-step calls
sit outside `require` entirely, with a per-group worst case near 90s because
each grace iteration runs a census.

## MEDIUM, in brief

* **7** — the bounded-cleanup block can be skipped at its first statement and
  still publish `"leftover_groups": []`, an affirmative clean claim it did not
  establish. `setitimer` is one-shot, so the final status write runs unarmed.
* **8** — `child_env` passes `HOME`, so every `git` call reads `~/.gitconfig`:
  `apply.whitespace` can silently rewrite applied content, and `git archive`
  honours `export-ignore`/`export-subst`. The exported tree is not provably
  the commit's tree.
* **9** — `TMPDIR` is passed to the module under test, and `SandboxTests`
  derives `self.work` from `tempfile.mkdtemp()`; the green control asserts on
  those very path substrings. **The control's outcome is a function of the
  operator's environment**, which the driver neither pins nor records.
  `PYTHONHASHSEED`, `PYTHONNOUSERSITE`, `PYTHONDONTWRITEBYTECODE` unset.
* **10** — the mutation rewrites a **test-local** helper the patch itself
  added, so the control shows the new assertions are coupled to the new
  fixture, not that they would catch a regression in the shipped system.
  `SENSITIVE` is a stronger word than the experiment supports.
* **11** — `mkdir`/`bind`/`reaper.start()` sit outside the `try`; an
  uncaught `FileExistsError` exits 1, which the wrapper maps to
  **FAIL-IMPLEMENTATION**. Setup failure reported as a test failure.
* **12** — `reaper.stop()` joins with a 30s timeout and discards the result;
  a fired Reaper's worst case is ~90s, so `stop()` routinely returns while the
  thread is still signalling, racing the main reap loop over the same pgids.
* **13** — the only checks that the mutation landed and that the driver will
  not signal its own group are `assert` statements, which vanish under `-O`.
* **14** — `census` bypasses every stated invariant: no `child_env`, no new
  session, no registry entry, no `Deadline`, not routed through `run_bounded`
  despite the module docstring saying every subprocess is.
* **15** — `exports_kept` is `[] if removed else …`, so a partial cleanup
  denies that retained evidence exists.

## The answer to the question that matters

**Yes, there is a path on which this driver reports PASS incorrectly.**
Sequence A: an unmodified tree running a suite that executed nothing is
reported PASS. And sequences B and C — the ones with a sensitivity control
behind them — cannot report PASS at all.

So the only sequence this driver can currently pass is the one with **no
sensitivity evidence behind it**.

## What this means for decision 4

**The budget revision should not be approved in its current form.** Approving
it would spend the authorised run on a driver that either cannot pass (B, C)
or can pass without establishing anything (A). The measurement Fix-1 needs is
separate and much smaller; it does not require this driver at all.

Reviewing before running was the right call, and this is the evidence for it:
none of these six would have been visible in a green run, and several would
have produced a confident wrong verdict.


---

# Disposition after acting on the findings

## HIGH 1 — CLOSED, with its root cause fixed

`_verbose_ok` now matches both shapes `unittest -v` emits. The root cause was
the fixtures, not the parser: all 17 hand-written cases used the no-docstring
form, so the suite encoded my belief about the format.
`driver-selftest/test_classify_real.py` generates its fixtures by running
unittest in-process. A generated fixture cannot encode a belief about a
format.

## HIGH 2 — CLOSED

`suite_outcome()` reads the suite log and `main` consumes it.
`driver-selftest/test_suite_outcome.py`, 5 cases against generated output, all
passing. Two of them **exit 0 while being wrong** — a zero-test collection and
a fully-skipped module — which is precisely the wrong-PASS state. `rc == 0` is
no longer sufficient for a sequence-A pass.

## HIGH 3 — **DOWNGRADED to MEDIUM. Both of its stated mechanisms are refuted
by measurement.**

The finding claimed "a zero-byte patch, or one whose hunks are all context,
exits 0 from both [`--check` and apply]". Measured on this machine:

* empty patch → `git apply --check` **rc 128**, `git apply` **rc 128**;
* all-context hunk → **rc 128** (git rejects it as corrupt).

So neither applies cleanly, and the specific wrong-PASS path — "sequence A can
report PASS for a run in which no patch content was applied" — **is not
reachable by either route the finding named.** The review reasoned statically
and was wrong about git's behaviour here.

What survives is the weaker, real point: nothing *verifies* the post-condition,
so the driver relies on git's rejection rather than establishing the tree
changed. That is a missing check, not a reachable false PASS. Recorded as
MEDIUM and not patched, because a patch would add a `git apply --numstat` call
and two hashing passes to defend against a state no one has shown to exist.

**Correcting the headline:** the earlier claim that "an unmodified tree running
nothing reports PASS" was two claims joined. The *running nothing* half is real
and now closed (HIGH 2). The *unmodified tree* half rests on HIGH 3 and does
not hold.

## HIGH 4 — CLOSED

The gate now requires the approval to **name what it approves**: the file must
contain `sequence=<A|B|C>` and `commit=<the argv commit>`, or the run is
refused with rc 3. Previously it tested only that the file existed, in the
parent directory, and copied its contents into the manifest without comparing
them to anything — so one approval covered every sibling attempt directory,
for any sequence, commit and patch pair, without limit.

## HIGH 5 — CLOSED

Serialise, write and replace now all happen under the caller's lock, the temp
name is unique per call, and the handler catches `BaseException` rather than
`OSError` — a serialisation error is not an `OSError` and used to escape it
entirely, killing the Reaper thread mid-loop. `Registry.add` refusing our own
pgid is now a `raise`, not an `assert`, so it survives `-O`.

`driver-selftest/test_registry_concurrency.py`: 1000 concurrent add/drop pairs
across two threads, **5243 locked comparisons, zero mismatches**, no publish
failures, no leftover temp files.

*A note on the test.* Its first version read the published file and the
in-memory truth at **different instants** and reported a stale-clean publish
that did not exist. Reading both under the lock the publish holds is what
makes the comparison meaningful. That is the third time today a test encoded
an assumption rather than the property — the others being the classifier
fixtures (HIGH 1) and my `git apply` demo (HIGH 3).

## HIGH 6 — CLOSED, and it changes the answer for sequence C

`plan_need()` computes the whole sequence's worst case and `main` refuses an
inadmissible plan **before spending anything**, with cleanup reserved out of
the aggregate rather than extending past it:

| sequence | needs | admissible (2400 − 180) | result |
|---|---|---|---|
| A | 990s | 2220s | admitted |
| B | 1590s | 2220s | admitted |
| **C** | **2550s** | 2220s | **REFUSED at admission** |

**Sequence C is not runnable under the proposed budget.** It was previously
admitted through both suites and refused at the first control test, ~35
minutes in, for a VOID. Now it refuses immediately and says why.

## Decision 4 — what to approve, revised

The proposal asks for sequence C ("both, in separate exports"). **C does not
fit.** The options are: raise the aggregate above ~2730s (2550 + 180), or
authorise A and B as two separate jobs, each of which fits comfortably. That
is an operator choice, not mine — but the proposal as written cannot be
executed even with a perfect driver.
