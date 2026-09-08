<!-- SPDX-License-Identifier: Apache-2.0 -->
# R06 — the fixture correction is prepared but its consequence is UNMEASURED

## What was attempted, and why neither run is evidence

**Attempt 1 (broad).** A full `unittest discover` over `backend/tests`, piped
to `tail -5`. Two project hazards in one command: it hid progress, and the
notification's `exit code 0` was **`tail`'s** status, not the test process's.
The real summary line read `FAILED (errors=4)`. **The full output was
discarded by the pipe and cannot be reconstructed** — that is a permanent
loss of raw evidence, recorded rather than glossed.

**Attempt 2 (narrow).** The four changed modules plus the execution control,
exit code captured without a pipeline: **rc=1, `Ran 91 tests in 145.159s`,
`FAILED (errors=3)`**. Log retained here as `narrow.log`, exit as
`narrow.exit`.

**Neither run measures the R06 change.** All three errors are
`ImportError`s: the scratch copy contained only `backend/` plus a `.cache`
symlink, and the tests read `patches/ghc/corpus/observed/bundle.txt`,
`patches/ghc/jstg` and `patches/ghc/adapter` at module scope. All three are
**absent** from that copy. A cache symlink is not a source export.

So the errors are a harness defect of my own making. **No test or threshold
change is justified by them**, and they say nothing about whether correcting
the four fixtures breaks anything.

## Retry budget — consumed, not reset

Both attempts are infrastructure attempts on unchanged semantic code. The
default allowance is **one per slice**, and it is spent here as it was for
the gate. I am **not** launching a third attempt, and I am **not** resetting
the slice counter. Raising the allowance requires a committed goal revision
made beforehand — an operator act.

## The prepared change

Four fixtures build `swapTup` as `(SlotRef("us0"), SlotRef("us1"))` —
identity — where `Sentinel.hs:22-25` swaps: `test_corpus_lower.py:89`,
`test_lower.py:85`, `test_admit.py:31`, `test_emit.py:38`. The correction is
mechanical: swap the two arguments. `test_execute.py:152` already has the
swap form, which is why the suite currently contradicts itself.

## The plan for a valid verification, when the budget question is resolved

1. Export a **complete immutable tracked tree**: `git archive <commit> | tar
   -x` into a fresh directory. Not a `backend/`-only copy, and not a symlink
   into the live `.cache`.
2. Confirm the inputs exist before running: `patches/ghc/corpus/observed/
   bundle.txt`, `patches/ghc/jstg`, `patches/ghc/adapter`. A run that cannot
   import its fixtures is not a result.
3. Apply the four-line correction there.
4. Run the four changed modules **plus** `test_execute`, with the exit code
   captured without a pipeline and the **full** log retained.
5. Report which tests change behaviour. The interesting outcome is any test
   that passed with the identity form and fails with the swap — that would
   name precisely what the wrong transcription was silently validating.

Until that runs, R06's consequence is **UNRESOLVED**, and the ledger says
declared-not-closed on that basis.

## The exact patch and the command that would verify it

`r06-swaptup.patch` in this directory: four corrected lines, one per file —
`test_corpus_lower.py`, `test_lower.py`, `test_admit.py`, `test_emit.py`.
Each swaps `(SlotRef("us0"), SlotRef("us1"))` to
`(SlotRef("us1"), SlotRef("us0"))`, matching `Sentinel.hs:22-25` and
`test_execute.py:152`.

**Required inputs, asserted present before the run** — their absence is why
both prior attempts produced ImportErrors rather than results:

    patches/ghc/corpus/observed/bundle.txt
    patches/ghc/jstg/
    patches/ghc/adapter/

**The verification, once the budget question is resolved:**

    git archive <commit> | tar -x -C "$EXPORT"      # complete tracked tree
    cd "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$p" || { echo "MISSING $p — not a valid export"; exit 2; }
    done
    git apply r06-swaptup.patch
    timeout 600 python3 -m unittest \
      backend.tests.test_corpus_lower backend.tests.test_lower \
      backend.tests.test_admit backend.tests.test_emit \
      backend.tests.test_execute > narrow.log 2>&1
    echo "$?" > narrow.exit          # no pipeline; tail's status is not the suite's

**The interesting outcome** is any test that passed with the identity form
and fails with the swap. That would name exactly what the wrong
transcription was silently validating — which is the question R06 poses and
neither attempt answered.
