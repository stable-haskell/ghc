<!-- SPDX-License-Identifier: Apache-2.0 -->
# Budget revision — the exact goal amendment, and the exact runs

## The amendment, stated as text to be committed BEFORE any run

This proposal does **not** itself raise the cap. `RESOURCE-BUDGETS.md`
requires a committed goal revision made beforehand. The exact amendment
asked for, to be added to `goals/0004-jvm-bytecode-backend-kernel.md` under
**Resource budget**:

> Invalidating revision 2 (2026-09-08). The one-infrastructure-retry
> allowance for this goal is raised by **one supervised verification job**,
> spendable only on the sequences named in
> `oracle/0004/evidence/2026-09-08-r20-proposed-revision/BUDGET-REVISION-PROPOSAL.md`.
> It may not be spent on `make ready`, `make check`, or a discovery sweep.
> No acceptance criterion, threshold or classification changes.

Until that text is committed, no run below is authorised.

## Correction to an earlier overstatement

An earlier draft said every prior R06 result was an ImportError. That
overstates what is known. **Three** errors are retained and diagnosed in
`narrow.log` — `test_corpus_lower`, `test_admit` and one in `test_lower`,
all `ImportError` from an export lacking `patches/ghc/{corpus,jstg,adapter}`.
The **broad** run reported `FAILED (errors=4)` and its four tracebacks were
**discarded by the pipe to `tail`**. Those four are unknown, not diagnosed.

## Supervision, common to every sequence

* **One job at a time.** No second heavy job while one runs.
* **Direct child exit captured**, never a pipeline's: `cmd > log 2>&1; echo $? > log.exit`.
* **Full log retained.** No `tail`, no `head`, no truncation.
* **Wall cap 900s**, then `TERM` to the process group, **30s grace**, then
  `KILL`. Watchdog in its own session, excluding its own PID.
* **Cleanup**: the export directory is removed after the log and exit file
  are copied out.
* **Never** `make ready`, `make check`, or `unittest discover`.

## Sequence A — R06 approved only

    EXPORT=$(mktemp -d)
    git archive <commit> | tar -x -C "$EXPORT"
    cd "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$p" || { echo "MISSING $p"; exit 2; }
    done
    git apply "$REPO/oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch"
    nix develop -c timeout 900 python3 -m unittest \
      backend.tests.test_corpus_lower backend.tests.test_lower \
      backend.tests.test_admit backend.tests.test_emit \
      backend.tests.test_execute > r06.log 2>&1
    echo $? > r06.log.exit

The patch lives in the repository, not the export; `$REPO` is the checkout.
The environment is Nix-provisioned, matching how the gate runs.

**Reads as**: any test that passed with the identity fixture and fails with
the swap names what the wrong transcription was validating.

## Sequence B — MEDIUM-R approved only

    # same export and pre-flight
    git apply "$REPO/oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch"
    nix develop -c timeout 900 python3 -m unittest \
      backend.tests.test_sandbox > mr.log 2>&1
    echo $? > mr.log.exit

    # failing control, same export, applied AFTER the green run above:
    #   in backend/tests/test_sandbox.py, inside _sandbox_profile, replace
    #     lines.append(_allow_write_work(scratch))
    #   with
    #     lines.append(_allow_write_work(work))
    nix develop -c timeout 900 python3 -m unittest \
      backend.tests.test_sandbox > mr-control.log 2>&1
    echo $? > mr-control.log.exit

`test_sandbox` was **absent** from the earlier draft of this proposal, and no
mutation control was budgeted — so decision 1 pointed at a run that could not
have verified it. Both are named here.

**Reads as**: the first run must be green. The control must redden
`test_the_trust_anchors_are_not_writable_but_scratch_is` with
`write=ok bytes=1` and a changed `Launch.class` SHA256, and redden
`test_profile_does_not_allow_slash_or_all_tmpdir`. If the control stays
green, the regression does not test what it claims.

## Sequence C — both approved

Sequence A, then Sequence B, in that order, in **separate** exports so
neither patch's failures are attributed to the other. Four runs, still one
at a time, still one job of budget: the cap counts the authorisation, not the
process count, and every run is bounded and logged.
