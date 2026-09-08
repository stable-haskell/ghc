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

## Supervision — one aggregate deadline, not per-run caps

**The job is one aggregate wall deadline, not "any number of separately
capped runs".** An earlier draft put `timeout 900` on each invocation and
called that a single bounded job; three invocations under independent 900s
caps is up to 2700s of work plus export and Nix startup, which is not what
"one job" means. The amendment asks for one deadline covering everything.

* **Aggregate deadline: 2400s**, measured from driver start and covering
  `git archive`, `nix develop` startup, every invocation in the sequence,
  and cleanup. Not per-run.
* **Invocation count**: Sequence A = 1, Sequence B = 2 (green run, then the
  control), Sequence C = 3. An earlier draft said 4; that was arithmetic I
  did not check.
* **Enforcement**: an out-of-session watchdog sends `TERM` to the driver's
  process group at the deadline, waits **30s**, then `KILL`. The watchdog
  runs in its own session and excludes its own PID — both defects were hit
  earlier in this session.
* **Child exit** captured directly, never a pipeline's.
* **Full logs retained.** No `tail`, no truncation.
* **Offline**, with the declared sanitized child environment.

## The driver — the actual command, unexecuted

    #!/bin/sh
    # run_bounded.sh SEQ COMMIT REPO OUT   — enforces the stated behaviour.
    set -e
    SEQ=$1; COMMIT=$2; REPO=$3; OUT=$4
    mkdir -p "$OUT"
    EXPORT=$(mktemp -d "$OUT/export.XXXXXX")
    git -C "$REPO" archive "$COMMIT" | tar -x -C "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$EXPORT/$p" || { echo "MISSING $p" >"$OUT/preflight.fail"; exit 2; }
    done
    # The patch comes from the EXPORT, which is the pinned immutable tree --
    # not from the mutable checkout, which may move between now and the run.
    cd "$EXPORT"
    case "$SEQ" in
      A) git apply oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch ;;
      B) git apply oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch ;;
    esac
    sh "$REPO/scripts/seq_$SEQ.sh" "$EXPORT" "$OUT" &
    DRIVER=$!
    echo "$DRIVER" > "$OUT/driver.pid"
    # watchdog: own session, excludes itself, one aggregate deadline
    python3 - "$DRIVER" 2400 30 "$OUT" <<'WD' &
    import os,sys,time,signal
    os.setsid()
    pid,dl,grace,out=int(sys.argv[1]),int(sys.argv[2]),int(sys.argv[3]),sys.argv[4]
    t0=time.time()
    while time.time()-t0 < dl:
        try: os.kill(pid,0)
        except OSError:
            open(out+"/watchdog.status","w").write("finished-before-deadline\n"); sys.exit(0)
        time.sleep(5)
    open(out+"/watchdog.status","w").write(f"DEADLINE {dl}s EXCEEDED\n")
    try: os.killpg(os.getpgid(pid),signal.SIGTERM)
    except OSError: pass
    time.sleep(grace)
    try: os.killpg(os.getpgid(pid),signal.SIGKILL)
    except OSError: pass
    open(out+"/watchdog.status","a").write("cancelled-by-timer\n")
    WD
    wait "$DRIVER"; echo "$?" > "$OUT/driver.exit"

Each `seq_*.sh` runs its invocations in order under
`nix develop -c`, writing `<name>.log` and `<name>.exit` per invocation.

## Cleanup — prove, then remove

Cleanup does not run on failure. In order: confirm no process remains in the
driver's group; copy every `.log`, `.exit` and `watchdog.status` out of
`$OUT`; **only then** remove the export, and **only if every invocation
succeeded**. A failed or cancelled run keeps its export intact — diagnosing
it needs the tree it ran against, and both prior R06 attempts were
undiagnosable partly because their inputs were gone.

## Sequence A — R06 approved only

    EXPORT=$(mktemp -d)
    git archive <commit> | tar -x -C "$EXPORT"
    cd "$EXPORT"
    for p in patches/ghc/corpus/observed/bundle.txt patches/ghc/jstg \
             patches/ghc/adapter; do
      test -e "$p" || { echo "MISSING $p"; exit 2; }
    done
    git apply oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch   # from the EXPORT
    nix develop -c python3 -m unittest \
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
    git apply oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch   # from the EXPORT
    nix develop -c python3 -m unittest \
      backend.tests.test_sandbox > mr.log 2>&1
    echo $? > mr.log.exit

    # failing control, same export, applied AFTER the green run above:
    #   in backend/tests/test_sandbox.py, inside _sandbox_profile, replace
    #     lines.append(_allow_write_work(scratch))
    #   with
    #     lines.append(_allow_write_work(work))
    nix develop -c python3 -m unittest \
      backend.tests.test_sandbox > mr-control.log 2>&1
    echo $? > mr-control.log.exit

`test_sandbox` was **absent** from the earlier draft of this proposal, and no
mutation control was budgeted — so decision 1 pointed at a run that could not
have verified it. Both are named here.

**Reads as**: the first run must be green. The control must redden
**`test_the_trust_anchors_are_not_writable_but_scratch_is`** — and only that
test. `test_profile_does_not_allow_slash_or_all_tmpdir` builds a profile
with **no** `write_scratch`, and the mutation changes the grant only inside
`if write_scratch is not None`, so that test stays **GREEN**. An earlier
draft claimed it would redden; that was wrong.

The regression captures both anchor SHA256s **before** its first assertion,
so a red result reports the changed hash rather than stopping at the
write-status check — without that ordering, a failure would not establish
that the anchor changed.

## Sequence C — both approved

Sequence A, then Sequence B, in that order, in **separate** exports so
neither patch's failures are attributed to the other. **Three** invocations
(1 + 2), one at a time, under the single 2400s aggregate deadline: the cap counts the authorisation, not the
process count, and every run is bounded and logged.
