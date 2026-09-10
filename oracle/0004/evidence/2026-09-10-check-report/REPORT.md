<!-- SPDX-License-Identifier: Apache-2.0 -->
# `make ready` is green, and the owed gate rerun is discharged

    make check-report   18/18 passed, 0 failed        rc=0
    make ready          scaffold and spike gates      rc=0

Both exit codes captured into `.exit` files without a pipeline. Logs retained.

## What this changes

**The full gate passes.** `oracle/0004/AC-STATUS.md` and
`PATH-TO-COMPLETION.md` have said since 2026-09-08 that the gate is rc=2 with
an open failure in `tests/provenance/test_d9c_p0_slice2_stable_supervisor`.
That was true of the 2026-09-08 frozen-tree run. It is not true of this run:
`d9c-attribution-probe-check` PASSED, and
`test_identity_verification_failure_enriches_exact_proc` is `ok` at
`ready.log:2149-2150`. Zero `FAIL:` or `ERROR:` lines in the whole log.

**The owed gate rerun is discharged.** `AGENTS.md:31` requires, after the
metadata-only history correction that stripped eleven forbidden
`Claude-Session:` trailers, that the gates be rerun. `make ready` **is** the
gates — `spikes-build-check check review-status resources`. rc=0. That
obligation has been recorded as OWED and UNEXECUTED since 2026-09-08 and is now
executed, with artifacts.

**The resource hold was not the blocker it was taken for.** Measured before
each run: 63% then 58% physical memory used against a 70% soft incident, and
**0 KiB/s marginal paging** over a 5-second window. The 84% swap figure that
justified the hold is accumulated residue over 30 days of uptime, not active
thrashing — a cumulative counter read as a rate.

## What it does NOT change

**The mode-1 failure is still OPEN, and this run is one draw.** `make ready`
contains `d9c-attribution-probe-check`, which contains the intermittent
`retain_incomplete` failure whose mechanism is recorded at
`evidence/2026-09-10-mode1-mechanism/`. Its rate has been estimated at ~12% at
the gate and 2/8 in isolation. **A green run is the majority outcome at that
rate.** This is therefore evidence that the tree can pass, not that it passes
deterministically.

Draws on record today, all clean: 12 of the two-module gate invocation
(`evidence/2026-09-10-mode1-mechanism/DRAWS.md`), 25 probe attempts, 1
`check-report`, 1 `ready`. **That is 0 failures in 39 draws, which bounds the
rate at ~3/39 ≈ 8% and establishes nothing about zero.** Nothing was changed
that would move the rate; the mechanism — a race against the reaper drain
loop — is untouched.

Treating this as "the gate is fixed" would be the fourth instance of an error
this investigation has already made three times: 0/8 called excluded, 0/32
called never-reproduces, and 12/12 today.

**The seven repository-wide HIGHs are untouched.** They are not gate failures;
`make check` never tested them. They still block Goal 0005's reconciliation
gate and are the subject of the proposed Goal 0021.

## Spike gates

Fourteen spike verdicts, all PASS: `JVM-001`..`JVM-006`, `DEAD-001`..`DEAD-008`.
Note `DEAD-*` passing does **not** clear R05: R05 is a defect in
`DeadlockPass`'s composition that its own suite does not observe, which is why
it was found by external review rather than by this gate.

## Method

    timeout --kill-after=120 3000 make check-report > check-report.log 2>&1
    echo $? > check-report.exit
    timeout --kill-after=180 3300 make ready > ready.log 2>&1
    echo $? > ready.exit

Run from the MAIN tree at `0a84d185`, not a worktree or scratch export.
