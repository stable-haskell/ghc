<!-- SPDX-License-Identifier: Apache-2.0 -->
# Every timing measurement of 2026-09-06 was taken on a fully saturated machine

## The fact, established

Ten orphaned busy-loop processes were found running on this ten-core machine:

    pid 58811,58813,58815,58816,58817,58818,58819,58820,58821,58822
    command   (while :; do :; done)
    etime     18:15:19
    ppid      1          <- orphaned; the spawning shell exited long ago
    load avg  42.77 / 41.67 / 42.07

They are the contention arm of an FFI spike:

    cd spikes/ffi
    for i in 1 2 3 4 5 6 7 8 9 10; do (while :; do :; done) & done
    HOGS=$(jobs -p | tr '\n' ' ')
    OUT=$(make repeats-release N_REPEATS=50 2>&1); RC=$?
    for p in $HOGS; do kill $p 2>/dev/null; done

**The cleanup never ran, or ran against the wrong PIDs.** `jobs -p` in that
context did not yield the subshell PIDs, so `kill` silently matched nothing —
`2>/dev/null` hid the failure. One busy-loop per core, deliberately, and then
they were never stopped.

Killed at 2026-09-07 01:35. Immediately after: **0 processes in R state, top
CPU consumers at 0.0%.** The load average was the hogs.

## The window, and what falls inside it

Running for 18h15m to 01:35 on 2026-09-07 means they started about
**2026-09-06 07:20**. Every timing-sensitive evidence directory in Goal 0003
was committed inside that window:

    2026-09-06-h8-reproducible               2026-09-06 16:16:17 +0900
    2026-09-06-flake-rates                   2026-09-06 18:19:09 +0900
    2026-09-06-cache-retarget-feasibility    2026-09-06 21:58:34 +0900

So did every `make ready`, `make check` and suite run of that day, and the
wall-clock numbers in the completion draft and AC-STATUS.

## The anomaly that was already in the data

`2026-09-06-flake-rates` records `usagefile_drvpath`, a `nix-store` call under
a 120 s limit:

    isolated:    min 32.5 s, median 85.4 s, max 120.2 s, 2/28 timed out
    one PASSING draw:  118.6 s
    under adapter-tests load:  0/30, and FASTER -- median 71 s

**More load, faster.** That result is anomalous on its face and was recorded
without being flagged as such. It is what you expect when the "isolated"
baseline is not isolated: those draws were competing with ten busy-loops for
ten cores, and a median of 85 s for a `nix-store` query is implausible on an
idle machine.

## What is established and what is NOT

**Established:** the hogs ran; they were orphaned; they saturated all ten
cores for 18 hours; the measurements above fall inside that window; and the
"isolated" arm of the flake study was not isolated.

**NOT established, and deliberately not claimed:** that the two timeouts were
*caused* by the contention. That is the obvious hypothesis and the data fits
it, but this project's rule is to investigate rather than speculate, and no
re-measurement has been taken. Recorded as **UNRESOLVED**.

**Not re-measured yet, on purpose.** An AC10 review is running gates on this
machine right now. Re-measuring during it would reintroduce exactly the
confound this document describes, which is the mistake being reported.
Re-measurement waits for an idle machine.

## What to re-measure, and the falsifiable prediction

Re-run the `usagefile_drvpath` draw at load ~0. If contention was the cause,
the median falls well below 85.4 s and 0/28 time out. If the median stays near
85 s, the 120 s limit is genuinely marginal and the flake is real.

Either outcome is worth having. The present position — a 120 s budget justified
against a distribution measured under 10x contention — is not.

## What this does not touch

Correctness results are unaffected: exit codes, digests, mutation kills and
survivals do not depend on CPU load. This concerns wall-clock numbers only,
and the conclusions drawn from them: the 120 s budget, the flake rates, and
any "intermittently red on nix subprocess timeouts" claim.
