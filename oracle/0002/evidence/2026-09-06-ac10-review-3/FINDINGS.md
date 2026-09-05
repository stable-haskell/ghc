# Goal 0002 AC10 — THIRD independent review

Read-only review at `59d9f640`, briefed that the REPAIRS were the likely site of
the next defect. Verdict returned: **AC10 cannot be marked satisfied** — no
CRITICAL, one HIGH (R1).

Supervisor status: R1, R3, R4 CONFIRMED and FIXED. R2, R7 were accurate
criticisms of the RECORD and are corrected. R5, R6, R8 accepted as LOW and
disclosed.

## R1 — HIGH. `ccall`/`prim` heads were invisible

`PRIMOP_TOKEN` requires a `#`, so an `StgOpApp` spelled as a foreign or prim
call produced no token at all. Confirmed:

    \r [x] ccall stg_unpackClosurezh [x];  -> ACCEPT, forms=[]
    \r [x] prim  stg_unpackClosurezh [x];  -> ACCEPT, forms=[]

`stg_unpackClosurezh` is the same RTS closure-inspection entry `unpackClosure#`
reaches, and is reachable from ordinary Haskell via `foreign import prim`.

**This was named in review 1** under F1 ("Also invisible: ... `ccall
stg_unpackClosurezh`"), and F1 was recorded CLOSED without covering it. The
miss is the supervisor's: a finding was marked closed against part of its
content. `FOREIGN_HEAD` now classifies `ccall`/`prim` labels through the same
allow/deny path, with an empty allowlist so an unlisted label is refused as
`unclassified-foreign-call`.

## R3 — MEDIUM, but a live false-REFUSE introduced by the H3 fix

`BINDER_META` was a fixed KEY LIST missing `InlPrag=` — a real key, present
three times in this repo's own `C2Data-stg.txt`. Once H3 removed the `::`
exemption, any `#`-suffixed binder carrying an unlisted key read as an
application, and a type application registered too:

    :: GHC.Internal.Prim.Array# [GHC.Internal.Types.Int]  -> REFUSE

A key list is the same shape as the F4 denylist, so the rule is now structural:
STG argument lists are bare atoms, binder info is `key=value`. The type
exemption is restored over the SIGNATURE REGION only — from a `::` to the first
`=` or binder-info bracket — which still exposes H3's own case, where the deny
form follows the `=`.

## R4 — MEDIUM, and the proposed fix was inverted

`check_disabled` tested product EXISTENCE only; a product stamped 1970 beside a
fresh exit file passed.

The review proposed `product mtime >= exit mtime`. That is backwards and fails
on real data: measured on the pinned sentinel the exit file is written LAST
(19:09:41.707) after `Sentinel.o` (.662), because the exit code is recorded once
the compile returns. The rule used instead is structural in both directions — a
product may not predate the SOURCE, nor postdate the recorded exit. Its limit is
stated in the code: it rules out a stale or fabricated artifact, it does not
prove the product came from this run.

A test for AC7's PRIMARY assertion was added; the review noted correctly that
nothing perturbed it.

## R2, R7 — the record overstated

R2: `6bd498a5` cured C3Clos and C6Xmod, not C5Unar, which is still ACCEPTed on
zero observations. AC-STATUS said all three. Corrected.

R7: AC-STATUS said "8 arms"; the harness has 10. AC3 is now marked thin — its
six `.txt` inputs are 20-21 byte `ACCEPT module=Cn` lines.

## R5, R6, R8 — LOW, disclosed not fixed

R5: `ABSPATH` scrubs `"/etc/passwd"#` and `"/usr/local/share/keys"#` to the same
token, so two real bodies could digest alike. Narrow, and the alternative
widening scrubs division primops.
R6: `LEAK` matching any `/` false-positives on a refused module carrying `/##`.
R8: `CORPUS_MOD` is hardcoded to `C[1-7]`, so `propagate_refusal` is a silent
no-op for any other module set.

All three are real and none is a seam hole today; they are recorded rather than
fixed under a build in flight.

## Confirmed sound by the reviewer

`!?` (H1) holds and verdicts are unchanged. The `::` removal is covered by
`BINDER_META` on the pinned corpus — every skipped token in all seven dumps was
enumerated and all are genuine binder metadata. `check_disabled` no longer
passes without evidence. `ac4_rerun.py` measures something real: 3 distinct
paths, 1 hash, and the control perturbs only the body digest. `rerun_criteria.py`
takes exits from `returncode` and ARMS.txt matches the live harness.
