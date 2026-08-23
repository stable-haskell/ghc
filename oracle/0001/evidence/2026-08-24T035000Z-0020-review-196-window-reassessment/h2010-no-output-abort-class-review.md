<!-- SPDX-License-Identifier: Apache-2.0 -->
# 110000Z abort class — adversarial review

## Question

Is the 110000Z `stop_reason=no-output` a supervision defect, a resource
violation, or a **cap mis-calibration** against legitimate GHC compile silence?

## Verdict (FACT + INFERENCE)

**Cap mis-calibration.** Supervision behaved correctly; the falsifier remains
unevaluated for operational reasons, not helper semantics.

## Evidence chain (FACT)

| Slice | Stop | Last log point | Combined log bytes | Silence before stop |
|-------|------|----------------|-------------------|---------------------|
| 107000Z attempt 1 | operator SIGTERM (supervision defect) | `Building unix-2.8.8.0 (lib)` | 59637 | 2634s after last heartbeat |
| 110000Z retry | `no-output` (cap enforced) | `Building unix-2.8.8.0 (lib)` | 59584 | 1200s (configured cap) |

Both attempts resume the same capture drv `3pjx2lcd…` without `--rebuild`.
Both stop at the **same stage1 compile plateau** before stage2-host
Cabal-syntax. `h2010_falsifier_evaluated=false` in both.

## Supervision (FACT)

- 109000Z repair: `agent_supervisor.run_supervised` polls stdout+stderr size;
  no blocking `readline`.
- 110000Z: child **11537** reaped; no orphan to PID 1. Contrasts with 107000Z
  orphan **31218**.
- The no-output cap **worked as implemented**; it is not a regression of F108-H1/H2.

## Compile silence (INFERENCE)

107000Z proves unix lib compile can run **>43 minutes** without nix stderr
growth while still healthy (nix child alive until operator SIGTERM). A fixed
1200s no-output budget is **insufficient** for this capture drv on this host
when stage1 GHC is compiling large packages.

## Risk if cap is raised without bounds (HYPOTHESIS)

A much larger no-output window reintroduces slow-stall detection latency seen
in 107000Z (operator had to SIGTERM after cap bypass). Any revised budget must
pair with wall cap (14400s), process cap, and verified descendant reap — already
present.

## Operator decision required (TARGET-DEFINED)

Before another H2010 capture `AUTHORIZED`:

1. **Explicit no-output budget** for capture supervise (e.g. ≥3600s, or
   evidence-backed value from 107000Z silence envelope).
2. **Or** alternate stall signal (not implemented; would be a separate goal
   slice).

## MUST-NOT infer

- H2010 ord=1 evaluated or gate named.
- Semantic helper change authorized by this abort alone.
- `--rebuild` on `fs0w5p55…` / `pxnbg7z82…`.
