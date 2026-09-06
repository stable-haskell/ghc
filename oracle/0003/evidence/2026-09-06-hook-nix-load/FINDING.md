<!-- SPDX-License-Identifier: Apache-2.0 -->
# Hook test under nix-daemon contention

Read-only. No test was edited. No timeout was changed.

Worktree `agent/grok/hook-nix-load` at `a3a31e36`.
Test id:

```
tests.provenance.test_d9c_live_attribution_probe_execution_preflight
  .D9cExecutionPreflightEnvPropagationTests
  .test_hook_evaluation_fail_fast_on_resource_hold
```

This population is **not** merged into the earlier `load.jsonl` (that was a
Python `make adapter-tests` loop). Raw rows: `hook-nix-load.jsonl` (the 30
tests), `nix-load.jsonl` (the contention).

## Result

**0/30 failures** under nix contention. No run's output contained
`preflight subprocess timeout`. Wall times 0.641–3.377 s (median 1.589 s).
All 30 rc=0.

This does **not** reproduce the original `make ready` failure
(`preflight subprocess timeout: ['nix', 'path-info', ...]`).

The hook test remains **UNRESOLVED**.

## Contention, quantified (not asserted)

Four workers ran in parallel with the 30 tests:

- 2× `nix eval --impure --raw -f nix/phase0-usagefile-probe.nix ghc-usagefile.drvPath`
- 2× looping `nix path-info` / `nix-store -q --outputs` on the stimulus drv,
  its output, and the live python store path

The 30 tests occupied a 52.7 s window. Overlapping that window:

| load | overlapping the window |
|---|---|
| `nix eval --impure` completions | **2**, both rc=0, **136.6 s** and **174.6 s**, both overlapping the window |
| `nix path-info` / `nix-store -q` completions | **152** (session total 619; median 0.54 s, max 3.0 s) |

So the daemon *was* doing the same eval the previous report named as
make-ready pressure, for longer than the test's 30 s `PreflightDeadline`,
while path-info queries continued to complete in under 3 s. Isolated
`nix path-info` of the stimulus drv was 4.5 s before the workers started;
under load the path-info workers stayed in 0.1–3.0 s. This nix daemon
did **not** serialize `path-info` behind those evals.

## Bound

30 draws with zero failures bound a rate at roughly 3/30 = **10%**, and
never establish zero.

Combined with the earlier two populations (same test, this machine):

| population | fail/30 |
|---|---:|
| isolated | 0/30 |
| looping `make adapter-tests` (Python) | 0/30 |
| looping `nix eval --impure` + `nix path-info` (this file) | 0/30 |
| **combined** | **0/90** |

0/90 still only bounds a rate at roughly 3/90 ≈ **3%**. It does not
establish zero. It also does not include a full `make ready`.

## Does this close UNRESOLVED?

No. A null on the named nix-eval/path-info load is evidence that *this*
contention does not produce the timeout, not that the test is safe in
`make ready`.

The original event was one failure inside a full `make ready`. That mix
includes `native-ghc-recipe`, the whole phase0 module (three serial
60–120 s evals in one process), other d9c provenance modules, and
spikes — not only two usagefile evals and a path-info flood. This
session's path-info never waited on the evals; whatever locked
`path-info` for >30 s that day is still unidentified.

**What would settle it next:** 30 runs of this test *during an actual
`make ready`* (or during `make check`'s nix-heavy prefix:
`native-ghc-recipe` + the full `phase0-ac6-check-unsoundness-check`
module). That is the population in which the failure was observed.
Another Python loop, or another usagefile-eval loop, will not.

Do not round 0/30 to "fine".
