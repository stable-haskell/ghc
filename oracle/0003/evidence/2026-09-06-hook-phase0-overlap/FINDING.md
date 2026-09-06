<!-- SPDX-License-Identifier: Apache-2.0 -->
# Fifth population: hook test during phase0 serial impure evals

Read-only. No test, timeout, or Makefile was changed.

Worktree `agent/grok/hook-phase0-overlap` at `aba80f40`.
This file is a new population. It is not merged into the other four jsonl files.

Test id:

```
tests.provenance.test_d9c_live_attribution_probe_execution_preflight
  .D9cExecutionPreflightEnvPropagationTests
  .test_hook_evaluation_fail_fast_on_resource_hold
```

## Result

**0/30 failures.** No run contained `preflight subprocess timeout`. rc=0
every draw. Hook wall 0.750–2.433 s (median 1.492 s).

`path-info` latency did **not** rise toward the 30 s deadline.

The hook test remains **UNRESOLVED**.

One phase0 window (gen=1) covered all 30. A restart was not needed.
Draw 22 waited briefly between `test_selfref_drvpath` finishing and
`test_selfref_nonce_drvpath` starting; the other 29 started with an
impure eval already in flight.

## Contention, characterised

Load was `python3 -m unittest tests.provenance.test_phase0_ac6_check_unsoundness_recipe -v`
— the body of `make phase0-ac6-check-unsoundness-check`. That process
issues three **serial** `nix eval --impure --raw -f <fixture> *.drvPath`
calls (`selfref`, `selfref-nonce`, `usagefile`), timeout 120 s each.

| draws | phase0 evals in flight | which eval |
|---|---:|---|
| 1–21 | 1 | `selfref` (`phase0-selfref-probe.nix`) |
| 22–30 | 1 | `selfref-nonce` (same file, next attr) |

The third eval (`usagefile`) started only after draw 30. Not required:
the hypothesis is queueing behind *a* long serial impure eval, and
selfref/selfref-nonce are that class.

`native-ghc-recipe` was not added. Mixing it in would have muddied
whether path-info waited on these evals.

## Did path-info wait?

The test's own `nix-store -q --outputs` and `nix path-info` were sampled
every 50 ms from the hook process tree.

| | n | min | median | max |
|---|---:|---:|---:|---:|
| hook wall | 30 | 0.750 s | 1.492 s | 2.433 s |
| test `path-info` / `nix-store -q` max | 29 (1 sampler miss, draw 22, still PASS in 0.758 s) | 0.189 s | 0.539 s | **1.195 s** |

29/30 draws observed both a query from the test and exactly one phase0
impure eval. The slowest query was 1.2 s against a 30 s
`PreflightDeadline`. That is not a rise that threatens the deadline, and
it is in the same band as earlier populations (path-info under 3 s while
a 174 s eval ran).

**FACT:** on this daemon, `nix path-info` does not queue behind a serial
`nix eval --impure` of the phase0 fixtures.

## Bound

| population | fail/n |
|---|---|
| isolated | 0/30 |
| looping `make adapter-tests` | 0/30 |
| looping `nix eval --impure` + `path-info` | 0/30 |
| during `make ready` / `d9c-attribution-probe-check` | 0/30 |
| during phase0 serial impure evals (this file) | 0/30 |
| **combined** | **0/150** |

0/150 bounds a rate at roughly 3/150 = **2%**. It is not zero.

## UNRESOLVED — and whether anything remains

The hypothesized mechanism for the one observed
`preflight subprocess timeout: ['nix', 'path-info', ...]` was: path-info
waits behind phase0's 30–120 s serial impure evals. This population is
the first that actually overlaps those evals. Path-info did not wait.

There is a second, independent reason this load cannot be the
*make-ready* failure: `make check` runs `d9c-attribution-probe-check`
**before** `phase0-ac6-check-unsoundness-check` and `native-ghc-recipe`.
The in-gate hook test therefore never shares a process or a target with
those evals. Population 4 already sat inside the target that *does* run
the test (`d9c-attribution-probe-check`, plus the in-gate copy `... ok`).

What is left that could still reproduce it?

- **Thirty full `make ready` runs**, scoring only the in-gate copy. That
  is the original event's population. We have 0/1 in-gate + 0/30 extras
  in that target already. It is more of the same, not a new mechanism.
- **`native-ghc-recipe` overlap.** Also *after* the hook test in
  `make check`. Same daemon already refused to serialize path-info
  behind 120 s evals.
- **Host state we cannot schedule:** a wedged nix daemon, sqlite lock,
  disk/swap stall, or a one-off that is not load-shaped.

No remaining *load* in this tree is a plausible way to make path-info
wait past 30 s on this host. The failure was observed once and has not
been reproduced in 150 draws, including the only load that could have
explained it. We cannot reproduce it here, and we have run out of
load-shaped ideas. That is the finding. Do not round 0/150 to “fine”.
