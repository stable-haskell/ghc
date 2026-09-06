<!-- SPDX-License-Identifier: Apache-2.0 -->
# Fourth population: hook test during `make ready`

Read-only. No test, timeout, or Makefile was changed.

Worktree `agent/grok/hook-make-ready` at `5caa0436`.
This file is a new population. It is not merged into isolated / python-load /
nix-eval-load jsonl.

Test id:

```
tests.provenance.test_d9c_live_attribution_probe_execution_preflight
  .D9cExecutionPreflightEnvPropagationTests
  .test_hook_evaluation_fail_fast_on_resource_hold
```

## Result

**0/30 failures.** No run contained `preflight subprocess timeout`.
rc=0 on every draw. Wall 0.739–7.207 s (median 1.560 s). First draw 7.2 s;
the other 29 were 0.74–2.07 s.

This does **not** reproduce `preflight subprocess timeout: ['nix', 'path-info', ...]`.

The hook test remains **UNRESOLVED**.

One `make ready` (gen=1, pid 76223) covered all 30. A second was not started.

## What `make ready` was doing

Waited 232.6 s for nix-heavy work (spikes, validate, source-verify,
adapter-tests, foundation-tests ran first). Then the 30 draws occupied a
**53.7 s** window. For every draw:

| field | value |
|---|---|
| `make ready` alive | yes |
| target guess | **`d9c-attribution-probe-check`** |
| `nix_heavy` | true |

That target is the one that *includes this test*. Child processes during
the window: the long `python3 -m unittest tests.provenance.test_d9c_…`
invocation, and from at least draw 15 onward a concurrent

```
nix eval --raw .#d9c-attribution-probe-stimulus.drvPath
```

(from `test_eval_drv_path_matches_contract_pin` in
`test_d9c_attribution_probe_stimulus_recipe`).

The in-gate copy of the hook test, in the same `make ready` log:

```
test_hook_evaluation_fail_fast_on_resource_hold (...) ... ok
```

`phase0-ac6-check-unsoundness-check` and `native-ghc-recipe` come *after*
this target. The 30 draws finished before `make ready` reached them. So
this population is “during `make ready`, specifically during
`d9c-attribution-probe-check` with a live `nix eval` of the stimulus
drv”, not “during the 60–120 s phase0 impure evals”.

Raw rows: `hook-during-make-ready.jsonl`. Full gate log: `make-ready.log`.

## Bound

30 draws with zero failures bound a rate at roughly 3/30 = **10%**, and
never establish zero.

Four populations, same test, this machine:

| population | fail/n |
|---|---|
| isolated | 0/30 |
| looping `make adapter-tests` | 0/30 |
| looping `nix eval --impure` + `nix path-info` | 0/30 |
| during `make ready` / `d9c-attribution-probe-check` (this file) | 0/30 |
| **combined** | **0/120** |

0/120 bounds a rate at roughly 3/120 = **2.5%**. It is not zero.

The failure was observed once (inside a `make ready`, as
`preflight subprocess timeout` on `nix path-info`) and has not been
reproduced in 120 draws. Both halves of that sentence are the finding.
Do not round 0/120 to “fine”.

## What remains untried

- Overlap with **`phase0-ac6-check-unsoundness-check`** (three serial
  30–120 s `nix eval --impure` of the usagefile/selfref fixtures) and
  **`native-ghc-recipe`**. Those are later in the same `make ready`;
  thirty 1–2 s tests finished first.
- Thirty *full* `make ready` runs, scoring only the in-gate copy.
- The original host conditions of the single observed failure
  (whatever made `path-info` wait >30 s that day).

No test edit is proposed. The operator decides.
