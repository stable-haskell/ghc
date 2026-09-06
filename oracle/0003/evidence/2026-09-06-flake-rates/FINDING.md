<!-- SPDX-License-Identifier: Apache-2.0 -->
# Flake rates for three provenance tests (measurement only)

Read-only. No test was edited. No timeout was changed.

Worktree `agent/grok/flake-rates` at `3ae40e5c`. `PYTHONDONTWRITEBYTECODE=1`.
Each run is `python3 -m unittest <id>`; status is the process return code,
read without a pipeline.

Raw rows: `isolated.jsonl` (mkdir + usagefile; ignore hook rows — wrong class,
see below), `isolated-hook.jsonl` (the 30 isolated hook runs that count),
`load.jsonl`.

## Table

| test | isolated fail/30 | under-load fail/30 | timeout value | failure kind |
|---|---:|---:|---|---|
| `test_base_unique_rsp_path_raises_under_concurrent_cleanup` (module `test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z`) | **10/30** | **8/30** | race window **2.5 s**; thread `join(timeout=5)` only | **AssertionError** — empty `hits`. Never `TimeoutExpired`. |
| `test_usagefile_drvpath` (`test_phase0_ac6_check_unsoundness_recipe`) | **2/30** | **0/30** | **`timeout=120`** on `subprocess.run` | **`subprocess.TimeoutExpired`** on `nix eval --impure`. ERROR, not assertion. |
| `test_hook_evaluation_fail_fast_on_resource_hold` (`test_d9c_live_attribution_probe_execution_preflight`) | **0/30** | **0/30** | shared **PreflightDeadline = 30 s** (`preflight_total_deadline_seconds`) | none observed. Wall 0.8–6 s isolated, 0.8–2.5 s under load. |

Under-load peer: a looping `make adapter-tests` in this worktree (164
completed iterations while the 90 load rows ran; every sampled iteration
EXIT 0). That is CPU-heavy Python, not a competing `nix` eval.

**Bound:** 30 draws with zero failures bound a rate at roughly 3/30 = **10%**,
and never establish zero. 2/30 and 8/30 and 10/30 are enough to say the
rate is not zero; they do not pin it tightly.

## Timeouts, quoted

### mkdir race — not a subprocess deadline

The test *requires* the race to fire. Window and join:

```
        hits = _race_unique_rsp_against_cleanup(mod, seconds=2.5)
…
        time.sleep(seconds)
        stop.set()
        for t in threads:
            t.join(timeout=5)
```

`join(timeout=5)` is a thread join after the 2.5 s window. There is no
`nix` and no `subprocess.TimeoutExpired`. Every failure this session was:

```
AssertionError: [] is not true : base helper must exhibit concurrent unique_rsp_path failures
```

That is an assertion about **behaviour** (the characterisation that the
*base* helper raises under concurrent `cleanup_created`). When the 2.5 s
window sees no `FileExistsError` / `FileNotFoundError` / `OSError`, the
test fails. Isolated 10/30 vs load 8/30 is the same kind, similar rate.

This test **asserts on a real race**. It does not shell out under a
deadline.

### usagefile_drvpath — nix eval, 120 s

```
        proc = subprocess.run(
            ["nix", "eval", "--impure", "--raw", "-f", str(nix_file), f"{attr}.drvPath"],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=120,
        )
```

The fixture is `nix/phase0-usagefile-probe.nix`, which `builtins.getFlake`s
a **rev-locked** `git+file://…?rev=cd042a5e…` and imports that flake's
nixpkgs. `--impure` is required for `getFlake`. Non-zero eval is a
`skipTest`, not a fail; a timeout is **not** caught and becomes ERROR.

Observed wall time, isolated: min 32.5 s, median 85.4 s, max 120.2 s
(the two timeouts). One *passing* draw took **118.6 s**. The 120 s
budget sits inside the observed distribution.

Yes, this is a `nix` invocation whose cost depends on store / eval
cache / daemon load. A cold eval of that flakeref is slower; later
draws in the load phase (median 71 s, max 112 s, 0 timeouts) were
faster, not slower — consistent with a warmed eval cache, and with
`make adapter-tests` not stressing the nix daemon.

The two isolated failures:

```
subprocess.TimeoutExpired: Command '['nix', 'eval', '--impure', '--raw', '-f',
  '…/nix/phase0-usagefile-probe.nix', 'ghc-usagefile.drvPath']'
  timed out after 120 seconds
```

### hook fail-fast — 30 s shared preflight budget, then mocks

The test mocks `check_probe_resources` to fail. It still runs
`preflight_probe_execution` → `preflight_probe_launch` →
`preflight_probe_output_absent`, which shells out **before** the mock:

- `nix-store -q --outputs <drv>`
- `nix path-info <out>`

Those go through `run_preflight_subprocess`, which converts
`TimeoutExpired` into `PreflightDeadlineExceeded("preflight subprocess timeout: …")`.
The deadline is the contract field pinned here:

```
    if deadlines.preflight_total_deadline_seconds != 30:
        raise D9cSupervisionContractError("preflight_total_deadline_seconds must be 30")
```

So the test *does* shell out under a 30 s shared deadline; it does not
assert on timing or ordering of the race. This session never hit that
deadline (max 6.1 s isolated, 2.5 s under adapter-tests load).

The first 30 isolated hook attempts used the wrong class name
(`D9cExecutionPreflightHookTests` instead of
`D9cExecutionPreflightEnvPropagationTests`) and are **discarded**
(loader `AttributeError` in 0.4 s). They are not flake observations.
`isolated-hook.jsonl` is the valid isolated set.

## What the evidence says

**mkdir race: these are real races, not timeouts.** Raising a subprocess
timeout cannot help; there isn't one. The test is probabilistic by
construction: it fails when a 2.5 s concurrent-cleanup window does not
produce an exception. ~30% at n=30 in both populations. Not a `make
ready` member today (the module is not Makefile-named); it still makes
any gate that runs it unreliable.

**usagefile_drvpath: timeout under a deadline that the distribution
already touches.** Isolated 2/30 `TimeoutExpired` at 120 s; a pass at
118.6 s. Under adapter-tests load, 0/30, and *faster* (median 71 s).
That does **not** say load is safe; it says this load was the wrong
kind (Python suites, not nix), and that even idle the eval is often
>60 s and sometimes >120 s. The category that matches the failures
seen is **"the 120 s budget is tight against `nix eval --impure` of
this fixture"**. A cold store makes it slower. I am not editing the
test.

**hook fail-fast: UNRESOLVED for the original `make ready` report.**
0/30 isolated and 0/30 under adapter-tests load. That reproduces the
old "0/6 fail alone". It does **not** reproduce "failed under load",
because that load was `make ready` (nix evals, provenance modules,
spikes) and this load was `make adapter-tests`. The test *can* fail
as a preflight subprocess timeout: it really does call `nix-store` /
`nix path-info` under a 30 s shared deadline before the resource mock.
What would settle it: 30 more runs concurrent with other `nix eval` /
`nix path-info` work (or a looping `make check` minus this test), not
another Python-suite loop.

Thirty draws never establish zero. Combined hook 0/60 still only
bounds a rate at roughly 3/60 = 5% by the same rule of three.

No test edit is proposed. The operator decides.
