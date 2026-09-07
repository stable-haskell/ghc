<!-- SPDX-License-Identifier: Apache-2.0 -->
# `test_default_callers_use_client_pgid_only` reproduced — after 0/170

`§12a` records this test as the quietest member of the flake population:

```
test_default_callers_use_client_pgid_only              0/170 draws
```

It fired during `make foundation-tests` at `029bb814`:

```
FAIL: test_default_callers_use_client_pgid_only
  AssertionError: Expected '_descendant_count' to have been called.
```

The immediate re-run passed (`rc=0`, 150 tests). So it is intermittent in the
suite, as the population's other members are.

## Why this sighting matters

**170 draws bounded its rate at ~3/170 ≈ 1.8%. They never established zero, and
this is what that distinction is for.** The project's standing rule has been
applied to this test three times in writing; this is the first occasion where
the difference between "bounded" and "zero" had an observable consequence.

Had the earlier 0/170 been read as "does not reproduce", this sighting would
now look like a new defect introduced by the surrounding commit. It is not:
`029bb814` adds a CLI golden test under `patches/ghc/jstg/` and touches nothing
in the supervisor path.

## What it says about the population

`§12a` grouped three tests by signature while explicitly declining to merge
them into one cause. That caution is now better supported, not worse:

| test | prior | now |
|---|---|---|
| `test_default_callers_use_client_pgid_only` | 0/170 | **1 sighting, suite only** |
| `test_identity_verification_failure_enriches_exact_proc` | 6 sightings | unchanged |
| slice2 `test_darwin_leader_exit_…` | H9, empty pid file | unchanged |
| `test_sigterm_handler_pattern_reaps_child` | new this session | 1 sighting, 0/12 isolated |

Four tests across three modules, all intermittent, all in process-lifecycle
code, none reproducing in isolation. The shared property is now well evidenced;
a shared *mechanism* still is not, and merging them remains unjustified.

## Failure mode

`AssertionError: Expected '_descendant_count' to have been called` — a mock
assertion that a code path ran. Distinct from the slice2 modes (a refused
retain, a leaked slot, an empty pid file). A fifth distinct failure mode in this
family.
