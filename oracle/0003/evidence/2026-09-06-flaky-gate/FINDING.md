<!-- SPDX-License-Identifier: Apache-2.0 -->
# `make ready` is intermittently red, and not because of the code under review

Two consecutive `make ready` runs failed, on **two different tests**, both with
a subprocess TIMEOUT against nix:

    run 1  d9c-attribution-probe-check
           test_hook_evaluation_fail_fast_on_resource_hold
           expected "resources:" in the detail; got
           "preflight subprocess timeout: ['nix', 'path-info', '/nix/store/…']"

    run 2  phase0-ac6-check-unsoundness-check
           test_usagefile_drvpath
           subprocess.TimeoutExpired inside _eval_drvpath

Neither touches anything changed in this range.

## Measured, in isolation

    test_hook_evaluation_fail_fast_on_resource_hold   6 pass / 0 fail in 6 runs
    test_usagefile_drvpath                            3 pass / 1 fail in 4 runs

The first passes alone and failed only while a delegate and several mutation
mirrors were running — a load-dependent timeout. The second flakes on its own.

**Bounds, stated because they are weak.** Six clean draws bound that test's
isolated failure rate at roughly 3/6 — that is 50%, not zero, and says almost
nothing. Four draws with one failure bound the second's rate no better than
"somewhere around a quarter". Neither sample supports a rate; both support the
qualitative claim that the failures are timing-dependent rather than
deterministic.

## This is the third instance of one class

Periodic review 871's M6 found
`test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z` flaky at 3 failures
in 8 runs, and showed that a "46 versus 47" discrepancy I had explained as
working-tree-versus-archive was really that flake. These two are the same
shape: gate tests that shell out to `nix` under a timeout, on a machine whose
load they do not control.

The consequence is worse than the individual failures. A gate that is red about
one in several runs, for reasons unrelated to the change under test, trains
everyone to re-run it until it is green — and a re-run until green is
indistinguishable from a gate that cannot fail. That is the same defect class
this project keeps finding in individual checks, operating at the level of the
whole gate.

## Not fixed here

Raising the timeouts, or marking these tests as requiring a quiet machine, is a
change to existing tests and belongs to the operator. What is recorded here is
the measurement and the population: three tests so far, all shelling out to
nix, all timing out rather than asserting anything false.

## What IS established about this change

The suites that cover the code changed in this range are stably green:

    make adapter-tests   EXIT=0, 267 tests, three consecutive runs
    make foundation-tests EXIT=0, 131 tests

`make ready` is not claimed green. It failed twice, on two unrelated
nix-timeout flakes, and saying "green" of it would be exactly the rounding this
project forbids.
