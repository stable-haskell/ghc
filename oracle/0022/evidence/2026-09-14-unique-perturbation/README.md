<!-- SPDX-License-Identifier: Apache-2.0 -->
# Unique-perturbation measurement — 2026-09-14

Goal 0022 AC3 asks that runs with changed `-dinitial-unique` and
`-dunique-increment` be measured and the identities that change recorded. ADR
0010 §4 says internal ordinals *can* change when GHC's unique allocation does,
because document order comes from a dependency analysis over a
non-deterministic set. This is a measurement, not a pass/fail test.

## Method

`perturb.sh` exports the frozen Goal 0002 corpus (C1–C6) at `-O0` and `-O1`,
once with default unique allocation and once with
`-dinitial-unique=987654 -dunique-increment=13`, at the same fixed paths, and
compares the documents byte for byte. When documents differ it lists the
identities present in only one run, by kind.

A control checks that the flags change GHC's uniques at all: the raw
`-ddump-stg-final` of C4Rec, uniques not suppressed, must differ between the
two settings.

## Results

`perturb.out`, run at `a4ba3005`:

- control: the raw STG dumps differ, so the flags took effect;
- all 12 documents (6 modules × 2 levels) are byte-identical.

## History, recorded because it changed the result

The first run, at the frontend of `5db2174b`, also reported 12 byte-identical
documents, but its control failed: the flags had not changed any unique. The
frontend never initialised GHC's unique supply from the flags, which the `ghc`
binary does after parsing them (`ghc/Main.hs:287`). That first result measured
nothing. The defect was fixed in `a4ba3005`, with a regression test, and this
run replaces it.

## Limits

- Six modules and one perturbation setting. Byte-identical documents here do
  not show that ordinals are stable in general; the ADR 0010 §4 bound stands.
- One host (aarch64-darwin).
