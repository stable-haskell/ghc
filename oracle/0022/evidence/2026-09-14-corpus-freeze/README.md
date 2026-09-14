<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0022 corpus freeze — 2026-09-14

The goal freezes its skeleton corpus only after the frontend shows each
positive program's reachable STG is inside the Goal 0022 subset at `-O0` and
`-O1`, and never changes it after compiler results are visible.

## Method

`freeze.sh` exports every corpus program with the installed frontend (the one
built at `a4ba3005`) at both levels, then runs:

- `inspect.py` — computes the top-level bindings reachable from `entry` and
  checks each against the subset of ADR 0012. It is a prototype of admission,
  written before the compiler; the compiler's admission is the one that counts.
- `categories.py` — checks that each positive program exercises its category:
  join points, unboxed-tuple returns, self and mutual calls, cross-module calls.

Output: `freeze.out`.

## Results

| Program | `-O0` | `-O1` | Category shown at both levels |
|---|---|---|---|
| S01Lit | inside | inside | literal result |
| S02Arith | inside | inside | word and int arithmetic (primops only) |
| S03Loop | inside | inside | self tail call in `go` |
| S04Deep | inside | inside | non-tail self recursion (`entry` itself at `-O1`) |
| S05Mutual | inside | inside | `isEven` and `isOdd` call each other |
| S06Tuple | inside | inside | `(#,#)` built in `divMod7`, `multi` case in `entry` |
| S07Data | inside | inside | three constructors built and matched |
| S08Xmod | inside | inside | call into `S08Lib` (`scale`, or `$wscale` at `-O1`) |
| S09Join | inside | inside | one let-no-escape in `entry` |
| S10Unused | inside | inside | `unused` is an updatable CAF that `entry` never reaches |

Negative programs: N01–N03 are refused at both levels; N04 at `-O0` only (at
`-O1` GHC inlines `+`, as its `OPT` file states). The prototype finds N05
inside, because it does not detect cycles; the compiler and linker refuse N05's
cyclic constructors, which is the property N05 tests.

`scripts/goal0022_expected.py --write` captured `oracle/0022/expected/` from
the oracle `ghc` binary alone.

## How the freeze happened, stated exactly

Compiler and runtime development ran against these programs **before** this
freeze commit, using documents exported to `.build/`. Two programs changed
before the freeze, each before any compiler result existed for it:

- **S07Data** gained a bang pattern. The first inspection found that at `-O0`
  GHC turned `case mk k of s -> …` into a lazy `let`, an updatable thunk,
  because a bare variable pattern does not force the scrutinee.
- **S02Arith** was strengthened so that its result depends on `n`; the first
  version returned `2` for every large `n`.

No program changed after the compiler had produced a result for it: no corpus
`.hs` file changed after 13:20, and the first compiler JARs date from 13:44.

The expected outputs come from the oracle `ghc` binary alone, so no compiler
result can change them. They were **not** captured before every compiler run,
as an earlier version of this paragraph said. See the erratum below.

## Erratum (periodic review at c6d5c74d, 2026-09-14)

File modification times, read by the review, show this order:

- `.build/e2e-dev/S01Lit.jar` and `S04Deep.jar`: 13:44:48;
- `.build/expected-draft/S02Arith-O*.out`, the draft recaptured after S02Arith
  was strengthened: 13:46:19;
- JARs in `.build/e2e-dev/`: 13:53 to 13:57;
- committed `oracle/0022/expected/*`: 13:59.

The committed values equal the drafts. The goal's sequence was also not kept:
`jvm/compiler/` files were last changed at 13:28 (`Reader.java`) and 13:52
(`Codegen.java`), before the spec commit `404f42a0` (13:59), although the goal
puts the freeze (step 3) before the runtime and compiler (steps 5 and 6). The
Goal 0022 completion record states this deviation.

## Limits

- One host (aarch64-darwin), the pinned oracle, `-O0` and `-O1` only.
- The inspection prototype is not the compiler's admission.
