<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0022 skeleton corpus

Governor-owned. Protected once frozen: after the freeze commit, a program here
changes only by an explicit goal revision, never after compiler results.

## Layout

- `Sxx<Name>/` — a positive program. It holds the program module(s), a native
  harness `Main.hs`, and `ARGS`, the decimal `n` passed to both runs.
- `Nxx<Name>/` — a negative program. It holds the program module(s) and `OPT`,
  the optimisation levels at which it must be refused.

## Rules

- A positive program exports `entry :: Int# -> Int#` and uses only `GHC.Exts`
  primops, without the Prelude.
- The native harness is compiled only by the oracle `ghc` binary, with the same
  `-O` level and no other flags. It prints `I# (entry n)` in decimal, one line.
- The JVM path compiles only the program module(s), never `Main.hs`.
- Expected outputs live in `oracle/0022/expected/<Id>-O0.out` and
  `<Id>-O1.out`, captured from the oracle before any compiler result exists.
  The initial freeze did not keep this order: the outputs were captured after
  the first compiler runs, from the oracle alone. See the erratum in
  `oracle/0022/evidence/2026-09-14-corpus-freeze/README.md`.
- A program is frozen only after the frontend shows its reachable STG is inside
  the Goal 0022 subset at the levels it runs at. A program that needs a refused
  form is narrowed before the freeze, never after.
