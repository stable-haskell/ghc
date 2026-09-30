<!-- SPDX-License-Identifier: Apache-2.0 -->
# Retired negative N05Cycle — X-STATICS-FIX2 XF-1 (2026-09-30)

Operator order XS-OD-2 admits intra-module constructor cycles, so
`N05Cycle` (`ring = Ring 1# ring`, a single-module self-loop) links
instead of refusing. Standing-negatives rule
(`coord/verdicts/OPERATOR-DECISION-NEGATIVES-STANDING-2026-09-27.md`),
freeze Revision 9 (`docs/testing/GOAL-0005-FREEZE.md` §14).

## Archive (byte-identical)

`N05Cycle.hs` and `OPT` copied from `oracle/0022/corpus/N05Cycle/`
(`cmp` clean both ways):

- `N05Cycle.hs` sha256 `81d26bdfe53789c7b9e8fee53b9a53ff085d317d38bd0ce4d3965f2da1c1ec95`
- `OPT` sha256 `3570424283a0b1ad755596f22baaf6fd7cc89cf801dfa2e0721fea8672a9ea94`

Retired refusal (both `-O0`/`-O1`): link refused,
`cyclic top-level constructors` naming `N05Cycle.ring`.

## Admitted positive (tool-captured native)

`scripts/goal0022_expected.py --write` cannot run here: it only
captures `S*` programs and refuses while any frozen output exists.
The capture below calls the tool's own `native_output` (same
`ghc --make <level> -threaded … -o prog Main.hs` argv, same
run-with-`ARGS` protocol) over this directory's staging
(`N05Cycle.hs` byte-identical + `Main.hs` in the `S01Lit` harness
shape + `ARGS` holding `5`), under `nix develop --offline`:

    python3 -c "import sys; sys.path.insert(0, 'scripts');
      from goal0022_expected import native_output, oracle_ghc; …"
    oracle ghc: /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
    -O0 b'6\n'
    -O1 b'6\n'

Recorded in `oracle/0022/expected/N05Cycle-O0.out` and
`N05Cycle-O1.out` (sha256 `06e9d52c1720fca412803e3b07c4b228ff113e303f4c7ab94665319d832bbfb7`
each), read by `tests/e2e/test_execution.py::N05CycleAdmitted`. The
corpus program itself is untouched.

## Replacement counted negative

Q18 (`tests/e2e/fixtures/xstatics/Q18/`): a genuine cross-module
constructor cycle (D ↔ E via `E.hs-boot`), refused at link (rc 3)
at both levels while the pinned oracle builds and runs it (`7`/`7`).
The counted 0022 negative total stands at three (N03Foreign,
N04Base, Q18), enforced by `StandingNegativeTotal`.
