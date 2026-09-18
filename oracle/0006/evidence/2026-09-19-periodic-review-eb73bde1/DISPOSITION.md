<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review disposition — review-1271..eb73bde1

Range: review-1271..eb73bde19d7cc4be3ba30b71eab71890d7d01986 (62 commits).
Gate: `make check` at tree $(git rev-parse HEAD^{tree}) exit 0
(`jvm-ghc-gates/0006-master-review-repair4/check-20260919.log`, GATE_DONE exit=0).

## Prior findings

First review at af4fa09e: CRITICAL 0, HIGH 6. Not fit to tag.
Repair re-review at eb368e59: CRITICAL 0, HIGH 3 remaining (park vs publish,
non-tail APPLY order, L01Bottom01 reachability).

## Closed at eb73bde19d7cc4be3ba30b71eab71890d7d01986

- H1: waiter list CAS plus post-park state recheck (`Thunk.parkWaiter`).
- H2/N1: APPLY frames; non-tail unknown apply pushes the return frame before surplus frames.
- H3: ENTER-before-apply for thunks.
- H4: `CafRegistry.RUNTIME` wired from module constructors.
- H5: `L01Seq01` case-force; `L01Bottom01` reachable bottom CAF on a dead branch.
- H6: L5 plant(b) rejects a real `<clinit>` class.
- M1: one Goal 0005 §14 Revision 4 block.
- M4: Round A docstring matches admitted function values.

## Known flake (not a finding)

`d9c-attribution-probe-check` failed once on this tree
(`test_identity_verification_failure_enriches_exact_proc`) then passed on an
isolated retry and in the green full `make check`. No source change.

## Tag

`review-1333` records this range as reviewed.
