<!-- SPDX-License-Identifier: Apache-2.0 -->
# `make ready` at the Goal 0005 signing pin

    make ready   rc=0   "ready: scaffold gates and spike gates passed"
    unittest FAIL/ERROR lines: 0
    unittest suites: 27 (2,451 tests) -- 25 `OK`, 2 `OK (skipped=1)`
    last review tag: review-1271
    commits since review: 32

Run from the main tree, detached from the agent harness, inside
`nix develop --impure --offline` with a 7,200 s wall limit. Output and exit code
were captured **outside** the repository and copied here afterwards, then the
hashes were regenerated: a log written into the tracked tree during `validate`
makes the manifest fail on the evidence of itself.

## Pin

The tree `make ready` ran on is the signing pin `a1fe744e`: the run was made on
that commit's content, staged, with no unstaged change, and the commit was made
from the same index afterwards (`git write-tree` `b38f05997a3d5424648df52bfb6dab98b3382760` before the run, and
`a1fe744e^{tree}` the same object). `make ready` runs `make check`, so this run is
also the pin's rule-4 gate.

    started  2026-09-18T02:34:47Z
    ended    2026-09-18T02:59:05Z
    wall     1,458.73 s
    ready.log sha256  9c7197bacc9f58af8f432a7f39d903ed5669206adfd728073be6d6a1369a99f2

`time -l` for the whole run: 1,374.62 s user, 259.63 s system, maximum resident set size 1,160,249,344 bytes for the largest single process.

## Bound

`make ready` contains two known intermittent members: the Goal 0020/0021
supervisor test `test_identity_verification_failure_enriches_exact_proc`, which
failed in 3 of the 41 gate logs of this goal in which it reached a verdict, and
the FFI-005 start-order case in `spikes-build-check`. Green is evidence the tree
*can* pass, not that it does so on every draw. Nothing in this goal changed
either rate.
