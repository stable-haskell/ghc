<!-- SPDX-License-Identifier: Apache-2.0 -->
# `make ready` rc=0 at the Goal 0021 signing pin

    make ready   rc=0   "ready: scaffold gates and spike gates passed"
    unittest FAILED/ERROR lines: 0
    last review tag: review-1168
    commits since review: 37

Run from the MAIN tree. Output and exit code captured **outside** the
repository (`/tmp/jvm-ghc-0021-sign-ready/`), then copied here, then hashed.
A log written into the tracked tree during `validate` makes the manifest fail
on the evidence of itself.

## Pin

Parent of this completion commit: `270c2ba7`. The working tree also carried
the MANIFEST/SHA256SUMS entries for
`oracle/0021/evidence/2026-09-10-review-round-3/`, which that commit added
as tracked files without hashing. That is why `make ready` at the bare
`270c2ba7` tree was rc=2 at `validate` (`manifest missing file`). Hashes
were regenerated, then `make ready` was re-run. This directory is that
second run.

    started  2026-09-10T10:15:49Z
    ended    2026-09-10T10:23:46Z
    wall     ~477s
    ready.log sha256  00f2276df124ab3e4b69a4c39a0af0f50999205e6947b0fb92fd5440888a0668

## Bound

`make ready` contains the open mode-1 failure. Green is evidence the tree
*can* pass, not that it does so on every draw. Nothing in this goal changed
that rate.
