<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.7-HELLO-R2 integrate gates (W7-1)

Verdict: `coord/verdicts/W1.7-HELLO-R2-1eefbf0d.md`
(INTEGRATE-WITH-FOLLOW-UPS, tip-exact `1eefbf0d`).
Merge: `00c5067b` (base `aa2f6892`, 2 commits, 4 RTS sources +
`BlackholeHelloCheck.java`). Merge-tree was clean, no conflicts.

## W7-1 (governor Makefile commit `89295442`)

One line in `rts-iface-check` (a gate `make check` runs):

```
java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.BlackholeHelloCheck
```

## Green on the merged tree (`green-merged-tree.log`)

`BlackholeHelloCheck` on master after the merge: exit 0,
`blackhole-hello-cases 14` (BH-1 fault/catch, BH-2 publish/revert,
BH-6 nested, hello-share — all ok).

Build path: `rts-build-fast` + `rts-test-build-fast` under
`nix develop --offline` (nix offline realisation of the module
derivations is unavailable in this environment; same disclosed
fallback every stream uses here). A first run went red with the exact
base signature because only the test module had been rebuilt (stale
production classes); rebuilding `rts` fixed it — procedure note, not a
code finding.

## Red with one mutant (`red-mut-bh1.log`)

Scratch export of the merged tree (`git archive HEAD` + `git init` +
`git add -A` so the build script and nix accept it) with the writer's
`mut-bh1-no-revert.patch` applied (single hunk, drops the FAULT-arm
`f.revertOwnedBlackholes()`; applies with fuzz 2, offset 1 line):
`BlackholeHelloCheck` exit 1 with exactly the two named FAILs
(`BH-1 fault: owner fault reverts and wakes`,
`BH-1 fault: waiter completes with shared value`).
