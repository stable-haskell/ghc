<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 — native GHC oracle corpus capture

`ac6: false`. Records the capture, its blocker, and its determinism measurement.

Discharges FREEZE-CRITERIA.md §4.1: the corpus is a deliverable of this goal
rather than a precondition, so it is frozen AT CAPTURE, before any experiment
compares against it. Experiments E2 (blocked-indefinitely detection) and E4
(async interruption / noDuplicate#) may now proceed; they could not report PASS
before this existed.

## What was captured

`scripts/run_oracle_0001.py --write-expected`, exit 0, writing
`oracle/expected/0001/programs.json`. Compiler is the Goal 0020 artifact
resolved through `verify_native_ghc_provenance.resolve_oracle_ghc`:
`ghc_rev 2c2ebfa8a18a017f023d3681efc98e6731281abd`, profile `stable-ghc-9.14`,
flags `["-O0"]` exactly as `oracle/0001/contract.json` specifies.

| case | compile | run | stdout |
|---|---|---|---|
| WeakKeyLive | 0 | 0 | `("HRP-001",1,True,True)` |
| WeakKeyDeadCycle | 0 | 0 | `("HRP-002",True)` |
| WeakChain | 0 | 0 | `("HRP-003",True,True)` |
| DeepRec | 0 | 0 | `("STACK-001",200)` |
| NodupOnce | 0 | 0 | `("STACK-006",1,True,True)` |

## Determinism, measured rather than assumed

These programs exercise GC, weak references and `noDuplicate#`, so stability is
exactly the thing that must not be taken on trust.

**N = 40 comparison runs, 0 variations.** Under FREEZE-CRITERIA R2 that BOUNDS a
per-run variation rate at roughly 3/40 = **7.5% (95%)**. It does not establish
zero, and this record does not claim it does. An intermittent effect rarer than
~7.5% per run would not have been seen here.

This matters because the same inference — treating matching draws as proof of
determinism — wrongly closed the Goal 0020 root cause twice.

## The blocker this capture hit, and why it was latent

The first three attempts failed on all five programs:

    ld: library not found for -liconv

Root cause, bisected rather than guessed: the runner builds its subprocess
environment with `sanitize_env()`, which stripped the Nix cc/bintools wrapper
variables. Two commits were needed because the first was insufficient:

- `fe0ba32` added them to KEEP by exact name. Still failed. The wrapper markers
  are salted with the target triple
  (`NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin`), and KEEP is exact-match, so
  the markers stayed dropped while NIX_LDFLAGS was kept. The wrapper only
  applies NIX_LDFLAGS when its marker is present, so that fixed nothing.
- `6521873` keeps `NIX_*` by prefix. Controlled isolation: NIX_LDFLAGS present
  with both markers removed -> exit 1 and exactly that error; markers present ->
  exit 0. Deny patterns still run first — NIX_SECRET_KEY and NIX_API_KEY are
  still stripped under the prefix rule.

So the Goal 0001 oracle capture could never have succeeded on this host. The
blocker predates the goal's activation and would have stopped E2 and E4 whenever
they were attempted.

It is also the interface/ownership map's "native C compiler present but UNPINNED
in flake.nix" finding turning concrete: several libiconv builds coexist in the
store, and which one `NIX_LDFLAGS` names is a provenance fact. E6 must pin the
compiler explicitly at first use.

## Freeze status

From this commit the corpus is frozen. Per the binding rule in
FREEZE-CRITERIA.md, editing it after a comparison has been run VOIDS that
comparison rather than re-grading it. `programs.json.captured` is the byte copy
as first written, so any later drift in `oracle/expected/0001/programs.json` is
detectable against this record.
