<!-- SPDX-License-Identifier: Apache-2.0 -->
# Contaminated pre-freeze oracle run (invalid)

This directory preserves the first Goal 0001 native-GHC capture. It is
**not** an oracle expected result. It must not be used to accept or
reject spikes.

## Why the run is invalid

INV-TEST-001 / ORACLE-POLICY §4: a qualification/oracle capture is
authoritative only after source, contract, flags, and profile are
committed and hashed. This run executed against **uncommitted**
`oracle/0001/src/` and `oracle/0001/contract.json`.

INV-TEST-003: after seeing `WeakKeyDeadCycle` stdout `("HRP-002",False)`,
the governor edited the contract, runner, and human contract to drop
that program from strict comparison. That post-observation weakening is
forbidden. Those edits are reverted. This file is the original capture.

Classification: **oracle defect / contaminated run**. Marked invalid.
Do not rebaseline from it.

## Command

```text
python3 scripts/run_oracle_0001.py --write-expected \
  --ghc .cache/ghc-native/src/_build/dist/bin/ghc
```

Working directory: repository root. Network: not used by the runner
(the compiler was already built). Flags: `-O0`.

## Timestamp

- File mtime (UTC): `2026-08-20T10:11:22Z`
- Host: aarch64-darwin
- Compiler string in the capture: `The Glorious Glasgow Haskell Compilation System, version 9.14 (Stable Haskell Edition)`
- Claimed `ghc_rev` in the capture JSON: `2c2ebfa8a18a017f023d3681efc98e6731281abd`
  (not independently bound to the binary in this uncommitted run)

## Artifact hashes

| Path | SHA-256 | Bytes |
|---|---|---:|
| `programs.json` (this capture) | `034cc254b56062ead87bfcc1c65fdc9034557e262e57053f6626c902d0a89119` | 1136 |
| `oracle/0001/src/DeepRec.hs` | `ae9e63323ca397772ebed466ac8213c4de50fc4cb3f02b4b62d7b1b9fbe74a74` | 251 |
| `oracle/0001/src/NodupOnce.hs` | `fe8349792a0493453661d6bce47cbc3d6983fb899c3bd70bce0ef9616cc62b63` | 388 |
| `oracle/0001/src/WeakChain.hs` | `273beb5ba9c7f0fcd483b7445dae3b9206279f1993ef611b86b5f2cfd59f1999` | 506 |
| `oracle/0001/src/WeakKeyDeadCycle.hs` | `63073cc5825e72ec31a9806836e7c8b618de07f3cfffb3cbe342c9e8465d705f` | 651 |
| `oracle/0001/src/WeakKeyLive.hs` | `b3054f92286b879d53ff635746f9f34c2c1f45cb83e43b1c677d68a0d1140d90` | 590 |

Source hashes are of the working-tree files at evidence preservation.
They were not committed before the run.

## Observed outputs (all compile_exit=0, run_exit=0)

| Program | stdout | Notes |
|---|---|---|
| DeepRec | `("STACK-001",200)\n` | Matches the program’s print of `deep 200`. |
| NodupOnce | `("STACK-006",1,1)\n` | `noDuplicate` path printed `1` twice (shared CAF). |
| WeakChain | `("HRP-003",True,True)\n` | Both weaks reported present while `k1` stayed live. |
| WeakKeyDeadCycle | `("HRP-002",False)\n` | Finalizer flag stayed `False` after two `performGC`. |
| WeakKeyLive | `("HRP-001",1,True,True)\n` | Key stayed live; both weaks reported present. |

Nothing crashed. The only surprising row is `WeakKeyDeadCycle`: the
program’s intended signal for “cycle collected / finalizer ran” was
`True`; the capture is `False`. That is an observation about this
invalid run, not a licensed change to comparison policy.

## What must not be done with this file

- Do not copy it to `oracle/expected/`.
- Do not drop `WeakKeyDeadCycle` from comparison because of this stdout.
- Do not treat `False` as a blessed expected result.
