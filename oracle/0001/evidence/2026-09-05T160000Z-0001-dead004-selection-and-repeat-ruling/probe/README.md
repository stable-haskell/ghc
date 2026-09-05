<!-- SPDX-License-Identifier: Apache-2.0 -->
# DEAD-004 thread-handle probe

`ac6: false`. Measurement only. This directory does **not** select S-3.

## Why

DEAD-004 is `spec=silent`. S-3 was WITHDRAWN: its original probe kept the MVar
in `main`, and `S3Fixed.hs` bound `tid`, waited, then branched on `keepTid`
using `tid` in both arms, so the wait continuations were identical. This probe
exists so a reviewer can read Core/STG liveness instead of prose.

## Construction

One binary, four **top-level** arms (`Dead004.hs`). The blocked MVar is
allocated inside the fiber. Main never holds it.

| Arm | Construction |
|---|---|
| A HELD | `tid <- forkIO ...`; `timeout 4s`; **then** `evaluate (length (show tid))` |
| B DROPPED | `_ <- forkIO ...`; nothing after the wait mentions `tid` |
| C HELD-THEN-DROPPED | `evaluate (length (show tid))` **before** the wait; never after |
| P POSITIVE CONTROL | S2Fixed cycle: fork **both** waiters, then observe |

`liveness.txt` quotes the STG dump of this compile. A's wait continuation
closes over `tid`. B's does not. C's wait continuation closes over a `Bool`
and the result `MVar`, not `tid`.

## Toolchain

See `TOOLCHAIN.txt`. Compiler is the Goal 0020 artifact:

- path: `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
- sha256: `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`
- flags: `-O0 -threaded` (default `-I`; no `-I` override)

Capture: `./dead004 > runs/run-NN.txt 2>&1; R=$?` then `echo exit=$R >> log`.
No pipelines.

## Counts (N=20 per arm, bound ~3/20 = 15%)

| Arm | BLOCKED | TIMEOUT | other |
|---|---:|---:|---:|
| P | 20 (classifiedCount=2) | 0 | 0 |
| A | 0 | 20 | 0 |
| B | 20 | 0 | 0 |
| C | 20 | 0 | 0 |

P is BLOCKED on every run. The idle GC fired in the same process as A/B/C.
This is a sampling bound. It does not establish a construction-zero.

## What this licenses (not a selection)

**A=TIMEOUT, B=BLOCKED, C=BLOCKED.**

This licenses: a user-reachable `ThreadId` is a true semantic root for its
fiber; a blocked fiber is classified only when the fiber itself is not
semantically reachable — its resource being unreachable is NECESSARY, NOT
SUFFICIENT. That makes DEAD-004's required observation
`tidLive=true -> blockedDelivered=false`, and the current prototype
(`spikes/deadlock/src/ghcjvm/deadlock/DeadlockPass.java:114`, which delivers
on `!marked(resource)` alone) is then **FAIL-IMPLEMENTATION**.

This directory does not edit `SELECTED-SEMANTICS.md`. Selecting a profile is
the governor's call on this evidence.
