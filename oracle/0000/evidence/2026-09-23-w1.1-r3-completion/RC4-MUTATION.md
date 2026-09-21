<!-- SPDX-License-Identifier: Apache-2.0 -->
# RC-4 / CC-12 mutation mode (W1.1-r3)

Runnable committed mode: `java … ghcjvm.rts.Rc4RealThreadLitmus plant N`

Arms (matched observer loops / window):

| Arm | Meaning | Gate claim |
|---|---|---|
| `correct` | production `Thunk.publish` | forbidden == 0 (FN arm) |
| `plant` | ADR 0013 plant (state before payload) | hits > 0; beat 5/10 at n=400 |
| `plain` | plain field weakening control | hits > 0 |
| `global-lock` | plant under `RtsLock` | tears masked — **not** an ordering proof (RC-4) |

Flake: red statistical arms re-run once before believed; flake-to-green is a fail.
