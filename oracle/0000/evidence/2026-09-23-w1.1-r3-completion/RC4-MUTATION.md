<!-- SPDX-License-Identifier: Apache-2.0 -->
# RC-4 / CC-12 (W1.1-r3-gate)

Runnable: `java … ghcjvm.rts.Rc4RealThreadLitmus all 400`

Arms (matched observer: `OBS_ITERS=8192` plain state + payload on every arm):

| Arm | Meaning | Gate claim |
|---|---|---|
| `correct` | production `Thunk.publish` | forbidden == 0; **FN bound** from plant p_hat |
| `plant` | one `plantPublishStateBeforePayload(fresh)` (no null self-write) | hits > 0; beat 5/10 at n=400 |
| `plain` | plain field state-before-payload control | hits > 0 |
| `global-lock` | plant under `RtsLock` | tears masked — **not** an ordering proof (RC-4) |

Production mutants (scratch): `make w1.1-r3-mutation-check`

| Mutant | Expect |
|---|---|
| M9 swap (state before payload) | RED on `correct` arm |
| M10 `setRelease` → plain `STATE.set` | **RESIDUAL** on ARM64 (matched observer 0/400; HR-2) |

Flake: red statistical arms re-run once before believed; flake-to-green is a fail.
