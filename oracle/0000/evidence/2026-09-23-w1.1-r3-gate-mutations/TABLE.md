<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.1-r3-gate production-mutant runs (HR-3)

Replay: `make w1.1-r3-mutation-check EVIDENCE=oracle/0000/evidence/2026-09-23-w1.1-r3-gate-mutations`

Green baseline (invariants hold on production tip): `make check-rts-conc` / `w1.1-r3-evidence`.

| Mutant | Driver | Expect | Status |
|---|---|---|---|
| M1-drain-noop | gate | RED | RED-ok |
| M2-wake-keeps-link | gate | RED | RED-ok |
| M3-double-enqueue | gate | RED | RED-ok |
| M4-stale-accepted | gate | RED | RED-ok |
| M5-readers-fifo | gate | GREEN | GREEN-ok |
| M6-put-taker-full | gate | RED | RED-ok |
| M7-taker-before-readers | gate | RED | RED-ok |
| M8-shutdown-strands | gate | RED | RED-ok |
| M9-publish-swapped | rc4-correct | RED | RED-ok |
| M10-publish-plain | rc4-correct | RESIDUAL | RESIDUAL-GREEN |

Residuals: M5 (HR-4), M10 (HR-2 release→plain on ARM64).

