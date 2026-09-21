<!-- SPDX-License-Identifier: Apache-2.0 -->
# I3-8 goal0000 timing

FACT. `scripts/ghc_jvm.py` `build_steps` always runs the frontend, the validator, the compiler, and the link. There is no early return that reuses a previous JAR.

FACT. The infra2 check-report log `infra2-check-report-092f4299-logs/goal0000-tests.log` says `Ran 2 tests in 3.501s`. That number is unittest's own timer. The recipe's `make frontend jvm` is outside it.

FACT. On this machine, after `make jvm`, `RecursiveEscapingFun` (four fixture×level builds, javap, and runs) passed in **8.337s**. The test requires a `*.jstg.json` in that build's temp directory, so a cached JAR with no frontend run fails. A discover that hit the seal assertion and stopped reported `Ran 5 tests in 6.945s` of unittest time and 16.16s of `/usr/bin/time` real, including `nix develop` startup.

INFERENCE. 3.501s is not a skip in the source. It is faster than the 8.337s warm run here, so it is not a figure to cite as the cost of the suite. The reviewer's 43.8s cold and 24.5s warm were not reproduced on this already-warm tree. The gate log stays a pass/fail record; `goal0000-seal-wall-s=` in later logs is the suite's own clock.
