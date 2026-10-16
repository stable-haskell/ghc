<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell clock acceptance

`Main.hs` uses both `GHC.Clock` APIs through an ordinary `main :: IO ()`.
It samples `n0, d0, n1`, performs `delay# 20000#` (20,000 microseconds),
then samples `n2, d1, n3`. Success prints exactly `clock:ok\n` (9 bytes).
Each failed predicate has a distinct error label and must fail the run.

The predicates require ordered nanosecond and Double readings, each Double
inside its surrounding nanosecond readings converted to seconds using the
pinned GHC.Clock formula, and `n2 - n1 >= 17000000`. This 17 ms lower bound
is declared before measurement: the 20 ms request minus the previously
reviewed 3 ms timer granularity allowance. There is no absolute origin or
maximum elapsed-time assertion. This is a semantic sample, not a benchmark.
Clock readings are never compared with TimerService or FD deadlines.

The raw delay is wrapped as an IO action; execution still uses the normal
installed compiler, JarMain, and runMainIO path. High-level `threadDelay`
acceptance remains separately maintained in `timer-delay`; its TimerManager
strict-link blocker is not bypassed or reclassified by this fixture.

`tests/e2e/test_packaged_haskell_clock.py` copies this exact source into fresh
directories outside the checkout. Native GHC compiles it separately at
`-O0` and `-O1`. The installed CLI compiles fresh source at `-O1`; a separate
explicit opt-in covers `-O0` after `-O1` qualification. Only the resulting jar is
copied into the JVM run directory. Both backends require exit 0, exactly
9 stdout bytes, and empty stderr. The existing demo and sandbox helpers
provide sanitized environments, restricted filesystem access, no network,
owned process cleanup, and separate stdout/stderr logs. Compile wall limits
are 1,800 seconds; runtime wall limits are 120 seconds; native runtime CPU
is limited to 60 seconds. Sources and artifacts are retained before execution.

The prepared install must be refreshed with the current clock RTS and compiler
before JVM qualification, using the accepted boot snapshot and frontend
producer. The test checks the installed driver against this tree, reads the
install's recorded JDK, and never installs, rebuilds the frontend, or falls
back to a cached Main program. The existing independent clock oracles remain
unchanged.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_CLOCK_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_clock.PackagedHaskellClock.test_native_O0 \
    tests.e2e.test_packaged_haskell_clock.PackagedHaskellClock.test_native_O1 -v
GHC_JVM_CLOCK_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_clock.PackagedHaskellClock.test_01_installed_O1 -v
GHC_JVM_CLOCK_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_CLOCK_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_clock.PackagedHaskellClock.test_02_installed_O0 -v
```

Status: QUALIFIED 2026-10-16 (Root outer runs on prefix
/tmp/jvm-ghc-clock-install-101a9e4e): native -O0/-O1 + installed JVM -O1
(3/3, 43.6 s) + explicit installed JVM -O0 (1/1, 40.9 s); exact `clock:ok\n`
9 bytes, empty stderr, exit 0 each; stable inputs; no skips/errors. Scope:
NSec/Double order + brackets + 17 ms lower bound around the raw 20 ms delay
through normal entry/JarMain/runMainIO; no high-level TimerManager startup
claim. Missing selectors still produce explicit `SKIP (NOT ACCEPTANCE)`
results; a skip is never a passed acceptance case.
