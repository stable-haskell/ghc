<!-- SPDX-License-Identifier: Apache-2.0 -->
# Partial-pattern worker in tail-bottom position

`Main.hs` drives the tail-bottom exemption surface through an ordinary
`main :: IO ()`: a partial worker `pair :: [Int] -> (# Int#, Int# #)`
(`NOINLINE`, one equation `pair (I# n : _) = (# n, n +# 1# #)`)
appears as the case scrutinee `pair xs` in `caller :: [Int] -> Int`
(`NOINLINE`, `case pair xs of (# a, b #) -> ...`) -- the scrutinee
itself is not the tail call. The targeted bottom tail is the
generated `patError` inside the partial `pair` worker, whose declared
reps (`(# Int#, Int# #)`) differ from the tail result flowing to the
caller (lifted `Int`). That rep mismatch at an unreachable-after-raise
tail is the tail-bottom geometry; the throwing path never returns a
value, so the exemption admits it. Without the exemption this program
does not compile on the JVM backend -- the compile itself is the
first assertion.

`main` runs both legs. The normal leg checks the exact tuple content
through the caller (`caller [41] == 41042`, i.e. `(# 41#, 42# #)`).
The throwing leg forces `caller []` outside the caller with
`try (evaluate ...)` (`Control.Exception`, `PatternMatchFail`,
`conformance/exception/CatchEvaluate` convention) and requires a
caught `Left` carrying `PatternMatchFail`: no crash, no hang, no
forged `Right` return, and no unrelated backend/primitive failure
mistaken for the intended `patError` unwind. There is no handler
inside the caller or the worker. Success prints exactly
`tailthrow:ok\n` (13 bytes). Each failed predicate has a distinct
`tailthrow:*` error label and must fail the run.

Shared-vs-target-defined: the caught-`PatternMatchFail` outcome, the
exact good-leg value, the 13 stdout bytes, empty stderr, and exit 0
are semantically shared and asserted identically on native GHC and
the JVM. The exception's message text and carrier are target-defined
and never compared -- only the `PatternMatchFail` identity caught
outside the caller is observed.

Scope is runtime evidence only: compile-admits plus catchable-outside
on the four cells (native `-O0`/`-O1`, installed JVM `-O1`, JVM `-O0`
opt-in). Admission-geometry coverage stays in `DeadEndTailCallCheck`
(`tupleThrowerPositive` leg: `LitE0` body, no handler/emission/run);
this e2e supplies the handler/emission/run the unit check does not
prove, and duplicates none of its Admission assertions.

`tests/e2e/test_packaged_haskell_partial_tail_throw.py` copies this
exact source into fresh directories outside the checkout. Native GHC
compiles it separately at `-O0` and `-O1`. The installed CLI compiles
fresh source at `-O1`; a separate explicit opt-in covers `-O0` after
`-O1` qualification. Only the resulting jar is copied into the JVM
run directory. Both backends require exit 0, exactly 13 stdout bytes,
and empty stderr. The existing demo and sandbox helpers provide
sanitized environments, restricted filesystem access, no network,
owned process cleanup, and separate stdout/stderr logs. Compile wall
limits are 1,800 seconds; runtime wall limits are 120 seconds; native
runtime CPU is limited to 60 seconds. Sources and artifacts are
retained before execution.

The prepared install must be refreshed with the current tail-bottom
Admission fix before JVM qualification, using the accepted boot
snapshot and frontend producer. The test checks the installed driver
against this tree, reads the install's recorded JDK, and never
installs, rebuilds the frontend, or falls back to a cached Main
program. `DeadEndTailCallCheck` and compiler oracles stay untouched.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_TAILTHROW_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_partial_tail_throw.PackagedHaskellPartialTailThrow.test_native_O0 \
    tests.e2e.test_packaged_haskell_partial_tail_throw.PackagedHaskellPartialTailThrow.test_native_O1 -v
GHC_JVM_TAILTHROW_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_partial_tail_throw.PackagedHaskellPartialTailThrow.test_01_installed_O1 -v
GHC_JVM_TAILTHROW_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_TAILTHROW_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_partial_tail_throw.PackagedHaskellPartialTailThrow.test_02_installed_O0 -v
```

Status: QUALIFIED 4/4 (2026-10-16). First window (exec6555, install
a7f0f161-wiring rts 367e495c/compiler a0eda0e9): native O0/O1 +
installed JVM O1/O0 ALL PASS, exact 13B `tailthrow:ok`, empty stderr,
exit 0, 98.29s, binding `f2e83e844664f2459`
(`out/partial-tail-throw-qual-20261016/`). Re-qualified after the
nullary compiler change (exec48066, install 04b4a06c-nullary rts
d2208cf4/compiler 9bab343a): JVM O1/O0 PASS same 13B/empty/0, 71.34s,
+ unchanged native2 => 4/4 (binding `dc3baad447ea3ecb`,
`out/partial-tail-throw-nullary-requal-20261016/`). No
reruns on unchanged relevant inputs. Missing selectors produce
explicit `SKIP (NOT ACCEPTANCE)` results; a skip is never a passed
acceptance case.
