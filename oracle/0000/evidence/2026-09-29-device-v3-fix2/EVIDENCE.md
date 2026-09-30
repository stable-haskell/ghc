<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix2 evidence (DVF-1/DVF-2/DVF-3, 2026-09-29)

Parent `0d0d8e19`, branch `agent/grok/device-v3`. All logs below were
produced on the fix tip with a clean tree. Oracle: pinned GHC 9.14
(`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14`,
`-O0`/`-O1`, `-threaded`). JVM: Temurin 25.0.3 (`--release 25`).
Measured on aarch64-darwin. No absolute worktree path appears in any
committed log (LOW DVF-5(b)).

- `device-check.log`: `java -cp .build/jvm/rts:.build/jvm/rts-test
  ghcjvm.rts.DeviceCheck` — 45/45 `ok`, exit 0 (incl. the corrected
  errno-mapping vectors, the live broken-pipe fork, the file-stdio
  isatty fork, and the new `write-partial` probe verb).
- `device-suites.log`: `python3 -m unittest
  tests.conformance.test_device_v3_native
  tests.conformance.test_device_v3_allowlist
  tests.conformance.test_device_v3_launcher` — 36/36 OK (native
  differentials 20, allowlist schema 11, launcher 5).
- `device-mutations.log`: `python3 -m unittest
  tests.conformance.test_device_v3_mutations` — 16/16 OK: green baseline
  plus 12 RED mutant kills, each with its named `FAIL` line, plus the
  patch-hygiene checks (single hunk, slice-local paths, table == patches
  on disk).
- `FAILING-FIRST.md`: the same suites on parent `0d0d8e19` (scratch
  worktree with only the test files copied over) — red as required, with
  the exact failing test names — plus the mutant-tree semantic record.

Reproduce (offline, from the worktree root, `JAVA_HOME` set to the pinned
Temurin, inside `nix develop --offline`):

```
make rts-build-fast rts-test-build-fast
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.DeviceCheck < /dev/null
python3 -m unittest tests.conformance.test_device_v3_allowlist \
  tests.conformance.test_device_v3_native \
  tests.conformance.test_device_v3_launcher \
  tests.conformance.test_device_v3_mutations
```

Adjacent gate on the fix tip (transcript in the READY file, not committed
here): SelfCheck 194 ok / 0 FAIL, rc=0 (count unchanged from the parent
tip). No shared file (Fiber/Dispatcher/Scheduler/Thunk/Linker/Primops) is
touched by this fix tip, so no other adjacent gate covers new code;
primops-check / CompilerAbiCheck / goal0005-negative cover untouched
areas and are not re-run.
