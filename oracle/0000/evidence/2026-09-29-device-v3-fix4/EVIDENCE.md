<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix4 evidence (DV3F3-1..DV3F3-4, 2026-09-29)

Parent `154545e9` (fix3 tip), branch `agent/grok/device-v3`. All
logs below were produced on the fix tip with a clean tree. Oracle:
pinned GHC 9.14 (`-O0`/`-O1`, `-threaded`). JVM: Temurin 25.0.3
(`--release 25`). Measured on aarch64-darwin. No absolute worktree
path appears in any committed log (the two `ResourceWarning` lines
the new lock-wait pty runner first emitted were fixed at the source
— the runner now closes the child pipes — not sanitized).

- `device-check.log`: `java -cp .build/jvm/rts:.build/jvm/rts-test
  ghcjvm.rts.DeviceCheck` — 52/52 `ok`, exit 0 (parent: 49/49; the 3
  new checks are the `write-lock-interrupt` lock-wait probe, the
  fake-`/proc`-root per-fd check, and the `isatty-closed` probe).
- `device-suites.log`: `python3 -m unittest
  tests.conformance.test_device_v3_native
  tests.conformance.test_device_v3_allowlist
  tests.conformance.test_device_v3_launcher` — 38/38 OK (native
  differentials 22, allowlist schema 11, launcher 5; the +1 over
  fix3's 37 is `test_lock_wait_interrupt_pty_stdin_readable`).
- `device-mutations.log`: `python3 -m unittest
  tests.conformance.test_device_v3_mutations` — 16/16 OK: green
  baseline plus 12 RED mutant kills, each with its named `FAIL`
  line, plus the patch-hygiene checks. The rebased
  `device-write-route-fd2` mutant kills under its original named
  `FAIL`; `device-isatty-pipe-tty` still applies unrebased and
  kills.
- `FAILING-FIRST.md`: the in-stack red/green record (each
  failing-first commit went red, then green with its fix), with
  exact red signatures. DV3F3-2 is green-at-introduction with
  4-way rule discrimination (recorded, same standing as fix3's LOW
  drain).

Reproduce (offline, from the worktree root, `JAVA_HOME` set to the pinned
Temurin, inside `nix develop --offline`, every run under `timeout 550`):

```
make rts-build-fast rts-test-build-fast
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.DeviceCheck < /dev/null
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck < /dev/null
python3 -m unittest tests.conformance.test_device_v3_native \
  tests.conformance.test_device_v3_allowlist \
  tests.conformance.test_device_v3_launcher \
  tests.conformance.test_device_v3_mutations
```

Adjacent gate on the fix tip (transcript in the READY file, not
committed here): SelfCheck 194 ok / 0 FAIL, rc=0 — count unchanged
from the fix3 tip. No shared file (Fiber/Dispatcher/Scheduler/
Thunk/SelfCheck and the rest of the manifest's do-not-touch list)
is touched by this fix tip, so no other adjacent gate covers new
code.

Owed Linux runs (this tip ran on Darwin only; each item names the
exact command the Linux runner must execute, from the worktree root
inside `nix develop --offline` on a Linux host with `/proc`):

1. DV3F3-2 real-`/proc` branch end to end (before any
   "exact on Linux" release claim):
   `python3 -m unittest
   tests.conformance.test_device_v3_native.IsattyDifferential`
   — on Linux every cell must take the exact branch
   (`jrep == nrep`); any TD-branch failure is a rule bug, never
   silent.
2. DV3F3-3 Linux re-measure of the three native pins (currently
   Darwin-measured, asserted on both branches):
   `python3 -m unittest
   tests.conformance.test_device_v3_native.IsattyDifferential.test_pty_stdout_redirected_target_defined
   tests.conformance.test_device_v3_native.IsattyDifferential.test_pty_stdin_devnull_target_defined
   tests.conformance.test_device_v3_native.IsattyDifferential.test_mixed_redirection_target_defined`
   — if the Linux `nrep` bytes match the Darwin pins, update the
   constant comments to Linux-confirmed; if they differ,
   investigate before re-pinning (a native drift must not move
   both sides together — that is what the pins are for).
3. Carried from fix3 (unchanged, still owed): C-locale strerror
   texts, EDQUOT 122, pipe capacity 65536, ENXIO text selection —
   see the fix3 evidence notes. A wrong value in any of these
   falls back loudly (EIO default, pinned encoder rule, or a red
   differential), never silently.
