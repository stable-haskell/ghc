<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix3 evidence (DV3F2-1/DV3F2-2, 2026-09-29)

Parent `c71b2376`, branch `agent/grok/device-v3`. All logs below were
produced on the fix tip with a clean tree. Oracle: pinned GHC 9.14
(`-O0`/`-O1`, `-threaded`). JVM: Temurin 25.0.3 (`--release 25`).
Measured on aarch64-darwin. No absolute worktree path appears in any
committed log (the 2026-09-28 dir's 3 warning lines were sanitized in
the verdict-authorized hygiene commit on this tip).

- `device-check.log`: `java -cp .build/jvm/rts:.build/jvm/rts-test
  ghcjvm.rts.DeviceCheck` — 49/49 `ok`, exit 0 (parent: 45/45; the 4
  new checks are the PollThenWrite write-interrupt probe, the
  isatty-interrupt probe, the /proc classifier vectors, and the
  /proc-vs-console branch selection).
- `device-suites.log`: `python3 -m unittest
  tests.conformance.test_device_v3_native
  tests.conformance.test_device_v3_allowlist
  tests.conformance.test_device_v3_launcher` — 37/37 OK (native
  differentials 21, allowlist schema 11, launcher 5; the matrix split
  adds one test).
- `device-mutations.log`: `python3 -m unittest
  tests.conformance.test_device_v3_mutations` — 16/16 OK: green baseline
  plus 12 RED mutant kills, each with its named `FAIL` line, plus the
  patch-hygiene checks (single hunk, slice-local paths, table == patches
  on disk). Both rebased mutants
  (`device-write-route-fd2`, `device-isatty-pipe-tty`) kill.
- `FAILING-FIRST.md`: the in-stack red/green record (each failing-first
  commit went red, then green with its fix), with exact red signatures,
  plus the scratch swap-in kills.
- No `ProcessBuilder` remains in `Device*` production code
  (`grep -rn ProcessBuilder jvm/rts/src/ghcjvm/rts/Device*.java` is
  empty; the `DeviceCheck` harness fork machinery in the test tree is
  not production code).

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

Adjacent gate on the fix tip (transcript in the READY file, not committed
here): SelfCheck 194 ok / 0 FAIL, rc=0 — count unchanged from parent
`c71b2376` (scratch-worktree base run: DeviceCheck 45/0, SelfCheck
194/0). No shared file (Fiber/Dispatcher/Scheduler/Thunk/SelfCheck and
the rest of the manifest's do-not-touch list) is touched by this fix
tip, so no other adjacent gate covers new code.

Console-bit rule (measured on this host with a scratch probe, one run
per wiring; the TD pins encode it): `System.console()` is non-null iff
stdin AND stdout are both ptys (stderr, seekable or not, is
irrelevant). Seekability measured alongside: file/null seekable,
pty/pipe not, in every wiring.

Owed Linux re-measures (LOW DV3F2-4, recorded not measured — this tip
ran on Darwin only): C-locale strerror texts for the `errnoFor` table
(verified on Darwin for the Darwin variants `Device not configured`
and `Disc quota exceeded`; the Linux variants `No such device or
address` and `Disk quota exceeded` are libiconv/libc text, unrun
here), EDQUOT 122 (the `os.name` selection is pinned in-test via
`hostEdquot`, but the Linux value never executed here), pipe capacity
65536 assumed by the DVF-3 differential (same default on Linux, unrun
here), ENXIO text selection, and the /proc-link-target branch of the
isatty heuristic end to end (the classifier vectors pin the rule
in-process on every platform; a Linux matrix run is owed). A wrong
value in any of these falls back loudly (EIO default, pinned encoder
rule, or a red differential), never silently.
