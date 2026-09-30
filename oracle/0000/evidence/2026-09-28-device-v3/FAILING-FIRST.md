<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 failing-first on base aa2f6892

Method: a scratch worktree at base `aa2f6892` (`git worktree add --detach
/tmp/dv-base aa2f6892`, removed after the runs) with ONLY the new test
files copied in (`tests/conformance/test_device_v3_*.py`,
`tests/conformance/device_v3/*.hs`,
`scripts/rts_mutations/device-*.patch`). Base RTS built there with `make
rts-build-fast rts-test-build-fast` (its own `.build`). No production
file from the branch was present.

| Suite | Result on base | Failing tests |
|---|---|---|
| `test_device_v3_allowlist` | FAILED (errors=1) | `setUpClass` (allowlist JSON absent) |
| `test_device_v3_launcher` | FAILED (failures=1) | `test_device_check_is_green` (DeviceCheck absent). The 4 exit-code tests pass on base: exit codes are unchanged by this slice (regression guards). |
| `test_device_v3_mutations` | FAILED (failures=10) | green-baseline + all 9 reds (patches do not apply: no `Device*`/`hsExit` targets). The 3 patch-hygiene checks pass (they validate the patch files, not production). |
| `test_device_v3_native` (full suite) | FAILED (failures=31) | every differential red per shim (see below); the native side builds and runs (rc=0) throughout, the Java probe fails (rc=1, DeviceCheck absent) |

Full native-suite per-shim record on base (`Ran 11 tests`, 31 failing
subtests). Every failure is the Java probe returning rc=1 while the
native probe returns rc=0:

| Shim / test | Base result |
|---|---|
| WriteDifferential `test_fd_routing_bytes_and_errno_match` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| IsattyDifferential `test_piped_fds_match` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| IsattyDifferential `test_pty_fds_match` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| IsattyDifferential `test_mixed_redirection_boundary` | FAIL (java probe rc=1) |
| FdReadyDifferential `test_empty_pipe_matches` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| FdReadyDifferential `test_data_pipe_matches` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| FdReadyDifferential `test_devnull_stdin_eof_boundary` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| FdReadyDifferential `test_native_badfd_cells_documented` | GREEN on base by design: native oracle only, touches no branch code; it pins the native side of the deliberate closed-fd non-mirror, so it cannot fail on base |
| LocaleDifferential `test_codeset_matches_across_locale_environments` | FAIL (all 14 level/locale subtests: java probe rc=1) |
| BoundThreadsDifferential `test_threaded_profile_matches` | FAIL (`-O0`, `-O1`: java probe rc=1) |
| ErrnoDifferential `test_badfd_write_then_get_matches` | FAIL (`-O0`, `-O1`: java probe rc=1) |

On the branch tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).

# DV fix-tip failing-first on parent 0fd15bd8

Method: a scratch worktree at parent `0fd15bd8` (`git worktree add
--detach /tmp/dvfix-parent 0fd15bd8`, removed after the runs) with ONLY
the new/changed test files copied in
(`tests/conformance/test_device_v3_{native,mutations,allowlist}.py`,
`tests/conformance/device_v3/ProbeBroken.hs`,
`tests/conformance/device_v3/ProbeEpipeExit.hs`,
`scripts/rts_mutations/device-*.patch`; the launcher suite is
byte-identical on parent). Parent RTS built there with `make
rts-build-fast rts-test-build-fast` (its own `.build`). No fix file from
the branch was present.

| Suite | Result on parent | Failing tests |
|---|---|---|
| `test_device_v3_native` | FAILED (failures=6) | `test_pty_stderr_redirected_matches` (-O0, -O1: Java `fd=2 ret=1 errno=9` vs native `ret=0 errno=25` — the DV-1 finding, byte-quoted); `test_broken_pipe_errno_matches` and `test_eagain_errno_matches` (-O0, -O1: Java probe rc=2, `write-broken` verb absent). The 2 isatty boundary tests pass on parent (characterization pairs, green by design); `test_epipe_stdout_top_handler_oracle` passes on parent (native-only pin, green by design); all 11 old tests pass. Six full parent runs: the same 6 failures each
time; one run additionally showed a one-off ERROR in the pre-existing
`test_data_pipe_matches` (-O0), which passed alone and in every other
run (load flake in untouched test/code; traceback not captured). |
| `test_device_v3_allowlist` | FAILED (failures=2) | the 2 new DV-6/DV-10 pins (row text absent on parent). The 9 old tests pass. |
| `test_device_v3_launcher` | OK (5/5) | unchanged suite; still green on parent (incl. `test_device_check_is_green` on the 40-check parent DeviceCheck). |
| `test_device_v3_mutations` | FAILED (failures=3) | `device-errno-nobind` and `device-write-epipe-ebadf` (new; hunk FAILED, no `bindFiber`/`errnoFor` targets on parent) and `device-errno-zero` (rebased hunk targets the new `get()`). The rebased `device-isatty-pipe-tty` applies to parent with fuzz and kills there too (same named check; a rebase, not a failing-first item). The 7 old mutants kill; hygiene and baseline pass. |

Semantic failing-first beyond absence:

- DV-2: the tip tree with ONLY `device-write-epipe-ebadf` applied (mutant
  `out-rts`/`out-test` as `BUILD_ROOT`) fails
  `test_broken_pipe_errno_matches` and `test_eagain_errno_matches` with
  Java `errno=9` against native `errno=32`/`errno=35` (4 failing
  subtests). The tests detect exactly the reverted mapping.
- DV-3: the new `DeviceCheck.java` does not compile against parent RTS
  sources (`cannot find symbol` for the fiber errno cell and the
  bind entry). Semantically, the `device-errno-nobind` mutant on the tip
  fails `errno: per-fiber cells across a scheduler yield` with `A=25
  B=25` (A reads B's ENOTTY on the shared cell — the review's scenario)
  plus the dispatcher-bind check (`fiber=0 host=9`).
- DV-4 is wording only (Main javadoc + READY); no test, failing-first N/A.

On the fix tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).
