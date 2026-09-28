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
