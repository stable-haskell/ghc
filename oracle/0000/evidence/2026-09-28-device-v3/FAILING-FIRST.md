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
| `test_device_v3_mutations` | FAILED (failures=9) | green-baseline + all 8 reds (patches do not apply: no `Device*`/`hsExit` targets). The 2 patch-hygiene checks pass (they validate the patch files, not production). |
| `test_device_v3_native.WriteDifferential` | FAILED (failures=2) | both levels (`-O0`, `-O1`): java probe rc=1, DeviceCheck absent |

On the branch tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).
