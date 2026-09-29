<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix2 failing-first on parent 0d0d8e19

Method mirrors the fix-tip record: a scratch worktree at parent
`0d0d8e19` (`git worktree add --detach <scratch> 0d0d8e19`, removed after
the runs) with ONLY the new/changed test files copied in
(`jvm/rts/test/ghcjvm/rts/DeviceCheck.java`,
`tests/conformance/test_device_v3_{native,mutations}.py`,
`tests/conformance/device_v3/ProbePartial.hs`,
`scripts/rts_mutations/device-{isatty-pipe-tty,write-route-fd2,write-epipe-ebadf,write-default-epipe}.patch`;
the allowlist suite and the launcher suite are byte-identical on parent).
Parent RTS built there with `make rts-build-fast rts-test-build-fast`
(its own `.build`). No fix file from the branch was present. The new
`DeviceCheck.java` compiles against parent RTS sources (it references no
new errno constant: EDQUOT is resolved from `os.name` in-test).

| Suite | Result on parent | Failing tests |
|---|---|---|
| `DeviceCheck` | 44 ok, 1 FAIL, rc=1 | `write: errno mapping vectors`: `[Input/output error->32 want 5][Invalid argument->32 want 22][No such device or address->32 want 6][Device not configured->32 want 6][File too large->32 want 27][Disk quota exceeded->32 want 69][Disc quota exceeded->32 want 69][null->32 want 5]` — the DVF-2 finding (EPIPE default), byte-quoted. |
| `test_device_v3_native` | FAILED (failures=19) | `test_isatty_three_fd_matrix_matches` (12 subtests: 6 wirings x 2 levels — every wiring with a non-seekable non-tty fd; the `(pipe,pipe,pipe)` and `(pty,pty,file)` cells pass on parent, characterized); the 3 rewritten tty exact-match tests; `test_partial_write_short_count_matches` (-O0, -O1: Java `call=1 ret=-1 errno=35` vs native `call=1 ret=25536 errno=9` — the DVF-3 finding, byte-quoted); `test_pty_hangup_errno_matches` (-O0, -O1: Java `fd=1 ret=-1 errno=32` vs native `fd=1 ret=-1 errno=5` — the DVF-2 hangup finding, byte-quoted). All 13 old tests pass. |
| `test_device_v3_mutations` | FAILED (failures=4) | `test_baseline_device_check_is_green` (vectors red, same line as above); `device-write-default-epipe` (new), `device-write-epipe-ebadf` and `device-write-route-fd2` (rebased): each hunk FAILED on parent (`Hunk #1 FAILED`, no new-code target). The rebased `device-isatty-pipe-tty` applies to parent with fuzz and kills there too (same named check; a rebase, not a failing-first item). The 7 old mutants kill; hygiene checks pass. |
| `test_device_v3_allowlist`, `test_device_v3_launcher` | byte-identical suites; allowlist row text differs but no pin test covers the changed sentences (DV-6/DV-10 pins kept verbatim) | N/A (no new pin; behavior pins live in the native suite). |

In-stack failing-first (each fix commit went red-then-green on the branch):
DVF-2 vectors red at `6329871d`, green at `b6a17448`; DVF-3 partial test
red at `417b8bbc`, green at `2f0b430c`; DVF-1 matrix + rewritten matches
red (15 failures) at `5486ef1c`, green at `f4b09f89`.

Semantic failing-first beyond absence (mutant trees as `BUILD_ROOT`):

- DVF-2: the tip tree with ONLY `device-write-epipe-ebadf` applied fails
  `test_pty_hangup_errno_matches` with Java `fd=1 ret=-1 errno=9` against
  native `fd=1 ret=-1 errno=5` (2 failing subtests). The differential
  detects exactly the reverted mapping.
- DVF-1: the tip tree with ONLY `device-isatty-pipe-tty` applied fails
  `test_isatty_three_fd_matrix_matches` in 12 of 16 cells (the 4 passing
  cells are `(file,pty,pty)` and `(pty,pty,file)` x 2 levels, where every
  non-seekable fd is a tty so the mutant agrees).
- DVF-3: no `DeviceCheck`-killed mutant exists (a partial write needs a
  nonblocking pipe, which pure Java cannot arrange in-process); the
  partial differential is the killer, red on parent (above) and green on
  the tip.

On the fix tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).
