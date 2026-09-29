<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix3 failing-first (in-stack red/green)

Each failing-first commit below was run red on the branch before its
fix commit went green. Exact signatures quoted (byte-quoted where the
harness quotes). No parent-worktree overlay: the new `DeviceCheck.java`
references new production methods (`DeviceTty.terminalTarget`,
`DeviceTty.procTerminal`), so it cannot compile against the parent
tree; the red side is covered in-stack instead, which is stronger (same
tree, same build).

- DV3F2-1 probes red at `bdfa4a80` (DeviceCheck 45 ok, 2 FAIL, rc=1):
  `FAIL write: interrupted thread still writes (PollThenWrite
  w1/w2/main-w3): rc=0 out="" err="ready=-1 errno=4 w1=-1 e1=5 w2=-1
  e2=5 flag=1 main-w3=-1 main-e3=5\n"` — the reviewer's repro shape
  exactly (fd 1 destroyed for the whole process; no marker byte
  lands); `FAIL isatty: set flag still answers, fd not lost: rc=0
  out="r0=0 e0=25 flag=1 r0b=0 e0b=25 ready=-1\n" err=""` — fd 0 lost
  (data pipe reads -1/EBADF after the query). Green at `82f6d1e6`
  (47/47): `w1=3 w2=3 main-w3=3` with markers landed and `flag=1`;
  `ready=1`.
- DV3F2-2 matrix red at `12cac045` (IsattyDifferential FAILED,
  failures=15: the 12 TD-matrix subtests, 6 wirings x 2 levels, plus
  the 3 renamed `*_target_defined` tests). Every failure is on
  `assertEqual(jrep, want_j)` — the `test(1)` code answers the native
  bytes where the heuristic pins diverge; every `assertEqual(nrep,
  want_n)` passed, so all native pins are oracle-verified. The exact
  split (`test_isatty_three_fd_matrix_matches`, partition pins
  8 == 2 + 6) passes on `test(1)` code. Green at `af26b703` (8/8).
- LOW drain (strictly stronger assertions, green at `bb8cdd2a`):
  parent-`DeviceWrite` swap-in on the tip tree fails
  `test_partial_write_short_count_matches` on both levels (Java
  `call=1 ret=-1 errno=35` vs native `call=1 ret=25536 errno=9`);
  a scratch corrupt-first-byte mutant (reports unchanged, first
  payload byte `x`->`Q`, never committed) fails ONLY the new drain
  assertions on both levels (`Qxxx...` vs `xxxx...`, 65536 bytes),
  proving they are non-vacuous. Tree restored and rebuilt after each
  swap (only the test file differs from the tip).
- Mutant rebases: `device-write-route-fd2` (folded into `82f6d1e6`)
  and `device-isatty-pipe-tty` (folded into `af26b703`) each verified
  to apply with the harness's exact `patch -p1 --forward --batch`
  before commit; the 16/16 mutation run on the tip kills both under
  their original named `FAIL` lines. (Rebase note: an 8-line leading
  context form of the isatty patch is rejected by GNU patch 2.8 while
  `git apply` accepts it; the committed patch is the canonical
  `diff -u` 3/3 form with an empty-line blank context, which both
  accept and which keeps `git diff --check` clean.)

On the fix tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).
