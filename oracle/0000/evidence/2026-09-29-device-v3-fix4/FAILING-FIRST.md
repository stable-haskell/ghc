<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 fix4 failing-first (in-stack red/green)

Each failing-first commit below was run red on the branch before its
fix commit went green. Exact signatures quoted (byte-quoted where the
harness quotes). No parent-worktree overlay: the new `DeviceCheck.java`
references new production methods (`DeviceTty.procTerminal` overload,
widened `channelFor`), so it cannot compile against the parent tree;
the red side is covered in-stack instead, which is stronger (same
tree, same build).

- DV3F3-1 lock-wait red at `dd2d3b1b` on the old
  clear-before-monitor code: B reports `-1`/`eB=5`, `main-w3=-1`,
  B/M bytes lost (`outlen` 262144 — only A's fill lands),
  `bstate=BLOCKED`, `ready=1`. The fd-1 kill the verdict named,
  now through the monitor-wait window rather than the entry-flag
  window. Green at `00c4fd3b` (DeviceCheck 50/50; the pty-stdin
  `WriteDifferential` twin green): B's and main's bytes land,
  flag restored, stdin still readable.
- DV3F3-2 fake-root check green at introduction in `8bd1314c`
  (no red side: the `procTerminal(fdDir, fd)` overload is new
  code, so there is no old behavior to fail against — same
  standing as fix3's LOW drain). Non-vacuity is the 4-way rule
  discrimination in the single new check: `0 -> /dev/pts/3`
  answers TRUE, `1 -> pipe:[1]` FALSE, `2 -> socket:[2]` FALSE,
  missing `3` null (`f0=TRUE f1=FALSE f2=FALSE f3=null`). A
  broken `readSymbolicLink` glue or a wrong classifier flips at
  least one vector. DeviceCheck 51/51 at that commit.
- DV3F3-3 native pins red at `7363b41e` with sentinel values:
  all 3 renamed mixed-wiring tests red, proving the
  `NATIVE_PTY_STDOUT_REDIRECTED` / `NATIVE_PTY_STDIN_DEVNULL` /
  `NATIVE_MIXED_REDIRECTION` constants are wired into the
  assertions on both branches. Green at `bf342938` with the
  C-measured Darwin bytes (IsattyDifferential 8/8); the values
  match the fix3 `DARWIN_TD_REPORTS` natives for the same wirings
  modulo probe order, confirming the measurement.
- DV3F3-4 closed-fd red at `6ad4f4df`: `rc=0 out="r0=0 e0=25
  open=0"` — the verdict's errno 25 where native gives 9,
  reproduced through the heuristic fall-through (`open=0` pins
  the close really happened). Green at `2bb22cf5` (DeviceCheck
  52/52): the closed std channel answers `r0=0 e0=9`, matching C.
- Mutant rebase: `device-write-route-fd2` (folded into `00c4fd3b`)
  verified to apply with the harness's exact `patch -p1 --forward
  --batch` before commit (canonical `diff -u` 3/3 form,
  mechanical rebase, same one-line mutation, same named FAIL);
  the 16/16 mutation run on the tip kills it under its original
  named `FAIL` line. `device-isatty-pipe-tty` still applies
  unrebased and kills.

On the fix tip the same suites are green (see `device-suites.log`,
`device-mutations.log`, `device-check.log`).
