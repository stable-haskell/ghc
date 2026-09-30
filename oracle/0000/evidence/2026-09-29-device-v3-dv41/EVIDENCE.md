<!-- SPDX-License-Identifier: Apache-2.0 -->
# Device v3 DV4-1 evidence (std fd closed before exec, 2026-09-29)

Base `d0bc202f` (fix4 tip), branch `agent/grok/device-v3`. JVM:
Temurin 25.0.3 (`openjdk 25.0.3 2026-04-21 LTS,
Temurin-25.0.3+9, mixed mode, sharing`). C: nix-shell `cc` (clang
21.1.8, arm64-apple-darwin). Measured on aarch64-darwin. No worktree
path appears below (`$D` is a scratch dir; `$JAVA_HOME` is the pinned
Temurin).

## Shape

A std fd closed BEFORE EXEC (DV4-1, the original DV3F3-4
reproducer): pty stdin/stdout, fd 2 closed in the child after the
stdio wiring and before exec. Raw C answers `0/EBADF`; the JVM has
already reused the freed descriptor at startup (observed:
`lib/modules`, a regular file), so the seekability probe succeeds
and `DeviceTty.isatty` answers `0/ENOTTY`. `DeviceWrite.write` on a
fd closed before exec answers `-1/EBADF`, matching C.

The committed `IsattyDifferential.
test_stderr_closed_before_exec_target_defined` pins the Java report
only: the GHC oracle probe cannot show the C side of this shape —
the threaded RTS itself claims fd 2 at startup (run 3 below) — and
the suite has no C toolchain dependency. The C half is quoted here.

## Scratch probes (not committed)

`c-isatty.c`: bad-fd-first `isatty` on 99/0/1/2, `fd=N ret=R
errno=E` lines on stdout:

```
#include <errno.h>
#include <stdio.h>
#include <unistd.h>
int main(void) {
  errno = 0;
  int r99 = isatty(99);
  int e99 = errno;
  int r0 = isatty(0); int e0 = errno;
  int r1 = isatty(1); int e1 = errno;
  int r2 = isatty(2); int e2 = errno;
  printf("fd=99 ret=%d errno=%d\n", r99, e99);
  printf("fd=0 ret=%d errno=%d\n", r0, e0);
  printf("fd=1 ret=%d errno=%d\n", r1, e1);
  printf("fd=2 ret=%d errno=%d\n", r2, e2);
  return 0;
}
```

`c-write1.c`: one-byte `write(1)`, report on stderr (fd 2 open):

```
#include <errno.h>
#include <stdio.h>
#include <unistd.h>
int main(void) {
  errno = 0;
  ssize_t w = write(1, "W", 1);
  int ew = errno;
  fprintf(stderr, "write1 ret=%zd errno=%d\n", w, ew);
  return 0;
}
```

`Fd1WriteProbe.java`: `DeviceWrite.write(1, STATIC "W", 1)`,
report on stderr:

```
import ghcjvm.rts.Addr;
import ghcjvm.rts.DeviceErrno;
import ghcjvm.rts.DeviceWrite;
public final class Fd1WriteProbe {
  public static void main(String[] argv) {
    long r = DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'W'}), 1L);
    System.err.println("write1 ret=" + r + " errno=" + DeviceErrno.get());
  }
}
```

Build (from the worktree root, `nix develop --offline`, RTS
classes under `.build`):

```
cc -O2 -o $D/c-isatty c-isatty.c
cc -O2 -o $D/c-write1 c-write1.c
javac -cp .build/jvm/rts:.build/jvm/rts-test -d $D Fd1WriteProbe.java
```

Each run below closes the named fd in the child via `preexec_fn`
after the stdio wiring, before exec (the committed
`run_pty_stderr_closed` helper does the same for run 2).

## Run 1 (C): pty stdio, fd 2 closed

Command: `$D/c-isatty` with stdin+stdout on a pty slave.

```
rc=0 stderr=b''
fd=99 ret=0 errno=9
fd=0 ret=1 errno=9
fd=1 ret=1 errno=9
fd=2 ret=0 errno=9
```

## Run 2 (Java): pty stdio, fd 2 closed

Command: `java -Xmx1g -cp .build/jvm/rts:.build/jvm/rts-test
ghcjvm.rts.DeviceCheck probe isatty` with stdin+stdout on a pty
slave.

```
rc=0 stderr=b''
fd=99 ret=0 errno=9
fd=0 ret=1 errno=9
fd=1 ret=1 errno=9
fd=2 ret=0 errno=25
```

The divergence: `fd=2 ret=0 errno=25` where C (run 1) answers
`errno=9`. The committed test pins these exact bytes.

## Run 3 (GHC oracle probe): pty stdio, fd 2 closed

Command: the pinned oracle build of
`tests/conformance/device_v3/ProbeTty.hs` (`-O1 -threaded`) with
stdin+stdout on a pty slave.

```
rc=0 stderr=b''
fd=99 ret=0 errno=9
fd=0 ret=1 errno=9
fd=1 ret=1 errno=9
fd=2 ret=0 errno=25
```

The threaded RTS itself claims fd 2 at startup, so the oracle
probe agrees with Java here, not with raw C. This is why the
committed pin is Java-only with the C side quoted (runs 1/2).

## Run 4 (C): write(1) with fd 1 closed

Command: `$D/c-write1` with stdin `/dev/null`, stdout piped, fd 1
closed in the child; report on stderr.

```
rc=0 stdout=b'' stderr=b'write1 ret=-1 errno=9\n'
```

## Run 5 (Java): write(1) with fd 1 closed

Command: `java -Xmx1g -cp
.build/jvm/rts:.build/jvm/rts-test:$D Fd1WriteProbe` with stdin
`/dev/null`, stdout piped, fd 1 closed in the child; report on
stderr.

```
rc=0 stdout=b'' stderr=b'write1 ret=-1 errno=9\n'
```

Byte-identical with run 4: no write divergence in this shape.

## Run 6: what the JVM holds on fd 2

`lsof -p <pid>` of a live full-`DeviceCheck` JVM started with pty
stdio and fd 2 closed (fds 0/1/2 only):

```
COMMAND   PID     USER   FD   TYPE  DEVICE  SIZE/OFF  NODE NAME
java      <pid>   <user> 0u   CHR   16,14   0t350     <n>  /dev/ttysNNN
java      <pid>   <user> 1u   CHR   16,14   0t350     <n>  /dev/ttysNNN
java      <pid>   <user> 2r   REG   1,17    144462238 <n>  .../temurin-bin-25.0.3/.../Contents/Home/lib/modules
```

(PID/USER/NODE and the pty slave number vary per run; the store
path is elided to the pinned Temurin `lib/modules`.) fd 2 is a
readable regular file, so the position query succeeds and isatty
answers 0/ENOTTY.

## Narrow gates on the DV4-1 tip (clean tree)

- `make rts-build-fast rts-test-build-fast`: ok (both).
- `java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.DeviceCheck`:
  52 ok, 0 FAIL, rc=0 (unchanged: no RTS behavior change).
- `python3 -m unittest
  tests.conformance.test_device_v3_native.IsattyDifferential.
  test_stderr_closed_before_exec_target_defined`: 1 test, OK.
- `python3 -m unittest tests.conformance.test_device_v3_allowlist`:
  11 tests, OK (version 3, 9 rows, 4 target_defined entries).

Full suites/mutations were green on the `d0bc202f` base per the
verdict; this tip adds no RTS behavior change, so narrow gates
plus the verdict's base runs are the evidence. A Linux run of the
new pin is owed with the other Linux items (the fd-reuse file may
differ per platform, though ENOTTY follows from any successful
position query).
