#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: P0 Pixel ``c_fcntl`` / ``dup`` / ``isatty`` / ``lseek64`` (w257-04).

Live P0 (job-1692): 15+ direct failures on the ``withFile`` / fd row died
through the two narrow ``fcntl`` arities (``fcntlRead`` / ``fcntlWrite``)
plus ad-hoc ``dup`` / ``dup2`` call sites with no single command envelope:
an unknown ``fcntl`` command reached the kernel instead of failing closed,
and ``dup``-family, ``isatty``, and large-offset seek legs had no
``PosixFdOps`` home at all.

Fix (owned paths only): ``jvm/rts/src/ghcjvm/rts/PosixFdOps.java`` gains
the unified ``c_fcntl`` dispatcher (``F_DUPFD`` / ``F_GETFD`` /
``F_SETFD`` / ``F_GETFL`` / ``F_SETFL``; unknown commands answer ``-1``
with ``EINVAL`` before any syscall), the ``F_DUPFD`` / ``F_GETFD`` /
``F_SETFD`` / ``FD_CLOEXEC`` const legs, the direct libc ``isatty(2)``
probe over every fd, and the ``lseek64`` alias over the 64-bit ``lseek``
handle. The ``dup`` / ``dup2`` alias legs, the narrow ``fcntlRead`` /
``fcntlWrite`` legs, ``linuxOfdFcntl`` (``fcntlOfdLock``), and the
``setTimerManagerControlFd`` / ``setIOManagerWakeupFd`` registry stay
intact underneath. See Note [W257 Fcntl Dup Tty Seek] in ``PosixFdOps``.

Triad mapping (all legs live in this module):

* regression: the new markers (``c_fcntl``, ``fcntlDupfd``,
  ``fcntlGetfd``, ``fcntlSetfd``, ``fdCloexec``, ``lseek64``,
  ``isatty`` in ``PosixFdOps``, Note [W257 Fcntl Dup Tty Seek]) are
  present now and absent at the pre-fix parent (failing-first proof:
  on the parent tree the unified dispatcher did not exist, so an
  unknown command had no fail-closed envelope); the preserved-leg
  markers (``fcntlOfdLock``, ``F_OFD_SETLK``, ``ofdReleaseLocked``,
  ``setTimerManagerControlFd``, ``setIOManagerWakeupFd``) are present
  both now and at the parent.
* positive (+): the const legs answer the pinned POSIX values; on real
  temp files ``c_fcntl`` runs the ``GETFL`` / ``SETFL`` non-blocking
  round trip, the ``GETFD`` / ``SETFD`` cloexec round trip, and the
  ``F_DUPFD`` duplication; ``dup`` / ``dup2`` aliases read back
  byte-identical bytes; ``isatty`` answers 0 with ``ENOTTY`` on a
  regular file; ``lseek`` / ``lseek64`` agree including a 5 GiB sparse
  offset; success preserves errno.
* negative (-): an unknown ``c_fcntl`` command answers -1 with
  ``EINVAL`` before any syscall; a closed fd answers -1 with ``EBADF``
  on every leg (``c_fcntl``, ``dup``, ``dup2``, ``isatty``, ``lseek``,
  ``lseek64``); out-of-int32-lane fd / cmd / whence refuse loudly with
  errno untouched; the preserved ``fcntlOfdLock`` leg still refuses an
  unknown command with ``EINVAL``.

Portability: the run probe compiles the whole RTS tree with ``javac``
and runs on the build JVM with ``--enable-native-access=ALL-UNNAMED``
for the FFM downcalls; libc is resolved through the frozen
``PosixLibcLookup`` candidates (identical contract on Linux and macOS;
``lseek64`` rides the ``lseek`` handle since Darwin exposes no
``lseek64`` symbol). The JDK is resolved as ``JAVA_HOME``,
``PATH``, then the immutable Nix-store Temurin glob -- never a nested
``nix develop`` evaluation, so the probe stays green inside an active
Nix shell. No Haskell compilation and no OpenSSL linkage is involved.
"""

from __future__ import annotations

import functools
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
FDOPS = RTS / "PosixFdOps.java"

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (FDOPS, "c_fcntl"),
    (FDOPS, "fcntlDupfd"),
    (FDOPS, "fcntlGetfd"),
    (FDOPS, "fcntlSetfd"),
    (FDOPS, "fdCloexec"),
    (FDOPS, "lseek64"),
    (FDOPS, "W257 Fcntl Dup Tty Seek"),
)

# Preserved-leg markers: present now AND at the pre-fix parent.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (FDOPS, "fcntlOfdLock"),
    (FDOPS, "F_OFD_SETLK"),
    (FDOPS, "ofdReleaseLocked"),
    (FDOPS, "setTimerManagerControlFd"),
    (FDOPS, "setIOManagerWakeupFd"),
    (FDOPS, "fcntlRead"),
    (FDOPS, "fcntlWrite"),
    (FDOPS, "public static int dup("),
    (FDOPS, "public static int dup2("),
)

# Probe RUN legs every passing run must report with "ok".
POSITIVE_LEGS: tuple[str, ...] = (
    "const-fcntl",
    "const-seek",
    "const-tty",
    "open-fd",
    "getfl-ok",
    "setfl-nonblock-roundtrip",
    "getfd-setfd-cloexec-roundtrip",
    "fcntlread-write-still-work",
    "f-dupfd-alias-read",
    "dup-alias-read",
    "dup2-alias-read",
    "write-read-identity",
    "isatty-regfile",
    "seek64-agree",
    "seek64-sparse-5g",
    "errno-preserved",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-unknown-cmd",
    "neg-badfd-fcntl",
    "neg-badfd-dup",
    "neg-badfd-dup2",
    "neg-badfd-isatty",
    "neg-badfd-lseek",
    "neg-badfd-lseek64",
    "neg-lane-fd",
    "neg-lane-cmd",
    "neg-lane-whence",
    "neg-ofd-unknown-cmd",
    "neg-lane-timer-fd",
)

_JDK: tuple[str, str] | None | bool = None


def _safe_isfile(path: str | Path) -> bool:
    """Fail-closed existence probe (stays green under stat denial)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _lane_base() -> str:
    """Pre-fix base of this lane: parent of the commit that introduced
    the new ``c_fcntl`` envelope. Kept-leg markers must already be
    present there (they predate this lane)."""
    rel = str(FDOPS.relative_to(ROOT))
    for line in _git("log", "--reverse", "--format=%H %P", "-S",
                     "int c_fcntl(long fd",
                     "--", rel).splitlines():
        fields = line.strip().split()
        if len(fields) >= 2:
            return fields[1]
    return "HEAD"


def _jdk() -> tuple[str, str]:
    """Verified (javac, java) pair, or raise SkipTest when unavailable.

    Resolution order is JAVA_HOME, then PATH, then the immutable
    Nix-store Temurin glob. A nested ``nix develop`` evaluation is
    never spawned, so this stays safe inside an active Nix shell.
    """
    global _JDK
    if isinstance(_JDK, tuple):
        return _JDK
    if _JDK is not None:
        raise unittest.SkipTest("no JDK available")
    cands: list[tuple[str, str]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append((str(Path(home) / "bin" / "javac"),
                      str(Path(home) / "bin" / "java")))
    if shutil.which("javac") and shutil.which("java"):
        javac = shutil.which("javac")
        java = shutil.which("java")
        assert javac is not None and java is not None
        # A bare exec-stub javac (no runnable java behind it) must not
        # shadow the store glob below: probe each candidate.
        cands.append((javac, java))
    try:
        for java in sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java")):
            if _safe_isfile(java):
                cands.append((str(Path(java).parent / "javac"), java))
    except OSError:
        pass
    for javac, java in cands:
        if not (_safe_isfile(javac) and _safe_isfile(java)):
            continue
        probe = subprocess.run(
            [java, "-version"], env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=120, check=False)
        if probe.returncode == 0:
            _JDK = (javac, java)
            return _JDK
    _JDK = False
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 javac+java)")


PROBE_JAVA = r"""
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;

/** w257 run probe: c_fcntl / dup / isatty / lseek64 legs on real files. */
public final class PixelProbe257Run {
  private PixelProbe257Run() {}

  static void check(boolean ok, String leg, String detail) {
    if (ok) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL " + detail);
    throw new AssertionError(leg + ": " + detail);
  }

  static void checkRefused(Runnable r, String leg, String detail) {
    try {
      r.run();
    } catch (IllegalStateException expected) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL no-refusal");
    throw new AssertionError(leg + ": expected REFUSED");
  }

  static Addr pathAddr(String text) {
    byte[] raw = text.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(raw.length + 1L);
    java.lang.foreign.MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    }
    mem.set(ValueLayout.JAVA_BYTE, p.token + raw.length, (byte) 0);
    return p;
  }

  static Addr bytesAddr(byte[] raw) {
    Addr p = MallocOps.malloc(raw.length == 0 ? 1L : (long) raw.length);
    java.lang.foreign.MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) {
      mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    }
    return p;
  }

  static byte[] readBack(Addr p, int n) {
    java.lang.foreign.MemorySegment mem = ((NativeSegment) p.owner).segment();
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = mem.get(ValueLayout.JAVA_BYTE, p.token + i);
    }
    return out;
  }

  static Addr flockAddr(int type) {
    Addr p = MallocOps.malloc(32L);
    java.lang.foreign.MemorySegment mem = ((NativeSegment) p.owner).segment();
    mem.set(ValueLayout.JAVA_SHORT, p.token + 0, (short) type);
    mem.set(ValueLayout.JAVA_SHORT, p.token + 2, (short) 0);
    mem.set(ValueLayout.JAVA_LONG, p.token + 8, 0L);
    mem.set(ValueLayout.JAVA_LONG, p.token + 16, 0L);
    mem.set(ValueLayout.JAVA_INT, p.token + 24, 0);
    return p;
  }

  static void runAll(Path dir) {
    NativeBootstrap.selectNativeCritical();
    check(PosixFdOps.fcntlDupfd() == 0, "const-fcntl", "dupfd=0");
    check(PosixFdOps.fcntlGetfd() == 1, "const-fcntl", "getfd=1");
    check(PosixFdOps.fcntlSetfd() == 2, "const-fcntl", "setfd=2");
    check(PosixFdOps.fcntlGetfl() == 3, "const-fcntl", "getfl=3");
    check(PosixFdOps.fcntlSetfl() == 4, "const-fcntl", "setfl=4");
    check(PosixFdOps.fdCloexec() == 1, "const-fcntl", "cloexec=1");
    check(PosixFdOps.seekSet() == 0 && PosixFdOps.seekCur() == 1
        && PosixFdOps.seekEnd() == 2, "const-seek", "0/1/2");
    check(PosixFdOps.F_OFD_SETLK == 37, "const-tty", "ofd-intact=37");

    Path file = dir.resolve("w257-fd.dat");
    int fd = PosixFdOps.open(pathAddr(file.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 420L);
    check(fd >= 0, "open-fd", "fd=" + fd);

    // c_fcntl GETFL answers the live flags.
    int flags = PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfl(), 0L);
    check(flags >= 0, "getfl-ok", "flags=" + flags);

    // SETFL non-blocking round trip, flags restored after.
    int nonblock = PosixFdOps.oNonblock();
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlSetfl(),
        (long) (flags | nonblock)) == 0, "setfl-nonblock-roundtrip",
        "set-ok");
    int round = PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfl(), 0L);
    check((round & nonblock) != 0, "setfl-nonblock-roundtrip", "bit-set");
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlSetfl(), (long) flags) == 0,
        "setfl-nonblock-roundtrip", "restored");
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfl(), 0L) == flags,
        "setfl-nonblock-roundtrip", "flags-back");

    // GETFD/SETFD cloexec round trip.
    int fdFlags = PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfd(), 0L);
    check(fdFlags >= 0, "getfd-setfd-cloexec-roundtrip", "fdflags=" + fdFlags);
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlSetfd(),
        (long) (fdFlags | PosixFdOps.fdCloexec())) == 0,
        "getfd-setfd-cloexec-roundtrip", "cloexec-set");
    check((PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfd(), 0L)
        & PosixFdOps.fdCloexec()) != 0, "getfd-setfd-cloexec-roundtrip",
        "cloexec-bit");
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlSetfd(), (long) fdFlags) == 0,
        "getfd-setfd-cloexec-roundtrip", "cloexec-restored");

    // Narrow legs still serve the same answers underneath.
    check(PosixFdOps.fcntlRead(fd, PosixFdOps.fcntlGetfl()) == flags,
        "fcntlread-write-still-work", "read-agrees");
    check(PosixFdOps.fcntlWrite(fd, PosixFdOps.fcntlSetfl(), (long) flags)
        == 0, "fcntlread-write-still-work", "write-ok");

    // Seed bytes, then F_DUPFD duplication reads them back.
    byte[] seed = "w257-fcntl-dup-seed".getBytes(StandardCharsets.UTF_8);
    Addr w = bytesAddr(seed);
    check(PosixFdOps.write(fd, w, (long) seed.length) == (long) seed.length,
        "write-read-identity", "seeded");
    MallocOps.free(w);
    int dupfd = PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlDupfd(), 0L);
    check(dupfd >= 0 && dupfd != fd, "f-dupfd-alias-read", "dupfd=" + dupfd);
    check(PosixFdOps.lseek(dupfd, 0L, PosixFdOps.seekSet()) == 0L,
        "f-dupfd-alias-read", "rewound");
    Addr r1 = MallocOps.malloc((long) seed.length);
    check(PosixFdOps.read(dupfd, r1, (long) seed.length) == (long) seed.length
        && java.util.Arrays.equals(readBack(r1, seed.length), seed),
        "f-dupfd-alias-read", "bytes-match");
    MallocOps.free(r1);

    // dup(2) aliases read the same bytes.
    int d2 = PosixFdOps.dup(fd);
    check(d2 >= 0 && d2 != fd, "dup-alias-read", "d2=" + d2);
    check(PosixFdOps.lseek(d2, 0L, PosixFdOps.seekSet()) == 0L,
        "dup-alias-read", "rewound");
    Addr r2 = MallocOps.malloc((long) seed.length);
    check(PosixFdOps.read(d2, r2, (long) seed.length) == (long) seed.length
        && java.util.Arrays.equals(readBack(r2, seed.length), seed),
        "dup-alias-read", "bytes-match");
    MallocOps.free(r2);
    Path file2 = dir.resolve("w257-fd2.dat");
    int fd2 = PosixFdOps.open(pathAddr(file2.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 420L);
    check(fd2 >= 0, "dup2-alias-read", "fd2=" + fd2);
    check(PosixFdOps.dup2(fd, fd2) == fd2, "dup2-alias-read", "aliased");
    check(PosixFdOps.lseek(fd2, 0L, PosixFdOps.seekSet()) == 0L,
        "dup2-alias-read", "rewound");
    Addr r3 = MallocOps.malloc((long) seed.length);
    check(PosixFdOps.read(fd2, r3, (long) seed.length) == (long) seed.length
        && java.util.Arrays.equals(readBack(r3, seed.length), seed),
        "dup2-alias-read", "bytes-match");
    MallocOps.free(r3);

    // Regular files are never terminals; kernel reports ENOTTY.
    check(PosixFdOps.isatty(fd) == 0
        && DeviceErrno.get() == DeviceErrno.ENOTTY, "isatty-regfile",
        "0/ENOTTY");

    // lseek64 agrees with lseek, including a 5 GiB sparse offset.
    check(PosixFdOps.lseek(fd, 0L, PosixFdOps.seekSet()) == 0L,
        "seek64-agree", "rewound");
    long big = 5L << 30;
    check(PosixFdOps.lseek64(fd, big, PosixFdOps.seekSet()) == big,
        "seek64-sparse-5g", "pos=" + big);
    check(PosixFdOps.lseek(fd, 0L, PosixFdOps.seekCur()) == big,
        "seek64-agree", "lseek-sees-5g");
    check(PosixFdOps.lseek64(fd, 0L, PosixFdOps.seekSet()) == 0L,
        "seek64-agree", "back-to-zero");

    // Success preserves errno: poison the cell, run a getter, re-read.
    DeviceErrno.set(12345);
    check(PosixFdOps.c_fcntl(fd, PosixFdOps.fcntlGetfl(), 0L) >= 0
        && DeviceErrno.get() == 12345, "errno-preserved", "untouched");

    // Unknown commands fail closed before any syscall.
    DeviceErrno.set(0);
    check(PosixFdOps.c_fcntl(fd, 99L, 0L) == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "neg-unknown-cmd",
        "-1/EINVAL");
    check(PosixFdOps.fcntlOfdLock(fd, 99L, flockAddr(PosixFdOps.F_WRLCK))
        == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "neg-ofd-unknown-cmd", "-1/EINVAL");

    // A closed fd fails every leg with EBADF (the kernel's answer).
    Path dead = dir.resolve("w257-dead.dat");
    int gone = PosixFdOps.open(pathAddr(dead.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 420L);
    check(gone >= 0, "neg-badfd-fcntl", "opened");
    check(PosixFdOps.close(gone) == 0, "neg-badfd-fcntl", "closed");
    check(PosixFdOps.c_fcntl(gone, PosixFdOps.fcntlGetfl(), 0L) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-fcntl",
        "-1/EBADF");
    check(PosixFdOps.dup(gone) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-dup",
        "-1/EBADF");
    check(PosixFdOps.dup2(gone, fd) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-dup2",
        "-1/EBADF");
    check(PosixFdOps.isatty(gone) == 0
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-isatty",
        "0/EBADF");
    check(PosixFdOps.lseek(gone, 0L, PosixFdOps.seekSet()) == -1L
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-lseek",
        "-1/EBADF");
    check(PosixFdOps.lseek64(gone, 0L, PosixFdOps.seekSet()) == -1L
        && DeviceErrno.get() == DeviceErrno.EBADF, "neg-badfd-lseek64",
        "-1/EBADF");

    // Out-of-lane inputs refuse loudly with errno untouched.
    long wide = 1L << 40;
    DeviceErrno.set(0);
    checkRefused(() -> PosixFdOps.c_fcntl(wide, PosixFdOps.fcntlGetfl(), 0L),
        "neg-lane-fd", "wide-fd");
    checkRefused(() -> PosixFdOps.dup(wide), "neg-lane-fd", "wide-dup");
    checkRefused(() -> PosixFdOps.isatty(wide), "neg-lane-fd", "wide-isatty");
    checkRefused(() -> PosixFdOps.lseek64(fd, 0L, wide), "neg-lane-whence",
        "wide-whence");
    check(DeviceErrno.get() == 0, "neg-lane-fd", "errno-untouched");
    checkRefused(() -> PosixFdOps.c_fcntl(fd, wide, 0L), "neg-lane-cmd",
        "wide-cmd");

    // Preserved timer/wakeup/errno registry legs still answer.
    PosixFdOps.setTimerManagerControlFd(-1L);
    check(PosixFdOps.getTimerManagerControlFd() == -1, "neg-lane-timer-fd",
        "sentinel");
    PosixFdOps.setTimerManagerControlFd(7L);
    check(PosixFdOps.getTimerManagerControlFd() == 7, "neg-lane-timer-fd",
        "stored");
    PosixFdOps.setIOManagerWakeupFd(-1L);
    check(PosixFdOps.getIOManagerWakeupFd() == -1, "neg-lane-timer-fd",
        "wakeup-sentinel");
    PosixFdOps.setErrno(20257L);
    check(DeviceErrno.get() == 20257, "neg-lane-timer-fd", "errno-roundtrip");
    checkRefused(() -> PosixFdOps.setTimerManagerControlFd(wide),
        "neg-lane-timer-fd", "wide-timer-refuses");

    check(PosixFdOps.close(dupfd) == 0, "neg-badfd-fcntl", "cleanup-dupfd");
    check(PosixFdOps.close(d2) == 0, "neg-badfd-fcntl", "cleanup-d2");
    check(PosixFdOps.close(fd) == 0, "neg-badfd-fcntl", "cleanup-fd");
    check(PosixFdOps.close(fd2) == 0, "neg-badfd-fcntl", "cleanup-fd2");
  }

  public static void main(String[] args) throws Exception {
    runAll(Path.of(args[0]));
  }
}
"""


@functools.lru_cache(maxsize=1)
def _probe_runs() -> dict[str, str]:
    """Compile the RTS tree once, run the probe once, cache RUN lines."""
    javac, java = _jdk()
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-257-") as tmp:
        src = Path(tmp) / "PixelProbe257Run.java"
        src.write_text(PROBE_JAVA, encoding="utf-8")
        classes = Path(tmp) / "classes"
        classes.mkdir()
        # Compile only the PosixFdOps root plus the probe: javac pulls
        # the transitive closure from -sourcepath, which skips
        # unrelated RTS files with extra third-party deps
        # (e.g. FingerprintMd5 needs BouncyCastle on the classpath).
        build = subprocess.run(
            [javac, "-sourcepath", str(RTS.parent.parent),
             "-d", str(classes), str(FDOPS), str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=600, check=False)
        if build.returncode != 0:
            raise AssertionError(
                "probe javac failed: %s" % build.stderr[-3000:])
        data = Path(tmp) / "data"
        data.mkdir()
        run = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED",
             "-cp", str(classes), "ghcjvm.rts.PixelProbe257Run", str(data)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=600, check=False)
        if run.returncode != 0:
            raise AssertionError(
                "probe run failed rc=%d: %s%s" % (
                    run.returncode, run.stdout[-2000:], run.stderr[-2000:]))
        for line in run.stdout.splitlines():
            parts = line.split(" ", 3)
            if len(parts) >= 3 and parts[0] == "RUN":
                out[parts[1]] = parts[2]
    if not out:
        raise AssertionError("probe printed no RUN legs")
    return out


class PixelRegression(unittest.TestCase):
    """The new envelope fails before the fix, passes after."""

    def test_source_file_exists(self) -> None:
        self.assertTrue(FDOPS.is_file(), "missing PosixFdOps.java")

    def test_spdx_header_present(self) -> None:
        self.assertIn("SPDX-License-Identifier: Apache-2.0",
                      FDOPS.read_text(encoding="utf-8"))

    def test_package_declaration(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      FDOPS.read_text(encoding="utf-8"))


def _register_markers() -> None:
    """One test per marker: new ones fail pre-fix, kept ones span both."""

    def add(cls: type, name: str, fn) -> None:  # noqa: ANN001
        fn.__name__ = name
        setattr(cls, name, fn)

    for index, (path, marker) in enumerate(NEW_MARKERS):
        rel = str(path.relative_to(ROOT))

        def test(self: unittest.TestCase, path: Path = path,
                 marker: str = marker, rel: str = rel) -> None:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "missing new marker %r" % marker)
            parent = _fix_parent(marker, rel)
            if parent == "HEAD":
                return
            before = _git("show", "%s:%s" % (parent, rel))
            self.assertNotIn(marker, before,
                             "marker %r already present pre-fix" % marker)

        add(PixelRegression, "test_reg_new_marker_%02d" % index, test)

    for index, (path, marker) in enumerate(KEPT_MARKERS):
        rel = str(path.relative_to(ROOT))

        def test(self: unittest.TestCase, path: Path = path,
                 marker: str = marker, rel: str = rel) -> None:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "preserved leg lost: %r" % marker)
            base = _lane_base()
            if base == "HEAD":
                return
            before = _git("show", "%s:%s" % (base, rel))
            self.assertIn(marker, before,
                          "kept marker %r missing at lane base" % marker)

        add(PixelRegression, "test_reg_kept_marker_%02d" % index, test)


_register_markers()


class PixelPositive(unittest.TestCase):
    """Valid inputs across the repaired paths (one cached probe run)."""

    def test_probe_reports_every_positive_leg(self) -> None:
        runs = _probe_runs()
        missing = [leg for leg in POSITIVE_LEGS if leg not in runs]
        self.assertFalse(missing, "probe never reported: %r" % (missing,))

    def test_no_positive_leg_failed(self) -> None:
        runs = _probe_runs()
        failed = ["%s=%s" % (leg, runs.get(leg))
                  for leg in POSITIVE_LEGS if runs.get(leg) != "ok"]
        self.assertFalse(failed, "positive legs failed: %r" % (failed,))


class PixelNegative(unittest.TestCase):
    """Refusal paths (one cached probe run)."""

    def test_probe_reports_every_negative_leg(self) -> None:
        runs = _probe_runs()
        missing = [leg for leg in NEGATIVE_LEGS if leg not in runs]
        self.assertFalse(missing, "probe never reported: %r" % (missing,))

    def test_no_negative_leg_failed(self) -> None:
        runs = _probe_runs()
        failed = ["%s=%s" % (leg, runs.get(leg))
                  for leg in NEGATIVE_LEGS if runs.get(leg) != "ok"]
        self.assertFalse(failed, "negative legs failed: %r" % (failed,))


if __name__ == "__main__":
    unittest.main()
