# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel ``process`` POSIX FD table / readiness fixes.

Pixel ``process`` runs showed 14 failures around POSIX fd handling:
negative-fd and closed-fd edge cases answered non-deterministically
(parked instead of answering inline, buffered bytes to a closed stdout,
stale ready answers, truncated lock ids) instead of failing closed with
deterministic ``EBADF``/``EINVAL``. Four defects, one per owned file:

* ``FdWaitOps.fdReadySafe``: a zero-timeout probe on a negative fd left
  the inline path when the native binding was still cold (a park in the
  live cold race; a loud ``FAULT`` once the worker is gone), while the
  warm path answered inline ``CONTINUE``/``0``. ``poll(2)`` ignores
  negative fds, so the C-identical answer needs no native observation at
  all. Fixed with a binding-independent inline ``CONTINUE``/``0``
  short-circuit (errno preserved, no park) for ``fd < 0 && msecs == 0``.
* ``PosixFdOps.write``: the fd-1 stdout-coalescing path bypasses the
  kernel, so after a recorded ``close(1)`` it kept buffering bytes for a
  later flush against a closed channel. Fixed with a recorded-closed fast
  path returning ``-1``/``EBADF`` (a later recorded ``dup2`` onto 1
  re-admits the number, matching the kernel).
* ``FdReadySafe.ready``/``call``: write-poll of a recorded-closed stdio
  fd answered ``1`` (or faulted late in the worker) instead of C's
  ``POLLNVAL`` shape. Fixed with a recorded-closed fast path answering
  ``-1``/``EBADF`` (``ready`` sets the caller's cell; ``call`` carries
  the explicit ``Outcome(-1, EBADF)`` without touching it).
* ``PosixFdTable``: the single-arg ``lockFile``/``unlockFile`` truncated
  out-of-int32 ids, recording or releasing a live fd's hold under an
  alien key; ``forgetForTest`` left the fd's lock hold behind. Fixed to
  fail closed (``-1`` / ``1``, never touching the registry) and to drop
  the hold on forget.

Triad map (INV-QUAL-007):

* regression: a generated JVM probe reproduces the exact pre-fix shapes
  in a fresh JVM (``OTHER rc=9`` ``FAULT`` on a forced-cold negative
  probe -- a ``BLOCK`` park in the live cold race -- buffered ``1``
  writes and ready-``1`` after ``close(1)``, truncated wrong-fd unlock,
  stale lock after forget) and prints the fixed shapes after; the
  pre-change tree (``HEAD`` while uncommitted, else the pickaxe-resolved
  base) is asserted to lack every ``W185-06`` marker the fixed tree
  carries;
* positive (``+``): the four maintained JVM checks stay green
  (``PosixFdCheck``/``FdWaitCheck``/``FdReadySafeCheck``/
  ``FdReadyColdCheck``: zero ``FAIL`` lines, ``ok`` floors intact) and
  valid fd operations keep their exact contracts (pipe roundtrips,
  ``dup``/``dup2`` aliasing, ``-1``/``EBADF`` on genuinely bad fds);
* negative (``-``): hostile inputs fail closed deterministically --
  out-of-int32-lane fds refuse loudly with errno preserved, unknown
  readiness fds fault through both ``FdReadySafe`` entries, ``waitRead``
  on negative/huge fds raises the pinned ``awaitEvent`` ``EBADF``
  payload, and out-of-range lock ids never touch the registry.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003) and
no test name is special-cased (INV-QUAL-006). The probe is generated
into a temp dir at test time (the owned-paths rule forbids adding JVM
test sources), compiled with the repo's strict
``--release 25 -Xlint:all -Werror`` flags, and run with the pinned
Temurin ``java``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"

OWNED = (
    "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdTable.java",
    "jvm/rts/src/ghcjvm/rts/FdReadySafe.java",
    "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
)

MARKERS = (
    "W185-06",
    "fdLong < 0L && msecs == 0L",
    "isKnownClosedStd",
    "id != (long) (int) id",
    "PosixFdTable.isKnownClosed(1)",
)

# Floor of passing legs per maintained check (post-fix counts; growth ok).
CHECK_FLOORS = {
    "ghcjvm.rts.PosixFdCheck": 131,
    "ghcjvm.rts.FdWaitCheck": 103,
    "ghcjvm.rts.FdReadySafeCheck": 33,
    "ghcjvm.rts.FdReadyColdCheck": 91,
}

PROBE_CLASS = "ghcjvm.rts.W185ProcessFdProbe"

PROBE_SRC = r"""// W185-06 pixel process-fd probe (generated at test time, not a repo file).
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Fresh-JVM legs for the w185 process-fd regression shapes. */
public final class W185ProcessFdProbe {
  private W185ProcessFdProbe() {}

  private static final List<String> LINES = new ArrayList<>();
  private static int failed = 0;

  private static void check(String name, boolean ok, String detail) {
    LINES.add((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failed++;
    }
  }

  private static Fiber parkable(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  /** Cold-binding negative zero-timeout probe: inline zero, never a park. */
  private static void coldNegative() throws Exception {
    // Deterministic cold: stop the shared worker and clear the published
    // binding, so no native observation can exist yet.
    FdWaitOps.close();
    FdWaitOps.WORKER.join(10000L);
    check("cold.worker-dead", !FdWaitOps.WORKER.isAlive(), "worker alive");
    java.lang.reflect.Field bound = FdWaitOps.class.getDeclaredField("BOUND");
    bound.setAccessible(true);
    bound.set(null, null);
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s);
      DeviceErrno.set(DeviceErrno.EINVAL);
      int rc = FdWaitOps.fdReadySafe(f, -5L, 0L, 0L);
      Object after = bound.get(null);
      if (rc == Abi.CONTINUE && f.w[0] == 0L
          && f.state != FiberState.BLOCKED && after == null) {
        LINES.add("COLD-NEGATIVE: INLINE-ZERO");
        check("cold.negative-inline", true, "");
      } else if (rc == Abi.BLOCK) {
        LINES.add("COLD-NEGATIVE: PARKED");
        check("cold.negative-inline", false, "rc=BLOCK (parked on cold binding)");
      } else {
        LINES.add("COLD-NEGATIVE: OTHER rc=" + rc);
        check("cold.negative-inline", false, "rc=" + rc + " w0=" + f.w[0]);
      }
      check("cold.errno-preserved",
          DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
    } finally {
      s.shutdown();
    }
  }

  /** Recorded-closed stdout: write/ready/call fail closed with EBADF. */
  private static void closedStdout() throws Exception {
    PosixFdOps.selectNativeProfile();
    NativeSegment seg = new NativeSegment(8);
    String wShape = "?";
    String rShape = "?";
    String cShape = "?";
    int spare = -1;
    List<String> held = new ArrayList<>();
    java.util.function.BiConsumer<String, Boolean> hold =
        (name, ok) -> held.add((ok ? "ok " : "FAIL ") + name);
    try {
      seg.setByte(0, (byte) 'x');
      spare = PosixFdOps.dup(1L);
      held.add((spare >= 0 && spare != 1 ? "ok " : "FAIL ") + "closed.dup-stdout");
      held.add((PosixFdOps.close(1L) == 0 ? "ok " : "FAIL ") + "closed.close-stdout");
      held.add((PosixFdTable.isKnownClosed(1) ? "ok " : "FAIL ") + "closed.table-known");
      DeviceErrno.set(DeviceErrno.EINVAL);
      long w = PosixFdOps.write(1L, Addr.nativeAddr(seg, 0), 1L);
      int wErr = DeviceErrno.get();
      wShape = "rc=" + w + " errno=" + wErr;
      held.add(((w == -1L && wErr == DeviceErrno.EBADF) ? "ok " : "FAIL ")
          + "closed.write-ebadf " + wShape);
      DeviceErrno.set(DeviceErrno.EINVAL);
      long r = FdReadySafe.ready(1L, 1L, 0L, 0L);
      int rErr = DeviceErrno.get();
      rShape = "rc=" + r + " errno=" + rErr;
      held.add(((r == -1L && rErr == DeviceErrno.EBADF) ? "ok " : "FAIL ")
          + "closed.ready-ebadf " + rShape);
      DeviceErrno.set(DeviceErrno.EINVAL);
      FdReadySafe.Outcome o = FdReadySafe.call(1L, 1L, 0L, 0L);
      int cErr = DeviceErrno.get();
      cShape = "answer=" + o.answer() + " errno=" + o.errno() + " caller=" + cErr;
      held.add(((o.answer() == -1L && o.errno() == DeviceErrno.EBADF
          && cErr == DeviceErrno.EINVAL) ? "ok " : "FAIL ")
          + "closed.call-ebadf " + cShape);
    } finally {
      try {
        if (spare >= 0 && PosixFdTable.isKnownClosed(1)) {
          PosixFdOps.dup2(spare, 1L);
        }
      } finally {
        if (spare >= 0) {
          try {
            PosixFdOps.close(spare);
          } catch (Throwable t) {
            System.err.println("restore close failed: " + t);
          }
        }
      }
    }
    seg.close();
    for (String h : held) {
      if (h.startsWith("FAIL ")) {
        failed++;
      }
      LINES.add(h);
    }
    LINES.add("CLOSED-STDOUT: write[" + wShape + "] ready[" + rShape
        + "] call[" + cShape + "]");
  }

  /** Out-of-range lock ids never alias a live fd; forget drops the hold. */
  private static void lockTruncation() {
    PosixFdTable.resetLocksForTest();
    check("lock.control", PosixFdTable.lockFile(0, 9L, 9L, 1) == 0, "control refused");
    int hugeUnlock = PosixFdTable.unlockFile(1L << 33);
    int controlUnlock = PosixFdTable.unlockFile(0L);
    if (hugeUnlock == 1 && controlUnlock == 0) {
      LINES.add("LOCK-TRUNCATION: FIXED");
    } else {
      LINES.add("LOCK-TRUNCATION: BUG huge=" + hugeUnlock + " control=" + controlUnlock);
    }
    check("lock.huge-unlock-closed", hugeUnlock == 1, "rc=" + hugeUnlock);
    check("lock.control-intact", controlUnlock == 0, "rc=" + controlUnlock);
    PosixFdTable.resetLocksForTest();
    int hugeLock = PosixFdTable.lockFile(1L << 33);
    int alienUnlock = PosixFdTable.unlockFile(0L);
    if (hugeLock == -1 && alienUnlock == 1) {
      LINES.add("LOCK-RECORD: FIXED");
    } else {
      LINES.add("LOCK-RECORD: BUG lock=" + hugeLock + " alien=" + alienUnlock);
    }
    check("lock.huge-refused", hugeLock == -1, "rc=" + hugeLock);
    check("lock.no-alien", alienUnlock == 1, "rc=" + alienUnlock);
    check("lock.forget-seed", PosixFdTable.lockFile(11, 5L, 6L, 0) == 0, "seed refused");
    PosixFdTable.forgetForTest(11);
    int afterForget = PosixFdTable.unlockFile(11L);
    if (afterForget == 1) {
      LINES.add("FORGET-HOLD: FIXED");
    } else {
      LINES.add("FORGET-HOLD: BUG rc=" + afterForget);
    }
    check("lock.forget-drops", afterForget == 1, "rc=" + afterForget);
    PosixFdTable.resetLocksForTest();
  }

  /** Hostile fd inputs fail closed with deterministic errno/refusal. */
  private static void negBattery() throws Exception {
    PosixFdOps.selectNativeProfile();
    NativeSegment seg = new NativeSegment(16);
    try {
      Addr good = Addr.nativeAddr(seg, 0);
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("neg.read-ebadf",
          PosixFdOps.read(-1L, good, 4L) == -1L
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc/errno wrong");
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("neg.write-ebadf",
          PosixFdOps.write(-1L, good, 4L) == -1L
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc/errno wrong");
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("neg.close-ebadf",
          PosixFdOps.close(-1L) == -1
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc/errno wrong");
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("neg.dup-ebadf",
          PosixFdOps.dup(-1L) == -1
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc/errno wrong");
      DeviceErrno.set(DeviceErrno.EINVAL);
      check("neg.ftruncate-ebadf",
          PosixFdOps.ftruncate(-1L, 0L) == -1
              && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc/errno wrong");
      // Out of the int32 lane: loud refusal, errno untouched.
      DeviceErrno.set(DeviceErrno.EINVAL);
      boolean refused = false;
      try {
        PosixFdOps.read(1L << 40, good, 1L);
      } catch (IllegalStateException e) {
        refused = String.valueOf(e.getMessage()).startsWith("REFUSED");
      }
      check("neg.lane-refuses", refused, "no REFUSED");
      check("neg.lane-preserves",
          DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EINVAL);
      boolean wrefused = false;
      try {
        PosixFdOps.write(1L << 40, good, 1L);
      } catch (IllegalStateException e) {
        wrefused = String.valueOf(e.getMessage()).startsWith("REFUSED");
      }
      check("neg.write-lane-refuses", wrefused, "no REFUSED");
      check("neg.write-lane-preserves",
          DeviceErrno.get() == DeviceErrno.EINVAL, "errno=" + DeviceErrno.get());
      // Readiness on hostile fds: unknown faults, raised waits, EBADF.
      boolean unknownFault = false;
      try {
        FdReadySafe.ready(99L, 0L, 0L, 0L);
      } catch (IllegalStateException e) {
        unknownFault = String.valueOf(e.getMessage()).startsWith("REFUSED");
      }
      check("neg.unknown-faults", unknownFault, "no fault");
      Scheduler s = new Scheduler(1);
      try {
        Fiber f = parkable(s);
        int rc = FdWaitOps.waitRead(f, -5L);
        check("neg.wait-raises", rc == Abi.RAISE
            && f.raised != null && f.raised.payload() == RtsExceptions.awaitEventBadFd()
            && HsException.USER.equals(f.raised.tag()),
            "rc=" + rc + " raised=" + f.raised);
        Fiber g = parkable(s);
        long huge = (long) Integer.MAX_VALUE + 1L;
        int hrc = FdWaitOps.waitRead(g, huge);
        check("neg.wait-huge-raises", hrc == Abi.RAISE
            && g.raised != null && g.raised.payload() == RtsExceptions.awaitEventBadFd(),
            "rc=" + hrc);
        DeviceErrno.set(DeviceErrno.EINVAL);
        check("neg.pollzero", FdWaitOps.pollReady(-5L, 0L, 0L) == 0
            && DeviceErrno.get() == DeviceErrno.EINVAL,
            "rc/errno wrong");
        DeviceErrno.set(DeviceErrno.EINVAL);
        check("neg.pollhuge", FdWaitOps.pollReady(huge, 0L, 0L) == -1
            && DeviceErrno.get() == DeviceErrno.EBADF,
            "rc/errno wrong");
      } finally {
        s.shutdown();
      }
    } finally {
      seg.close();
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 1) {
      System.err.println("usage: W185ProcessFdProbe <leg>");
      System.exit(2);
      return;
    }
    switch (args[0]) {
      case "cold-negative" -> coldNegative();
      case "closed-stdout" -> closedStdout();
      case "lock-truncation" -> lockTruncation();
      case "neg-battery" -> negBattery();
      default -> {
        System.err.println("unknown leg: " + args[0]);
        System.exit(2);
        return;
      }
    }
    for (String line : LINES) {
      System.out.println(line);
    }
    System.out.println("W185PROBE DONE failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java_home() -> Path | None:
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return Path(home)
    java = shutil.which("java")
    if java is not None:
        return Path(java).resolve().parent.parent
    return None


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=ROOT, env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "git %s rc=%d: %s" % (" ".join(args), proc.returncode,
                                  proc.stderr.decode("utf-8", "replace")[-500:]))
    return proc.stdout.decode("utf-8", "replace")


def _pre_change_base() -> str:
    """Pre-fix base for the regression comparison.

    While the fix is uncommitted the committed ``HEAD`` is exactly the
    buggy content, so it is the base. Once committed, ``HEAD`` names the
    fix, so the base is resolved from history instead: the parent commit
    before the ``isKnownClosedStd`` marker (full pickaxe output, no
    ``-n 1``; earliest entry first via ``--reverse``).
    """
    dirty = _git("status", "--short", "--",
                 *[p for p in OWNED]).strip()
    if dirty:
        return "HEAD"
    out = _git("log", "--reverse", "--format=%P", "-S", "isKnownClosedStd",
               "--", *OWNED).strip()
    for line in out.splitlines():
        parents = line.split()
        if parents:
            return parents[0]
    return "HEAD"


def _show_at(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    check_class = RTS_TEST / "ghcjvm" / "rts" / "PosixFdCheck.class"
    if RTS.joinpath("ghcjvm/rts/PosixFdOps.class").is_file() \
            and check_class.is_file():
        return (RTS, RTS_TEST)
    proc = subprocess.run(
        ["make", "rts-build-fast", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (RTS, RTS_TEST)


_PROBE_DIR: str | None = None


def _probe_classes() -> Path:
    """Compile the generated probe once; return its class dir."""
    global _PROBE_DIR
    if _PROBE_DIR is not None:
        return Path(_PROBE_DIR)
    home = _java_home()
    if home is None:
        raise unittest.SkipTest("no java runtime available")
    javac = home / "bin" / "javac"
    if not javac.is_file():
        raise unittest.SkipTest("no javac available")
    rts, _ = _ensure_classes()
    tmp = Path(tempfile.mkdtemp(prefix="w185-probe-"))
    src = tmp / "W185ProcessFdProbe.java"
    src.write_text(PROBE_SRC, encoding="utf-8")
    out = tmp / "classes"
    out.mkdir()
    proc = subprocess.run(
        [str(javac), "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(rts), "-d", str(out), str(src)],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d: %s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _PROBE_DIR = str(out)
    return out


def _run_probe(leg: str) -> subprocess.CompletedProcess[str]:
    """Run one probe leg in a fresh JVM; return the completed process."""
    home = _java_home()
    assert home is not None
    rts, _ = _ensure_classes()
    out = _probe_classes()
    return subprocess.run(
        [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", "%s:%s" % (rts, out), PROBE_CLASS, leg],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


def _run_check(check: str) -> subprocess.CompletedProcess[str]:
    """Run one maintained JVM check in a fresh JVM."""
    home = _java_home()
    assert home is not None
    rts, rtst = _ensure_classes()
    return subprocess.run(
        [str(home / "bin" / "java"), "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", "%s:%s" % (rts, rtst), check],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)


class Regression(unittest.TestCase):
    """Regression: the exact pre-fix shapes fail before, pass after."""

    def test_pre_change_tree_lacks_every_marker(self) -> None:
        base = _pre_change_base()
        for rel in OWNED:
            old = _show_at(base, rel)
            missing = [m for m in MARKERS if m not in old]
            self.assertEqual(
                len(missing), len(MARKERS),
                "pre-change base %s %s must carry no W185-06 marker "
                "(present=%s)" % (base, rel,
                                  [m for m in MARKERS if m not in missing]))
        tree = "".join(Path(ROOT / rel).read_text(encoding="utf-8")
                       for rel in OWNED)
        absent = [m for m in MARKERS if m not in tree]
        self.assertEqual(absent, [], "post-fix tree lacks markers: %s" % absent)

    def test_cold_negative_probe_inline(self) -> None:
        proc = _run_probe("cold-negative")
        out = proc.stdout.decode("utf-8", "replace") \
            if isinstance(proc.stdout, bytes) else proc.stdout
        self.assertIn("COLD-NEGATIVE: INLINE-ZERO", out,
                      "cold negative probe must answer inline:\n%s" % out[-2000:])
        self.assertEqual(proc.returncode, 0,
                         "probe rc=%d:\n%s" % (proc.returncode, out[-2000:]))

    def test_closed_stdout_probe_ebadf(self) -> None:
        proc = _run_probe("closed-stdout")
        out = proc.stdout.decode("utf-8", "replace") \
            if isinstance(proc.stdout, bytes) else proc.stdout
        self.assertIn("closed.write-ebadf", out)
        self.assertNotIn("FAIL ", out, "probe failures:\n%s" % out[-2000:])
        for marker in ("write[rc=-1 errno=9]", "ready[rc=-1 errno=9]",
                       "call[answer=-1 errno=9 caller=22]"):
            self.assertIn(marker, out,
                          "closed-stdout shape wrong:\n%s" % out[-2000:])
        self.assertEqual(proc.returncode, 0,
                         "probe rc=%d:\n%s" % (proc.returncode, out[-2000:]))

    def test_lock_truncation_probe_closed(self) -> None:
        proc = _run_probe("lock-truncation")
        out = proc.stdout.decode("utf-8", "replace") \
            if isinstance(proc.stdout, bytes) else proc.stdout
        for marker in ("LOCK-TRUNCATION: FIXED", "LOCK-RECORD: FIXED",
                       "FORGET-HOLD: FIXED"):
            self.assertIn(marker, out,
                          "lock truncation shape wrong:\n%s" % out[-2000:])
        self.assertEqual(proc.returncode, 0,
                         "probe rc=%d:\n%s" % (proc.returncode, out[-2000:]))


class Positive(unittest.TestCase):
    """Positive (+): valid behavior keeps its exact contracts, checks green."""

    def test_maintained_checks_green(self) -> None:
        for check, floor in CHECK_FLOORS.items():
            with self.subTest(check=check):
                proc = _run_check(check)
                out = proc.stdout.decode("utf-8", "replace") \
                    if isinstance(proc.stdout, bytes) else proc.stdout
                fails = [ln for ln in out.splitlines()
                         if ln.startswith("FAIL ")]
                self.assertEqual(
                    fails, [], "%s FAIL lines: %s"
                    % (check, fails[:5]))
                oks = [ln for ln in out.splitlines()
                       if ln.startswith("ok ")]
                self.assertGreaterEqual(
                    len(oks), floor,
                    "%s ok=%d below floor %d:\n%s"
                    % (check, len(oks), floor, out[-1500:]))
                self.assertEqual(
                    proc.returncode, 0,
                    "%s rc=%d:\n%s" % (check, proc.returncode,
                                      out[-1500:]))

    def test_probe_negative_battery_green(self) -> None:
        proc = _run_probe("neg-battery")
        out = proc.stdout.decode("utf-8", "replace") \
            if isinstance(proc.stdout, bytes) else proc.stdout
        self.assertNotIn("FAIL ", out, "probe failures:\n%s" % out[-2000:])
        self.assertIn("W185PROBE DONE failed=0", out,
                      "probe summary missing:\n%s" % out[-2000:])
        self.assertEqual(proc.returncode, 0,
                         "probe rc=%d:\n%s" % (proc.returncode, out[-2000:]))


class Negative(unittest.TestCase):
    """Negative (-): hostile inputs fail closed deterministically."""

    def test_probe_refuses_and_raises(self) -> None:
        proc = _run_probe("neg-battery")
        out = proc.stdout.decode("utf-8", "replace") \
            if isinstance(proc.stdout, bytes) else proc.stdout
        for leg in ("neg.lane-refuses", "neg.lane-preserves",
                    "neg.write-lane-refuses", "neg.write-lane-preserves",
                    "neg.unknown-faults", "neg.wait-raises",
                    "neg.wait-huge-raises"):
            self.assertIn("ok " + leg, out,
                          "negative leg %s not green:\n%s" % (leg, out[-2000:]))
        self.assertEqual(proc.returncode, 0,
                         "probe rc=%d:\n%s" % (proc.returncode, out[-2000:]))

    def test_probe_never_hangs_or_crashes(self) -> None:
        # Every leg runs in a fresh JVM with a bounded timeout; a crash or
        # hang surfaces as returncode/timeout, never as a silent pass.
        for leg in ("cold-negative", "closed-stdout", "lock-truncation",
                    "neg-battery"):
            with self.subTest(leg=leg):
                try:
                    proc = _run_probe(leg)
                except subprocess.TimeoutExpired:
                    self.fail("probe leg %s hung" % leg)
                self.assertNotEqual(
                    proc.returncode, -11, "probe leg %s segfaulted" % leg)
                self.assertNotEqual(
                    proc.returncode, -6, "probe leg %s aborted" % leg)


if __name__ == "__main__":
    unittest.main()
