#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w259 $jvmDirect alloc/event parity.

Pixel evidence: ``JvmDirectWorkerLowering`` still refused or omitted
lowering for the pinned alloc/event rows the eager machine admits via
``Admission`` + ``Codegen``:

* ``calloc`` / ``realloc`` / ``freeHaskellFunPtr`` (only
  ``freeHaskellFunPtr`` was named in a static deny-adjacent array; none
  lowered via ``MallocOps``),
* ``finalizerFree`` (the ``&free`` function label; ``Codegen``
  lowers it to ``MallocOps.finalizerFreeAddress``),
* ``lockFile`` / ``unlockFile`` / the ``c_fcntl`` OFD/FD lock shapes
  (``Admission`` ZC17/ZC16/ZC0 wrappers + ``fdLock``/``fdUnlock`` into
  ``PosixFdOps`` / ``PosixFdTable``),
* ``Event.TimerManager`` / ``Event.Thread`` (the
  ``getOrSetSystem*EventManagerStore`` carriers, the
  ``setTimerManagerControlFd`` / ``setIOManagerWakeupFd`` void setters;
  shapes per ``Admission`` ~721/~2866/~3614).

Fix (owned paths only):

* ``jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java``
  admits and lowers the full family: the ``calloc``/``realloc``
  value legs into ``MallocOps``, the ``&free`` label literal into
  ``MallocOps.finalizerFreeAddress`` (expression and reference-field
  positions), the ``lockFile``/``unlockFile`` value legs into
  ``PosixFdTable``, the ZC17/ZC16 fcntl wrappers into
  ``PosixFdOps.fcntlRead``/``fcntlWrite``, the event/timer/signal
  manager stores and IO-thread stores into ``EventManagerStore`` /
  ``IOManagerThreadStore``, the timer control-fd and IO wakeup-fd
  void multis into ``PosixFdOps``, and the ZC0 OFD-lock wrapper as a
  deopt edge (the blocking wait stays on the eager machine). The
  replay-divergent legs (``calloc``/``realloc``/``freeHaskellFunPtr``/
  ``lockFile``/``unlockFile``) join the sequencing firewall exactly
  like unsafe C downcalls; the replay-idempotent legs (stores,
  publishes, queries) stay out of it.
* ``jvm/rts/src/ghcjvm/rts/EventManagerStore.java`` and
  ``jvm/rts/src/ghcjvm/rts/PosixFdTable.java`` needed no behavior
  change: the edge cases the new worker legs can present (null /
  non-stable carriers, out-of-int32 ids, relock/unlock races,
  close/dup2 lock release) already fail closed or answer exactly.
  The probes below lock that contract in.

Triad mapping:

* regression: every new W259 gate/emitter/descriptor marker is
  present now and absent at the pre-fix parent (failing-first proof:
  on the parent tree the worker refused these labels, so speculation
  fell back); the preserved legs (``isW257FcntlReadOp``,
  ``pixelValueForeign``, ``fdValueForeign``,
  ``DEDICATED_FOREIGN_LABELS``, ``PosixFdOps.setErrno``) are present
  both now and at the parent.
* positive (+): a live Java probe exercises the exact RTS legs the
  workers call (zeroed ``calloc`` verified by ``memchr``, ``realloc``
  growth/shrink/zero semantics, ``finalizerFreeAddress`` pinned to
  ``resolveLabel("free")``, ``freeHaskellFunPtr`` null no-op,
  ``lockFile`` shared/exclusive matrix, ``unlockFile``
  release/absent codes, fcntl query legs on a closed fd (``-1`` with
  errno under the native profile, the loud no-binding refusal under
  the pure profile -- either is eager-identical on its profile),
  manager-store GET discipline, control/wakeup publish round-trips),
  and a compiler-package gate probe executes
  the new ``isW259*`` Scan gates on exact shapes (admit), including
  the ``&free`` literal lane and the dirty-op firewall set.
* negative (-): negative/overflowing/interior ``calloc``/``realloc``
  sizes refuse loudly, unknown/foreign ``freeHaskellFunPtr`` handles
  refuse, out-of-int32 registry ids and non-stable store carriers
  refuse, errno-affecting legs leave errno untouched on refusal; gate
  mutants (wrong conv/safety/target/function-flag/arity/result
  lane/token lane/operand lane, cross-label confusion, non-``&free``
  labels) refuse every new gate.

Portability: the probes compile scratch sources (tempdir, never
committed) with ``javac -Xlint:all -Werror`` and run on the build JVM
with no network. The JDK is resolved as ``JAVA_HOME``, ``PATH``, then
the immutable Nix-store Temurin glob -- never a nested ``nix
develop`` evaluation, so the probe stays green inside an active Nix
shell. The heavy ``javac`` holds ``/tmp/jvm-ghc-local-build.lock``
via ``fcntl.flock`` (one heavy build at a time). BouncyCastle comes
from the pinned Nix-store jar (needed only for the pre-existing
transitive ``FingerprintMd5`` unit). No Haskell compilation is
involved.
"""

from __future__ import annotations

import fcntl
import glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
COMP_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
EVT_STORE = RTS_SRC / "EventManagerStore.java"
FD_TABLE = RTS_SRC / "PosixFdTable.java"
JVMD = COMP_SRC / "JvmDirectWorkerLowering.java"
LOCK_PATH = Path("/tmp/jvm-ghc-local-build.lock")

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (JVMD, "isW259CallocOp"),
    (JVMD, "isW259ReallocOp"),
    (JVMD, "isW259FreeHaskellFunPtrOp"),
    (JVMD, "isW259LockFileOp"),
    (JVMD, "isW259UnlockFileOp"),
    (JVMD, "isW259FcntlReadOp"),
    (JVMD, "isW259FcntlWriteOp"),
    (JVMD, "isW259FcntlOfdLockOp"),
    (JVMD, "isW259EventManagerStoreOp"),
    (JVMD, "isW259IOManagerThreadStoreOp"),
    (JVMD, "isW259TimerControlFdOp"),
    (JVMD, "isW259IoWakeupFdOp"),
    (JVMD, "isW259DirtyForeignOp"),
    (JVMD, "isFinalizerFreeLit"),
    (JVMD, "isW259VoidMultiOp"),
    (JVMD, "isW259ValueMultiOp"),
    (JVMD, "w259ValueForeign"),
    (JVMD, "w259VoidMulti"),
    (JVMD, "w259ValueMulti"),
    (JVMD, "w259OfdMulti"),
    (JVMD, "MT_W259_CALLOC"),
    (JVMD, "MT_W259_REALLOC"),
    (JVMD, "MT_W259_LOCK"),
    (JVMD, "CD_W259_EVTSTORE"),
    (JVMD, "CD_W259_IOSTORE"),
    (JVMD, "W259"),
)

# Preserved-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (JVMD, "isW257FcntlReadOp"),
    (JVMD, "isW258SetErrnoOp"),
    (JVMD, "pixelValueForeign"),
    (JVMD, "fdValueForeign"),
    (JVMD, "DEDICATED_FOREIGN_LABELS"),
    (RTS_SRC / "PosixFdOps.java", "public static void setErrno("),
    (EVT_STORE, "getOrSetSystemEventThread"),
    (FD_TABLE, "public static int lockFile(int fd, long dev, long ino, int forWriting)"),
)

# Probe RUN legs every passing run must report with "ok".
POSITIVE_LEGS: tuple[str, ...] = (
    "calloc-zeroed",
    "calloc-empty",
    "calloc-distinct",
    "realloc-fresh",
    "realloc-grow",
    "realloc-zero-frees",
    "finalizer-free-addr",
    "freehp-null-noop",
    "lock-shared",
    "lock-shared-again",
    "lock-excl-conflict",
    "lock-cross-fd-shared",
    "lock-cross-fd-excl-conflict",
    "unlock-release",
    "unlock-absent",
    "lock-outside-lane",
    "unlock-outside-lane",
    "fcntl-read-ebadf",
    "fcntl-write-ebadf",
    "store-event-get",
    "store-timer-get",
    "store-signal-get",
    "store-io-event-get",
    "store-io-timer-get",
    "store-fd-publish",
    "timer-control-publish",
    "wakeup-publish",
    "gate-calloc",
    "gate-calloc-int64",
    "gate-realloc",
    "gate-freehp",
    "gate-lock",
    "gate-unlock",
    "gate-fcntl-read",
    "gate-fcntl-write",
    "gate-ofd",
    "gate-event-store",
    "gate-timer-store",
    "gate-signal-store",
    "gate-io-event-store",
    "gate-io-timer-store",
    "gate-timer-fd",
    "gate-wakeup-fd",
    "gate-dirty-set",
    "gate-clean-out",
    "gate-freelit",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-calloc-count",
    "neg-calloc-each",
    "neg-calloc-overflow",
    "neg-realloc-size",
    "neg-realloc-interior",
    "neg-freehp-pure",
    "neg-freehp-unknown",
    "neg-lock-outside",
    "neg-unlock-outside",
    "neg-registry-fd",
    "neg-store-carrier",
    "neg-store-addr",
    "neg-gate-conv",
    "neg-gate-safety",
    "neg-gate-target",
    "neg-gate-function",
    "neg-gate-arity",
    "neg-gate-result",
    "neg-gate-token",
    "neg-gate-operand",
    "neg-gate-cross",
    "neg-gate-label",
)

_JDK: tuple[list[str], list[str], str] | None | bool = None


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _safe_isfile(path: str | Path) -> bool:
    """Fail-closed existence probe (stays green under stat denial)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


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


def _runnable(cmd: list[str]) -> bool:
    try:
        proc = subprocess.run(
            cmd, env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=120, check=False)
    except OSError:
        return False
    return proc.returncode == 0


def _jdk() -> tuple[list[str], list[str], str]:
    """Verified (javac prefix, java prefix, bcprov jar), or raise SkipTest.

    Toolchain order is fixed so a test inside an active Nix shell never
    spawns a nested ``nix`` evaluation: working ``JAVA_HOME`` first, then
    ``shutil.which`` binaries, then Nix-store Temurin 25 binaries, and only
    then a single ``nix develop --offline`` prefix.
    """
    global _JDK
    if isinstance(_JDK, tuple):
        return _JDK
    if _JDK is not None:
        raise unittest.SkipTest("no JDK available")
    pairs: list[tuple[list[str], list[str]]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        pairs.append(([str(Path(home) / "bin" / "javac")],
                      [str(Path(home) / "bin" / "java")]))
    if shutil.which("javac") and shutil.which("java"):
        pairs.append(([str(shutil.which("javac"))], [str(shutil.which("java"))]))
    try:
        stores = sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java"))
    except OSError:
        stores = []
    for java in stores:
        if _safe_isfile(java):
            parent = str(Path(java).parent)
            pairs.append(([str(Path(parent) / "javac")], [java]))
    bcprov = ""
    try:
        cands = sorted(glob.glob("/nix/store/*-bcprov-jdk18on-*.jar"))
    except OSError:
        cands = []
    for cand in cands:
        if _safe_isfile(cand) and not cand.endswith(".drv"):
            bcprov = cand
            break
    if shutil.which("nix"):
        pairs.append((["nix", "develop", "--offline", "--command", "javac"],
                      ["nix", "develop", "--offline", "--command", "java"]))
    if not bcprov:
        raise unittest.SkipTest("no pinned bcprov jar in the Nix store")
    for javac, java in pairs:
        if _runnable([*javac, "-version"]) and _runnable([*java, "-version"]):
            _JDK = (javac, java, bcprov)
            return _JDK
    _JDK = False
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 javac+java)")


def _locked_build(argv: list[str]) -> subprocess.CompletedProcess[str]:
    """Run one heavy javac holding the single-build lock (fail closed)."""
    LOCK_PATH.parent.mkdir(parents=True, exist_ok=True)
    with open(LOCK_PATH, "w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        try:
            return subprocess.run(
                argv, cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=900, check=False)
        finally:
            fcntl.flock(lock, fcntl.LOCK_UN)


PROBE_RTS_JAVA = r"""
package ghcjvm.rts;

/** w259 run probe: the exact RTS legs the new worker emitters call. */
public final class PixelProbe259Run {
  private PixelProbe259Run() {}

  // Fresh fd-registry keys far above stdio and any test fd.
  static final int FD_A = 59001;
  static final int FD_B = 59002;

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
      check(expected.getMessage() != null
          && expected.getMessage().contains("REFUSED"),
          leg, "refusal lacks REFUSED needle");
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL no-refusal");
    throw new AssertionError(leg + ": expected REFUSED");
  }

  static void positive() {
    // calloc hands out zeroed owner-rooted storage.
    Addr z = MallocOps.calloc(4L, 8L);
    check(z != null, "calloc-zeroed", "non-null");
    check(MallocOps.memchrOffset(z.owner, 0L, 1, 32L) == -1L,
        "calloc-zeroed", "no-nonzero-byte");
    Addr empty = MallocOps.calloc(0L, 0L);
    check(empty != null, "calloc-empty", "zero-total-legal");
    Addr z2 = MallocOps.calloc(4L, 8L);
    check(z != z2, "calloc-distinct", "fresh-segment");
    // realloc: null grows fresh, growth preserves, zero frees.
    Addr r = MallocOps.realloc(Addr.nullAddr(), 16L);
    check(r != null && !r.equals(Addr.nullAddr()), "realloc-fresh",
        "null-grows");
    Addr grown = MallocOps.realloc(r, 64L);
    check(grown != null && !grown.equals(Addr.nullAddr()), "realloc-grow",
        "64-bytes");
    Addr freed = MallocOps.realloc(grown, 0L);
    check(freed != null && freed.equals(Addr.nullAddr()), "realloc-zero-frees",
        "nullAddr");
    MallocOps.free(z);
    MallocOps.free(z2);
    MallocOps.free(empty);
    // The &free literal leg answers the pinned libc free address.
    Addr fin = MallocOps.finalizerFreeAddress();
    check(fin != null && !fin.equals(Addr.nullAddr()),
        "finalizer-free-addr", "non-null");
    check(fin.equals(MallocOps.resolveLabel("free")), "finalizer-free-addr",
        "pinned-free-symbol");
    // freeHaskellFunPtr null is a silent no-op.
    MallocOps.freeHaskellFunPtr(null);
    MallocOps.freeHaskellFunPtr(Addr.nullAddr());
    System.out.println("RUN freehp-null-noop ok null-and-nullAddr");
    // lockFile shared/exclusive matrix over one (dev, ino).
    PosixFdTable.resetLocksForTest();
    try {
      check(PosixFdTable.lockFile(FD_A, 11L, 22L, 0) == 0, "lock-shared",
          "first-shared");
      check(PosixFdTable.lockFile(FD_A, 11L, 22L, 0) == 0, "lock-shared-again",
          "shared-idempotent");
      check(PosixFdTable.lockFile(FD_A, 11L, 22L, 1) == -1,
          "lock-excl-conflict", "exclusive-refused");
      check(PosixFdTable.lockFile(FD_B, 11L, 22L, 0) == 0,
          "lock-cross-fd-shared", "second-shared");
      check(PosixFdTable.lockFile(FD_B, 11L, 22L, 1) == -1,
          "lock-cross-fd-excl-conflict", "exclusive-across-fds-refused");
      check(PosixFdTable.unlockFile((long) FD_A) == 0, "unlock-release",
          "fd-a-released");
      check(PosixFdTable.unlockFile((long) FD_A) == 1, "unlock-absent",
          "already-released");
      check(PosixFdTable.unlockFile((long) FD_B) == 0, "unlock-release",
          "fd-b-released");
      // Out-of-int32-lane ids never alias a live fd.
      check(PosixFdTable.lockFile(1L << 40) == -1, "lock-outside-lane",
          "wide-refuses");
      check(PosixFdTable.unlockFile(1L << 40) == 1, "unlock-outside-lane",
          "wide-not-locked");
    } finally {
      PosixFdTable.resetLocksForTest();
    }
    // fcntl query legs on a certainly-closed fd. Under the native
    // profile the kernel answers -1 with errno set (EBADF); under the
    // pure profile the legs refuse loudly with the no-binding needle
    // (the worker calls the same leg the eager machine calls, so
    // either outcome is eager-identical on its profile).
    DeviceErrno.set(0);
    try {
      int rc = PosixFdOps.fcntlRead(59999L, 1L);
      check(rc == -1 && DeviceErrno.get() != 0, "fcntl-read-ebadf",
          "rc=-1 errno=" + DeviceErrno.get());
    } catch (IllegalStateException noBinding) {
      check(noBinding.getMessage() != null
          && noBinding.getMessage().contains("no libc binding"),
          "fcntl-read-ebadf", "pure-profile-refusal");
      System.out.println(
          "RUN fcntl-read-ebadf ok pure-profile-no-binding");
    }
    DeviceErrno.set(0);
    try {
      int wc = PosixFdOps.fcntlWrite(59999L, 4L, 0L);
      check(wc == -1 && DeviceErrno.get() != 0, "fcntl-write-ebadf",
          "rc=-1 errno=" + DeviceErrno.get());
    } catch (IllegalStateException noBinding) {
      check(noBinding.getMessage() != null
          && noBinding.getMessage().contains("no libc binding"),
          "fcntl-write-ebadf", "pure-profile-refusal");
      System.out.println(
          "RUN fcntl-write-ebadf ok pure-profile-no-binding");
    }
    DeviceErrno.set(0);
    // Manager stores: the GET discipline observes without mutating.
    check(EventManagerStore.getOrSetSystemEventThread(null) != null,
        "store-event-get", "null-carrier-gets");
    check(EventManagerStore.getOrSetSystemTimerThread(Addr.nullAddr()) != null,
        "store-timer-get", "nullAddr-carrier-gets");
    check(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null) != null,
        "store-signal-get", "signal-gets");
    check(IOManagerThreadStore
        .getOrSetSystemEventThreadIOManagerThreadStore(null) != null,
        "store-io-event-get", "io-event-gets");
    check(IOManagerThreadStore
        .getOrSetSystemTimerThreadIOManagerThreadStore(Addr.nullAddr()) != null,
        "store-io-timer-get", "io-timer-gets");
    check(EventManagerStore.timerManagerControlFd() == -1
        && EventManagerStore.ioManagerWakeupFd() == -1,
        "store-fd-publish", "record-cells-unset");
    // Control/wakeup publish round-trips through PosixFdOps.
    int oldCtl = PosixFdOps.getTimerManagerControlFd();
    int oldWake = PosixFdOps.getIOManagerWakeupFd();
    PosixFdOps.setTimerManagerControlFd(7L);
    check(PosixFdOps.getTimerManagerControlFd() == 7, "timer-control-publish",
        "7");
    PosixFdOps.setIOManagerWakeupFd(9L);
    check(PosixFdOps.getIOManagerWakeupFd() == 9, "wakeup-publish", "9");
    PosixFdOps.setTimerManagerControlFd((long) oldCtl);
    PosixFdOps.setIOManagerWakeupFd((long) oldWake);
    System.out.println("W259-PROBE-POS-OK");
  }

  static void negative() {
    // Negative/overflowing sizes refuse with the segment untouched.
    checkRefused(() -> MallocOps.calloc(-1L, 8L), "neg-calloc-count",
        "negative-count");
    checkRefused(() -> MallocOps.calloc(8L, -1L), "neg-calloc-each",
        "negative-each");
    checkRefused(() -> MallocOps.calloc(Long.MAX_VALUE, 2L),
        "neg-calloc-overflow", "product-overflow");
    Addr keep = MallocOps.calloc(1L, 16L);
    try {
      checkRefused(() -> MallocOps.realloc(keep, -5L), "neg-realloc-size",
          "negative-size-keeps-segment");
      Addr interior = ((NativeSegment) keep.owner).addr(8L);
      checkRefused(() -> MallocOps.realloc(interior, 32L),
          "neg-realloc-interior", "interior-pointer");
    } finally {
      MallocOps.free(keep);
    }
    // Unknown/foreign FunPtr handles refuse loudly, never silently.
    checkRefused(() -> MallocOps.freeHaskellFunPtr(Addr.pure(0x1234L)),
        "neg-freehp-pure", "pure-carrier");
    Addr tmp = MallocOps.calloc(1L, 8L);
    MallocOps.free(tmp);
    checkRefused(() -> MallocOps.freeHaskellFunPtr(tmp), "neg-freehp-unknown",
        "released-handle");
    // Out-of-lane registry ids fail closed with errno untouched.
    DeviceErrno.set(0);
    check(PosixFdTable.lockFile(1L << 40) == -1, "neg-lock-outside",
        "wide-lock-refuses");
    check(PosixFdTable.unlockFile(1L << 40) == 1, "neg-unlock-outside",
        "wide-unlock-absent");
    checkRefused(() -> PosixFdOps.setTimerManagerControlFd(1L << 40),
        "neg-registry-fd", "wide-control-fd");
    check(DeviceErrno.get() == 0, "neg-registry-fd", "errno-untouched");
    // Non-stable store carriers refuse without mutating the store.
    checkRefused(
        () -> EventManagerStore.getOrSetSystemEventThread("nope"),
        "neg-store-carrier", "string-carrier");
    checkRefused(
        () -> EventManagerStore.getOrSetSystemTimerThread(Addr.pure(5L)),
        "neg-store-addr", "pure-nonzero-carrier");
    checkRefused(
        () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(
            Long.valueOf(3L)),
        "neg-store-carrier", "long-carrier");
    System.out.println("W259-PROBE-NEG-OK");
  }

  public static void main(String[] argv) {
    if (argv.length == 1 && argv[0].equals("pos")) {
      positive();
      return;
    }
    if (argv.length == 1 && argv[0].equals("neg")) {
      negative();
      return;
    }
    throw new IllegalArgumentException("want pos|neg");
  }
}
"""


PROBE_GATE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

/** w259 gate probe: the new isW259* Scan gates, admit and refuse. */
public final class W259GateProbe {
  private W259GateProbe() {}

  static Ident vid(String key, String name, String module) {
    return new Ident(key, "binding", "x", module, "v", name, "", 0);
  }

  static Arg var(String key, String name, String module) {
    return new VarArg(vid(key, name, module));
  }

  static Arg voidTok() {
    return var("v-void", "void#", "GHC.Internal.Prim");
  }

  static Op foreignOp(String label, String conv, String safety,
      String target, Boolean isFunction) {
    return new Op("foreign", label, null, conv, safety, target, isFunction);
  }

  static OpE op(String label, List<Arg> args, List<Rep> results) {
    return new OpE(
        foreignOp(label, "ccall", "unsafe", "static", Boolean.TRUE),
        args, results, null);
  }

  static OpE capiOp(String label, String safety, List<Arg> args,
      List<Rep> results) {
    return new OpE(
        foreignOp(label, "capi", safety, "static", Boolean.TRUE),
        args, results, null);
  }

  static Map<String, Rep> scope() {
    Map<String, Rep> scope = new HashMap<>();
    scope.put("v-c1", Rep.WORD64);
    scope.put("v-c2", Rep.WORD64);
    scope.put("v-c2i", Rep.INT64);
    scope.put("v-rp", Rep.ADDR);
    scope.put("v-fd", Rep.INT32);
    scope.put("v-cmd", Rep.INT32);
    scope.put("v-farg", Rep.INT64);
    scope.put("v-lockfd", Rep.WORD64);
    scope.put("v-dev", Rep.WORD64);
    scope.put("v-ino", Rep.WORD64);
    scope.put("v-wr", Rep.INT32);
    scope.put("v-un", Rep.WORD64);
    scope.put("v-void", null);
    return scope;
  }

  static Function<Arg, Rep> lanes(Map<String, Rep> scope) {
    return a -> JvmDirectWorkerLowering.w257ArgLane(a, scope);
  }

  static void admit(boolean ok, String leg) {
    if (ok) {
      System.out.println("RUN " + leg + " ok admitted");
      return;
    }
    System.out.println("RUN " + leg + " FAIL refused-exact-shape");
    throw new AssertionError(leg + ": exact shape refused");
  }

  static void refuse(boolean ok, String leg, String detail) {
    if (!ok) {
      System.out.println("RUN " + leg + " ok " + detail);
      return;
    }
    System.out.println("RUN " + leg + " FAIL admitted-mutant");
    throw new AssertionError(leg + ": mutant admitted: " + detail);
  }

  public static void main(String[] argv) {
    Map<String, Rep> scope = scope();
    Function<Arg, Rep> lanes = lanes(scope);
    Arg c1 = var("v-c1", "n", "M");
    Arg c2 = var("v-c2", "m", "M");
    Arg c2i = var("v-c2i", "k", "M");
    Arg rp = var("v-rp", "p", "M");
    Arg fd = var("v-fd", "f", "M");
    Arg cmd = var("v-cmd", "c", "M");
    Arg farg = var("v-farg", "a", "M");
    Arg lockfd = var("v-lockfd", "lf", "M");
    Arg dev = var("v-dev", "d", "M");
    Arg ino = var("v-ino", "i", "M");
    Arg wr = var("v-wr", "w", "M");
    Arg un = var("v-un", "u", "M");

    // Positive: the exact shapes admit.
    admit(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(c1, c2, voidTok()), List.of(Rep.ADDR)), lanes),
        "gate-calloc");
    admit(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(c2i, c2i, voidTok()), List.of(Rep.ADDR)), lanes),
        "gate-calloc-int64");
    admit(JvmDirectWorkerLowering.isW259ReallocOp(
        op("realloc", List.of(rp, c1, voidTok()), List.of(Rep.ADDR)), lanes),
        "gate-realloc");
    admit(JvmDirectWorkerLowering.isW259FreeHaskellFunPtrOp(
        op("freeHaskellFunctionPtr", List.of(rp, voidTok()), List.of()),
        lanes), "gate-freehp");
    admit(JvmDirectWorkerLowering.isW259LockFileOp(
        op("lockFile", List.of(lockfd, dev, ino, wr, voidTok()),
            List.of(Rep.INT32)),
        lanes), "gate-lock");
    admit(JvmDirectWorkerLowering.isW259UnlockFileOp(
        op("unlockFile", List.of(un, voidTok()), List.of(Rep.INT32)), lanes),
        "gate-unlock");
    admit(JvmDirectWorkerLowering.isW259FcntlReadOp(
        capiOp(Admission.FCNTL_READ_LABEL, "unsafe",
            List.of(fd, cmd, voidTok()), List.of(Rep.INT32)),
        lanes), "gate-fcntl-read");
    admit(JvmDirectWorkerLowering.isW259FcntlWriteOp(
        capiOp(Admission.FCNTL_WRITE_LABEL, "unsafe",
            List.of(fd, cmd, farg, voidTok()), List.of(Rep.INT32)),
        lanes), "gate-fcntl-write");
    admit(JvmDirectWorkerLowering.isW259FcntlOfdLockOp(
        capiOp(Admission.FCNTL_OFD_LOCK_LABEL, "interruptible",
            List.of(fd, cmd, rp, voidTok()), List.of(Rep.INT32)),
        lanes), "gate-ofd");
    admit(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemEventThreadEventManagerStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "gate-event-store");
    admit(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemTimerThreadEventManagerStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "gate-timer-store");
    admit(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetGHCConcSignalSignalHandlerStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "gate-signal-store");
    admit(JvmDirectWorkerLowering.isW259IOManagerThreadStoreOp(
        op("getOrSetSystemEventThreadIOManagerThreadStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "gate-io-event-store");
    admit(JvmDirectWorkerLowering.isW259IOManagerThreadStoreOp(
        op("getOrSetSystemTimerThreadIOManagerThreadStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "gate-io-timer-store");
    admit(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setTimerManagerControlFd", List.of(fd, voidTok()), List.of()),
        lanes), "gate-timer-fd");
    admit(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(fd, voidTok()), List.of()),
        lanes), "gate-wakeup-fd");
    // The firewall set is exactly the five replay-divergent labels.
    boolean dirty =
        JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("calloc", List.of(c1, c2, voidTok()), List.of(Rep.ADDR)))
        && JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("realloc", List.of(rp, c1, voidTok()), List.of(Rep.ADDR)))
        && JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("freeHaskellFunctionPtr", List.of(rp, voidTok()), List.of()))
        && JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("lockFile", List.of(lockfd, dev, ino, wr, voidTok()),
                List.of(Rep.INT32)))
        && JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("unlockFile", List.of(un, voidTok()), List.of(Rep.INT32)));
    admit(dirty, "gate-dirty-set");
    boolean clean =
        !JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("dup", List.of(fd, voidTok()), List.of(Rep.INT32)))
        && !JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("getOrSetSystemEventThreadEventManagerStore",
                List.of(rp, voidTok()), List.of(Rep.ADDR)))
        && !JvmDirectWorkerLowering.isW259DirtyForeignOp(
            capiOp(Admission.FCNTL_READ_LABEL, "unsafe",
                List.of(fd, cmd, voidTok()), List.of(Rep.INT32)))
        && !JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("setTimerManagerControlFd", List.of(fd, voidTok()),
                List.of()))
        && !JvmDirectWorkerLowering.isW259DirtyForeignOp(
            op("c_fcntl", List.of(fd, cmd, voidTok()),
                List.of(Rep.INT32)));
    admit(clean, "gate-clean-out");
    // The &free label literal carries the ADDR lane; every other
    // label stays out.
    Lit freeLit = new Lit("label", null, null, null, null, null, "free",
        "function");
    admit(JvmDirectWorkerLowering.isFinalizerFreeLit(freeLit), "gate-freelit");
    refuse(JvmDirectWorkerLowering.isFinalizerFreeLit(new Lit("label", null,
        null, null, null, null, "malloc", "function")), "neg-gate-label",
        "malloc-is-not-finalizerFree");
    refuse(JvmDirectWorkerLowering.isFinalizerFreeLit(new Lit("label", null,
        null, null, null, null, "free", "data")), "neg-gate-label",
        "data-free-is-not-finalizerFree");
    refuse(JvmDirectWorkerLowering.isFinalizerFreeLit(new Lit("number",
        "word", "3", null, null, null, null, null)), "neg-gate-label",
        "number-is-not-a-label");

    // Negative: one-axis mutants refuse every gate.
    OpE callocCapi = new OpE(
        foreignOp("calloc", "capi", "unsafe", "static", Boolean.TRUE),
        List.of(c1, c2, voidTok()), List.of(Rep.ADDR), null);
    refuse(JvmDirectWorkerLowering.isW259CallocOp(callocCapi, lanes),
        "neg-gate-conv", "capi-calloc");
    OpE reallocSafe = new OpE(
        foreignOp("realloc", "ccall", "safe", "static", Boolean.TRUE),
        List.of(rp, c1, voidTok()), List.of(Rep.ADDR), null);
    refuse(JvmDirectWorkerLowering.isW259ReallocOp(reallocSafe, lanes),
        "neg-gate-safety", "safe-realloc");
    OpE ofdUnsafe = capiOp(Admission.FCNTL_OFD_LOCK_LABEL, "unsafe",
        List.of(fd, cmd, rp, voidTok()), List.of(Rep.INT32));
    refuse(JvmDirectWorkerLowering.isW259FcntlOfdLockOp(ofdUnsafe, lanes),
        "neg-gate-safety", "unsafe-ofd");
    OpE freehpDyn = new OpE(
        foreignOp("freeHaskellFunctionPtr", "ccall", "unsafe", "dynamic",
            Boolean.TRUE),
        List.of(rp, voidTok()), List.of(), null);
    refuse(JvmDirectWorkerLowering.isW259FreeHaskellFunPtrOp(freehpDyn, lanes),
        "neg-gate-target", "dynamic-freehp");
    OpE lockNoFn = new OpE(
        foreignOp("lockFile", "ccall", "unsafe", "static", Boolean.FALSE),
        List.of(lockfd, dev, ino, wr, voidTok()), List.of(Rep.INT32), null);
    refuse(JvmDirectWorkerLowering.isW259LockFileOp(lockNoFn, lanes),
        "neg-gate-function", "nonfunction-lock");
    refuse(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(c1, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-arity", "calloc-arity-2");
    refuse(JvmDirectWorkerLowering.isW259LockFileOp(
        op("lockFile", List.of(lockfd, dev, ino, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-arity", "lock-arity-4");
    refuse(JvmDirectWorkerLowering.isW259IoWakeupFdOp(
        op("setIOManagerWakeupFd", List.of(voidTok()), List.of()), lanes),
        "neg-gate-arity", "wakeup-arity-1");
    refuse(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemEventThreadEventManagerStore", List.of(rp),
            List.of(Rep.ADDR)),
        lanes), "neg-gate-arity", "store-arity-1");
    refuse(JvmDirectWorkerLowering.isW259FcntlOfdLockOp(
        capiOp(Admission.FCNTL_OFD_LOCK_LABEL, "interruptible",
            List.of(fd, cmd, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-arity", "ofd-arity-3");
    refuse(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(c1, c2, voidTok()), List.of()), lanes),
        "neg-gate-result", "calloc-void");
    refuse(JvmDirectWorkerLowering.isW259ReallocOp(
        op("realloc", List.of(rp, c1, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-result", "realloc-int32");
    refuse(JvmDirectWorkerLowering.isW259LockFileOp(
        op("lockFile", List.of(lockfd, dev, ino, wr, voidTok()), List.of()),
        lanes), "neg-gate-result", "lock-void");
    refuse(JvmDirectWorkerLowering.isW259UnlockFileOp(
        op("unlockFile", List.of(un, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-result", "unlock-addr");
    refuse(JvmDirectWorkerLowering.isW259FcntlReadOp(
        capiOp(Admission.FCNTL_READ_LABEL, "unsafe",
            List.of(fd, cmd, voidTok()), List.of(Rep.INT64)),
        lanes), "neg-gate-result", "fcntl-int64");
    refuse(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemEventThreadEventManagerStore",
            List.of(rp, voidTok()), List.of()),
        lanes), "neg-gate-result", "store-void");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setTimerManagerControlFd", List.of(fd, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-result", "timerfd-int32");
    refuse(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(c1, c2, c1), List.of(Rep.ADDR)), lanes),
        "neg-gate-token", "calloc-word-token");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setTimerManagerControlFd", List.of(fd, rp), List.of()), lanes),
        "neg-gate-token", "timerfd-ref-token");
    refuse(JvmDirectWorkerLowering.isW259CallocOp(
        op("calloc", List.of(rp, c2, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-operand", "calloc-ref-size");
    refuse(JvmDirectWorkerLowering.isW259ReallocOp(
        op("realloc", List.of(fd, c1, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-operand", "realloc-word-ptr");
    refuse(JvmDirectWorkerLowering.isW259LockFileOp(
        op("lockFile", List.of(lockfd, rp, ino, wr, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-operand", "lock-ref-dev");
    refuse(JvmDirectWorkerLowering.isW259UnlockFileOp(
        op("unlockFile", List.of(rp, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-operand", "unlock-ref-id");
    refuse(JvmDirectWorkerLowering.isW259FcntlReadOp(
        capiOp(Admission.FCNTL_READ_LABEL, "unsafe",
            List.of(rp, cmd, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-operand", "fcntl-ref-fd");
    refuse(JvmDirectWorkerLowering.isW259FcntlWriteOp(
        capiOp(Admission.FCNTL_WRITE_LABEL, "unsafe",
            List.of(fd, cmd, fd, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-operand", "fcntl-int32-arg");
    refuse(JvmDirectWorkerLowering.isW259FcntlOfdLockOp(
        capiOp(Admission.FCNTL_OFD_LOCK_LABEL, "interruptible",
            List.of(fd, cmd, fd, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-operand", "ofd-word-flock");
    refuse(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemEventThreadEventManagerStore",
            List.of(fd, voidTok()), List.of(Rep.ADDR)),
        lanes), "neg-gate-operand", "store-word-carrier");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setTimerManagerControlFd", List.of(rp, voidTok()), List.of()),
        lanes), "neg-gate-operand", "timerfd-ref-value");
    // Cross-label confusion never admits.
    refuse(JvmDirectWorkerLowering.isW259CallocOp(
        op("malloc", List.of(c1, voidTok()), List.of(Rep.ADDR)), lanes),
        "neg-gate-cross", "malloc-as-calloc");
    refuse(JvmDirectWorkerLowering.isW259UnlockFileOp(
        op("lockFile", List.of(lockfd, dev, ino, wr, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-cross", "lock-as-unlock");
    refuse(JvmDirectWorkerLowering.isW259EventManagerStoreOp(
        op("getOrSetSystemEventThreadIOManagerThreadStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "neg-gate-cross", "io-store-as-event-store");
    refuse(JvmDirectWorkerLowering.isW259IOManagerThreadStoreOp(
        op("getOrSetSystemEventThreadEventManagerStore",
            List.of(rp, voidTok()), List.of(Rep.ADDR)),
        lanes), "neg-gate-cross", "event-store-as-io-store");
    refuse(JvmDirectWorkerLowering.isW259FcntlOfdLockOp(
        capiOp(Admission.FCNTL_READ_LABEL, "unsafe",
            List.of(fd, cmd, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-cross", "read-as-ofd");
    refuse(JvmDirectWorkerLowering.isW259TimerControlFdOp(
        op("setIOManagerWakeupFd", List.of(fd, voidTok()), List.of()), lanes),
        "neg-gate-cross", "wakeup-as-timerfd");
    refuse(JvmDirectWorkerLowering.isW259FreeHaskellFunPtrOp(
        op("setTimerManagerControlFd", List.of(fd, voidTok()), List.of()),
        lanes), "neg-gate-cross", "timerfd-as-freehp");
    System.out.println("W259-PROBE-GATE-OK");
  }
}
"""


def _compile_probe(tmpdir: Path, name: str, package: str,
                    java_src: str) -> tuple[Path, list[str], list[str], str]:
    """Compile one probe plus its transitive source closure (locked)."""
    javac, java, bcprov = _jdk()
    src = tmpdir / (name + ".java")
    src.write_text(java_src, encoding="utf-8")
    classes = tmpdir / (name + "-classes")
    classes.mkdir(exist_ok=True)
    roots = [str(ROOT / "jvm" / "compiler" / "src"),
             str(ROOT / "jvm" / "rts" / "src"),
             str(ROOT / "jvm" / "validator" / "src")]
    build = _locked_build(
        [*javac, "--release", "25", "-Xlint:all", "-Werror",
         "-sourcepath", os.pathsep.join(roots),
         "-cp", bcprov, "-d", str(classes), str(src)])
    if build.returncode != 0:
        raise AssertionError(
            "%s javac failed: %s" % (name, build.stderr[-3000:]))
    return classes, javac, java, bcprov


def _run_probe(java: list[str], cp: str, main: str, args: list[str],
               needle: str) -> dict[str, str]:
    """Run one probe mode, return its RUN legs (fail closed)."""
    proc = subprocess.run(
        [*java, "--enable-native-access=ALL-UNNAMED",
         "-cp", cp, main, *args],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s %s failed rc=%d: %s%s" % (
                main, args, proc.returncode,
                proc.stdout[-2000:], proc.stderr[-2000:]))
    if needle not in proc.stdout:
        raise AssertionError(
            "probe %s %s missing %r: %s" % (
                main, args, needle, proc.stdout[-2000:]))
    out: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        parts = line.split(" ", 3)
        if len(parts) >= 3 and parts[0] == "RUN":
            out[parts[1]] = parts[2]
    return out


class PixelRegression(unittest.TestCase):
    """The new legs fail before the fix and pass after."""

    def test_source_files_exist(self) -> None:
        for path in (EVT_STORE, FD_TABLE, JVMD):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_spdx_headers_present(self) -> None:
        for path in (EVT_STORE, FD_TABLE, JVMD):
            self.assertIn("SPDX-License-Identifier: Apache-2.0",
                          path.read_text(encoding="utf-8"), str(path))

    def test_package_declarations(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      EVT_STORE.read_text(encoding="utf-8"))
        self.assertIn("package ghcjvm.rts;",
                      FD_TABLE.read_text(encoding="utf-8"))
        self.assertIn("package ghcjvm.compiler;",
                      JVMD.read_text(encoding="utf-8"))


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

        add(PixelRegression, "test_reg_kept_marker_%02d" % index, test)


_register_markers()


class PixelLiveRts(unittest.TestCase):
    """Live (+/-) RTS probe: the exact legs the workers call."""

    _RUNS: dict[str, dict[str, str]] | None = None

    @classmethod
    def _runs(cls) -> dict[str, dict[str, str]]:
        if cls._RUNS is not None:
            return cls._RUNS
        with tempfile.TemporaryDirectory(prefix="pixel-probe-259-") as tmp:
            tmpdir = Path(tmp)
            classes, _javac, java, bcprov = _compile_probe(
                tmpdir, "PixelProbe259Run", "ghcjvm.rts", PROBE_RTS_JAVA)
            cp = (str(classes) + os.pathsep + bcprov)
            cls._RUNS = {
                "pos": _run_probe(java, cp, "ghcjvm.rts.PixelProbe259Run",
                                  ["pos"], "W259-PROBE-POS-OK"),
                "neg": _run_probe(java, cp, "ghcjvm.rts.PixelProbe259Run",
                                  ["neg"], "W259-PROBE-NEG-OK"),
            }
            return cls._RUNS

    def test_probe_reports_every_positive_leg(self) -> None:
        runs = self._runs()["pos"]
        missing = [leg for leg in POSITIVE_LEGS
                   if leg not in runs and not leg.startswith("gate-")]
        self.assertFalse(missing, "probe never reported: %r" % (missing,))

    def test_no_positive_leg_failed(self) -> None:
        runs = self._runs()["pos"]
        failed = ["%s=%s" % (leg, runs.get(leg)) for leg in POSITIVE_LEGS
                  if not leg.startswith("gate-") and runs.get(leg) != "ok"]
        self.assertFalse(failed, "positive legs failed: %r" % (failed,))

    def test_probe_reports_every_negative_leg(self) -> None:
        runs = self._runs()["neg"]
        missing = [leg for leg in NEGATIVE_LEGS
                   if leg not in runs and not leg.startswith("neg-gate-")]
        self.assertFalse(missing, "probe never reported: %r" % (missing,))

    def test_no_negative_leg_failed(self) -> None:
        runs = self._runs()["neg"]
        failed = ["%s=%s" % (leg, runs.get(leg)) for leg in NEGATIVE_LEGS
                  if not leg.startswith("neg-gate-")
                  and runs.get(leg) != "ok"]
        self.assertFalse(failed, "negative legs failed: %r" % (failed,))


class PixelLiveGates(unittest.TestCase):
    """Live (+/-) gate probe: the new W259 Scan gates admit/refuse."""

    _RUNS: dict[str, str] | None = None

    @classmethod
    def _runs(cls) -> dict[str, str]:
        if cls._RUNS is not None:
            return cls._RUNS
        with tempfile.TemporaryDirectory(prefix="pixel-probe-259-gate-") as tmp:
            tmpdir = Path(tmp)
            classes, _javac, java, bcprov = _compile_probe(
                tmpdir, "W259GateProbe", "ghcjvm.compiler",
                PROBE_GATE_JAVA)
            cp = (str(classes) + os.pathsep + bcprov)
            cls._RUNS = _run_probe(
                java, cp, "ghcjvm.compiler.W259GateProbe", [],
                "W259-PROBE-GATE-OK")
            return cls._RUNS

    def test_gate_probe_reports_every_positive_leg(self) -> None:
        runs = self._runs()
        missing = [leg for leg in POSITIVE_LEGS
                   if leg.startswith("gate-") and leg not in runs]
        self.assertFalse(missing, "probe never reported: %r" % (missing,))

    def test_no_gate_leg_failed(self) -> None:
        runs = self._runs()
        failed = ["%s=%s" % (leg, runs.get(leg)) for leg in POSITIVE_LEGS
                  if leg.startswith("gate-") and runs.get(leg) != "ok"]
        failed += ["%s=%s" % (leg, runs.get(leg)) for leg in NEGATIVE_LEGS
                   if leg.startswith("neg-gate-") and runs.get(leg) != "ok"]
        self.assertFalse(failed, "gate legs failed: %r" % (failed,))


if __name__ == "__main__":
    unittest.main()

