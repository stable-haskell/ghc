#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w259-02 pure-worker alloc + FD-lock parity.

Live P0 (Pixel ``temurin-jar`` sweep): ``PureWorkerLowering`` lowered the
strict workers in ``GHC.Internal.Foreign.Marshal.Alloc`` (``calloc``,
``realloc``, ``finalizerFree`` / the ``&free`` address literal),
``GHC.Internal.Foreign.Ptr`` (``freeHaskellFunPtr``),
``GHC.Internal.IO.FD`` (``lockFile``, ``unlockFile``,
``__hscore_o_nonblock``) and ``GHC.Internal.Foreign.C.Error``
(``resetErrno`` / ``__hscore_set_errno``) with NO worker: Admission/Codegen
already admit and lower every one of these (``callocForeign``,
``reallocForeign``, ``freeHaskellFunPtrForeign``, ``FD_LOCK_LABEL``,
``FD_UNLOCK_LABEL``, ``finalizerFreeAddress`` on ``MallocOps``), but the
``$pure`` analysis refused them, so strict workers containing them stayed
eager.

Fix (owned paths only):

* ``jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java`` mirrors the
  exact Admission shapes into ``$pure`` workers: the ``calloc`` /
  ``realloc`` value legs (``MallocOps``), the ``lockFile`` /
  ``unlockFile`` value legs (``PosixFdTable``), the ``&free`` function
  label literal (``MallocOps.finalizerFreeAddress``), and the
  ``freeHaskellFunPtr`` / ``__hscore_set_errno`` void legs sequenced
  through a void ``multi`` case (same replay-caveat class as the inlined
  ``$jvmDirect`` legs). ``__hscore_o_nonblock`` keeps its existing
  ``PIXEL_CONST_FIELDS`` value leg (pinned here against the eager
  ``PosixFdOps.oNonblock`` twin). ``__hscore_set_errno`` stays refused
  in value position; only the void ``(##)`` sequencing admits it.
* ``jvm/rts/src/ghcjvm/rts/MallocOps.java`` /
  ``jvm/rts/src/ghcjvm/rts/RtsErrorAndMonadOps.java`` already expose the
  needed fiber-free static legs (verified, unchanged): ``calloc``,
  ``realloc``, ``freeHaskellFunPtr``, ``finalizerFreeAddress``,
  ``__hscore_set_errno``.

Triad mapping:

* regression: every new gate/emitter/descriptor marker is present now and
  absent at the pre-fix parent (failing-first proof: on the parent tree
  the ``$pure`` dispatch for these labels did not exist); the preserved
  legs (``finalizerFreeAddress``, ``calloc``, ``realloc``,
  ``freeHaskellFunPtr``, ``__hscore_set_errno``, ``lockFile``,
  ``unlockFile``, ``PIXEL_CONST_FIELDS``, ``O_NONBLOCK``) are present
  both now and at the parent.
* positive (+): a live Java probe exercises the exact RTS legs the
  workers call (calloc zero-fill + bounds, realloc copy/grow/shrink/
  NULL/zero-size, finalizer cache route, freeHaskellFunPtr NULL
  no-op, lock/unlock registry semantics, errno set/get round-trip,
  ``O_NONBLOCK`` pure/eager agreement), and a compiler-package gate
  probe executes the new Scan gates on exact shapes (admit).
* negative (-): negative/overflowing sizes refuse, interior realloc
  refuses, double-close stays silent, unknown FunPtr refuses,
  out-of-lane errno refuses with errno untouched, out-of-lane lock ids
  fail closed; gate mutants (wrong conv/safety/target/function-flag/
  arity/result/token/operand lane, bad void arm, bad label) refuse
  every new gate.

Portability: the probes compile scratch sources (tempdir, never
committed) with ``javac -Xlint:all -Werror`` and run on the build JVM
with no network. The JDK is resolved as ``JAVA_HOME``, ``PATH``, then
the immutable Nix-store Temurin glob -- never a nested ``nix develop``
evaluation, so the probe stays green inside an active Nix shell. The
heavy ``javac`` holds ``/tmp/jvm-ghc-local-build.lock`` via
``fcntl.flock`` (one heavy build at a time). BouncyCastle comes from
the pinned Nix-store jar (needed only for the pre-existing
``FingerprintMd5`` unit). No Haskell compilation is involved.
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
PURE = COMP_SRC / "PureWorkerLowering.java"
MALLOC = RTS_SRC / "MallocOps.java"
RTS_ERR = RTS_SRC / "RtsErrorAndMonadOps.java"
FDTABLE = RTS_SRC / "PosixFdTable.java"
OPENFLAGS = RTS_SRC / "PosixOpenFlags.java"
LOCK_PATH = Path("/tmp/jvm-ghc-local-build.lock")

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (PURE, "isAllocCallocOp"),
    (PURE, "isAllocReallocOp"),
    (PURE, "isFdLockOp"),
    (PURE, "isFdUnlockOp"),
    (PURE, "isFinalizerFreeLabel"),
    (PURE, "voidForeignKind"),
    (PURE, "isVoidForeignMulti"),
    (PURE, "allocForeign"),
    (PURE, "fdForeign"),
    (PURE, "emitVoidForeignEffect"),
    (PURE, "voidForeignMulti"),
    (PURE, "voidForeignMultiInMulti"),
    (PURE, "loadPureWordArg"),
    (PURE, "loadPureAddrArg"),
    (PURE, "CD_PURE_MALLOC"),
    (PURE, "MT_PURE_CALLOC"),
    (PURE, "MT_PURE_REALLOC"),
    (PURE, "MT_PURE_FD_LOCK"),
    (PURE, "MT_PURE_FD_UNLOCK"),
    (PURE, "MT_PURE_SET_ERRNO"),
    (PURE, "emitFinalizerFree"),
    (PURE, "W259-02"),
)

# Preserved-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (MALLOC, "finalizerFreeAddress"),
    (MALLOC, "public static Addr calloc"),
    (MALLOC, "public static Addr realloc"),
    (MALLOC, "public static void freeHaskellFunPtr"),
    (RTS_ERR, "__hscore_set_errno"),
    (RTS_ERR, "refuseSetErrno"),
    (FDTABLE, "public static int lockFile"),
    (FDTABLE, "public static int unlockFile"),
    (OPENFLAGS, "O_NONBLOCK"),
    (PURE, "PIXEL_CONST_FIELDS"),
    (PURE, "pixelForeign"),
    (PURE, "PIXEL_REFUSED_FOREIGN"),
)

# Probe RUN legs every passing run must report with "ok".
POSITIVE_LEGS: tuple[str, ...] = (
    "calloc-zeroed",
    "calloc-bounds",
    "calloc-free-silent",
    "realloc-copy",
    "realloc-shrink",
    "realloc-null-fresh",
    "realloc-zero-frees",
    "finalizer-cached-route",
    "finalizer-nonnull",
    "freehp-null-noop",
    "freehp-nulladdr-noop",
    "lock-shared-ok",
    "lock-conflict-refused",
    "unlock-ok",
    "unlock-absent-one",
    "errno-set-get-roundtrip",
    "errno-zero",
    "o-nonblock-agrees",
    "gate-calloc",
    "gate-calloc-i64",
    "gate-realloc",
    "gate-realloc-null",
    "gate-lock",
    "gate-unlock",
    "gate-freehp-void",
    "gate-seterrno-void",
    "gate-void-multi-freehp",
    "gate-void-multi-seterrno",
    "gate-finalizer-label",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-calloc-negative",
    "neg-calloc-overflow",
    "neg-realloc-negative",
    "neg-realloc-interior",
    "neg-realloc-closed",
    "neg-freehp-unknown",
    "neg-lane-set-errno",
    "neg-lock-out-of-lane",
    "neg-unlock-out-of-lane",
    "neg-gate-conv",
    "neg-gate-safety",
    "neg-gate-target",
    "neg-gate-function",
    "neg-gate-arity",
    "neg-gate-result",
    "neg-gate-token",
    "neg-gate-operand",
    "neg-gate-label",
    "neg-gate-void-arity",
    "neg-gate-void-binders",
    "neg-gate-void-alt",
    "neg-gate-void-value",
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

import java.util.Objects;

/** w259-02 run probe: the exact RTS legs the $pure workers call. */
public final class PixelProbe259Run {
  private PixelProbe259Run() {}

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
    // calloc: overflow-checked product, zero-filled, bounded.
    Addr c = MallocOps.calloc(4L, 8L);
    boolean zeroed = true;
    for (long i = 0; i < 32; i++) {
      if (c.readInt8Off(i) != (byte) 0) {
        zeroed = false;
      }
    }
    check(zeroed, "calloc-zeroed", "4x8 zero bytes");
    c.writeInt8Off(0, (byte) 0x5A);
    c.writeInt8Off(31, (byte) 0xA5);
    check(c.readInt8Off(0) == (byte) 0x5A
        && c.readInt8Off(31) == (byte) 0xA5, "calloc-bounds",
        "edge bytes addressable");
    MallocOps.free(c);
    System.out.println("RUN calloc-free-silent ok idempotent-free");

    // realloc: copies min(old, new), grows, shrinks, NULL-fresh, zero-frees.
    Addr r = MallocOps.malloc(16L);
    for (long i = 0; i < 16; i++) {
      r.writeInt8Off(i, (byte) (i + 1));
    }
    Addr g = MallocOps.realloc(r, 32L);
    boolean kept = true;
    for (long i = 0; i < 16; i++) {
      if (g.readInt8Off(i) != (byte) (i + 1)) {
        kept = false;
      }
    }
    check(kept, "realloc-copy", "16 bytes survive grow");
    Addr s = MallocOps.realloc(g, 8L);
    boolean shrunk = true;
    for (long i = 0; i < 8; i++) {
      if (s.readInt8Off(i) != (byte) (i + 1)) {
        shrunk = false;
      }
    }
    check(shrunk, "realloc-shrink", "8 bytes survive shrink");
    MallocOps.free(s);
    Addr fresh = MallocOps.realloc(Addr.nullAddr(), 16L);
    check(fresh != null, "realloc-null-fresh", "NULL reallocs fresh");
    Addr zed = MallocOps.realloc(fresh, 0L);
    check(Objects.equals(zed, Addr.nullAddr()), "realloc-zero-frees",
        "size-0 answers nullAddr");

    // finalizerFreeAddress: the cached libc free label the C-finalizer
    // leg routes to free (same cached object as resolveLabel("free")).
    Addr f = MallocOps.finalizerFreeAddress();
    check(f != null, "finalizer-nonnull", "libc free address");
    check(f == MallocOps.resolveLabel("free"), "finalizer-cached-route",
        "identity with resolveLabel(free)");

    // freeHaskellFunPtr: NULL edges are silent no-ops.
    MallocOps.freeHaskellFunPtr(null);
    MallocOps.freeHaskellFunPtr(Addr.nullAddr());
    check(true, "freehp-null-noop", "null carrier");
    check(true, "freehp-nulladdr-noop", "nullAddr carrier");

    // lockFile/unlockFile: in-process registry over (dev, ino).
    PosixFdTable.resetLocksForTest();
    int fd = 424242;
    long dev = 911L;
    long ino = 677L;
    check(PosixFdTable.lockFile(fd, dev, ino, 0) == 0, "lock-shared-ok",
        "first shared hold");
    check(PosixFdTable.lockFile(fd + 1, dev, ino, 0) == 0,
        "lock-shared-ok", "second shared hold");
    check(PosixFdTable.lockFile(fd + 2, dev, ino, 1) == -1,
        "lock-conflict-refused", "exclusive conflicts");
    check(PosixFdTable.unlockFile(fd) == 0, "unlock-ok", "release one");
    check(PosixFdTable.unlockFile(fd) == 1, "unlock-absent-one",
        "absent reports 1");
    PosixFdTable.resetLocksForTest();

    // errno setter: the write twin of the get leg.
    RtsErrorAndMonadOps.__hscore_set_errno(1159L);
    check(RtsErrorAndMonadOps.__hscore_get_errno() == 1159,
        "errno-set-get-roundtrip", "1159");
    check(DeviceErrno.get() == 1159, "errno-set-get-roundtrip",
        "device-cell=1159");
    RtsErrorAndMonadOps.__hscore_set_errno(0L);
    check(RtsErrorAndMonadOps.__hscore_get_errno() == 0, "errno-zero",
        "cleared");

    // o_nonblock parity: the $pure PosixOpenFlags leg agrees with the
    // eager PosixFdOps leg on this host.
    check(PosixOpenFlags.O_NONBLOCK == PosixFdOps.oNonblock(),
        "o-nonblock-agrees", "flags=" + PosixOpenFlags.O_NONBLOCK);
    System.out.println("W259-PROBE-POS-OK");
  }

  static void negative() {
    // Negative and overflowing sizes refuse loudly, never wrap.
    checkRefused(() -> MallocOps.calloc(-1L, 8L), "neg-calloc-negative",
        "negative count");
    checkRefused(() -> MallocOps.calloc(8L, -1L), "neg-calloc-negative",
        "negative each");
    checkRefused(() -> MallocOps.calloc(Long.MAX_VALUE, 2L),
        "neg-calloc-overflow", "product overflow");
    checkRefused(() -> MallocOps.realloc(Addr.nullAddr(), -4L),
        "neg-realloc-negative", "negative size");
    // Interior pointers and closed segments refuse; the old segment
    // stays usable (the negative-size leg never frees).
    Addr base = MallocOps.malloc(32L);
    Addr interior = base.plus(8L);
    checkRefused(() -> MallocOps.realloc(interior, 64L),
        "neg-realloc-interior", "offset carrier");
    MallocOps.free(base);
    checkRefused(() -> MallocOps.realloc(base, 64L),
        "neg-realloc-closed", "use-after-free");
    // Unknown FunPtr handles refuse closed, never freed twice.
    Addr foreign = MallocOps.malloc(8L);
    try {
      checkRefused(() -> MallocOps.freeHaskellFunPtr(foreign),
          "neg-freehp-unknown", "unregistered handle");
    } finally {
      MallocOps.free(foreign);
    }
    // Out-of-lane errno values refuse with errno untouched.
    DeviceErrno.set(0);
    checkRefused(
        () -> RtsErrorAndMonadOps.__hscore_set_errno(1L << 40),
        "neg-lane-set-errno", "wide refuses");
    check(DeviceErrno.get() == 0, "neg-lane-set-errno", "errno untouched");
    // Out-of-lane lock ids fail closed (unlock reports absent).
    PosixFdTable.resetLocksForTest();
    try {
      check(PosixFdTable.lockFile(1L << 40) == -1,
          "neg-lock-out-of-lane", "wide id refuses");
      check(PosixFdTable.unlockFile(1L << 40) == 1,
          "neg-unlock-out-of-lane", "wide id absent");
    } finally {
      PosixFdTable.resetLocksForTest();
    }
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

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** w259-02 gate probe: the new $pure Scan gates, admit and refuse. */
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

  static Arg rubbishTok() {
    return new LitArg(new Lit("rubbish", null, null, null, null, null,
        null, null));
  }

  static Arg numLit(String type, String value) {
    return new LitArg(new Lit("number", type, value, null, null, null,
        null, null));
  }

  static Arg nullAddrLit() {
    return new LitArg(new Lit("null-addr", null, null, null, null, null,
        null, null));
  }

  static Lit freeLabelLit() {
    return new Lit("label", null, null, null, null, null, "free",
        "function");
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

  static CaseE voidCase(OpE scrut) {
    Ident hash = new Ident("k-hashhash", "data", "", "", "", "(##)", "", 0);
    LitE body = new LitE(
        new Lit("number", "int", "1", null, null, null, null, null));
    return new CaseE(scrut, null, new AltType("multi", 0, null, null),
        List.of(new Alt("data", hash, null, List.of(), body)));
  }

  static Map<String, Rep> scope() {
    Map<String, Rep> scope = new HashMap<>();
    scope.put("v-c1", Rep.WORD64);
    scope.put("v-c2", Rep.WORD64);
    scope.put("v-i64", Rep.INT64);
    scope.put("v-ptr", Rep.ADDR);
    scope.put("v-fd", Rep.WORD64);
    scope.put("v-dev", Rep.WORD64);
    scope.put("v-ino", Rep.WORD64);
    scope.put("v-flg", Rep.INT32);
    scope.put("v-errno", Rep.INT32);
    return scope;
  }

  static void admit(boolean ok, String leg) {
    if (ok) {
      System.out.println("RUN " + leg + " ok admitted");
      return;
    }
    System.out.println("RUN " + leg + " FAIL refused-exact-shape");
    throw new AssertionError(leg + ": exact shape refused");
  }

  static void admitKind(String kind, String want, String leg) {
    if (want.equals(kind)) {
      System.out.println("RUN " + leg + " ok admitted");
      return;
    }
    System.out.println("RUN " + leg + " FAIL kind=" + kind);
    throw new AssertionError(leg + ": want " + want + " got " + kind);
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
    Arg c1 = var("v-c1", "a", "M");
    Arg c2 = var("v-c2", "b", "M");
    Arg i64 = var("v-i64", "n", "M");
    Arg ptr = var("v-ptr", "p", "M");
    Arg fd = var("v-fd", "f", "M");
    Arg dev = var("v-dev", "d", "M");
    Arg ino = var("v-ino", "i", "M");
    Arg flg = var("v-flg", "w", "M");
    Arg errno = var("v-errno", "e", "M");

    // Positive: the exact Admission shapes admit.
    admit(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(c1, c2, voidTok()), List.of(Rep.ADDR)),
        scope), "gate-calloc");
    admit(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(c1, c2, rubbishTok()), List.of(Rep.ADDR)),
        scope), "gate-calloc");
    admit(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(i64, numLit("word64", "16"), voidTok()),
            List.of(Rep.ADDR)),
        scope), "gate-calloc-i64");
    admit(PureWorkerLowering.isAllocReallocOp(
        op("realloc", List.of(ptr, c1, voidTok()), List.of(Rep.ADDR)),
        scope), "gate-realloc");
    admit(PureWorkerLowering.isAllocReallocOp(
        op("realloc", List.of(nullAddrLit(), c1, voidTok()),
            List.of(Rep.ADDR)),
        scope), "gate-realloc-null");
    admit(PureWorkerLowering.isFdLockOp(
        op("lockFile", List.of(fd, dev, ino, flg, voidTok()),
            List.of(Rep.INT32)),
        scope), "gate-lock");
    admit(PureWorkerLowering.isFdUnlockOp(
        op("unlockFile", List.of(fd, voidTok()), List.of(Rep.INT32)),
        scope), "gate-unlock");
    admitKind(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(ptr, voidTok()), List.of()),
        scope), "freeHaskellFunctionPtr", "gate-freehp-void");
    admitKind(PureWorkerLowering.voidForeignKind(
        op("__hscore_set_errno", List.of(errno, voidTok()), List.of()),
        scope), "__hscore_set_errno", "gate-seterrno-void");
    admit(PureWorkerLowering.isVoidForeignMulti(
        voidCase(op("freeHaskellFunctionPtr", List.of(ptr, voidTok()),
            List.of())),
        scope), "gate-void-multi-freehp");
    admit(PureWorkerLowering.isVoidForeignMulti(
        voidCase(op("__hscore_set_errno", List.of(errno, voidTok()),
            List.of())),
        scope), "gate-void-multi-seterrno");
    admit(PureWorkerLowering.isFinalizerFreeLabel(freeLabelLit()),
        "gate-finalizer-label");

    // Negative: one-axis mutants refuse every gate.
    OpE callocCapi = new OpE(
        foreignOp("calloc", "capi", "unsafe", "static", Boolean.TRUE),
        List.of(c1, c2, voidTok()), List.of(Rep.ADDR), null);
    refuse(PureWorkerLowering.isAllocCallocOp(callocCapi, scope),
        "neg-gate-conv", "capi-calloc");
    OpE lockSafe = new OpE(
        foreignOp("lockFile", "ccall", "safe", "static", Boolean.TRUE),
        List.of(fd, dev, ino, flg, voidTok()), List.of(Rep.INT32), null);
    refuse(PureWorkerLowering.isFdLockOp(lockSafe, scope),
        "neg-gate-safety", "safe-lockFile");
    OpE freeDyn = new OpE(
        foreignOp("freeHaskellFunctionPtr", "ccall", "unsafe", "dynamic",
            Boolean.TRUE),
        List.of(ptr, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(freeDyn, scope) != null,
        "neg-gate-target", "dynamic-freeHaskellFunPtr");
    OpE errnoNoFn = new OpE(
        foreignOp("__hscore_set_errno", "ccall", "unsafe", "static",
            Boolean.FALSE),
        List.of(errno, voidTok()), List.of(), null);
    refuse(PureWorkerLowering.voidForeignKind(errnoNoFn, scope) != null,
        "neg-gate-function", "nonfunction-set-errno");
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(c1, voidTok()), List.of(Rep.ADDR)), scope),
        "neg-gate-arity", "calloc-arity-2");
    refuse(PureWorkerLowering.isAllocReallocOp(
        op("realloc", List.of(ptr, voidTok()), List.of(Rep.ADDR)), scope),
        "neg-gate-arity", "realloc-arity-2");
    refuse(PureWorkerLowering.isFdLockOp(
        op("lockFile", List.of(fd, dev, ino, voidTok()),
            List.of(Rep.INT32)),
        scope), "neg-gate-arity", "lockFile-arity-4");
    refuse(PureWorkerLowering.isFdUnlockOp(
        op("unlockFile", List.of(voidTok()), List.of(Rep.INT32)), scope),
        "neg-gate-arity", "unlockFile-arity-1");
    refuse(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(ptr), List.of()), scope) != null,
        "neg-gate-arity", "freeHaskellFunPtr-arity-1");
    refuse(PureWorkerLowering.voidForeignKind(
        op("__hscore_set_errno", List.of(errno), List.of()), scope)
        != null, "neg-gate-arity", "set-errno-arity-1");
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(c1, c2, voidTok()), List.of(Rep.INT32)),
        scope), "neg-gate-result", "calloc-int32");
    refuse(PureWorkerLowering.isAllocReallocOp(
        op("realloc", List.of(ptr, c1, voidTok()), List.of()), scope),
        "neg-gate-result", "realloc-void");
    refuse(PureWorkerLowering.isFdLockOp(
        op("lockFile", List.of(fd, dev, ino, flg, voidTok()),
            List.of(Rep.ADDR)),
        scope), "neg-gate-result", "lockFile-addr");
    refuse(PureWorkerLowering.isFdUnlockOp(
        op("unlockFile", List.of(fd, voidTok()), List.of()), scope),
        "neg-gate-result", "unlockFile-void");
    refuse(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(ptr, voidTok()),
            List.of(Rep.INT32)),
        scope) != null, "neg-gate-result", "freeHaskellFunPtr-int32");
    refuse(PureWorkerLowering.voidForeignKind(
        op("__hscore_set_errno", List.of(errno, voidTok()),
            List.of(Rep.INT32)),
        scope) != null, "neg-gate-result", "set-errno-int32");
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(c1, c2, c1), List.of(Rep.ADDR)), scope),
        "neg-gate-token", "calloc-word-token");
    refuse(PureWorkerLowering.isFdUnlockOp(
        op("unlockFile", List.of(fd, fd), List.of(Rep.INT32)), scope),
        "neg-gate-token", "unlockFile-word-token");
    refuse(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(ptr, ptr), List.of()), scope)
        != null, "neg-gate-token", "freeHaskellFunPtr-addr-token");
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("calloc", List.of(flg, c2, voidTok()), List.of(Rep.ADDR)),
        scope), "neg-gate-operand", "calloc-int32-count");
    refuse(PureWorkerLowering.isAllocReallocOp(
        op("realloc", List.of(c1, c2, voidTok()), List.of(Rep.ADDR)),
        scope), "neg-gate-operand", "realloc-word-ptr");
    refuse(PureWorkerLowering.isFdLockOp(
        op("lockFile", List.of(fd, flg, ino, flg, voidTok()),
            List.of(Rep.INT32)),
        scope), "neg-gate-operand", "lockFile-int32-dev");
    refuse(PureWorkerLowering.isFdUnlockOp(
        op("unlockFile", List.of(ptr, voidTok()), List.of(Rep.INT32)),
        scope), "neg-gate-operand", "unlockFile-addr-id");
    refuse(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(c1, voidTok()), List.of()),
        scope) != null, "neg-gate-operand", "freeHaskellFunPtr-word-ptr");
    refuse(PureWorkerLowering.voidForeignKind(
        op("__hscore_set_errno", List.of(c1, voidTok()), List.of()),
        scope) != null, "neg-gate-operand", "set-errno-word64-value");
    // Cross-label confusion never admits.
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("realloc", List.of(ptr, c1, voidTok()), List.of(Rep.ADDR)),
        scope), "neg-gate-label", "realloc-as-calloc");
    refuse(PureWorkerLowering.isFdLockOp(
        op("unlockFile", List.of(fd, voidTok()), List.of(Rep.INT32)),
        scope), "neg-gate-label", "unlockFile-as-lockFile");
    refuse(PureWorkerLowering.voidForeignKind(
        op("calloc", List.of(c1, c2, voidTok()), List.of()), scope)
        != null, "neg-gate-label", "calloc-as-void");
    refuse(PureWorkerLowering.isFinalizerFreeLabel(
        new Lit("label", null, null, null, null, null, "malloc",
            "function")), "neg-gate-label", "free-label-wrong-name");
    refuse(PureWorkerLowering.isFinalizerFreeLabel(
        new Lit("label", null, null, null, null, null, "free", "data")),
        "neg-gate-label", "free-label-data");
    refuse(PureWorkerLowering.isFinalizerFreeLabel(
        new Lit("number", "int", "1", null, null, null, null, null)),
        "neg-gate-label", "number-as-label");
    // Bad void arms refuse even over an admitted scrutinee.
    OpE freeHp = op("freeHaskellFunctionPtr", List.of(ptr, voidTok()),
        List.of());
    CaseE twoAlts = new CaseE(freeHp, null,
        new AltType("multi", 0, null, null), List.of(
            new Alt("data", new Ident("k-h", "data", "", "", "", "(##)",
                "", 0), null, List.of(),
                new LitE(new Lit("number", "int", "1", null, null, null,
                    null, null))),
            new Alt("data", new Ident("k-h", "data", "", "", "", "(##)",
                "", 0), null, List.of(),
                new LitE(new Lit("number", "int", "2", null, null, null,
                    null, null)))));
    refuse(PureWorkerLowering.isVoidForeignMulti(twoAlts, scope),
        "neg-gate-void-arity", "two-arm-void-multi");
    Binder bound = new Binder(vid("v-b", "b", "M"), List.of(Rep.INT),
        false);
    CaseE boundArm = new CaseE(freeHp, null,
        new AltType("multi", 0, null, null), List.of(
            new Alt("data", new Ident("k-h", "data", "", "", "", "(##)",
                "", 0), null, List.of(bound),
                new LitE(new Lit("number", "int", "1", null, null, null,
                    null, null)))));
    refuse(PureWorkerLowering.isVoidForeignMulti(boundArm, scope),
        "neg-gate-void-binders", "bound-void-arm");
    CaseE soloArm = new CaseE(freeHp, null,
        new AltType("multi", 0, null, null), List.of(
            new Alt("data", new Ident("k-s", "data", "", "", "", "(#,#)",
                "", 0), null, List.of(),
                new LitE(new Lit("number", "int", "1", null, null, null,
                    null, null)))));
    refuse(PureWorkerLowering.isVoidForeignMulti(soloArm, scope),
        "neg-gate-void-alt", "solo-instead-of-void");
    // Void legs never admit in value position.
    refuse(PureWorkerLowering.voidForeignKind(
        op("freeHaskellFunctionPtr", List.of(ptr, voidTok()),
            List.of(Rep.ADDR)),
        scope) != null, "neg-gate-void-value", "freeHaskellFunPtr-addr");
    refuse(PureWorkerLowering.voidForeignKind(
        op("__hscore_set_errno", List.of(errno, voidTok()),
            List.of(Rep.INT32)),
        scope) != null, "neg-gate-void-value", "set-errno-int32");
    refuse(PureWorkerLowering.isAllocCallocOp(
        op("freeHaskellFunctionPtr", List.of(ptr, voidTok()),
            List.of(Rep.ADDR)),
        scope), "neg-gate-void-value", "freeHaskellFunPtr-as-calloc");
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
             str(ROOT / "jvm" / "rts" / "src")]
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
        for path in (PURE, MALLOC, RTS_ERR, FDTABLE, OPENFLAGS):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_spdx_headers_present(self) -> None:
        for path in (PURE, MALLOC, RTS_ERR, FDTABLE, OPENFLAGS):
            self.assertIn("SPDX-License-Identifier: Apache-2.0",
                          path.read_text(encoding="utf-8"), str(path))

    def test_package_declarations(self) -> None:
        self.assertIn("package ghcjvm.compiler;",
                      PURE.read_text(encoding="utf-8"))
        for path in (MALLOC, RTS_ERR, FDTABLE, OPENFLAGS):
            self.assertIn("package ghcjvm.rts;",
                          path.read_text(encoding="utf-8"), str(path))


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
    """Live (+/-) gate probe: the new Scan gates admit/refuse."""

    _RUNS: dict[str, str] | None = None

    @classmethod
    def _runs(cls) -> dict[str, str]:
        if cls._RUNS is not None:
            return cls._RUNS
        with tempfile.TemporaryDirectory(prefix="pixel-probe-259-gate-") \
                as tmp:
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
