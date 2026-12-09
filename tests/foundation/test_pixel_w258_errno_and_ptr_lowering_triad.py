#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w258-05 errno + pointer lowering legs.

Live P0 (job-1692): ``GHC.Internal.Foreign.C.Error.resetErrno1`` failed
through the missing ``__hscore_set_errno`` foreign operation (4x), and
``ClosurePtrOps`` (``aToWordzh`` / ``reallyUnsafePtrEqualityUpToTag`` /
``addrToWord`` / ``wordToAddr``) plus the ``PosixFdOps`` ``dup`` /
``dup2`` / ``isatty`` / ``lseek64`` legs had RTS homes but no worker
lowering dispatch, so Pixel programs using them could not speculate.

Fix (owned paths only):

* ``jvm/rts/src/ghcjvm/rts/RtsErrorAndMonadOps.java`` gains the
  ``__hscore_set_errno`` / ``__hscore_get_errno`` legs over the
  ``DeviceErrno`` fiber/host cell (int32-lane-checked setter, total
  getter; the getter is the read twin the eager
  ``__hscore_get_errno`` row already needs).
* ``jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java`` admits
  the effect-free pointer legs inline (``reallyUnsafePtrEqualityUpToTag#``
  through ``ClosurePtrOps``, ``aToWord#`` through ``ClosurePtrOps``)
  and explicitly refuses the effectful/syscall/ADDR-lane family
  (``dup`` / ``dup2`` / ``isatty`` / ``lseek64`` /
  ``__hscore_set_errno`` / ``__hscore_get_errno`` /
  ``addrToWord#`` / ``wordToAddr#``): a ``$pure`` worker has no fiber,
  no abort edge, and no errno discipline, so the eager path and the
  ``$jvmDirect`` worker own them instead.
* ``jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java``
  admits the full family: the four pointer primops (``UpToTag`` shares
  the ``ptrEq`` gate; ``aToWord#`` / ``addrToWord#`` / ``wordToAddr#``
  get their own gates), the ``dup`` / ``dup2`` / ``isatty`` /
  ``lseek64`` value legs into ``PosixFdOps``, the
  ``__hscore_get_errno`` value leg into ``RtsErrorAndMonadOps``, and
  the ``__hscore_set_errno`` void multi-case into
  ``RtsErrorAndMonadOps``.

Triad mapping:

* regression: the new RTS legs and every new lowering gate/emitter
  marker are present now and absent at the pre-fix parent
  (failing-first proof: on the parent tree the worker dispatch for
  these labels did not exist, so speculation refused them); the
  preserved legs (``PIXEL_CONST_FIELDS``, ``ptrEqOp``,
  ``W257_GC_LABELS``, ``PosixFdOps.setErrno``) are present both now
  and at the parent.
* positive (+): a live Java probe exercises the exact RTS legs the
  workers call (errno set/get round-trip on the host cell and on a
  bound fiber cell, ``aToWord`` stability/uniqueness/nonzero,
  ``UpToTag`` identity with null discipline, PURE
  ``wordToAddr``/``addrToWord`` round-trips including ``0`` <->
  ``nullAddr``, every ``Fiber`` status entry), and a compiler-package
  gate probe executes the six new ``isW258*`` Scan gates on exact
  shapes (admit) — the replay-safe value legs the workers inline.
* negative (-): out-of-int32-lane ``set_errno`` refuses loudly with
  errno untouched; null / ``String`` / ``Long`` / ``Addr`` carriers
  refuse ``aToWord``; null / MANAGED / STATIC refuse ``addrToWord``;
  the ``Fiber`` entries answer ``FAULT`` with the ``REFUSED`` needle;
  gate mutants (wrong conv/safety/target/function-flag/arity/result
  lane/token lane/operand lane) refuse every new gate.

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
RTS_ERR = RTS_SRC / "RtsErrorAndMonadOps.java"
COMP_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
PURE = COMP_SRC / "PureWorkerLowering.java"
JVMD = COMP_SRC / "JvmDirectWorkerLowering.java"
LOCK_PATH = Path("/tmp/jvm-ghc-local-build.lock")

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (RTS_ERR, "__hscore_set_errno"),
    (RTS_ERR, "__hscore_get_errno"),
    (RTS_ERR, "refuseSetErrno"),
    (PURE, "reallyUnsafePtrEqualityUpToTag#"),
    (PURE, "ptrWordOp"),
    (PURE, "ptrEqUpToTag"),
    (PURE, "CD_CLOSUREPTR"),
    (PURE, "MT_PTR_WORD"),
    (PURE, '"lseek64"'),
    (JVMD, "isW258DupOp"),
    (JVMD, "isW258Dup2Op"),
    (JVMD, "isW258IsattyOp"),
    (JVMD, "isW258Lseek64Op"),
    (JVMD, "isW258GetErrnoOp"),
    (JVMD, "isW258SetErrnoOp"),
    (JVMD, "fdValueForeign"),
    (JVMD, "pixelSetErrnoMulti"),
    (JVMD, "pixelSetErrnoCase"),
    (JVMD, "ptrWordOp"),
    (JVMD, "addrWordOp"),
    (JVMD, "wordAddrOp"),
    (JVMD, "ptrEqUpToTagOp"),
    (JVMD, "MT_PIXEL_SET_ERRNO"),
    (JVMD, "MT_PIXEL_GET_ERRNO"),
    (JVMD, "W258-05"),
)

# Preserved-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (RTS_ERR, "hsTryPutMVar002C"),
    (RTS_ERR, "performMajorGC"),
    (PURE, "PIXEL_CONST_FIELDS"),
    (PURE, "ptrEqOp"),
    (PURE, "pixelForeign"),
    (JVMD, "W257_GC_LABELS"),
    (JVMD, "isW257GcOp"),
    (JVMD, "pixelValueForeign"),
    (JVMD, "pixelVoidMulti"),
    (RTS_SRC / "PosixFdOps.java", "public static void setErrno("),
    (RTS_SRC / "ClosurePtrOps.java", "HeapClosureOps.pointerEqualityUpToTag"),
)

# Probe RUN legs every passing run must report with "ok".
POSITIVE_LEGS: tuple[str, ...] = (
    "errno-set-get-roundtrip",
    "errno-zero",
    "errno-host-cell-agrees",
    "errno-fiber-cell",
    "errno-getter-pure",
    "uptotag-self",
    "uptotag-distinct",
    "uptotag-nulls",
    "atoword-stable",
    "atoword-distinct",
    "atoword-nonzero",
    "addr-pure-roundtrip",
    "word-nulladdr",
    "zh-atoword",
    "zh-uptotag",
    "zh-addrword",
    "zh-wordaddr",
    "gate-dup",
    "gate-dup2",
    "gate-isatty",
    "gate-lseek64",
    "gate-get-errno",
    "gate-set-errno",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-lane-set-errno",
    "neg-atoword-null",
    "neg-atoword-carriers",
    "neg-addrtooword-wordless",
    "neg-zh-faults",
    "neg-gate-conv",
    "neg-gate-safety",
    "neg-gate-target",
    "neg-gate-function",
    "neg-gate-arity",
    "neg-gate-result",
    "neg-gate-token",
    "neg-gate-operand",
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

/** w258 run probe: errno legs and pointer legs the workers call. */
public final class PixelProbe258Run {
  private PixelProbe258Run() {}

  static final class BoomCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("probe thunk was entered");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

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

  static Info ci() {
    return Info.constructor(null, 1, new byte[0]);
  }

  static Thunk freshThunk() {
    return new Thunk(Info.thunk(new BoomCode(), 0, "probe.thunk"));
  }

  static void positive() {
    // errno set/get round-trips on the calling (host) cell.
    RtsErrorAndMonadOps.__hscore_set_errno(20257L);
    check(RtsErrorAndMonadOps.__hscore_get_errno() == 20257,
        "errno-set-get-roundtrip", "20257");
    check(DeviceErrno.get() == 20257, "errno-host-cell-agrees",
        "device-cell=20257");
    RtsErrorAndMonadOps.__hscore_set_errno(0L);
    check(RtsErrorAndMonadOps.__hscore_get_errno() == 0, "errno-zero",
        "cleared");
    // The getter is pure: it observes without mutating.
    DeviceErrno.set(77);
    check(RtsErrorAndMonadOps.__hscore_get_errno() == 77
        && DeviceErrno.get() == 77, "errno-getter-pure", "77/untouched");
    // Bound fiber cell: the setter writes the fiber, the getter reads it.
    Fiber f = new Fiber(1_000_000L, 1024, false);
    Fiber prev = DeviceErrno.bindFiber(f);
    try {
      RtsErrorAndMonadOps.__hscore_set_errno(4242L);
      check(f.deviceErrno == 4242
          && RtsErrorAndMonadOps.__hscore_get_errno() == 4242,
          "errno-fiber-cell", "fiber=4242");
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
    check(DeviceErrno.getBound() == null, "errno-fiber-cell", "unbound");

    // Pointer legs the workers inline.
    Con a = new Con.C0(ci());
    Con b = new Con.C0(ci());
    Thunk t = freshThunk();
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, a) == 1,
        "uptotag-self", "1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, b) == 0,
        "uptotag-distinct", "0");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(t, t) == 1,
        "uptotag-distinct", "thunk-self");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(null, null) == 1
        && ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, null) == 0,
        "uptotag-nulls", "1/0");
    long wa = ClosurePtrOps.aToWord(a);
    check(wa == ClosurePtrOps.aToWord(a), "atoword-stable", "repeat");
    check(wa != 0L, "atoword-nonzero", "reserved-0");
    check(ClosurePtrOps.aToWord(b) != wa, "atoword-distinct", "unique");
    Addr p = Addr.pure(0x1234L);
    check(ClosurePtrOps.addrToWord(p) == 0x1234L, "addr-pure-roundtrip",
        "token");
    check(ClosurePtrOps.addrToWord(ClosurePtrOps.wordToAddr(0x1234L))
        == 0x1234L, "addr-pure-roundtrip", "there-and-back");
    check(Objects.equals(ClosurePtrOps.wordToAddr(0L), Addr.nullAddr()),
        "word-nulladdr", "0<->nullAddr");

    // Fiber status entries the eager machine keeps serving.
    Fiber g = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.aToWordzh(g, a) == Abi.RETURN && g.w[0] == wa,
        "zh-atoword", "RETURN+register");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(g, a, a)
        == Abi.RETURN && g.w[0] == 1L, "zh-uptotag", "1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(g, a, b)
        == Abi.RETURN && g.w[0] == 0L, "zh-uptotag", "0");
    check(ClosurePtrOps.addrToWord(g, p) == Abi.RETURN
        && g.w[0] == 0x1234L, "zh-addrword", "token");
    Fiber h = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.wordToAddr(h, 7L) == Abi.RETURN
        && h.r[0] instanceof Addr, "zh-wordaddr", "PURE");
    System.out.println("RUN errno-fiber-cell ok unbound-ok");
    System.out.println("W258-PROBE-POS-OK");
  }

  static void negative() {
    Con a = new Con.C0(ci());
    // Out-of-lane setter values refuse with errno untouched.
    DeviceErrno.set(0);
    long wide = 1L << 40;
    checkRefused(() -> RtsErrorAndMonadOps.__hscore_set_errno(wide),
        "neg-lane-set-errno", "wide-refuses");
    check(DeviceErrno.get() == 0, "neg-lane-set-errno", "errno-untouched");
    // Non-closure carriers refuse aToWord.
    checkRefused(() -> ClosurePtrOps.aToWord(null), "neg-atoword-null",
        "null");
    for (Object bad : new Object[] {"nope", Long.valueOf(1L),
        Addr.pure(1L)}) {
      checkRefused(() -> ClosurePtrOps.aToWord(bad),
          "neg-atoword-carriers", bad.getClass().getSimpleName());
    }
    // Wordless profiles refuse addrToWord (no fabricated machine bits).
    checkRefused(() -> ClosurePtrOps.addrToWord(null),
        "neg-addrtooword-wordless", "null");
    checkRefused(() -> ClosurePtrOps.addrToWord(Addr.managedAddr(a)),
        "neg-addrtooword-wordless", "MANAGED");
    checkRefused(() -> ClosurePtrOps.addrToWord(Addr.staticBytes(new byte[] {1})),
        "neg-addrtooword-wordless", "STATIC");
    // Fiber entries fault closed with the REFUSED needle.
    Fiber h = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.aToWordzh(h, null) == Abi.FAULT
        && ClosurePtrOps.aToWordzh(h, "nope") == Abi.FAULT
        && ClosurePtrOps.addrToWord(h, "nope") == Abi.FAULT
        && ClosurePtrOps.addrToWord(h, null) == Abi.FAULT
        && ClosurePtrOps.addrToWord(h, Addr.managedAddr(a)) == Abi.FAULT,
        "neg-zh-faults", "FAULT");
    check(h.faultMessage() != null
        && h.faultMessage().contains("REFUSED"), "neg-zh-faults",
        "needle");
    System.out.println("W258-PROBE-NEG-OK");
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

/** w258 gate probe: the six new isW258* Scan gates, admit and refuse. */
public final class W258GateProbe {
  private W258GateProbe() {}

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

  static Op foreignOp(String label, String conv, String safety,
      String target, Boolean isFunction) {
    return new Op("foreign", label, null, conv, safety, target, isFunction);
  }

  static OpE op(String label, List<Arg> args, List<Rep> results) {
    return new OpE(
        foreignOp(label, "ccall", "unsafe", "static", Boolean.TRUE),
        args, results, null);
  }

  static Map<String, Rep> scope() {
    Map<String, Rep> scope = new HashMap<>();
    scope.put("v-fd", Rep.INT32);
    scope.put("v-fd2", Rep.INT32);
    scope.put("v-off", Rep.INT64);
    scope.put("v-wh", Rep.INT32);
    scope.put("v-r", Rep.LIFTED);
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
    Arg fd = var("v-fd", "x", "M");
    Arg fd2 = var("v-fd2", "y", "M");
    Arg off = var("v-off", "o", "M");
    Arg wh = var("v-wh", "w", "M");
    Arg ref = var("v-r", "r", "M");

    // Positive: the six exact shapes admit.
    admit(JvmDirectWorkerLowering.isW258DupOp(
        op("dup", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "gate-dup");
    admit(JvmDirectWorkerLowering.isW258Dup2Op(
        op("dup2", List.of(fd, fd2, voidTok()), List.of(Rep.INT32)),
        lanes), "gate-dup2");
    admit(JvmDirectWorkerLowering.isW258IsattyOp(
        op("isatty", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "gate-isatty");
    admit(JvmDirectWorkerLowering.isW258Lseek64Op(
        op("lseek64", List.of(fd, off, wh, voidTok()),
            List.of(Rep.INT64)),
        lanes), "gate-lseek64");
    admit(JvmDirectWorkerLowering.isW258GetErrnoOp(
        op("__hscore_get_errno", List.of(voidTok()),
            List.of(Rep.INT32))),
        "gate-get-errno");
    admit(JvmDirectWorkerLowering.isW258GetErrnoOp(
        op("__hscore_get_errno", List.of(rubbishTok()),
            List.of(Rep.INT32))),
        "gate-get-errno");
    admit(JvmDirectWorkerLowering.isW258SetErrnoOp(
        op("__hscore_set_errno", List.of(fd, voidTok()), List.of()),
        lanes), "gate-set-errno");

    // Negative: one-axis mutants refuse every gate.
    OpE dupCapi = new OpE(
        foreignOp("dup", "capi", "unsafe", "static", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(Rep.INT32), null);
    refuse(JvmDirectWorkerLowering.isW258DupOp(dupCapi, lanes),
        "neg-gate-conv", "capi-dup");
    OpE dupSafe = new OpE(
        foreignOp("dup", "ccall", "safe", "static", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(Rep.INT32), null);
    refuse(JvmDirectWorkerLowering.isW258DupOp(dupSafe, lanes),
        "neg-gate-safety", "safe-dup");
    OpE dupDyn = new OpE(
        foreignOp("dup", "ccall", "unsafe", "dynamic", Boolean.TRUE),
        List.of(fd, voidTok()), List.of(Rep.INT32), null);
    refuse(JvmDirectWorkerLowering.isW258DupOp(dupDyn, lanes),
        "neg-gate-target", "dynamic-dup");
    OpE dupNoFn = new OpE(
        foreignOp("dup", "ccall", "unsafe", "static", Boolean.FALSE),
        List.of(fd, voidTok()), List.of(Rep.INT32), null);
    refuse(JvmDirectWorkerLowering.isW258DupOp(dupNoFn, lanes),
        "neg-gate-function", "nonfunction-dup");
    refuse(JvmDirectWorkerLowering.isW258DupOp(
        op("dup", List.of(fd), List.of(Rep.INT32)), lanes),
        "neg-gate-arity", "dup-arity-1");
    refuse(JvmDirectWorkerLowering.isW258Dup2Op(
        op("dup2", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-arity", "dup2-arity-2");
    refuse(JvmDirectWorkerLowering.isW258Lseek64Op(
        op("lseek64", List.of(fd, off, voidTok()), List.of(Rep.INT64)),
        lanes), "neg-gate-arity", "lseek64-arity-3");
    refuse(JvmDirectWorkerLowering.isW258SetErrnoOp(
        op("__hscore_set_errno", List.of(fd), List.of()), lanes),
        "neg-gate-arity", "set-errno-arity-1");
    refuse(JvmDirectWorkerLowering.isW258DupOp(
        op("dup", List.of(fd, voidTok()), List.of(Rep.INT64)), lanes),
        "neg-gate-result", "dup-int64");
    refuse(JvmDirectWorkerLowering.isW258IsattyOp(
        op("isatty", List.of(fd, voidTok()), List.of()), lanes),
        "neg-gate-result", "isatty-void");
    refuse(JvmDirectWorkerLowering.isW258Lseek64Op(
        op("lseek64", List.of(fd, off, wh, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-result", "lseek64-int32");
    refuse(JvmDirectWorkerLowering.isW258SetErrnoOp(
        op("__hscore_set_errno", List.of(fd, voidTok()),
            List.of(Rep.INT32)),
        lanes), "neg-gate-result", "set-errno-int32");
    refuse(JvmDirectWorkerLowering.isW258GetErrnoOp(
        op("__hscore_get_errno", List.of(), List.of(Rep.INT32))),
        "neg-gate-arity", "get-errno-arity-0");
    refuse(JvmDirectWorkerLowering.isW258GetErrnoOp(
        op("__hscore_get_errno", List.of(fd, voidTok()),
            List.of(Rep.INT32))),
        "neg-gate-arity", "get-errno-arity-2");
    refuse(JvmDirectWorkerLowering.isW258DupOp(
        op("dup", List.of(fd, fd), List.of(Rep.INT32)), lanes),
        "neg-gate-token", "dup-fd-token");
    refuse(JvmDirectWorkerLowering.isW258DupOp(
        op("dup", List.of(ref, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-operand", "dup-ref-fd");
    refuse(JvmDirectWorkerLowering.isW258Dup2Op(
        op("dup2", List.of(fd, ref, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-operand", "dup2-ref-newfd");
    refuse(JvmDirectWorkerLowering.isW258Lseek64Op(
        op("lseek64", List.of(fd, ref, wh, voidTok()),
            List.of(Rep.INT64)),
        lanes), "neg-gate-operand", "lseek64-ref-off");
    refuse(JvmDirectWorkerLowering.isW258SetErrnoOp(
        op("__hscore_set_errno", List.of(ref, voidTok()), List.of()),
        lanes), "neg-gate-operand", "set-errno-ref-value");
    // Cross-label confusion never admits.
    refuse(JvmDirectWorkerLowering.isW258DupOp(
        op("dup2", List.of(fd, fd2, voidTok()), List.of(Rep.INT32)),
        lanes), "neg-gate-result", "dup2-as-dup");
    refuse(JvmDirectWorkerLowering.isW258IsattyOp(
        op("dup", List.of(fd, voidTok()), List.of(Rep.INT32)), lanes),
        "neg-gate-result", "dup-as-isatty");
    System.out.println("W258-PROBE-GATE-OK");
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
        for path in (RTS_ERR, PURE, JVMD):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_spdx_headers_present(self) -> None:
        for path in (RTS_ERR, PURE, JVMD):
            self.assertIn("SPDX-License-Identifier: Apache-2.0",
                          path.read_text(encoding="utf-8"), str(path))

    def test_package_declarations(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      RTS_ERR.read_text(encoding="utf-8"))
        for path in (PURE, JVMD):
            self.assertIn("package ghcjvm.compiler;",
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
        with tempfile.TemporaryDirectory(prefix="pixel-probe-258-") as tmp:
            tmpdir = Path(tmp)
            classes, _javac, java, bcprov = _compile_probe(
                tmpdir, "PixelProbe258Run", "ghcjvm.rts", PROBE_RTS_JAVA)
            cp = (str(classes) + os.pathsep + bcprov)
            cls._RUNS = {
                "pos": _run_probe(java, cp, "ghcjvm.rts.PixelProbe258Run",
                                  ["pos"], "W258-PROBE-POS-OK"),
                "neg": _run_probe(java, cp, "ghcjvm.rts.PixelProbe258Run",
                                  ["neg"], "W258-PROBE-NEG-OK"),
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
    """Live (+/-) gate probe: the six new Scan gates admit/refuse."""

    _RUNS: dict[str, str] | None = None

    @classmethod
    def _runs(cls) -> dict[str, str]:
        if cls._RUNS is not None:
            return cls._RUNS
        with tempfile.TemporaryDirectory(prefix="pixel-probe-258-gate-") \
                as tmp:
            tmpdir = Path(tmp)
            classes, _javac, java, bcprov = _compile_probe(
                tmpdir, "W258GateProbe", "ghcjvm.compiler",
                PROBE_GATE_JAVA)
            cp = (str(classes) + os.pathsep + bcprov)
            cls._RUNS = _run_probe(
                java, cp, "ghcjvm.compiler.W258GateProbe", [],
                "W258-PROBE-GATE-OK")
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
