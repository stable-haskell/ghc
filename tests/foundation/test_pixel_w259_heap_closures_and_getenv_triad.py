#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w259 heap-closure primcalls + getenv shape.

Live defect (Pixel ``temurin-jar`` clusters): ``GHC.Internal.Heap.Closures``
(23 tests) refused ``$w$cshowsPrec`` / ``areBoxesEqual`` because the two
pinned ``foreign import prim`` pointer views -- ``aToWordzh`` (``aToWord# ::
Any -> Word#``) and ``reallyUnsafePtrEqualityUpToTag``
(``reallyUnsafePtrEqualityUpToTag# :: Any -> Any -> Int#``) -- arrive as
``k=primcall`` (``PrimCallConv`` desugars via ``dsPrimCall``, not ``FCallOp``)
and the main pipeline admitted no such row: the ``primcall`` arm only knew
the stack-clone / stack-decode / allocation-counter / panic seams, so every
``Heap.Closures`` program died at finished-module verification with the
``refused ... primcall operation ...`` needle. The closure-info primops
(``unpackClosure#`` / ``whereFrom#`` / ``closureSize#`` / ``getApStackVal#``)
already had ``Primops.spec`` rows (Goal 0028); only the two ``foreign
import prim`` spellings were missing. No ``collectInfoTable`` primcall exists
in GHC 9.14 (verified against ``primops.txt.pp`` and
``libraries/ghc-internal``): the exact set is these two.

Fix (owned paths only):

* ``jvm/compiler/src/ghcjvm/compiler/Admission.java`` admits the exact
  heap-closure pointer-view primcalls (unit ``ghc-internal``):
  ``aToWordzh`` is ``(BOXED) -> [WORD]``, ``reallyUnsafePtrEqualityUpToTag``
  is ``(BOXED, BOXED) -> [INT]`` (each BOXED lane is exactly LIFTED or
  UNLIFTED, mirroring the admitted ``reallyUnsafePtrEquality#`` gate).
  ADDR, word, float, vector, void, and unknown lanes refuse, so no
  arbitrary pointer cast admits (``INV-HEAP-005``).
* ``jvm/compiler/src/ghcjvm/compiler/Codegen.java`` lowers both shapes
  into the synchronous ``ClosurePtrOps.aToWordzh`` /
  ``HeapClosureOps.areBoxesEqual`` fiber legs. The int status dispatches
  FAULT immediately (progArgv precedent), so a non-closure carrier faults
  the fiber with the ``REFUSED`` needle instead of forging an identity.
  Nothing is entered, forced, or unwrapped.
* ``getenvForeign`` (``Admission.java``) already pins the exact 9.14
  ``foreign ccall unsafe static`` shape ``(addr, void#) -> addr``
  (``GHC.Internal.System.Environment`` ``c_getenv :: CString -> IO (Ptr
  CChar)``); this triad verifies it in both legs -- the normal
  literal-name occurrence and the strict worker-style (``$wlvl``) evaluated
  ``Addr#`` formal occurrence -- through real admission, lowering, linking,
  and execution.

Triad mapping:

* regression: the new markers are present now and absent at the pre-fix
  parent (failing-first proof: on the parent tree the primcall arm refused
  these labels, so the gate probes below refused); the preserved legs
  (``GETENV_LABEL``, panic rows, stack-decode seam, ``EnvOps.getenv``,
  ``HeapClosureOps.areBoxesEqual``, ``ClosurePtrOps.aToWordzh``) are
  present both now and at the parent.
* positive (+): a live RTS probe exercises the exact legs the new emitter
  calls (``areBoxesEqual`` identity/disjoint/null verdicts with
  never-entered thunks and bank discipline, ``aToWordzh`` stability and
  nonzero words, ``EnvOps.getenv`` set/unset/empty round-trips), and a
  same-package gate probe drives the REAL Admission + Codegen (+ Linker +
  Dispatcher where Loader policy permits) pipeline on
  ``Heap.Closures``-shaped documents: ``areBoxesEqual`` same/different
  boxes admit, link, and run; ``getenv`` normal + strict legs admit, link,
  and run; ``aToWord`` admits and emits the exact ``ClosurePtrOps.aToWordzh``
  fiber leg (constant-pool verified) with execution pinned by the RTS
  probe. Full linking of the ``aToWord`` leg additionally needs the Loader
  lane to allowlist ``ghcjvm/rts/ClosurePtrOps`` (``Loader.java``,
  deliberately untouched here); until then its gate leg stops at
  emit-verified by design.
* negative (-): RTS refusals (``aToWordzh`` FAULTs on non-closure carriers
  with the ``REFUSED`` needle, ``getenv`` refuses null); gate mutants
  (wrong label/unit/arity/result lane/operand lane/conv/safety/target for
  every new row) refuse with the historical needles.

Portability: the probes compile scratch sources (tempdir, never committed)
with ``javac -Xlint:all -Werror`` and run on the build JVM with no network.
The JDK is resolved as ``JAVA_HOME``, ``PATH``, then the immutable
Nix-store Temurin glob -- never a nested ``nix develop`` evaluation, so
the probe stays green inside an active Nix shell. The heavy ``javac``
holds ``/tmp/jvm-ghc-local-build.lock`` via ``fcntl.flock`` (one heavy
build at a time). BouncyCastle comes from the pinned Nix-store jar.
No Haskell compilation is involved.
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
COMP_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
ADMISSION = COMP_SRC / "Admission.java"
CODEGEN = COMP_SRC / "Codegen.java"
CLOSURE_PTR_OPS = RTS_SRC / "ClosurePtrOps.java"
HEAP_CLOSURE_OPS = RTS_SRC / "HeapClosureOps.java"
ENV_OPS = RTS_SRC / "EnvOps.java"
LOCK_PATH = Path("/tmp/jvm-ghc-local-build.lock")

# New-per-fix markers: (path, marker). Present now, absent pre-fix.
NEW_MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "ATO_WORD_PRIMCALL_LABEL"),
    (ADMISSION, "PTR_EQ_UPTOTAG_PRIMCALL_LABEL"),
    (ADMISSION, "heapClosuresPrimcall"),
    (ADMISSION, "isBoxedRef"),
    (ADMISSION, "reallyUnsafePtrEqualityUpToTag}"),
    (CODEGEN, "emitHeapClosuresPrimcall"),
    (CODEGEN, "CD_CLOSUREPTROPS"),
    (CODEGEN, "MT_CLOSUREPTR_AWORDZH"),
    (CODEGEN, "MT_HEAPCLOSURE_AREBOXES"),
    (CODEGEN, '"areBoxesEqual"'),
)

# Preserved-leg markers: present now AND at the pre-fix base.
KEPT_MARKERS: tuple[tuple[Path, str], ...] = (
    (ADMISSION, "GETENV_LABEL"),
    (ADMISSION, "getenvForeign"),
    (ADMISSION, "PANIC_PRIMCALL_LABEL"),
    (ADMISSION, "stackDecodePrimcall"),
    (ADMISSION, "panicPrimcall"),
    (CODEGEN, "emitGetenvForeign"),
    (CODEGEN, "MT_ENVOPS_GETENV"),
    (CODEGEN, "emitPanicPrimcall"),
    (ENV_OPS, "public static Addr getenv("),
    (HEAP_CLOSURE_OPS, "public static int areBoxesEqual("),
    (CLOSURE_PTR_OPS, "public static int aToWordzh("),
    (CLOSURE_PTR_OPS, "reallyUnsafePtrEqualityUpToTag"),
)

# Probe RUN legs every passing run must report with "ok".
POSITIVE_LEGS: tuple[str, ...] = (
    "areboxes-self",
    "areboxes-distinct",
    "areboxes-nulls",
    "areboxes-thunk-never-entered",
    "areboxes-bank",
    "zh-atoword",
    "atoword-nonzero",
    "getenv-set",
    "getenv-unset",
    "getenv-empty",
    "gate-atoword",
    "gate-uptotag-same",
    "gate-uptotag-distinct",
    "gate-getenv-normal",
    "gate-getenv-strict",
)

NEGATIVE_LEGS: tuple[str, ...] = (
    "neg-zh-faults",
    "neg-getenv-null",
    "neg-gate-atoword-addr",
    "neg-gate-atoword-word",
    "neg-gate-atoword-arity",
    "neg-gate-atoword-result",
    "neg-gate-atoword-unit",
    "neg-gate-uptotag-arity",
    "neg-gate-uptotag-result",
    "neg-gate-uptotag-operand",
    "neg-gate-uptotag-label",
    "neg-gate-getenv-setenv",
    "neg-gate-getenv-safety",
    "neg-gate-getenv-arity",
    "neg-gate-getenv-result",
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

import java.nio.charset.StandardCharsets;

/** w259 run probe: the exact legs the new primcall emitter calls. */
public final class PixelProbe259Run {
  private PixelProbe259Run() {}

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

  static Thunk freshThrowThunk() {
    return new Thunk(Info.thunk(new BoomCode(), 0, "probe.thunk"));
  }

  static void positive() {
    Fiber f = new Fiber(1_000_000L, 1024, false);
    Con a = new Con.C0(ci());
    Con b = new Con.C0(ci());
    // areBoxesEqual: the exact HeapClosureOps leg the UpToTag primcall lowers to.
    check(HeapClosureOps.areBoxesEqual(f, a, a) == Abi.RETURN && f.w[0] == 1L,
        "areboxes-self", "1");
    check(HeapClosureOps.areBoxesEqual(f, a, b) == Abi.RETURN && f.w[0] == 0L,
        "areboxes-distinct", "0");
    check(HeapClosureOps.areBoxesEqual(f, null, null) == Abi.RETURN && f.w[0] == 1L
        && HeapClosureOps.areBoxesEqual(f, a, null) == Abi.RETURN && f.w[0] == 0L,
        "areboxes-nulls", "1/0");
    // Nothing is entered: a throwing thunk compares by reference and never runs.
    Thunk t = freshThrowThunk();
    check(HeapClosureOps.areBoxesEqual(f, t, t) == Abi.RETURN && f.w[0] == 1L,
        "areboxes-thunk-never-entered", "reference-only");
    check(HeapClosureOps.areBoxesEqual(f, t, a) == Abi.RETURN && f.w[0] == 0L,
        "areboxes-thunk-never-entered", "distinct");
    // The verdict carries no refs: stale reference registers are cleared.
    f.r[0] = a;
    check(HeapClosureOps.areBoxesEqual(f, a, b) == Abi.RETURN && f.r[0] == null,
        "areboxes-bank", "cleared");
    // aToWordzh: the contract the new emitter's FAULT dispatch relies on.
    Fiber g = new Fiber(1_000_000L, 1024, false);
    long wa = ClosurePtrOps.aToWord(a);
    check(ClosurePtrOps.aToWordzh(g, a) == Abi.RETURN && g.w[0] == wa,
        "zh-atoword", "RETURN+register");
    check(wa == ClosurePtrOps.aToWord(a) && wa != 0L,
        "atoword-nonzero", "stable-reserved-0");
    // EnvOps.getenv: set answers the value bytes, unset/empty answer nullAddr#.
    String key = System.getenv("W259_PIXEL_PROBE_VAR") != null
        ? "W259_PIXEL_PROBE_VAR" : "PATH";
    String want = System.getenv(key);
    Addr name = Addr.staticBytes(key.getBytes(StandardCharsets.UTF_8));
    Addr got = EnvOps.getenv(name);
    check(got != null && got != Addr.nullAddr()
        && new String(got.staticPayload(), StandardCharsets.UTF_8).equals(want),
        "getenv-set", key);
    Addr absent = Addr.staticBytes(
        "W259_PIXEL_PROBE_ABSENT_VAR".getBytes(StandardCharsets.UTF_8));
    check(EnvOps.getenv(absent) == Addr.nullAddr(), "getenv-unset", "nullAddr");
    Addr empty = Addr.staticBytes(new byte[0]);
    check(EnvOps.getenv(empty) == Addr.nullAddr(), "getenv-empty", "nullAddr");
    System.out.println("W259-PROBE-POS-OK");
  }

  static void negative() {
    Fiber h = new Fiber(1_000_000L, 1024, false);
    // Non-closure carriers fault closed with the REFUSED needle (INV-HEAP-005).
    check(ClosurePtrOps.aToWordzh(h, "nope") == Abi.FAULT
        && ClosurePtrOps.aToWordzh(h, null) == Abi.FAULT,
        "neg-zh-faults", "FAULT");
    check(h.faultMessage() != null && h.faultMessage().contains("REFUSED"),
        "neg-zh-faults", "needle");
    checkRefused(() -> EnvOps.getenv(null), "neg-getenv-null", "null");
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
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** w259 gate probe: heap-closure primcalls + getenv through the real pipeline. */
public final class W259HeapGetenvProbe {
  private W259HeapGetenvProbe() {}

  public static void main(String[] argv) throws Exception {
    System.out.println("FFI_FLAG=" + System.getProperty("ghcjvm.allowUserFfi"));
    switch (argv[0]) {
      case "pos-atoword" -> runPosAtoword(atowordDoc("W259A"), "gate-atoword");
      case "pos-uptotag-same" -> runPosWordCase(uptotagDoc("W259S", true), "W259S",
          new Object[] {new Con.C0(ci())}, "gate-uptotag-same", 1, 1);
      case "pos-uptotag-distinct" -> runPosWordCase(uptotagDoc("W259D", false), "W259D",
          new Object[] {new Con.C0(ci()), new Con.C0(ci())}, "gate-uptotag-distinct", 2, 2);
      case "pos-getenv-normal" -> runPosGetenv(getenvNormalDoc("W259N"), "W259N",
          new Object[0], "gate-getenv-normal");
      case "pos-getenv-strict" -> runPosGetenv(getenvStrictDoc("W259W"), "W259W",
          new Object[] {probeNameAddr()}, "gate-getenv-strict");
      case "neg-atoword-addr" -> runNeg(atowordMutantDoc("W259N1",
          new LitArg(stringLit("x")), List.of(Rep.WORD)),
          "primcall operation aToWordzh", "neg-gate-atoword-addr");
      case "neg-atoword-word" -> runNeg(atowordMutantDoc("W259N2",
          new LitArg(new Lit("number", "word", "7", null, null, null, null, null)),
          List.of(Rep.WORD)), "primcall operation aToWordzh", "neg-gate-atoword-word");
      case "neg-atoword-arity" -> runNeg(atowordArityDoc("W259N3"),
          "primcall operation aToWordzh", "neg-gate-atoword-arity");
      case "neg-atoword-result" -> runNeg(atowordMutantDoc("W259N4",
          new VarArg(lid("x")), List.of(Rep.INT)),
          "primcall operation aToWordzh", "neg-gate-atoword-result");
      case "neg-atoword-unit" -> runNeg(atowordUnitDoc("W259N5"),
          "primcall operation aToWordzh", "neg-gate-atoword-unit");
      case "neg-uptotag-arity" -> runNeg(uptotagArityDoc("W259N6"),
          "primcall operation reallyUnsafePtrEqualityUpToTag", "neg-gate-uptotag-arity");
      case "neg-uptotag-result" -> runNeg(uptotagResultDoc("W259N7"),
          "primcall operation reallyUnsafePtrEqualityUpToTag", "neg-gate-uptotag-result");
      case "neg-uptotag-operand" -> runNeg(uptotagOperandDoc("W259N8"),
          "primcall operation reallyUnsafePtrEqualityUpToTag", "neg-gate-uptotag-operand");
      case "neg-uptotag-label" -> runNeg(uptotagLabelDoc("W259N9"),
          "primcall operation areBoxesEqual", "neg-gate-uptotag-label");
      case "neg-getenv-setenv" -> runNeg(getenvMutantDoc("W259N10",
          foreignOp("setenv", "ccall", "unsafe", "static", Boolean.TRUE)),
          "foreign operation setenv", "neg-gate-getenv-setenv");
      case "neg-getenv-safety" -> runNeg(getenvMutantDoc("W259N11",
          foreignOp("getenv", "ccall", "safe", "static", Boolean.TRUE)),
          "foreign operation getenv", "neg-gate-getenv-safety");
      case "neg-getenv-arity" -> runNeg(getenvArityDoc("W259N12"),
          "foreign operation getenv", "neg-gate-getenv-arity");
      case "neg-getenv-result" -> runNeg(getenvResultDoc("W259N13"),
          "foreign operation getenv", "neg-gate-getenv-result");
      default -> throw new IllegalArgumentException("unknown mode " + argv[0]);
    }
  }

  /**
   * aToWord positive: Admission admits the exact primcall shape and Codegen
   * emits the {@code ClosurePtrOps.aToWordzh} fiber leg (the constant pool
   * names the exact owner and method; a silently different lowering fails
   * this). Execution of the emitted leg is pinned by the RTS probe
   * ({@code zh-atoword}). Linking is a Loader-policy step: guest code may
   * only reference {@code Loader.RTS_ALLOWLIST} entries and
   * {@code ghcjvm/rts/ClosurePtrOps} is not allowlisted yet (Loader lane),
   * so this leg stops at emit-verified by design.
   */
  private static void runPosAtoword(Doc doc, String leg) throws Exception {
    Compiled c;
    try {
      c = compileDoc(doc);
    } catch (IllegalStateException refused) {
      System.out.println("RUN " + leg + " FAIL refused: " + refused.getMessage());
      throw refused;
    }
    System.out.println("PROGRESS " + leg + " admitted");
    String pool = new String(c.bytes(), StandardCharsets.ISO_8859_1);
    check(pool.contains("ghcjvm/rts/ClosurePtrOps"), leg, "missing owner ref");
    check(pool.contains("aToWordzh"), leg, "missing method ref");
    System.out.println("RUN " + leg + " ok emit-verified");
  }

  private static void runPosWordCase(Doc doc, String module, Object[] refs,
      String leg, int arity, int wantTag) throws Exception {
    Compiled c;
    try {
      c = compileDoc(doc);
    } catch (IllegalStateException refused) {
      System.out.println("RUN " + leg + " FAIL refused: " + refused.getMessage());
      throw refused;
    }
    System.out.println("PROGRESS " + leg + " admitted");
    Info entry;
    try {
      entry = linkEntry(c, module, "entry", arity,
          arity == 2 ? List.of("lifted", "lifted") : List.of("lifted"),
          List.of("lifted"));
    } catch (Throwable th) {
      System.out.println("RUN " + leg + " FAIL link: " + th);
      throw new AssertionError(leg + ": link failed", th);
    }
    System.out.println("PROGRESS " + leg + " linked");
    RunOutcome out;
    try {
      out = runEntry(entry, refs, null, 1000, true);
    } catch (ClassCastException cce) {
      System.out.println("RUN " + leg + " FAIL cce " + cce);
      throw cce;
    }
    check(out.status() == Abi.DONE, leg, "status=" + out.status());
    int tag = (out.value() instanceof Con con) ? con.tag() : -1;
    check(tag == wantTag, leg, "tag=" + tag);
    System.out.println("RUN " + leg + " ok ran");
  }

  private static void runPosGetenv(Doc doc, String module, Object[] refs,
      String leg) throws Exception {
    Compiled c;
    try {
      c = compileDoc(doc);
    } catch (IllegalStateException refused) {
      System.out.println("RUN " + leg + " FAIL refused: " + refused.getMessage());
      throw refused;
    }
    System.out.println("PROGRESS " + leg + " admitted");
    Info entry;
    try {
      entry = linkEntry(c, module, "entry", refs.length == 0 ? 1 : 2,
          refs.length == 0 ? List.of() : List.of("addr"), List.of("addr"));
    } catch (Throwable th) {
      System.out.println("RUN " + leg + " FAIL link: " + th);
      throw new AssertionError(leg + ": link failed", th);
    }
    System.out.println("PROGRESS " + leg + " linked");
    RunOutcome out = runEntry(entry, refs, null, 1000, true);
    check(out.status() == Abi.DONE, leg, "status=" + out.status());
    check(out.value() instanceof Addr, leg,
        "class=" + (out.value() == null ? "null" : out.value().getClass().getName()));
    String decoded =
        new String(((Addr) out.value()).staticPayload(), StandardCharsets.UTF_8);
    check(decoded.equals(envWant()), leg, "value=" + decoded);
    System.out.println("RUN " + leg + " ok ran");
  }

  private static void runNeg(Doc doc, String needle, String leg) throws Exception {
    try {
      compileDoc(doc);
      System.out.println("RUN " + leg + " FAIL admitted");
      throw new AssertionError(leg + ": mutant admitted");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      if (!msg.contains(needle) || msg.contains("ClassCastException")) {
        System.out.println("RUN " + leg + " FAIL msg=" + msg);
        throw new AssertionError(leg + ": wrong refusal: " + msg);
      }
      System.out.println("RUN " + leg + " ok refused");
    }
  }

  static void check(boolean ok, String leg, String detail) {
    if (ok) {
      return;
    }
    System.out.println("RUN " + leg + " FAIL " + detail);
    throw new AssertionError(leg + ": " + detail);
  }

  static String envKey() {
    return System.getenv("W259_PIXEL_PROBE_VAR") != null
        ? "W259_PIXEL_PROBE_VAR" : "PATH";
  }

  static String envWant() {
    String want = System.getenv(envKey());
    return want == null ? "" : want;
  }

  static Addr probeNameAddr() {
    return Addr.staticBytes(envKey().getBytes(StandardCharsets.UTF_8));
  }

  static Info ci() {
    return Info.constructor(null, 1, new byte[0]);
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit stringLit(String text) {
    return new Lit("string", null, null, null,
        text.getBytes(StandardCharsets.UTF_8), null, null, null);
  }

  private static Op primcallOp(String label) {
    return new Op("primcall", label, "ghc-internal", null, null, null, null);
  }

  private static Op foreignOp(String label, String conv, String safety,
      String target, Boolean isFunction) {
    return new Op("foreign", label, null, conv, safety, target, isFunction);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);

  private static Constructor tagConstructor(String module, String name, int tag) {
    return new Constructor(conId(module, name), null, tag, 0, List.of(), null);
  }

  private static ConE tagCon(String module, String name) {
    return new ConE(conId(module, name), List.of(), List.of());
  }

  private static Map<String, Constructor> tagCtors(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(tagConstructor(module, "T", 1).id().key(), tagConstructor(module, "T", 1));
    ctors.put(tagConstructor(module, "F", 2).id().key(), tagConstructor(module, "F", 2));
    return ctors;
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc doc(String module, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)), ctors, Map.of(),
        Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Entry body: case <primcall> of 0# -> F; _ -> T (the real use shape). */
  private static Expr wordCase(String module, OpE scrut, Rep lane, Lit zero) {
    Ident binder = lid("w");
    return new CaseE(scrut, localBinder(binder,
        lane == Rep.WORD ? WORD : INT),
        new AltType("prim", 0, null, lane),
        List.of(new Alt("lit", null, zero, List.of(), tagCon(module, "F")),
            new Alt("default", null, null, List.of(), tagCon(module, "T"))));
  }

  private static Doc atowordDoc(String module) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("aToWordzh"), List.of(new VarArg(x)), WORD, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.WORD,
            new Lit("number", "word", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc uptotagDoc(String module, boolean same) {
    Ident x = lid("x");
    Ident y = lid("y");
    List<Arg> args = same
        ? List.of(new VarArg(x), new VarArg(x))
        : List.of(new VarArg(x), new VarArg(y));
    List<Binder> formals = same
        ? List.of(localBinder(x, LIFTED))
        : List.of(localBinder(x, LIFTED), localBinder(y, LIFTED));
    OpE scrut = new OpE(primcallOp("reallyUnsafePtrEqualityUpToTag"), args, INT, null);
    Bind entry = fun(gid(module, "entry"), formals, LIFTED,
        wordCase(module, scrut, Rep.INT,
            new Lit("number", "int", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static OpE getenvOp(Op op, Arg name, Arg token) {
    return new OpE(op, List.of(name, token), ADDR, null);
  }

  /** Normal leg: the name arrives as an inlined string literal. */
  private static Doc getenvNormalDoc(String module) {
    Ident s0 = lid("s0");
    OpE call = getenvOp(
        foreignOp("getenv", "ccall", "unsafe", "static", Boolean.TRUE),
        new LitArg(stringLit(envKey())), new VarArg(s0));
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(s0, List.of())), ADDR, call);
    return doc(module, List.of(entry), Map.of());
  }

  /** Strict leg: the name arrives as an evaluated Addr# worker formal. */
  private static Doc getenvStrictDoc(String module) {
    Ident name = lid("nm");
    Ident s0 = lid("s0");
    OpE call = getenvOp(
        foreignOp("getenv", "ccall", "unsafe", "static", Boolean.TRUE),
        new VarArg(name), new VarArg(s0));
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(name, ADDR), localBinder(s0, List.of())), ADDR, call);
    return doc(module, List.of(entry), Map.of());
  }

  // ---- mutants (each changes exactly one axis of an admitted shape) ----

  private static Doc atowordMutantDoc(String module, Arg arg, List<Rep> results) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("aToWordzh"), List.of(arg), results, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, results.get(0),
            new Lit("number", results.get(0) == Rep.WORD ? "word" : "int",
                "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc atowordArityDoc(String module) {
    Ident x = lid("x");
    Ident y = lid("y");
    OpE scrut = new OpE(primcallOp("aToWordzh"),
        List.of(new VarArg(x), new VarArg(y)), WORD, null);
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(x, LIFTED), localBinder(y, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.WORD,
            new Lit("number", "word", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc atowordUnitDoc(String module) {
    Ident x = lid("x");
    Op otherUnit = new Op("primcall", "aToWordzh", "other-unit",
        null, null, null, null);
    OpE scrut = new OpE(otherUnit, List.of(new VarArg(x)), WORD, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.WORD,
            new Lit("number", "word", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc uptotagArityDoc(String module) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("reallyUnsafePtrEqualityUpToTag"),
        List.of(new VarArg(x)), INT, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.INT,
            new Lit("number", "int", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc uptotagResultDoc(String module) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("reallyUnsafePtrEqualityUpToTag"),
        List.of(new VarArg(x), new VarArg(x)), WORD, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.WORD,
            new Lit("number", "word", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc uptotagOperandDoc(String module) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("reallyUnsafePtrEqualityUpToTag"),
        List.of(new VarArg(x),
            new LitArg(new Lit("number", "word", "3", null, null, null, null, null))),
        INT, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.INT,
            new Lit("number", "int", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc uptotagLabelDoc(String module) {
    Ident x = lid("x");
    OpE scrut = new OpE(primcallOp("areBoxesEqual"),
        List.of(new VarArg(x), new VarArg(x)), INT, null);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        wordCase(module, scrut, Rep.INT,
            new Lit("number", "int", "0", null, null, null, null, null)));
    return doc(module, List.of(entry), tagCtors(module));
  }

  private static Doc getenvMutantDoc(String module, Op op) {
    Ident s0 = lid("s0");
    OpE call = getenvOp(op, new LitArg(stringLit(envKey())), new VarArg(s0));
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(s0, List.of())), ADDR, call);
    return doc(module, List.of(entry), Map.of());
  }

  private static Doc getenvArityDoc(String module) {
    Ident s0 = lid("s0");
    OpE call = new OpE(
        foreignOp("getenv", "ccall", "unsafe", "static", Boolean.TRUE),
        List.of(new VarArg(s0)), ADDR, null);
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(s0, List.of())), ADDR, call);
    return doc(module, List.of(entry), Map.of());
  }

  private static Doc getenvResultDoc(String module) {
    Ident s0 = lid("s0");
    OpE call = new OpE(
        foreignOp("getenv", "ccall", "unsafe", "static", Boolean.TRUE),
        List.of(new LitArg(stringLit(envKey())), new VarArg(s0)), INT, null);
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(s0, List.of())), INT, call);
    return doc(module, List.of(entry), Map.of());
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Object value, long word, Fiber fiber, int status, long yields) {}

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words, long fuel,
      boolean checking) {
    Fiber f = new Fiber(fuel, 1 << 20, checking);
    f.pushInfo(Stop.frame(refs == null ? 1 : 0, refs == null ? 0 : 1));
    if (refs != null) {
      for (int i = 0; i < refs.length; i++) {
        f.r[i] = refs[i];
      }
    }
    if (words != null) {
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    Object value = f.r[0];
    return new RunOutcome(value, f.w[0], f, status, f.yields);
  }
}
"""


BUILD_JVM = ROOT / ".build" / "jvm"

PROBE_TIMEOUT_S = 600


def _toolchain() -> tuple[str, str]:
    """First runnable (java, javac), JAVA_HOME first, nix store fallback.

    Order mirrors sibling triads so a run inside an active Nix shell never
    spawns a nested ``nix`` evaluation.
    """
    cands: list[tuple[str, str]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append((str(Path(home) / "bin" / "java"),
                      str(Path(home) / "bin" / "javac")))
    if shutil.which("java") and shutil.which("javac"):
        cands.append((str(shutil.which("java")), str(shutil.which("javac"))))
    try:
        stores = sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java"))
    except OSError:
        stores = []
    for java in stores:
        if _safe_isfile(java):
            parent = str(Path(java).parent)
            javac = str(Path(parent) / "javac")
            if _safe_isfile(javac):
                cands.append((java, javac))
    for java, javac in cands:
        if _runnable([java, "-version"]) and _runnable([javac, "-version"]):
            return java, javac
    if not os.environ.get("IN_NIX_SHELL") and shutil.which("nix"):
        prefix = ["nix", "develop", "--offline", "--command"]
        if _runnable([*prefix, "java", "-version"]):
            return " ".join([*prefix, "java"]), " ".join([*prefix, "javac"])
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 java+javac)")


def _built() -> Path | None:
    for module in ("rts", "compiler"):
        if not (BUILD_JVM / module).is_dir():
            return None
    return BUILD_JVM


def _compile_probe(tmpdir: Path, name: str, java_src: str) -> Path:
    """Compile one same-package probe against the built modules (locked)."""
    java, javac = _toolchain()
    build = _built()
    if build is None:
        raise unittest.SkipTest(
            "built classes missing (run rts-build-fast compiler-build-fast)")
    package = "ghcjvm.rts" if "package ghcjvm.rts;" in java_src \
        else "ghcjvm.compiler"
    srcdir = tmpdir / "src" / "ghcjvm" / package.split(".")[1]
    srcdir.mkdir(parents=True, exist_ok=True)
    src = srcdir / (name + ".java")
    src.write_text(java_src, encoding="utf-8")
    outdir = tmpdir / (name + "-classes")
    outdir.mkdir(parents=True, exist_ok=True)
    cp = os.pathsep.join(str(build / m) for m in ("rts", "compiler"))
    proc = _locked_build([javac, "-Xlint:all", "-Werror",
                          "-cp", cp, "-d", str(outdir), str(src)])
    if proc.returncode != 0:
        raise AssertionError(
            "%s javac failed:\n%s\n%s" % (name, proc.stdout[-2000:],
                                          proc.stderr[-3000:]))
    return outdir


def _run_probe(classes: Path, main: str, args: list[str],
               extra_env: dict[str, str] | None = None) -> str:
    """Run one probe mode, return stdout (fail closed on crash)."""
    java, _javac = _toolchain()
    build = _built()
    assert build is not None
    cp = os.pathsep.join([str(classes)] +
                         [str(build / m) for m in ("rts", "compiler")])
    env = _env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, main, *args],
        cwd=str(ROOT), env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=PROBE_TIMEOUT_S,
        check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s %s crashed rc=%d:\n%s\n%s" % (
                main, args, proc.returncode,
                proc.stdout[-2000:], proc.stderr[-2000:]))
    return proc.stdout


def _run_legs(classes: Path, main: str, args: list[str],
              extra_env: dict[str, str] | None = None) -> dict[str, str]:
    """Run one probe mode, return its RUN legs (fail closed)."""
    out = _run_probe(classes, main, args, extra_env)
    legs: dict[str, str] = {}
    for line in out.splitlines():
        parts = line.split(" ", 3)
        if len(parts) >= 3 and parts[0] == "RUN":
            legs[parts[1]] = parts[2]
    return legs


class PixelRegression(unittest.TestCase):
    """The new legs fail before the fix and pass after."""

    def test_source_files_exist(self) -> None:
        for path in (ADMISSION, CODEGEN, CLOSURE_PTR_OPS, HEAP_CLOSURE_OPS,
                     ENV_OPS):
            self.assertTrue(path.is_file(), "missing %s" % path)

    def test_spdx_headers_present(self) -> None:
        for path in (ADMISSION, CODEGEN, CLOSURE_PTR_OPS, HEAP_CLOSURE_OPS,
                     ENV_OPS):
            self.assertIn("SPDX-License-Identifier: Apache-2.0",
                          path.read_text(encoding="utf-8"), str(path))

    def test_package_declarations(self) -> None:
        self.assertIn("package ghcjvm.rts;",
                      CLOSURE_PTR_OPS.read_text(encoding="utf-8"))
        self.assertIn("package ghcjvm.rts;",
                      HEAP_CLOSURE_OPS.read_text(encoding="utf-8"))
        self.assertIn("package ghcjvm.rts;",
                      ENV_OPS.read_text(encoding="utf-8"))
        for path in (ADMISSION, CODEGEN):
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
    """Live (+/-) RTS probe: the exact legs the new emitter calls."""

    _RUNS: dict[str, dict[str, str]] | None = None

    @classmethod
    def _runs(cls) -> dict[str, dict[str, str]]:
        if cls._RUNS is not None:
            return cls._RUNS
        with tempfile.TemporaryDirectory(prefix="pixel-probe-259-") as tmp:
            tmpdir = Path(tmp)
            classes = _compile_probe(tmpdir, "PixelProbe259Run",
                                     PROBE_RTS_JAVA)
            env = {"W259_PIXEL_PROBE_VAR": "w259-ok"}
            cls._RUNS = {
                "pos": _run_legs(classes, "ghcjvm.rts.PixelProbe259Run",
                                 ["pos"], env),
                "neg": _run_legs(classes, "ghcjvm.rts.PixelProbe259Run",
                                 ["neg"], env),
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
    """Live (+/-) gate probe: real Admission+Codegen+Linker+Dispatcher."""

    _CLASSES: Path | None = None
    _TMP: tempfile.TemporaryDirectory | None = None

    @classmethod
    def _classes(cls) -> Path:
        if isinstance(cls._CLASSES, Path):
            return cls._CLASSES
        cls._TMP = tempfile.TemporaryDirectory(prefix="pixel-probe-259-gate-")
        cls._CLASSES = _compile_probe(Path(cls._TMP.name),
                                      "W259HeapGetenvProbe", PROBE_GATE_JAVA)
        return cls._CLASSES

    def _gate(self, mode: str, leg: str) -> None:
        out = _run_probe(self._classes(), "ghcjvm.compiler.W259HeapGetenvProbe",
                         [mode], {"W259_PIXEL_PROBE_VAR": "w259-ok"})
        self.assertIn("RUN %s ok" % leg, out,
                      "%s %s missing ok:\n%s" % (mode, leg, out[-2000:]))

    def test_pos_atoword_admits_and_emits(self) -> None:
        self._gate("pos-atoword", "gate-atoword")

    def test_pos_uptotag_same_admits_links_runs(self) -> None:
        self._gate("pos-uptotag-same", "gate-uptotag-same")

    def test_pos_uptotag_distinct_admits_links_runs(self) -> None:
        self._gate("pos-uptotag-distinct", "gate-uptotag-distinct")

    def test_pos_getenv_normal_admits_links_runs(self) -> None:
        self._gate("pos-getenv-normal", "gate-getenv-normal")

    def test_pos_getenv_strict_admits_links_runs(self) -> None:
        self._gate("pos-getenv-strict", "gate-getenv-strict")

    def test_neg_atoword_addr_refuses(self) -> None:
        self._gate("neg-atoword-addr", "neg-gate-atoword-addr")

    def test_neg_atoword_word_refuses(self) -> None:
        self._gate("neg-atoword-word", "neg-gate-atoword-word")

    def test_neg_atoword_arity_refuses(self) -> None:
        self._gate("neg-atoword-arity", "neg-gate-atoword-arity")

    def test_neg_atoword_result_refuses(self) -> None:
        self._gate("neg-atoword-result", "neg-gate-atoword-result")

    def test_neg_atoword_unit_refuses(self) -> None:
        self._gate("neg-atoword-unit", "neg-gate-atoword-unit")

    def test_neg_uptotag_arity_refuses(self) -> None:
        self._gate("neg-uptotag-arity", "neg-gate-uptotag-arity")

    def test_neg_uptotag_result_refuses(self) -> None:
        self._gate("neg-uptotag-result", "neg-gate-uptotag-result")

    def test_neg_uptotag_operand_refuses(self) -> None:
        self._gate("neg-uptotag-operand", "neg-gate-uptotag-operand")

    def test_neg_uptotag_label_refuses(self) -> None:
        self._gate("neg-uptotag-label", "neg-gate-uptotag-label")

    def test_neg_getenv_setenv_refuses(self) -> None:
        self._gate("neg-getenv-setenv", "neg-gate-getenv-setenv")

    def test_neg_getenv_safety_refuses(self) -> None:
        self._gate("neg-getenv-safety", "neg-gate-getenv-safety")

    def test_neg_getenv_arity_refuses(self) -> None:
        self._gate("neg-getenv-arity", "neg-gate-getenv-arity")

    def test_neg_getenv_result_refuses(self) -> None:
        self._gate("neg-getenv-result", "neg-gate-getenv-result")


if __name__ == "__main__":
    unittest.main()

