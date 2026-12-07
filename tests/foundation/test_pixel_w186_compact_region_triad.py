# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel compact-region slice (w186-04).

The compact-region allocation emitters served their physical slot arrays raw:
``compactNew#``/``compactResize#``/``compactSize#`` indexed ``a[0..]``/``r[0]``
directly, so a malformed call (truncated or surplus slots) surfaced as the
JVM's own ``ArrayIndexOutOfBoundsException`` with no op attribution, or was
silently admitted. The transitive-closure copy entry accepted a non-carrier
``region`` with the missing-storage fault (whose attach remedy throws for a
bogus carrier), and the pinned static-elision rule admitted linker-marked
statics whose header disagrees with storage, or whose descriptor the pinned
``closureSize#`` rule refuses (unknown lanes), returning the malformed
original instead of failing closed. The fix wraps every plain compact
emitter row in a ``checked()`` guard backed by one outlined cold
``refuseArity`` builder, refuses non-carrier regions with a named carrier
fault, and routes malformed static headers through the copy path's exact
pinned refusals (descriptor/storage agreement plus ``closureSize#``
lane validity before elision). Valid arities, valid carriers, and
well-formed statics behave byte-identically.

* Regression: the exact failing-first reproducers — truncated/result
  slot arrays for each of the 3 compact emitter rows now refuse with
  ``IllegalArgumentException`` naming the op and the arity (before they
  threw ``ArrayIndexOutOfBoundsException``); a non-carrier ``region``
  now faults naming ``non-CompactRegion`` (before: the missing-storage
  fault); a linker-marked static with an unknown lane, or with a
  header/storage arity mismatch, now faults with the exact pinned
  diagnostic (before: silently elided with ``RETURN`` identical).
* Positive (+): valid slot shapes emit without refusal, and valid edge
  programs run exactly — the ``new0 -> resize0`` allocator chain,
  unsigned wrap, sharing copies with identity, holder-mediated sharing
  cycles terminating with round-trip backedges, well-formed static-leaf
  elision identical and unowned, payload references carried as-is, and
  ``regionOf`` round-trips.
* Negative (-): corrupt schedules refuse fail-closed — oversized and
  empty slot arrays on every compact emitter row, unknown flag bits,
  null regions/roots, unevaluated-thunk and legacy-descriptor roots, and
  the no-sharing cycle diverging bounded (named, rolled back, never a
  ``<<loop>>`` value).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

COMPACT_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "CompactRegionFamily.java")
GRAPH_OPS = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
             / "rts" / "CompactGraphOps.java")
REGION_OPS = (ROOT / "jvm" / "rts" / "src" / "ghcjvm"
              / "rts" / "CompactRegionOps.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
COMPACT_ROWS = {
    "compactNew#": (1, 1),
    "compactResize#": (2, 0),
    "compactSize#": (1, 1),
}

HARNESS_ROWS = (
    ("compactNew#", 1, 1),
    ("compactResize#", 2, 0),
    ("compactSize#", 1, 1),
)

HARNESS_JAVA = r"""
import ghcjvm.compiler.CompactRegionFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CompactGraphOps;
import ghcjvm.rts.CompactGraphStorage;
import ghcjvm.rts.CompactRegionOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W186CompactRegionProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w186-compact-region: " + name);
    } else {
      System.out.println("FAIL w186-compact-region: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("compactNew#", 1, 1),
      new Row("compactResize#", 2, 0),
      new Row("compactSize#", 1, 1));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = new CompactRegionFamily().emitters().get(row.op());
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmit(Primops.Emitter e, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w186.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    // Truncated arg slots must refuse with the op-naming arity error.
    int useArgs = row.args() > 0 ? row.args() - 1 : 1;
    String verdict = tryEmit(e, useArgs, row.results());
    boolean ok = verdict.startsWith("IAE:") && verdict.contains("arity")
        && verdict.contains(row.op());
    check(ok, "regression arity-refusal " + row.op(),
        "saw " + verdict + " want op-naming arity IAE");
    // Truncated result slots must refuse the same way.
    int useResults = row.results() > 0 ? row.results() - 1 : 1;
    String verdictR = tryEmit(e, row.args(), useResults);
    boolean okR = verdictR.startsWith("IAE:") && verdictR.contains("arity")
        && verdictR.contains(row.op());
    check(okR, "regression result-arity-refusal " + row.op(),
        "saw " + verdictR + " want op-naming arity IAE");
  }

  static void positiveEmit(Row row) {
    String verdict = tryEmit(emitterOf(row), row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void negativeShapes(Row row) {
    Primops.Emitter e = emitterOf(row);
    // Oversized arg slots refuse.
    String over = tryEmit(e, row.args() + 2, row.results());
    check(over.startsWith("IAE:") && over.contains(row.op()),
        "negative oversized-args " + row.op(), "saw " + over);
    // Oversized result slots refuse.
    String overR = tryEmit(e, row.args(), row.results() + 2);
    check(overR.startsWith("IAE:") && overR.contains(row.op()),
        "negative oversized-results " + row.op(), "saw " + overR);
    // Fully empty slot arrays refuse.
    String empty = tryEmit(e, 0, 0);
    check(empty.startsWith("IAE:") && empty.contains(row.op()),
        "negative empty-slots " + row.op(), "saw " + empty);
  }

  // ---- RTS fixtures (mirror CompactGraphCheck shapes, probe-local) ----

  static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  static Object freshRegion() {
    return CompactRegionOps.newRegion(0);
  }

  static final Info LEAF =
      Info.constructor("W186.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  static final Info PAIR = Info.constructor("W186.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  static final Info NODE = Info.constructor(
      "W186.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  static final Info LEGACY = Info.constructor("W186.Opaque", 1, new byte[] {Abi.REP_REF});
  static final Info WEIRD = Info.constructor(
      "W186.Weird", 1, new byte[] {(byte) 99}, new String[] {"word8"});
  static final Info WIDE = Info.constructor("W186.Wide", 1,
      new byte[] {Abi.REP_INT, Abi.REP_INT}, new String[] {"int", "int"});

  static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  static final class NeverEntered extends ghcjvm.rts.Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("W186CompactRegionProbe: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("W186CompactRegionProbe: thunk info read");
    }
  }

  static Thunk thunk() {
    return new Thunk(
        Info.thunk(new NeverEntered(), 0, "W186.suspended"),
        new long[0], new Object[0]);
  }

  static void expectFault(String name, int status, Fiber f, String needle) {
    check(status == Abi.FAULT, name + " status", "status=" + status);
    check(f.faultMessage() != null && f.faultMessage().contains(needle),
        name + " names " + needle, String.valueOf(f.faultMessage()));
    check(f.r[0] == null, name + " roots nothing", String.valueOf(f.r[0]));
  }

  // ---- RTS regression: malformed carriers and headers fail closed ----

  static void regressionNonCarrier() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, new Object(), leaf(1), CompactGraphOps.FLAG_SHARING);
    expectFault("regression non-carrier region", status, f, "non-CompactRegion");
  }

  static void regressionUnknownLaneStatic() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Con weird = Con.make(WEIRD, new long[] {7}, new Object[0]);
    weird.markGuestStatic();
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, region, weird, CompactGraphOps.FLAG_SHARING);
    // The pinned closureSize# rule refuses unknown lanes; elision must not
    // admit the malformed header first.
    expectFault("regression unknown-lane static", status, f, "unknown lane");
  }

  static void regressionHeaderStorageMismatchStatic() {
    Object region = freshRegion();
    CompactGraphStorage storage = new CompactGraphStorage(region);
    // W1 storage under a two-word header: malformed compact header.
    Con narrow = Con.make(WIDE, new long[] {7}, new Object[0]);
    narrow.markGuestStatic();
    long before = storage.usedWords();
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, region, narrow, CompactGraphOps.FLAG_SHARING);
    expectFault("regression header-storage mismatch static", status, f,
        "disagrees with storage");
    check(storage.usedWords() == before, "regression mismatch no charge",
        "used=" + storage.usedWords());
  }

  // ---- RTS positive: valid allocation, copy, cycles, and elision ----

  static void positiveRegionChain() {
    Object region = freshRegion();
    check(CompactRegionOps.size(region) == 4096L, "positive new0 size",
        String.valueOf(CompactRegionOps.size(region)));
    CompactRegionOps.resize(region, 0);
    check(CompactRegionOps.size(region) == 8192L, "positive resize0 grows",
        String.valueOf(CompactRegionOps.size(region)));
    check(CompactRegionOps.size(CompactRegionOps.newRegion(-1L)) == 4096L,
        "positive unsigned wrap", "");
    Object other = freshRegion();
    check(CompactRegionOps.size(other) == 4096L, "positive regions independent",
        String.valueOf(CompactRegionOps.size(other)));
  }

  static void positiveSharingCopy() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Con shared = leaf(11);
    Con root = pair(pair(shared, leaf(1)), pair(shared, leaf(2)));
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check(status == Abi.RETURN, "positive sharing copy status", "status=" + status);
    Con copy = (Con) f.r[0];
    check(copy != root, "positive sharing copy fresh", "");
    check(CompactGraphOps.regionOf(copy) == region, "positive copy owned", "");
    check(CompactGraphOps.regionOf(root) == null, "positive original unowned", "");
    Con.R2 top = (Con.R2) copy;
    Con.R2 left = (Con.R2) top.r0;
    Con.R2 right = (Con.R2) top.r1;
    check(left.r0 == right.r0, "positive sharing identity", "");
  }

  static void positiveSharingCycle() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, a, CompactGraphOps.FLAG_SHARING);
    check(status == Abi.RETURN, "positive sharing cycle status", "status=" + status);
    Con.R1 copyA = (Con.R1) f.r[0];
    Object edgeA = Thunk.derefLinkHolder(copyA.r0);
    check(edgeA != a && edgeA != b, "positive cycle edge fresh", "");
    Con.R1 copyB = (Con.R1) edgeA;
    check(Thunk.derefLinkHolder(copyB.r0) == copyA, "positive cycle round trip", "");
    check(CompactGraphOps.regionOf(copyA) == region
        && CompactGraphOps.regionOf(copyB) == region,
        "positive cycle both owned", "");
  }

  static void positiveStaticElision() {
    Object region = freshRegion();
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Con scalar = leaf(7);
    scalar.markGuestStatic();
    long before = storage.usedWords();
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, region, scalar, CompactGraphOps.FLAG_SHARING);
    check(status == Abi.RETURN, "positive static elision status", "status=" + status);
    check(f.r[0] == scalar, "positive static elided identical", "");
    check(CompactGraphOps.regionOf(scalar) == null, "positive static unowned", "");
    check(storage.usedWords() == before, "positive elision no charge",
        "used=" + storage.usedWords());
  }

  static void positivePayloadCarried() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Info box = Info.constructor("W186.PayloadBox", 1,
        new byte[] {Abi.REP_REF}, new String[] {"addr"});
    Object payload = "opaque-payload";
    Con value = Con.make(box, new long[0], new Object[] {payload});
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, region, value, CompactGraphOps.FLAG_SHARING);
    check(status == Abi.RETURN, "positive payload status", "status=" + status);
    check(((Con.R1) f.r[0]).r0 == payload, "positive payload carried as-is", "");
  }

  // ---- RTS negative: corrupt roots, flags, and schedules fail closed ----

  static void negativeBadRootsAndFlags() {
    Object region = freshRegion();
    new CompactGraphStorage(region);
    Fiber f = fiber();
    expectFault("negative unknown flags",
        CompactGraphOps.copyInto(f, region, leaf(1), 2), f, "flag");
    Fiber g = fiber();
    expectFault("negative null region",
        CompactGraphOps.copyInto(g, null, leaf(1), CompactGraphOps.FLAG_SHARING),
        g, "null region");
    Fiber h = fiber();
    expectFault("negative null root",
        CompactGraphOps.copyInto(h, region, null, CompactGraphOps.FLAG_SHARING),
        h, "null");
    Fiber i = fiber();
    expectFault("negative thunk root",
        CompactGraphOps.copyInto(i, region, thunk(), CompactGraphOps.FLAG_SHARING),
        i, "thunk");
    Con legacy = Con.make(LEGACY, new long[0], new Object[] {leaf(1)});
    Fiber j = fiber();
    expectFault("negative legacy root",
        CompactGraphOps.copyInto(j, region, legacy, CompactGraphOps.FLAG_SHARING),
        j, "closureSize#");
    Fiber k = fiber();
    expectFault("negative unattached region",
        CompactGraphOps.copyInto(k, freshRegion(), leaf(1), CompactGraphOps.FLAG_SHARING),
        k, "no CompactGraphStorage");
  }

  static void negativeDivergeBounded() {
    Object region = freshRegion();
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber f = fiber();
    f.r[0] = a;
    int status = CompactGraphOps.copyInto(f, region, a, 0);
    expectFault("negative no-sharing cycle diverges", status, f, "cycle");
    check(f.faultMessage() != null && !f.faultMessage().contains("<<loop>>"),
        "negative diverge no loop value", String.valueOf(f.faultMessage()));
    check(storage.usedWords() == 0, "negative diverge words rolled back",
        "used=" + storage.usedWords());
    check(storage.memberCount() == 0, "negative diverge members rolled back",
        "members=" + storage.memberCount());
  }

  static void negativeDirectAllocation() {
    try {
      CompactRegionOps.newRegion(-104L);
      check(false, "negative direct zero-block", "accepted -104");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null && expected.getMessage().contains("zero-block"),
          "negative direct zero-block", String.valueOf(expected.getMessage()));
    }
    try {
      CompactRegionOps.size(new Object());
      check(false, "negative direct foreign carrier", "accepted foreign carrier");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null && expected.getMessage().contains("non-CompactRegion"),
          "negative direct foreign carrier", String.valueOf(expected.getMessage()));
    }
    boolean sizeKnown = HeapClosureOps.constructorSizeWords(LEAF) == 2;
    check(sizeKnown, "negative size rule intact", "");
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeShapes(row);
    }
    regressionNonCarrier();
    regressionUnknownLaneStatic();
    regressionHeaderStorageMismatchStatic();
    positiveRegionChain();
    positiveSharingCopy();
    positiveSharingCycle();
    positiveStaticElision();
    positivePayloadCarried();
    negativeBadRootsAndFlags();
    negativeDivergeBounded();
    negativeDirectAllocation();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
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


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    # Nix-store fallback (same layout the repo pins via nix develop).
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build rts+compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    for mod in ("rts", "compiler"):
        proc = subprocess.run(
            ["python3", "scripts/jvm_module_build_fast.py", mod],
            cwd=ROOT, env=env, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=600, check=False)
        if proc.returncode != 0:
            raise AssertionError(
                "jvm_module_build_fast.py %s rc=%d stderr=%s"
                % (mod, proc.returncode,
                   proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w186-compact-region-"))
    (tmp / "W186CompactRegionProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    java = _java()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W186CompactRegionProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W186CompactRegionProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler/rts check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "rts-test", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


class CompactRegionFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every plain compact emitter row is arity-guarded; headers are gated."""
        family = COMPACT_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", family,
                      "missing refuseArity in CompactRegionFamily")
        self.assertIn("checked(String op", family,
                      "missing checked helper in CompactRegionFamily")
        for op, (want_args, want_results) in COMPACT_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args,
                                                want_results)
            self.assertIn(needle, family, "unguarded row: " + op)
        graph = GRAPH_OPS.read_text(encoding="utf-8")
        # Malformed region handles refuse with a named carrier fault.
        self.assertIn("faultNotCarrier", graph,
                      "missing non-carrier refusal in CompactGraphOps")
        self.assertIn("non-CompactRegion carrier", graph,
                      "missing carrier diagnostic in CompactGraphOps")
        # Malformed static headers fall through to the pinned refusals.
        self.assertIn("storageAgrees", graph,
                      "missing header/storage agreement gate in CompactGraphOps")
        self.assertIn("lanesKnown", graph,
                      "missing lane-validity gate in CompactGraphOps")
        self.assertIn("HeapClosureOps.constructorSizeWords", graph,
                      "static rule must reuse the pinned closureSize# rule")
        region = REGION_OPS.read_text(encoding="utf-8")
        self.assertIn("requireRegion", region,
                      "missing carrier choke point in CompactRegionOps")


class CompactRegionRegression(unittest.TestCase):
    def test_malformed_slots_headers_and_carriers_refuse(self) -> None:
        """Regression: truncated slots, bogus carriers, and malformed
        static headers fail closed with named diagnostics."""
        out = _harness_out()
        for op, _, _ in HARNESS_ROWS:
            self.assertIn("ok w186-compact-region: regression arity-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
            self.assertIn(
                "ok w186-compact-region: regression result-arity-refusal %s"
                % op, out,
                "regression result leg failed for " + op + ":\n"
                + out[-3000:])
        for leg in ("regression non-carrier region status",
                    "regression non-carrier region names non-CompactRegion",
                    "regression unknown-lane static status",
                    "regression unknown-lane static names unknown lane",
                    "regression header-storage mismatch static status",
                    "regression header-storage mismatch static names "
                    "disagrees with storage",
                    "regression mismatch no charge"):
            self.assertIn("ok w186-compact-region: " + leg, out,
                          "regression leg missing: " + leg)
        self.assertIn("ALL OK", out)


class CompactRegionPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid allocation, copy,
        cycle, and elision programs run exactly."""
        out = _harness_out()
        for op, _, _ in HARNESS_ROWS:
            self.assertIn("ok w186-compact-region: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive new0 size",
                    "positive resize0 grows",
                    "positive unsigned wrap",
                    "positive regions independent",
                    "positive sharing copy status",
                    "positive sharing copy fresh",
                    "positive copy owned",
                    "positive original unowned",
                    "positive sharing identity",
                    "positive sharing cycle status",
                    "positive cycle edge fresh",
                    "positive cycle round trip",
                    "positive cycle both owned",
                    "positive static elision status",
                    "positive static elided identical",
                    "positive static unowned",
                    "positive elision no charge",
                    "positive payload status",
                    "positive payload carried as-is"):
            self.assertIn("ok w186-compact-region: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo compact family/graph legs for the touched rows stay green.
        family = _run_check("ghcjvm.compiler.CompactRegionFamilyCheck")
        self.assertIn("ok CompactRegionFamilyCheck", family)
        graph = _run_check("ghcjvm.rts.CompactGraphCheck")
        self.assertIn("checks passed", graph)


class CompactRegionNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): oversized/empty slots, corrupt roots, bad flags,
        and unbounded schedules refuse fail-closed."""
        out = _harness_out()
        for op, _, _ in HARNESS_ROWS:
            for leg in ("negative oversized-args %s",
                        "negative oversized-results %s",
                        "negative empty-slots %s"):
                self.assertIn("ok w186-compact-region: " + leg % op, out,
                              "negative leg missing: " + leg % op)
        for leg in ("negative unknown flags status",
                    "negative null region status",
                    "negative null root status",
                    "negative null root names null",
                    "negative thunk root status",
                    "negative legacy root status",
                    "negative unattached region status",
                    "negative no-sharing cycle diverges status",
                    "negative no-sharing cycle diverges names cycle",
                    "negative diverge no loop value",
                    "negative diverge words rolled back",
                    "negative diverge members rolled back",
                    "negative direct zero-block",
                    "negative direct foreign carrier",
                    "negative size rule intact"):
            self.assertIn("ok w186-compact-region: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()


