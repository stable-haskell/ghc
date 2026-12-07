# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel array-bounds slice (w183-05).

``ArrayFamily`` served all 32 array emitters (``copyArray#``,
``copyMutableArray#``, ``cloneArray#``, ``cloneMutableArray#``,
``casArray#`` and their small twins, plus new/read/write/freeze/thaw/
index/size/shrink) with raw slot indexing and no arity guard, while its
siblings (``ByteArrayFamily``, ``MutVarFamily``) fail malformed slot arrays
closed with an ``IllegalArgumentException`` naming the op. A malformed call
(e.g. ``copyArray#`` with 4 arg slots instead of 5) therefore surfaced as
the JVM's own ``ArrayIndexOutOfBoundsException`` with no op attribution.
The fix wraps every ``ArrayFamily`` row in a ``checked()`` guard backed by
one outlined cold ``refuseArity`` builder (``.concat(...)`` assembly, zero
``invokedynamic`` in hot paths or checked helpers); valid arities emit
byte-identical bodies (the ``PerfCompilerTailFamsB3Check`` shape pins and
``ArraySizeCheck``/``ArrayViewCheck`` emit/run legs stay green).

* Regression: the exact failing-first reproducer — truncated slot arrays
  for each of the 15 copy/clone/cas/compare/set rows now refuse with
  ``IllegalArgumentException`` naming the op and the arity (before the fix
  the 10 array rows threw ``ArrayIndexOutOfBoundsException``).
* Positive (+): valid slot shapes emit without refusal, and valid edge
  programs run exactly — full copies land, zero-length copies/compares/
  sets at end-exact offsets are silent no-ops, same-array overlaps keep
  memmove semantics, ``cloneSlice`` at end-exact offset yields the empty
  array, ``casArray#`` returns the witnessed old value, and
  ``compareByteArrays#`` orders bytes unsigned.
* Negative (-): corrupt schedules refuse fail-closed — negative/past-end
  offsets and counts on every copy/clone/cas/compare/set path, plus
  out-of-range ``casArray#`` indices.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ArrayFamily.java")
BYTEARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "ByteArrayFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
ARRAY_ROWS = {
    "newArray#": (2, 1),
    "writeArray#": (3, 0),
    "readArray#": (2, 1),
    "newSmallArray#": (2, 1),
    "writeSmallArray#": (3, 0),
    "readSmallArray#": (2, 1),
    "unsafeFreezeArray#": (1, 1),
    "unsafeFreezeSmallArray#": (1, 1),
    "freezeArray#": (3, 1),
    "freezeSmallArray#": (3, 1),
    "copyMutableArray#": (5, 0),
    "copySmallMutableArray#": (5, 0),
    "copyArray#": (5, 0),
    "copySmallArray#": (5, 0),
    "cloneMutableArray#": (3, 1),
    "cloneSmallMutableArray#": (3, 1),
    "cloneArray#": (3, 1),
    "cloneSmallArray#": (3, 1),
    "thawArray#": (3, 1),
    "thawSmallArray#": (3, 1),
    "unsafeThawArray#": (1, 1),
    "unsafeThawSmallArray#": (1, 1),
    "casArray#": (4, 2),
    "casSmallArray#": (4, 2),
    "indexArray#": (2, 1),
    "indexSmallArray#": (2, 1),
    "sizeofArray#": (1, 1),
    "sizeofMutableArray#": (1, 1),
    "sizeofSmallArray#": (1, 1),
    "sizeofSmallMutableArray#": (1, 1),
    "getSizeofSmallMutableArray#": (1, 1),
    "shrinkSmallMutableArray#": (2, 0),
}

BYTEARRAY_ROWS = {
    "compareByteArrays#": (5, 1),
    "copyByteArray#": (5, 0),
    "copyMutableByteArray#": (5, 0),
    "copyMutableByteArrayNonOverlapping#": (5, 0),
    "setByteArray#": (4, 0),
}

HARNESS_ROWS = (
    ("copyArray#", True, 5, 0),
    ("copySmallArray#", True, 5, 0),
    ("copyMutableArray#", True, 5, 0),
    ("copySmallMutableArray#", True, 5, 0),
    ("cloneArray#", True, 3, 1),
    ("cloneSmallArray#", True, 3, 1),
    ("cloneMutableArray#", True, 3, 1),
    ("cloneSmallMutableArray#", True, 3, 1),
    ("casArray#", True, 4, 2),
    ("casSmallArray#", True, 4, 2),
    ("compareByteArrays#", False, 5, 1),
    ("copyByteArray#", False, 5, 0),
    ("copyMutableByteArray#", False, 5, 0),
    ("copyMutableByteArrayNonOverlapping#", False, 5, 0),
    ("setByteArray#", False, 4, 0),
)

HARNESS_JAVA = r"""
import ghcjvm.compiler.ArrayFamily;
import ghcjvm.compiler.ByteArrayFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.HsArray;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W183ArrayBoundsProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w183-array-bounds: " + name);
    } else {
      System.out.println("FAIL w183-array-bounds: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, boolean array, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("copyArray#", true, 5, 0),
      new Row("copySmallArray#", true, 5, 0),
      new Row("copyMutableArray#", true, 5, 0),
      new Row("copySmallMutableArray#", true, 5, 0),
      new Row("cloneArray#", true, 3, 1),
      new Row("cloneSmallArray#", true, 3, 1),
      new Row("cloneMutableArray#", true, 3, 1),
      new Row("cloneSmallMutableArray#", true, 3, 1),
      new Row("casArray#", true, 4, 2),
      new Row("casSmallArray#", true, 4, 2),
      new Row("compareByteArrays#", false, 5, 1),
      new Row("copyByteArray#", false, 5, 0),
      new Row("copyMutableByteArray#", false, 5, 0),
      new Row("copyMutableByteArrayNonOverlapping#", false, 5, 0),
      new Row("setByteArray#", false, 4, 0));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = row.array()
        ? new ArrayFamily().emitters().get(row.op())
        : new ByteArrayFamily().emitters().get(row.op());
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

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    int useArgs = row.args() > 0 ? row.args() - 1 : 1;
    int useResults = row.results() > 0 ? row.results() - 1 : 0;
    final int fa = useArgs;
    final int fr = useResults;
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w183.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(fa), slots(fr));
            cb.return_();
          }));
      verdict = "no-throw";
    } catch (IllegalArgumentException expected) {
      verdict = "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    boolean ok = verdict.startsWith("IAE:") && verdict.contains("arity")
        && (row.array() ? verdict.contains(row.op()) : true);
    check(ok, "regression arity-refusal " + row.op(),
        "saw " + verdict + " want op-naming arity IAE");
  }

  static void positiveEmit(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdict;
    try {
      ClassDesc cd = ClassDesc.of("w183.StubOk");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(row.args()), slots(row.results()));
            cb.return_();
          }));
      verdict = "emitted";
    } catch (Throwable t) {
      verdict = t.getClass().getName() + ":" + t.getMessage();
    }
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void expectRefused(Runnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | ArithmeticException
        | IllegalArgumentException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    HsArray src = HsArray.newFilled(4, "s");
    HsArray dst = HsArray.newFilled(4, "d");
    src.copyTo(dst, 0, 0, 4);
    check("s".equals(dst.read(3)), "positive copyArray full lands",
        String.valueOf(dst.read(3)));
    src.copyTo(dst, 4, 4, 0);
    check(true, "positive copy zero-len end-exact", "");
    HsArray m = HsArray.newFilled(5, null);
    for (int i = 0; i < 5; i++) {
      m.write(i, "v" + i);
    }
    m.copyTo(m, 0, 1, 4);
    check("v0".equals(m.read(1)) && "v3".equals(m.read(4)),
        "positive copyMutable overlap memmove", m.read(1) + "/" + m.read(4));
    HsArray c0 = src.cloneSlice(4, 0);
    check(c0.length() == 0, "positive clone zero-len end-exact", "len=" + c0.length());
    Object prev = src.compareAndExchange(0, "s", "n");
    check("s".equals(prev), "positive cas witness is old", String.valueOf(prev));
    ByteArray a = ByteArrayOps.newByteArray(8);
    ByteArray b = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(a, 0, 8, 0xAB);
    check(ByteArrayOps.compare(a, 0, a, 0, 8) == 0, "positive compare self equal", "");
    check(ByteArrayOps.compare(a, 0, b, 0, 8) != 0, "positive compare differs", "");
    check(ByteArrayOps.compare(a, 8, a, 8, 0) == 0,
        "positive compare zero-len end-exact", "");
    check(ByteArrayOps.compare(a, 0, b, 0, 8) > 0,
        "positive compare unsigned order", "");
    ByteArrayOps.copy(a, 8, b, 8, 0);
    check(true, "positive copy zero-len end-exact", "");
    ByteArrayOps.set(a, 8, 0, 7);
    check(true, "positive set zero-len end-exact", "");
    expectRefused(() -> src.copyTo(dst, 5, 0, 0),
        "negative copy src past-end zero-len");
    expectRefused(() -> src.copyTo(dst, 0, 5, 0),
        "negative copy dst past-end zero-len");
    expectRefused(() -> src.copyTo(dst, -1, 0, 0),
        "negative copy src negative zero-len");
    expectRefused(() -> src.copyTo(dst, 0, 0, -1), "negative copy negative count");
    expectRefused(() -> src.copyTo(dst, 3, 0, 2), "negative copy overrun");
    expectRefused(() -> src.cloneSlice(5, 0), "negative clone past-end");
    expectRefused(() -> src.cloneSlice(0, -1), "negative clone negative count");
    expectRefused(() -> src.compareAndExchange(4, "s", "x"), "negative cas past-end");
    expectRefused(() -> src.compareAndExchange(-1, "s", "x"), "negative cas negative");
    expectRefused(() -> ByteArrayOps.compare(a, 9, a, 0, 0),
        "negative compare past-end zero-len");
    expectRefused(() -> ByteArrayOps.compare(a, 0, a, 0, -1),
        "negative compare negative count");
    expectRefused(() -> ByteArrayOps.copy(a, 9, b, 0, 0),
        "negative copy past-end zero-len");
    expectRefused(() -> ByteArrayOps.copy(a, 0, b, 0, -1),
        "negative copy negative count");
    expectRefused(() -> ByteArrayOps.set(a, 9, 0, 7), "negative set past-end zero-len");
    expectRefused(() -> ByteArrayOps.set(a, 7, 2, 7), "negative set overrun");
    expectRefused(() -> ByteArrayOps.set(a, 0, -1, 7), "negative set negative len");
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
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w183-array-bounds-"))
    (tmp / "W183ArrayBoundsProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W183ArrayBoundsProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W183ArrayBoundsProbe"],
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
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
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


class ArrayBoundsFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every array row is arity-guarded; the cold builder stays outlined."""
        family = ARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", family)
        self.assertIn("checked(String op", family)
        for op, (want_args, want_results) in ARRAY_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, family, "unguarded row: " + op)
        # Cold builder keeps string assembly out of hot paths/checked
        # helpers: .concat chains, never + inside the refusal builder.
        m = re.search(r"private static IllegalArgumentException refuseArity"
                      r"\(.*?\{.*?\n  \}", family, re.DOTALL)
        self.assertIsNotNone(m, "refuseArity builder missing")
        self.assertNotIn(" + ", m.group(0).split("return ")[1])
        # The bytearray sibling keeps its own guards (parity pin).
        sib = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        for op in BYTEARRAY_ROWS:
            self.assertIn('"%s"' % op, sib, "sibling lost row: " + op)
        self.assertIn("refuseArity", sib)


class ArrayBoundsRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated slots fail closed naming the op and arity."""
        out = _harness_out()
        for op, _, _, _ in HARNESS_ROWS:
            self.assertIn("ok w183-array-bounds: regression arity-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class ArrayBoundsPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op, _, _, _ in HARNESS_ROWS:
            self.assertIn("ok w183-array-bounds: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive copyArray full lands",
                    "positive copy zero-len end-exact",
                    "positive copyMutable overlap memmove",
                    "positive clone zero-len end-exact",
                    "positive cas witness is old",
                    "positive compare self equal",
                    "positive compare differs",
                    "positive compare zero-len end-exact",
                    "positive compare unsigned order",
                    "positive set zero-len end-exact"):
            self.assertIn("ok w183-array-bounds: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run legs for the touched rows stay green.
        size = _run_check("ghcjvm.compiler.ArraySizeCheck")
        self.assertIn("PASS cases=316", size)
        view = _run_check("ghcjvm.compiler.ArrayViewCheck")
        self.assertIn("PASS cases=32", view)


class ArrayBoundsNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): negative/past-end/overrun schedules refuse."""
        out = _harness_out()
        for leg in ("negative copy src past-end zero-len",
                    "negative copy dst past-end zero-len",
                    "negative copy src negative zero-len",
                    "negative copy negative count",
                    "negative copy overrun",
                    "negative clone past-end",
                    "negative clone negative count",
                    "negative cas past-end",
                    "negative cas negative",
                    "negative compare past-end zero-len",
                    "negative compare negative count",
                    "negative copy past-end zero-len",
                    "negative copy negative count",
                    "negative set past-end zero-len",
                    "negative set overrun",
                    "negative set negative len"):
            self.assertIn("ok w183-array-bounds: " + leg, out,
                          "negative leg missing: " + leg)


if __name__ == "__main__":
    unittest.main()
