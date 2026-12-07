# SPDX-License-Identifier: Apache-2.0
"""Pixel W194 SIMD vector-emitter edge-case triad.

Hardens the four vector compiler primop families (``VecArithFamily``,
``VecByteArrayFamily``, ``VecIntegralFamily``, ``VecOffAddrFamily``):
every plain emitter now fails closed on a null builder/slot array, an
off-arity slot array, a negative/oversized lane width, and an
out-of-range u2 slot value.

Pre-fix defects (one per subject, all in the owned guard paths):

* ``VecArithFamily`` had no guard at all: binary/unary emitters indexed
  the slot arrays raw, so a null array escaped as
  ``NullPointerException``, a short array as the JVM's own
  ``ArrayIndexOutOfBoundsException``, a long array was silently
  admitted, and a negative slot value was silently emitted. A corrupt
  kind index escaped as the raw table refusal.
* ``VecByteArrayFamily`` / ``VecIntegralFamily`` / ``VecOffAddrFamily``
  guarded arity only: null arrays still escaped as the raw
  ``NullPointerException``, negative slot values were silently emitted,
  and the pinned shape tables carried no lane-width contract.

Fix (owned paths only): a ``checked`` wrapper on every emitter row
(null gate ahead of the arity gate, slot-value gate behind it;
precedence: null, arity, slots, emit), a ``checkLanes`` build-time gate
refusing non-positive or past-64 widths (the pinned ``ALL_VECTOR_TYPES``
maximum tier), and ``checkKind`` for the arith kind table. The three
shape families keep their byte-identical off-arity messages (pinned by
``PerfCodegenSimdVecB3Check`` fragment legs); the arith family keeps the
JVM's own bounds refusal for SHORT arrays (pinned by
``PerfVecSimdB3Check#arityLegs`` and ``PerfCompilerVecFloatB3Check``)
while LONG arrays gain the attributed refusal. Valid arities with
in-bounds slots emit byte-identical bodies. Runtime lane VALUE checks
stay in the RTS (``VecArithOps`` / ``VecByteArrayOps`` /
``VecIntegralOps`` / ``VecOffAddrOps`` span/kind/divisor edges).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null escapes raw, long shapes get silently emitted,
  negative slots get silently emitted, bad widths are accepted) while
  the fixed tree is green. Kept guards (shape-family arity, arith short
  refusal) stay green on the replays.
* positive (+): every registered emitter (522 rows: 114 arith + 180
  bytearray + 48 integral + 180 offaddr) emits its valid shape, the
  emitted class verifies clean, and the single emitted call targets the
  audited RTS owner beside exactly one kind getstatic; lane-width and
  kind boundaries accept 1/64 and kinds 0/29.
* negative (-): off-arity shapes, null builder/slots, negative slots,
  past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``),
  and non-positive/oversized lane widths (``-1``, ``0``, ``65``) plus
  out-of-range kinds (``-1``, ``30``) all refuse deterministically with
  the attributed text and no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-crypto`` flag for any future leg that links CAS/OpenSSL
(``sys.platform.startswith('linux')``), and classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline``
on both platforms.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARITH_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "VecArithFamily.java"
BYTEARRAY_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "VecByteArrayFamily.java"
INTEGRAL_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "VecIntegralFamily.java"
OFFADDR_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "VecOffAddrFamily.java"

PROBE_MAIN = "ghcjvm.compiler.W194SimdVecProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W194SimdVecProbe {
  private W194SimdVecProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private record Fam(String id, Map<String, Primops.Emitter> emitters, String rtsOwner) {}

  private static final List<Fam> FAMS = List.of(
      new Fam("arith", new VecArithFamily().emitters(), "ghcjvm/rts/VecArithOps"),
      new Fam("bytearray", new VecByteArrayFamily().emitters(), "ghcjvm/rts/VecByteArrayOps"),
      new Fam("integral", new VecIntegralFamily().emitters(), "ghcjvm/rts/VecIntegralOps"),
      new Fam("offaddr", new VecOffAddrFamily().emitters(), "ghcjvm/rts/VecOffAddrOps"));

  /** Want-arity derivation from the concrete op name (mirrors the driver). */
  private static int wantArgs(String fam, String op) {
    return switch (fam) {
      case "arith" -> op.startsWith("negate") ? 1 : 2;
      case "bytearray", "offaddr" -> op.startsWith("write") ? 3 : 2;
      default -> 2;
    };
  }

  private static int wantResults(String fam, String op) {
    return switch (fam) {
      case "bytearray", "offaddr" -> op.startsWith("write") ? 0 : 1;
      default -> 1;
    };
  }

  private record TypeSlots(MethodTypeDesc type, int[] args, int[] results, boolean isVoid) {}

  /** Canonical valid shape: small in-bounds slots with a matching descriptor. */
  private static TypeSlots validSlots(String fam, String op) {
    int wa = wantArgs(fam, op);
    int wr = wantResults(fam, op);
    if (fam.equals("arith") || fam.equals("integral")) {
      if (wa == 1) {
        return new TypeSlots(
            MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
            new int[] {0}, new int[] {1}, false);
      }
      return new TypeSlots(
          MethodTypeDesc.of(ConstantDescs.CD_Object,
              ConstantDescs.CD_Object, ConstantDescs.CD_Object),
          new int[] {0, 1}, new int[] {2}, false);
    }
    if (wa == 3) {
      return new TypeSlots(
          MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
              ConstantDescs.CD_long, ConstantDescs.CD_Object),
          new int[] {0, 1, 3}, new int[0], true);
    }
    return new TypeSlots(
        MethodTypeDesc.of(ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        new int[] {0, 1}, new int[] {3}, false);
  }

  /** Adverse shapes: short and long miss the want-arity in each lane. */
  private static List<int[]> arityShapes(String fam, int wa, int wr) {
    if (fam.equals("arith")) {
      if (wa == 1) {
        return List.of(new int[] {0, 1}, new int[] {1, 2}, new int[] {2, 1});
      }
      return List.of(new int[] {1, 1}, new int[] {0, 1}, new int[] {3, 1}, new int[] {2, 2});
    }
    if (wa == 3) {
      return List.of(new int[] {0, 0}, new int[] {2, 0}, new int[] {1, 0},
          new int[] {4, 0}, new int[] {3, 1});
    }
    return List.of(new int[] {0, 0}, new int[] {1, 1}, new int[] {2, 0},
        new int[] {2, 2}, new int[] {3, 1});
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w194.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, a, r);
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryDirect(
      Primops.Emitter e, CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryLanes(String fam, int lanes) {
    try {
      switch (fam) {
        case "bytearray" -> VecByteArrayFamily.checkLanes("probe", lanes);
        case "integral" -> VecIntegralFamily.checkLanes("probe", lanes);
        case "offaddr" -> VecOffAddrFamily.checkLanes("probe", lanes);
        default -> throw new AssertionError("unknown family " + fam);
      }
      return "accepted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryKind(int kind) {
    try {
      VecArithFamily.checkKind("probe", kind);
      return "accepted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectRefusal(String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static void expectBounds(String leg, String result) {
    check(leg, result.startsWith("java.lang.ArrayIndexOutOfBoundsException"), result);
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static void validLegs(
      Fam fam, String op, Primops.Emitter e, TypeSlots ts, String stem) {
    byte[] bytes;
    try {
      bytes = ClassFile.of().build(ClassDesc.of("w194.Valid"), clb ->
          clb.withMethodBody("run" + op.replace("#", "").replace("X", "x"),
              ts.type(), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                e.emit(cb, ts.args(), ts.results());
                if (ts.isVoid()) {
                  cb.return_();
                } else {
                  cb.aload(ts.results()[0]);
                  cb.areturn();
                }
              }));
    } catch (Throwable t) {
      check(stem + "-valid", false, "threw " + t);
      check(stem + "-verify", false, "no bytes");
      check(stem + "-target", false, "no bytes");
      return;
    }
    check(stem + "-valid", true, "emitted");
    var errors = ClassFile.of().verify(bytes);
    check(stem + "-verify", errors.isEmpty(), "verify: " + errors);
    try {
      List<InvokeInstruction> invokes = new ArrayList<>();
      List<FieldInstruction> statics = new ArrayList<>();
      ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .forEach(el -> {
            if (el instanceof InvokeInstruction i) {
              invokes.add(i);
            } else if (el instanceof FieldInstruction f
                && f.opcode() == Opcode.GETSTATIC) {
              statics.add(f);
            }
          });
      boolean oneCall = invokes.size() == 1
          && invokes.get(0).opcode() == Opcode.INVOKESTATIC
          && invokes.get(0).method().owner().asInternalName().equals(fam.rtsOwner());
      check(stem + "-target", oneCall && statics.size() == 1,
          "invokes=" + invokes.size() + " getstatics=" + statics.size());
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
    }
  }

  private static void arityLegs(
      Fam fam, String op, Primops.Emitter e, int wa, int wr, String stem) {
    for (int[] shape : arityShapes(fam.id(), wa, wr)) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 100 + i;
      }
      String leg = stem + "-arity-" + shape[0] + "x" + shape[1];
      if (fam.id().equals("arith") && shape[0] <= wa && shape[1] <= wr) {
        expectBounds(stem + "-pinnedshort-" + shape[0] + "x" + shape[1],
            tryBuild(e, a, r));
      } else {
        // The shape families keep their byte-identical unattributed
        // off-arity message (retained-check fragment pin); only the arith
        // refusal names its op.
        String mark = fam.id().equals("arith") ? op : "emitter physical slot arity";
        expectRefusal(leg, tryBuild(e, a, r), mark, "physical slot arity");
      }
    }
  }

  private static void nullLegs(
      Fam fam, String op, Primops.Emitter e, TypeSlots ts, String stem) {
    expectRefusal(stem + "-null-cb",
        tryDirect(e, null, ts.args(), ts.results()), op, "physical slot arity");
    expectRefusal(stem + "-null-a",
        tryDirect(e, null, null, ts.results()), op, "physical slot arity");
    expectRefusal(stem + "-null-r",
        tryDirect(e, null, ts.args(), null), op, "physical slot arity");
    expectRefusal(stem + "-nullreal-a",
        tryBuild(e, null, ts.results()), op, "physical slot arity");
    expectRefusal(stem + "-nullreal-r",
        tryBuild(e, ts.args(), null), op, "physical slot arity");
  }

  private static void slotLegs(
      Fam fam, String op, Primops.Emitter e, TypeSlots ts, String stem) {
    int[] a = ts.args();
    int[] r = ts.results();
    expectRefusal(stem + "-slot-neg0", tryBuild(e, withSlot(a, 0, -1), r),
        op, "slot index out of bounds");
    expectRefusal(stem + "-slot-min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        op, "slot index out of bounds");
    expectRefusal(stem + "-slot-bigN",
        tryBuild(e, withSlot(a, a.length - 1, 65536), r),
        op, "slot index out of bounds");
    expectRefusal(stem + "-slot-maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        op, "slot index out of bounds");
    if (r.length > 0) {
      expectRefusal(stem + "-slot-negR", tryBuild(e, a, withSlot(r, 0, -1)),
          op, "slot index out of bounds");
    }
  }

  private static void opLegs(Fam fam, String op) {
    Primops.Emitter e = fam.emitters().get(op);
    int wa = wantArgs(fam.id(), op);
    int wr = wantResults(fam.id(), op);
    String stem = "w194-" + fam.id() + "-" + op;
    System.out.println("row " + fam.id() + " " + op + " " + wa + " " + wr);
    TypeSlots ts = validSlots(fam.id(), op);
    validLegs(fam, op, e, ts, stem);
    arityLegs(fam, op, e, wa, wr, stem);
    nullLegs(fam, op, e, ts, stem);
    slotLegs(fam, op, e, ts, stem);
  }

  private static void laneLegs() {
    String[] fams = {"bytearray", "integral", "offaddr"};
    int[] bad = {-1, 0, 65, 1000000};
    String[] tags = {"neg", "zero", "big", "huge"};
    int[] good = {1, 64};
    String[] gtags = {"min", "max"};
    for (String fam : fams) {
      for (int i = 0; i < bad.length; i++) {
        expectRefusal("w194-lane-" + fam + "-" + tags[i],
            tryLanes(fam, bad[i]), "probe", "lane width out of bounds");
      }
      for (int i = 0; i < good.length; i++) {
        String res = tryLanes(fam, good[i]);
        check("w194-lane-" + fam + "-" + gtags[i],
            res.equals("accepted"), "saw " + res);
      }
    }
  }

  private static void kindLegs() {
    int[] bad = {-1, 30, 100};
    String[] tags = {"neg", "past", "huge"};
    int[] good = {0, 29};
    String[] gtags = {"min", "max"};
    for (int i = 0; i < bad.length; i++) {
      expectRefusal("w194-kind-" + tags[i],
          tryKind(bad[i]), "probe", "unknown vector kind");
    }
    for (int i = 0; i < good.length; i++) {
      String res = tryKind(good[i]);
      check("w194-kind-" + gtags[i], res.equals("accepted"), "saw " + res);
    }
  }

  public static void main(String[] args) {
    int rows = 0;
    for (Fam fam : FAMS) {
      List<String> ops = new ArrayList<>(fam.emitters().keySet());
      ops.sort(String::compareTo);
      for (String op : ops) {
        rows++;
        opLegs(fam, op);
      }
    }
    check("w194-rows-registered", rows == 522, "rows=" + rows);
    laneLegs();
    kindLegs();
    if (failures != 0) {
      System.out.println("w194-simdvec-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-simdvec-driver PASS");
  }
}
"""


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links no Haskell, so the flag is unused here, but every
    ``tests/foundation`` harness centralizes it so Linux
    (``sys.platform.startswith('linux')``) legs never drop it.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()

_GREEN_OUT: dict[str, str] = {}


def _green_out() -> str:
    """Rebuild the compiler fast path, compile the probe strict, run it."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    proc = subprocess.run(
        [sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w194-simdvec-"))
    (tmp / "W194SimdVecProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W194SimdVecProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes), PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _GREEN_OUT["out"] = out
    return out


def _overlay_out(source: str, filename: str) -> subprocess.CompletedProcess:
    """Compile one family overlay against built classes; run probe on it."""
    java = _java()
    javac = str(Path(java).parent / "javac")
    env = _env()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    tmp = Path(tempfile.mkdtemp(prefix="w194-simdvec-red-"))
    overlay_src = tmp / filename
    overlay_src.write_text(source, encoding="utf-8")
    overlay_classes = tmp / "overlay"
    overlay_classes.mkdir()
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "-d", str(overlay_classes),
         "-cp", cp, str(overlay_src)],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    driver_classes = _GREEN_OUT.get("classes")
    if driver_classes is None:
        _green_out()
        driver_classes = _GREEN_OUT["classes"]
    full_cp = os.pathsep.join(
        [str(overlay_classes), driver_classes, cp])
    return subprocess.run(
        [java, "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"

FIXED_LONG_ARITY = """\
      if (a.length > wantArgs || r.length > wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
"""

FIXED_LANE_BODY = """\
    if (lanes < 1 || lanes > MAX_LANES) {
      throw refuseLanes(op, lanes);
    }
"""

FIXED_KIND_BODY = """\
    if (kind < 0 || kind >= KIND_SUFFIXES.length) {
      throw refuseKind(op, kind);
    }
"""


def _fix_predicate_arith(source: str) -> bool:
    """True when every arith guard call is present."""
    return (FIXED_NULL_GUARD in source
            and FIXED_LONG_ARITY in source
            and FIXED_SLOT_CALL in source
            and FIXED_KIND_BODY in source
            and "private static IllegalArgumentException refuseSlot("
            in source
            and "MAX_LOCAL" in source)


def _fix_predicate_shape(source: str) -> bool:
    """True when every shape-family guard call is present."""
    return (FIXED_NULL_GUARD in source
            and FIXED_SLOT_CALL in source
            and FIXED_LANE_BODY in source
            and "private static IllegalArgumentException refuseSlot("
            in source
            and "MAX_LOCAL" in source
            and "MAX_LANES" in source
            and "static void checkLanes(String op, int lanes)" in source)


def _pre_fix(source: str, name: str, spans: list[str], pred) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if pred(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_arith(source: str) -> str:
    """VecArith: drop null, long-arity, slot, and kind gates."""
    return _pre_fix(source, "arith",
                    [FIXED_NULL_GUARD, FIXED_LONG_ARITY,
                     FIXED_SLOT_CALL, FIXED_KIND_BODY],
                    _fix_predicate_arith)


def _pre_fix_shape(source: str, name: str) -> str:
    """Shape families: drop null, slot, and lane-width gates (arity kept)."""
    return _pre_fix(source, name,
                    [FIXED_NULL_GUARD, FIXED_SLOT_CALL, FIXED_LANE_BODY],
                    _fix_predicate_shape)


def _rows(out: str) -> list[tuple[str, str, int, int]]:
    """Parse ``row <fam> <op> <wa> <wr>`` discovery lines."""
    rows = []
    for line in out.splitlines():
        parts = line.split(" ")
        if len(parts) == 5 and parts[0] == "row":
            rows.append((parts[1], parts[2], int(parts[3]), int(parts[4])))
    return rows


def _arity_shapes(fam: str, wa: int, wr: int) -> list[tuple[int, int]]:
    """Adverse shapes; mirrors the probe's ``arityShapes`` exactly."""
    if fam == "arith":
        if wa == 1:
            return [(0, 1), (1, 2), (2, 1)]
        return [(1, 1), (0, 1), (3, 1), (2, 2)]
    if wa == 3:
        return [(0, 0), (2, 0), (1, 0), (4, 0), (3, 1)]
    return [(0, 0), (1, 1), (2, 0), (2, 2), (3, 1)]


def _expected_markers(rows: list[tuple[str, str, int, int]]
                      ) -> tuple[set[str], set[str], set[str], set[str]]:
    """(valid, arity, pinnedshort, adverse) expected ``ok`` markers."""
    valid: set[str] = set()
    arity: set[str] = set()
    pinned: set[str] = set()
    adverse: set[str] = set()
    for fam, op, wa, wr in rows:
        stem = "w194-%s-%s" % (fam, op)
        valid.update(("%s-valid" % stem, "%s-verify" % stem,
                      "%s-target" % stem))
        for na, nr in _arity_shapes(fam, wa, wr):
            if fam == "arith" and na <= wa and nr <= wr:
                pinned.add("%s-pinnedshort-%dx%d" % (stem, na, nr))
            else:
                arity.add("%s-arity-%dx%d" % (stem, na, nr))
        adverse.update(("%s-null-cb" % stem, "%s-null-a" % stem,
                        "%s-null-r" % stem, "%s-nullreal-a" % stem,
                        "%s-nullreal-r" % stem,
                        "%s-slot-neg0" % stem, "%s-slot-min0" % stem,
                        "%s-slot-bigN" % stem, "%s-slot-maxN" % stem))
        if wr > 0:
            adverse.add("%s-slot-negR" % stem)
    return valid, arity, pinned, adverse


LANE_MARKERS = tuple(
    "w194-lane-%s-%s" % (fam, tag)
    for fam in ("bytearray", "integral", "offaddr")
    for tag in ("neg", "zero", "big", "huge", "min", "max"))

KIND_MARKERS = tuple(
    "w194-kind-%s" % tag for tag in ("neg", "past", "huge", "min", "max"))


def _ok_set(out: str) -> set[str]:
    return {line[3:] for line in out.splitlines() if line.startswith("ok ")}


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


# (source path, overlay filename, synthesis, expect_red, red legs,
#  legs that stay green on the replay).
REPLAYS = (
    (ARITH_FAMILY, "VecArithFamily.java", _pre_fix_arith, True, (
        "NOT OK w194-arith-plusInt32X4#-null-a",
        "NOT OK w194-arith-plusInt32X4#-slot-neg0",
        "NOT OK w194-arith-plusInt32X4#-arity-3x1",
        "NOT OK w194-kind-neg"), (
        "ok w194-arith-plusInt32X4#-pinnedshort-1x1",
        "ok w194-arith-negateInt32X4#-pinnedshort-0x1",
        "ok w194-arith-plusInt32X4#-valid")),
    (BYTEARRAY_FAMILY, "VecByteArrayFamily.java",
     lambda s: _pre_fix_shape(s, "bytearray"), True, (
        "NOT OK w194-bytearray-readInt32X4Array#-null-a",
        "NOT OK w194-bytearray-readInt32X4Array#-slot-neg0",
        "NOT OK w194-lane-bytearray-neg"), (
        "ok w194-bytearray-readInt32X4Array#-arity-0x0",
        "ok w194-bytearray-readInt32X4Array#-valid")),
    (INTEGRAL_FAMILY, "VecIntegralFamily.java",
     lambda s: _pre_fix_shape(s, "integral"), True, (
        "NOT OK w194-integral-quotInt32X4#-null-a",
        "NOT OK w194-integral-quotInt32X4#-slot-neg0",
        "NOT OK w194-lane-integral-neg"), (
        "ok w194-integral-quotInt32X4#-arity-0x0",
        "ok w194-integral-quotInt32X4#-valid")),
    (OFFADDR_FAMILY, "VecOffAddrFamily.java",
     lambda s: _pre_fix_shape(s, "offaddr"), True, (
        "NOT OK w194-offaddr-readInt32X4OffAddr#-null-a",
        "NOT OK w194-offaddr-readInt32X4OffAddr#-slot-neg0",
        "NOT OK w194-lane-offaddr-neg"), (
        "ok w194-offaddr-readInt32X4OffAddr#-arity-0x0",
        "ok w194-offaddr-readInt32X4OffAddr#-valid")),
)


class SimdVecFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ARITH_FAMILY, BYTEARRAY_FAMILY, INTEGRAL_FAMILY,
                     OFFADDR_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_arith_guards_present(self) -> None:
        text = ARITH_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "Note [W194-12 VecArith Emitter Guards]",
                "private static IllegalArgumentException refuseArity(",
                "private static IllegalArgumentException refuseNullSlots(",
                "private static IllegalArgumentException refuseSlot(",
                "private static IllegalArgumentException refuseKind(",
                "private static void checkSlots(String op, int[] a, int[] r)",
                "static void checkKind(String op, int kind)",
                "private static Primops.Emitter checkedLong(",
                "MAX_LOCAL",
                "a.length > wantArgs || r.length > wantResults",
                "checkKind(base, kind);",
                "checkedLong(op, isBinary ? 2 : 1, 1, body)"):
            self.assertIn(needle, text,
                          "arith missing %r" % needle)

    def test_shape_guards_present(self) -> None:
        cases = (
            (BYTEARRAY_FAMILY, "VecByteArray",
             "vector ByteArray emitter physical slot arity"),
            (INTEGRAL_FAMILY, "VecIntegral",
             "vector integral emitter physical slot arity"),
            (OFFADDR_FAMILY, "VecOffAddr",
             "vector OffAddr emitter physical slot arity"),
        )
        for path, note, pinned in cases:
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "Note [W194-12 %s Emitter Guards]" % note,
                    "private static IllegalArgumentException refuseArity(",
                    "private static IllegalArgumentException refuseNullSlots(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static IllegalArgumentException refuseLanes(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "static void checkLanes(String op, int lanes)",
                    "private static Primops.Emitter checked(",
                    "MAX_LOCAL",
                    "MAX_LANES",
                    "checkLanes(vector, shape.lanes());",
                    pinned):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))

    def test_registrations_wrapped(self) -> None:
        bytearray = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, write ? 3 : 2, write ? 0 : 1,",
                      bytearray, "bytearray rows unwrapped")
        integral = INTEGRAL_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("quot" + vector + "#", 2, 1,',
                      integral, "integral quot rows unwrapped")
        self.assertIn('checked("rem" + vector + "#", 2, 1,',
                      integral, "integral rem rows unwrapped")
        offaddr = OFFADDR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(op, write ? 3 : 2, write ? 0 : 1,",
                      offaddr, "offaddr rows unwrapped")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ARITH_FAMILY, BYTEARRAY_FAMILY, INTEGRAL_FAMILY,
                     OFFADDR_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w194", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


class SimdVecRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (ARITH_FAMILY, _fix_predicate_arith, _pre_fix_arith),
            (BYTEARRAY_FAMILY, _fix_predicate_shape,
             lambda s: _pre_fix_shape(s, "bytearray")),
            (INTEGRAL_FAMILY, _fix_predicate_shape,
             lambda s: _pre_fix_shape(s, "integral")),
            (OFFADDR_FAMILY, _fix_predicate_shape,
             lambda s: _pre_fix_shape(s, "offaddr")),
        )
        for path, pred, synth in cases:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(pred(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(pred(source),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-simdvec-driver PASS", out)
        for path, filename, synth, expect_red, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                if expect_red:
                    self.assertNotEqual(
                        proc.returncode, 0,
                        "pre-fix %s overlay must fail:\n%s" % (filename, red))
                    for leg in red_legs:
                        self.assertIn(leg, red,
                                      "pre-fix leg not red: %s\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\n%s"
                                  % (leg, red))


class SimdVecPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        rows = _rows(out)
        self.assertEqual(len(rows), 522, "registered rows=%d" % len(rows))
        ok = _ok_set(out)
        valid, _arity, _pinned, _adverse = _expected_markers(rows)
        missing = sorted(valid - ok)
        self.assertEqual(missing, [], "positive legs missing: %r" % missing[:5])
        self.assertIn("w194-rows-registered", ok)
        for marker in LANE_MARKERS:
            if marker.endswith(("-min", "-max")):
                self.assertIn(marker, ok, "lane accept leg missing: " + marker)
        for marker in KIND_MARKERS:
            if marker.endswith(("-min", "-max")):
                self.assertIn(marker, ok, "kind accept leg missing: " + marker)
        self.assertIn("w194-simdvec-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class SimdVecNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        rows = _rows(out)
        self.assertEqual(len(rows), 522, "registered rows=%d" % len(rows))
        ok = _ok_set(out)
        _valid, arity, pinned, adverse = _expected_markers(rows)
        missing = sorted((arity | pinned | adverse) - ok)
        self.assertEqual(missing, [], "negative legs missing: %r" % missing[:5])
        for marker in LANE_MARKERS:
            if not marker.endswith(("-min", "-max")):
                self.assertIn(marker, ok, "lane refusal missing: " + marker)
        for marker in KIND_MARKERS:
            if not marker.endswith(("-min", "-max")):
                self.assertIn(marker, ok, "kind refusal missing: " + marker)
        self.assertIn("w194-simdvec-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()


