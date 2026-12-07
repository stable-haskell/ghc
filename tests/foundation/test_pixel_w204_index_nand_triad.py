# SPDX-License-Identifier: Apache-2.0
"""Pixel W204 numeric-index/NAND emitter edge-case triad.

Hardens the four numeric-index/NAND compiler primop families
(``IndexCharFamily``, ``NandFamily``, ``BulkFamily``,
``CompactRegionFamily``): every plain emitter now fails closed on a
null builder/slot array, an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value,
with an op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``, the JVM's own bounds refusal, or a silently
emitted corrupt classfile. The codegen-owned rows (both NAND primops
and the eight ``CompactBlockOps`` compact primops) keep their exact
``IllegalStateException`` refusal contract, and the NAND handlers fail
a null op/arg-list closed with ``Codegen.Failure`` instead of a raw
``NullPointerException``.

Pre-fix defects found by this audit (one per family):

* ``BulkFamily`` guarded arity only: null builder/slots escaped as the
  raw ``NullPointerException`` and negative or past-limit slot values
  were silently emitted into the classfile.
* ``CompactRegionFamily`` guarded null/arity via the null-hostile
  ``slotCount`` sentinel, but a null builder with valid slots escaped
  as the raw ``NullPointerException`` and any slot value (including
  negative or past-limit locals) was silently emitted.
* ``NandFamily`` handlers dereferenced ``op.args()`` directly, so a
  null op or a null arg list escaped as the raw
  ``NullPointerException`` instead of the fail-closed
  ``Codegen.Failure`` arity diagnostic (and a null element forwarded
  into ``ctx.argVal`` escaped the same way).
* ``IndexCharFamily`` was already complete (null/arity/slot-value
  gates with the shared precedence): the audit pins its guards and
  its runtime parity with zero source changes.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper on every plain row (null, then arity, then slot-value gate,
then emit), a null-builder disjunct in the compact wrapper, and a
``requireOpArgs`` choke point plus a null-element guard in the NAND
handler path. The emitters pin the exact RTS entry per op, so the
runtime-refusal audit stays bound inside the RTS call. Valid arities
with in-bounds slots emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null arrays escape raw, negative slots get silently
  emitted, null handler ops escape raw) while the fixed tree is green;
  the already-guarded ``indexchar`` overlay is compiled unchanged and
  stays green.
* positive (``+``): every registered plain emitter (5 rows) emits its
  valid shape, the emitted class verifies clean, and the single
  emitted call targets the audited RTS entry with the frozen
  descriptor; every codegen-owned row (10 rows) refuses closed with
  its op-attributed ``must be emitted by Codegen`` contract.
* negative (``-``): off-arity shapes, null builder/slots, negative
  slots, and past-limit slots (``65536``, ``Integer.MAX_VALUE`` /
  ``MIN_VALUE``) all refuse with the op-attributed text,
  deterministically, with no emission; the audit probe
  ``(null, [], [])`` parity leg pins that a null builder with empty
  slot arrays refuses exactly like the empty-shape call on every row.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; classpaths use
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

INDEX_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java"
NAND_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/NandFamily.java"
BULK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java"
COMPACT_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/CompactRegionFamily.java"

# (family, op, kind) in probe emission order.
# kind drives the valid slot shape: CHAR (2,1), BULK (3,0), NEW (1,1),
# RESIZE (2,0), SIZE (1,1), REFUSING = codegen-owned (always refuses).
ROWS: tuple[tuple[str, str, str], ...] = (
    ("indexchar", "indexCharOffAddr#", "CHAR"),
    ("bulk", "setAddrRange#", "BULK"),
    ("compactregion", "compactNew#", "NEW"),
    ("compactregion", "compactResize#", "RESIZE"),
    ("compactregion", "compactSize#", "SIZE"),
    ("compactregion", "compactContains#", "REFUSING"),
    ("compactregion", "compactContainsAny#", "REFUSING"),
    ("compactregion", "compactGetFirstBlock#", "REFUSING"),
    ("compactregion", "compactGetNextBlock#", "REFUSING"),
    ("compactregion", "compactAllocateBlock#", "REFUSING"),
    ("compactregion", "compactFixupPointers#", "REFUSING"),
    ("compactregion", "compactAdd#", "REFUSING"),
    ("compactregion", "compactAddWithSharing#", "REFUSING"),
    ("nand", "fetchNandWordAddr#", "REFUSING"),
    ("nand", "fetchNandIntArray#", "REFUSING"),
)

WANT_SHAPE = {"CHAR": (2, 1), "BULK": (3, 0), "NEW": (1, 1),
              "RESIZE": (2, 0), "SIZE": (1, 1), "REFUSING": (0, 0)}

BAD_SHAPES = {
    "CHAR": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "BULK": ((0, 0), (2, 0), (4, 0), (3, 1)),
    "NEW": ((0, 0), (0, 1), (1, 0), (2, 1), (1, 2)),
    "RESIZE": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "SIZE": ((0, 0), (0, 1), (1, 0), (2, 1), (1, 2)),
    "REFUSING": (),
}

PROBE_MAIN = "ghcjvm.compiler.W204IndexNandProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W204IndexNandProbe {
  private W204IndexNandProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { CHAR, BULK, NEW, RESIZE, SIZE, REFUSING }

  private record Row(String family, String op, Kind kind,
      String owner, String method, String desc, boolean isStatic) {}

  private static final List<Row> ROWS = List.of(
      new Row("indexchar", "indexCharOffAddr#", Kind.CHAR,
          "ghcjvm/rts/Addr", "readCharOff", "(J)C", false),
      new Row("bulk", "setAddrRange#", Kind.BULK,
          "ghcjvm/rts/Addr", "setRange", "(JJ)V", false),
      new Row("compactregion", "compactNew#", Kind.NEW,
          "ghcjvm/rts/CompactRegionOps", "newRegion",
          "(J)Ljava/lang/Object;", true),
      new Row("compactregion", "compactResize#", Kind.RESIZE,
          "ghcjvm/rts/CompactRegionOps", "resize",
          "(Ljava/lang/Object;J)V", true),
      new Row("compactregion", "compactSize#", Kind.SIZE,
          "ghcjvm/rts/CompactRegionOps", "size",
          "(Ljava/lang/Object;)J", true),
      new Row("compactregion", "compactContains#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactContainsAny#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactGetFirstBlock#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactGetNextBlock#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactAllocateBlock#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactFixupPointers#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactAdd#", Kind.REFUSING,
          "", "", "", true),
      new Row("compactregion", "compactAddWithSharing#", Kind.REFUSING,
          "", "", "", true),
      new Row("nand", "fetchNandWordAddr#", Kind.REFUSING,
          "", "", "", true),
      new Row("nand", "fetchNandIntArray#", Kind.REFUSING,
          "", "", "", true));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "indexchar" -> new IndexCharFamily().emitters().get(row.op());
      case "bulk" -> new BulkFamily().emitters().get(row.op());
      case "compactregion" -> new CompactRegionFamily().emitters().get(row.op());
      default -> new NandFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case CHAR -> new int[] {0, 1};
      case BULK -> new int[] {0, 1, 3};
      case NEW -> new int[] {1};
      case RESIZE -> new int[] {0, 1};
      case SIZE -> new int[] {0};
      case REFUSING -> new int[0];
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case CHAR -> new int[] {3};
      case BULK -> new int[0];
      case NEW -> new int[] {3};
      case RESIZE -> new int[0];
      case SIZE -> new int[] {2};
      case REFUSING -> new int[0];
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case CHAR -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case BULK -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case NEW -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case RESIZE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case SIZE -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object);
      case REFUSING -> MethodTypeDesc.of(ConstantDescs.CD_void);
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w204.Stub");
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

  private static void expectArityRefusal(String leg, String result, String mark) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains("arity"), result);
  }

  private static void expectSlotRefusal(String leg, String result, String mark) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark)
        && result.contains("slot index out of bounds"), result);
  }

  private static void expectOwnedRefusal(String leg, String result, String mark) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains(mark)
        && result.contains("must be emitted by Codegen"), result);
  }

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case CHAR -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case BULK -> new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
      case NEW -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {2, 1}, {1, 2}};
      case RESIZE -> new int[][] {{0, 0}, {1, 0}, {3, 0}, {2, 1}};
      case SIZE -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {2, 1}, {1, 2}};
      case REFUSING -> new int[0][];
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w204.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", ""), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case CHAR -> {
              cb.lload(3);
              cb.lreturn();
            }
            case BULK, RESIZE -> cb.return_();
            case NEW -> {
              cb.aload(3);
              cb.areturn();
            }
            case SIZE -> {
              cb.lload(2);
              cb.lreturn();
            }
            default -> throw new AssertionError("no valid shape");
          }
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w204-" + row.family() + "-" + row.op();
    if (row.kind() == Kind.REFUSING) {
      expectOwnedRefusal(stem + "-refuses",
          tryBuild(emitter(row), new int[0], new int[0]), row.op());
      return;
    }
    byte[] bytes;
    try {
      bytes = validBytes(row);
    } catch (Throwable t) {
      check(stem + "-valid", false, "threw " + t);
      check(stem + "-verify", false, "no bytes");
      check(stem + "-target", false, "no bytes");
      return;
    }
    check(stem + "-valid", true, "emitted");
    var errors = ClassFile.of().verify(bytes);
    check(stem + "-verify", errors.isEmpty(), "verify: " + errors);
    List<InvokeInstruction> calls;
    try {
      calls = ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
          .filter(i -> i.method().name().stringValue().equals(row.method()))
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    Opcode want = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
    check(stem + "-target", calls.size() == 1 && calls.get(0).opcode() == want
        && calls.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
  }

  private static void arityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    for (int[] shape : badShapes(row.kind())) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectArityRefusal("w204-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r), row.op());
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w204-" + row.family() + "-null-" + row.op() + "-";
    expectArityRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.op());
    expectArityRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.kind())), row.op());
    expectArityRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.kind()), null), row.op());
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w204-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    expectSlotRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
        row.op());
    expectSlotRefusal(stem + "min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r), row.op());
    expectSlotRefusal(stem + "bigN",
        tryBuild(e, withSlot(a, a.length - 1, 65536), r), row.op());
    expectSlotRefusal(stem + "maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.op());
    if (r.length > 0) {
      expectSlotRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.op());
    }
  }

  private static void parityLeg(Row row) {
    Primops.Emitter e = emitter(row);
    String r1 = tryDirect(e, null, new int[0], new int[0]);
    String r2 = tryBuild(e, new int[0], new int[0]);
    String k1 = r1.split(":", 2)[0];
    String k2 = r2.split(":", 2)[0];
    check("w204-" + row.family() + "-parity-" + row.op(),
        k1.equals(k2) && r1.contains(row.op()) && r2.contains(row.op()),
        r1 + " || " + r2);
  }

  private static void handlerLeg(Row row) {
    String result;
    try {
      new NandFamily().handlers().get(row.op()).lower(null, null, null, null);
      result = "emitted";
    } catch (Throwable t) {
      result = t.getClass().getName() + ": " + t.getMessage();
    }
    check("w204-nand-handler-" + row.op() + "-nullop",
        result.startsWith("ghcjvm.compiler.Codegen$Failure:")
            && result.contains(row.op()), result);
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      validLegs(row);
      if (row.kind() != Kind.REFUSING) {
        arityLegs(row);
        nullLegs(row);
        slotLegs(row);
      }
      parityLeg(row);
      if (row.family().equals("nand")) {
        handlerLeg(row);
      }
    }
    check("w204-rows-registered", seen.size() == 15, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w204-index-nand-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w204-index-nand-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w204-index-nand-"))
    (tmp / "W204IndexNandProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W204IndexNandProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes), PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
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
    tmp = Path(tempfile.mkdtemp(prefix="w204-red-"))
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
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"

COMPACT_CB_NULL = """\
      if (cb == null) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
"""

NAND_NULL_OP_GUARD = """\
    if (op == null || op.args() == null || op.op() == null || op.op().name() == null
        || op.resultReps() == null) {
      throw new Codegen.Failure(name + " has an invalid argument or result shape");
    }
"""

NAND_VALUE_NULL_GUARD = """\
    if (arg == null) {
      throw new Codegen.Failure(what + " has no runtime value");
    }
"""


def _fix_predicate(source: str, family: str) -> bool:
    """True when the family's fail-closed guards are present."""
    if family in ("indexchar", "bulk"):
        return (FIXED_NULL_GUARD in source
                and "throw refuseArity(op, a.length" in source
                and FIXED_SLOT_CALL in source
                and "private static IllegalArgumentException refuseSlot("
                in source)
    if family == "compactregion":
        return (COMPACT_CB_NULL in source
                and "private static int slotCount(int[] slots)" in source
                and FIXED_SLOT_CALL in source
                and "private static IllegalArgumentException refuseSlot("
                in source)
    if family == "nand":
        return (NAND_NULL_OP_GUARD in source
                and NAND_VALUE_NULL_GUARD in source)
    raise AssertionError("unknown family " + family)


def _pre_fix(source: str, name: str, spans: list[str], family: str) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate(replay, family):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_bulk(source: str) -> str:
    """Bulk: drop the null gate and slot gate (arity pre-existed)."""
    return _pre_fix(source, "bulk",
                    [FIXED_NULL_GUARD, FIXED_SLOT_CALL], "bulk")


def _pre_fix_compact(source: str) -> str:
    """Compact: drop the null-builder and slot gates (slotCount pre-existed)."""
    return _pre_fix(source, "compactregion",
                    [COMPACT_CB_NULL, FIXED_SLOT_CALL], "compactregion")


def _pre_fix_nand(source: str) -> str:
    """NAND: drop the null-op guard (emitter refusals pre-existed)."""
    return _pre_fix(source, "nand", [NAND_NULL_OP_GUARD], "nand")


def _markers_for(family: str, op: str, kind: str) -> tuple[list[str], ...]:
    """(valid markers, arity markers, null markers, slot markers, extra)."""
    if kind == "REFUSING":
        return ([f"ok w204-{family}-{op}-refuses"], [], [], [], [])
    valid = [f"ok w204-{family}-{op}-valid",
             f"ok w204-{family}-{op}-verify",
             f"ok w204-{family}-{op}-target"]
    arity = [f"ok w204-{family}-arity-{op}-{na}x{nr}"
             for na, nr in BAD_SHAPES[kind]]
    nulls = [f"ok w204-{family}-null-{op}-{lane}"
             for lane in ("cb", "a", "r")]
    slots = [f"ok w204-{family}-slot-{op}-{attack}"
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if WANT_SHAPE[kind][1] > 0:
        slots.append(f"ok w204-{family}-slot-{op}-negR")
    return (valid, arity, nulls, slots, [])


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = ["ok w204-rows-registered"]
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, kind in ROWS:
        v, a, n, s, _e = _markers_for(family, op, kind)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s + [f"ok w204-{family}-parity-{op}"])
    adverse.extend("ok w204-nand-handler-%s-nullop" % op
                   for _fam, op, _kind in ROWS if _fam == "nand")
    return valid, arity, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class W204IndexNandFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (INDEX_FAMILY, NAND_FAMILY, BULK_FAMILY, COMPACT_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present(self) -> None:
        for path, fam in ((INDEX_FAMILY, "indexchar"),
                          (BULK_FAMILY, "bulk")):
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "private static IllegalArgumentException refuseArity(",
                    "private static IllegalArgumentException refuseNullSlots(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "private static Primops.Emitter checked(",
                    "MAX_LOCAL",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
        compact = COMPACT_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseArity(",
                "private static IllegalArgumentException refuseSlot(",
                "private static void checkSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "private static int slotCount(int[] slots)",
                "private static List<Arg> requireOpArgs(",
                "MAX_LOCAL"):
            self.assertIn(needle, compact,
                          "CompactRegionFamily missing %r" % needle)
        nand = NAND_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static List<Arg> requireOpArgs(OpE op, String name)",
                "has an invalid argument or result shape",
                "has no runtime value",
                "must be emitted by Codegen"):
            self.assertIn(needle, nand,
                          "NandFamily missing %r" % needle)

    def test_registrations_checked(self) -> None:
        index = INDEX_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked(op, 2, 1,', index,
                      "indexchar row unwrapped")
        bulk = BULK_FAMILY.read_text(encoding="utf-8")
        self.assertIn('new BulkSpec("setAddrRange#", "setRange"', bulk,
                      "bulk row missing")
        self.assertIn("checked(op, wantArgs, wantResults,", bulk,
                      "bulk shape changed")
        compact = COMPACT_FAMILY.read_text(encoding="utf-8")
        for op, want in (("compactNew#", (1, 1)),
                         ("compactResize#", (2, 0)),
                         ("compactSize#", (1, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, want[0], want[1]),
                          compact, "compact row unwrapped: " + op)
        for name in ("compactContains#", "compactContainsAny#",
                     "compactGetFirstBlock#", "compactGetNextBlock#",
                     "compactAllocateBlock#", "compactFixupPointers#",
                     "compactAdd#", "compactAddWithSharing#"):
            self.assertIn('"%s"' % name, compact,
                          "compact handler missing: " + name)
        nand = NAND_FAMILY.read_text(encoding="utf-8")
        for name in ("fetchNandWordAddr#", "fetchNandIntArray#"):
            self.assertIn('"%s"' % name, nand, "nand row missing: " + name)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (INDEX_FAMILY, NAND_FAMILY, BULK_FAMILY, COMPACT_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w204", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, synth, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (BULK_FAMILY, "BulkFamily.java", _pre_fix_bulk, (
        "NOT OK w204-bulk-null-setAddrRange#-a",
        "NOT OK w204-bulk-slot-setAddrRange#-neg0"), (
        "ok w204-bulk-arity-setAddrRange#-2x0",)),
    (COMPACT_FAMILY, "CompactRegionFamily.java", _pre_fix_compact, (
        "NOT OK w204-compactregion-slot-compactNew#-neg0",
        "NOT OK w204-compactregion-slot-compactSize#-bigN"), (
        "ok w204-compactregion-null-compactNew#-a",
        "ok w204-compactregion-arity-compactResize#-1x0")),
    (NAND_FAMILY, "NandFamily.java", _pre_fix_nand, (
        "NOT OK w204-nand-handler-fetchNandWordAddr#-nullop",
        "NOT OK w204-nand-handler-fetchNandIntArray#-nullop"), (
        "ok w204-nand-fetchNandWordAddr#-refuses",
        "ok w204-nand-parity-fetchNandWordAddr#")),
)


class W204IndexNandRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (BULK_FAMILY, "bulk", _pre_fix_bulk),
            (COMPACT_FAMILY, "compactregion", _pre_fix_compact),
            (NAND_FAMILY, "nand", _pre_fix_nand),
        )
        for path, family, synth in cases:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(_fix_predicate(replay, family),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source, family),
                                "predicate must pass on the fixed source")
        self.assertTrue(_fix_predicate(
            INDEX_FAMILY.read_text(encoding="utf-8"), "indexchar"),
            "indexchar audit pins the pre-existing full guard")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w204-index-nand-driver PASS", out)
        for path, filename, synth, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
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

    def test_indexchar_overlay_stays_green(self) -> None:
        """The already-guarded indexchar compiles unchanged and stays green."""
        out = _green_out()
        self.assertIn("w204-index-nand-driver PASS", out)
        proc = _overlay_out(INDEX_FAMILY.read_text(encoding="utf-8"),
                            "IndexCharFamily.java")
        red = (proc.stdout.decode("utf-8", "replace")
               + proc.stderr.decode("utf-8", "replace"))
        self.assertEqual(proc.returncode, 0,
                         "indexchar overlay must pass:\n%s" % red)
        self.assertIn("w204-index-nand-driver PASS", red)


class W204IndexNandPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w204-index-nand-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class W204IndexNandNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w204-index-nand-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

