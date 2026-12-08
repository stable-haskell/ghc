# SPDX-License-Identifier: Apache-2.0
"""Pixel Wave 207 closure/CCS/char emitter + handler guard triad.

Hardens the seven ``closure/ccs/char`` compiler primop families
(``UnpackClosureFamily``, ``WhereFromFamily``, ``CcsFamily``,
``AllocationCounterFamily``, ``ByteArrayAddrCopyFamily``,
``WideCharFamily``, ``WriteWideCharFamily``): every plain emitter now
fails closed on a null builder/slot array, an off-arity slot array, and
a negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``)
slot value with an op-attributed ``IllegalArgumentException``; every
Codegen-owned handler entry now requires its carriers non-null with
op-attributed ``Objects.requireNonNull`` text, normalizes null
arg/result lists to empty (the arity gates below refuse instead of
aliasing a valid shape), and bounds-checks every resolved local slot
against ``[0, 0xFFFF]``.

Pre-fix defects (one per subject, all in the owned guard paths):

* ``ByteArrayAddrCopyFamily`` guarded arity only: null arrays escaped
  as the raw ``NullPointerException``, a null builder reached the
  classfile API unchecked, and negative slot values were silently
  emitted.
* ``WideCharFamily`` / ``WriteWideCharFamily`` guarded null/arity
  only: negative or past-limit slot values were silently emitted.
* ``CcsFamily`` guarded arity only on its null-token rows: null arrays
  escaped as the raw ``NullPointerException`` and negative slot values
  were silently emitted; its ``clearCCS#`` handler read
  ``op.args()``/``op.resultReps()`` raw, so a null carrier or null
  list escaped as the JVM's own exception with no op attribution.
* ``UnpackClosureFamily`` / ``WhereFromFamily`` /
  ``AllocationCounterFamily`` handlers read ``op.args()`` raw and
  returned resolved slots unchecked: a null carrier escaped as the
  JVM's own ``NullPointerException`` and a negative slot value was
  silently emitted into the classfile.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper plus a ``checkSlots`` value gate behind the arity gate on
every plain-emitter row (precedence: null, arity, slot values, emit;
a null side saws ``-1`` via ``slotCount``, never ``0``; the two
wide-char rows keep the null-builder check behind the slot gate so the
w189-committed ``(null, [], [])`` arity diagnostic is unchanged), and
``Objects.requireNonNull`` entry guards plus null-list normalization
plus resolved-slot bounds on every handler (see the ``Note [W207-01
...]`` block in each file). Valid arities with in-bounds slots emit
byte-identical bodies. The Codegen-owned refusing emitter stubs keep
their exact ``IllegalStateException`` (``must be emitted by
Codegen``) contract. Lane/ownership/bounds refusals stay inside the
RTS entries.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null arrays escape raw, negative slots get silently
  emitted, null handler carriers escape raw) while the fixed tree is
  green.
* positive (+): every registered plain emitter (7 rows) emits its
  valid shape, the emitted class verifies clean, and the single
  emitted call matches the audited RTS target; every handler row
  stays registered on its family.
* negative (-): off-arity shapes, null builder/slots, negative slots,
  and past-limit slots (``65536``, ``Integer.MAX_VALUE/MIN_VALUE``)
  all refuse with the op-attributed text, deterministically, with no
  emission; the ``(null, [], [])`` audit probe refuses fail-closed on
  every row including the Codegen-owned stubs (``IllegalStateException``)
  and every handler entry (``NullPointerException`` with op text).

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation is involved. Classpaths use ``os.pathsep`` so the harness
runs under ``nix develop --offline`` on both platforms.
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

UNPACK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java"
WHEREFROM_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WhereFromFamily.java"
CCS_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java"
ALLOC_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AllocationCounterFamily.java"
BACOPY_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayAddrCopyFamily.java"
WIDE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java"
WRITEWIDE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java"

OWNED = (UNPACK_FAMILY, WHEREFROM_FAMILY, CCS_FAMILY, ALLOC_FAMILY,
         BACOPY_FAMILY, WIDE_FAMILY, WRITEWIDE_FAMILY)

# (family, op, refusal mark, want_args, want_results, owner, method, desc, static?).
PLAIN_ROWS: tuple[tuple[str, str, str, int, int, str, str, str, bool], ...] = (
    ("ccs", "getCurrentCCS#", "getCurrentCCS#", 1, 1,
     "ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;", True),
    ("ccs", "getCCSOf#", "getCCSOf#", 1, 1,
     "ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;", True),
    ("bytearrayaddrcopy", "copyByteArrayToAddr#", "toAddr", 4, 0,
     "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
     "(Ljava/lang/Object;JLjava/lang/Object;J)V", True),
    ("bytearrayaddrcopy", "copyMutableByteArrayToAddr#", "toAddr", 4, 0,
     "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
     "(Ljava/lang/Object;JLjava/lang/Object;J)V", True),
    ("bytearrayaddrcopy", "copyAddrToByteArray#", "copyAddrToByteArray#", 4, 0,
     "ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr",
     "(Ljava/lang/Object;Ljava/lang/Object;JJ)V", True),
    ("widechar", "readWideCharOffAddr#", "readWideCharOffAddr#", 2, 1,
     "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", False),
    ("writewidechar", "writeWideCharOffAddr#", "writeWideCharOffAddr#", 3, 0,
     "ghcjvm/rts/Addr", "writeWideCharOff", "(J,J)V", False),
)

# Codegen-owned rows: the plain emitter stub refuses; the handler entry refuses.
STUB_ROWS: tuple[tuple[str, str], ...] = (
    ("unpackclosure", "unpackClosure#"),
    ("wherefrom", "whereFrom#"),
    ("ccs", "clearCCS#"),
    ("allocationcounter", "setThreadAllocationCounter#"),
    ("allocationcounter", "setOtherThreadAllocationCounter#"),
)

BAD_SHAPES: dict[tuple[int, int], tuple[tuple[int, int], ...]] = {
    (1, 1): ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    (2, 1): ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    (4, 0): ((0, 0), (3, 0), (4, 1), (5, 0)),
    (3, 0): ((0, 0), (2, 0), (3, 1), (4, 0)),
}

PROBE_MAIN = "ghcjvm.compiler.W207ClosureCcsCharProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W207ClosureCcsCharProbe {
  private W207ClosureCcsCharProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { NULLTOKEN, TOADDR, FROMADDR, READW, WRITEW }

  private record Row(String family, String op, String mark, Kind kind,
      int wantArgs, int wantResults, String owner, String method,
      String desc, boolean isStatic) {}

  private static final List<Row> ROWS = List.of(
      new Row("ccs", "getCurrentCCS#", "getCurrentCCS#", Kind.NULLTOKEN,
          1, 1, "ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;", true),
      new Row("ccs", "getCCSOf#", "getCCSOf#", Kind.NULLTOKEN,
          1, 1, "ghcjvm/rts/Addr", "nullAddr", "()Lghcjvm/rts/Addr;", true),
      new Row("bytearrayaddrcopy", "copyByteArrayToAddr#", "toAddr", Kind.TOADDR,
          4, 0, "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
          "(Ljava/lang/Object;JLjava/lang/Object;J)V", true),
      new Row("bytearrayaddrcopy", "copyMutableByteArrayToAddr#", "toAddr",
          Kind.TOADDR, 4, 0, "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
          "(Ljava/lang/Object;JLjava/lang/Object;J)V", true),
      new Row("bytearrayaddrcopy", "copyAddrToByteArray#",
          "copyAddrToByteArray#", Kind.FROMADDR, 4, 0,
          "ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr",
          "(Ljava/lang/Object;Ljava/lang/Object;JJ)V", true),
      new Row("widechar", "readWideCharOffAddr#", "readWideCharOffAddr#",
          Kind.READW, 2, 1, "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", false),
      new Row("writewidechar", "writeWideCharOffAddr#",
          "writeWideCharOffAddr#", Kind.WRITEW, 3, 0,
          "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", false));

  private static final List<String[]> STUBS = List.of(
      new String[] {"unpackclosure", "unpackClosure#"},
      new String[] {"wherefrom", "whereFrom#"},
      new String[] {"ccs", "clearCCS#"},
      new String[] {"allocationcounter", "setThreadAllocationCounter#"},
      new String[] {"allocationcounter", "setOtherThreadAllocationCounter#"});

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "ccs" -> new CcsFamily().emitters().get(row.op());
      case "bytearrayaddrcopy" -> new ByteArrayAddrCopyFamily().emitters().get(row.op());
      case "widechar" -> new WideCharFamily().emitters().get(row.op());
      default -> new WriteWideCharFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static Primops.Emitter stubEmitter(String family, String op) {
    Primops.Emitter e = switch (family) {
      case "unpackclosure" -> new UnpackClosureFamily().emitters().get(op);
      case "wherefrom" -> new WhereFromFamily().emitters().get(op);
      case "ccs" -> new CcsFamily().emitters().get(op);
      default -> new AllocationCounterFamily().emitters().get(op);
    };
    if (e == null) {
      throw new AssertionError("missing stub emitter " + op);
    }
    return e;
  }

  private static Handler handlerFor(String family, String op) {
    Handler h = switch (family) {
      case "unpackclosure" -> new UnpackClosureFamily().handlers().get(op);
      case "wherefrom" -> new WhereFromFamily().handlers().get(op);
      case "ccs" -> new CcsFamily().handlers().get(op);
      default -> new AllocationCounterFamily().handlers().get(op);
    };
    if (h == null) {
      throw new AssertionError("missing handler " + op);
    }
    return h;
  }

  private static int[] argsFor(Row row) {
    int[] a = new int[row.wantArgs()];
    for (int i = 0; i < a.length; i++) {
      a[i] = i;
    }
    return a;
  }

  private static int[] resultsFor(Row row) {
    int[] r = new int[row.wantResults()];
    for (int i = 0; i < r.length; i++) {
      r[i] = 10 + i;
    }
    return r;
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w207.Stub");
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
      Primops.Emitter e, Object cb, int[] a, int[] r) {
    try {
      e.emit((java.lang.classfile.CodeBuilder) cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryHandlerNull(Handler h) {
    try {
      h.lower(null, null, null, null);
      return "admitted";
    } catch (NullPointerException npe) {
      return "NullPointerException: " + npe.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectRefusal(
      String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static int[][] badShapes(Row row) {
    return switch (row.kind()) {
      case NULLTOKEN -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case READW -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case WRITEW -> new int[][] {{0, 0}, {2, 0}, {3, 1}, {4, 0}};
      case TOADDR, FROMADDR ->
          new int[][] {{0, 0}, {3, 0}, {4, 1}, {5, 0}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  /**
   * Verifiable slot assignment for the valid-emission bridge: every
   * loaded slot is a definitely-assigned bridge parameter (reference
   * lanes are Object params, word lanes long params); result-only
   * slots stay outside the params (a store assigns, so they verify).
   */
  private static int[] validArgs(Row row) {
    return switch (row.kind()) {
      case NULLTOKEN -> new int[] {0};
      case TOADDR -> new int[] {0, 1, 3, 4};
      case FROMADDR -> new int[] {0, 1, 2, 4};
      case READW -> new int[] {0, 1};
      case WRITEW -> new int[] {0, 1, 3};
    };
  }

  private static int[] validResults(Row row) {
    return switch (row.kind()) {
      case NULLTOKEN, READW -> new int[] {5};
      case TOADDR, FROMADDR, WRITEW -> new int[0];
    };
  }

  private static MethodTypeDesc bridgeType(Row row) {
    return switch (row.kind()) {
      case NULLTOKEN -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case TOADDR -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case FROMADDR -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case READW -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case WRITEW -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
    };
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w207.Valid");
    MethodTypeDesc mt = bridgeType(row);
    final int[] a = validArgs(row);
    final int[] r = validResults(row);
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", ""), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, a, r);
          cb.return_();
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w207-" + row.family() + "-" + row.op();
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
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    List<InvokeInstruction> want = calls.stream()
        .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
        .filter(i -> i.method().name().stringValue().equals(row.method()))
        .toList();
    Opcode wantOp = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
    check(stem + "-target", want.size() == 1 && want.get(0).opcode() == wantOp
        && want.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
  }

  private static void arityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    for (int[] shape : badShapes(row)) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectRefusal("w207-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w207-" + row.family() + "-null-" + row.op() + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row), resultsFor(row)),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row)), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row), null), row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w207-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row);
    int[] r = resultsFor(row);
    expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "bigN",
        tryBuild(e, withSlot(a, a.length - 1, 65536), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.mark(), "slot index out of bounds");
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.mark(), "slot index out of bounds");
    }
  }

  private static void auditLeg(Row row) {
    expectRefusal("w207-" + row.family() + "-audit-" + row.op(),
        tryDirect(emitter(row), null, new int[0], new int[0]),
        row.mark(), "arity");
  }

  private static void stubLegs(String family, String op) {
    String v = tryDirect(stubEmitter(family, op), null, new int[0], new int[0]);
    check("w207-stub-audit-" + op,
        v.startsWith("java.lang.IllegalStateException:")
            && v.contains("must be emitted by Codegen")
            && v.contains(op),
        v);
    String h = tryHandlerNull(handlerFor(family, op));
    check("w207-handler-null-" + op,
        h.startsWith("NullPointerException:") && h.contains(op), h);
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      validLegs(row);
      arityLegs(row);
      nullLegs(row);
      slotLegs(row);
      auditLeg(row);
    }
    check("w207-rows-registered", seen.size() == 7, "seen=" + seen.size());
    int stubs = 0;
    for (String[] s : STUBS) {
      stubLegs(s[0], s[1]);
      stubs++;
    }
    check("w207-stubs-registered", stubs == 5, "stubs=" + stubs);
    if (failures != 0) {
      System.out.println("w207-closure-ccs-char-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w207-closure-ccs-char-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w207-closure-ccs-char-"))
    (tmp / "W207ClosureCcsCharProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W207ClosureCcsCharProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w207-closure-ccs-char-red-"))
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
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must
# still compile; only the fail-closed behavior is removed.
EMITTER_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

CCS_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op);
      }
"""

# Wide-char precedence (w189 oracle): the null-slot-array check heads the
# guard while the null-builder check stays behind the slot-value gate, so
# the `(null, [], [])` probe keeps its committed arity diagnostic.
WIDE_NULL_GUARD = """\
      if (a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

SLOT_CALL = "      checkSlots(op, a, r);\n"

UNPACK_ENTRY = """\
    Objects.requireNonNull(op, "unpackclosure unpackClosure# op must not be null");
    Objects.requireNonNull(k, "unpackclosure unpackClosure# continuation must not be null");
    Objects.requireNonNull(m, "unpackclosure unpackClosure# method must not be null");
    Objects.requireNonNull(ctx, "unpackclosure unpackClosure# context must not be null");
"""

WHEREFROM_ENTRY = """\
    Objects.requireNonNull(op, "wherefrom whereFrom# op must not be null");
    Objects.requireNonNull(k, "wherefrom whereFrom# continuation must not be null");
    Objects.requireNonNull(m, "wherefrom whereFrom# method must not be null");
    Objects.requireNonNull(ctx, "wherefrom whereFrom# context must not be null");
"""

CCS_HANDLER_ENTRY = """\
    Objects.requireNonNull(op, "clearCCS# op must not be null");
    Objects.requireNonNull(k, "clearCCS# continuation must not be null");
    Objects.requireNonNull(m, "clearCCS# method must not be null");
    Objects.requireNonNull(ctx, "clearCCS# context must not be null");
"""

ALLOC_CURRENT_ENTRY = """\
    Objects.requireNonNull(op, "allocationcounter " + SET_CURRENT + " op must not be null");
    Objects.requireNonNull(k, "allocationcounter " + SET_CURRENT + " continuation must not be null");
    Objects.requireNonNull(m, "allocationcounter " + SET_CURRENT + " method must not be null");
    Objects.requireNonNull(ctx, "allocationcounter " + SET_CURRENT + " context must not be null");
"""

ALLOC_OTHER_ENTRY = """\
    Objects.requireNonNull(op, "allocationcounter " + SET_OTHER + " op must not be null");
    Objects.requireNonNull(k, "allocationcounter " + SET_OTHER + " continuation must not be null");
    Objects.requireNonNull(m, "allocationcounter " + SET_OTHER + " method must not be null");
    Objects.requireNonNull(ctx, "allocationcounter " + SET_OTHER + " context must not be null");
"""


def _fix_predicate_emitter(source: str, null_guard: str) -> bool:
    """True when the null/arity/slot gates are present."""
    return (null_guard in source
            and SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source
            and "private static void checkSlots(String op, int[] a, int[] r)" in source
            and "return slots == null ? -1 : slots.length;" in source
            and "private static final int MAX_LOCAL = 0xFFFF;" in source
            and "Objects.requireNonNull(body" in source)


def _fix_predicate_handler(source: str, entry: str) -> bool:
    """True when the handler entry/slot gates are present."""
    return (entry in source
            and "private static final int MAX_LOCAL = 0xFFFF;" in source
            and "refuseSlot(" in source
            and "handlerArgs(op)" in source
            and "Objects.requireNonNull(op, " in source)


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


def _pre_fix_bacopy(source: str) -> str:
    return _pre_fix(source, "bytearrayaddrcopy",
                    [EMITTER_NULL_GUARD, SLOT_CALL],
                    lambda s: _fix_predicate_emitter(s, EMITTER_NULL_GUARD))


def _pre_fix_wide(source: str) -> str:
    return _pre_fix(source, "widechar",
                    [WIDE_NULL_GUARD, SLOT_CALL],
                    lambda s: _fix_predicate_emitter(s, WIDE_NULL_GUARD))


def _pre_fix_writewide(source: str) -> str:
    return _pre_fix(source, "writewidechar",
                    [WIDE_NULL_GUARD, SLOT_CALL],
                    lambda s: _fix_predicate_emitter(s, WIDE_NULL_GUARD))


def _pre_fix_ccs(source: str) -> str:
    return _pre_fix(source, "ccs",
                    [CCS_NULL_GUARD, SLOT_CALL, CCS_HANDLER_ENTRY],
                    lambda s: (_fix_predicate_emitter(s, CCS_NULL_GUARD)
                               and _fix_predicate_handler(s, CCS_HANDLER_ENTRY)))


def _pre_fix_unpack(source: str) -> str:
    return _pre_fix(source, "unpackclosure", [UNPACK_ENTRY],
                    lambda s: _fix_predicate_handler(s, UNPACK_ENTRY))


def _pre_fix_wherefrom(source: str) -> str:
    return _pre_fix(source, "wherefrom", [WHEREFROM_ENTRY],
                    lambda s: _fix_predicate_handler(s, WHEREFROM_ENTRY))


def _pre_fix_alloc(source: str) -> str:
    return _pre_fix(source, "allocationcounter",
                    [ALLOC_CURRENT_ENTRY, ALLOC_OTHER_ENTRY],
                    lambda s: (_fix_predicate_handler(s, ALLOC_CURRENT_ENTRY)
                               and _fix_predicate_handler(s, ALLOC_OTHER_ENTRY)))


def _markers_for(family: str, op: str, mark: str,
                 want_args: int, want_results: int) -> tuple[list[str], ...]:
    """(valid markers, arity markers, null markers, slot markers, audit)."""
    valid = ["ok w207-%s-%s-valid" % (family, op),
             "ok w207-%s-%s-verify" % (family, op),
             "ok w207-%s-%s-target" % (family, op)]
    arity = ["ok w207-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[(want_args, want_results)]]
    nulls = ["ok w207-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots = ["ok w207-%s-slot-%s-%s" % (family, op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if want_results > 0:
        slots.append("ok w207-%s-slot-%s-negR" % (family, op))
    audit = ["ok w207-%s-audit-%s" % (family, op)]
    return valid, arity, nulls, slots, audit


def _all_markers() -> tuple[list[str], list[str], list[str], list[str]]:
    valid: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    audits: list[str] = []
    for family, op, _mark, wa, wr, _o, _m, _d, _s in PLAIN_ROWS:
        v, a, n, s, u = _markers_for(family, op, _mark, wa, wr)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s)
        audits.extend(u)
    return valid, arity, adverse, audits


def _stub_markers() -> tuple[list[str], list[str]]:
    audits = ["ok w207-stub-audit-%s" % op for _fam, op in STUB_ROWS]
    nulls = ["ok w207-handler-null-%s" % op for _fam, op in STUB_ROWS]
    return audits, nulls


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class ClosureCcsCharFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in OWNED:
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_emitter_guards_present(self) -> None:
        cases = (
            (BACOPY_FAMILY, "bytearrayaddrcopy", EMITTER_NULL_GUARD),
            (WIDE_FAMILY, "widechar", WIDE_NULL_GUARD),
            (WRITEWIDE_FAMILY, "writewidechar", WIDE_NULL_GUARD),
            (CCS_FAMILY, "ccs", CCS_NULL_GUARD),
        )
        for path, fam, null_guard in cases:
            with self.subTest(family=fam):
                text = path.read_text(encoding="utf-8")
                self.assertIn(null_guard, text)
                self.assertIn(SLOT_CALL, text)
                self.assertIn(
                    "private static IllegalArgumentException refuseSlot(", text)
                self.assertIn(
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    text)
                self.assertIn(
                    "return slots == null ? -1 : slots.length;", text)
                self.assertIn(
                    "private static final int MAX_LOCAL = 0xFFFF;", text)
                self.assertIn("Objects.requireNonNull(body", text)
                self.assertIn("Note [W207-01", text)

    def test_handler_guards_present(self) -> None:
        cases = (
            (UNPACK_FAMILY, "unpackclosure", UNPACK_ENTRY),
            (WHEREFROM_FAMILY, "wherefrom", WHEREFROM_ENTRY),
            (CCS_FAMILY, "ccs", CCS_HANDLER_ENTRY),
            (ALLOC_FAMILY, "allocationcounter", ALLOC_CURRENT_ENTRY),
        )
        for path, fam, entry in cases:
            with self.subTest(family=fam):
                text = path.read_text(encoding="utf-8")
                self.assertIn(entry, text)
                self.assertIn(
                    "private static final int MAX_LOCAL = 0xFFFF;", text)
                self.assertIn("refuseSlot(", text)
                self.assertIn("handlerArgs(op)", text)
                self.assertIn("Note [W207-01", text)
        alloc = ALLOC_FAMILY.read_text(encoding="utf-8")
        self.assertIn(ALLOC_OTHER_ENTRY, alloc)

    def test_registrations_guarded(self) -> None:
        bacopy = BACOPY_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("toAddr", 4, 0,', bacopy)
        self.assertIn('checked("copyAddrToByteArray#", 4, 0,', bacopy)
        wide = WIDE_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(spec.op(), 2, 1,", wide)
        writewide = WRITEWIDE_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(spec.op(), 3, 0,", writewide)
        ccs = CCS_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("getCurrentCCS#"', ccs)
        self.assertIn('checked("getCCSOf#"', ccs)
        # Codegen-owned stubs keep their exact refusal contract.
        for path, op in ((UNPACK_FAMILY, "unpackClosure#"),
                         (WHEREFROM_FAMILY, "whereFrom#"),
                         (CCS_FAMILY, "clearCCS#")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("must be emitted by Codegen", text,
                          "%s lost the stub contract" % op)

    def test_no_benchmark_special_casing(self) -> None:
        for path in OWNED:
            code = _code_without_comments(path).lower()
            for token in ("w207", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, synthesis, red legs, green legs).
REPLAYS = (
    (BACOPY_FAMILY, "ByteArrayAddrCopyFamily.java", _pre_fix_bacopy, (
        "NOT OK w207-bytearrayaddrcopy-null-copyByteArrayToAddr#-a",
        "NOT OK w207-bytearrayaddrcopy-slot-copyByteArrayToAddr#-neg0",
        "NOT OK w207-bytearrayaddrcopy-slot-copyByteArrayToAddr#-maxN"), (
        "ok w207-bytearrayaddrcopy-arity-copyByteArrayToAddr#-3x0",
        "ok w207-bytearrayaddrcopy-audit-copyByteArrayToAddr#",)),
    (WIDE_FAMILY, "WideCharFamily.java", _pre_fix_wide, (
        "NOT OK w207-widechar-null-readWideCharOffAddr#-a",
        "NOT OK w207-widechar-slot-readWideCharOffAddr#-neg0",
        "NOT OK w207-widechar-slot-readWideCharOffAddr#-negR"), (
        "ok w207-widechar-arity-readWideCharOffAddr#-0x0",
        "ok w207-widechar-audit-readWideCharOffAddr#",)),
    (WRITEWIDE_FAMILY, "WriteWideCharFamily.java", _pre_fix_writewide, (
        "NOT OK w207-writewidechar-null-writeWideCharOffAddr#-a",
        "NOT OK w207-writewidechar-slot-writeWideCharOffAddr#-neg0"), (
        "ok w207-writewidechar-arity-writeWideCharOffAddr#-0x0",
        "ok w207-writewidechar-audit-writeWideCharOffAddr#",)),
    (CCS_FAMILY, "CcsFamily.java", _pre_fix_ccs, (
        "NOT OK w207-ccs-null-getCurrentCCS#-a",
        "NOT OK w207-ccs-slot-getCurrentCCS#-neg0",
        "NOT OK w207-handler-null-clearCCS#"), (
        "ok w207-ccs-arity-getCurrentCCS#-0x0",
        "ok w207-stub-audit-clearCCS#")),
    (UNPACK_FAMILY, "UnpackClosureFamily.java", _pre_fix_unpack, (
        "NOT OK w207-handler-null-unpackClosure#",), (
        "ok w207-stub-audit-unpackClosure#",)),
    (WHEREFROM_FAMILY, "WhereFromFamily.java", _pre_fix_wherefrom, (
        "NOT OK w207-handler-null-whereFrom#",), (
        "ok w207-stub-audit-whereFrom#",)),
    (ALLOC_FAMILY, "AllocationCounterFamily.java", _pre_fix_alloc, (
        "NOT OK w207-handler-null-setThreadAllocationCounter#",
        "NOT OK w207-handler-null-setOtherThreadAllocationCounter#"), (
        "ok w207-stub-audit-setThreadAllocationCounter#",
        "ok w207-stub-audit-setOtherThreadAllocationCounter#")),
)


class ClosureCcsCharRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (BACOPY_FAMILY,
             lambda s: _fix_predicate_emitter(s, EMITTER_NULL_GUARD),
             _pre_fix_bacopy),
            (WIDE_FAMILY,
             lambda s: _fix_predicate_emitter(s, WIDE_NULL_GUARD),
             _pre_fix_wide),
            (WRITEWIDE_FAMILY,
             lambda s: _fix_predicate_emitter(s, WIDE_NULL_GUARD),
             _pre_fix_writewide),
            (CCS_FAMILY,
             lambda s: (_fix_predicate_emitter(s, CCS_NULL_GUARD)
                        and _fix_predicate_handler(s, CCS_HANDLER_ENTRY)),
             _pre_fix_ccs),
            (UNPACK_FAMILY,
             lambda s: _fix_predicate_handler(s, UNPACK_ENTRY),
             _pre_fix_unpack),
            (WHEREFROM_FAMILY,
             lambda s: _fix_predicate_handler(s, WHEREFROM_ENTRY),
             _pre_fix_wherefrom),
            (ALLOC_FAMILY,
             lambda s: (_fix_predicate_handler(s, ALLOC_CURRENT_ENTRY)
                        and _fix_predicate_handler(s, ALLOC_OTHER_ENTRY)),
             _pre_fix_alloc),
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
        self.assertIn("w207-closure-ccs-char-driver PASS", out)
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


class ClosureCcsCharPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse, _audits = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("ok w207-rows-registered", out)
        self.assertIn("ok w207-stubs-registered", out)
        self.assertIn("w207-closure-ccs-char-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_stubs_and_handlers_registered(self) -> None:
        out = _green_out()
        audits, nulls = _stub_markers()
        for marker in audits + nulls:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w207-closure-ccs-char-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


class ClosureCcsCharNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse, audits = _all_markers()
        for marker in arity + adverse + audits:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w207-closure-ccs-char-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
