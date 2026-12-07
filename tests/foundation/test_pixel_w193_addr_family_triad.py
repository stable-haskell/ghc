# SPDX-License-Identifier: Apache-2.0
"""Pixel W193 addr-family emitter edge-case triad.

Hardens the four ``addr*`` compiler primop families (``AddrAddFamily``,
``AddrCopyFamily``, ``AddrPointerFamily``, ``OffAddrFamily``): every plain
emitter now fails closed on a null builder/slot array, an off-arity slot
array, and a negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is
``u2``) slot value, with an op-attributed ``IllegalArgumentException``
instead of a bare ``NullPointerException``, the JVM's own bounds refusal,
or a silently emitted corrupt classfile.

Pre-fix defects (one per family, all in the owned ``checked`` path):

* ``AddrAddFamily`` had no guard at all: ``plusAddr#``/``minusAddr#``/
  ``remAddr#`` dereferenced the slot arrays raw, so a null array escaped
  as ``NullPointerException``, a short array as
  ``ArrayIndexOutOfBoundsException``, a long array was silently admitted,
  and a negative slot value was silently emitted.
* ``AddrCopyFamily`` guarded arity only: null arrays still escaped as the
  raw ``NullPointerException`` and negative slot values were silently
  emitted (the length word itself is a runtime value and stays refused
  inside ``AddrCopyOps.copyImpl``: negative length, overflow-checked
  length, end-exact/past-end span gates).
* ``AddrPointerFamily`` had no guard at all (same four failure modes as
  ``addradd``); the 8-byte index scaling and the full-span check stay
  inside ``Addr.readAddrOff``.
* ``OffAddrFamily`` guarded null/arity but admitted any slot value, so a
  negative local index was silently emitted; negative/overflowing offsets
  and out-of-span element indexes stay refused at runtime inside ``Addr``
  (overflow-checked index scaling plus FFM span faults).

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)`` wrapper
on every row plus a ``checkSlots`` value gate behind the existing arity
gate (precedence: null, arity, slot values, emit). The emitter pins the
exact RTS entry target per op, so the runtime-refusal audit above stays
bound to the emitted call. Valid arities with in-bounds slots emit
byte-identical bodies; the ``w189`` offaddr pins (lane labels, null/arity
texts, ``OffAddrCheck``) are undisturbed.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null arrays escape raw, short arrays escape the JVM's own
  refusal, negative slots get silently emitted) while the fixed tree is
  green.
* positive (+): every registered emitter (24 rows) emits its valid shape,
  the emitted class verifies clean, and the single emitted call targets
  the audited RTS entry with the frozen descriptor.
* negative (-): off-arity shapes, null builder/slots, negative slots, and
  past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all
  refuse with the op-attributed text, deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux
(``sys.platform.startswith('linux')`` needs no branch here); classpaths
use ``os.pathsep`` so the harness runs under ``nix develop --offline``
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

ADD_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrAddFamily.java"
COPY_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrCopyFamily.java"
PTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrPointerFamily.java"
OFF_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java"

# (family, op, refusal mark, kind) in probe emission order.
# kind: REF = (Object,long)->Addr, LONG = (Object,long)->long,
#       MINUS = (Object,Object)->long, WRITE = (Object,long,long)->void,
#       COPY = (Object,Object,long)->void.
ROWS: tuple[tuple[str, str, str, str], ...] = (
    ("addradd", "plusAddr#", "plusAddr#", "REF"),
    ("addradd", "minusAddr#", "minusAddr#", "MINUS"),
    ("addradd", "remAddr#", "remAddr#", "LONG"),
    ("addrcopy", "copyAddrToAddr#", "copyAddrToAddr#", "COPY"),
    ("addrcopy", "copyAddrToAddrNonOverlapping#",
     "copyAddrToAddrNonOverlapping#", "COPY"),
    ("addrpointer", "readAddrOffAddr#", "readAddrOffAddr#", "REF"),
    ("offaddr", "readInt8OffAddr#", "read:int8", "LONG"),
    ("offaddr", "writeInt8OffAddr#", "write:int8", "WRITE"),
    ("offaddr", "readCharOffAddr#", "read:char", "LONG"),
    ("offaddr", "writeCharOffAddr#", "write:int8", "WRITE"),
    ("offaddr", "readWord8OffAddrAsChar#", "read:char", "LONG"),
    ("offaddr", "writeWord8OffAddrAsChar#", "write:int8", "WRITE"),
    ("offaddr", "readInt32OffAddr#", "read:wide-sign", "LONG"),
    ("offaddr", "readWord32OffAddr#", "read:wide-pass", "LONG"),
    ("offaddr", "writeInt32OffAddr#", "write:wide", "WRITE"),
    ("offaddr", "writeWord32OffAddr#", "write:wide", "WRITE"),
    ("offaddr", "readFloatOffAddr#", "read:wide-pass", "LONG"),
    ("offaddr", "writeFloatOffAddr#", "write:wide", "WRITE"),
    ("offaddr", "indexInt8OffAddr#", "read:int8", "LONG"),
    ("offaddr", "indexWord8OffAddr#", "read:char", "LONG"),
    ("offaddr", "indexWord8OffAddrAsChar#", "read:char", "LONG"),
    ("offaddr", "indexInt32OffAddr#", "read:wide-sign", "LONG"),
    ("offaddr", "indexWord32OffAddr#", "read:wide-pass", "LONG"),
    ("offaddr", "indexFloatOffAddr#", "read:wide-pass", "LONG"),
)

WANT_SHAPE = {"REF": (2, 1), "LONG": (2, 1), "MINUS": (2, 1),
              "WRITE": (3, 0), "COPY": (3, 0)}

BAD_SHAPES = {
    "REF": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "LONG": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "MINUS": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "WRITE": ((0, 0), (2, 0), (4, 0), (3, 1)),
    "COPY": ((0, 0), (2, 0), (4, 0), (3, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W193AddrFamilyProbe"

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

public final class W193AddrFamilyProbe {
  private W193AddrFamilyProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { READ_REF, READ_LONG, MINUS, WRITE, COPY }

  private record Row(String family, String op, String mark, Kind kind,
      String owner, String method, String desc, boolean isStatic) {}

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static final List<Row> ROWS = List.of(
      new Row("addradd", "plusAddr#", "plusAddr#", Kind.READ_REF,
          "ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;", false),
      new Row("addradd", "minusAddr#", "minusAddr#", Kind.MINUS,
          "ghcjvm/rts/Addr", "minusCarrier",
          "(Ljava/lang/Object;Ljava/lang/Object;)J", true),
      new Row("addradd", "remAddr#", "remAddr#", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "rem", "(J)J", false),
      new Row("addrcopy", "copyAddrToAddr#", "copyAddrToAddr#", Kind.COPY,
          "ghcjvm/rts/AddrCopyOps", "copy",
          "(Ljava/lang/Object;Ljava/lang/Object;J)V", true),
      new Row("addrcopy", "copyAddrToAddrNonOverlapping#",
          "copyAddrToAddrNonOverlapping#", Kind.COPY,
          "ghcjvm/rts/AddrCopyOps", "copyNonOverlapping",
          "(Ljava/lang/Object;Ljava/lang/Object;J)V", true),
      new Row("addrpointer", "readAddrOffAddr#", "readAddrOffAddr#",
          Kind.READ_REF, "ghcjvm/rts/Addr", "readAddrOff",
          "(J)Lghcjvm/rts/Addr;", false),
      new Row("offaddr", "readInt8OffAddr#", "read:int8", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "writeInt8OffAddr#", "write:int8", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", false),
      new Row("offaddr", "readCharOffAddr#", "read:char", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "writeCharOffAddr#", "write:int8", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", false),
      new Row("offaddr", "readWord8OffAddrAsChar#", "read:char",
          Kind.READ_LONG, "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "writeWord8OffAddrAsChar#", "write:int8", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", false),
      new Row("offaddr", "readInt32OffAddr#", "read:wide-sign", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr", "readWord32OffAddr#", "read:wide-pass", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr", "writeInt32OffAddr#", "write:wide", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", false),
      new Row("offaddr", "writeWord32OffAddr#", "write:wide", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", false),
      new Row("offaddr", "readFloatOffAddr#", "read:wide-pass", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr", "writeFloatOffAddr#", "write:wide", Kind.WRITE,
          "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", false),
      new Row("offaddr", "indexInt8OffAddr#", "read:int8", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "indexWord8OffAddr#", "read:char", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "indexWord8OffAddrAsChar#", "read:char",
          Kind.READ_LONG, "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false),
      new Row("offaddr", "indexInt32OffAddr#", "read:wide-sign", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr", "indexWord32OffAddr#", "read:wide-pass",
          Kind.READ_LONG, "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr", "indexFloatOffAddr#", "read:wide-pass", Kind.READ_LONG,
          "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "addradd" -> new AddrAddFamily().emitters().get(row.op());
      case "addrcopy" -> new AddrCopyFamily().emitters().get(row.op());
      case "addrpointer" -> new AddrPointerFamily().emitters().get(row.op());
      default -> new OffAddrFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case READ_REF, READ_LONG, MINUS -> new int[] {0, 1};
      case WRITE -> new int[] {0, 1, 3};
      case COPY -> new int[] {0, 1, 2};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case READ_REF, READ_LONG -> new int[] {3};
      case MINUS -> new int[] {2};
      case WRITE, COPY -> new int[0];
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case READ_REF -> MethodTypeDesc.of(
          CD_ADDR, ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case READ_LONG -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case MINUS -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case WRITE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case COPY -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long);
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w193.Stub");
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

  private static void expectRefusal(
      String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case READ_REF, READ_LONG, MINUS ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case WRITE, COPY -> new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w193.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", "").replace(":", "_"), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case READ_REF -> {
              cb.aload(3);
              cb.areturn();
            }
            case READ_LONG -> {
              cb.lload(3);
              cb.lreturn();
            }
            case MINUS -> {
              cb.lload(2);
              cb.lreturn();
            }
            case WRITE, COPY -> cb.return_();
          }
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w193-" + row.family() + "-" + row.op();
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
      expectRefusal("w193-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w193-" + row.family() + "-null-" + row.op() + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.kind())), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.kind()), null), row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w193-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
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
    }
    check("w193-rows-registered", seen.size() == 24, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w193-addr-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w193-addr-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w193-addr-"))
    (tmp / "W193AddrFamilyProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W193AddrFamilyProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w193-addr-red-"))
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
FIXED_FULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
"""

FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"


def _fix_predicate(source: str, full: bool) -> bool:
    """True when the null-guard and slot-gate calls are present."""
    has_slot = FIXED_SLOT_CALL in source
    if full:
        return (FIXED_NULL_GUARD in source
                and "throw refuseArity(op, a.length" in source
                and has_slot
                and "private static IllegalArgumentException refuseSlot("
                in source)
    return ("throw refuseNullSlots(op, wantArgs, wantResults);" in source
            and has_slot)


def _pre_fix(source: str, name: str, spans: list[str], full: bool) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate(replay, full):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_addr(source: str) -> str:
    """AddrAdd/AddrPointer: drop null, arity, and slot gates (had none)."""
    return _pre_fix(source, "addr", [FIXED_FULL_GUARD], True)


def _pre_fix_copy(source: str) -> str:
    """AddrCopy: drop the null gate and slot gate (arity pre-existed)."""
    return _pre_fix(source, "addrcopy",
                    [FIXED_NULL_GUARD, FIXED_SLOT_CALL], False)


def _pre_fix_off(source: str) -> str:
    """OffAddr: drop only the slot gate (null/arity pre-existed)."""
    return _pre_fix(source, "offaddr", [FIXED_SLOT_CALL], False)


def _markers_for(family: str, op: str, kind: str) -> tuple[list[str], ...]:
    """(valid markers, arity markers, null markers, slot markers)."""
    valid = ["ok w193-%s-%s-valid" % (family, op),
             "ok w193-%s-%s-verify" % (family, op),
             "ok w193-%s-%s-target" % (family, op)]
    arity = ["ok w193-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[kind]]
    nulls = ["ok w193-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots = ["ok w193-%s-slot-%s-%s" % (family, op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if WANT_SHAPE[kind][1] > 0:
        slots.append("ok w193-%s-slot-%s-negR" % (family, op))
    return valid, arity, nulls, slots


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = ["ok w193-rows-registered"]
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, kind in ROWS:
        v, a, n, s = _markers_for(family, op, kind)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s)
    return valid, arity, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class AddrFamilyFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ADD_FAMILY, COPY_FAMILY, PTR_FAMILY, OFF_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((ADD_FAMILY, "addradd"),
                          (COPY_FAMILY, "addrcopy"),
                          (PTR_FAMILY, "addrpointer"),
                          (OFF_FAMILY, "offaddr")):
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

    def test_registrations_checked(self) -> None:
        add = ADD_FAMILY.read_text(encoding="utf-8")
        for op in ("plusAddr#", "minusAddr#", "remAddr#"):
            self.assertIn('checked("%s", 2, 1,' % op, add,
                          "addradd row unwrapped: " + op)
        copy = COPY_FAMILY.read_text(encoding="utf-8")
        for op in ("copyAddrToAddr#", "copyAddrToAddrNonOverlapping#"):
            self.assertIn('copyEmitter("%s"' % op, copy,
                          "addrcopy row missing: " + op)
            self.assertIn("checked(op, 3, 0,", copy,
                          "addrcopy shape changed")
        ptr = PTR_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("readAddrOffAddr#", 2, 1,', ptr,
                      "addrpointer row unwrapped")
        off = OFF_FAMILY.read_text(encoding="utf-8")
        for lane, want in (("read:int8", (2, 1)), ("write:int8", (3, 0)),
                           ("read:wide-sign", (2, 1)),
                           ("read:wide-pass", (2, 1)),
                           ("write:wide", (3, 0)), ("read:char", (2, 1))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          off, "offaddr lane unwrapped: " + lane)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ADD_FAMILY, COPY_FAMILY, PTR_FAMILY, OFF_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w193", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, full-guard?, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (ADD_FAMILY, "AddrAddFamily.java", True, _pre_fix_addr, (
        "NOT OK w193-addradd-null-plusAddr#-a",
        "NOT OK w193-addradd-slot-plusAddr#-neg0",
        "NOT OK w193-addradd-slot-plusAddr#-negR",
        "NOT OK w193-addradd-arity-plusAddr#-1x1"), ()),
    (COPY_FAMILY, "AddrCopyFamily.java", False, _pre_fix_copy, (
        "NOT OK w193-addrcopy-null-copyAddrToAddr#-a",
        "NOT OK w193-addrcopy-slot-copyAddrToAddr#-neg0",
        "NOT OK w193-addrcopy-slot-copyAddrToAddr#-bigN"), (
        "ok w193-addrcopy-arity-copyAddrToAddr#-2x0",)),
    (PTR_FAMILY, "AddrPointerFamily.java", True, _pre_fix_addr, (
        "NOT OK w193-addrpointer-null-readAddrOffAddr#-a",
        "NOT OK w193-addrpointer-slot-readAddrOffAddr#-neg0",
        "NOT OK w193-addrpointer-arity-readAddrOffAddr#-2x2"), ()),
    (OFF_FAMILY, "OffAddrFamily.java", False, _pre_fix_off, (
        "NOT OK w193-offaddr-slot-readInt8OffAddr#-neg0",
        "NOT OK w193-offaddr-slot-writeInt32OffAddr#-bigN"), (
        "ok w193-offaddr-null-readInt8OffAddr#-a",
        "ok w193-offaddr-arity-readInt8OffAddr#-0x0")),
)


class AddrFamilyRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, full, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(_fix_predicate(replay, full),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source, full),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w193-addr-driver PASS", out)
        for path, filename, _full, synth, red_legs, green_legs in REPLAYS:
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


class AddrFamilyPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w193-addr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class AddrFamilyNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w193-addr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

