# SPDX-License-Identifier: Apache-2.0
"""Pixel W193 char-ops emitter + predicate edge-case triad.

Hardens the three ``char`` compiler primop families (``CharFamily``,
``IndexCharFamily``, ``ReadWord8Family``) and the RTS predicate tables
(``CharPredTables``): every plain emitter now fails closed on a null
builder/slot array, an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value with
an op-attributed ``IllegalArgumentException``; every category consult
in ``CharPredTables`` now fails closed on surrogate code units
(``0xD800..0xDFFF``) and out-of-Unicode codepoints (``> 0x10FFFF``)
with ``false`` (no such character), independent of the JDK's
undefined-plane handling.

Pre-fix defects (one per subject, all in the owned guard paths):

* ``CharFamily`` had no guard at all: ``ord#``/``eqChar#``/``neChar#``/
  ``ltChar#``/``leChar#``/``gtChar#``/``geChar#`` dereferenced the slot
  arrays raw, so a null array escaped as ``NullPointerException``, a
  short array as ``ArrayIndexOutOfBoundsException``, a long array was
  silently admitted, and a negative slot value was silently emitted.
* ``IndexCharFamily`` guarded arity only (via the shared SPI helper):
  null arrays still escaped as the raw ``NullPointerException`` and
  negative slot values were silently emitted.
* ``ReadWord8Family`` guarded arity only: null arrays still escaped as
  the raw ``NullPointerException`` and negative slot values were
  silently emitted.
* ``CharPredTables`` answered surrogates and above-maximum codepoints
  correctly only by accident of the JDK's ``CharacterData`` fallback
  (``SURROGATE``/``UNASSIGNED`` match no predicate): no explicit
  scalar-value guard named the contract, so a JDK handling change
  could silently flip a predicate.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper on every emitter row plus a ``checkSlots`` value gate behind
the arity gate (precedence: null, arity, slot values, emit), and an
explicit surrogate range guard behind the above-maximum guard in each
of the five category consults (see ``Note [W193-04 CharPred Scalar
Guards]``). Valid arities with in-bounds slots emit byte-identical
bodies. ``Char#`` itself stays an unchecked word-lane code point
(``chr#`` does no range check; order is unsigned per
``StgToCmm/Prim.hs``); runtime offset/value checks stay inside
``Addr`` (negative/overflowing offsets, out-of-span element indexes,
pure/native carriers) and each emitter pins its exact RTS entry
target so that audit stays bound.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null arrays escape raw, short arrays escape the
  JVM's own refusal, negative slots get silently emitted) while the
  fixed tree is green. The ``CharPredTables`` surrogate guard is
  behavior-preserving (the JDK already answered ``false``), so its
  replay keeps the behavior legs green and fails the guard-presence
  predicate instead: the regression reproducer there is the missing
  explicit guard, not a flipped bit.
* positive (+): every registered emitter (9 rows) emits its valid
  shape, the emitted class verifies clean, and the single emitted call
  (or its deliberate absence for the identity/compare shapes) matches
  the audited target; the predicate oracle pins (Latin-1 table bits,
  ASCII range checks, GHC ``uc <= 0x377`` rule, titlecase, zero-width
  and separator exclusions) all agree.
* negative (-): off-arity shapes, null builder/slots, negative slots,
  and past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``)
  all refuse with the op-attributed text, deterministically, with no
  emission; negative, surrogate, and above-maximum codepoints all
  answer ``false`` across every predicate, including the full
  ``0xD800..0xDFFF`` sweep.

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

CHAR_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "CharFamily.java"
INDEX_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "IndexCharFamily.java"
READW8_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "ReadWord8Family.java"
PRED_TABLES = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CharPredTables.java"

# (family, op, refusal mark, kind) in probe emission order.
# kind: ORD = (long)->long identity, CMP_S = (long,long)->long signed,
#       CMP_U = (long,long)->long unsigned, READ = (Object,long)->long.
ROWS: tuple[tuple[str, str, str, str], ...] = (
    ("char", "ord#", "ord#", "ORD"),
    ("char", "eqChar#", "eqChar#", "CMP_S"),
    ("char", "neChar#", "neChar#", "CMP_S"),
    ("char", "ltChar#", "ltChar#", "CMP_U"),
    ("char", "leChar#", "leChar#", "CMP_U"),
    ("char", "gtChar#", "gtChar#", "CMP_U"),
    ("char", "geChar#", "geChar#", "CMP_U"),
    ("indexchar", "indexCharOffAddr#", "indexCharOffAddr#", "READ"),
    ("readword8", "readWord8OffAddr#", "readWord8OffAddr#", "READ"),
)

WANT_SHAPE = {"ORD": (1, 1), "CMP_S": (2, 1), "CMP_U": (2, 1), "READ": (2, 1)}

BAD_SHAPES = {
    "ORD": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "CMP_S": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "CMP_U": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "READ": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
}

# (predicate, codepoint) expected-true oracle pins: Latin-1 table bits,
# ASCII range checks, GHC uc <= 0x377 rule, titlecase U+01C5, No U+00B2.
PRED_TRUE: tuple[tuple[str, int], ...] = (
    ("isAscii", 0x00), ("isAscii", 0x41), ("isAscii", 0x7F),
    ("isDigit", 0x35), ("isOctDigit", 0x37), ("isHexDigit", 0x46),
    ("isHexDigit", 0x66), ("isHexDigit", 0x39),
    ("isSpace", 0x20), ("isSpace", 0x09), ("isSpace", 0x0D),
    ("isSpace", 0xA0),
    ("isUpper", 0x41), ("isUpper", 0xC0), ("isUpper", 0x1C5),
    ("isLower", 0x61), ("isLower", 0xE0), ("isLower", 0xB5),
    ("isAlpha", 0x5A), ("isAlpha", 0xB5), ("isAlpha", 0x3B1),
    ("isAlphaNum", 0x39), ("isAlphaNum", 0xB2), ("isAlphaNum", 0x41),
)

# (predicate, codepoint) expected-false pins: negatives, surrogates,
# above-maximum, plus separator/zero-width exclusions and lane sanity.
PRED_FALSE: tuple[tuple[str, int], ...] = (
    ("isAscii", 0x80), ("isAscii", -1), ("isAscii", 0xD800),
    ("isAscii", 0x110000),
    ("isDigit", 0x61), ("isDigit", -5), ("isDigit", 0xD800),
    ("isOctDigit", 0x38), ("isOctDigit", -1),
    ("isHexDigit", 0x67), ("isHexDigit", 0x100), ("isHexDigit", -1),
    ("isSpace", 0x200B), ("isSpace", 0x2028), ("isSpace", 0x2029),
    ("isSpace", 0xD800), ("isSpace", 0xDFFF), ("isSpace", 0x110000),
    ("isSpace", -1), ("isSpace", 0x10FFFF),
    ("isUpper", 0x61), ("isUpper", 0xD834), ("isUpper", 0x110000),
    ("isUpper", -1),
    ("isLower", 0x41), ("isLower", 0xD800), ("isLower", 0x110000),
    ("isLower", -1),
    ("isAlpha", 0x35), ("isAlpha", 0xD800), ("isAlpha", 0xDFFF),
    ("isAlpha", 0x110000), ("isAlpha", -1),
    ("isAlphaNum", 0x20), ("isAlphaNum", 0xD800), ("isAlphaNum", 0x110000),
    ("isAlphaNum", -1),
)

PROBE_MAIN = "ghcjvm.compiler.W193CharOpsProbe"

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

public final class W193CharOpsProbe {
  private W193CharOpsProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { ORD, CMP_S, CMP_U, READ }

  private record Row(String family, String op, String mark, Kind kind,
      String owner, String method, String desc, boolean isStatic) {}

  private static final List<Row> ROWS = List.of(
      new Row("char", "ord#", "ord#", Kind.ORD, "", "", "", false),
      new Row("char", "eqChar#", "eqChar#", Kind.CMP_S, "", "", "", false),
      new Row("char", "neChar#", "neChar#", Kind.CMP_S, "", "", "", false),
      new Row("char", "ltChar#", "ltChar#", Kind.CMP_U,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true),
      new Row("char", "leChar#", "leChar#", Kind.CMP_U,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true),
      new Row("char", "gtChar#", "gtChar#", Kind.CMP_U,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true),
      new Row("char", "geChar#", "geChar#", Kind.CMP_U,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true),
      new Row("indexchar", "indexCharOffAddr#", "indexCharOffAddr#",
          Kind.READ, "ghcjvm/rts/Addr", "readCharOff", "(J)C", false),
      new Row("readword8", "readWord8OffAddr#", "readWord8OffAddr#",
          Kind.READ, "ghcjvm/rts/Addr", "readInt8Off", "(J)B", false));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "char" -> new CharFamily().emitters().get(row.op());
      case "indexchar" -> new IndexCharFamily().emitters().get(row.op());
      default -> new ReadWord8Family().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case ORD -> new int[] {0};
      case CMP_S, CMP_U -> new int[] {0, 2};
      case READ -> new int[] {0, 1};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case ORD -> new int[] {2};
      case CMP_S, CMP_U -> new int[] {4};
      case READ -> new int[] {3};
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case ORD -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_long);
      case CMP_S, CMP_U -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case READ -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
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
      case ORD -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case CMP_S, CMP_U, READ ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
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
        "bridge" + row.op().replace("#", ""), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case ORD -> {
              cb.lload(2);
              cb.lreturn();
            }
            case CMP_S, CMP_U -> {
              cb.lload(4);
              cb.lreturn();
            }
            case READ -> {
              cb.lload(3);
              cb.lreturn();
            }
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
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    if (row.kind() == Kind.READ || row.kind() == Kind.CMP_U) {
      List<InvokeInstruction> want = calls.stream()
          .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
          .filter(i -> i.method().name().stringValue().equals(row.method()))
          .toList();
      Opcode wantOp = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
      check(stem + "-target", want.size() == 1 && want.get(0).opcode() == wantOp
          && want.get(0).method().type().stringValue().equals(row.desc()),
          "calls=" + calls.size());
    } else {
      check(stem + "-target", calls.isEmpty(), "calls=" + calls.size());
    }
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
    expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
        row.mark(), "slot index out of bounds");
  }

  private static void predLegs() {
    int[][] yt = {
        {0, 0x00}, {0, 0x41}, {0, 0x7F},
        {1, 0x35}, {2, 0x37}, {3, 0x46},
        {3, 0x66}, {3, 0x39},
        {4, 0x20}, {4, 0x09}, {4, 0x0D},
        {4, 0xA0},
        {5, 0x41}, {5, 0xC0}, {5, 0x1C5},
        {6, 0x61}, {6, 0xE0}, {6, 0xB5},
        {7, 0x5A}, {7, 0xB5}, {7, 0x3B1},
        {8, 0x39}, {8, 0xB2}, {8, 0x41},
    };
    String[] names = {"isAscii", "isDigit", "isOctDigit", "isHexDigit",
        "isSpace", "isUpper", "isLower", "isAlpha", "isAlphaNum"};
    for (int[] pair : yt) {
      String name = names[pair[0]];
      int cp = pair[1];
      check("w193-pred-true-" + name + "-" + cp, pred(name, cp),
          name + "(" + cp + ") was false");
    }
    int[][] nf = {
        {0, 0x80}, {0, -1}, {0, 0xD800},
        {0, 0x110000},
        {1, 0x61}, {1, -5}, {1, 0xD800},
        {2, 0x38}, {2, -1},
        {3, 0x67}, {3, 0x100}, {3, -1},
        {4, 0x200B}, {4, 0x2028}, {4, 0x2029},
        {4, 0xD800}, {4, 0xDFFF}, {4, 0x110000},
        {4, -1}, {4, 0x10FFFF},
        {5, 0x61}, {5, 0xD834}, {5, 0x110000},
        {5, -1},
        {6, 0x41}, {6, 0xD800}, {6, 0x110000},
        {6, -1},
        {7, 0x35}, {7, 0xD800}, {7, 0xDFFF},
        {7, 0x110000}, {7, -1},
        {8, 0x20}, {8, 0xD800}, {8, 0x110000},
        {8, -1},
    };
    for (int[] pair : nf) {
      String name = names[pair[0]];
      int cp = pair[1];
      check("w193-pred-false-" + name + "-" + cp, !pred(name, cp),
          name + "(" + cp + ") was true");
    }
    boolean sweep = true;
    for (int cp = 0xD800; cp <= 0xDFFF && sweep; cp++) {
      sweep = !ghcjvm.rts.CharPredTables.isSpace(cp)
          && !ghcjvm.rts.CharPredTables.isUpper(cp)
          && !ghcjvm.rts.CharPredTables.isLower(cp)
          && !ghcjvm.rts.CharPredTables.isAlpha(cp)
          && !ghcjvm.rts.CharPredTables.isAlphaNum(cp);
    }
    check("w193-pred-surrogate-sweep", sweep, "surrogate answered true");
  }

  private static boolean pred(String name, int cp) {
    return switch (name) {
      case "isAscii" -> ghcjvm.rts.CharPredTables.isAscii(cp);
      case "isDigit" -> ghcjvm.rts.CharPredTables.isDigit(cp);
      case "isOctDigit" -> ghcjvm.rts.CharPredTables.isOctDigit(cp);
      case "isHexDigit" -> ghcjvm.rts.CharPredTables.isHexDigit(cp);
      case "isSpace" -> ghcjvm.rts.CharPredTables.isSpace(cp);
      case "isUpper" -> ghcjvm.rts.CharPredTables.isUpper(cp);
      case "isLower" -> ghcjvm.rts.CharPredTables.isLower(cp);
      case "isAlpha" -> ghcjvm.rts.CharPredTables.isAlpha(cp);
      case "isAlphaNum" -> ghcjvm.rts.CharPredTables.isAlphaNum(cp);
      default -> throw new AssertionError("unknown predicate " + name);
    };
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
    check("w193-rows-registered", seen.size() == 9, "seen=" + seen.size());
    predLegs();
    if (failures != 0) {
      System.out.println("w193-charops-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w193-charops-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w193-charops-"))
    (tmp / "W193CharOpsProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W193CharOpsProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w193-charops-red-"))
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

FIXED_SURROGATE_GUARD = """\
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
"""


def _fix_predicate_emitter(source: str, full: bool) -> bool:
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


def _fix_predicate_pred(source: str) -> bool:
    """True when the explicit surrogate guard names the contract."""
    return (source.count(FIXED_SURROGATE_GUARD) >= 5
            and "Note [W193-04 CharPred Scalar Guards]" in source
            and "Integer.compareUnsigned(cp, 0x10FFFF) > 0" in source)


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


def _pre_fix_char(source: str) -> str:
    """CharFamily: drop null, arity, and slot gates (had none)."""
    return _pre_fix(source, "char", [FIXED_FULL_GUARD],
                    lambda s: _fix_predicate_emitter(s, True))


def _pre_fix_partial(source: str) -> str:
    """IndexChar/ReadWord8: drop the null gate and slot gate (arity kept)."""
    return _pre_fix(source, "partial", [FIXED_NULL_GUARD, FIXED_SLOT_CALL],
                    lambda s: _fix_predicate_emitter(s, False))


def _pre_fix_pred(source: str) -> str:
    """CharPredTables: drop one surrogate guard (behavior-preserving)."""
    return _pre_fix(source, "pred", [FIXED_SURROGATE_GUARD],
                    _fix_predicate_pred)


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
             for attack in ("neg0", "min0", "bigN", "maxN", "negR")]
    return valid, arity, nulls, slots


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, kind in ROWS:
        v, a, n, s = _markers_for(family, op, kind)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s)
    return valid, arity, adverse


def _pred_markers() -> tuple[list[str], list[str]]:
    true = ["ok w193-pred-true-%s-%d" % (name, cp)
            for name, cp in PRED_TRUE]
    false = ["ok w193-pred-false-%s-%d" % (name, cp)
             for name, cp in PRED_FALSE]
    false.append("ok w193-pred-surrogate-sweep")
    return true, false


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class CharOpsFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (CHAR_FAMILY, INDEX_FAMILY, READW8_FAMILY, PRED_TABLES):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((CHAR_FAMILY, "char"),
                          (INDEX_FAMILY, "indexchar"),
                          (READW8_FAMILY, "readword8")):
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
        char = CHAR_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("ord#", 1, 1,', char,
                      "char ord# row unwrapped")
        # The six relations share one indexed row loop over row.name().
        self.assertIn("checked(\n              row.name(),\n              2,\n              1,",
                      char,
                      "char relation rows unwrapped")
        index = INDEX_FAMILY.read_text(encoding="utf-8")
        self.assertIn('out.put(op, checked(op, 2, 1,', index,
                      "indexchar row unwrapped")
        readw8 = READW8_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("readWord8OffAddr#", 2, 1,', readw8,
                      "readword8 row unwrapped")

    def test_pred_guards_present(self) -> None:
        text = PRED_TABLES.read_text(encoding="utf-8")
        self.assertGreaterEqual(text.count(FIXED_SURROGATE_GUARD), 5,
                                "surrogate guard must cover all 5 consults")
        self.assertIn("Note [W193-04 CharPred Scalar Guards]", text)
        self.assertIn("Integer.compareUnsigned(cp, 0x10FFFF) > 0", text)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (CHAR_FAMILY, INDEX_FAMILY, READW8_FAMILY, PRED_TABLES):
            code = _code_without_comments(path).lower()
            for token in ("w193", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


# (source path, overlay filename, synthesis, expect_red, red legs,
#  legs that stay green on the replay).
REPLAYS = (
    (CHAR_FAMILY, "CharFamily.java", _pre_fix_char, True, (
        "NOT OK w193-char-null-ord#-a",
        "NOT OK w193-char-slot-ord#-neg0",
        "NOT OK w193-char-slot-ord#-negR",
        "NOT OK w193-char-arity-eqChar#-1x1"), ()),
    (INDEX_FAMILY, "IndexCharFamily.java", _pre_fix_partial, True, (
        "NOT OK w193-indexchar-null-indexCharOffAddr#-a",
        "NOT OK w193-indexchar-slot-indexCharOffAddr#-neg0",
        "NOT OK w193-indexchar-slot-indexCharOffAddr#-negR"), (
        "ok w193-indexchar-arity-indexCharOffAddr#-0x0",)),
    (READW8_FAMILY, "ReadWord8Family.java", _pre_fix_partial, True, (
        "NOT OK w193-readword8-null-readWord8OffAddr#-a",
        "NOT OK w193-readword8-slot-readWord8OffAddr#-neg0",
        "NOT OK w193-readword8-slot-readWord8OffAddr#-bigN"), (
        "ok w193-readword8-arity-readWord8OffAddr#-0x0",)),
    (PRED_TABLES, "CharPredTables.java", _pre_fix_pred, False, (), (
        "ok w193-pred-false-isSpace-55296",
        "ok w193-pred-surrogate-sweep")),
)


class CharOpsRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (CHAR_FAMILY, lambda s: _fix_predicate_emitter(s, True),
             _pre_fix_char),
            (INDEX_FAMILY, lambda s: _fix_predicate_emitter(s, False),
             _pre_fix_partial),
            (READW8_FAMILY, lambda s: _fix_predicate_emitter(s, False),
             _pre_fix_partial),
            (PRED_TABLES, _fix_predicate_pred, _pre_fix_pred),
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
        self.assertIn("w193-charops-driver PASS", out)
        for path, filename, synth, expect_red, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                if expect_red:
                    self.assertNotEqual(
                        proc.returncode, 0,
                        "pre-fix %s overlay must fail:\\n%s" % (filename, red))
                    for leg in red_legs:
                        self.assertIn(leg, red,
                                      "pre-fix leg not red: %s\\n%s" % (leg, red))
                else:
                    # Behavior-preserving surrogate guard: the replay keeps
                    # the behavior legs green; the regression reproducer is
                    # the missing explicit guard (see test_fix_predicates).
                    self.assertEqual(
                        proc.returncode, 0,
                        "behavior-preserving %s replay must stay green:\\n%s"
                        % (filename, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\\n%s"
                                  % (leg, red))


class CharOpsPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("ok w193-rows-registered", out)
        self.assertIn("w193-charops-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_predicate_oracle_agrees(self) -> None:
        out = _green_out()
        true, false = _pred_markers()
        for marker in true + false:
            self.assertIn(marker, out,
                          "predicate leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w193-charops-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


class CharOpsNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w193-charops-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

