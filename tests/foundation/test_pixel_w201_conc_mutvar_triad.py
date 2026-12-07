# SPDX-License-Identifier: Apache-2.0
"""Pixel W201 concurrency/fork-delay edge-case triad.

Audits the four concurrency compiler primop families owned by this slice
(``ConcurrencyFamily``, ``ForkFamily``, ``MutVarFamily``,
``FdWaitFamily``) for ``concurrent/should_run`` and ``rts`` parity: every
plain emitter fails closed on a null builder/slot array, an off-arity
slot array, and a negative or past-limit (``> 0xFFFF``, JVMS
``max_locals`` is ``u2``) slot value with an op-attributed
``IllegalArgumentException`` instead of a bare ``NullPointerException``,
the JVM's own bounds refusal, or a silently emitted corrupt classfile.
The three blocking lanes (``yield#``, ``waitRead#``, ``waitWrite#``)
keep their exact Codegen-ownership refusal (``CatchStmFamily`` /
``DelayFamily`` parity): the null/arity/slot gates run first so direct
emitter misuse is attributed, only the exact-shape call reaches the
``IllegalStateException`` owner message, and the audit probe
``(null, [], [])`` still reaches the owner message
(``CompilerFamiliesAuditCheck.registries()`` parity).

Pre-fix defects (one per blocking family; the plain families were
already hardened by the W194 slice and are pinned here):

* ``ConcurrencyFamily`` exposed a bare refusing ``yield#`` lambda: null
  carriers escaped as the raw ``NullPointerException`` and every
  off-arity shape reported only the owner refusal with no arity signal.
* ``FdWaitFamily`` exposed bare refusing ``waitRead#``/``waitWrite#``
  lambdas: same missing null/arity/slot attribution (negative fd slots
  reached the owner stub unattributed).
* ``ForkFamily`` / ``MutVarFamily`` already carried the full
  null/arity/slot gates (W194): pinned unchanged, including the exact
  ``ForkOps`` / ``MutVar`` / ``Thunk`` entry targets and unsigned
  ``forkOn#`` CPU reduction inside ``ForkOps``.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper with the audit-probe passthrough plus a ``checkSlots`` value
gate behind the arity gate on both blocking families (precedence:
probe, null, arity, slot values, emit/owner). Valid arities emit
byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the new guard registrations are present now and absent at
  the pre-fix parent, the unguarded bare-stub registrations are gone,
  and pre-fix overlays (``checked`` wrapper excised, still compiling)
  go red on the new null/arity/slot legs while owner and valid legs
  stay green.
* positive (+): every plain emitter (10 rows) emits its valid shape,
  the emitted class verifies clean, and the single emitted call targets
  the audited RTS entry with the frozen descriptor; every blocking lane
  (3 rows) refuses the exact shape and the audit probe with the owner
  message; every pinned slot count equals the live Spec slot count and
  every handler arity equals the live Spec arity.
* negative (-): off-arity shapes, null builders/slots, negative slots,
  and past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``)
  all refuse with the op-attributed text, deterministically, with no
  emission.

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
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

CONC_FAMILY = COMP / "ConcurrencyFamily.java"
FORK_FAMILY = COMP / "ForkFamily.java"
MUTVAR_FAMILY = COMP / "MutVarFamily.java"
FDWAIT_FAMILY = COMP / "FdWaitFamily.java"
PRIMOPS = COMP / "Primops.java"

FORK_OPS = RTS / "ForkOps.java"
MUTVAR_RTS = RTS / "MutVar.java"
FDWAIT_OPS = RTS / "FdWaitOps.java"
THUNK_RTS = RTS / "Thunk.java"

# (family, op, refusal mark, shape class, blocking-Codegen-owned?).
# Shapes: R00=(0,0) R11=(1,1) R20=(2,0) R32=(3,2) R21=(2,1) R22=(2,2)
#         R10=(1,0).
ROWS: tuple[tuple[str, str, str, str, bool], ...] = (
    ("conc", "yield#", "yield#", "R00", True),
    ("fork", "fork#", "fork#", "R11", False),
    ("fork", "forkOn#", "forkOn#", "R21O", False),
    ("mutvar", "newMutVar#", "newMutVar#", "R11", False),
    ("mutvar", "readMutVar#", "readMutVar#", "R11", False),
    ("mutvar", "writeMutVar#", "writeMutVar#", "R20", False),
    ("mutvar", "casMutVar#", "casMutVar#", "R32", False),
    ("mutvar", "reallyUnsafePtrEquality#", "reallyUnsafePtrEquality#",
     "R21", False),
    ("mutvar", "atomicSwapMutVar#", "atomicSwapMutVar#", "R21", False),
    ("mutvar", "atomicModifyMutVar2#", "atomicModifyMutVar2#", "R22", False),
    ("mutvar", "atomicModifyMutVar_#", "atomicModifyMutVar_#", "R22", False),
    ("wait", "waitRead#", "waitRead#", "R10", True),
    ("wait", "waitWrite#", "waitWrite#", "R10", True),
)

WANT_SHAPE = {"R00": (0, 0), "R11": (1, 1), "R20": (2, 0), "R32": (3, 2),
              "R21": (2, 1), "R22": (2, 2), "R10": (1, 0), "R21O": (2, 1)}

BAD_SHAPES = {
    "R00": ((1, 0), (0, 1), (1, 1)),
    "R11": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "R20": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "R32": ((0, 0), (2, 2), (3, 1), (3, 3), (4, 2)),
    "R21": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "R22": ((0, 0), (1, 1), (2, 1), (2, 3), (3, 2)),
    "R10": ((0, 0), (0, 1), (2, 0), (1, 1)),
    "R21O": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W201ConcMutvarProbe"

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

public final class W201ConcMutvarProbe {
  private W201ConcMutvarProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum SC { R00, R11, R20, R32, R21, R22, R10, R21O }
  private enum BK { Z, O, OO, OOO, OF, OFO, OFLO }

  private record Row(String family, String op, String mark, SC sc, BK bk,
      String owner, String method, String desc, String opcode, int calls,
      boolean blocking) {}

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static final List<Row> ROWS = List.of(
      new Row("conc", "yield#", "yield#", SC.R00, BK.Z,
          "", "", "", "", 0, true),
      new Row("fork", "fork#", "fork#", SC.R11, BK.OF,
          "ghcjvm/rts/ForkOps", "fork",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;",
          "STATIC", 1, false),
      new Row("fork", "forkOn#", "forkOn#", SC.R21O, BK.OFLO,
          "ghcjvm/rts/ForkOps", "forkOn",
          "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/ThreadId;",
          "STATIC", 1, false),
      new Row("mutvar", "newMutVar#", "newMutVar#", SC.R11, BK.O,
          "ghcjvm/rts/MutVar", "<init>", "(Ljava/lang/Object;)V",
          "SPECIAL", 1, false),
      new Row("mutvar", "readMutVar#", "readMutVar#", SC.R11, BK.O,
          "ghcjvm/rts/MutVar", "read", "()Ljava/lang/Object;",
          "VIRTUAL", 1, false),
      new Row("mutvar", "writeMutVar#", "writeMutVar#", SC.R20, BK.OO,
          "ghcjvm/rts/MutVar", "write", "(Ljava/lang/Object;)V",
          "VIRTUAL", 1, false),
      new Row("mutvar", "casMutVar#", "casMutVar#", SC.R32, BK.OOO,
          "ghcjvm/rts/MutVar", "compareAndExchange",
          "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;",
          "VIRTUAL", 1, false),
      new Row("mutvar", "reallyUnsafePtrEquality#",
          "reallyUnsafePtrEquality#", SC.R21, BK.OO,
          "ghcjvm/rts/Thunk", "derefLinkHolder",
          "(Ljava/lang/Object;)Ljava/lang/Object;", "STATIC", 2, false),
      new Row("mutvar", "atomicSwapMutVar#", "atomicSwapMutVar#", SC.R21,
          BK.OO, "ghcjvm/rts/MutVar", "getAndSet",
          "(Ljava/lang/Object;)Ljava/lang/Object;", "VIRTUAL", 1, false),
      new Row("mutvar", "atomicModifyMutVar2#", "atomicModifyMutVar2#",
          SC.R22, BK.OO, "ghcjvm/rts/MutVar", "modify2",
          "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;",
          "STATIC", 1, false),
      new Row("mutvar", "atomicModifyMutVar_#", "atomicModifyMutVar_#",
          SC.R22, BK.OO, "ghcjvm/rts/MutVar", "modify",
          "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;",
          "STATIC", 1, false),
      new Row("wait", "waitRead#", "waitRead#", SC.R10, BK.O,
          "", "", "", "", 0, true),
      new Row("wait", "waitWrite#", "waitWrite#", SC.R10, BK.O,
          "", "", "", "", 0, true));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "conc" -> new ConcurrencyFamily().emitters().get(row.op());
      case "fork" -> new ForkFamily().emitters().get(row.op());
      case "mutvar" -> new MutVarFamily().emitters().get(row.op());
      default -> new FdWaitFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(SC sc) {
    return switch (sc) {
      case R00 -> new int[0];
      case R11 -> new int[] {0};
      case R20 -> new int[] {0, 1};
      case R32 -> new int[] {0, 1, 2};
      case R21 -> new int[] {0, 1};
      case R22 -> new int[] {0, 1};
      case R10 -> new int[] {0};
      case R21O -> new int[] {2, 4};
    };
  }

  private static int[] resultsFor(SC sc) {
    return switch (sc) {
      case R00 -> new int[0];
      case R11 -> new int[] {5};
      case R20 -> new int[0];
      case R32 -> new int[] {5, 6};
      case R21 -> new int[] {5};
      case R22 -> new int[] {5, 6};
      case R10 -> new int[0];
      case R21O -> new int[] {5};
    };
  }

  private static MethodTypeDesc bridgeFor(BK bk) {
    return switch (bk) {
      case Z -> MethodTypeDesc.of(ConstantDescs.CD_void);
      case O -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case OO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case OOO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object,
          ConstantDescs.CD_Object);
      case OF -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER);
      case OFO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, ConstantDescs.CD_Object);
      case OFLO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, ConstantDescs.CD_long,
          ConstantDescs.CD_Object);
    };
  }

  private static String tryBuild(Primops.Emitter e, BK bk, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w201.Stub");
      MethodTypeDesc mt = bridgeFor(bk);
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

  private static void expectOwner(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("must be emitted by Codegen"), result);
  }

  private static int[][] badShapes(SC sc) {
    return switch (sc) {
      case R00 -> new int[][] {{1, 0}, {0, 1}, {1, 1}};
      case R11 -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case R20 -> new int[][] {{0, 0}, {1, 0}, {3, 0}, {2, 1}};
      case R32 -> new int[][] {{0, 0}, {2, 2}, {3, 1}, {3, 3}, {4, 2}};
      case R21 -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case R22 -> new int[][] {{0, 0}, {1, 1}, {2, 1}, {2, 3}, {3, 2}};
      case R10 -> new int[][] {{0, 0}, {0, 1}, {2, 0}, {1, 1}};
      case R21O -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row, int seq) {
    ClassDesc cd = ClassDesc.of("w201.Valid" + seq);
    MethodTypeDesc mt = bridgeFor(row.bk());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "m" + seq, mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.sc()), resultsFor(row.sc()));
          cb.return_();
        }));
  }

  private static void validLegs(Row row, int seq) {
    String stem = "w201-" + row.family() + "-" + row.op();
    byte[] bytes;
    try {
      bytes = validBytes(row, seq);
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
    Opcode want = switch (row.opcode()) {
      case "STATIC" -> Opcode.INVOKESTATIC;
      case "SPECIAL" -> Opcode.INVOKESPECIAL;
      default -> Opcode.INVOKEVIRTUAL;
    };
    check(stem + "-target", calls.size() == row.calls()
        && calls.stream().allMatch(c -> c.opcode() == want)
        && calls.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
  }

  private static void ownerLegs(Row row) {
    String stem = "w201-" + row.family() + "-" + row.op() + "-owner";
    Primops.Emitter e = emitter(row);
    expectOwner(stem, tryBuild(e, row.bk(), argsFor(row.sc()),
        resultsFor(row.sc())));
  }

  private static void auditLegs(Row row) {
    String stem = "w201-" + row.family() + "-audit-" + row.op();
    Primops.Emitter e = emitter(row);
    expectOwner(stem, tryDirect(e, null, new int[0], new int[0]));
  }

  private static void arityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    for (int[] shape : badShapes(row.sc())) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectRefusal("w201-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, row.bk(), a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w201-" + row.family() + "-null-" + row.op() + "-";
    if (row.sc() == SC.R00) {
      expectRefusal(stem + "cb",
          tryDirect(e, null, new int[] {0}, new int[0]),
          row.mark(), "arity");
      expectRefusal(stem + "a",
          tryDirect(e, null, null, new int[0]), row.mark(), "arity");
      expectRefusal(stem + "r",
          tryDirect(e, null, new int[0], null), row.mark(), "arity");
      return;
    }
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.sc()), resultsFor(row.sc())),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.sc())), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.sc()), null), row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w201-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.sc());
    int[] r = resultsFor(row.sc());
    if (a.length > 0) {
      expectRefusal(stem + "neg0", tryBuild(e, row.bk(), withSlot(a, 0, -1), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "min0",
          tryBuild(e, row.bk(), withSlot(a, 0, Integer.MIN_VALUE), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "bigN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, 65536), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "maxN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
          row.mark(), "slot index out of bounds");
    }
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, row.bk(), a, withSlot(r, 0, -1)),
          row.mark(), "slot index out of bounds");
    }
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    int seq = 0;
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      if (row.blocking()) {
        ownerLegs(row);
        auditLegs(row);
      } else {
        validLegs(row, seq++);
      }
      arityLegs(row);
      nullLegs(row);
      slotLegs(row);
    }
    check("w201-rows-registered", seen.size() == 13, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w201-conc-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w201-conc-driver PASS");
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
    """Compile the probe strict against the built classes, run it."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    tmp = Path(tempfile.mkdtemp(prefix="w201-conc-"))
    (tmp / "W201ConcMutvarProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W201ConcMutvarProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w201-conc-red-"))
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
    """Parent commit before the lane's marker landed (sibling-triad pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile (the cold builders go unused); only the fail-closed behavior is
# removed, restoring the bare refusing stubs.
CONC_FIXED_SPAN = 'checked("yield#", 0, 0, (cb, a, r) -> {'
CONC_PREFIX_SPAN = ('    out.put("yield#", checked("yield#", 0, 0, (cb, a, r) -> {\n'
                    '      throw new IllegalStateException('
                    '"blocking yield primop must be emitted by Codegen");\n'
                    '    }));')
CONC_BARE_STUB = ('    out.put("yield#", (cb, a, r) -> {\n'
                  '      throw new IllegalStateException('
                  '"blocking yield primop must be emitted by Codegen");\n'
                  '    });')
WAIT_FIXED_READ = 'checked("waitRead#", 1, 0, BLOCKING_OWNED)'
WAIT_FIXED_WRITE = 'checked("waitWrite#", 1, 0, BLOCKING_OWNED)'


def _fix_predicate_conc(source: str) -> bool:
    """True when the yield# checked registration is present."""
    return CONC_FIXED_SPAN in source


def _fix_predicate_wait(source: str) -> bool:
    """True when both wait checked registrations are present."""
    return WAIT_FIXED_READ in source and WAIT_FIXED_WRITE in source


def _pre_fix_conc(source: str) -> str:
    if CONC_PREFIX_SPAN not in source:
        raise AssertionError("conc span changed; update the synthesis replay")
    replay = source.replace(CONC_PREFIX_SPAN, CONC_BARE_STUB, 1)
    if _fix_predicate_conc(replay):
        raise AssertionError("conc synthesis replay still passes the predicate")
    return replay


def _pre_fix_wait(source: str) -> str:
    replay = source.replace(WAIT_FIXED_READ, "BLOCKING_OWNED", 1)
    replay = replay.replace(WAIT_FIXED_WRITE, "BLOCKING_OWNED", 1)
    if _fix_predicate_wait(replay):
        raise AssertionError("wait synthesis replay still passes the predicate")
    return replay


def _markers_for(family: str, op: str, shape: str,
                 blocking: bool) -> tuple[list[str], ...]:
    """(valid markers, owner markers, audit markers, arity markers, null/slot markers)."""
    valid = ["ok w201-%s-%s-valid" % (family, op),
             "ok w201-%s-%s-verify" % (family, op),
             "ok w201-%s-%s-target" % (family, op)]
    owner = ["ok w201-%s-%s-owner" % (family, op)]
    audit = ["ok w201-%s-audit-%s" % (family, op)]
    arity = ["ok w201-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[shape]]
    nulls = ["ok w201-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots: list[str] = []
    if WANT_SHAPE[shape][0] > 0:
        slots.extend("ok w201-%s-slot-%s-%s" % (family, op, attack)
                     for attack in ("neg0", "min0", "bigN", "maxN"))
    if WANT_SHAPE[shape][1] > 0:
        slots.append("ok w201-%s-slot-%s-negR" % (family, op))
    return valid, owner, audit, arity, nulls + slots


def _all_markers() -> tuple[list[str], list[str], list[str], list[str], list[str]]:
    valid: list[str] = ["ok w201-rows-registered"]
    owner: list[str] = []
    audit: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, shape, blocking in ROWS:
        v, o, au, a, n = _markers_for(family, op, shape, blocking)
        if blocking:
            owner.extend(o)
            audit.extend(au)
        else:
            valid.extend(v)
        arity.extend(a)
        adverse.extend(n)
    return valid, owner, audit, arity, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),\s*'
                     r'List\.of\(([^()]*)\),\s*List\.of\(([^()]*)\)')


def _nonvoid_slots(rep_list: str) -> int:
    return sum(1 for rep in rep_list.split(",")
               if rep.strip() and "VOID" not in rep)


def model_checked(want_a: int, want_r: int, got_a: int, got_r: int) -> bool:
    """Mirror of the checked() gate: exact slot shape admits, else refuse."""
    if got_a < 0 or got_r < 0:
        raise ValueError("negative slot count")
    return got_a == want_a and got_r == want_r


class ConcMutvarFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (CONC_FAMILY, FORK_FAMILY, MUTVAR_FAMILY, FDWAIT_FAMILY,
                     PRIMOPS, FORK_OPS, MUTVAR_RTS, FDWAIT_OPS, THUNK_RTS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((CONC_FAMILY, "concurrency"),
                          (FORK_FAMILY, "fork"),
                          (MUTVAR_FAMILY, "mutvar"),
                          (FDWAIT_FAMILY, "wait")):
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
        conc = CONC_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("yield#", 0, 0,', conc,
                      "yield row unwrapped")
        self.assertIn("blocking yield primop must be emitted by Codegen",
                      conc, "yield owner message changed")
        fork = FORK_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("fork#", 1, 1,', fork,
                      "fork row unwrapped: fork#")
        self.assertIn('checked("forkOn#", 2, 1,', fork,
                      "fork row unwrapped: forkOn#")
        mutvar = MUTVAR_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("newMutVar#", (1, 1)), ("readMutVar#", (1, 1)),
                          ("writeMutVar#", (2, 0)), ("casMutVar#", (3, 2)),
                          ("reallyUnsafePtrEquality#", (2, 1)),
                          ("atomicSwapMutVar#", (2, 1)),
                          ("atomicModifyMutVar2#", (2, 2)),
                          ("atomicModifyMutVar_#", (2, 2))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          mutvar, "mutvar row unwrapped: " + op)
        wait = FDWAIT_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("waitRead#", 1, 0,', wait,
                      "wait row unwrapped: waitRead#")
        self.assertIn('checked("waitWrite#", 1, 0,', wait,
                      "wait row unwrapped: waitWrite#")
        self.assertIn("blocking wait primop must be emitted by Codegen",
                      wait, "wait owner message changed")

    def test_unguarded_bare_stubs_gone(self) -> None:
        conc = CONC_FAMILY.read_text(encoding="utf-8")
        self.assertNotIn('out.put("yield#", (cb, a, r) -> {', conc,
                         "unguarded yield stub remains")
        wait = FDWAIT_FAMILY.read_text(encoding="utf-8")
        self.assertNotIn('"waitRead#", (cb, a, r) -> {', wait,
                         "unguarded waitRead stub remains")
        self.assertNotIn('"waitWrite#", (cb, a, r) -> {', wait,
                         "unguarded waitWrite stub remains")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (CONC_FAMILY, FORK_FAMILY, MUTVAR_FAMILY, FDWAIT_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w201", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, predicate, synthesis, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (CONC_FAMILY, "ConcurrencyFamily.java", _fix_predicate_conc, _pre_fix_conc, (
        "NOT OK w201-conc-arity-yield#-1x0",
        "NOT OK w201-conc-arity-yield#-0x1",
        "NOT OK w201-conc-null-yield#-cb",
        "NOT OK w201-conc-null-yield#-a"), (
        "ok w201-conc-yield#-owner",
        "ok w201-conc-audit-yield#",
        "ok w201-fork-fork#-valid",
        "ok w201-wait-waitRead#-owner")),
    (FDWAIT_FAMILY, "FdWaitFamily.java", _fix_predicate_wait, _pre_fix_wait, (
        "NOT OK w201-wait-arity-waitRead#-0x0",
        "NOT OK w201-wait-arity-waitWrite#-2x0",
        "NOT OK w201-wait-null-waitRead#-cb",
        "NOT OK w201-wait-null-waitWrite#-a",
        "NOT OK w201-wait-slot-waitRead#-neg0",
        "NOT OK w201-wait-slot-waitWrite#-bigN"), (
        "ok w201-wait-waitRead#-owner",
        "ok w201-wait-audit-waitWrite#",
        "ok w201-conc-yield#-owner",
        "ok w201-mutvar-casMutVar#-valid")),
)


class ConcMutvarRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, pred, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(pred(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(pred(source),
                                "predicate must pass on the fixed source")

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: the new checked registrations postdate the parent."""
        cases = (
            (CONC_FAMILY, 'checked("yield#", 0, 0,'),
            (FDWAIT_FAMILY, 'checked("waitRead#", 1, 0,'),
            (FDWAIT_FAMILY, 'checked("waitWrite#", 1, 0,'),
        )
        for path, marker in cases:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            self.assertNotIn(marker, old,
                             "gate predates the fix in %s: %s"
                             % (path.name, marker))

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w201-conc-driver PASS", out)
        for path, filename, _pred, synth, red_legs, green_legs in REPLAYS:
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


class ConcMutvarPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_valid_shapes_emit_verify_target_and_owner(self) -> None:
        out = _green_out()
        valid, owner, audit, _arity, _adverse = _all_markers()
        for marker in valid + owner + audit:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w201-conc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_slot_pins_match_live_spec(self) -> None:
        """Every pinned slot count equals the live Primops Spec slot count."""
        text = PRIMOPS.read_text(encoding="utf-8")
        pins = (("yield#", 0, 0), ("fork#", 1, 1), ("forkOn#", 2, 1),
                ("newMutVar#", 1, 1), ("readMutVar#", 1, 1),
                ("writeMutVar#", 2, 0), ("casMutVar#", 3, 2),
                ("reallyUnsafePtrEquality#", 2, 1),
                ("atomicSwapMutVar#", 2, 1),
                ("atomicModifyMutVar2#", 2, 2),
                ("atomicModifyMutVar_#", 2, 2),
                ("waitRead#", 1, 0), ("waitWrite#", 1, 0))
        for op, want_a, want_r in pins:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            arg_slots = _nonvoid_slots(found.group(3))
            result_slots = _nonvoid_slots(found.group(4))
            self.assertEqual(want_a, arg_slots, "arg slot drift for " + op)
            self.assertEqual(want_r, result_slots,
                             "result slot drift for " + op)

    def test_handler_arities_match_live_spec(self) -> None:
        """Blocking handler arities equal the live Spec arities."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, arity in (("yield#", 1), ("waitRead#", 2),
                          ("waitWrite#", 2)):
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), arity,
                             "Spec arity drift for " + op)
        conc = CONC_FAMILY.read_text(encoding="utf-8")
        self.assertIn("args.size() != 1", conc,
                      "yield handler state-token arity changed")
        self.assertIn('"yield# expects a State# argument"', conc,
                      "yield handler refusal changed")
        wait = FDWAIT_FAMILY.read_text(encoding="utf-8")
        self.assertIn("args.size() != 2", wait,
                      "wait handler fd/token arity changed")
        self.assertIn(" expects Int# and State# arguments", wait,
                      "wait handler refusal changed")
        self.assertIn(" expects an Int# word local", wait,
                      "wait fd-lane refusal changed")

    def test_rts_entry_targets_pinned(self) -> None:
        """Emitters pin the exact RTS entries; RTS signatures are unchanged."""
        conc = CONC_FAMILY.read_text(encoding="utf-8")
        self.assertIn("Abi.YIELD", conc, "yield RTS target changed")
        self.assertIn("CD_CONTINUE_RESUME", conc,
                      "yield resume frame changed")
        fork = FORK_FAMILY.read_text(encoding="utf-8")
        self.assertIn("ForkOps", fork, "fork RTS target changed")
        self.assertIn('"fork"', fork, "fork entry changed")
        self.assertIn('"forkOn"', fork, "forkOn entry changed")
        mutvar = MUTVAR_FAMILY.read_text(encoding="utf-8")
        for needle in ('"compareAndExchange"', '"getAndSet"', '"modify2"',
                       '"modify"', '"derefLinkHolder"', '"read"', '"write"'):
            self.assertIn(needle, mutvar,
                          "mutvar RTS entry changed: " + needle)
        wait = FDWAIT_FAMILY.read_text(encoding="utf-8")
        self.assertIn("CD_FDWAITOPS", wait, "wait RTS carrier changed")
        self.assertIn('"waitRead"', wait, "waitRead entry changed")
        self.assertIn('"waitWrite"', wait, "waitWrite entry changed")
        self.assertIn("MT_WAIT", wait, "wait descriptor changed")
        self.assertEqual(
            FORK_OPS.read_text(encoding="utf-8").count(
                "public static ThreadId fork("), 1,
            "ForkOps.fork signature drift")
        self.assertIn(
            "public static ThreadId forkOn(Fiber parent, long cpu, Object action)",
            FORK_OPS.read_text(encoding="utf-8"),
            "ForkOps.forkOn signature drift")
        self.assertIn("public Object compareAndExchange(Object expect, Object update)",
                      MUTVAR_RTS.read_text(encoding="utf-8"),
                      "MutVar.compareAndExchange signature drift")
        self.assertIn("public Object getAndSet(Object v)",
                      MUTVAR_RTS.read_text(encoding="utf-8"),
                      "MutVar.getAndSet signature drift")
        self.assertIn("public static int waitRead(Fiber f, long fdLong)",
                      FDWAIT_OPS.read_text(encoding="utf-8"),
                      "FdWaitOps.waitRead signature drift")
        self.assertIn("public static int waitWrite(Fiber f, long fdLong)",
                      FDWAIT_OPS.read_text(encoding="utf-8"),
                      "FdWaitOps.waitWrite signature drift")

    def test_no_mask_transition_in_handlers(self) -> None:
        """yield#/wait handlers install no mask frame and store no mask."""
        for path in (CONC_FAMILY, FDWAIT_FAMILY):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn('"mask"', text,
                             "mask field access in %s" % path.name)
            self.assertNotIn("CD_MASK_FRAME", text,
                             "mask frame install in %s" % path.name)
            self.assertNotIn("MaskFrame.push", text,
                             "mask frame push in %s" % path.name)

    def test_gate_mirror_accepts_exact(self) -> None:
        for _family, op, _mark, shape, _blocking in ROWS:
            want_a, want_r = WANT_SHAPE[shape]
            self.assertTrue(model_checked(want_a, want_r, want_a, want_r),
                            "mirror rejects exact slots for " + op)


class ConcMutvarNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, _owner, _audit, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w201-conc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for _family, op, _mark, shape, _blocking in ROWS:
            want_a, want_r = WANT_SHAPE[shape]
            for got in ((want_a + 1, want_r), (want_a, want_r + 1),
                        (99, 99), (0, 99)):
                if got == (want_a, want_r):
                    continue
                self.assertFalse(model_checked(want_a, want_r, got[0], got[1]),
                                 "mirror admits %s/%s" % (op, got))

    def test_handler_arities_not_weakened(self) -> None:
        """The handler gates keep their exact arities."""
        conc = CONC_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"yield# expects a State# argument"', conc)
        wait = FDWAIT_FAMILY.read_text(encoding="utf-8")
        self.assertIn(" expects Int# and State# arguments", wait)
        self.assertIn(" expects an Int# word local", wait)


if __name__ == "__main__":
    unittest.main()

