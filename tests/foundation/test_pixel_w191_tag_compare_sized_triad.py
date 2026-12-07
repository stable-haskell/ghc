# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w191-02 tag/compare/sized audit.

Audit verdict for ``jvm/compiler/src/ghcjvm/compiler/TagFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/CompareFamily.java`` and
``jvm/compiler/src/ghcjvm/compiler/SizedFamily.java``
(``Codegen.java``, ``Primops.java``, ``IntFamily.java`` and ``jvm/rts`` are
read-only oracles). The exercised pixel surface is ``unboxedsums`` plus the
``patsyn/should_run`` and ``deriving/should_run`` clusters, which funnel
through ``dataToTagSmall#/Large#`` tags, signed ``Int#`` comparisons, and
the sized subword lanes.

* Emitter slot-arity bounds (fixed): the Codegen-owned refusing emitters
  for ``dataToTagSmall#``/``dataToTagLarge#`` threw the bare
  ``IllegalStateException`` owner refusal for every slot shape, so a direct
  misuse with the wrong physical slots carried no arity signal (pre-fix:
  ``(9,9)`` slots still reported only "must be emitted by Codegen"). Both
  are now wrapped in ``checked(op, 1, 1)`` (the ``ArrayFamily`` precedent):
  off-arity arrays refuse with an ``IllegalArgumentException`` naming the
  op and the saw/want shapes, while the exact physical shape still refuses
  with the owner ``IllegalStateException``. Pins (live ``Primops`` Spec
  slot counts, VOID omitted): both names are ``Spec(1, 1)`` with
  ``[LIFTED] -> [INT]``, so one arg slot and one result slot. The six
  signed ``Int#`` rows (``==#`` ``/=#`` ``<#`` ``<=#`` ``>#`` ``>=#``) had
  no gate at all: short arrays surfaced as the JVM's own bounds refusal
  while long arrays were silently admitted. Every row is now wrapped in
  ``checked(op, 2, 1)`` (live Spec via ``compareSpec``: ``Spec(2, 1)``
  with ``[INT, INT] -> [INT]``). ``SizedFamily.checked`` already gated
  every lane but trapped on null slot arrays; the guard now refuses nulls
  closed with the same attributed message, and registration refuses null
  bodies/names at class-init instead of trapping at first emission. Valid
  flows never touch these guards, so valid emission is byte-identical.
* Tag bounds and handler fail-closed contract (TagFamily): the tag read
  observes the zero-indexed constructor tag of a genuine lifted reference
  (DTW5: ``Small`` and ``Large`` share one lowering because the JVM target
  has no pointer tagging), so the handler refuses anything else before
  emitting a frame — a null application or context, a null continuation
  or method, a non-singleton (or null) argument list, a null or word-lane
  target local, and a lane-count array that is not exactly
  ``[words, refs]`` all raise an attributed ``Codegen.Failure`` naming the
  op instead of trapping mid-emission. The tag consumer itself (the
  ``dataToTagReturnBlock`` return block) stays Codegen-owned behind the
  ``CodegenCtx`` seam: pinned, not moved.
* Signed/unsigned comparison selection (CompareFamily/SizedFamily):
  audited, pinned. The ``compare`` family stays signed-only: every row
  observes order via ``lcmp`` (never a subtract-then-branch, which
  misorders the ``MIN_VALUE``/``MAX_VALUE`` edges by wraparound) and
  yields ``0#``/``1#``. Unsigned order (``Long.compareUnsigned``) is
  selected only by the sized ``Word64#`` relations through
  ``EmitterSupport.order``; equality stays on the signed ``lcmp`` shape
  for every width (order-free, hence bit-identical for ``Word64#``), and
  narrower word lanes rely on canonical zero-extension (non-negative
  longs: signed ``lcmp`` order coincides with unsigned order) while
  ``IntN#`` lanes rely on canonical sign-extension.
* Sized subword narrowing/sign-extension (SizedFamily): audited, pinned.
  Narrowing re-establishes the canonical form (signed lanes shift left
  then arithmetic right by ``64 - bits``; unsigned lanes mask with the
  indexed ``NARROW_MASKS`` entry). The ``intToIntN#``/``wordToWordN#``
  conversions narrow while the widening ``int8ToInt#``-style conversions
  stay the identity on canonical input; the sub-64 ``quotRem`` keeps the
  single-division shape with the documented ``MIN/-1`` wrap absorbed by
  the same narrowing. Dynamic legs below execute the real emitters and
  assert the wrapped and unsigned edge values.
* No silent fallbacks: the refusing emitters still throw
  ``IllegalStateException`` on the exact shape, and no
  ``getOrElse``/``orElse``/``default`` fallback was added anywhere.

* Regression: the new guard literals are present now and absent at the
  pre-fix parent; the unguarded registrations are gone; the dynamic probe
  refuses closed on every off-arity shape (pre-fix the tag shapes reported
  only the owner refusal while compare/sized shapes were admitted or
  trapped in the JVM's own refusal) and exact tag shapes still reach the
  owner refusal.
* Positive (+): every pinned slot count equals the live Spec slot count,
  every handler/ownership registration is intact, the
  ``IntFamily.compareEmitters`` re-export still shares the owning map,
  exact-shape emissions admit (compare/sized) or reach the owner refusal
  (tag), the null-guard probes refuse with attributed messages, and the
  executed-emitter edge values match (signed ``MIN``/``MAX`` order,
  unsigned ``Word64#`` order, subword wrap/narrowing, ``MIN/-1``
  ``quotRem`` wrap, branchless select).
* Negative (-): off-arity and null slot arrays refuse with the arity
  message (never silently admitted, never the bare owner/JVM refusal),
  handler gates are not weakened, unsigned selection did not leak into
  the signed rows, and no unguarded refusing-emitter registration remains.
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
TAG = COMP / "TagFamily.java"
CMP = COMP / "CompareFamily.java"
SIZED = COMP / "SizedFamily.java"
PRIMOPS = COMP / "Primops.java"
INT_FAMILY = COMP / "IntFamily.java"

LONG_MIN = -(2 ** 63)
LONG_MAX = 2 ** 63 - 1

# (family class, primop, want arg slots, want result slots).
EMITTER_SLOTS: tuple[tuple[str, str, int, int], ...] = (
    ("TagFamily", "dataToTagSmall#", 1, 1),
    ("TagFamily", "dataToTagLarge#", 1, 1),
    ("CompareFamily", "==#", 2, 1),
    ("CompareFamily", "/=#", 2, 1),
    ("CompareFamily", "<#", 2, 1),
    ("CompareFamily", "<=#", 2, 1),
    ("CompareFamily", ">#", 2, 1),
    ("CompareFamily", ">=#", 2, 1),
    ("SizedFamily", "plusInt8#", 2, 1),
    ("SizedFamily", "and64#", 2, 1),
    ("SizedFamily", "quotWord64#", 2, 1),
    ("SizedFamily", "notWord8#", 1, 1),
    ("SizedFamily", "intToInt8#", 1, 1),
    ("SizedFamily", "int8ToInt#", 1, 1),
    ("SizedFamily", "narrow8Int#", 1, 1),
    ("SizedFamily", "quotRemInt16#", 2, 2),
    ("SizedFamily", "ltWord64#", 2, 1),
    ("SizedFamily", "eqInt8#", 2, 1),
    ("SizedFamily", "uncheckedShiftL64#", 2, 1),
    ("SizedFamily", "uncheckedShiftRLInt8#", 2, 1),
)

# TagFamily emitters refuse on the exact shape (Codegen-owned); every other
# row in EMITTER_SLOTS admits on the exact shape (plain emitters).
OWNER_REFUSAL: tuple[tuple[str, str], ...] = (
    ("TagFamily", "dataToTagSmall#"),
    ("TagFamily", "dataToTagLarge#"),
)

NEW_GUARDS: tuple[tuple[Path, str], ...] = (
    (TAG, "Note [W191-02 Codegen-owned emitter arity gates]"),
    (TAG, 'checked("dataToTagSmall#", 1, 1, codegenOwned)'),
    (TAG, 'checked("dataToTagLarge#", 1, 1, codegenOwned)'),
    (TAG, "failDataToTagContext"),
    (TAG, "failDataToTagLanes"),
    (TAG, "savedLanes == null || savedLanes.length != 2"),
    (TAG, "Fail-closed contract (W191-02)"),
    (CMP, "Note [W191-02 Signed compare rows and slot gates]"),
    (CMP, "checked(row.name(), 2, 1, signed(row.branch()))"),
    (CMP, "compare signed emitter branch must not be null"),
    (CMP, "compare selectNonzero builder must not be null"),
    (SIZED, "Note [W191-02 Sized order selection and narrowing]"),
    (SIZED, '"sized " + op + " emitter body must not be null"'),
    (SIZED, '"sized emitter name must not be null"'),
    (SIZED, "a == null || r == null || a.length != wantArgs"),
)

# Unguarded registrations present before the fix, gone after.
OLD_REGISTRATIONS: tuple[tuple[Path, str], ...] = (
    (TAG, 'out.put("dataToTagSmall#", codegenOwned)'),
    (TAG, 'out.put("dataToTagLarge#", codegenOwned)'),
    (CMP, "out.put(row.name(), signed(row.branch()))"),
    (SIZED, "if (a.length != wantArgs || r.length != wantResults) {"),
)

# (java file, literal fragment) pins for the audited selection,
# narrowing, and ownership edges (behavior unchanged, presence pinned).
RESTORE_PINS: tuple[tuple[Path, str], ...] = (
    (TAG, "dataToTag primop must be emitted by Codegen"),
    (TAG, "expects a single lifted argument"),
    (TAG, "expects a reference-lane argument local"),
    (TAG, "no pointer tagging"),
    (TAG, "dataToTagReturnBlock"),
    (TAG, "reserveFailed"),
    (TAG, "return HANDLERS.keySet();"),
    (TAG, 'out.put("dataToTagSmall#", dataToTag)'),
    (TAG, 'out.put("dataToTagLarge#", dataToTag)'),
    (CMP, "cb.lcmp();"),
    (CMP, "Long.MIN_VALUE"),
    (CMP, "CodeBuilder::ifeq"),
    (CMP, "CodeBuilder::ifne"),
    (CMP, "CodeBuilder::iflt"),
    (CMP, "CodeBuilder::ifle"),
    (CMP, "CodeBuilder::ifgt"),
    (CMP, "CodeBuilder::ifge"),
    (CMP, "bipush(31)"),
    (CMP, "compareEmitters"),
    (SIZED, "NARROW_MASKS"),
    (SIZED, "divideUnsigned"),
    (SIZED, "remainderUnsigned"),
    (SIZED, "quotRem"),
    (SIZED, "uncheckedShiftL"),
    (SIZED, "uncheckedShiftRA"),
    (SIZED, "uncheckedShiftRL"),
    (SIZED, "Canonical IntN# order as signed longs"),
    (INT_FAMILY, "out.putAll(CompareFamily.compareEmitters());"),
)

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),\s*'
                     r'List\.of\(([^()]*)\), List\.of\(([^()]*)\)')


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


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


def _jdk() -> tuple[str, str] | None:
    """Pinned (or PATH) javac/java pair, or None when unavailable.

    Both tools must actually run and report major 25: the built classes
    target release 25, so an older (or stub) toolchain cannot drive the
    dynamic probe and the dynamic legs skip instead of erroring.
    """
    home = os.environ.get("JAVA_HOME", "")
    cands: list[tuple[str, str]] = []
    if home:
        cands.append((str(Path(home) / "bin" / "javac"),
                      str(Path(home) / "bin" / "java")))
    found = shutil.which("javac"), shutil.which("java")
    if found[0] and found[1]:
        cands.append((found[0], found[1]))
    for javac, java in cands:
        try:
            pv = subprocess.run(
                [javac, "-version"], env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                text=True, timeout=60, check=False)
            jv = subprocess.run(
                [java, "-version"], env=_env(),
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                text=True, timeout=60, check=False)
        except OSError:
            continue
        if pv.returncode != 0 or jv.returncode != 0:
            continue
        versions = re.findall(r"(\d+)(?:\.\d+)*", pv.stdout + jv.stdout)
        if versions and all(int(v) >= 25 for v in versions[:2]):
            return javac, java
    return None


def _jl(v: int) -> str:
    """Java long literal: Long.MIN_VALUE has no denotable literal form."""
    if v == LONG_MIN:
        return "Long.MIN_VALUE"
    if v == LONG_MAX:
        return "Long.MAX_VALUE"
    return "%dL" % v


def _probe_source() -> str:
    """Java probe: refusal shapes, executed-emitter edges, null guards."""
    lines = [
        "import ghcjvm.compiler.CompareFamily;",
        "import ghcjvm.compiler.Primops;",
        "import ghcjvm.compiler.SizedFamily;",
        "import ghcjvm.compiler.TagFamily;",
        "import java.lang.classfile.ClassFile;",
        "import java.lang.constant.ClassDesc;",
        "import java.lang.constant.MethodTypeDesc;",
        "import static java.lang.constant.ConstantDescs.CD_int;",
        "import static java.lang.constant.ConstantDescs.CD_long;",
        "import static java.lang.constant.ConstantDescs.CD_void;",
        "public final class PixelProbe191 {",
        "  static int seq = 0;",
        "  static Primops.Emitter emitter(String fam, String op) {",
        "    return switch (fam) {",
        '      case "TagFamily" -> new TagFamily().emitters().get(op);',
        '      case "CompareFamily" -> new CompareFamily().emitters().get(op);',
        '      case "SizedFamily" -> new SizedFamily().emitters().get(op);',
        "      default -> throw new IllegalArgumentException(fam);",
        "    };",
        "  }",
        "  static String attempt(String fam, String op, int[] a, int[] r) {",
        "    Primops.Emitter e = emitter(fam, op);",
        '    if (e == null) return "MISSING";',
        "    final String[] outcome = new String[1];",
        "    try {",
        '      ClassFile.of().build(ClassDesc.of("PixelProbe191Dump"), clb -> {',
        '        clb.withMethod("m", MethodTypeDesc.of(CD_void),',
        "            ClassFile.ACC_STATIC,",
        "            mb -> mb.withCode(cob -> {",
        "              try { e.emit(cob, a, r); outcome[0] = \"ADMITTED\"; }",
        "              catch (Throwable t) {",
        '                outcome[0] = t.getClass().getSimpleName() + ": "',
        '                    + t.getMessage();',
        "              }",
        "              cob.return_();",
        "            }));",
        "      });",
        "    } catch (Throwable t) {",
        '      outcome[0] = "BUILD-" + t.getClass().getSimpleName();',
        "    }",
        "    return outcome[0];",
        "  }",
        "  static final class Loader extends ClassLoader {",
        "    Loader() { super(PixelProbe191.class.getClassLoader()); }",
        "    Class<?> define(byte[] b) { return defineClass(null, b, 0, b.length); }",
        "  }",
        "  static long eval2(String fam, String op, long x, long y) throws Throwable {",
        "    Primops.Emitter e = emitter(fam, op);",
        "    final Throwable[] err = new Throwable[1];",
        '    byte[] bytes = ClassFile.of().build(ClassDesc.of("ProbeE" + (seq++)), clb -> {',
        '      clb.withMethod("run", MethodTypeDesc.of(CD_long, CD_long, CD_long),',
        "          ClassFile.ACC_STATIC,",
        "          mb -> mb.withCode(cob -> {",
        "            try { e.emit(cob, new int[] {0, 2}, new int[] {4}); }",
        "            catch (Throwable t) { err[0] = t; }",
        "            cob.lload(4);",
        "            cob.lreturn();",
        "          }));",
        "    });",
        "    if (err[0] != null) throw err[0];",
        '    Class<?> c = new Loader().define(bytes);',
        '    java.lang.reflect.Method m = c.getDeclaredMethod("run", long.class, long.class);',
        "    m.setAccessible(true);",
        "    return (Long) m.invoke(null, x, y);",
        "  }",
        "  static long eval1(String fam, String op, long x) throws Throwable {",
        "    Primops.Emitter e = emitter(fam, op);",
        "    final Throwable[] err = new Throwable[1];",
        '    byte[] bytes = ClassFile.of().build(ClassDesc.of("ProbeU" + (seq++)), clb -> {',
        '      clb.withMethod("run", MethodTypeDesc.of(CD_long, CD_long),',
        "          ClassFile.ACC_STATIC,",
        "          mb -> mb.withCode(cob -> {",
        "            try { e.emit(cob, new int[] {0}, new int[] {2}); }",
        "            catch (Throwable t) { err[0] = t; }",
        "            cob.lload(2);",
        "            cob.lreturn();",
        "          }));",
        "    });",
        "    if (err[0] != null) throw err[0];",
        '    Class<?> c = new Loader().define(bytes);',
        '    java.lang.reflect.Method m = c.getDeclaredMethod("run", long.class);',
        "    m.setAccessible(true);",
        "    return (Long) m.invoke(null, x);",
        "  }",
        "  static long evalNZ(long c) {",
        '    byte[] bytes = ClassFile.of().build(ClassDesc.of("ProbeNZ" + (seq++)), clb -> {',
        '      clb.withMethod("run", MethodTypeDesc.of(CD_long, CD_long),',
        "          ClassFile.ACC_STATIC,",
        "          mb -> mb.withCode(cob -> {",
        "            cob.lload(0);",
        "            cob.l2i();",
        "            CompareFamily.selectNonzero(cob);",
        "            cob.lreturn();",
        "          }));",
        "    });",
        '    try { Class<?> hd = new Loader().define(bytes);',
        '      java.lang.reflect.Method m = hd.getDeclaredMethod("run", long.class);',
        '      m.setAccessible(true);',
        '      return (Long) m.invoke(null, c);',
        '    } catch (Throwable t) { throw new RuntimeException(t); }',
        "  }",
        "  static long evalQR(String op, long x, long y) throws Throwable {",
        "    Primops.Emitter e = new SizedFamily().emitters().get(op);",
        "    final Throwable[] err = new Throwable[1];",
        '    byte[] bytes = ClassFile.of().build(ClassDesc.of("ProbeQ" + (seq++)), clb -> {',
        '      clb.withMethod("run", MethodTypeDesc.of(CD_long, CD_long, CD_long),',
        "          ClassFile.ACC_STATIC,",
        "          mb -> mb.withCode(cob -> {",
        "            try { e.emit(cob, new int[] {0, 2}, new int[] {4, 6}); }",
        "            catch (Throwable t) { err[0] = t; }",
        "            cob.lload(4);",
        "            cob.bipush(32);",
        "            cob.lshl();",
        "            cob.lload(6);",
        "            cob.ldc(0xFFFFFFFFL);",
        "            cob.land();",
        "            cob.lor();",
        "            cob.lreturn();",
        "          }));",
        "    });",
        "    if (err[0] != null) throw err[0];",
        '    Class<?> c = new Loader().define(bytes);',
        '    java.lang.reflect.Method m = c.getDeclaredMethod("run", long.class, long.class);',
        "    m.setAccessible(true);",
        "    return (Long) m.invoke(null, x, y);",
        "  }",
        "  public static void main(String[] args) throws Throwable {",
    ]
    for fam, op, want_a, want_r in EMITTER_SLOTS:
        lines.append(
            '    System.out.println("REF %s %s %d %d " + attempt("%s", "%s", new int[%d], new int[%d]));'
            % (fam, op, want_a, want_r, fam, op, want_a, want_r))
        lines.append(
            '    System.out.println("REF %s %s %d %d " + attempt("%s", "%s", new int[%d], new int[%d]));'
            % (fam, op, want_a + 1, want_r, fam, op, want_a + 1, want_r))
        lines.append(
            '    System.out.println("REF %s %s %d %d " + attempt("%s", "%s", new int[%d], new int[%d]));'
            % (fam, op, want_a, want_r + 1, fam, op, want_a, want_r + 1))
    for fam, op, x, y, _ in EVAL2:
        lines.append(
            '    System.out.println("EVAL2 %s %s %d %d " + eval2("%s", "%s", %s, %s));'
            % (fam, op, x, y, fam, op, _jl(x), _jl(y)))
    for fam, op, x, _ in EVAL1:
        lines.append(
            '    System.out.println("EVAL1 %s %s %d " + eval1("%s", "%s", %s));'
            % (fam, op, x, fam, op, _jl(x)))
    for (c,) in EVALNZ:
        lines.append(
            '    System.out.println("EVALNZ %d " + evalNZ(%dL));' % (c, c))
    for fam, op, x, y, _ in EVALQR:
        lines.append(
            '    System.out.println("EVALQR %s %s %d %d " + evalQR("%s", %s, %s));'
            % (fam, op, x, y, op, _jl(x), _jl(y)))
    lines += [
        '    try { CompareFamily.signed(null); System.out.println("NULL signed ADMITTED"); }',
        '    catch (IllegalArgumentException t) { System.out.println("NULL signed IllegalArgumentException: " + t.getMessage()); }',
        '    try { CompareFamily.selectNonzero(null); System.out.println("NULL selectNonzero ADMITTED"); }',
        '    catch (IllegalArgumentException t) { System.out.println("NULL selectNonzero IllegalArgumentException: " + t.getMessage()); }',
        "  }",
        "}",
    ]
    return "\n".join(lines) + "\n"


# Executed-emitter edge vectors: (family, op, x, y, expected long).
# Hard-coded oracles (independent of the emitter under test).
EVAL2: tuple[tuple[str, str, int, int, int], ...] = (
    # Signed Int# order: lcmp over the full range, no subtract-then-branch.
    ("CompareFamily", "<#", LONG_MIN, LONG_MAX, 1),
    ("CompareFamily", "<#", LONG_MAX, LONG_MIN, 0),
    ("CompareFamily", "<#", -1, 0, 1),
    ("CompareFamily", "<#", 0, 0, 0),
    ("CompareFamily", ">=#", LONG_MAX, LONG_MAX, 1),
    ("CompareFamily", ">=#", LONG_MIN, LONG_MAX, 0),
    ("CompareFamily", "==#", 5, 5, 1),
    ("CompareFamily", "==#", 5, 6, 0),
    ("CompareFamily", "/=#", 5, 5, 0),
    ("CompareFamily", ">#", 7, -7, 1),
    ("CompareFamily", "<=#", LONG_MIN, LONG_MIN, 1),
    # Unsigned Word64# order: Long.compareUnsigned selection.
    ("SizedFamily", "ltWord64#", -1, 1, 0),
    ("SizedFamily", "ltWord64#", 1, -1, 1),
    ("SizedFamily", "ltWord64#", LONG_MIN, LONG_MAX, 0),
    ("SizedFamily", "gtWord64#", -1, 1, 1),
    ("SizedFamily", "eqWord64#", -1, -1, 1),
    ("SizedFamily", "eqWord64#", -1, 1, 0),
    # Subword lanes on canonical forms (sign- / zero-extended).
    ("SizedFamily", "ltInt8#", -1, 1, 1),
    ("SizedFamily", "ltInt8#", 127, -128, 0),
    ("SizedFamily", "ltWord8#", 255, 1, 0),
    ("SizedFamily", "ltWord8#", 1, 255, 1),
    ("SizedFamily", "eqInt8#", 5, 5, 1),
    # Subword arithmetic wraps through the same narrowing.
    ("SizedFamily", "plusInt8#", 127, 1, -128),
    ("SizedFamily", "plusInt8#", -128, -1, 127),
    ("SizedFamily", "plusWord8#", 255, 1, 0),
    ("SizedFamily", "and64#", -1, 5, 5),
    # Unsigned 64-bit division: MIN/2 is 2**62, not the signed negative.
    ("SizedFamily", "quotWord64#", 7, 2, 3),
    ("SizedFamily", "quotWord64#", LONG_MIN, 2, 4611686018427387904),
    ("SizedFamily", "remWord64#", 7, 3, 1),
)

# (family, op, x, expected long): narrowing conversions.
EVAL1: tuple[tuple[str, str, int, int], ...] = (
    ("SizedFamily", "intToInt8#", 511, -1),
    ("SizedFamily", "wordToWord8#", 511, 255),
    ("SizedFamily", "int8ToInt#", -5, -5),
    ("SizedFamily", "narrow8Int#", 511, -1),
)

# Branchless select inputs (expected: 0 iff the int is zero).
EVALNZ: tuple[tuple[int], ...] = (
    (0,), (1,), (5,), (-3,), (-2147483648,), (2147483647,),
)

# (family, op, x, y, expected packed (q << 32) | (r & 0xFFFFFFFF)):
# the sub-64 quotRem single-division shape, incl. the MIN/-1 wrap.
EVALQR: tuple[tuple[str, str, int, int, int], ...] = (
    ("SizedFamily", "quotRemInt16#", 7, 2, 12884901889),
    ("SizedFamily", "quotRemInt16#", -7, 2, -8589934593),
    ("SizedFamily", "quotRemInt16#", -32768, -1, -140737488355328),
)


def _probe_results() -> dict[str, str]:
    """Drive the probe against the built compiler classes.

    Compiles a scratch probe (tempdir, never committed) against the built
    compiler classes and runs it. Returns outcome lines keyed by shape.
    """
    found = _jdk()
    if found is None:
        raise unittest.SkipTest("no JDK 25 available")
    javac, java = found
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "compiler", "validator"))
    for mod in ("rts", "compiler", "validator"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    probe = _probe_source()
    out: dict[str, str] = {}
    with tempfile.TemporaryDirectory(prefix="pixel-probe-191-") as tmp:
        src = Path(tmp) / "PixelProbe191.java"
        src.write_text(probe, encoding="utf-8")
        build = subprocess.run(
            [javac, "-cp", cp, "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", cp + ":" + tmp, "PixelProbe191"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError("probe run failed: %s" % run.stderr[-2000:])
        for line in run.stdout.splitlines():
            if line.startswith("REF "):
                _, fam, op, na, rest = line.split(" ", 4)
                nr, outcome = rest.split(" ", 1)
                out["REF %s %s %s %s" % (fam, op, na, nr)] = outcome
            elif line.startswith("EVAL2 "):
                _, fam, op, x, rest = line.split(" ", 4)
                y, value = rest.split(" ", 1)
                out["EVAL2 %s %s %s %s" % (fam, op, x, y)] = value
            elif line.startswith("EVAL1 "):
                _, fam, op, x, value = line.split(" ", 4)
                out["EVAL1 %s %s %s" % (fam, op, x)] = value
            elif line.startswith("EVALNZ "):
                _, c, value = line.split(" ", 2)
                out["EVALNZ %s" % c] = value
            elif line.startswith("EVALQR "):
                _, fam, op, x, rest = line.split(" ", 4)
                y, value = rest.split(" ", 1)
                out["EVALQR %s %s %s %s" % (fam, op, x, y)] = value
            elif line.startswith("NULL "):
                _, what, outcome = line.split(" ", 2)
                out["NULL %s" % what] = outcome
    return out


def _shapes(fam: str, op: str, want_a: int, want_r: int) -> tuple[str, str, str]:
    exact = "REF %s %s %d %d" % (fam, op, want_a, want_r)
    bad_a = "REF %s %s %d %d" % (fam, op, want_a + 1, want_r)
    bad_r = "REF %s %s %d %d" % (fam, op, want_a, want_r + 1)
    return exact, bad_a, bad_r


def model_checked(want_a: int, want_r: int, got_a: int, got_r: int) -> bool:
    """Mirror of the checked() gate: exact slot shape admits, else refuse."""
    if got_a < 0 or got_r < 0:
        raise ValueError("negative slot count")
    return got_a == want_a and got_r == want_r


def model_select_nonzero(c: int) -> int:
    """Mirror of the branchless select idiom: (c | -c) >>> 31 over 32 bits."""
    c32 = c & 0xFFFFFFFF
    neg = (-c32) & 0xFFFFFFFF
    return ((c32 | neg) >> 31) & 1


def _nonvoid_slots(rep_list: str) -> int:
    return sum(1 for rep in rep_list.split(",")
               if rep.strip() and "VOID" not in rep)


class PixelRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_guard_literals_present(self) -> None:
        for path, literal in NEW_GUARDS:
            self.assertIn(literal, path.read_text(encoding="utf-8"),
                          "missing guard %s in %s" % (literal, path.name))

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: the new arity/null gates postdate the pre-fix parent."""
        cases = (
            (TAG, "Note [W191-02 Codegen-owned emitter arity gates]"),
            (TAG, 'checked("dataToTagSmall#", 1, 1, codegenOwned)'),
            (TAG, "failDataToTagLanes"),
            (CMP, "Note [W191-02 Signed compare rows and slot gates]"),
            (CMP, "checked(row.name(), 2, 1, signed(row.branch()))"),
            (CMP, "compare signed emitter branch must not be null"),
            (SIZED, "Note [W191-02 Sized order selection and narrowing]"),
            (SIZED, "a == null || r == null || a.length != wantArgs"),
        )
        for path, marker in cases:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            self.assertNotIn(marker, old,
                             "gate predates the fix in %s: %s"
                             % (path.name, marker))

    def test_unguarded_registrations_gone(self) -> None:
        for path, literal in OLD_REGISTRATIONS:
            self.assertNotIn(literal, path.read_text(encoding="utf-8"),
                             "unguarded registration remains: %s" % literal)

    def test_off_arities_refuse_closed(self) -> None:
        """Dynamic leg: every off-arity shape refuses with the arity message.

        Pre-fix the tag shapes reported only the bare Codegen-owned refusal
        while compare/sized shapes were admitted or trapped in the JVM's own
        refusal, so this leg failed before the fix.
        """
        out = _probe_results()
        for fam, op, want_a, want_r in EMITTER_SLOTS:
            _, bad_a, bad_r = _shapes(fam, op, want_a, want_r)
            for shape in (bad_a, bad_r):
                self.assertIn(shape, out, "probe missing " + shape)
                self.assertTrue(
                    out[shape].startswith("IllegalArgumentException")
                    and "emitter physical slot arity" in out[shape]
                    and "want (%d,%d)" % (want_a, want_r) in out[shape],
                    "not a closed arity refusal for %s: %s"
                    % (shape, out[shape]))

    def test_exact_tag_shapes_reach_owner_refusal(self) -> None:
        """Dynamic leg: exact tag shapes still reach the Codegen-owned refusal."""
        out = _probe_results()
        for fam, op in OWNER_REFUSAL:
            shape = "REF %s %s 1 1" % (fam, op)
            self.assertIn(shape, out, "probe missing " + shape)
            self.assertTrue(
                out[shape].startswith("IllegalStateException")
                and "must be emitted by Codegen" in out[shape],
                "exact shape over-refused for %s: %s" % (shape, out[shape]))

    def test_exact_plain_shapes_admit(self) -> None:
        """Dynamic leg: exact compare/sized shapes emit (no over-refusal)."""
        out = _probe_results()
        for fam, op, want_a, want_r in EMITTER_SLOTS:
            if (fam, op) in OWNER_REFUSAL:
                continue
            exact, _, _ = _shapes(fam, op, want_a, want_r)
            self.assertIn(exact, out, "probe missing " + exact)
            self.assertEqual(out[exact], "ADMITTED",
                             "exact shape over-refused for %s: %s"
                             % (exact, out[exact]))


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_slot_pins_equal_live_spec(self) -> None:
        """Every pinned slot count equals the live Primops Spec slot count."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, want_a, want_r in (("dataToTagSmall#", 1, 1),
                                   ("dataToTagLarge#", 1, 1)):
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), 1, "arity drift for " + op)
            self.assertEqual(int(found.group(2)), 1, "result drift for " + op)
            self.assertEqual(_nonvoid_slots(found.group(3)), want_a,
                             "arg slot drift for " + op)
            self.assertEqual(_nonvoid_slots(found.group(4)), want_r,
                             "result slot drift for " + op)

    def test_compare_spec_shape(self) -> None:
        """The six Int# relations share the Spec(2, 1) [INT,INT]->[INT] shape."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for op in ("==#", "/=#", "<#", "<=#", ">#", ">=#"):
            self.assertIn('compareSpec(intEmitters, "%s", Rep.INT)' % op, text,
                          "no compareSpec call for " + op)
        self.assertIn(
            "new Spec(2, 1, List.of(arg, arg), List.of(Rep.INT), need(e, name))",
            text, "compareSpec helper shape drift")

    def test_sized_spec_helper_shapes(self) -> None:
        """Sized lanes keep the binary/unary/shift/compare slot shapes."""
        text = PRIMOPS.read_text(encoding="utf-8")
        self.assertIn(
            "new Spec(2, 1, List.of(t, t), List.of(t), need(e, name))",
            text, "sized binarySpec shape drift")
        self.assertIn(
            "SPECS.put(name, new Spec(1, 1, List.of(in), List.of(out), need(e, name)))",
            text, "sized unarySpec shape drift")
        self.assertIn(
            "new Spec(2, 1, List.of(value, Rep.INT), List.of(value), need(e, name))",
            text, "sized shiftSpec shape drift")
        self.assertIn('compareSpec(e, "eq" + type + "#", t)', text,
                      "sized eq registration drift")
        self.assertIn('compareSpec(e, "lt" + type + "#", t)', text,
                      "sized lt registration drift")
        self.assertIn("new Spec(2, 2,", text, "sized quotRem shape drift")

    def test_handler_and_ownership_pins(self) -> None:
        """Handler registrations and the Codegen-owned bijection are intact."""
        tag = TAG.read_text(encoding="utf-8")
        self.assertIn('out.put("dataToTagSmall#", dataToTag)', tag)
        self.assertIn('out.put("dataToTagLarge#", dataToTag)', tag)
        self.assertIn("return HANDLERS.keySet();", tag)
        self.assertIn("out.putAll(CompareFamily.compareEmitters());",
                      INT_FAMILY.read_text(encoding="utf-8"))

    def test_restore_pins_present(self) -> None:
        for path, literal in RESTORE_PINS:
            self.assertIn(literal, path.read_text(encoding="utf-8"),
                          "missing pin %s in %s" % (literal, path.name))

    def test_gate_mirror_accepts_exact(self) -> None:
        for _, op, want_a, want_r in EMITTER_SLOTS:
            self.assertTrue(model_checked(want_a, want_r, want_a, want_r),
                            "mirror rejects exact slots for " + op)

    def test_executed_signed_compare_edges(self) -> None:
        """Dynamic leg: the real signed rows order the full 64-bit range."""
        out = _probe_results()
        for fam, op, x, y, expected in EVAL2:
            if fam != "CompareFamily":
                continue
            key = "EVAL2 %s %s %d %d" % (fam, op, x, y)
            self.assertIn(key, out, "probe missing " + key)
            self.assertEqual(int(out[key]), expected,
                             "wrong order for %s: %s" % (key, out[key]))

    def test_executed_unsigned_and_narrowing_edges(self) -> None:
        """Dynamic leg: Word64 selection, subword wrap, conversions, quotRem."""
        out = _probe_results()
        for fam, op, x, y, expected in EVAL2:
            if fam != "SizedFamily":
                continue
            key = "EVAL2 %s %s %d %d" % (fam, op, x, y)
            self.assertIn(key, out, "probe missing " + key)
            self.assertEqual(int(out[key]), expected,
                             "wrong sized edge for %s: %s" % (key, out[key]))
        for fam, op, x, expected in EVAL1:
            key = "EVAL1 %s %s %d" % (fam, op, x)
            self.assertIn(key, out, "probe missing " + key)
            self.assertEqual(int(out[key]), expected,
                             "wrong conversion for %s: %s" % (key, out[key]))
        for fam, op, x, y, expected in EVALQR:
            key = "EVALQR %s %s %d %d" % (fam, op, x, y)
            self.assertIn(key, out, "probe missing " + key)
            self.assertEqual(int(out[key]), expected,
                             "wrong quotRem pack for %s: %s" % (key, out[key]))
        for (c,) in EVALNZ:
            key = "EVALNZ %d" % c
            self.assertIn(key, out, "probe missing " + key)
            self.assertEqual(int(out[key]), model_select_nonzero(c),
                             "wrong select for %s: %s" % (key, out[key]))

    def test_null_guards_refuse_closed(self) -> None:
        """Dynamic leg: null branch/builder refuse with attributed messages."""
        out = _probe_results()
        self.assertIn("NULL signed", out)
        self.assertTrue(
            out["NULL signed"].startswith("IllegalArgumentException")
            and "branch must not be null" in out["NULL signed"],
            "null branch not refused closed: %s" % out["NULL signed"])
        self.assertIn("NULL selectNonzero", out)
        self.assertTrue(
            out["NULL selectNonzero"].startswith("IllegalArgumentException")
            and "builder must not be null" in out["NULL selectNonzero"],
            "null builder not refused closed: %s"
            % out["NULL selectNonzero"])


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for _, op, want_a, want_r in EMITTER_SLOTS:
            for got in ((want_a + 1, want_r), (want_a, want_r + 1),
                        (99, 99), (0, 99)):
                if got == (want_a, want_r):
                    continue
                self.assertFalse(model_checked(want_a, want_r, got[0], got[1]),
                                 "mirror admits %s/%s" % (op, got))

    def test_gate_mirror_rejects_negative_counts(self) -> None:
        with self.assertRaises(ValueError):
            model_checked(2, 1, -1, 1)

    def test_unsigned_selection_not_in_signed_rows(self) -> None:
        """The compare family stays signed-only: no unsigned order leaks in."""
        text = CMP.read_text(encoding="utf-8")
        self.assertNotIn("unsignedCompare(", text)
        self.assertNotIn("Long.compareUnsigned(", text)
        self.assertNotIn("order(", text)
        sized = SIZED.read_text(encoding="utf-8")
        self.assertIn("boolean unsigned = !signed && bits == 64;", sized)

    def test_handler_gates_not_weakened(self) -> None:
        """The handler refusal messages keep their exact arities."""
        tag = TAG.read_text(encoding="utf-8")
        self.assertIn('" expects a single lifted argument"', tag)
        self.assertIn('" expects a reference-lane argument local"', tag)
        self.assertIn('" expects word/ref lane counts"', tag)
        cmp_text = CMP.read_text(encoding="utf-8")
        for branch in ("ifeq", "ifne", "iflt", "ifle", "ifgt", "ifge"):
            self.assertIn("CodeBuilder::" + branch, cmp_text,
                          "dropped compare row: " + branch)

    def test_no_bare_refusal_without_gate(self) -> None:
        """Every refusing-emitter registration carries its arity gate."""
        tag = TAG.read_text(encoding="utf-8")
        for op in ("dataToTagSmall#", "dataToTagLarge#"):
            self.assertIn('checked("%s", 1, 1,' % op, tag,
                          "unguarded emitter registration for " + op)
        cmp_text = CMP.read_text(encoding="utf-8")
        self.assertIn("checked(row.name(), 2, 1,", cmp_text,
                      "unguarded compare row registration")
