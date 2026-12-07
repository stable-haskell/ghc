# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the testsuite-pixel exception/STM audit (rts/concurrent/primops).

Audit verdict for ``jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java``
and ``jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java``
(``Codegen.java`` untouched):

* Emitter slot-arity bounds (fixed): the ``raise#``/``raiseIO#`` emitter
  indexed ``a[0]`` and the ``getMaskingState#`` emitter indexed ``r[0]``
  with no slot-arity guard, and the ``raiseUnderflow#``/``raiseOverflow#``/
  ``raiseDivZero#`` placeholder emitters silently accepted any slot shape.
  A short array surfaced the JVM's raw ``ArrayIndexOutOfBoundsException``
  (observed pre-fix: ``raiseIO#``/``raise#``/``getMaskingState#`` with
  empty arrays), and a long array was silently admitted. Every indexing
  emitter is now wrapped in ``checked(op, wantArgs, wantResults)`` (the
  ``ArrayFamily`` precedent): off-arity arrays refuse closed with an
  ``IllegalArgumentException`` naming the op and the saw/want shapes,
  exact-arity calls delegate byte-identically. Pins (live ``Primops``
  Spec slot counts, VOID omitted; control-effect emitters always see an
  empty result array from the ``Codegen.primop`` control-effect branch):
  ``raise#`` (1,0), ``raiseIO#`` (1,0), trio (0,0) each,
  ``getMaskingState#`` (0,1, ordinary path).
* Null handler guards (hardened): the non-elided ``catch#``/``catchSTM#``
  reference-lane checks, the elided-handler materialization refusal in
  ``emitInvokeHandlerRefVoid``, and the four runtime frame pushes were
  already fail-closed. The two lazy ``catch#`` capture loops dereferenced
  ``freeLocals()`` elements (``.ref()``/``.slot()``) relying solely on the
  admission re-check above them; a stale registration would have raised a
  raw ``NullPointerException``. Both loops now refuse closed with
  ``Codegen.Failure("catch# elided handler has a null capture local")``
  via the outlined ``failNullCapture`` cold arm; valid shapes are
  byte-identical.
* Masking restoration edges (audited, no change): ``catch#`` normal-RETURN
  exits nested traffic through ``MaskFrame.finishInline`` (folded masks via
  ``CatchFrame.finishNestedInline`` before the catch pop) and bounces with
  frames intact on decline; the synchronous-RAISE inline path restores via
  ``finishInline`` with the ``tryUnwindSyncRaise*Inline`` signed depth and
  bounces intact on handler decline or non-RETURN; ``mask*#`` restores via
  ``finishInline`` on RETURN (identity masks skip the push and pass a
  non-positive depth) and bounces intact otherwise; ``catchSTM#`` performs
  no mask transition by design. All eleven compiler-side descriptors were
  verified against the live RTS signatures. ``CatchStmFamily`` needed no
  production change: handler arity (3), null action/handler guards, the
  reserve check, and the ``(Fiber, Object, Object)`` push descriptor are
  all closed.
* No silent fallbacks: the ``catch#``/mask emitters still throw
  ``IllegalStateException`` unconditionally (Codegen-owned), and no
  ``getOrElse``/``orElse``/``default`` fallback was added anywhere.

* Regression: the guard literals below are present now and absent at the
  pre-fix parent; the scratch emitter probe refuses closed on every
  off-arity shape (pre-fix it raised raw ``ArrayIndexOutOfBoundsException``
  or silently admitted).
* Positive (+): every pinned slot count equals the live Spec slot count
  (control-effect results pinned to 0), every handler arity equals the
  live Spec arity, all masking-restore call sites and RTS descriptors are
  present, and exact-arity emissions still assemble.
* Negative (-): off-arity slot arrays refuse (never silently admitted, never
  raw JVM bounds failures), handler arities are not weakened, and no
  unguarded emitter indexing remains.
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
EXC = COMP / "ExceptionFamily.java"
CATCHSTM = COMP / "CatchStmFamily.java"
PRIMOPS = COMP / "Primops.java"
CATCH_FRAME = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
               / "CatchFrame.java")
MASK_FRAME = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MaskFrame.java"
CATCH_STM_FRAME = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                   / "CatchStmFrame.java")

# (primop, want arg slots, want result slots). Single source of truth.
EMITTER_SLOTS: tuple[tuple[str, int, int], ...] = (
    ("raise#", 1, 0),
    ("raiseIO#", 1, 0),
    ("raiseUnderflow#", 0, 0),
    ("raiseOverflow#", 0, 0),
    ("raiseDivZero#", 0, 0),
    ("getMaskingState#", 0, 1),
)

HANDLER_ARITIES: tuple[tuple[str, int], ...] = (
    ("catch#", 3),
    ("maskAsyncExceptions#", 2),
    ("maskUninterruptible#", 2),
    ("unmaskAsyncExceptions#", 2),
    ("catchSTM#", 3),
)

GUARDS: tuple[str, ...] = (
    "Note [B3 Exception Emitter Slot Arity]",
    "emitter physical slot arity",
    'checked("raise#", 1, 0, raiseEmit)',
    'checked("raiseIO#", 1, 0, raiseEmit)',
    'checked("raiseUnderflow#", 0, 0,',
    'checked("raiseOverflow#", 0, 0,',
    'checked("raiseDivZero#", 0, 0,',
    'checked("getMaskingState#", 0, 1,',
    "catch# elided handler has a null capture local",
)

# (java file, literal fragment) pairs pinning the masking-restoration edges
# and the compiler<->RTS frame descriptors audited (not changed) here.
RESTORE_PINS: tuple[tuple[Path, str], ...] = (
    (EXC, "MaskFrame.finishInline"),
    (EXC, "finishNestedInline"),
    (EXC, "popCompiledInline"),
    (EXC, "tryUnwindSyncRaiseInline"),
    (EXC, "tryUnwindSyncRaiseLazy2Inline"),
    (EXC, "tryUnwindSyncRaiseLazyWideInline"),
    (EXC, "reserveFailed"),
    (EXC, "pushReturnFrameForInline"),
    (CATCHSTM, 'catchSTM# expects action, handler, and State# arguments'),
    (CATCHSTM, "reference-lane action and handler locals"),
    (CATCHSTM, "reserveFailed"),
    (CATCH_STM_FRAME, "public static boolean push(Fiber f, Object action, Object handler)"),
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
    """Pinned (or PATH) javac/java pair, or None when unavailable."""
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file():
            return str(javac), str(java)
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java:
        return javac, java
    return None


def _probe_results() -> dict[str, str]:
    """Drive the live emitters with off- and exact-arity slot arrays.

    Compiles a scratch probe (tempdir, never committed) against the built
    compiler classes and runs it. Returns op/shape -> outcome lines.
    """
    found = _jdk()
    if found is None:
        raise unittest.SkipTest("no JDK available")
    javac, java = found
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in ("rts", "compiler"))
    for mod in ("rts", "compiler"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    probe = (
        "import ghcjvm.compiler.ExceptionFamily;\n"
        "import ghcjvm.compiler.Primops;\n"
        "import java.lang.classfile.ClassFile;\n"
        "import java.lang.constant.ClassDesc;\n"
        "import java.lang.constant.MethodTypeDesc;\n"
        "import static java.lang.constant.ConstantDescs.CD_void;\n"
        "public final class PixelProbe {\n"
        "  static String run(String op, int[] a, int[] r) {\n"
        "    Primops.Emitter e = new ExceptionFamily().emitters().get(op);\n"
        "    final String[] outcome = new String[1];\n"
        "    try {\n"
        "      ClassFile.of().build(ClassDesc.of(\"PixelProbeDump\"), clb -> {\n"
        "        clb.withMethod(\"m\", MethodTypeDesc.of(CD_void),\n"
        "            ClassFile.ACC_STATIC,\n"
        "            mb -> mb.withCode(cob -> {\n"
        "              try { e.emit(cob, a, r); outcome[0] = \"ADMITTED\"; }\n"
        "              catch (Throwable t) {\n"
        "                outcome[0] = t.getClass().getSimpleName() + \": \"\n"
        "                    + t.getMessage();\n"
        "              }\n"
        "              cob.return_();\n"
        "            }));\n"
        "      });\n"
        "    } catch (Throwable t) {\n"
        "      outcome[0] = \"BUILD-\" + t.getClass().getSimpleName();\n"
        "    }\n"
        "    return op + \" \" + a.length + \" \" + r.length + \" \" + outcome[0];\n"
        "  }\n"
        "  public static void main(String[] args) {\n"
    )
    for op, want_a, want_r in EMITTER_SLOTS:
        probe += ('    System.out.println(run("%s", new int[%d], new int[%d]));\n'
                  % (op, want_a, want_r))
        bad_a = want_a + 1
        bad_r = want_r + 1 if want_r == 0 else want_r - 1
        probe += ('    System.out.println(run("%s", new int[%d], new int[%d]));\n'
                  % (op, bad_a, want_r))
        probe += ('    System.out.println(run("%s", new int[%d], new int[%d]));\n'
                  % (op, want_a, bad_r))
    probe += "  }\n}\n"
    with tempfile.TemporaryDirectory(prefix="pixel-probe-") as tmp:
        src = Path(tmp) / "PixelProbe.java"
        src.write_text(probe, encoding="utf-8")
        build = subprocess.run(
            [javac, "-cp", cp, "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", cp + ":" + tmp, "PixelProbe"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError("probe run failed: %s" % run.stderr[-2000:])
        out: dict[str, str] = {}
        for line in run.stdout.splitlines():
            parts = line.split(" ", 3)
            if len(parts) == 4:
                out["%s %s %s" % (parts[0], parts[1], parts[2])] = parts[3]
        return out


def model_checked(want_a: int, want_r: int, got_a: int, got_r: int) -> bool:
    """Mirror of the checked() gate: exact slot shape admits, else refuse."""
    if got_a < 0 or got_r < 0:
        raise ValueError("negative slot count")
    return got_a == want_a and got_r == want_r


def _nonvoid_slots(rep_list: str) -> int:
    return sum(1 for rep in rep_list.split(",")
               if rep.strip() and "VOID" not in rep)


class PixelRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_guard_literals_present(self) -> None:
        text = EXC.read_text(encoding="utf-8")
        for literal in GUARDS:
            self.assertIn(literal, text, "missing guard: %s" % literal)

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: neither guard family existed at the pre-fix parent."""
        rel = str(EXC.relative_to(ROOT))
        parent = _fix_parent("emitter physical slot arity", rel)
        old = _show(parent, rel)
        self.assertNotIn("emitter physical slot arity", old,
                         "arity guard predates the fix")
        self.assertNotIn("has a null capture local", old,
                         "null-capture guard predates the fix")

    def test_note_absent_before_fix(self) -> None:
        rel = str(EXC.relative_to(ROOT))
        parent = _fix_parent("Note [B3 Exception Emitter Slot Arity]", rel)
        old = _show(parent, rel)
        self.assertNotIn("Note [B3 Exception Emitter Slot Arity]", old,
                         "Note predates the fix")

    def test_off_arities_refuse_closed(self) -> None:
        """Dynamic leg: every off-arity shape refuses with the arity message."""
        out = _probe_results()
        for op, want_a, want_r in EMITTER_SLOTS:
            bad_a = want_a + 1
            bad_r = want_r + 1 if want_r == 0 else want_r - 1
            for shape in ("%s %d %d" % (op, bad_a, want_r),
                          "%s %d %d" % (op, want_a, bad_r)):
                self.assertIn(shape, out, "probe missing " + shape)
                self.assertTrue(
                    out[shape].startswith("IllegalArgumentException")
                    and "emitter physical slot arity" in out[shape]
                    and "want (%d,%d)" % (want_a, want_r) in out[shape],
                    "not a closed refusal for %s: %s" % (shape, out[shape]))

    def test_exact_arities_still_emit(self) -> None:
        """Dynamic leg: exact-arity shapes still assemble (no over-refusal)."""
        out = _probe_results()
        for op, want_a, want_r in EMITTER_SLOTS:
            shape = "%s %d %d" % (op, want_a, want_r)
            self.assertIn(shape, out, "probe missing " + shape)
            self.assertEqual(out[shape], "ADMITTED",
                             "exact arity refused for " + shape)


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_slot_pins_match_live_spec(self) -> None:
        """Every pinned slot count equals the live Primops Spec slot count."""
        text = PRIMOPS.read_text(encoding="utf-8")
        control = ("raise#", "raiseIO#", "raiseUnderflow#", "raiseOverflow#",
                   "raiseDivZero#")
        doc_arity = {"raise#": 1, "raiseIO#": 2, "raiseUnderflow#": 1,
                     "raiseOverflow#": 1, "raiseDivZero#": 1,
                     "getMaskingState#": 1}
        for op, want_a, want_r in EMITTER_SLOTS:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), doc_arity[op],
                             "document arity drift for " + op)
            arg_slots = _nonvoid_slots(found.group(3))
            result_slots = _nonvoid_slots(found.group(4))
            # The compiler always passes exactly argSlots(); the
            # control-effect branch always passes an empty result array.
            self.assertEqual(want_a, arg_slots, "arg slot drift for " + op)
            self.assertEqual(want_r, 0 if op in control else result_slots,
                             "result slot drift for " + op)
        # Control-effect routing pins (both registries agree).
        exc_text = EXC.read_text(encoding="utf-8")
        for op in control:
            self.assertIn('"%s"' % op, exc_text, op + " missing in family")
            self.assertIn('"%s"' % op, text, op + " missing in Spec table")

    def test_handler_arities_match_live_spec(self) -> None:
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, arity in HANDLER_ARITIES:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), arity,
                             "Spec arity drift for " + op)

    def test_restore_and_descriptor_pins_present(self) -> None:
        for path, literal in RESTORE_PINS:
            self.assertIn(literal, path.read_text(encoding="utf-8"),
                          "missing pin %s in %s" % (literal, path.name))

    def test_gate_mirror_accepts_exact(self) -> None:
        for op, want_a, want_r in EMITTER_SLOTS:
            self.assertTrue(model_checked(want_a, want_r, want_a, want_r),
                            "mirror rejects exact slots for " + op)
            for size in range(0, 4):
                self.assertEqual(model_checked(0, 0, size, 0), size == 0,
                                 "mirror wrong for %s/%d" % (op, size))


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for op, want_a, want_r in EMITTER_SLOTS:
            bad_a = want_a + 1
            bad_r = want_r + 1 if want_r == 0 else want_r - 1
            for got in ((bad_a, want_r), (want_a, bad_r), (99, 99), (0, 99)):
                if got == (want_a, want_r):
                    continue
                self.assertFalse(model_checked(want_a, want_r, got[0], got[1]),
                                 "mirror admits %s/%s" % (op, got))

    def test_handler_arities_not_weakened(self) -> None:
        """The codegen-owned handler gates keep their exact arities."""
        text = EXC.read_text(encoding="utf-8")
        self.assertIn('"catch# expects action, handler, and State# arguments"',
                      text)
        self.assertIn('" expects an action and State# arguments"', text)
        stm = CATCHSTM.read_text(encoding="utf-8")
        self.assertIn('"catchSTM# expects action, handler, and State# arguments"',
                      stm)

    def test_no_unguarded_emitter_indexing(self) -> None:
        """Every indexing emitter row is wrapped in checked(...)."""
        text = EXC.read_text(encoding="utf-8")
        for op, _, _ in EMITTER_SLOTS:
            self.assertIsNone(
                re.search(r'out\.put\("%s", (?!checked\()' % re.escape(op), text),
                "unguarded emitter row for " + op)
        # The Codegen-owned emitters still throw unconditionally.
        self.assertIn("must be emitted by Codegen", text)
        self.assertIn("must be emitted by Codegen", CATCHSTM.read_text(
            encoding="utf-8"))

    def test_no_silent_fallback_seams(self) -> None:
        for path in (EXC, CATCHSTM):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("getOrDefault", text, "silent fallback in %s"
                             % path.name)


if __name__ == "__main__":
    unittest.main()
