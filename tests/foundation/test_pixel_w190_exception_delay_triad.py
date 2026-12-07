# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w190-07 concurrent/deSugar exception/STM/delay audit.

Audit verdict for ``jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java`` and
``jvm/compiler/src/ghcjvm/compiler/DelayFamily.java``
(``Codegen.java``, ``Primops.java`` and ``jvm/rts`` are read-only oracles):

* Emitter slot-arity bounds (fixed): the Codegen-owned refusing emitters
  for ``catch#``, ``maskAsyncExceptions#``, ``maskUninterruptible#``,
  ``unmaskAsyncExceptions#`` and ``catchSTM#`` threw the bare
  ``IllegalStateException`` owner refusal for every slot shape, so a
  direct misuse with the wrong physical slots carried no arity signal
  (observed pre-fix: ``catch#``/``mask*``/``catchSTM#`` with ``(9,9)``
  slots still reported only "must be emitted by Codegen"). Every refusing
  emitter is now wrapped in ``checked(op, wantArgs, wantResults)`` (the
  ``ArrayFamily`` precedent): off-arity arrays refuse closed with an
  ``IllegalArgumentException`` naming the op and the saw/want shapes,
  while the exact physical shape still refuses with the owner
  ``IllegalStateException``. Pins (live ``Primops`` Spec slot counts,
  VOID omitted; the control-effect branch always passes an empty result
  array): ``catch#`` (2,0), each ``mask*`` (1,0), ``catchSTM#`` (2,0).
  Valid flows never reach these emitters (Codegen-owned dispatch goes to
  the handlers), so valid emission is byte-identical. ``delay#`` already
  carried ``checked("delay#", 1, 0)``: pinned, not changed.
* Masking/interruptibility edges (audited, pinned): the ``catch#``
  nested-mask fold still admits only interruptible/uninterruptible
  wrappers (an unmask wrapper cannot fold: the packed tag bits encode
  only the two masked values); ``catchSTM#`` performs no mask transition
  by design (child transaction under the ambient mask; retry/async
  bypass the handler in ``CatchStmFrame.shouldBypass`` with
  abort/read-retention); ``delay#`` performs no mask transition by design
  (interruptible sleep: BLOCK parks without touching ``f.mask`` so a
  pending asynchronous exception stays deliverable, FAULT propagates).
  Neither STM/delay handler stores ``f.mask`` nor installs a mask frame.
* No silent fallbacks: the refusing emitters still throw
  ``IllegalStateException`` on the exact shape, and no
  ``getOrElse``/``orElse``/``default`` fallback was added anywhere.

* Regression: the new guard literals are present now and absent at the
  pre-fix parent; the unguarded registrations are gone; the dynamic probe
  refuses closed on every off-arity shape (pre-fix it reported only the
  owner refusal) while exact shapes still reach the owner refusal.
* Positive (+): every pinned slot count equals the live Spec slot count
  (control-effect results pinned to 0), every handler arity equals the
  live Spec arity, all masking/interruptibility pins are present, and
  exact-shape emissions still reach their owner refusal (no over-refusal).
* Negative (-): off-arity slot arrays refuse with the arity message (never
  silently admitted, never the bare owner refusal), handler arities are
  not weakened, and no unguarded Codegen-owned emitter registration
  remains.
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
DELAY = COMP / "DelayFamily.java"
PRIMOPS = COMP / "Primops.java"
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CATCH_STM_FRAME = RTS / "CatchStmFrame.java"
DELAY_RTS = RTS / "Delay.java"

# (family class, primop, want arg slots, want result slots).
REFUSING_EMITTERS: tuple[tuple[str, str, int, int], ...] = (
    ("ExceptionFamily", "catch#", 2, 0),
    ("ExceptionFamily", "maskAsyncExceptions#", 1, 0),
    ("ExceptionFamily", "maskUninterruptible#", 1, 0),
    ("ExceptionFamily", "unmaskAsyncExceptions#", 1, 0),
    ("CatchStmFamily", "catchSTM#", 2, 0),
    ("DelayFamily", "delay#", 1, 0),
)

HANDLER_ARITIES: tuple[tuple[str, int], ...] = (
    ("catch#", 3),
    ("maskAsyncExceptions#", 2),
    ("maskUninterruptible#", 2),
    ("unmaskAsyncExceptions#", 2),
    ("catchSTM#", 3),
    ("delay#", 2),
)

NEW_GUARDS: tuple[tuple[Path, str], ...] = (
    (EXC, "Note [W190-07 Codegen-owned emitter arity gates]"),
    (EXC, 'checked("catch#", 2, 0, codegenOwned)'),
    (EXC, 'checked("maskAsyncExceptions#", 1, 0, maskOwned)'),
    (EXC, 'checked("maskUninterruptible#", 1, 0, maskOwned)'),
    (EXC, 'checked("unmaskAsyncExceptions#", 1, 0, maskOwned)'),
    (CATCHSTM, "Note [W190-07 catchSTM# emitter arity gate]"),
    (CATCHSTM, "Note [W190-07 catchSTM# masking]"),
    (CATCHSTM, 'checked("catchSTM#", 2, 0, codegenOwned)'),
    (CATCHSTM, 'catchstm ".concat(op).concat(" emitter physical slot arity'),
    (DELAY, "Note [W190-07 delay# interruptibility]"),
)

# Unguarded registrations present before the fix, gone after.
OLD_REGISTRATIONS: tuple[tuple[Path, str], ...] = (
    (EXC, 'out.put("catch#", codegenOwned)'),
    (EXC, 'out.put("maskAsyncExceptions#", maskOwned)'),
    (CATCHSTM, 'out.put("catchSTM#", codegenOwned)'),
)

# (java file, literal fragment) pins for the audited masking and
# interruptibility edges (behavior unchanged, presence pinned).
RESTORE_PINS: tuple[tuple[Path, str], ...] = (
    (EXC, "masked.newMask() == Abi.MASKED_INTERRUPTIBLE"),
    (EXC, "masked.newMask() == Abi.MASKED_UNINTERRUPTIBLE"),
    (EXC, "wrapper cannot fold"),
    (EXC, "MaskFrame.finishInline"),
    (CATCHSTM, "reference-lane action and handler locals"),
    (CATCHSTM, "reserveFailed"),
    (CATCH_STM_FRAME,
     "public static boolean push(Fiber f, Object action, Object handler)"),
    (CATCH_STM_FRAME, "static boolean shouldBypass(Fiber f)"),
    (DELAY_RTS, "long ms = us <= 0 ? 0 : (us - 1) / 1000 + 1;"),
    (DELAY, 'checked("delay#", 1, 0,'),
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
    """Drive the refusing emitters with exact and off-arity slot arrays.

    Compiles a scratch probe (tempdir, never committed) against the built
    compiler classes and runs it. Returns op -> outcome lines.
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
        "import ghcjvm.compiler.CatchStmFamily;\n"
        "import ghcjvm.compiler.DelayFamily;\n"
        "import ghcjvm.compiler.ExceptionFamily;\n"
        "import ghcjvm.compiler.Primops;\n"
        "import java.lang.classfile.ClassFile;\n"
        "import java.lang.constant.ClassDesc;\n"
        "import java.lang.constant.MethodTypeDesc;\n"
        "import static java.lang.constant.ConstantDescs.CD_void;\n"
        "public final class PixelProbe190 {\n"
        "  static Primops.Emitter emitter(String fam, String op) {\n"
        "    return switch (fam) {\n"
        "      case \"ExceptionFamily\" -> new ExceptionFamily().emitters().get(op);\n"
        "      case \"CatchStmFamily\" -> new CatchStmFamily().emitters().get(op);\n"
        "      case \"DelayFamily\" -> new DelayFamily().emitters().get(op);\n"
        "      default -> throw new IllegalArgumentException(fam);\n"
        "    };\n"
        "  }\n"
        "  static String run(String fam, String op, int[] a, int[] r) {\n"
        "    Primops.Emitter e = emitter(fam, op);\n"
        "    final String[] outcome = new String[1];\n"
        "    try {\n"
        "      ClassFile.of().build(ClassDesc.of(\"PixelProbe190Dump\"), clb -> {\n"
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
        "    return fam + \" \" + op + \" \" + a.length + \" \" + r.length\n"
        "        + \" \" + outcome[0];\n"
        "  }\n"
        "  public static void main(String[] args) {\n"
    )
    for fam, op, want_a, want_r in REFUSING_EMITTERS:
        probe += ('    System.out.println(run("%s", "%s", new int[%d], new int[%d]));\n'
                  % (fam, op, want_a, want_r))
        bad_a = want_a + 1
        bad_r = want_r + 1
        probe += ('    System.out.println(run("%s", "%s", new int[%d], new int[%d]));\n'
                  % (fam, op, bad_a, want_r))
        probe += ('    System.out.println(run("%s", "%s", new int[%d], new int[%d]));\n'
                  % (fam, op, want_a, bad_r))
    probe += "  }\n}\n"
    with tempfile.TemporaryDirectory(prefix="pixel-probe-190-") as tmp:
        src = Path(tmp) / "PixelProbe190.java"
        src.write_text(probe, encoding="utf-8")
        build = subprocess.run(
            [javac, "-cp", cp, "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", cp + ":" + tmp, "PixelProbe190"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError("probe run failed: %s" % run.stderr[-2000:])
        out: dict[str, str] = {}
        for line in run.stdout.splitlines():
            parts = line.split(" ", 4)
            if len(parts) == 5:
                out["%s %s %s %s" % (parts[0], parts[1], parts[2], parts[3])] = (
                    parts[4])
        return out


def _shapes(fam: str, op: str, want_a: int, want_r: int) -> tuple[str, str, str]:
    exact = "%s %s %d %d" % (fam, op, want_a, want_r)
    bad_a = "%s %s %d %d" % (fam, op, want_a + 1, want_r)
    bad_r = "%s %s %d %d" % (fam, op, want_a, want_r + 1)
    return exact, bad_a, bad_r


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
        for path, literal in NEW_GUARDS:
            self.assertIn(literal, path.read_text(encoding="utf-8"),
                          "missing guard %s in %s" % (literal, path.name))

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: the new arity gates postdate the pre-fix parent."""
        cases = (
            (EXC, "Note [W190-07 Codegen-owned emitter arity gates]"),
            (EXC, 'checked("catch#", 2, 0, codegenOwned)'),
            (EXC, 'checked("maskAsyncExceptions#", 1, 0, maskOwned)'),
            (CATCHSTM, "Note [W190-07 catchSTM# emitter arity gate]"),
            (CATCHSTM, 'checked("catchSTM#", 2, 0, codegenOwned)'),
            (DELAY, "Note [W190-07 delay# interruptibility]"),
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

        Pre-fix these shapes reported only the bare Codegen-owned refusal,
        so this leg failed before the fix.
        """
        out = _probe_results()
        for fam, op, want_a, want_r in REFUSING_EMITTERS:
            _, bad_a, bad_r = _shapes(fam, op, want_a, want_r)
            for shape in (bad_a, bad_r):
                self.assertIn(shape, out, "probe missing " + shape)
                self.assertTrue(
                    out[shape].startswith("IllegalArgumentException")
                    and "emitter physical slot arity" in out[shape]
                    and "want (%d,%d)" % (want_a, want_r) in out[shape],
                    "not a closed arity refusal for %s: %s"
                    % (shape, out[shape]))

    def test_exact_shapes_reach_owner_refusal(self) -> None:
        """Dynamic leg: exact shapes still reach the Codegen-owned refusal."""
        out = _probe_results()
        for fam, op, want_a, want_r in REFUSING_EMITTERS:
            exact, _, _ = _shapes(fam, op, want_a, want_r)
            self.assertIn(exact, out, "probe missing " + exact)
            self.assertTrue(
                out[exact].startswith("IllegalStateException")
                and "must be emitted by Codegen" in out[exact],
                "exact shape over-refused for %s: %s" % (exact, out[exact]))


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_slot_pins_match_live_spec(self) -> None:
        """Every pinned slot count equals the live Primops Spec slot count."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for _, op, want_a, want_r in REFUSING_EMITTERS:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            arg_slots = _nonvoid_slots(found.group(3))
            result_slots = _nonvoid_slots(found.group(4))
            # Handlers see every arg slot; the control-effect branch always
            # passes an empty result array, the ordinary path the Spec slots.
            self.assertEqual(want_a, arg_slots, "arg slot drift for " + op)
            if op == "delay#":
                self.assertEqual(want_r, result_slots,
                                 "result slot drift for " + op)
            else:
                self.assertEqual(want_r, 0,
                                 "control-effect results must stay empty for "
                                 + op)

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

    def test_no_mask_transition_in_stm_delay_handlers(self) -> None:
        """catchSTM#/delay# install no mask frame and store no mask."""
        for path in (CATCHSTM, DELAY):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn('"mask"', text,
                             "mask field access in %s" % path.name)
            self.assertNotIn("CD_MASK_FRAME", text,
                             "mask frame install in %s" % path.name)
            self.assertNotIn("MaskFrame.push", text,
                             "mask frame push in %s" % path.name)

    def test_gate_mirror_accepts_exact(self) -> None:
        for _, op, want_a, want_r in REFUSING_EMITTERS:
            self.assertTrue(model_checked(want_a, want_r, want_a, want_r),
                            "mirror rejects exact slots for " + op)


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for _, op, want_a, want_r in REFUSING_EMITTERS:
            for got in ((want_a + 1, want_r), (want_a, want_r + 1),
                        (99, 99), (0, 99)):
                if got == (want_a, want_r):
                    continue
                self.assertFalse(model_checked(want_a, want_r, got[0], got[1]),
                                 "mirror admits %s/%s" % (op, got))

    def test_handler_arities_not_weakened(self) -> None:
        """The handler gates keep their exact arities."""
        text = EXC.read_text(encoding="utf-8")
        self.assertIn('"catch# expects action, handler, and State# arguments"',
                      text)
        self.assertIn('" expects an action and State# arguments"', text)
        stm = CATCHSTM.read_text(encoding="utf-8")
        self.assertIn('"catchSTM# expects action, handler, and State# arguments"',
                      stm)
        delay = DELAY.read_text(encoding="utf-8")
        self.assertIn('"delay# expects Int# and State# arguments"', delay)
        self.assertIn('"delay# expects an Int# word local"', delay)

    def test_no_bare_owner_refusal_without_gate(self) -> None:
        """Every Codegen-owned emitter registration carries its arity gate."""
        for path, op, want_a, want_r in (
                (EXC, "catch#", 2, 0),
                (EXC, "maskAsyncExceptions#", 1, 0),
                (EXC, "maskUninterruptible#", 1, 0),
                (EXC, "unmaskAsyncExceptions#", 1, 0),
                (CATCHSTM, "catchSTM#", 2, 0),
                (DELAY, "delay#", 1, 0)):
            text = path.read_text(encoding="utf-8")
            self.assertIn('checked("%s", %d, %d,' % (op, want_a, want_r), text,
                          "unguarded emitter registration for " + op)


if __name__ == "__main__":
    unittest.main()
