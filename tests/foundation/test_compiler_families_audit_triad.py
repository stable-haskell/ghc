# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the compiler-families audit (lane compiler-families-audit).

Audit verdict for ``jvm/compiler/src/ghcjvm/compiler/*Family.java``:

* Twelve codegen handlers indexed their argument lists (``args.get(i)`` /
  ``op.args().get(i)``) with no fail-closed arity gate: a short argument
  list raised a raw ``IndexOutOfBoundsException`` instead of
  ``Codegen.Failure``. The production ``Codegen.primop`` path re-checks
  arity against the live ``Spec`` before dispatch, so the crash was
  reachable only through direct handler invocation (family checks, future
  call sites) — but the newest family (``ApStackValFamily``) already guards
  explicitly, and eleven older handlers did not. All twelve now guard
  first (arities pinned against live ``Primops.spec``):
  takeMVar#/readMVar# (2), putMVar# (3), killThread# (3), mkWeak# (4),
  mkWeakNoFinalizer# (3), addCFinalizerToWeak# (6), deRefWeak#/
  finalizeWeak# (2), whereFrom# (3), annotateStack# (3), catchSTM# (3),
  catch# (3), maskAsyncExceptions#/maskUninterruptible#/
  unmaskAsyncExceptions# (2), atomically# (2), catchRetry# (3),
  dataToTagSmall#/dataToTagLarge# (1), tagToEnum# (1).
* One ``Note`` defect: ``StmFamily`` referenced
  ``See Note [Slice-B Pap-Free Lazy Atomically Frame]`` whose definition
  lives in ``jvm/rts`` — dangling under the lane's ``--check jvm/compiler``
  scope. Repaired by defining the compiler-side contract locally as
  ``Note [Lazy atomically action shape]`` (R3 precedent from the Hs-LLVM
  lane: define locally, point the use site at the local definition) while
  keeping a plain-prose pointer to the RTS home. No ``*Family.java`` file
  reports any lint finding now.
* No silent fallbacks on unknown sub-ops (no ``default:``/``getOrDefault``/
  ``orElse`` in any ``*Family.java``) and no unguarded ``.local().slot()``
  derefs beyond the lane-checked ``refArg``/lane gates: audited, not edited.
  The remaining ``--check jvm/compiler`` findings live in coordinator-owned
  files outside this lane (``Admission.java`` et al.): reported, not edited.

* Regression: the exact guard literals below are present in the ten fixed
  family files, the new Note def/ref pair is present in ``StmFamily`` with
  the old cross-scope wording gone, every guard literal is absent at the
  pre-fix parent (resolved via ``git log --reverse --format=%P
  -S <marker>``, falling back to ``HEAD`` when uncommitted), the scoped
  lint reports zero ``*Family.java`` findings, and the standalone
  ``CompilerFamiliesAuditCheck`` prints its exact 207-check line.
* Positive (+): every pinned arity equals the live ``Primops.spec`` arity,
  every handler is registered and codegen-owned with a refusing plain
  emitter, and exact-arity calls reach their lane gates (the Java check's
  pass-through legs); the Python mirror below accepts exactly the pinned
  arities on boundary sizes 0..8.
* Negative (-): short, long, and empty argument lists refuse fail-closed
  (the Java check's 81 refusal legs, re-pinned here), the Python mirror
  refuses every off-arity size, and a synthetic dangling ``See Note`` is
  still flagged by the gate, so the Note leg cannot pass vacuously.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
TEST = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
PRIMOPS = COMP / "Primops.java"
STM = COMP / "StmFamily.java"
RTS_FRAME = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
             / "AtomicallyFrame.java")
JAVA_CHECK = TEST / "CompilerFamiliesAuditCheck.java"

# (family file, primop, pinned arity). The single source of truth for the
# guard pins, the spec pins, and the check-count arithmetic below.
CASES: tuple[tuple[str, str, int], ...] = (
    ("MVarFamily.java", "takeMVar#", 2),
    ("MVarFamily.java", "putMVar#", 3),
    ("MVarFamily.java", "readMVar#", 2),
    ("ThreadFamily.java", "killThread#", 3),
    ("WeakFamily.java", "mkWeak#", 4),
    ("WeakFamily.java", "mkWeakNoFinalizer#", 3),
    ("WeakFamily.java", "addCFinalizerToWeak#", 6),
    ("WeakFamily.java", "deRefWeak#", 2),
    ("WeakFamily.java", "finalizeWeak#", 2),
    ("WhereFromFamily.java", "whereFrom#", 3),
    ("AnnotateStackFamily.java", "annotateStack#", 3),
    ("CatchStmFamily.java", "catchSTM#", 3),
    ("ExceptionFamily.java", "catch#", 3),
    ("ExceptionFamily.java", "maskAsyncExceptions#", 2),
    ("ExceptionFamily.java", "maskUninterruptible#", 2),
    ("ExceptionFamily.java", "unmaskAsyncExceptions#", 2),
    ("StmFamily.java", "atomically#", 2),
    ("StmFamily.java", "catchRetry#", 3),
    ("TagFamily.java", "dataToTagSmall#", 1),
    ("TagFamily.java", "dataToTagLarge#", 1),
    ("TagToEnumFamily.java", "tagToEnum#", 1),
)

# Exact guard literals introduced by the fix (one per handler site; files
# with several handlers contribute several literals).
GUARDS: tuple[tuple[str, str], ...] = (
    ("MVarFamily.java", '" expects MVar# and State# arguments"'),
    ("MVarFamily.java", '" expects MVar#, value, and State# arguments"'),
    ("ThreadFamily.java", '" expects ThreadId#, exception, and State# arguments"'),
    ("WeakFamily.java", '" expects key, value, finalizer, and State# arguments"'),
    ("WeakFamily.java", '" expects key, value, and State# arguments"'),
    ("WeakFamily.java", '" expects function, data, flag, env, weak, and State# arguments"'),
    ("WeakFamily.java", '" expects a Weak# and State# arguments"'),
    ("WhereFromFamily.java", '" expects a value, an out buffer, and State# arguments"'),
    ("AnnotateStackFamily.java", '"annotateStack# expects annotation, action, and State# arguments"'),
    ("CatchStmFamily.java", '"catchSTM# expects action, handler, and State# arguments"'),
    ("ExceptionFamily.java", '"catch# expects action, handler, and State# arguments"'),
    ("ExceptionFamily.java", '" expects an action and State# arguments"'),
    ("StmFamily.java", '"atomically# expects an action and State# arguments"'),
    ("StmFamily.java", '"catchRetry# expects left, right, and State# arguments"'),
    ("TagFamily.java", '" expects a single lifted argument"'),
    ("TagToEnumFamily.java", '"tagToEnum# expects a single Int# argument"'),
)

NOTE_DEF = "Note [Lazy atomically action shape]"
NOTE_SEE = "See Note [Lazy atomically action shape]"
OLD_NOTE_REF = "See Note [Slice-B Pap-Free Lazy Atomically Frame]"

# 21 cases x (handler + owned + spec + spec-arity + emitter-or-absent = 5)
# + refusal legs (arity 1: {0,+1,+2} = 3 each x3; else {0,-1,+1,+2} = 4
# each x18) + 21 pass-through legs = 105 + 81 + 21.
EXPECTED_JAVA_CHECKS = 207

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+),')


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
    """Parent commit before the lane's marker landed.

    Resolves via ``git log --reverse --format=%P -S <marker>`` (no
    ``-n 1``); falls back to ``HEAD`` when the marker is uncommitted.
    """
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


def _load_lint():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_CHECK_OUT: dict[str, str] = {}


def _run_java(cls: str) -> str:
    """Run the standalone audit check against the built modules."""
    if cls in _CHECK_OUT:
        return _CHECK_OUT[cls]
    java_home = os.environ.get("JAVA_HOME", "")
    pinned = str(Path(java_home) / "bin" / "java") if java_home else ""
    if pinned and Path(pinned).is_file() and os.access(pinned, os.X_OK):
        java = pinned
    else:
        java = shutil.which("java")
    if java is None:
        raise unittest.SkipTest("no java runtime available")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "validator", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, text=True, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError("%s rc=%d stderr=%s"
                             % (cls, proc.returncode, proc.stderr[-2000:]))
    _CHECK_OUT[cls] = proc.stdout
    return proc.stdout


def model_gate(arity: int, argc: int) -> bool:
    """Mirror of the handler arity gates: exact arity passes, else refuse."""
    if argc < 0:
        raise ValueError("negative argc")
    return argc == arity


class FamiliesAuditRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_guard_literals_present(self) -> None:
        for rel, literal in GUARDS:
            text = (COMP / rel).read_text(encoding="utf-8")
            self.assertIn(literal, text,
                          "missing guard in %s: %s" % (rel, literal))

    def test_guards_absent_before_fix(self) -> None:
        """Failing-first: no guard literal existed at the pre-fix parent."""
        parent = _fix_parent(NOTE_DEF, str(STM.relative_to(ROOT)))
        for rel, literal in GUARDS:
            old = _show(parent, str((COMP / rel).relative_to(ROOT)))
            self.assertNotIn(literal, old,
                             "guard predates the fix in %s: %s" % (rel, literal))

    def test_note_repaired_and_old_wording_gone(self) -> None:
        text = STM.read_text(encoding="utf-8")
        self.assertIn(NOTE_DEF, text, "local Note definition missing")
        self.assertIn(NOTE_SEE, text, "local See Note reference missing")
        self.assertNotIn(OLD_NOTE_REF, text,
                         "cross-scope dangling wording remains")
        # The RTS home Note is untouched (this lane does not move it).
        self.assertIn("Note [Slice-B Pap-Free Lazy Atomically Frame]",
                      RTS_FRAME.read_text(encoding="utf-8"))

    def test_note_absent_before_fix(self) -> None:
        parent = _fix_parent(NOTE_DEF, str(STM.relative_to(ROOT)))
        old = _show(parent, str(STM.relative_to(ROOT)))
        self.assertNotIn(NOTE_DEF, old, "Note predates the fix")

    def test_family_files_lint_clean(self) -> None:
        lint = _load_lint()
        paths = [COMP / ("%s" % f) for f in sorted({c[0] for c in CASES})]
        findings, _ = lint.lint_roots(paths)
        self.assertEqual(findings, [],
                         "family findings remain: %r" % (findings,))

    def test_java_check_green(self) -> None:
        out = _run_java("ghcjvm.compiler.CompilerFamiliesAuditCheck")
        self.assertIn("families-audit-checks %d" % EXPECTED_JAVA_CHECKS, out)


class FamiliesAuditPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_spec_arities_match_pins(self) -> None:
        """Every pinned arity equals the live Primops Spec arity."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for _, op, arity in CASES:
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), arity,
                             "Spec arity drift for " + op)

    def test_handlers_registered_and_owned(self) -> None:
        for rel, op, _ in CASES:
            text = (COMP / rel).read_text(encoding="utf-8")
            self.assertIn('"%s"' % op, text,
                          "handler row missing for " + op)

    def test_gate_mirror_accepts_exact_arities(self) -> None:
        for _, op, arity in CASES:
            self.assertTrue(model_gate(arity, arity),
                            "mirror rejects exact arity for " + op)
            # Boundary sizes around every pinned arity.
            for size in range(0, 9):
                self.assertEqual(model_gate(arity, size), size == arity,
                                 "mirror wrong for %s/%d" % (op, size))


class FamiliesAuditNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for _, op, arity in CASES:
            for bad in (0, max(0, arity - 1), arity + 1, arity + 2, 99):
                if bad == arity:
                    continue
                self.assertFalse(model_gate(arity, bad),
                                 "mirror admits %s/%d" % (op, bad))

    def test_gate_still_flags_dangling_notes(self) -> None:
        """The Note leg is not vacuous: a dangling See Note is flagged."""
        import tempfile
        lint = _load_lint()
        with tempfile.TemporaryDirectory(prefix="families-audit-") as tmp:
            probe = Path(tmp) / "Dangling.java"
            probe.write_text(
                "package probe;\n"
                "public final class Dangling {\n"
                "  // See Note [No Such Note Anywhere]\n"
                "  void f() {}\n"
                "}\n",
                encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "note-dangling"
                    and f["name"] == "No Such Note Anywhere"
                    for f in findings),
                "gate must flag a dangling See Note")

    def test_java_refusal_legs_pinned(self) -> None:
        """All 81 off-arity shapes refuse (no silent admission)."""
        out = _run_java("ghcjvm.compiler.CompilerFamiliesAuditCheck")
        self.assertIn("families-audit-checks %d" % EXPECTED_JAVA_CHECKS, out)


if __name__ == "__main__":
    unittest.main()
