# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the nofib `spectral/lcss` compile refusal.

Defect: `KnownHofSpecializePass` rewrote a self-recursive accumulator
call to a freshly synthesized `$hofspec` clone carrying one argument
too many for the clone layout, and the batch driver refused the
document: `call of Main.$sfindk$hofspec0 passes representations [int],
and the binding takes [lifted]` (`job-1364`, `run_nofib.py --speed
fast --only lcss --jvm temurin`).

Root cause: a carried variable (here a constructor-box field) that
names a kept HOF formal could share the clone's formal layout. The
layout deduplicated the shared binder to one formal, but every
rewritten call site still passed one actual per role -- the carried
value for the specialized position plus the kept actual for the kept
position -- so the retarget carried one argument too many (four
actuals for three formals with the surplus lane mismatching). The
shared-first order was worse: the single shared formal silently
received the kept actual while the completed box needed the
definition-site value. The self-call retarget additionally skipped
the argument-count check that the external call-site rewrite
performs, so the arity-wrong call was synthesized into the clone
body.

Fix (100% general, purely structural over binder keys, zero new
flags, no workload recognition): `cloneShape`/`carryVars` refuse any
carried key that names a kept formal (both identical-object and
distinct-object coincidences fail closed; the distinct-object case
already did), and `selfCall` fails the clone when a retarget's
argument count drifts from the clone layout. See Note
[Carried-kept coincidence] in `KnownHofSpecializePass`.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check):

* regression: the source pins that fail pre-fix (kept-key guard,
  self-call arity guard, `Note` anchor) plus the live owned-order
  coincidence shape (matches, exactly one sound clone, retargets
  match the layout, admission of every bind, pre/post execution
  agrees on the hand-computed value).
* positive (+): an ordinary box position with no coincidence still
  specializes (clone fires with execution parity), and two box
  positions sharing one carried variable still share a single
  carried formal.
* negative (-): the shared-first order also declines (computing the
  definition-site value instead of the silently wrong kept actual),
  and `none` (`-O0`) returns the document unchanged.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/KnownHofCarriedKeptCheck.java"

# Regression legs: the newly repaired mechanisms (fail pre-fix).
REGRESSION_TOKENS = (
    "keptKeys",
    "Note [Carried-kept coincidence]",
    "cloneArgs.size() != shape.formals().size()",
)

# Positive legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "ck: sound box still specializes",
    "ck: sound clone keeps the entry layout",
    "ck: shared carried variable still shares one formal",
    "ck: shared clone calls match the layout",
    "ck: shared pre-pipeline executes",
    "ck: shared post-pipeline executes",
    "ck: shared pre/post agree",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "ck: shared-order coincidence declines",
    "ck: shared-order computes the carried value",
    "ck: shared-order pre/post agree",
    "ck: none is identity",
)

# Workload/benchmark literals that must never appear in the repaired
# compiler path (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing) or in its check documents.
FORBIDDEN_LITERALS = (
    "lcss",
    "spectral",
    "nofib",
    "sfindk",
    "bernoulli",
    "primes",
    "higher-order-pap",
    "json-parse",
    "streamly",
)

# Triad change scope: only the pass, the Java check, and this module.
# Porcelain lines carry the index/worktree status pair, so both the
# unstaged (` M`) and staged (`M `, `A `) spellings are accepted; any
# other in-scope path fails the test.
SCOPED_STATUS_ALLOWLIST = (
    " M jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java",
    "M  jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java",
    "A  jvm/compiler/test/ghcjvm/compiler/KnownHofCarriedKeptCheck.java",
    "A  tests/bench/test_fix_nofib_lcss_hofspec_triad.py",
)


def _java() -> str | None:
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    comp = ROOT / ".build/jvm/compiler"
    compt = ROOT / ".build/jvm/compiler-test"
    if rts.is_dir() and comp.is_dir() and compt.is_dir():
        return rts, comp, compt
    return None


def _run_java(main: str) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild first"
    rts, comp, compt = roots
    java = _java()
    assert java is not None, "no JDK available"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx2g",
         "-cp", str(rts) + ":" + str(comp) + ":" + str(compt), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired mechanisms are present (fail pre-fix)."""

    def test_carried_kept_guard_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text, token)

    def test_note_anchors_bidirectional(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [Carried-kept coincidence]"), 2)
        check_text = CHECK.read_text(encoding="utf-8")
        self.assertIn("See Note [Carried-kept coincidence] in", check_text)
        self.assertIn(
            "Note [Carried-kept coincidence] in KnownHofSpecializePass",
            check_text)

    def test_no_benchmark_special_casing(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, text, lit)
        check_text = CHECK.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, check_text, lit)

    def test_no_new_product_flags(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", text)
        self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)

    def test_scoped_status_clean(self) -> None:
        run = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        lines = [ln for ln in run.stdout.splitlines() if ln.strip()]
        for ln in lines:
            self.assertIn(ln, SCOPED_STATUS_ALLOWLIST, ln)


class JavaTriadChecks(unittest.TestCase):
    """Live legs: the carried-kept check with -Xverify:all."""

    def test_carried_kept_check_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.KnownHofCarriedKeptCheck")
        for marker in (
                "ck: regression matches the coincidence site",
                "ck: regression keeps only the sound entry clone",
                "ck: regression retargets match the clone layout",
                "ck: regression pre-pipeline executes",
                "ck: regression post-pipeline executes",
                "ck: regression pre/post agree",
        ) + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, marker)
        self.assertIn("PASS KnownHofCarriedKeptCheck", out)


if __name__ == "__main__":
    unittest.main()
