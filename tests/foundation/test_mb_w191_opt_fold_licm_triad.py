# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w191-04 opt slice.

Hardening audit of ``FoldCasePass``, ``PeepholeLicmPass`` (LICM rules),
and ``LoopBodyNormalizePass`` against three soundness properties:

* case-folding never drops an effectful scrutinee -- every
  scrutinee-dropping rule in ``FoldCasePass`` fires only on a manifest
  value (``LitE`` literal, ``ConE`` constructor application, or a
  transparent tick prefix over one), and the single elimination path
  (constructor-field substitution) additionally requires a
  capture-refusing substitution plus the orphaned-stored-free veto.
  All other rules only delete arms or narrow whole cases to one arm
  over the *same* scrutinee, so forcing evaluation is preserved.
* LICM never hoists effectful/throwing/aliasing expressions out of
  loops -- every loop-header/branch/prim-guard scrutinee must be a
  nullary variable reference (already evaluated); guard-spine primops
  are whitelisted to total arithmetic/comparison only (no
  ``quotInt#``/``remInt#``/``divInt#``); loop-invariant alloc float-out
  is ``ConRhs``-only (never closures, never ``OpE``); divisor-guard
  folds require a threaded sound nonzero fact; all substitutions are
  capture-avoiding with fail-closed ``null``.
* loop normalization preserves ``JstgVerify`` invariants -- both rules
  only regroup existing bindings (nested single-bind ``let`` nests per
  Reader V6.5, case-of-let float), mint no binder, rebuild no closure
  capture list, and bail on any key collision, scope read, or stale
  stored free; outputs keep verifying and loading.

Audit outcome: the gates hold on every path above (no behavior change
in this slice); this test pins them so the next lane cannot silently
widen a gate. Ruled out during the audit (no change; documented so the
next lane does not re-litigate):

* ``isDivZeroError`` substring matching -- the derived nonzero fact
  (default arm reached, so the ``0`` arm did not fire) is valid for any
  ``0``-arm right-hand side, throwing or not; tightening the name match
  is precision churn, not a soundness fix.
* ``floatCaseOfLet`` re-scoping of stale stored frees -- a stored-only
  (unread) free naming a floated key re-resolves to the inner binding,
  but the closure never reads it, so computed values are unchanged,
  and the dead-let collector treats stored frees as references, so no
  later prune can dangle it.
* ``isTotalCafBody`` ``newByteArray#``/``copyAddrToByteArray#`` legs --
  state-token primops admitted only inside the total-top fixpoint with
  ``allArgsSafe`` operands; no hoist path floats an ``OpE``.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the three properties hold -- gate pins plus the
  neighboring Java checks (fold-case string-arm + JstgVerify,
  LICM header/branch hoist, tail-loop/loop-normalize) green.
* positive (``+``): valid folds/hoists/normalizations still fire --
  constructor substitution, lit-match narrowing, LICM header + branch
  rewrites, and let-flatten, all observed via check legs.
* negative (``-``): malformed inputs fail closed -- stuck dispatches,
  loop-variant scrutinies, non-entered loops, colliding/stale nests
  keep their shape; the passes recognize no workload.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OPT_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "CompilerAbiCheck.class")
    if probe.is_file():
        return build
    return None


def _run_check(class_name: str, extra_args: list[str] | None = None,
               timeout_s: int = 180) -> subprocess.CompletedProcess:
    java = _java()
    build = _built_classes()
    assert java is not None and build is not None
    cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
    cmd = [java, "-Xmx1g", "-cp", cp]
    cmd += extra_args or []
    cmd += ["ghcjvm.compiler." + class_name]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout_s)


class W19104RegressionTests(unittest.TestCase):
    """Regression leg: effectful scrutinies stay, hoists stay sound."""

    def test_foldcase_drops_only_manifest_values(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        foldcase = text[text.index("private static Expr foldCase"):]
        foldcase = foldcase[:foldcase.index("private static boolean hasStringAlt")]
        # Rules 1-2 fire only on manifest-value scrutinees.
        self.assertIn("c.scrut() instanceof LitE", foldcase)
        self.assertIn("c.scrut() instanceof ConE", foldcase)
        # Every other rule preserves the scrutinee: narrowing rebuilds the
        # case over c.scrut(), and only the constructor substitution path
        # eliminates it (pure ConE args flow into the arm body).
        self.assertIn("new CaseE(c.scrut()", text)
        self.assertIn("substConArgs(scrut, taken)", text)

    def test_foldcase_elimination_keeps_forcing_vetoes(self) -> None:
        text = read(OPT_SRC / "FoldCasePass.java")
        # Substitution path refuses capture and orphaned stored frees, and
        # refuses to dangle the case binder.
        self.assertIn("Substitution.apply(sub, taken.rhs())", text)
        self.assertIn("!mentions(sub, binderKey)", text)
        self.assertIn("orphansStoredFree", text)

    def test_licm_hoist_scrutinees_are_nullary_vars(self) -> None:
        text = read(OPT_SRC / "PeepholeLicmPass.java")
        # Header, branch, and prim-guard hoists all require a bare
        # variable scrutinee (nullary App): nothing effectful moves.
        self.assertGreater(
            text.count("!scrutApp.args().isEmpty()"), 0,
            "nullary-App hoist gate missing")
        self.assertIn("boundInsideLoop.contains(v.key())", text)

    def test_licm_primop_whitelist_is_total_only(self) -> None:
        text = read(OPT_SRC / "PeepholeLicmPass.java")
        gate = text[text.index("private static boolean isTotalArithOrCmpPrimop"):]
        gate = gate[:gate.index("private static boolean allArgsSafe")]
        for op in ("+#", "-#", "*#", "negateInt#", ">=#", ">#", "<=#",
                   "<#", "==#", "/=#"):
            self.assertIn('"' + op + '"', gate)
        for op in ("quotInt#", "remInt#", "divInt#", "quotRemInt#",
                   "uncheckedIShiftRA#"):
            self.assertNotIn('"' + op + '"', gate,
                             f"throwing primop in total whitelist: {op}")

    def test_licm_alloc_float_is_conrhs_only(self) -> None:
        text = read(OPT_SRC / "PeepholeLicmPass.java")
        gate = text[text.index("private Expr tryFloatLoopInvariantAllocs"):]
        gate = gate[:gate.index("private static Set<String> floatFreeKeys")]
        self.assertIn("!(ib.rhs() instanceof ConRhs)", gate)

    def test_licm_divisor_folds_need_nonzero_fact(self) -> None:
        text = read(OPT_SRC / "PeepholeLicmPass.java")
        self.assertIn("!knownNonZero.contains(guard.divisor().key())", text)
        self.assertIn("isEvaluatedWordBinder", text)

    def test_loopnormalize_preserves_single_bind(self) -> None:
        text = read(OPT_SRC / "LoopBodyNormalizePass.java")
        # Reader V6.5: exactly one bind per non-recursive let.
        self.assertIn("Reader V6.5", text)
        self.assertIn("outer.binds().size() != 1 || inner.binds().size() != 1",
                      text)
        self.assertIn("l.binds().size() == 1", text)

    def test_loopnormalize_float_gates(self) -> None:
        text = read(OPT_SRC / "LoopBodyNormalizePass.java")
        self.assertIn("outer.rec() || inner.rec()", text)
        self.assertIn("l.rec() || l.noEscape()", text)
        self.assertIn("collectStoredFree", text)

    def test_foldcase_string_arm_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FoldCaseStringArmCheck")
        self.assertEqual(proc.returncode, 0,
                         "regression: FoldCaseStringArmCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("foldcase-string-arm-cases ok", proc.stdout)

    def test_foldcase_jstgverify_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FixFoldCaseJstgVerifyCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "regression: FixFoldCaseJstgVerifyCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("fix-foldcase-jstgverify-cases ok", proc.stdout)

    def test_licm_hoist_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("Wave29CLicmLoopCaseHoistCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "regression: Wave29CLicmLoopCaseHoistCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("Wave29CLicmLoopCaseHoistCheck PASSED", proc.stdout)

    def test_loopnormalize_tailloop_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("TailLoopOptCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "regression: TailLoopOptCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("tail-loop-opt-cases ok", proc.stdout)


class W19104PositiveTests(unittest.TestCase):
    """Positive leg: valid folds, hoists, and normalizations still fire."""

    def test_valid_folds_still_fire(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FixFoldCaseJstgVerifyCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "positive: FixFoldCaseJstgVerifyCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        for leg in ("ok fx: regression binder-dangle fold keeps its dispatch",
                    "ok fx: positive valid constructor fold eliminates the dispatch",
                    "ok fx: positive nested lets float through ticks",
                    "ok fx: positive wired passes carry the fixes"):
            self.assertIn(leg, proc.stdout,
                          f"positive: leg missing: {leg}")

    def test_loopnormalize_still_merges(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("TailLoopOptCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "positive: TailLoopOptCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        for leg in ("ok tlo: regression loop-body-normalize merges the nested lets",
                    "ok tlo: regression stale stored free keeps its nest"):
            self.assertIn(leg, proc.stdout,
                          f"positive: leg missing: {leg}")

    def test_licm_hoists_still_fire(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("Wave29CLicmLoopCaseHoistCheck", timeout_s=300)
        self.assertEqual(proc.returncode, 0,
                         "positive: Wave29CLicmLoopCaseHoistCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        for leg in ("ok w29c-header-hoist-fired",
                    "ok w29c-branch-unswitch-fired",
                    "ok w29c-lazy0-post",
                    "ok w29c-neg-no-header-hoist"):
            self.assertIn(leg, proc.stdout,
                          f"positive: leg missing: {leg}")

    def test_string_arm_positive_legs_intact(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("FoldCaseStringArmCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: FoldCaseStringArmCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])
        for leg in ("number same-rhs still collapses",
                    "lit-match still narrows"):
            self.assertIn(leg, proc.stdout,
                          f"positive: leg missing: {leg}")


class W19104NegativeTests(unittest.TestCase):
    """Negative leg: malformed inputs fail closed; no new recognition."""

    def test_fail_closed_paths_present(self) -> None:
        fold = read(OPT_SRC / "FoldCasePass.java")
        self.assertIn("return c;", fold)
        licm = read(OPT_SRC / "PeepholeLicmPass.java")
        self.assertIn("return null;", licm)
        norm = read(OPT_SRC / "LoopBodyNormalizePass.java")
        self.assertIn("return outer;", norm)
        self.assertIn("return c;", norm)

    def test_orphan_capture_vetoes_intact(self) -> None:
        for name in ("FoldCasePass.java", "LoopBodyNormalizePass.java"):
            text = read(OPT_SRC / name)
            self.assertIn("orphansStoredFree", text,
                          f"negative: orphan veto missing in {name}")

    def test_no_benchmark_recognition_in_gates(self) -> None:
        for name in ("FoldCasePass.java", "PeepholeLicmPass.java",
                     "LoopBodyNormalizePass.java"):
            text = read(OPT_SRC / name)
            lits = " ".join(re.findall(r'"(?:[^"\\\\]|\\\\.)*"', text))
            for token in ("nofib", "benchmark", "sieve", "tak", "wheel",
                          "H1Alt", "H1Pass", "hello", "48656c6c6f"):
                self.assertNotIn(token, lits,
                                 f"negative: workload token in {name}: {token}")

    def test_no_new_flags_or_knobs(self) -> None:
        # The single pre-existing W34Q fast-path kill switch stays the only
        # system-property knob; the other two passes take none.
        licm = read(OPT_SRC / "PeepholeLicmPass.java")
        self.assertEqual(licm.count("System.getProperty"), 1,
                         "negative: new system-property knob in PeepholeLicmPass")
        self.assertIn("ghcjvm.w34q.disable", licm)
        for name in ("FoldCasePass.java", "LoopBodyNormalizePass.java"):
            text = read(OPT_SRC / name)
            self.assertNotIn("System.getProperty", text,
                             f"negative: new system-property knob in {name}")


if __name__ == "__main__":
    unittest.main()
