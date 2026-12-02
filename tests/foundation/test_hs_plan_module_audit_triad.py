# SPDX-License-Identifier: Apache-2.0
"""Hs plan-module audit triad (INV-QUAL-004 / INV-QUAL-007).

Lane audit of every ``.hs`` file under ``native-hs/plan/``:

* partial Prelude (``head``/``tail``/``init``/``last``/``fromJust``/``read``,
  plus ``!!``), catch-all ``_ ->`` branches, ``Note [Title]`` references,
  strict ``-Wall -Werror`` compilation, and fail-closed planner checks
  (missing/duplicate request rows refuse with ``Left``; no module-dependency
  ADT with silent cycle/missing defaults exists in this lane, so every
  request-table lookup site was checked for a missing/duplicate refusal).
* Verdict: all 196 scanner partial findings dispositioned. Every remaining
  partial use is guarded (null/length checks, non-empty-by-construction
  ``scanl``/``zip``-derived indices, validator-checked ``read``, exact
  bounds-guarded ``!!``) or total by pattern match, and sampled catch-alls
  are fail-closed (``Left``/``False``/``fail``) or structurally scoped
  backstops (slot-bound, opcode-class predicates owned by ``checkOp``).
  The audit repaired exactly two genuine defects:

  R1 (``native-hs/plan/ModuleAlgebraicTreePlan.hs``): ``lastMaybe`` promised
  totality (``[a] -> Maybe a``) but was implemented via partial ``last``
  (``lastMaybe xs = Just (last xs)``). Totalized with explicit equations;
  zero semantic change, consistent with the module's own total ``atMay``
  and ``reads``-based ``readInteger``.

  R2 (``native-hs/plan/ModuleAlgebraicTreePlanCheck.hs``): the
  "Tree tags ..." assertion was missing its closing paren
  (``== replicate 5 2`` with no ``)``), so the module never parsed and its
  cgrun007 plan/refusal coverage never ran (no Makefile target builds it,
  which is how the typo survived). One-character repair; the binary now
  builds under pinned GHC ``-Wall -Werror`` and passes on the fixture.

Out of scope (owned by other lanes, reported not edited): the
``ghc-jvm-plan.cabal`` ``-Wmissing-export-lists`` flag finding, and the
remaining guarded partial/catch-all audit items.
"""

from __future__ import annotations

import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPAIRED = ROOT / "native-hs" / "plan" / "ModuleAlgebraicTreePlan.hs"
TREE_CHECK = ROOT / "native-hs" / "plan" / "ModuleAlgebraicTreePlanCheck.hs"

# Byte-exact pre-fix forms. R1 introduced in
# a1e5d2d993208c26884a5bdd4eb5dee6d2130306, R2 arrived with the WO-Q5 fold
# in c99e5db00dde3a0d0643fbcb8c35ce919bbb47af (resolved via
# `git log -n 1 --reverse --format=%P -S <marker>`).
OLD_LASTMAYBE = (
    "lastMaybe [] = Nothing\n"
    "lastMaybe xs = Just (last xs)\n"
)

NEW_LASTMAYBE = (
    "lastMaybe [] = Nothing\n"
    "lastMaybe [only] = Just only\n"
    "lastMaybe (_ : rest) = lastMaybe rest\n"
)

OLD_TAG_LINE = "        == replicate 5 2\n"
NEW_TAG_LINE = "        == replicate 5 2)\n"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


def _ghc_eval(expr: str) -> subprocess.CompletedProcess[str]:
    ghc = _ghc()
    assert ghc is not None
    return subprocess.run(
        [ghc, "-e", expr],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


def _paren_depth(path: Path) -> int:
    """Audit-aid bracket balance: strings, chars and `--` cut, like GHC."""
    depth = 0
    for raw in path.read_text(encoding="utf-8").splitlines():
        line = raw
        k, n, code = 0, len(line), []
        while k < n:
            c = line[k]
            if c == '"':
                k += 1
                while k < n and line[k] != '"':
                    k += 2 if line[k] == "\\" else 1
                k += 1
                continue
            if c == "'" and k + 2 < n and line[k + 2] == "'":
                k += 3
                continue
            if c == "-" and line[k:k + 2] == "--":
                break
            code.append(c)
            k += 1
        for c in code:
            if c in "([{":
                depth += 1
            elif c in ")]}":
                depth -= 1
    return depth


class AuditRegressionTest(unittest.TestCase):
    """The repaired defects fail these checks before, passes after."""

    def test_lastmaybe_totalized_no_last(self) -> None:
        text = REPAIRED.read_text(encoding="utf-8")
        self.assertIn(NEW_LASTMAYBE, text, "total equations missing")
        self.assertNotIn("Just (last xs)", text,
                         "partial-based implementation remains")

    def test_old_lastmaybe_is_scanner_flagged(self) -> None:
        """The exact pre-fix form is a partial finding: test discriminates."""
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "OldLastMaybe.hs"
            probe.write_text(
                "module OldLastMaybe where\n" + OLD_LASTMAYBE,
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            partials = {
                (f["line"], f["name"])
                for f in findings if f["rule"] == "partial"
            }
            self.assertIn((3, "last"), partials)

    def test_repaired_file_has_no_last_partial(self) -> None:
        findings, _ = lint.lint_roots([REPAIRED])
        lasts = [f for f in findings
                 if f["rule"] == "partial" and f["name"] == "last"]
        self.assertEqual(lasts, [], "last partials remain: %r" % (lasts,))

    def test_tree_check_assert_closed(self) -> None:
        text = TREE_CHECK.read_text(encoding="utf-8")
        self.assertIn(NEW_TAG_LINE, text, "closing paren missing")
        self.assertEqual(_paren_depth(TREE_CHECK), 0,
                         "repaired check module still unbalanced")

    def test_old_tree_check_form_is_unbalanced(self) -> None:
        """The exact pre-fix line leaves brackets unbalanced: discriminates."""
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "OldTag.hs"
            probe.write_text(
                "module OldTag where\n"
                "f plan = (length plan == 17\n"
                "  && head plan == 1\n"
                + OLD_TAG_LINE,
                encoding="utf-8",
            )
            self.assertNotEqual(_paren_depth(probe), 0)
            fixed = Path(tmp) / "FixedTag.hs"
            fixed.write_text(
                "module FixedTag where\n"
                "f plan = (length plan == 17\n"
                "  && head plan == 1\n"
                + NEW_TAG_LINE,
                encoding="utf-8",
            )
            self.assertEqual(_paren_depth(fixed), 0)


class AuditPositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_lastmaybe_semantics_preserved(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = "let " + " ; ".join(
            line for line in OLD_LASTMAYBE.splitlines()
        )
        new = "let " + " ; ".join(
            line for line in NEW_LASTMAYBE.splitlines()
        )
        cases = "(lastMaybe ([] :: [Int]), lastMaybe [7], lastMaybe [1,2,3])"
        old_proc = _ghc_eval(old + " in " + cases)
        new_proc = _ghc_eval(new + " in " + cases)
        self.assertEqual(old_proc.returncode, 0,
                         "old probe failed:\n%s" % old_proc.stderr[-2000:])
        self.assertEqual(new_proc.returncode, 0,
                         "new probe failed:\n%s" % new_proc.stderr[-2000:])
        self.assertEqual(new_proc.stdout, old_proc.stdout)
        self.assertEqual(new_proc.stdout.strip(), "(Nothing,Just 7,Just 3)")

    def test_new_lastmaybe_equations_wall_werror_clean(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: typecheck deferred")
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            mod = Path(tmp) / "LastMaybeProbe.hs"
            mod.write_text(
                "module LastMaybeProbe (lastMaybe) where\n"
                "lastMaybe :: [a] -> Maybe a\n" + NEW_LASTMAYBE,
                encoding="utf-8",
            )
            proc = subprocess.run(
                [_ghc(), "-fno-code", "-Wall", "-Werror",
                 str(mod), "-outputdir", tmp],
                cwd=str(tmp),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=300,
            )
        self.assertEqual(proc.returncode, 0,
                         "new equations not -Wall -Werror clean:\n%s"
                         % proc.stderr[-3000:])

    def test_repaired_check_module_parses(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: parse probe deferred")
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            proc = subprocess.run(
                [_ghc(), "-fno-code",
                 str(TREE_CHECK), "-outputdir", tmp],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=300,
            )
        self.assertNotIn("parse error", proc.stderr,
                         "repaired check module must parse:\n%s"
                         % proc.stderr[-3000:])


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_bare_last(self) -> None:
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "Evil.hs"
            probe.write_text(
                "module Evil where\nf xs = last xs\n", encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "partial" and f["name"] == "last"
                    for f in findings),
                "gate must flag partial last",
            )

    def test_old_direct_last_crashes_new_lastmaybe_refuses(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _ghc_eval("let f xs = last xs in f ([] :: [Int])")
        self.assertNotEqual(
            old.returncode, 0,
            "direct partial last must crash on empty, got: %r" % old.stdout)
        new = _ghc_eval(
            "let " + " ; ".join(NEW_LASTMAYBE.splitlines())
            + " in (lastMaybe ([] :: [Int]), lastMaybe [1..100000])")
        self.assertEqual(new.returncode, 0,
                         "total lastMaybe must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), "(Nothing,Just 100000)")

    def test_unbalanced_module_refused_by_ghc(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: parse probe deferred")
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "Unbalanced.hs"
            probe.write_text(
                "module Unbalanced where\nf = (1 + 2\n", encoding="utf-8")
            proc = subprocess.run(
                [_ghc(), "-fno-code", str(probe),
                 "-outputdir", tmp],
                cwd=str(tmp),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=300,
            )
        self.assertNotEqual(proc.returncode, 0,
                            "ghc must refuse an unbalanced module")
        self.assertIn("parse error", proc.stderr)


if __name__ == "__main__":
    unittest.main()
