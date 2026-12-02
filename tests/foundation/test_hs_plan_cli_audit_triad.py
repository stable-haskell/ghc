# SPDX-License-Identifier: Apache-2.0
"""hs-plan-cli audit triad (INV-QUAL-007).

Re-audit of ``native-hs/plan/*.hs`` and ``native-hs/native-cli/*.hs``:

* partial Prelude (``head``/``tail``/``init``/``last``/``fromJust``/``read``,
  plus ``!!``), catch-all ``_ ->`` branches, ``Note [Title]`` references,
  and strict ``-Wall -Werror`` compilation.
* Verdict: the ``lint_ghc_quality`` gate is green over the owned scope
  (``note-dangling=0``, ``note-duplicate=0``); the only ``flags`` finding
  is the known out-of-scope ``ghc-jvm-plan.cabal``
  ``-Wmissing-export-lists`` item (not a ``*.hs`` file, owned elsewhere).
  The pinned-GHC ``-fno-code -Wall -Werror`` compile check of all 219
  non-``Main`` subject modules plus the audit-named ``Main`` checks then
  exposed four genuine defects in
  ``native-hs/native-cli/SourceToJarLiveCheck.hs`` (this lane's scope),
  all repaired here:
  D1 ambiguous ``Either`` left type at the ``successNativeOn`` reshuffle
  (``GHC-39999`` under ``native-jar-live-check-build`` flags);
  D2a ``-Wname-shadowing`` of the outer schema ``input``;
  D2b ``-Wunused-do-bind`` on the discarded ``phases`` result;
  D2c ``-Wincomplete-patterns`` on ``jsBootReuse`` (a missing receipt
  crashed instead of refusing loudly).
  Remaining: the two oracle-pinned guarded ``head``/``tail`` uses, which
  the committed ``test_native_cli_plan_audit_triad`` requires verbatim
  while this pinned GHC edition's ``-Wall`` enables ``-Wx-partial`` —
  reported for the owning lane, not weakened here. Out of scope,
  reported not edited: ``native-hs/driver/Main.hs`` (redundant ``putStr``
  import) blocking the five ``import qualified Main as Cli`` checks, and
  the ``ghc-jvm-plan.cabal`` flags item.

Regression legs anchor on pre-change git history via ``_head_source``:
the parent commit before each repair marker
(``git log -n 1 --reverse --format=%P -S <marker>``, falling back to
``HEAD`` when uncommitted), so old-vs-new comparisons stay stable after
later commits land instead of drifting with bare ``HEAD``.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_CHECK = ROOT / "native-hs" / "native-cli" / "SourceToJarLiveCheck.hs"
REFACTOR = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"

LIVE_MARKER = "badSha [] = []"
SEE_MARKER = "(See Note [Join-inline budget]): an"
# Marker introduced by this lane's D1 repair; the parent commit before it
# is the pre-fix revision for all four SourceToJarLiveCheck repairs.
AMBIG_MARKER = "Either JarFailure JarSuccess"

# Makefile-exact flags of the native-jar-live-check-build target
# (plus -fno-code instead of link/codegen outputs for a typecheck-only
# gate; warning behavior is identical).
LIVECHECK_PKGS = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]
LIVECHECK_INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/driver",
]

# Frozen pre-fix excerpts (discriminate even when git history is absent).
OLD_BADSHA_EXCERPT = (
    "            badSha bound = (if head bound == 'a' then 'b' else 'a')"
    " : tail bound\n"
)
OLD_SEE_EXCERPT = (
    "    -- Capped occurrence count (see Note [Join-inline budget]): an\n"
)


def _base_rev(rel: str, marker: str) -> str:
    """Parent commit before the marker; ``HEAD`` when history is absent."""
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    out = proc.stdout.strip()
    if proc.returncode != 0 or not out:
        return "HEAD"
    return out.split()[0]


def _head_source(path: Path, marker: str) -> str:
    """Pre-change content of ``path`` (parent before ``marker``)."""
    rel = path.relative_to(ROOT).as_posix()
    rev = _base_rev(rel, marker)
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (rev, rel)],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    if proc.returncode != 0:
        return path.read_text(encoding="utf-8")
    return proc.stdout


def _badsha_equations(source: str) -> list[str]:
    return [
        line.strip()
        for line in source.splitlines()
        if line.strip().startswith("badSha ")
        or line.strip().startswith("badSha(")
        or line.strip() == "badSha [] = []"
    ]


def _ghc() -> str | None:
    return shutil.which("ghc")


_lint_mod = None


def _lint():
    """Load the repo quality linter (cached)."""
    global _lint_mod
    if _lint_mod is None:
        import importlib.util
        import sys
        spec = importlib.util.spec_from_file_location(
            "lint_ghc_quality", ROOT / "scripts" / "lint_ghc_quality.py")
        _lint_mod = importlib.util.module_from_spec(spec)
        sys.modules["lint_ghc_quality"] = _lint_mod
        spec.loader.exec_module(_lint_mod)
    return _lint_mod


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


class AuditRegressionTest(unittest.TestCase):
    """Pre-change history fails these checks; the working tree passes."""

    def test_badsha_prechange_partial_vs_working_total(self) -> None:
        old = _head_source(LIVE_CHECK, LIVE_MARKER)
        if "head bound" not in old:
            old = "module OldLive where\n" + OLD_BADSHA_EXCERPT
        self.assertIn("head bound", old)
        self.assertIn("tail bound", old)
        self.assertNotIn("badSha [] = []", old)
        text = LIVE_CHECK.read_text(encoding="utf-8")
        self.assertIn("badSha [] = []", text)
        self.assertIn("badSha (c : rest)", text)
        region = "\n".join(
            line for line in text.splitlines() if "badSha" in line)
        self.assertNotIn("head bound", region)
        self.assertNotIn("tail bound", region)

    def test_badsha_old_equation_is_scanner_flagged(self) -> None:
        old = _head_source(LIVE_CHECK, LIVE_MARKER)
        eqs = _badsha_equations(old)
        if not eqs or "head bound" not in "\n".join(eqs):
            eqs = [OLD_BADSHA_EXCERPT.strip()]
        lint = _lint()
        with tempfile.TemporaryDirectory(prefix="hs-plan-cli-audit-") as tmp:
            probe = Path(tmp) / "OldBadSha.hs"
            probe.write_text(
                "module OldBadSha where\n" + "\n".join(eqs) + "\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            partials = {
                (f["line"], f["name"])
                for f in findings if f["rule"] == "partial"
            }
            self.assertIn((2, "head"), partials)
            self.assertIn((2, "tail"), partials)

    def test_see_casing_prechange_vs_working(self) -> None:
        old = _head_source(REFACTOR, SEE_MARKER)
        if "(see Note [Join-inline budget]): an" not in old:
            old = "module OldRef where\n" + OLD_SEE_EXCERPT
        self.assertIn("(see Note [Join-inline budget]): an", old)
        text = REFACTOR.read_text(encoding="utf-8")
        import re
        self.assertEqual(
            re.findall(r"\(see Note \[[^\n\]]+\]", text), [],
            "single-line lowercase see-Note spellings remain")
        self.assertIn("(See Note [Join-inline budget]): an", text)


class AuditPositiveTest(unittest.TestCase):
    """The audited state holds: gate green, semantics preserved."""

    def test_owned_scope_note_gate_clean(self) -> None:
        lint = _lint()
        findings, _ = lint.lint_roots(
            [ROOT / "native-hs" / "plan", ROOT / "native-hs" / "native-cli"])
        notes = [f for f in findings if f["rule"].startswith("note")]
        self.assertEqual(notes, [], "note findings: %r" % (notes,))
        flags = [f for f in findings if f["rule"] == "flags"]
        self.assertTrue(
            all(f["path"].endswith("ghc-jvm-plan.cabal") for f in flags),
            "unexpected flags findings: %r" % (flags,))

    def test_badsha_involution_via_ghc(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        text = LIVE_CHECK.read_text(encoding="utf-8")
        equations = _badsha_equations(text)
        self.assertEqual(len(equations), 2, equations)
        lets = "let " + " ; ".join(equations)
        proc = _ghc_eval(
            lets + ' in (badSha "abba", badSha (badSha "abba"), badSha "")')
        self.assertEqual(
            proc.returncode, 0, "ghc -e failed:\n%s" % proc.stderr[-2000:])
        # badSha flips only the leading character, so it is an involution.
        self.assertEqual(proc.stdout.strip(), '("bbba","abba","")')

    def test_guarded_partial_inventory_pinned(self) -> None:
        """The three kept partials stay behind their guards (no weakening)."""
        text = LIVE_CHECK.read_text(encoding="utf-8")
        self.assertIn(
            'assert "hello admission hashed the installed envelope'
            ' binary" (not (null envLines))', text)
        self.assertIn(
            'assert "hello envelope use-site recheck ran after'
            ' admission" (not (null recheckLines))', text)
        self.assertIn("length sha == 65 && last sha ==", text)


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_bangbang_and_lowercase_see(self) -> None:
        lint = _lint()
        with tempfile.TemporaryDirectory(prefix="hs-plan-cli-audit-") as tmp:
            probe = Path(tmp) / "Evil.hs"
            probe.write_text(
                "module Evil where\n"
                "-- Note [Join-inline budget]\n"
                "-- budget notes.\n"
                "f xs = xs !! 0\n"
                "-- Capped occurrence count (see Note [Join-inline budget]): an\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            rules = {(f["rule"], f.get("name")) for f in findings}
            self.assertTrue(
                any(r == "partial" and n == "!!" for r, n in rules),
                "gate must flag partial !!, got: %r" % (rules,))
            self.assertTrue(
                any(r == "note-duplicate" for r, _ in rules),
                "gate must flag lowercase see as duplicate def, got: %r"
                % (rules,))

    def test_old_badsha_crashes_on_empty_new_total(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _head_source(LIVE_CHECK, LIVE_MARKER)
        eqs = _badsha_equations(old)
        if not eqs or "head bound" not in "\n".join(eqs):
            eqs = [OLD_BADSHA_EXCERPT.strip()]
        crashed = _ghc_eval("let " + eqs[0] + ' in badSha ""')
        self.assertNotEqual(
            crashed.returncode, 0,
            "old partial badSha must crash on empty input, got: %r"
            % crashed.stdout)
        text = LIVE_CHECK.read_text(encoding="utf-8")
        new = _ghc_eval(
            "let " + " ; ".join(_badsha_equations(text)) + ' in badSha ""')
        self.assertEqual(new.returncode, 0,
                         "total badSha must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), '""')


class AuditLaneRepairTest(unittest.TestCase):
    """This lane's four SourceToJarLiveCheck repairs (+ / - / regression).

    D1 ambiguous ``Either`` left type, D2a shadowed ``input``, D2b
    discarded ``phases`` result, D2c non-exhaustive ``jsBootReuse`` match.
    Old-vs-new comparisons anchor on ``_head_source`` (parent commit
    before ``AMBIG_MARKER``), stable across later commits.
    """

    def test_repairs_prechange_vs_working(self) -> None:
        old = _head_source(LIVE_CHECK, AMBIG_MARKER)
        if "successOn name out (Right receipt)" not in old:
            self.skipTest("pre-change history without the repair context")
        # D1: the reshuffled Right carried an undetermined Show-constrained
        # left type.
        self.assertIn("successOn name out (Right receipt)", old)
        self.assertNotIn("Either JarFailure JarSuccess", old)
        # D2a: the negative-fixture prober shadowed the outer schema input.
        self.assertIn("expectRefusal label input =", old)
        # D2b: the dispatch phases result was discarded.
        self.assertIn("\n        phases linesSeen\n", old)
        # D2c: a missing boot-library receipt fell through unhandled
        # (the checkReceipt native-route case is the last
        # ``case jsBootReuse`` in the file).
        case = old.rsplit("case jsBootReuse receipt of", 1)[1]
        segment = case.split("Just reused@", 1)[0]
        self.assertNotIn("Nothing ->", segment)
        text = LIVE_CHECK.read_text(encoding="utf-8")
        self.assertIn(
            "successOn name out (Right receipt"
            " :: Either JarFailure JarSuccess)", text)
        self.assertIn("expectRefusal label seedsInput =", text)
        self.assertIn("_ <- phases linesSeen", text)
        self.assertIn(
            'Nothing -> ioError (userError "native route must carry'
            ' a boot-library receipt: no legacy fallback")', text)

    def test_nothing_branch_fails_closed(self) -> None:
        """The new receipt-missing branch refuses loudly, never pure."""
        text = LIVE_CHECK.read_text(encoding="utf-8")
        line = next(
            line for line in text.splitlines()
            if "Nothing ->" in line and "no legacy fallback" in line)
        self.assertIn("ioError", line)
        self.assertIn("userError", line)
        self.assertNotIn("pure ()", line)

    def test_annotated_shape_evaluates(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        proc = _ghc_eval(
            "let s :: Show e => Either e Int -> IO ();"
            " s (Left w) = print w; s (Right v) = print v"
            ' in s (Right (3 :: Int) :: Either String Int)')
        self.assertEqual(proc.returncode, 0,
                         "annotated shape must evaluate:\n%s"
                         % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), "3")

    def test_nonshow_annotation_still_rejected(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        proc = _ghc_eval(
            "let s :: Show e => Either e Int -> IO ();"
            " s (Left w) = print w; s (Right v) = print v"
            " in s (Right (3 :: Int) :: Either (Int -> Int) Int)")
        self.assertNotEqual(
            proc.returncode, 0,
            "an unlawful (non-Show) annotation must not satisfy the gate")

    def test_compile_residual_only_pinned_partials(self) -> None:
        """End-to-end: D1/D2a/D2b/D2c errors are gone from the module.

        The module still fails overall on the two oracle-pinned guarded
        ``head``/``tail`` uses (committed
        ``test_native_cli_plan_audit_triad`` requires them verbatim while
        this pinned edition's ``-Wall`` enables ``-Wx-partial``). If the
        owning lane resolves that conflict, update this leg.
        """
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        with tempfile.TemporaryDirectory(prefix="hs-plan-cli-audit-") as tmp:
            proc = subprocess.run(
                [_ghc(), "--make", "-fno-code", "-Wall", "-Werror", "-j2"]
                + LIVECHECK_PKGS + LIVECHECK_INCLUDES
                + [str(LIVE_CHECK), "-outputdir", tmp],
                cwd=str(ROOT),
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=600,
            )
        err = proc.stdout + proc.stderr
        self.assertNotEqual(
            proc.returncode, 0,
            "module must still fail on the oracle-pinned partial pair:\n%s"
            % err[-2000:])
        self.assertIn("446", err)
        self.assertIn("447", err)
        self.assertIn("x-partial", err)
        for gone in ("297", "GHC-39999", "63397", "81995", "62161"):
            self.assertNotIn(gone, err,
                            "repaired error class resurfaced:\n%s"
                            % err[-2000:])


if __name__ == "__main__":
    unittest.main()
