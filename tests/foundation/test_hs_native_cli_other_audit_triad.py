# SPDX-License-Identifier: Apache-2.0
"""Native-CLI (non-LiveCheck) audit triad (INV-QUAL-007).

Lane audit of the owned ``native-hs/native-cli/*.hs`` modules other than
``SourceToJarLiveCheck.hs`` (sibling lane, never edited here) against
``INV-QUAL-004`` (pinned GHC 9.14 ``-fno-code -Wall -Werror``, zero partial
Prelude functions, fail-closed CLI/manifest parsing, canonical ``Note`` use):

* partial Prelude (``head``/``tail``/``init``/``last``/``fromJust``/``read``,
  plus ``!!``): the ONLY partial uses in owned files are two latent ``last``
  calls in ``NativeCliOptLevelCheck.hs`` (the
  ``discovery-target-stays-canonical-absolute`` control compared the final
  frontend argv element). Both argv builders always append the source
  target, so the crash is unreachable today — the same latent class the
  plan-audit lane repaired in the live check. This lane totalizes exactly
  those two call sites with an explicit empty-input branch that fails
  closed (``False``: the control fails instead of the checker raising
  ``Prelude.last: empty list``).
  R1 (``native-hs/native-cli/NativeCliOptLevelCheck.hs``): new total
  ``endsWith`` helper; both ``last xs == want`` sites now read
  ``xs `endsWith` want`` (zero semantic change on every reachable
  non-empty input; empty input fails the control instead of crashing).
* ``Note [Title]`` references: zero dangling/duplicate findings in the
  repaired file (asserted below).
* fail-closed CLI/manifest parsing: ``JarMain.hs``/``EnvelopeMain.hs``
  reviewed (``readMaybe``-only numeric parsing, ``Either``-closed path
  resolution, atomic publish); no production behavior changed.

Out of scope (reported, not edited): the pre-existing guarded ``_ ->``
catch-all legs across the lane's checkers (exhaustive ``Either``/``Maybe``
matches and structured test-oracle matches, thousands of items
repo-wide — the plan-audit lane records the same exclusion), and every
finding inside ``SourceToJarLiveCheck.hs`` and ``native-hs/driver/``,
``native-hs/plan/``, ``docs/reports/`` (other lanes).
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
OPT_CHECK = ROOT / "native-hs" / "native-cli" / "NativeCliOptLevelCheck.hs"

# Byte-exact pre-fix call sites (the repaired defect's regression anchor).
OLD_LAST_LINES = (
    "        last (frontendBaseArgs bareDisplay \"/owned/ghc\") == source\n"
    "          && last (frontendCompileArgs bareDisplay \"/owned/ghc\")"
    " == \"Main.hs\"\n"
)

# Byte-exact repaired helper block (the fix under test).
EXPECTED_HELPER = (
    "endsWith :: [String] -> String -> Bool\n"
    "endsWith xs want = case reverse xs of\n"
    "  (y : _) -> y == want\n"
    "  [] -> False\n"
)


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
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


def _helper_lets(text: str) -> str:
    """Build the ``ghc -e`` braced-let from the shipped helper block.

    Parses the ACTUAL working-tree definition (strict shape check, loud
    on drift) so the live probes evaluate the repaired code, not a copy.
    """
    lines = text.splitlines()
    start = next(
        i for i, line in enumerate(lines)
        if line == "endsWith :: [String] -> String -> Bool")
    block = lines[start:start + 4]
    if (len(block) != 4
            or not block[1].startswith("endsWith xs want = case reverse xs of")
            or block[2].strip() != "(y : _) -> y == want"
            or block[3].strip() != "[] -> False"):
        raise AssertionError("endsWith helper shape drifted: %r" % (block,))
    arms = block[2].strip() + "; " + block[3].strip()
    return ("let { %s; endsWith xs want = case reverse xs of { %s } }"
            % (block[0], arms))


class AuditRegressionTest(unittest.TestCase):
    """The repaired defect fails these checks before, passes after."""

    def test_no_partial_last_in_repaired_file(self) -> None:
        text = OPT_CHECK.read_text(encoding="utf-8")
        self.assertNotIn(OLD_LAST_LINES, text,
                         "pre-fix last call sites still present")
        findings, _ = lint.lint_roots([OPT_CHECK])
        partials = [f for f in findings if f["rule"] == "partial"]
        self.assertEqual(partials, [], "partial drift: %r" % (partials,))

    def test_old_form_is_scanner_flagged(self) -> None:
        """The exact pre-fix call shape is a partial finding: discriminates."""
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "OldLast.hs"
            probe.write_text(
                "module OldLast where\n"
                "f bareDisplay source = " + OLD_LAST_LINES,
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            lasts = [f for f in findings
                     if f["rule"] == "partial" and f["name"] == "last"]
            self.assertEqual(len(lasts), 2,
                             "old call sites must flag two last partials: %r"
                             % (findings,))

    def test_helper_block_present_byte_exact(self) -> None:
        text = OPT_CHECK.read_text(encoding="utf-8")
        self.assertIn(EXPECTED_HELPER, text,
                      "total endsWith helper missing or drifted")


class AuditPositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_touched_file_has_no_note_findings(self) -> None:
        findings, _ = lint.lint_roots([OPT_CHECK])
        notes = [f for f in findings if f["rule"].startswith("note")]
        self.assertEqual(notes, [], "note findings: %r" % (notes,))

    def test_touched_file_has_no_partials(self) -> None:
        findings, _ = lint.lint_roots([OPT_CHECK])
        partials = [f for f in findings if f["rule"] == "partial"]
        self.assertEqual(partials, [], "partial findings: %r" % (partials,))

    def test_helper_agrees_with_last_on_valid_inputs(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        text = OPT_CHECK.read_text(encoding="utf-8")
        lets = _helper_lets(text)
        probe = (
            lets + " in (endsWith [\"--jstg-out\", \"/owned/jstg\", \"-O2\","
            " \"-no-link\", \"-i/owned/source\", \"/owned/source/Main.hs\"]"
            " \"/owned/source/Main.hs\","
            " endsWith [\"only\"] \"only\","
            " endsWith [\"-i.\", \"Main.hs\"] \"Other.hs\")"
        )
        proc = _ghc_eval(probe)
        self.assertEqual(
            proc.returncode, 0, "ghc -e failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), "(True,True,False)")

    def test_empty_input_fails_closed_not_crash(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        text = OPT_CHECK.read_text(encoding="utf-8")
        lets = _helper_lets(text)
        proc = _ghc_eval(lets + " in endsWith ([] :: [String]) \"Main.hs\"")
        self.assertEqual(
            proc.returncode, 0, "total helper must not crash:\n%s"
            % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), "False")


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_partial_head(self) -> None:
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "Evil.hs"
            probe.write_text(
                "module Evil where\nf xs = head xs\n", encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "partial" and f["name"] == "head"
                    for f in findings),
                "gate must flag partial head",
            )

    def test_scanner_flags_bang_bang(self) -> None:
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "EvilIx.hs"
            probe.write_text(
                "module EvilIx where\nf xs = xs !! 0\n", encoding="utf-8")
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "partial" and f["name"] == "!!"
                    for f in findings),
                "gate must flag partial !!",
            )

    def test_old_last_crashes_on_empty(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _ghc_eval("last ([] :: [String])")
        self.assertNotEqual(
            old.returncode, 0,
            "old partial last must crash on empty input, got: %r"
            % old.stdout)
        self.assertIn("empty list", old.stderr)


if __name__ == "__main__":
    unittest.main()
