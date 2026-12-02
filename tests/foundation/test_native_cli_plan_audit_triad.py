# SPDX-License-Identifier: Apache-2.0
"""Native-CLI + plan audit triad (INV-QUAL-007).

Lane audit of ``native-hs/native-cli/*.hs`` and ``native-hs/plan/*.hs``:

* partial Prelude (``head``/``tail``/``init``/``last``/``fromJust``/``read``,
  plus ``!!``), catch-all ``_ ->`` branches, ``Note [Title]`` references,
  and strict ``-Wall -Werror`` compilation.
* Verdict: every remaining partial use is guarded (null/length checks,
  non-empty-by-construction argv builders, validator-checked ``read``,
  bounds-guarded ``!!``) except one latent partial, plus four
  scanner-hostile lowercase ``(see Note ...)`` spellings. This lane
  repairs exactly those:

  R1 (``native-hs/plan/ModuleRefCaseLower.hs``): four lowercase
  ``(see Note ...)`` spellings, which the quality scanner counts as
  duplicate Note *definitions*. Repaired to capitalized
  ``(See Note ...)`` references (zero semantic change; precedented by
  the declscc casing repair).
  R2 (``native-hs/native-cli/SourceToJarLiveCheck.hs``): ``badSha``
  used partial ``head``/``tail``. Totalized with an explicit
  empty-input branch that fails closed at the downstream grammar
  check instead of raising ``Prelude.head: empty list``.

Out of scope (owned by other lanes, reported not edited): the
``ghc-jvm-plan.cabal`` ``-Wmissing-export-lists`` flag finding, and the
thousands of pre-existing guarded partial/catch-all audit items.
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
REFACTOR = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"
LIVE_CHECK = ROOT / "native-hs" / "native-cli" / "SourceToJarLiveCheck.hs"
HANDLER_CHECK = ROOT / "native-hs" / "plan" / "ModuleStmEntrySeqHandlerCheck.hs"

# Byte-exact pre-fix snippets (from git, before this lane's repairs).
OLD_BADSHA = (
    "            badSha bound = (if head bound == 'a' then 'b' else 'a')"
    " : tail bound\n"
)
OLD_SEE_LINES = (
    "    -- Capped occurrence count (see Note [Join-inline budget]): an\n",
    "      -- it and forces the result spine (see Note [Join-inline budget]).\n",
    "-- directly (see Note [Join-inline budget]).\n",
    "          -- The contract replays exact representation spellings (see\n"
    "          -- Note [Nested data dispatch with multi-save resumes]): the\n",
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


def _badsha_equations(source: str) -> list[str]:
    """Extract the working-tree ``badSha`` equations for a live probe."""
    return [
        line.strip()
        for line in source.splitlines()
        if line.strip().startswith("badSha ")
        or line.strip().startswith("badSha(")
        or line.strip() == "badSha [] = []"
    ]


class AuditRegressionTest(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_badsha_no_partial_head_tail(self) -> None:
        text = LIVE_CHECK.read_text(encoding="utf-8")
        self.assertIn("badSha [] = []", text,
                      "total empty-input branch missing")
        self.assertIn("badSha (c : rest)", text,
                      "total cons branch missing")
        region = "\n".join(
            line for line in text.splitlines() if "badSha" in line)
        self.assertNotIn("head bound", region)
        self.assertNotIn("tail bound", region)

    def test_badsha_old_form_is_scanner_flagged(self) -> None:
        """The exact pre-fix line is a partial finding: test discriminates."""
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "OldBadSha.hs"
            probe.write_text(
                "module OldBadSha where\n"
                "badShaOld bound =\n" + OLD_BADSHA,
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            partials = {
                (f["line"], f["name"])
                for f in findings if f["rule"] == "partial"
            }
            self.assertIn((3, "head"), partials)
            self.assertIn((3, "tail"), partials)

    def test_see_casing_repaired(self) -> None:
        text = REFACTOR.read_text(encoding="utf-8")
        # Single-line lowercase spellings are what the scanner counts as
        # duplicate definitions; multi-line continuations are
        # scanner-invisible and keep the file's established style.
        import re
        self.assertEqual(
            re.findall(r"\(see Note \[[^\n\]]+\]", text), [],
            "single-line lowercase see-Note spellings remain")
        self.assertNotIn("see Note [Join-inline budget]): an", text)
        for title in ("Join-inline budget",
                      "Nested data dispatch with multi-save resumes"):
            self.assertIn("See Note [%s]" % title, text)

    def test_see_old_form_is_scanner_flagged(self) -> None:
        """Pre-fix lowercase lines count as duplicate defs: discriminates."""
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "OldSee.hs"
            probe.write_text(
                "module OldSee where\n"
                "-- Note [Join-inline budget]\n"
                "-- budget notes.\n"
                + OLD_SEE_LINES[0],
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "note-duplicate"
                    and f["name"] == "Join-inline budget"
                    for f in findings),
                "scanner must flag lowercase see as duplicate def",
            )


class AuditPositiveTest(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_touched_files_have_no_note_findings(self) -> None:
        findings, _ = lint.lint_roots([REFACTOR, LIVE_CHECK, HANDLER_CHECK])
        notes = [f for f in findings if f["rule"].startswith("note")]
        self.assertEqual(notes, [], "note findings: %r" % (notes,))

    def test_touched_files_have_no_new_partials(self) -> None:
        findings, _ = lint.lint_roots([REFACTOR, LIVE_CHECK])
        partials = [f for f in findings if f["rule"] == "partial"]
        text = LIVE_CHECK.read_text(encoding="utf-8").splitlines()
        # badSha's old head/tail line is gone; every remaining head/tail
        # partial in the live check must sit on a null-guarded assert line.
        guards = ("envLines", "recheckLines", "length sha ==",
                  "not (null")
        kept = []
        for f in partials:
            if not f["path"].endswith("SourceToJarLiveCheck.hs"):
                continue
            line = text[f["line"] - 1]
            self.assertTrue(
                any(g in line for g in guards),
                "unguarded partial at line %d: %s"
                % (f["line"], line.strip()))
            kept.append((f["line"], f["name"]))
        # head+tail on the null-guarded obs lines, last on the
        # length-guarded SHA-record line; nothing else.
        self.assertEqual(len(kept), 3, "partial drift: %r" % (kept,))
        self.assertEqual(sorted(n for _, n in kept), ["head", "last", "tail"])

    def test_badsha_semantics_preserved(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        text = LIVE_CHECK.read_text(encoding="utf-8")
        equations = _badsha_equations(text)
        self.assertEqual(len(equations), 2, equations)
        lets = "let " + " ; ".join(equations)
        probe = (
            lets + " in (badSha \"a8361\", badSha \"08361\", badSha \"\")"
        )
        proc = _ghc_eval(probe)
        self.assertEqual(
            proc.returncode, 0, "ghc -e failed:\n%s" % proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), '("b8361","a8361","")')

    def test_guarded_envlines_asserts_kept(self) -> None:
        """The kept head/tail stay behind their null guards (no weakening)."""
        text = LIVE_CHECK.read_text(encoding="utf-8")
        self.assertIn("assert \"hello admission hashed the installed envelope"
                      " binary\" (not (null envLines))", text)
        self.assertIn("assert \"hello envelope use-site recheck ran after"
                      " admission\" (not (null recheckLines))", text)


class AuditNegativeTest(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_scanner_flags_partial(self) -> None:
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

    def test_scanner_flags_dangling_note(self) -> None:
        with tempfile.TemporaryDirectory(prefix="audit-triad-") as tmp:
            probe = Path(tmp) / "Dangle.hs"
            probe.write_text(
                "module Dangle where\n"
                "-- See Note [No Such Note Xyz Abc].\n",
                encoding="utf-8",
            )
            findings, _ = lint.lint_roots([Path(tmp)])
            self.assertTrue(
                any(f["rule"] == "note-dangling"
                    for f in findings),
                "gate must flag dangling See Note",
            )

    def test_old_badsha_crashes_on_empty_new_refuses(self) -> None:
        if _ghc() is None:
            self.skipTest("no ghc on PATH: live probe deferred")
        old = _ghc_eval(
            "let badShaOld bound = (if head bound == 'a' then 'b' else 'a')"
            " : tail bound in badShaOld \"\"")
        self.assertNotEqual(
            old.returncode, 0,
            "old partial badSha must crash on empty input, got: %r"
            % old.stdout)
        text = LIVE_CHECK.read_text(encoding="utf-8")
        equations = _badsha_equations(text)
        new = _ghc_eval(
            "let " + " ; ".join(equations) + ' in badSha ""')
        self.assertEqual(new.returncode, 0,
                         "total badSha must not crash:\n%s"
                         % new.stderr[-2000:])
        self.assertEqual(new.stdout.strip(), '""')


if __name__ == "__main__":
    unittest.main()
