# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane alpha2-backend-wiring (Goal 0037 prep).

The lane tightens ``patches/stable-ghc-alpha1/`` so the unified-``ghc``
backend wiring (``INV-COMP-007``) carries no gratuitous patch surface:
the ``hadrian/src/Rules/Generate.hs`` hunk of the abolish patch is a
pure deletion (``-3/+0``) with its rationale moved to the patch message,
instead of adding replacement comment lines inside the very ``hadrian/``
tree being abolished. Thin-hook semantics are untouched: the rule is
still deleted, and the remaining hunks keep their declarative content.

Regression: the pre-change blob of the abolish patch added three lines
inside ``hadrian/`` (``-3/+3``, at the ``removed >= added`` abolish
boundary); the tightened worktree hunk adds zero. The pre-change shape
is read from git history via ``_head_source()``, which resolves the
parent of the commit that first carries the
``ALPHA2_BACKEND_WIRING_PURE_DELETION`` marker and falls back to
``HEAD`` while the fix is still uncommitted (never a bare ``HEAD:``
comparison after the fix commit lands).

Positive (+): the live patch queue still scans CLEAN under
``audit_hadrian_and_patch_surface`` (the ``Generate.hs`` touch is an
informational ``ABOLISH_PATCH`` with ``+0``; the liblink shims stay
informational ``TRACKED_UPSTREAM_EDIT``), and the owned patch surface
is pinned exactly (abolish ``+13/-112`` over 4 files / 4 hunks, liblink
``+113/-1`` over 3 files / 3 hunks) with zero unparsed patches, so any
future gratuitous growth fails loudly. (The full-tree rebase rollup is
a separate lane's oracle: on the full checkout it currently reports 26
files / 49 hunks / +375 / -142 over its 24 / 48 / 300 / 40
budgets (this lane's owned patches contribute 7 / 7 / +126 / -113 of
that), and the committed ``docs/reports`` snapshot has drifted from the
live tree. Both are recorded as findings, not asserted here.)

Negative (-): a synthetic ``hadrian/`` addition (added > removed) still
fails closed as ``HADRIAN_COUPLING_PATCH``, a forbidden-core patch as
``INVASIVE_CORE_PATCH``, a malformed patch as ``UNPARSED_PATCH``, and
standalone ``hadrian`` tool tokens as ``HADRIAN_INVOCATION`` /
``HADRIAN_COUPLING``, so the pure-deletion rule never launders real
coupling.
"""

from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import audit_hadrian_and_patch_surface as audit  # noqa: E402

# Marker carried by this change; _head_source() resolves the commit
# that first introduces it. ALPHA2_BACKEND_WIRING_PURE_DELETION
ABOLISH_REL = (
    "patches/stable-ghc-alpha1/"
    "abolish-system-cxx-std-lib-ghc-toolchain.patch"
)
HADRIAN_TOUCH = "hadrian/src/Rules/Generate.hs"

# Exact owned-patch surface pins: (files, hunks, added, removed).
# Any gratuitous hunk growth must update these pins consciously.
OWNED_SURFACE = {
    ABOLISH_REL: (4, 4, 13, 112),
    "patches/stable-ghc-alpha1/pr202-liblink-standalone.patch": (3, 3, 113, 1),
}


def write(root: Path, rel: str, content: str) -> None:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


def _head_source() -> str:
    """Pre-change commit for the abolish patch, robust across commits.

    Resolves the parent of the first commit carrying the lane marker;
    falls back to HEAD while the fix is still uncommitted. Never a
    bare ``HEAD:`` comparison once the fix commit has landed.
    """
    try:
        out = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", "ALPHA2_BACKEND_WIRING_PURE_DELETION",
             "--", "tests/foundation/test_alpha2_backend_wiring_triad.py",
             ABOLISH_REL],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    if out.returncode != 0:
        return "HEAD"
    parents = out.stdout.strip().split()
    return parents[0] if parents else "HEAD"


def _blob_at(rev: str, rel: str) -> bytes:
    out = subprocess.run(
        ["git", "show", "%s:%s" % (rev, rel)],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=120)
    if out.returncode != 0:
        raise unittest.SkipTest("no %s blob at %s" % (rel, rev))
    return out.stdout


def _parse_blob(blob: bytes, rel: str):
    with tempfile.TemporaryDirectory() as td:
        root = Path(td)
        target = root / rel
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(blob)
        touches, error = audit.parse_patch_file(root, rel)
    return touches, error


class BackendWiringRegressionTest(unittest.TestCase):
    """Regression: the hadrian/ hunk adds nothing."""

    def test_regression_hadrian_touch_is_pure_deletion(self):
        touches, error = audit.parse_patch_file(ROOT, ABOLISH_REL)
        self.assertIsNone(error)
        hadrian = [t for t in touches if t.upstream == HADRIAN_TOUCH]
        self.assertEqual(len(hadrian), 1)
        self.assertEqual(hadrian[0].added, 0)
        self.assertEqual(hadrian[0].removed, 3)

    def test_regression_prechange_blob_had_added_lines(self):
        base = _head_source()
        blob = _blob_at(base, ABOLISH_REL)
        touches, error = _parse_blob(blob, ABOLISH_REL)
        self.assertIsNone(error)
        hadrian = [t for t in touches if t.upstream == HADRIAN_TOUCH]
        self.assertEqual(len(hadrian), 1)
        self.assertEqual(
            (hadrian[0].added, hadrian[0].removed), (3, 3),
            "pre-change blob must show the gratuitous +3/-3 shape",
        )

    def test_regression_install_rule_still_deleted(self):
        text = (ROOT / ABOLISH_REL).read_text(encoding="utf-8")
        self.assertIn("-        forM_ [Inplace, Final] $ \\iplace ->", text)
        self.assertIn("-            copyFile (\"mk\" -/- ", text)
        self.assertIn("system-cxx-std-lib-1.0.conf", text)


class BackendWiringPositiveTest(unittest.TestCase):
    """Positive (+): the tightened queue stays CLEAN and within budget."""

    def test_positive_patch_queue_scans_clean(self):
        report = audit.build_report(ROOT)
        self.assertEqual(report["summary"]["status"], "CLEAN")
        self.assertEqual(report["summary"]["blocking_findings"], 0)
        abolish = [
            f for f in report["findings"]
            if f["path"] == ABOLISH_REL and f["code"] == "ABOLISH_PATCH"
        ]
        self.assertEqual(len(abolish), 1)
        self.assertIn("+0", abolish[0]["detail"])

    def test_positive_liblink_shims_stay_tracked(self):
        report = audit.build_report(ROOT)
        rel = "patches/stable-ghc-alpha1/pr202-liblink-standalone.patch"
        codes = {
            f["code"] for f in report["findings"] if f["path"] == rel
        }
        self.assertEqual(codes, {"TRACKED_UPSTREAM_EDIT"})
        self.assertEqual(
            [f for f in report["findings"]
             if f["path"] == rel and f["blocking"]], [])

    def test_positive_owned_patch_surface_exact(self):
        for rel, (files, hunks, added, removed) in OWNED_SURFACE.items():
            touches, error = audit.parse_patch_file(ROOT, rel)
            self.assertIsNone(error, "unparsed owned patch: " + rel)
            self.assertEqual(len(touches), files, "file count: " + rel)
            self.assertEqual(
                sum(t.hunks for t in touches), hunks, "hunks: " + rel)
            self.assertEqual(
                sum(t.added for t in touches), added, "added: " + rel)
            self.assertEqual(
                sum(t.removed for t in touches), removed, "removed: " + rel)
        findings, unparsed = audit.scan_patch_surface(ROOT)
        self.assertEqual(unparsed, [])
        owned = [f for f in findings if f.path in OWNED_SURFACE]
        self.assertTrue(owned, "owned patches must be classified")
        self.assertEqual(
            [f for f in owned if f.blocking], [],
            "owned patches must stay non-blocking: %r"
            % ([(f.path, f.code) for f in owned if f.blocking],))


class BackendWiringNegativeTest(unittest.TestCase):
    """Negative (-): pure deletion never launders real coupling."""

    def test_negative_hadrian_addition_still_blocked(self):
        body = (
            "diff --git a/hadrian/src/Target.hs b/hadrian/src/Target.hs\n"
            "--- a/hadrian/src/Target.hs\n"
            "+++ b/hadrian/src/Target.hs\n"
            "@@ -1,2 +1,6 @@\n"
            " module Target where\n"
            "-oldRule = skip\n"
            "+newRule = hadrianRule\n"
            "+hookInstall = True\n"
            "+extraA = 1\n"
            "+extraB = 2\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, ABOLISH_REL, body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "HADRIAN_COUPLING_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_forbidden_core_patch_still_invasive(self):
        body = (
            "diff --git a/compiler/GHC/Stg/Syntax.hs "
            "b/compiler/GHC/Stg/Syntax.hs\n"
            "--- a/compiler/GHC/Stg/Syntax.hs\n"
            "+++ b/compiler/GHC/Stg/Syntax.hs\n"
            "@@ -1,2 +1,3 @@\n"
            " module Syntax where\n"
            "-oldCase = undefined\n"
            "+newCase = installJvmBackendHook\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/stable-ghc-alpha1/0001-jvm-core.patch", body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "INVASIVE_CORE_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_malformed_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, ABOLISH_REL, "diff --git broken\n")
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "UNPARSED_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_standalone_tool_tokens_still_block(self):
        module = (
            'BUILD_CMD = ["hadrian/build", "--flavour=quick"]\n'
            'TOOL = "hadrian"\n'
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/backend_jvm.py", module)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            codes = {
                f["code"] for f in report["findings"] if f["blocking"]
            }
            self.assertIn("HADRIAN_INVOCATION", codes)
            self.assertIn("HADRIAN_COUPLING", codes)


if __name__ == "__main__":
    unittest.main()
