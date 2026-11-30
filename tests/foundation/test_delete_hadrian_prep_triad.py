# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Delete-Hadrian prep audit.

Covers ``scripts/audit_hadrian_and_patch_surface.py``:

* regression: a synthetic dirty tree carrying the exact Delete-Hadrian-prep
  defects (hardcoded ``hadrian/build`` invocation, unacknowledged
  ``hadrian/`` Makefile input, prescriptive ``hadrian/build`` doc line,
  invasive patch to version-adapter-owned core, patch strengthening
  ``hadrian/`` rules) is BLOCKED. The defects fail first here; removing
  them is the fix.
* positive (+): valid boundary inputs (zero-Hadrian refusal guards,
  abolish-transition deletions, thin-hook additions, legacy-compat
  comments, flag-parity labels) report no blockers, and the live
  repository surface reports CLEAN.
* negative (-): corrupt, out-of-contract, and adversarial inputs
  (malformed/binary/empty patches, hostile capitalisation, refusal-string
  mentions, child-process smuggling) fail closed deterministically with
  zero crashes and zero spawned processes.
"""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import audit_hadrian_and_patch_surface as audit  # noqa: E402


INVOCATION_SH = "#!/bin/sh\nhadrian/build --flavour=quick stage1:exe:ghc\n"

MAKEFILE_COUPLING = (
    "check-foo: ## build via hadrian\n"
    "\thadrian/src/Settings.hs -o build/foo\n"
)

PRESCRIPTION_MD = (
    "# Build\n\nRun hadrian/build stage1 to build this compiler.\n"
)

CORE_PATCH = """\
diff --git a/compiler/GHC/CoreToStg.hs b/compiler/GHC/CoreToStg.hs
--- a/compiler/GHC/CoreToStg.hs
+++ b/compiler/GHC/CoreToStg.hs
@@ -1,3 +1,3 @@
 module CoreToStg where
-oldCoreToStg = undefined
+newCoreToStg = undefined
"""

HADRIAN_RULE_PATCH = """\
diff --git a/hadrian/src/Rules/New.hs b/hadrian/src/Rules/New.hs
--- a/hadrian/src/Rules/New.hs
+++ b/hadrian/src/Rules/New.hs
@@ -0,0 +1,3 @@
+module New where
+newRule = hadrianRule
+hookInstall = True
"""

ABOLISH_PATCH = """\
diff --git a/hadrian/src/Rules/Generate.hs b/hadrian/src/Rules/Generate.hs
--- a/hadrian/src/Rules/Generate.hs
+++ b/hadrian/src/Rules/Generate.hs
@@ -1,3 +1,2 @@
 copyRules = do
-        installFakeUnit
         return ()
"""

THIN_HOOK_PATCH = """\
diff --git a/compiler/GHC/Driver/Backend.hs b/compiler/GHC/Driver/Backend.hs
--- a/compiler/GHC/Driver/Backend.hs
+++ b/compiler/GHC/Driver/Backend.hs
@@ -1,2 +1,4 @@
 module Backend where
 backend = vanilla
+-- hook seam: delegate codegen choice to the installed hook
+runHook = installMstgHook
"""

# Exact dashboard_chrome.py _REDACT_TERMS shape (UI screenshot-blur regex
# alternation): a 'hadrian' token inside a REDACT string-literal
# collection, zero build coupling. BLOCKED before the REDACT_TERM_ONLY
# fix, CLEAN after.
REDACT_CHROME = """\
#!/usr/bin/env python3
\"\"\"Shared cockpit chrome (blur toggle).\"\"\"
REDACT_STORAGE_KEY = "ghc_jvm_redact"
_REDACT_TERMS = (
    "ghc-jvm|ghc-ng|stable-ghc|pure-th|pureth|template-haskell|"
    "template haskell|spliceth|hadrian|9\\\\.14\\\\.1|9\\\\.14|"
    "GHC|ghc|Haskell|JVM|Java|Temurin|"
)
"""

REAL_INVOCATION_APPENDED = (
    "\nBUILD_CMD = [\"hadrian/build\", \"--flavour=quick\"]\n"
)


def write(root: Path, rel: str, content: bytes | str) -> None:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    if isinstance(content, str):
        path.write_text(content, encoding="utf-8")
    else:
        path.write_bytes(content)


def codes(report: dict) -> set[str]:
    return {f["code"] for f in report["findings"] if f["blocking"]}


class DeleteHadrianPrepRegressionTest(unittest.TestCase):
    """Regression: the exact Delete-Hadrian-prep defects fail first."""

    def test_regression_synthetic_dirty_tree_is_blocked(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/build.sh", INVOCATION_SH)
            write(root, "Makefile", MAKEFILE_COUPLING)
            write(root, "docs/architecture/EVIL.md", PRESCRIPTION_MD)
            write(root, "patches/ghc-9.14-foo/0001-core.patch", CORE_PATCH)
            write(
                root,
                "patches/stable-ghc-alpha1/9999-strengthen.patch",
                HADRIAN_RULE_PATCH,
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            found = codes(report)
            for expected in (
                "HADRIAN_INVOCATION",
                "HADRIAN_COUPLING",
                "FORBIDDEN_DOC_PRESCRIPTION",
                "INVASIVE_CORE_PATCH",
                "HADRIAN_COUPLING_PATCH",
            ):
                self.assertIn(expected, found)

    def test_regression_redact_terms_tuple_is_not_coupling(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/dashboard_chrome.py", REDACT_CHROME)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)
            info = {f["code"] for f in report["findings"] if not f["blocking"]}
            self.assertIn("REDACT_TERM_ONLY", info)


class DeleteHadrianPrepPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs stay clean."""

    def test_positive_boundary_inputs_report_no_blockers(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "scripts/guard.py",
                'if "hadrian" in argv or "cabal" in argv:\n'
                '    raise ValueError("driver argv must stay zero-Hadrian/Cabal-free")\n',
            )
            write(
                root,
                "scripts/help.py",
                'help="the Hadrian-equivalent -O2 unfolding set"\n',
            )
            write(
                root,
                "native-hs/mstg/Way.hs",
                "-- Unmodified Cabal/Hadrian build plans expect four artifacts\n",
            )
            write(root, "patches/stable-ghc-alpha1/0001-abolish.patch", ABOLISH_PATCH)
            write(root, "patches/ghc-9.14-foo/0001-hook.patch", THIN_HOOK_PATCH)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)
            info = {f["code"] for f in report["findings"] if not f["blocking"]}
            self.assertIn("REFUSAL_GUARD", info)
            self.assertIn("ABOLISH_PATCH", info)
            self.assertIn("THIN_HOOK_SEAM", info)

    def test_positive_live_repo_surface_is_clean(self):
        report = audit.build_report(ROOT)
        self.assertEqual(report["summary"]["status"], "CLEAN")
        self.assertEqual(report["summary"]["blocking_findings"], 0)
        self.assertEqual(report["summary"]["hadrian_blockers"], 0)
        self.assertEqual(report["summary"]["patch_blockers"], 0)
        self.assertEqual(report["summary"]["unparsed_patch_files"], [])

    def test_positive_report_is_deterministic_json(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/guard.py", "# zero-hadrian plumbing only\n")
            first = json.dumps(audit.build_report(root), sort_keys=True)
            second = json.dumps(audit.build_report(root), sort_keys=True)
            self.assertEqual(first, second)

    def test_positive_redact_collection_variants_stay_clean(self):
        variants = (
            # single-line tuple form under another REDACT name
            'PRIVACY_REDACT_TOKENS = ("ghc-jvm|hadrian|blur",)\n',
            # list form with a single-quoted hadrian token
            "REDACT_EXTRA = [\n    'hadrian',\n    'ghc',\n]\n",
            # token substring (never a bare build reference) stays data
            "_REDACT_TERMS = (\n    \"pre-hadrian-post|ghc\",\n)\n",
        )
        for index, content in enumerate(variants):
            with tempfile.TemporaryDirectory() as td:
                root = Path(td)
                write(root, f"scripts/chrome{index}.py", content)
                report = audit.build_report(root)
                self.assertEqual(
                    report["summary"]["status"], "CLEAN",
                    f"positive: redact variant {index} unexpectedly blocked",
                )
                self.assertEqual(report["summary"]["blocking_findings"], 0)


class DeleteHadrianPrepNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed, zero crash."""

    def test_negative_malformed_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/bad.patch", "diff --git broken\n")
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn("UNPARSED_PATCH", codes(report))

    def test_negative_binary_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/bin.patch", b"diff --git a/x\x00\x01\n")
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn("UNPARSED_PATCH", codes(report))

    def test_negative_empty_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/empty.patch", "# no diffs here\n")
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn("UNPARSED_PATCH", codes(report))

    def test_negative_hostile_mentions_neither_crash_nor_block(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "docs/architecture/NOTE.md",
                "# Note\n\nHADRIAN is legacy; upstream documents say so.\n",
            )
            write(
                root,
                "scripts/refuse.py",
                'raise ValueError("Hadrian/Cabal tool path refused")\n',
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)

    def test_negative_real_invocation_in_chrome_file_still_blocks(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "scripts/dashboard_chrome.py",
                REDACT_CHROME + REAL_INVOCATION_APPENDED,
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn("HADRIAN_INVOCATION", codes(report))

    def test_negative_invocation_token_inside_redact_tuple_still_blocks(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "scripts/dashboard_chrome.py",
                REDACT_CHROME.replace(
                    "spliceth|hadrian|", "spliceth|hadrian/build X|"
                ),
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn("HADRIAN_INVOCATION", codes(report))

    def test_negative_auditor_spawns_zero_child_processes(self):
        source = Path(audit.__file__).read_text(encoding="utf-8")
        for token in (
            "subprocess",
            "popen",
            "check_output",
            "os.system",
            "os.exec",
            "os.spawn",
            "os.fork",
        ):
            self.assertNotIn(token, source)


if __name__ == "__main__":
    unittest.main()
