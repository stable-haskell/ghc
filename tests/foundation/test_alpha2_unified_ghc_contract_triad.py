# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the alpha.2 unified-GHC foundation seam (Goal 0037).

Goal 0037 (``INV-COMP-007``) folds ``ghcd`` (``--daemon`` / ``--lsp`` /
``--dap`` / ``--mcp``) and every codegen backend (``NCG`` / ``LLVM`` /
``JVM`` / ``CLR`` / ``WasmGC`` under ``GHC.Driver.Backend``) into one
upstream-built ``ghc``. The Delete-Hadrian / patch-surface auditor
(``scripts/audit_hadrian_and_patch_surface.py``) is the seam guard: it
must stay silent on the guard idioms the unified tree is written in
(Nix store derivation regex data, refusal-guard docstrings, thin
backend hook seams) while still failing closed on genuine build
coupling and invasive core patches.

Regression: the exact zero-Hadrian guard lines from
``scripts/run_upstream_runtests.py`` (a Nix store derivation regex
datum plus a refusal-guard docstring opener) scanned BLOCKED
(``HADRIAN_COUPLING`` x2) before the ``TOKEN_DATA`` / docstring-open
classifier fix and scan CLEAN after; the live flagged file carries
zero blocking findings.

Positive (+): a synthetic unified-backend tree (thin hook-seam
patches for all five ``GHC.Driver.Backend`` backends plus a daemon
flag refusal-guard module written in the exact guard idioms) scans
CLEAN with the expected informational codes.

Negative (-): a forbidden-core patch, a ``hadrian/`` rule
strengthening, and a malformed patch keep failing closed even when
labelled as backend work, and standalone ``hadrian`` tool tokens
(``hadrian/build`` argv, bare ``"hadrian"`` string) still block, so
the new token-data rule cannot launder real references.
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import audit_hadrian_and_patch_surface as audit  # noqa: E402


# Verbatim guard idioms from scripts/run_upstream_runtests.py: a Nix
# store derivation regex datum (hadrian glued into a longer token) and
# a refusal-guard function whose docstring opener names the tool.
GUARD_DATUM_LINE = (
    '_NIX_SOURCE_DERIVATION_RE = re.compile(r"[a-z0-9]{32}-hadrian-source")\n'
)
GUARD_DEF_LINE = "def _has_forbidden_tool_token(token):\n"
GUARD_DOCSTRING_OPEN = (
    '    """True when an argv token invokes a Hadrian/Cabal tool.\n'
)

REPRO_GUARD_MODULE = (
    "# Zero-Hadrian/Cabal tool guard: executable basenames and flags refuse,\n"
    "# store derivation names merely name the upstream checkout.\n"
    + GUARD_DATUM_LINE
    + "\n\n"
    + GUARD_DEF_LINE
    + GUARD_DOCSTRING_OPEN
    + "    Store checkouts never match.\n"
    + '    """\n'
    + "    return False\n"
)

BACKENDS = ("JVM", "CLR", "WasmGC", "NCG", "LLVM")
DAEMON_MODES = ("--daemon", "--lsp", "--dap", "--mcp")


def write(root: Path, rel: str, content: str) -> None:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")


def thin_backend_patch(backend: str) -> str:
    path = f"compiler/GHC/Driver/Backend/{backend}.hs"
    return (
        f"diff --git a/{path} b/{path}\n"
        f"--- a/{path}\n"
        f"+++ b/{path}\n"
        "@@ -1,2 +1,4 @@\n"
        " module Backend where\n"
        " backend = vanilla\n"
        f"+-- {backend} backend hook seam: delegate to the installed hook\n"
        f"+run{backend}Hook = installBackendHook\n"
    )


def blocking_for(report: dict, rel: str) -> list[dict]:
    return [f for f in report["findings"] if f["blocking"] and f["path"] == rel]


def info_codes(report: dict) -> set[str]:
    return {f["code"] for f in report["findings"] if not f["blocking"]}


class Alpha2RegressionTest(unittest.TestCase):
    """Regression: the exact guard idioms failed first, now scan CLEAN."""

    def test_regression_exact_guard_idioms_scan_clean(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/repro_zero_hadrian_guard.py", REPRO_GUARD_MODULE)
            report = audit.build_report(root)
            self.assertEqual(
                report["summary"]["status"], "CLEAN",
                f"guard idioms blocked: {blocking_for(report, 'scripts/repro_zero_hadrian_guard.py')}",
            )
            self.assertEqual(report["summary"]["blocking_findings"], 0)
            codes = info_codes(report)
            self.assertIn("TOKEN_DATA", codes)
            self.assertIn("NARRATIVE_MENTION", codes)

    def test_regression_live_flagged_file_carries_zero_blockers(self):
        findings = audit.scan_hadrian_mentions(ROOT)
        blockers = [
            f for f in findings
            if f.blocking and f.path == "scripts/run_upstream_runtests.py"
        ]
        self.assertEqual(blockers, [])


class Alpha2PositiveTest(unittest.TestCase):
    """Positive (+): unified-backend contract inputs stay CLEAN."""

    def test_positive_all_five_backend_hook_seams_are_thin(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "patches/ghc-9.14-foo/0001-unified-jvm-clr-hooks.patch",
                thin_backend_patch("JVM") + thin_backend_patch("CLR"),
            )
            write(
                root,
                "patches/ghc-9.14-foo/0002-unified-wasmgc-ncg-llvm-hooks.patch",
                thin_backend_patch("WasmGC")
                + thin_backend_patch("NCG")
                + thin_backend_patch("LLVM"),
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)
            thin = {
                f["detail"].split(" in ")[1].split(":")[0]
                for f in report["findings"]
                if f["code"] == "THIN_HOOK_SEAM"
            }
            for backend in BACKENDS:
                self.assertIn(
                    f"compiler/GHC/Driver/Backend/{backend}.hs", thin,
                    f"{backend} hook seam not classified THIN_HOOK_SEAM",
                )

    def test_positive_daemon_guard_module_stays_clean(self):
        modes = ", ".join(f'"{m}"' for m in DAEMON_MODES)
        module = (
            '"""Unified ghc daemon modes run in-process (no external ghcd)."""\n'
            f"_DAEMON_MODES = ({modes})\n"
            + GUARD_DATUM_LINE
            + "\n\n"
            + GUARD_DEF_LINE
            + GUARD_DOCSTRING_OPEN
            + "    Store checkouts never match.\n"
            + '    """\n'
            + "    return False\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/ghcd_flag_guard.py", module)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)

    def test_positive_unified_patch_queue_stays_clean(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "patches/ghc-9.14-foo/0001-unified-backend-hook.patch",
                thin_backend_patch("JVM"),
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["hadrian_blockers"], 0)
            self.assertEqual(report["summary"]["patch_blockers"], 0)


class Alpha2NegativeTest(unittest.TestCase):
    """Negative (-): backend labels never launder real violations."""

    def test_negative_backend_labelled_core_patch_still_invasive(self):
        body = (
            "diff --git a/compiler/GHC/Stg/Syntax.hs b/compiler/GHC/Stg/Syntax.hs\n"
            "--- a/compiler/GHC/Stg/Syntax.hs\n"
            "+++ b/compiler/GHC/Stg/Syntax.hs\n"
            "@@ -1,2 +1,3 @@\n"
            " module Syntax where\n"
            "-oldCase = undefined\n"
            "+newCase = installJvmBackendHook\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/0001-jvm-core.patch", body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "INVASIVE_CORE_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_backend_hadrian_rule_patch_still_blocked(self):
        body = (
            "diff --git a/hadrian/src/Rules/Backend/JVM.hs "
            "b/hadrian/src/Rules/Backend/JVM.hs\n"
            "--- a/hadrian/src/Rules/Backend/JVM.hs\n"
            "+++ b/hadrian/src/Rules/Backend/JVM.hs\n"
            "@@ -1,2 +1,6 @@\n"
            " module JVM where\n"
            "-oldRule = skip\n"
            "+newRule = hadrianRule\n"
            "+hookInstall = True\n"
            "+extraA = 1\n"
            "+extraB = 2\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/0001-jvm-hadrian-rules.patch", body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "HADRIAN_COUPLING_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_malformed_unified_patch_fails_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "patches/ghc-9.14-foo/0001-broken.patch", "diff --git broken\n")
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
