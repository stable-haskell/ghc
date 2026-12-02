# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane alpha2-ghc-driver-hooks (Goal 0037).

The lane audits ``patches/stable-ghc-alpha1/`` (excluding the frozen
``abolish-system-cxx-std-lib-ghc-toolchain.patch``, owned by its own
lane) against ``scripts/audit_hadrian_and_patch_surface.py`` and the
``INV-COMP-007`` thin ``GHC.Driver.Backend`` (``NCG``, ``LLVM``,
``JVM``, ``CLR``, ``WasmGC``) + ``--daemon`` / ``--lsp`` / ``--dap`` /
``--mcp`` contracts.

Audit outcome: the owned ``pr202-liblink-standalone.patch`` is already
minimal — new-file-only hunks with zero hunk context lines — so no
hunk tightening was applied and the patch stays byte-identical; the
abolish patch keeps its pure-deletion ``hadrian`` hunk (``-3/+0``).
The live queue scans CLEAN.

Regression: the exact owned-patch surface is pinned (abolish
``4/4/+13/-112``, liblink ``3/3/+113/-1`` where the single ``-1`` is
the git format-patch signature trailer, not hunk content), the
liblink hunks carry zero ``' '``-prefixed context lines, and the
abolish ``hadrian/src/Rules/Generate.hs`` touch adds zero lines.

Positive (+): the live queue scans CLEAN with the expected
informational codes, synthetic thin hook seams for all five
``GHC.Driver.Backend`` backends classify ``THIN_HOOK_SEAM``, and a
guard module naming all four daemon modes needs no patch surface.

Negative (-): a backend-labelled forbidden-core patch, a
``hadrian/`` rule strengthening disguised as a hook, and a malformed
patch all fail closed, and standalone ``hadrian`` tool tokens in a
driver module still block, so the thin-seam rule never launders real
coupling.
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

ABOLISH_REL = (
    "patches/stable-ghc-alpha1/"
    "abolish-system-cxx-std-lib-ghc-toolchain.patch"
)
LIBLINK_REL = "patches/stable-ghc-alpha1/pr202-liblink-standalone.patch"
HADRIAN_TOUCH = "hadrian/src/Rules/Generate.hs"

# ALPHA2_GHC_DRIVER_HOOKS_SEAM
OWNED_SURFACE = {
    ABOLISH_REL: (4, 4, 13, 112),
    LIBLINK_REL: (3, 3, 113, 1),
}

BACKENDS = ("NCG", "LLVM", "JVM", "CLR", "WasmGC")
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


def hunk_context_lines(rel: str) -> list[str]:
    """Return ' '-prefixed lines inside patch hunks (redundant context)."""
    found: list[str] = []
    in_hunk = False
    for line in (ROOT / rel).read_text(encoding="utf-8").splitlines():
        if line.startswith("diff --git"):
            in_hunk = False
        elif line.startswith("@@ "):
            in_hunk = True
        elif in_hunk and line.startswith(" "):
            found.append(line)
    return found


class DriverHooksRegressionTest(unittest.TestCase):
    """Regression: the audited seam surface stays exactly as reviewed."""

    def test_regression_owned_patch_surface_exact(self):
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

    def test_regression_liblink_carries_no_hunk_context(self):
        self.assertEqual(hunk_context_lines(LIBLINK_REL), [])

    def test_regression_abolish_hadrian_touch_stays_pure_deletion(self):
        touches, error = audit.parse_patch_file(ROOT, ABOLISH_REL)
        self.assertIsNone(error)
        hadrian = [t for t in touches if t.upstream == HADRIAN_TOUCH]
        self.assertEqual(len(hadrian), 1)
        self.assertEqual((hadrian[0].added, hadrian[0].removed), (0, 3))


class DriverHooksPositiveTest(unittest.TestCase):
    """Positive (+): the seam contracts scan CLEAN."""

    def test_positive_patch_queue_scans_clean(self):
        report = audit.build_report(ROOT)
        self.assertEqual(report["summary"]["status"], "CLEAN")
        self.assertEqual(report["summary"]["blocking_findings"], 0)
        self.assertEqual(report["summary"]["unparsed_patch_files"], [])
        owned = [f for f in report["findings"] if f["path"] in OWNED_SURFACE]
        self.assertTrue(owned)
        self.assertEqual([f for f in owned if f["blocking"]], [])
        abolish = [
            f for f in owned
            if f["path"] == ABOLISH_REL and f["code"] == "ABOLISH_PATCH"
        ]
        self.assertEqual(len(abolish), 1)
        self.assertIn("+0", abolish[0]["detail"])
        liblink_codes = {
            f["code"] for f in owned if f["path"] == LIBLINK_REL
        }
        self.assertEqual(liblink_codes, {"TRACKED_UPSTREAM_EDIT"})

    def test_positive_all_five_backend_hook_seams_are_thin(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(
                root,
                "patches/ghc-9.14-hooks/0001-driver-backend-hooks.patch",
                "".join(thin_backend_patch(b) for b in BACKENDS),
            )
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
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

    def test_positive_daemon_modes_need_no_patch_surface(self):
        modes = ", ".join(f'"{m}"' for m in DAEMON_MODES)
        module = (
            '"""Unified ghc daemon modes run in-process (no external ghcd)."""\n'
            f"_DAEMON_MODES = ({modes})\n"
            "TOOL_GUARD = ('ghc', '--daemon')\n"
        )
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            write(root, "scripts/ghc_driver_daemon_modes.py", module)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "CLEAN")
            self.assertEqual(report["summary"]["blocking_findings"], 0)


class DriverHooksNegativeTest(unittest.TestCase):
    """Negative (-): backend labels never launder real violations."""

    def test_negative_backend_labelled_core_patch_still_invasive(self):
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
            write(root, "patches/ghc-9.14-hooks/0001-jvm-core.patch", body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "INVASIVE_CORE_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_hook_disguised_hadrian_rule_still_blocked(self):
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
            write(
                root,
                "patches/ghc-9.14-hooks/0001-jvm-hadrian-rules.patch", body)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            self.assertIn(
                "HADRIAN_COUPLING_PATCH",
                {f["code"] for f in report["findings"] if f["blocking"]},
            )

    def test_negative_malformed_hook_patch_fails_closed(self):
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
            write(root, "scripts/backend_jvm_driver.py", module)
            report = audit.build_report(root)
            self.assertEqual(report["summary"]["status"], "BLOCKED")
            codes = {
                f["code"] for f in report["findings"] if f["blocking"]
            }
            self.assertIn("HADRIAN_INVOCATION", codes)
            self.assertIn("HADRIAN_COUPLING", codes)


if __name__ == "__main__":
    unittest.main()
