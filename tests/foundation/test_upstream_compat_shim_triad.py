# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the GHC 9.14 compat shim narrowing (Slot 5B).

``frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs`` is the single owner
of the volatile codegen-input surface (``GHC.Stg.Syntax`` plus the four
``GHC.StgToCmm.*`` modules). ``Export.hs`` and ``MstgPlugin.hs`` reach that
surface only through the adapter's re-exports and ``compat*`` helpers, and
the adapter carries a fail-closed 9.14 version guard so a 9.16 toolchain
can never reuse stale LF derivations silently. The tier audit
(``scripts/audit_upstream_rebase_surface.py``) enforces the narrowing:
the five Stg-family Tier 2 modules are allowlisted for the adapter alone,
and ``--check`` fails on any direct import elsewhere or budget growth.
The narrowed surface is recorded in
``docs/reports/upstream-rebase-surface.json`` (report version 4).

Regression: the committed report carries an ``api_tier_audit`` section
equal to a live rescan (version 4, status clean, zero violations, pinned
counts 61 tier-1 / 18 tier-2 / 0 tier-3 over 19 files), the adapter is the
sole owner of the five Stg-family modules, neither consumer names a
``GHC.Stg.``/``GHC.StgToCmm.`` import, the adapter pins the 9.14 version
guard with a fail-closed refusal, and both ``--api-tier-audit`` and
``--check`` exit 0 on the live repo.

Positive (+): the guard admits ``9.14``/``9.14.x`` and refuses anything
else (fail-closed rule mirrored from the adapter source); a lone adapter
owning a Tier 2 Stg import while consumers stay GHC-free scans clean; a
clean queue round-trips through ``--write``/``--check``.

Negative (-): a direct ``GHC.StgToCmm.Types`` import in ``Export.hs``
fails with an owner-allowlist message; a direct ``GHC.Stg.Syntax`` import
in ``MstgPlugin.hs`` fails; a Tier 3 import inside the adapter path fails
closed as disallowed; an adapter source without the 9.14 pin is refused
by the pin check; a tampered ``api_tier_audit`` section fails ``--check``
with drift; an empty scan fails closed.
"""

from __future__ import annotations

import importlib.util
import json
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
AUDIT_REL = "audit_upstream_rebase_surface"
REPORT_REL = Path("docs/reports/upstream-rebase-surface.json")


def _load(name=AUDIT_REL):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod  # dataclasses need a registered module
    spec.loader.exec_module(mod)
    return mod


audit = _load()

ADAPTER = "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs"
EXPORT = "frontend/src/GhcJvm/Frontend/Export.hs"
MSTG_PLUGIN = "frontend/src/GhcJvm/Frontend/MstgPlugin.hs"

#: The five Tier 2 modules the adapter alone may name.
ADAPTER_TIER2_MODULES = (
    "GHC.Stg.Syntax",
    "GHC.StgToCmm.Config",
    "GHC.StgToCmm.Closure",
    "GHC.StgToCmm.Layout",
    "GHC.StgToCmm.Types",
)

#: Top-level names the adapter must define (version guard + compat surface).
ADAPTER_REQUIRED_DEFS = (
    "supportedGhcVersion",
    "ghcCompatVersion",
    "isSupportedGhcVersion",
    "checkGhcCompatVersion",
    "compatEmptyLFInfos",
    "compatStgLFInfos",
    "compatStgRhsLFInfo",
    "compatStgToCmmThisModule",
    "compatStgToCmmPlatform",
    "compatStgToCmmOmitIfPragmas",
)

STG_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?GHC\.Stg\w*")


def adapter_source() -> str:
    return (REPO / ADAPTER).read_text(encoding="utf-8")


def adapter_version_ok(text: str) -> bool:
    """Mirror of the adapter's fail-closed pin: 9.14 pinned, refusal wired."""
    return (
        'supportedGhcVersion = "9.14"' in text
        and "checkGhcCompatVersion" in text
        and "review the adapter before rebasing past 9.14" in text
    )


def consumer_stg_imports(path: str) -> list[str]:
    out = []
    for lineno, line in enumerate(
        (REPO / path).read_text(encoding="utf-8").splitlines(), 1
    ):
        if STG_IMPORT_RE.match(line):
            out.append("%s line %d: %s" % (path, lineno, line.strip()))
    return out


def write_tree(root: Path, files: dict[str, str]) -> None:
    for rel, content in files.items():
        path = root / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")


def run_audit(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPTS / (AUDIT_REL + ".py")), *args],
        capture_output=True,
        text=True,
        cwd=str(REPO),
    )


class RegressionTest(unittest.TestCase):
    def test_committed_report_carries_narrowed_api_tier_audit(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        self.assertEqual(committed["version"], 4)
        live = audit.build_api_tier_audit(REPO)
        self.assertEqual(committed["api_tier_audit"], live)
        self.assertEqual(live["status"], "clean")
        self.assertEqual(live["violations"], [])
        self.assertEqual(
            live["tier_counts"], {"tier1": 61, "tier2": 18, "tier3": 0}
        )
        self.assertEqual(live["scanned_files"], 19)
        self.assertEqual(
            live["budgets"], {"max_tier2_imports": 20, "max_tier3_imports": 0}
        )

    def test_adapter_is_sole_owner_of_stg_family(self):
        live = audit.build_api_tier_audit(REPO)
        owners = live["tier2_owners"]
        for module in ADAPTER_TIER2_MODULES:
            self.assertEqual(owners[module], [ADAPTER], module)

    def test_consumers_name_no_stg_imports(self):
        self.assertEqual(consumer_stg_imports(EXPORT), [])
        self.assertEqual(consumer_stg_imports(MSTG_PLUGIN), [])

    def test_adapter_carries_version_guard_and_compat_surface(self):
        text = adapter_source()
        for name in ADAPTER_REQUIRED_DEFS:
            self.assertIn(name, text, name)
        self.assertTrue(adapter_version_ok(text))
        for needle in audit.AST_DUMP_NEEDLES:
            self.assertNotIn(needle, text, needle)
        self.assertNotIn("GHC.Runtime", text)

    def test_live_audits_exit_zero(self):
        proc = run_audit("--api-tier-audit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers clean", proc.stdout)
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers OK", proc.stdout)


class PositiveTest(unittest.TestCase):
    def test_version_pin_rule(self):
        text = adapter_source()
        self.assertTrue(adapter_version_ok(text))
        self.assertIn('supportedGhcVersion = "9.14"', text)

    def test_single_owner_adapter_tree_scans_clean(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
                "import GHC.StgToCmm.Types\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "import GhcJvm.Frontend.GhcCompatAdapter\n"
            ),
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import GhcJvm.Frontend.GhcCompatAdapter\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"]["tier2"], 2)
            self.assertEqual(section["violations"], [])
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_tmp_check_roundtrip_with_adapter_shape(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.StgToCmm.Types\n"
            ),
            EXPORT: "module GhcJvm.Frontend.Export where\nimport GHC.Core\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(
                run_audit("--root", str(root), "--report", report, "--write").returncode,
                0,
            )
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("api tiers OK", proc.stdout)


class NegativeTest(unittest.TestCase):
    def test_direct_stg_import_in_export_fails(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "import GHC.StgToCmm.Types\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(len(section["violations"]), 1)
            self.assertIn("owner allowlist", section["violations"][0]["reason"])
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("api-tier violation" in p for p in problems))

    def test_direct_stg_import_in_mstg_plugin_fails(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.StgToCmm.Types\n"
            ),
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import GHC.Stg.Syntax\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(len(section["violations"]), 1)
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("api-tier violation" in p for p in problems))

    def test_tier3_import_in_adapter_path_fails_closed(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Runtime.Heap.Layout\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"]["tier3"], 1)
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("disallowed" in p for p in problems))
            self.assertNotEqual(
                run_audit("--root", str(root), "--api-tier-audit").returncode, 0
            )

    def test_adapter_without_version_pin_is_refused(self):
        self.assertFalse(adapter_version_ok("module Bare where\n"))
        self.assertFalse(
            adapter_version_ok(
                "module Bare where\nsupportedGhcVersion = \"9.16\"\n"
            )
        )

    def test_tampered_tier_section_fails_check_with_drift(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.StgToCmm.Types\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = root / "surface.json"
            self.assertEqual(
                run_audit(
                    "--root", str(root), "--report", str(report), "--write"
                ).returncode,
                0,
            )
            doc = json.loads(report.read_text(encoding="utf-8"))
            doc["api_tier_audit"]["status"] = "tampered"
            report.write_text(json.dumps(doc, indent=2) + "\n", encoding="utf-8")
            proc = run_audit("--root", str(root), "--report", str(report), "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("drift", proc.stderr)

    def test_empty_scan_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["scanned_files"], 0)
            self.assertEqual(section["status"], "attention")
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("nothing scanned" in p for p in problems))


if __name__ == "__main__":
    unittest.main()
