# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the GHC module import tier classifier (Slice 4).

The auditor (``scripts/audit_upstream_rebase_surface.py``) parses every
``import ... GHC.*`` line in every ``.hs``/``.hs-boot`` file under
``frontend/src/`` and ``patches/ghc/`` and classifies each imported module
deterministically into ``Tier 1 (Public Plugin/Driver API)`` (stable
upstream surface, importable anywhere in scope), ``Tier 2 (Sanctioned
Adapter Boundary)`` (deep compiler internals under a strict per-module
owner allowlist), or ``Tier 3 (Disallowed Private Internal)`` (every other
``GHC.*`` module, never importable). ``--api-tier-audit`` runs the slice
live and ``--check`` fails closed on any unallowlisted tier-2/tier-3 import
or budget growth; the structured ``api_tier_audit`` section is recorded in
``docs/reports/upstream-rebase-surface.json`` (report version 4).

Regression: the committed report carries an ``api_tier_audit`` section
equal to a live rescan (version 4, status clean, zero violations, pinned
tier counts), and both ``--api-tier-audit`` and ``--check`` exit 0 on the
live repo (the latter announces the api-tiers verdict).

Positive (+): a lone tier-1 import scans clean; an owner-file tier-2
import is allowed; qualified/hiding import forms classify; non-GHC
imports and non-matching names contribute no records; a clean queue
round-trips through ``--write``/``--check``.

Negative (-): a tier-2 import outside its owner allowlist fails with an
allowlist message; a tier-3 import fails closed as disallowed; tier-2
record growth above budget fails; a tampered ``api_tier_audit`` section
fails ``--check`` with drift; an empty scan fails closed.
"""

from __future__ import annotations

import importlib.util
import json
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

EXPORT = "frontend/src/GhcJvm/Frontend/Export.hs"
MSTG_PLUGIN = "frontend/src/GhcJvm/Frontend/MstgPlugin.hs"
TC_PLUGIN = "patches/ghc/plugin/Ac8TcPlugin.hs"
ADAPTER = "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs"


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
    def test_committed_report_carries_live_api_tier_audit(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        self.assertEqual(committed["version"], 4)
        live = audit.build_api_tier_audit(REPO)
        self.assertEqual(committed["api_tier_audit"], live)
        self.assertEqual(live["status"], "clean")
        self.assertEqual(live["violations"], [])
        self.assertEqual(
            live["tier_counts"], {"tier1": 62, "tier2": 18, "tier3": 0}
        )
        self.assertEqual(live["scanned_files"], 20)
        self.assertEqual(
            live["budgets"], {"max_tier2_imports": 20, "max_tier3_imports": 0}
        )

    def test_live_api_tier_audit_exits_zero(self):
        proc = run_audit("--api-tier-audit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers clean", proc.stdout)

    def test_live_check_announces_api_tiers(self):
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers OK", proc.stdout)


class PositiveTest(unittest.TestCase):
    def test_clean_single_tier1_import(self):
        files = {
            "patches/ghc/plugin/Probe.hs": (
                "module Probe where\nimport GHC.Plugins\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["status"], "clean")
            self.assertEqual(section["tier_counts"], {"tier1": 1, "tier2": 0, "tier3": 0})
            self.assertEqual(len(section["imports"]), 1)
            self.assertEqual(
                section["imports"][0]["tier"], "Tier 1 (Public Plugin/Driver API)"
            )
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_owner_tier2_import_allowed(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
                "import GHC.StgToCmm.Layout\n"
            ),
            TC_PLUGIN: "module Ac8TcPlugin where\nimport GHC.Core.Coercion\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"]["tier2"], 3)
            self.assertEqual(section["violations"], [])
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_qualified_and_hiding_forms_classify_tier1(self):
        files = {
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import qualified GHC as G\n"
                "import GHC.Plugins hiding (TcPlugin)\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"], {"tier1": 2, "tier2": 0, "tier3": 0})
            self.assertEqual(
                [e["module"] for e in section["imports"]], ["GHC", "GHC.Plugins"]
            )
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_non_ghc_imports_contribute_no_records(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": (
                "module GhcJvm.Frontend.Thing where\n"
                "import Data.Map.Strict as M\n"
                "import GHCX.Foo\n"
                "-- import GHC.CommentedOut\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["imports"], [])
            self.assertEqual(section["tier_counts"], {"tier1": 0, "tier2": 0, "tier3": 0})

    def test_tmp_check_roundtrip_with_clean_tiers(self):
        files = {
            ADAPTER: "module GhcJvm.Frontend.GhcCompatAdapter where\nimport GHC.Stg.Syntax\n",
            "patches/ghc/plugin/Probe.hs": "module Probe where\nimport GHC.Plugins\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("api tiers OK", proc.stdout)


class NegativeTest(unittest.TestCase):
    def test_unallowlisted_tier2_import_fails(self):
        files = {
            "patches/ghc/plugin/Probe.hs": (
                "module Probe where\nimport GHC.Stg.Syntax\n"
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
            proc = run_audit("--root", str(root), "--api-tier-audit")
            self.assertNotEqual(proc.returncode, 0)
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("api-tier violated", proc.stderr)

    def test_tier3_import_fails_closed_as_disallowed(self):
        files = {
            EXPORT: "module GhcJvm.Frontend.Export where\nimport GHC.Cmm.Expr\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"]["tier3"], 1)
            self.assertEqual(len(section["violations"]), 1)
            self.assertIn("Tier 3", section["violations"][0]["tier"])
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("disallowed" in p for p in problems))
            self.assertNotEqual(run_audit("--root", str(root), "--api-tier-audit").returncode, 0)

    def test_tier2_budget_growth_fails(self):
        lines = "".join(
            "import GHC.Stg.Syntax -- %d\n" % i
            for i in range(audit.MAX_TIER2_IMPORTS + 1)
        )
        files = {ADAPTER: "module GhcJvm.Frontend.GhcCompatAdapter where\n" + lines}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["violations"], [])
            self.assertEqual(section["status"], "attention")
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("budget exceeded" in p for p in problems))
            report = str(root / "surface.json")
            self.assertEqual(run_audit("--root", str(root), "--report", report, "--write").returncode, 0)
            proc = run_audit("--root", str(root), "--report", report, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("api-tier violated", proc.stderr)

    def test_tampered_tier_section_fails_check_with_drift(self):
        files = {
            "patches/ghc/plugin/Probe.hs": "module Probe where\nimport GHC.Plugins\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            report = root / "surface.json"
            self.assertEqual(
                run_audit("--root", str(root), "--report", str(report), "--write").returncode, 0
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
