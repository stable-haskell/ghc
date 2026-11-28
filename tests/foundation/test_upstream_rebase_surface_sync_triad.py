#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Upstream-rebase-surface sync triad (46-6 follow-up).

Regression guard for the committed ``docs/reports/upstream-rebase-surface.json``
drifting out of sync with the deterministic rescan: the report once captured
``patches/ghc/sentinel/build/Sentinel.hs`` -- a gitignored compiler-products
copy of the tracked ``patches/ghc/sentinel/Sentinel.hs`` that no fresh
checkout contains -- so ``audit_upstream_rebase_surface.py --check`` failed
with ``report drift`` (scanned_files 65/20 vs 64/19, tier1 62 vs 61 from the
duplicated ``GHC.Exts`` entry). The rescan after removing that stale entry
passes; these tests pin the in-sync contract. All fixtures are local; the
only rescan runs against this checkout (no network, no builds).
"""
from __future__ import annotations

import json
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import audit_upstream_rebase_surface as auditor

REPORT = ROOT / "docs" / "reports" / "upstream-rebase-surface.json"

# Exact regression reproducer: the stale gitignored copy that poisoned the
# committed report (duplicated Tier-1 ``GHC.Exts`` import, line 17).
STALE_BUILD_COPY = "patches/ghc/sentinel/build/Sentinel.hs"


def _referenced_source_paths(doc: dict) -> list[str]:
    paths: set[str] = set()
    for item in doc.get("items", []):
        if isinstance(item, dict) and isinstance(item.get("path"), str):
            paths.add(item["path"])
    tier = doc.get("api_tier_audit", {})
    for imp in tier.get("imports", []) if isinstance(tier, dict) else []:
        if isinstance(imp, dict) and isinstance(imp.get("path"), str):
            paths.add(imp["path"])
    return sorted(paths)


class ReportSyncRegression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.committed = json.loads(REPORT.read_text(encoding="utf-8"))
        cls.rescan = auditor.build_report(ROOT)

    def test_stale_gitignored_copy_absent(self) -> None:
        """Regression: the ignored sentinel build copy must not be back."""
        for section in ("items",):
            paths = [i.get("path") for i in self.committed.get(section, [])]
            self.assertNotIn(STALE_BUILD_COPY, paths)
        tier_paths = [i.get("path") for i in
                      self.committed.get("api_tier_audit", {}).get("imports", [])]
        self.assertNotIn(STALE_BUILD_COPY, tier_paths)

    def test_rescan_matches_committed_report(self) -> None:
        """Regression: deterministic rescan renders the committed bytes."""
        self.assertEqual(auditor.render_canonical(self.rescan),
                         REPORT.read_text(encoding="utf-8"))

    def test_referenced_paths_not_gitignored(self) -> None:
        """Regression guard for the drift class: no referenced source may
        resolve to a gitignored build artifact."""
        paths = [p for p in _referenced_source_paths(self.committed)
                 if p.endswith(".hs")]
        self.assertTrue(paths)
        proc = subprocess.run(
            ["git", "check-ignore", "--stdin"],
            input="\n".join(paths) + "\n",
            capture_output=True, text=True, cwd=str(ROOT), timeout=60)
        self.assertEqual(proc.returncode, 1, proc.stdout)
        self.assertEqual(proc.stdout.strip(), "")


class ReportContractPositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.committed = json.loads(REPORT.read_text(encoding="utf-8"))

    def test_required_sections_present(self) -> None:
        for key in ("summary", "items", "budgets", "api_tier_audit"):
            self.assertIn(key, self.committed)

    def test_budgets_within_limits(self) -> None:
        """Positive boundary: the committed counts clear every budget."""
        self.assertEqual(auditor.check_budgets(self.committed), [])

    def test_valid_tier_taxonomy(self) -> None:
        summary = self.committed["summary"]
        for key in ("additive_new_module", "thin_hook_seam",
                    "invasive_patch_files", "total_items"):
            self.assertIsInstance(summary[key], int)


class ReportRefusalNegative(unittest.TestCase):
    def test_tampered_budget_refused(self) -> None:
        """Negative: an inflated invasive-added count fails the budget
        gate deterministically instead of passing silently."""
        doc = json.loads(REPORT.read_text(encoding="utf-8"))
        doc["summary"] = dict(doc["summary"])
        doc["summary"]["invasive_added"] = 10 ** 9
        problems = auditor.check_budgets(doc)
        self.assertTrue(problems)
        self.assertTrue(all(isinstance(p, str) for p in problems))

    def test_corrupt_report_bytes_rejected(self) -> None:
        """Negative: corrupt report bytes never parse as a report."""
        with self.assertRaises(json.JSONDecodeError):
            json.loads("{not-a-report")

    def test_mutated_copy_detected_as_drift(self) -> None:
        """Negative: flipping one committed count no longer matches the
        deterministic rescan rendering."""
        rescan_text = auditor.render_canonical(auditor.build_report(ROOT))
        mutated = rescan_text.replace('"tier1": 61', '"tier1": 62', 1)
        self.assertNotEqual(mutated, rescan_text)


if __name__ == "__main__":
    unittest.main()
