# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Core-syntax compat shim narrowing (Slot 5B).

``frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs`` owns the two
version-sensitive ``GHC.Core``-family imports the hook installer needs
(``GHC.Core`` for the ``Bind`` constructor shape, ``GHC.Core.TyCon`` for
the ``TyCon`` type) and exposes them behind stable shim signatures
(``CompatCoreBind`` / ``CompatTyCon`` plus ``compatCoreBindBndrs``, under
``Note [Core Bind Compat Shim]``). ``MstgPlugin.hs`` names no
``GHC.Core.*`` import and reaches both facts only through the shim, so a
future GHC pin that reshapes ``Bind`` fails to compile in the adapter
first. ``Export.hs`` keeps its own direct Core imports for the normalizer
(a later slot migrates that family). The tier audit
(``scripts/audit_upstream_rebase_surface.py``) allowlists the two modules
for the adapter, and ``--check`` fails on any direct consumer import or
budget growth. The narrowed surface is recorded in
``docs/reports/upstream-rebase-surface.json`` (report version 4).

Regression: the committed report carries an ``api_tier_audit`` section
equal to a live rescan (version 4, status clean, zero violations, pinned
counts 62 tier-1 / 18 tier-2 / 0 tier-3 over 20 files), the adapter owns
both Core-family Tier 2 modules, the hook installer names no direct
``GHC.Core``/``GHC.Core.TyCon`` import, the shim aliases and accessor are
defined with the version guard intact, and both ``--api-tier-audit`` and
``--check`` exit 0 on the live repo.

Positive (+): the shim exposes the exact ``NonRec``/``Rec`` case split the
old hook-site ``flattenBind`` performed; the installer signatures use the
``CompatTyCon`` alias; a lone adapter owning both Core Tier 2 modules
while consumers stay GHC-Core-free scans clean; a clean queue
round-trips through ``--write``/``--check``.

Negative (-): a direct ``GHC.Core`` import in ``MstgPlugin.hs`` fails with
an owner-allowlist message; a direct ``GHC.Core.TyCon`` import in
``MstgPlugin.hs`` fails the same way; a Tier 3 import inside the adapter
path fails closed as disallowed; a shim source missing the ``Rec`` case
is refused by the shape check; a tampered ``tier_counts`` section fails
``--check`` with drift.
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

#: The Core Tier 2 family the adapter alone (plus the normalizer / Tc
#: plugin owners) may name after this slot.
CORE_TIER2_MODULES = ("GHC.Core", "GHC.Core.TyCon")

#: Every other Core-family Tier 2 module the installer must never name.
OTHER_CORE_TIER2 = (
    "GHC.Core.Coercion",
    "GHC.Core.DataCon",
    "GHC.Core.Reduction",
    "GHC.Core.Type",
    "GHC.Core.TyCo.FVs",
    "GHC.Core.TyCo.Rep",
)

#: Stable shim surface the adapter must define.
SHIM_REQUIRED_DEFS = (
    "CompatCoreBind",
    "CompatTyCon",
    "compatCoreBindBndrs",
)

CORE_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?(GHC\.Core(?:\.[A-Za-z0-9_']+)*)")


def adapter_source() -> str:
    return (REPO / ADAPTER).read_text(encoding="utf-8")


def installer_source() -> str:
    return (REPO / MSTG_PLUGIN).read_text(encoding="utf-8")


#: Tier 2 Core-family modules: the version-sensitive internals the hook
#: installer must never name directly (``GHC.Core.Opt.*`` is Tier 1 and
#: stays importable everywhere).
TIER2_CORE_FAMILY = frozenset(CORE_TIER2_MODULES + OTHER_CORE_TIER2)


def core_tier2_imports(path: str, text: str | None = None) -> list[str]:
    """Tier 2 ``GHC.Core*`` module imports named by one source file."""
    if text is None:
        text = (REPO / path).read_text(encoding="utf-8")
    out = []
    for lineno, line in enumerate(text.splitlines(), 1):
        m = CORE_IMPORT_RE.match(line)
        if m and m.group(1) in TIER2_CORE_FAMILY:
            out.append("%s line %d: %s" % (path, lineno, m.group(1)))
    return out


def shim_shape_ok(text: str) -> bool:
    """Mirror of the shim contract: aliases plus both Bind cases."""
    return (
        "type CompatCoreBind = Bind Id" in text
        and "type CompatTyCon = TyCon" in text
        and "compatCoreBindBndrs (NonRec b _) = [b]" in text
        and "compatCoreBindBndrs (Rec pairs) = map fst pairs" in text
        and "Note [Core Bind Compat Shim]" in text
    )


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
    def test_committed_report_carries_core_shim_tier_audit(self):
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

    def test_adapter_owns_core_family_installer_names_none(self):
        live = audit.build_api_tier_audit(REPO)
        owners = live["tier2_owners"]
        self.assertEqual(
            owners["GHC.Core"], [EXPORT, ADAPTER], "GHC.Core"
        )
        self.assertEqual(
            owners["GHC.Core.TyCon"],
            [EXPORT, audit.API_TIER_TC_PLUGIN, ADAPTER],
            "GHC.Core.TyCon",
        )
        named = core_tier2_imports(MSTG_PLUGIN)
        self.assertEqual(named, [])
        for module in CORE_TIER2_MODULES + OTHER_CORE_TIER2:
            self.assertNotIn(module, [n.rsplit(": ", 1)[-1] for n in named])

    def test_shim_aliases_accessor_and_notes_present(self):
        adapter = adapter_source()
        for name in SHIM_REQUIRED_DEFS:
            self.assertIn(name, adapter, name)
        self.assertTrue(shim_shape_ok(adapter))
        self.assertIn("supportedGhcVersion", adapter)
        self.assertIn("checkGhcCompatVersion", adapter)
        installer = installer_source()
        self.assertIn("compatCoreBindBndrs bind", installer)
        self.assertIn("[CompatTyCon]", installer)
        self.assertIn("See Note [Core Bind Compat Shim]", installer)
        for needle in audit.AST_DUMP_NEEDLES:
            self.assertNotIn(needle, adapter, needle)

    def test_live_audits_exit_zero(self):
        proc = run_audit("--api-tier-audit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers clean", proc.stdout)
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers OK", proc.stdout)


class PositiveTest(unittest.TestCase):
    def test_shim_case_split_matches_historical_flatten(self):
        adapter = adapter_source()
        self.assertTrue(shim_shape_ok(adapter))
        self.assertIn("compatCoreBindBndrs (NonRec b _) = [b]", adapter)
        self.assertIn("compatCoreBindBndrs (Rec pairs) = map fst pairs", adapter)

    def test_installer_signatures_use_stable_alias(self):
        installer = installer_source()
        self.assertIn("shiTyCons :: [CompatTyCon]", installer)
        self.assertNotIn("shiTyCons :: [TyCon]", installer)

    def test_adapter_owned_core_tree_scans_clean(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core\n"
                "import GHC.Core.TyCon\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "import GHC.Core\n"
                "import GHC.Core.TyCon\n"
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
            self.assertEqual(section["tier_counts"]["tier2"], 4)
            self.assertEqual(section["violations"], [])
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_tmp_check_roundtrip_with_core_shim_shape(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core\n"
            ),
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import GhcJvm.Frontend.GhcCompatAdapter\n"
            ),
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
    def test_direct_core_import_in_installer_fails(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core\n"
                "import GHC.Core.TyCon\n"
            ),
            EXPORT: "module GhcJvm.Frontend.Export where\nimport GHC.Core\n",
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import GHC.Core\n"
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

    def test_direct_tycon_import_in_installer_fails(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core.TyCon\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\nimport GHC.Core.TyCon\n"
            ),
            MSTG_PLUGIN: (
                "module GhcJvm.Frontend.MstgPlugin where\n"
                "import GHC.Core.TyCon\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(len(section["violations"]), 1)
            self.assertEqual(section["violations"][0]["module"], "GHC.Core.TyCon")
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("api-tier violation" in p for p in problems))

    def test_tier3_import_in_adapter_path_fails_closed(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core\n"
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

    def test_shim_missing_rec_case_is_refused(self):
        self.assertFalse(
            shim_shape_ok(
                "module Bare where\n"
                "type CompatCoreBind = Bind Id\n"
                "type CompatTyCon = TyCon\n"
                "compatCoreBindBndrs (NonRec b _) = [b]\n"
            )
        )
        self.assertFalse(shim_shape_ok("module Bare where\n"))

    def test_tampered_tier_counts_fail_check_with_drift(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Core\n"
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
            doc["api_tier_audit"]["tier_counts"]["tier2"] = 999
            report.write_text(json.dumps(doc, indent=2) + "\n", encoding="utf-8")
            proc = run_audit("--root", str(root), "--report", str(report), "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("drift", proc.stderr)


if __name__ == "__main__":
    unittest.main()
