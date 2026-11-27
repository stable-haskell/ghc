# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the STG shape compat shim narrowing (Slot 5D).

``frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs`` owns the
version-sensitive ``GHC.Stg.Syntax`` top-binding shape analysis and exposes
it behind stable signatures (``CompatStgTopBinding`` / ``CompatStgRhs``
aliases plus ``compatStgTopBinders``, the single ``StgTopLifted``
``NonRec``/``Rec``/``StgTopStringLit`` case split, under
``Note [Stg Shape Compat Shim]``). ``compatStgLFInfos`` is defined in terms
of the helper, byte-identical to the historical in-hook mapping.
``MstgPlugin.hs`` names no raw ``CgStg*`` / ``GenStg*`` / ``StgTop*`` /
``StgRhs*`` shape and reaches top bindings only through the
``CompatStgTopBinding`` alias, so a future GHC pin that reshapes STG fails
to compile in the adapter first. The blanket ``GHC.Stg.Syntax``
re-export stays for the normalizer (``Export.hs`` still matches
RHS/expression shapes directly; a later slot migrates that family). The
tier audit (``scripts/audit_upstream_rebase_surface.py``) keeps the
``GHC.Stg.Syntax`` Tier 2 module sole-owned by the adapter, and
``--check`` fails on any direct consumer import or budget growth. The
narrowed surface is recorded in
``docs/reports/upstream-rebase-surface.json`` (report version 4).

Regression: the committed report carries an ``api_tier_audit`` section
equal to a live rescan (version 4, status clean, zero violations, pinned
counts 62 tier-1 / 18 tier-2 / 0 tier-3 over 20 files), the adapter solely
owns the ``GHC.Stg.Syntax`` Tier 2 module, the hook installer names no raw
STG shape, the aliases/helper/version guard are defined with the
helper dogfooded by ``compatStgLFInfos``, and both ``--api-tier-audit``
and ``--check`` exit 0 on the live repo.

Positive (+): the helper exposes the exact ``NonRec``/``Rec``/
``StringLit`` case split the old hook-site mapping performed (string
literals yield ``Nothing`` for the missing RHS); the installer signatures
use the ``CompatStgTopBinding`` alias; a lone adapter owning the STG Tier
2 module while consumers stay STG-import-free scans clean; a clean queue
round-trips through ``--write``/``--check``.

Negative (-): a direct ``GHC.Stg.Syntax`` import in ``MstgPlugin.hs``
fails with an owner-allowlist message; a Tier 3 import inside the adapter
path fails closed as disallowed; a shim source missing the ``StringLit``
case is refused by the shape check; a tampered ``tier_counts`` section
fails ``--check`` with drift.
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

#: The STG Tier 2 module the adapter alone may name after this slot.
STG_TIER2_MODULE = "GHC.Stg.Syntax"

#: Stable shim surface the adapter must define.
SHIM_REQUIRED_DEFS = (
    "CompatStgTopBinding",
    "CompatStgRhs",
    "compatStgTopBinders",
)

#: Raw STG shape tokens the hook installer must never name (full
#: constructor/type spellings; the installer's boundary comment only
#: cites suffixed ``Foo*`` shorthands, never these tokens).
RAW_STG_TOKENS = (
    "CgStgTopBinding",
    "CgStgRhs",
    "GenStgBinding",
    "GenStgRhs",
    "GenStgTopBinding",
    "StgTopLifted",
    "StgTopStringLit",
    "StgNonRec",
    "StgRec",
    "StgRhsClosure",
    "StgRhsCon",
)

STG_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?(GHC\.Stg(?:\.[A-Za-z0-9_']+)*)")


def adapter_source() -> str:
    return (REPO / ADAPTER).read_text(encoding="utf-8")


def installer_source() -> str:
    return (REPO / MSTG_PLUGIN).read_text(encoding="utf-8")


def stg_imports(path: str, text: str | None = None) -> list[str]:
    """Direct ``GHC.Stg*`` module imports named by one source file."""
    if text is None:
        text = (REPO / path).read_text(encoding="utf-8")
    out = []
    for lineno, line in enumerate(text.splitlines(), 1):
        m = STG_IMPORT_RE.match(line)
        if m:
            out.append("%s line %d: %s" % (path, lineno, m.group(1)))
    return out


def shim_shape_ok(text: str) -> bool:
    """Mirror of the shim contract: aliases plus all three shape cases."""
    return (
        "type CompatStgTopBinding = CgStgTopBinding" in text
        and "type CompatStgRhs = CgStgRhs" in text
        and "compatStgTopBinders (StgTopLifted (StgNonRec binder rhs)) = [(binder, Just rhs)]" in text
        and "[(binder, Just rhs) | (binder, rhs) <- bindings]" in text
        and "compatStgTopBinders (StgTopStringLit binder _) = [(binder, Nothing)]" in text
        and "Note [Stg Shape Compat Shim]" in text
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
    def test_committed_report_carries_stg_shim_tier_audit(self):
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

    def test_adapter_solely_owns_stg_shape_installer_names_alias_only(self):
        live = audit.build_api_tier_audit(REPO)
        self.assertEqual(
            live["tier2_owners"][STG_TIER2_MODULE], [ADAPTER], STG_TIER2_MODULE
        )
        self.assertEqual(stg_imports(MSTG_PLUGIN), [])
        installer = installer_source()
        for token in RAW_STG_TOKENS:
            self.assertNotIn(token, installer, token)
        self.assertIn("shiBinds :: [CompatStgTopBinding]", installer)

    def test_shim_aliases_helper_notes_and_dogfood_present(self):
        adapter = adapter_source()
        for name in SHIM_REQUIRED_DEFS:
            self.assertIn(name, adapter, name)
        self.assertTrue(shim_shape_ok(adapter))
        self.assertIn("supportedGhcVersion", adapter)
        self.assertIn("checkGhcCompatVersion", adapter)
        # compatStgLFInfos dogfoods the helper: no direct top-level
        # shape match remains outside compatStgTopBinders.
        lf_section = adapter.split("compatStgLFInfos platform = mkNameEnv", 1)[1]
        self.assertIn("compatStgTopBinders top", lf_section)
        self.assertNotIn("StgTopLifted", lf_section)
        self.assertIn("See Note [Stg Shape Compat Shim]", installer_source())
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
    def test_helper_case_split_matches_historical_mapping(self):
        adapter = adapter_source()
        self.assertTrue(shim_shape_ok(adapter))
        self.assertIn("rhsLFInfo binder (Just rhs) = compatStgRhsLFInfo platform binder rhs", adapter)
        self.assertIn("rhsLFInfo _ Nothing = mkLFStringLit", adapter)

    def test_installer_signatures_use_stable_alias(self):
        installer = installer_source()
        self.assertIn("shiBinds :: [CompatStgTopBinding]", installer)
        self.assertIn("-> [CompatStgTopBinding]", installer)
        self.assertNotIn("CgStgTopBinding", installer)

    def test_adapter_owned_stg_tree_scans_clean(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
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
            self.assertEqual(section["tier_counts"]["tier2"], 1)
            self.assertEqual(section["violations"], [])
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_tmp_check_roundtrip_with_stg_shim_shape(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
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
    def test_direct_stg_import_in_installer_fails(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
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
            self.assertEqual(section["violations"][0]["module"], "GHC.Stg.Syntax")
            self.assertIn("owner allowlist", section["violations"][0]["reason"])
            problems = audit.check_api_tier_audit(section)
            self.assertTrue(any("api-tier violation" in p for p in problems))

    def test_tier3_import_in_adapter_path_fails_closed(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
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

    def test_shim_missing_stringlit_case_is_refused(self):
        self.assertFalse(
            shim_shape_ok(
                "module Bare where\n"
                "type CompatStgTopBinding = CgStgTopBinding\n"
                "type CompatStgRhs = CgStgRhs\n"
                "compatStgTopBinders (StgTopLifted (StgNonRec binder rhs)) = [(binder, Just rhs)]\n"
                "Note [Stg Shape Compat Shim]\n"
            )
        )
        self.assertFalse(shim_shape_ok("module Bare where\n"))

    def test_tampered_tier_counts_fail_check_with_drift(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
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
