# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the STG normalizer compat shim narrowing (Slot 5B).

``frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs`` owns the
version-sensitive ``GHC.Stg.Syntax`` expression / binding / right-hand-side /
top-level / alternative families plus the ``GHC.Types.Literal`` literal
family behind stable signatures (``CompatStgExpr`` / ``CompatStgArg`` /
``CompatStgOp`` / ``CompatStgAlt`` / ``CompatAltType`` / ``CompatLiteral`` /
``CompatLitNumType`` / ``CompatUpdateFlag`` aliases, bidirectional
``Compat*`` pattern synonyms with ``COMPLETE`` sets, and the
``compatLitNumTypeName`` / ``compatLitNumIsBigNat`` helpers, under
``Note [Stg Normalizer Compat Shim]``). The normalizing JSTG serializer
(``Export.hs``) reaches codegen-input STG only through that surface: it
imports the adapter with an explicit import list and names no raw
``Stg*`` / ``CgStg*`` / ``GenStgAlt`` / ``Lit*`` constructor, so a future
GHC pin that reshapes STG or ``Literal`` fails to compile in the adapter
first. The patterns erase to the underlying match (zero runtime
overhead) and the serializer output is byte-identical to the historical
direct matches. The tier audit (``scripts/audit_upstream_rebase_surface.py``)
keeps the ``GHC.Stg.Syntax`` Tier 2 module sole-owned by the adapter
(``GHC.Types.Literal`` stays Tier 1, now imported only by the adapter),
and ``--check`` fails on any direct consumer import or budget growth.
The narrowed surface is recorded in
``docs/reports/upstream-rebase-surface.json`` (report version 4).

Regression: the committed report carries an ``api_tier_audit`` section
equal to a live rescan (version 4, status clean, zero violations, pinned
counts 62 tier-1 / 18 tier-2 / 0 tier-3 over 20 files -- the adapter's new
``GHC.Types.Literal`` Tier-1 import exactly balances the serializer's
dropped one), the adapter solely owns the ``GHC.Stg.Syntax`` Tier 2
module, the serializer names no raw STG/Literal constructor and imports
the adapter explicitly, the aliases/patterns/helpers/notes are defined,
and both ``--api-tier-audit`` and ``--check`` exit 0 on the live repo.

Positive (+): every pattern family the serializer matches is wrapped
(top/binding/RHS/expression/argument/operation/alternative/alt-type/
update-flag/literal) with total ``COMPLETE`` sets and a total
nine-constructor ``LitNumType`` name mapping; the serializer signatures
use the ``Compat*`` aliases; ``topIds`` dogfoods ``compatStgTopBinders``;
the ``bignat``/``rubbish``/``ffi`` feature probes ride the helpers; a
clean queue round-trips through ``--write``/``--check``.

Negative (-): a raw ``StgApp`` match or a direct ``GHC.Types.Literal``
import in the serializer fails the normalizer-shape check; a Tier 3
import inside the adapter path fails closed as disallowed; a shim
source missing a ``COMPLETE`` set (or a pattern family) is refused by
the shape check; a tampered ``tier_counts`` section fails ``--check``
with drift.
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

#: The STG Tier 2 module the adapter alone may name after this slot.
STG_TIER2_MODULE = "GHC.Stg.Syntax"

#: Stable shim surface the adapter must define: type aliases.
SHIM_REQUIRED_ALIASES = (
    "CompatStgExpr",
    "CompatStgArg",
    "CompatStgOp",
    "CompatStgAlt",
    "CompatAltType",
    "CompatLiteral",
    "CompatLitNumType",
    "CompatUpdateFlag",
    "CompatStgTopBinding",
    "CompatStgRhs",
)

#: Every pattern synonym the serializer's matches require.
SHIM_REQUIRED_PATTERNS = (
    "CompatStgTopLifted",
    "CompatStgTopStringLit",
    "CompatStgNonRec",
    "CompatStgRec",
    "CompatStgRhsClosure",
    "CompatStgRhsCon",
    "CompatStgApp",
    "CompatStgLit",
    "CompatStgConApp",
    "CompatStgOpApp",
    "CompatStgCase",
    "CompatStgLet",
    "CompatStgLetNoEscape",
    "CompatStgTick",
    "CompatStgVarArg",
    "CompatStgLitArg",
    "CompatStgPrimOp",
    "CompatStgPrimCallOp",
    "CompatStgFCallOp",
    "CompatStgAlt",
    "CompatPolyAlt",
    "CompatMultiValAlt",
    "CompatAlgAlt",
    "CompatPrimAlt",
    "CompatReEntrant",
    "CompatUpdatable",
    "CompatSingleEntry",
    "CompatJumpedTo",
    "CompatLitChar",
    "CompatLitNumber",
    "CompatLitString",
    "CompatLitNullAddr",
    "CompatLitRubbish",
    "CompatLitFloat",
    "CompatLitDouble",
    "CompatLitLabel",
)

#: COMPLETE sets keeping the serializer's matches total.
SHIM_REQUIRED_COMPLETES = (
    "COMPLETE CompatStgTopLifted, CompatStgTopStringLit",
    "COMPLETE CompatStgNonRec, CompatStgRec",
    "COMPLETE CompatStgRhsClosure, CompatStgRhsCon",
    "COMPLETE CompatStgApp, CompatStgLit, CompatStgConApp, CompatStgOpApp, CompatStgCase, CompatStgLet, CompatStgLetNoEscape, CompatStgTick",
    "COMPLETE CompatStgVarArg, CompatStgLitArg",
    "COMPLETE CompatStgPrimOp, CompatStgPrimCallOp, CompatStgFCallOp",
    "COMPLETE CompatStgAlt",
    "COMPLETE CompatPolyAlt, CompatMultiValAlt, CompatAlgAlt, CompatPrimAlt",
    "COMPLETE CompatReEntrant, CompatUpdatable, CompatSingleEntry, CompatJumpedTo",
    "COMPLETE CompatLitChar, CompatLitNumber, CompatLitString, CompatLitNullAddr, CompatLitRubbish, CompatLitFloat, CompatLitDouble, CompatLitLabel",
)

#: Stable shim helpers the serializer must use.
SHIM_REQUIRED_HELPERS = (
    "compatLitNumTypeName",
    "compatLitNumIsBigNat",
    "compatStgTopBinders",
)

#: The nine 9.14 LitNumType constructors the name mapping must cover.
LITNUM_NAMES = (
    "LitNumBigNat",
    "LitNumInt",
    "LitNumInt8",
    "LitNumInt16",
    "LitNumInt32",
    "LitNumInt64",
    "LitNumWord",
    "LitNumWord8",
    "LitNumWord16",
    "LitNumWord32",
    "LitNumWord64",
)

#: Raw STG/Literal constructor and type tokens the serializer must never
#: name (word-boundary matched; the ``GHC.Types.Literal`` prose in its
#: import comment carries a ``(?<!\.)`` guard in the checker).
RAW_NORM_TOKENS = (
    "CgStgTopBinding",
    "CgStgRhs",
    "CgStgExpr",
    "StgTopLifted",
    "StgTopStringLit",
    "StgNonRec",
    "StgRec",
    "StgRhsClosure",
    "StgRhsCon",
    "StgApp",
    "StgLit",
    "StgConApp",
    "StgOpApp",
    "StgCase",
    "StgLetNoEscape",
    "StgLet",
    "StgTick",
    "StgVarArg",
    "StgLitArg",
    "StgPrimCallOp",
    "StgPrimOp",
    "StgFCallOp",
    "GenStgAlt",
    "PolyAlt",
    "MultiValAlt",
    "AlgAlt",
    "PrimAlt",
    "ReEntrant",
    "Updatable",
    "SingleEntry",
    "JumpedTo",
    "LitChar",
    "LitNumber",
    "LitString",
    "LitNullAddr",
    "LitRubbish",
    "LitFloat",
    "LitDouble",
    "LitLabel",
    "LitNumBigNat",
    "LitNumInt",
    "LitNumInt8",
    "LitNumInt16",
    "LitNumInt32",
    "LitNumInt64",
    "LitNumWord",
    "LitNumWord8",
    "LitNumWord16",
    "LitNumWord32",
    "LitNumWord64",
)

STG_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?(GHC\.Stg(?:\.[A-Za-z0-9_']+)*)")
LITERAL_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?(GHC\.Types\.Literal)\b")


def adapter_source() -> str:
    return (REPO / ADAPTER).read_text(encoding="utf-8")


def export_source() -> str:
    return (REPO / EXPORT).read_text(encoding="utf-8")


def stg_imports(text: str) -> list[str]:
    """Direct ``GHC.Stg*`` module imports named by one source text."""
    out = []
    for lineno, line in enumerate(text.splitlines(), 1):
        m = STG_IMPORT_RE.match(line)
        if m:
            out.append("line %d: %s" % (lineno, m.group(1)))
    return out


def literal_imports(text: str) -> list[str]:
    """Direct ``GHC.Types.Literal`` module imports named by one source text."""
    out = []
    for lineno, line in enumerate(text.splitlines(), 1):
        m = LITERAL_IMPORT_RE.match(line)
        if m:
            out.append("line %d: %s" % (lineno, m.group(1)))
    return out


def raw_norm_hits(text: str) -> list[str]:
    """Raw normalizer-surface tokens still named by one source text."""
    hits = []
    for token in RAW_NORM_TOKENS:
        if token == "StgLet":
            # StgLetNoEscape is its own token; keep the bare-let check exact.
            if re.search(r"\bStgLet\b(?!NoEscape)", text):
                hits.append(token)
        elif token in ("StgArg",):
            continue
        elif re.search(r"\b%s\b" % token, text):
            # Compat* spellings contain several tokens as substrings but
            # never on a word boundary (e.g. CompatStgApp vs StgApp), so a
            # hit here is a genuinely raw spelling.
            hits.append(token)
    if re.search(r"(?<!\.)\bLiteral\b(?!s)", text):
        # CompatLiteral is boundary-safe; GHC.Types.Literal prose is
        # dot-guarded; anything else is a raw Literal type use.
        stripped = re.sub(r"CompatLiteral", "", text)
        stripped = re.sub(r"GHC\.Types\.Literal", "", stripped)
        if re.search(r"\bLiteral\b", stripped):
            hits.append("Literal")
    return hits


def norm_shape_ok(adapter: str, export: str) -> bool:
    """Mirror of the normalizer-shim contract."""
    if "Note [Stg Normalizer Compat Shim]" not in adapter:
        return False
    for name in SHIM_REQUIRED_ALIASES:
        if ("type %s =" % name) not in adapter:
            return False
    for name in SHIM_REQUIRED_PATTERNS:
        if ("pattern %s" % name) not in adapter:
            return False
    for complete in SHIM_REQUIRED_COMPLETES:
        if complete not in adapter:
            return False
    for name in SHIM_REQUIRED_HELPERS:
        if name not in adapter:
            return False
    for name in LITNUM_NAMES:
        if name not in adapter:
            return False
    if stg_imports(export) or literal_imports(export):
        return False
    if raw_norm_hits(export):
        return False
    if "import GhcJvm.Frontend.GhcCompatAdapter\n  (" not in export:
        return False
    if "pattern CompatStgApp" not in export:
        return False
    return True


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
    def test_committed_report_carries_norm_shim_tier_audit(self):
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

    def test_adapter_solely_owns_stg_serializer_names_no_raw_surface(self):
        live = audit.build_api_tier_audit(REPO)
        self.assertEqual(
            live["tier2_owners"][STG_TIER2_MODULE], [ADAPTER], STG_TIER2_MODULE
        )
        export = export_source()
        self.assertEqual(stg_imports(export), [])
        self.assertEqual(literal_imports(export), [])
        self.assertEqual(raw_norm_hits(export), [])
        # The serializer reaches the surface through an explicit adapter
        # import list, never the blanket re-export.
        self.assertIn("import GhcJvm.Frontend.GhcCompatAdapter\n  (", export)
        self.assertNotIn("import GhcJvm.Frontend.GhcCompatAdapter\n", export.replace(
            "import GhcJvm.Frontend.GhcCompatAdapter\n  (", ""))
        self.assertIn("topIds = map fst . compatStgTopBinders", export)
        self.assertIn("compatLitNumTypeName nt", export)
        self.assertIn("compatLitNumIsBigNat nt", export)

    def test_shim_aliases_patterns_helpers_notes_present(self):
        adapter = adapter_source()
        export = export_source()
        self.assertTrue(norm_shape_ok(adapter, export))
        self.assertIn("supportedGhcVersion", adapter)
        self.assertIn("checkGhcCompatVersion", adapter)
        self.assertIn("Note [Stg Shape Compat Shim]", adapter)
        for needle in audit.AST_DUMP_NEEDLES:
            self.assertNotIn(needle, adapter, needle)
            self.assertNotIn(needle, export, needle)

    def test_live_audits_exit_zero(self):
        proc = run_audit("--api-tier-audit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers clean", proc.stdout)
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("api tiers OK", proc.stdout)


class PositiveTest(unittest.TestCase):
    def test_pattern_families_cover_every_matched_shape(self):
        adapter = adapter_source()
        for name in SHIM_REQUIRED_PATTERNS:
            self.assertIn("pattern %s" % name, adapter, name)
        for complete in SHIM_REQUIRED_COMPLETES:
            self.assertIn(complete, adapter, complete)
        for name in LITNUM_NAMES:
            self.assertIn(name, adapter, name)

    def test_serializer_signatures_use_stable_aliases(self):
        export = export_source()
        for sig in (
            "eiBinds :: [CompatStgTopBinding]",
            "topIds :: CompatStgTopBinding -> [Id]",
            "lit :: CompatLiteral -> Ex J",
            "altType :: CompatAltType -> Ex J",
            "opJ :: CompatStgOp -> Ex J",
            "arg :: CompatStgArg -> Ex J",
            "closureJ :: DIdSet -> CostCentreStack -> CompatUpdateFlag -> [Id] -> CompatStgExpr -> Type -> Maybe Type -> Ex J",
        ):
            self.assertIn(sig, export, sig)
        self.assertNotIn("CgStgTopBinding", export)
        self.assertNotIn("CgStgRhs", export)
        self.assertNotIn("CgStgExpr", export)
        self.assertNotIn("numType", export)

    def test_adapter_owned_stg_tree_scans_clean(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
                "import GHC.Types.Literal\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "import GhcJvm.Frontend.GhcCompatAdapter\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            section = audit.build_api_tier_audit(root)
            self.assertEqual(section["tier_counts"]["tier2"], 1)
            self.assertEqual(section["tier_counts"]["tier1"], 1)
            self.assertEqual(section["violations"], [])
            self.assertEqual(audit.check_api_tier_audit(section), [])

    def test_tmp_check_roundtrip_with_norm_shim_shape(self):
        files = {
            ADAPTER: (
                "module GhcJvm.Frontend.GhcCompatAdapter where\n"
                "import GHC.Stg.Syntax\n"
            ),
            EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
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
    def test_raw_stg_match_in_serializer_fails_shape_check(self):
        adapter = adapter_source()
        bad_export = (
            "module GhcJvm.Frontend.Export where\n"
            "import GhcJvm.Frontend.GhcCompatAdapter\n"
            "a1EmptyCaseTrigger (StgApp f args) ty = undefined\n"
        )
        self.assertFalse(norm_shape_ok(adapter, bad_export))
        self.assertEqual(raw_norm_hits(bad_export), ["StgApp"])

    def test_direct_literal_import_in_serializer_fails_shape_check(self):
        adapter = adapter_source()
        bad_export = (
            "module GhcJvm.Frontend.Export where\n"
            "import GhcJvm.Frontend.GhcCompatAdapter\n"
            "import GHC.Types.Literal (Literal(..))\n"
        )
        self.assertFalse(norm_shape_ok(adapter, bad_export))
        self.assertEqual(len(literal_imports(bad_export)), 1)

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

    def test_shim_missing_complete_set_is_refused(self):
        adapter = adapter_source()
        stripped = adapter.replace(
            "COMPLETE CompatStgApp, CompatStgLit, CompatStgConApp, CompatStgOpApp, CompatStgCase, CompatStgLet, CompatStgLetNoEscape, CompatStgTick",
            "COMPLETE CompatStgApp",
        )
        self.assertFalse(norm_shape_ok(stripped, export_source()))
        self.assertFalse(norm_shape_ok("module Bare where\n", "module E where\n"))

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
