# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the upstream-rebase guard slice (Slice 2).

The auditor (``scripts/audit_upstream_rebase_surface.py``) additionally
enforces the version-adapter boundary over ``frontend/`` and ``patches/ghc/``
(INV-COMP-001: only the hook-boundary owners ``GhcCompatAdapter.hs``,
``Export.hs``, ``MstgPlugin.hs`` and ``Driver.hs`` may import GHC codegen
internals; INV-COMP-002: no raw
unstable-AST dump entry point anywhere) and scores a synthetic ``9.14 ->
9.16`` AST/PrimOp delta dry run with deterministic risk (LOW/MED/HIGH),
failing closed on forbidden core-GHC patch creep or schema mismatch.

Regression: the committed ``docs/reports/upstream-rebase-surface.json``
carries the ``adapter_boundary`` (zero violations) and ``rebase_drill``
(pinned canned risk table) sections, the live ``--check`` exits 0, and the
live boundary scan is clean.

Positive (+): a clean tree scans violation-free; sanctioned plugin-API
imports (``GHC.Plugins``, ``GHC.Tc.Plugin``, ``GHC.Core.*`` in a typechecker
plugin) pass; an adapter owner importing codegen internals passes; the empty
delta scores LOW and the additive-only delta scores MED without fail-closed;
``--drill`` lists the pinned canned table.

Negative (-): a codegen import outside an adapter owner is a violation and
fails ``--check``; a dump needle (even inside an adapter owner) is a
violation; removed PrimOps, changed STG shapes, core-file creep, and schema
mismatch each score HIGH and fail closed; corrupt or mistyped delta JSON
fails closed (exit 2) without a traceback.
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

OWNER_EXPORT = "frontend/src/GhcJvm/Frontend/Export.hs"
OWNER_DRIVER = "frontend/app/GhcJvm/Frontend/Driver.hs"
THIN_MAIN = "frontend/app/Main.hs"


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


def run_audit_root(root: Path, *args: str) -> subprocess.CompletedProcess:
    report = str(root / "surface.json")
    return subprocess.run(
        [
            sys.executable,
            str(SCRIPTS / (AUDIT_REL + ".py")),
            "--root",
            str(root),
            "--report",
            report,
            *args,
        ],
        capture_output=True,
        text=True,
        cwd=str(REPO),
    )


class RegressionTest(unittest.TestCase):
    def test_committed_report_has_guard_sections(self):
        committed = json.loads((REPO / REPORT_REL).read_text(encoding="utf-8"))
        boundary = committed["adapter_boundary"]
        self.assertEqual(boundary["violations"], [])
        self.assertGreater(boundary["scanned_files"], 0)
        self.assertEqual(
            boundary["adapter_owners"],
            [
                "frontend/app/GhcJvm/Frontend/Driver.hs",
                "frontend/src/GhcJvm/Frontend/Export.hs",
                "frontend/src/GhcJvm/Frontend/GhcCompatAdapter.hs",
                "frontend/src/GhcJvm/Frontend/MstgPlugin.hs",
            ],
        )
        drill = committed["rebase_drill"]
        self.assertEqual(
            (drill["from_ghc"], drill["to_ghc"]), ("9.14", "9.16")
        )
        self.assertEqual(
            [(c["name"], c["risk"], c["fail_closed"]) for c in drill["canned"]],
            [
                ("clean-9.14-9.16", "LOW", False),
                ("additive-9.14-9.16", "MED", False),
                ("breaking-primop-9.14-9.16", "HIGH", True),
                ("breaking-ast-9.14-9.16", "HIGH", True),
                ("core-creep-9.14-9.16", "HIGH", True),
                ("schema-mismatch-9.14-9.16", "HIGH", True),
            ],
        )

    def test_live_check_exits_zero_with_guard_lines(self):
        proc = run_audit("--check")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("rebase surface OK", proc.stdout)
        self.assertIn("adapter boundary OK", proc.stdout)

    def test_live_boundary_scan_clean(self):
        violations, scanned = audit.scan_adapter_boundary(REPO)
        self.assertEqual(violations, [])
        self.assertGreater(scanned, 0)

    def test_driver_extraction_owner_regression(self):
        # Regression (Driver extracted from app/Main.hs): the extracted
        # Driver.hs carries the GHC.StgToCmm imports, so it must be the
        # boundary owner; the thin Main.hs entry point must not be.
        self.assertIn(OWNER_DRIVER, audit.ADAPTER_OWNER_MODULES)
        self.assertNotIn(THIN_MAIN, audit.ADAPTER_OWNER_MODULES)
        self.assertEqual(len(audit.ADAPTER_OWNER_MODULES), 4)
        files = {
            OWNER_DRIVER: (
                "module GhcJvm.Frontend.Driver where\n"
                "import GHC.StgToCmm (codeGen)\n"
            ),
            THIN_MAIN: (
                "module Main where\n"
                "import GhcJvm.Frontend.Driver (runFrontend)\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, scanned = audit.scan_adapter_boundary(root)
            self.assertEqual(violations, [])
            self.assertEqual(scanned, 2)

    def test_canned_drills_verify(self):
        self.assertEqual(audit.verify_canned_drills(), [])

    def test_install_delegates_to_real_stage1(self):
        # Regression: the stale direct `ghc --make` install-ghcd-hls body
        # (incomplete -i/package closure) must not return; the target must
        # delegate to the real stage1 Cabal closure, preserving PREFIX /
        # GHCD_GHC_BIN->PINNED_GHC overrides, install paths, and selfchecks.
        lines = (REPO / "Makefile").read_text(encoding="utf-8").splitlines()
        start = next(
            i for i, ln in enumerate(lines) if ln.startswith("install-ghcd-hls:")
        )
        body = []
        for ln in lines[start + 1 :]:
            if ln.strip() == "" or not ln.startswith("\t"):
                break
            body.append(ln)
        recipe = "\n".join(body)
        self.assertIn(
            '$(MAKE) -f mk/goal0037-stage12.mk stage1 PINNED_GHC="$$GHC_BIN"',
            recipe,
        )
        self.assertIn('GHC_BIN="$(or $(GHCD_GHC_BIN),$(PINNED_GHC))"', recipe)
        self.assertIn("GHC binary path must be absolute", recipe)
        self.assertIn("GHC not executable", recipe)
        self.assertIn(
            'STAGE1_BIN="$(CURDIR)/.build/goal0037/stage1/ghcd"', recipe
        )
        self.assertIn("stage1 ghcd not executable", recipe)
        self.assertIn('install -m 755 "$$STAGE1_BIN" "$$P/bin/ghcd"', recipe)
        self.assertIn('install -m 755 native-hs/ghcd/bin/haskell-language-server-wrapper "$$P/bin/haskell-language-server-wrapper"', recipe)
        self.assertIn('ln -sf haskell-language-server-wrapper "$$P/bin/haskell-language-server"', recipe)
        self.assertIn('ln -sf haskell-language-server-wrapper "$$P/bin/hls"', recipe)
        self.assertIn('"$$P/bin/ghcd" --self-check', recipe)
        self.assertIn('"$$P/bin/haskell-language-server-wrapper" --test', recipe)
        self.assertIn('"$$P/bin/hls" --numeric-version', recipe)
        for stale in (
            '"$$GHC_BIN" --make',
            "ghcd-hls-obj",
            "-hide-all-packages",
            "-ifrontend/src",
            "native-hs/ghcd/GhcdMain.hs",
            "-package ghc-boot-th",
        ):
            self.assertNotIn(stale, recipe)
        # Previous shared-driver purpose, now via the real linked closure:
        # stage1 builds exe:ghcd from cabal.project.stage1, whose ghcd
        # package links the shared GhcJvm.Frontend.Driver from the real
        # frontend/app tree (not a hand-listed direct -i closure).
        stage12 = (REPO / "mk/goal0037-stage12.mk").read_text(encoding="utf-8")
        self.assertIn(
            "REAL_PKGS = exe:ghcd exe:ghc lib:ghc-jvm-umbrella lib:pkg-cas lib:cas-ghc-lib",
            stage12,
        )
        self.assertTrue((REPO / "cabal.project.stage1").is_file())
        project = (REPO / "cabal.project.stage1").read_text(encoding="utf-8")
        self.assertIn("ghcd/ghcd.cabal", project)
        ghcd_cabal = (REPO / "native-hs/ghcd/ghcd.cabal").read_text(
            encoding="utf-8"
        )
        self.assertIn("executable ghcd", ghcd_cabal)
        self.assertIn("GhcJvm.Frontend.Driver", ghcd_cabal)
        self.assertTrue(
            (REPO / "frontend/app/GhcJvm/Frontend/Driver.hs").is_file()
        )


class PositiveTest(unittest.TestCase):
    def test_clean_tree_no_violations(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": (
                "module GhcJvm.Frontend.Thing where\n"
            ),
            "patches/ghc/adapter/probe.py": "# probe\n",
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, scanned = audit.scan_adapter_boundary(root)
            self.assertEqual(violations, [])
            self.assertEqual(scanned, 2)

    def test_plugin_api_imports_pass_boundary(self):
        files = {
            # A sanitized typechecker-plugin shape: sanctioned plugin APIs
            # (GHC.Plugins / GHC.Tc.Plugin / GHC.Core.*) are the adapter
            # surface for plugins, not codegen internals.
            "patches/ghc/plugin/SynthTc.hs": (
                "module SynthTc where\n"
                "import GHC.Plugins\n"
                "import GHC.Tc.Plugin\n"
                "import GHC.Core.Type (mkTyConApp)\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, _ = audit.scan_adapter_boundary(root)
            self.assertEqual(violations, [])

    def test_adapter_owner_codegen_import_passes(self):
        files = {
            OWNER_EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "import GHC.StgToCmm.Types (LambdaFormInfo (..))\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, scanned = audit.scan_adapter_boundary(root)
            self.assertEqual(violations, [])
            self.assertEqual(scanned, 1)

    def test_makefile_ghcd_direct_build_wiring(self):
        # The stage1 build must provide the same strict warnings,
        # entry point, frontend source root and dependencies for ghcd.
        stage = (REPO / "mk/goal0037-stage12.mk").read_text(encoding="utf-8")
        self.assertIn('"$(ROOT)/frontend/src" "$(STAGE_SRC)/frontend"', stage)
        self.assertIn('"$(ROOT)/frontend/app" "$(STAGE_SRC)/frontend-app"', stage)
        cabal = (REPO / "native-hs/ghcd/ghcd.cabal").read_text(encoding="utf-8")
        self.assertIn("-Wall -Werror", cabal.split("executable ghcd", 1)[0])
        daemon = cabal.split("executable ghcd", 1)[1].split("executable ghc", 1)[0]
        for needle in ("import:           warnings", "GhcdMain.hs", "../frontend",
                       "ghc-boot-th", "GhcJvm.Frontend.Driver"):
            self.assertIn(needle, daemon)

    def test_empty_delta_scores_low(self):
        scored = audit.score_rebase_delta(audit.parse_delta({}))
        self.assertEqual(scored["risk"], "LOW")
        self.assertFalse(scored["fail_closed"])

    def test_additive_delta_scores_med_without_fail_closed(self):
        delta = audit.parse_delta(
            {
                "added_primops": ["SynthPrimAddWordC"],
                "new_stg_constructors": ["SynthStgConSccTick"],
            }
        )
        scored = audit.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "MED")
        self.assertFalse(scored["fail_closed"])
        self.assertTrue(any("isolation holds" in r for r in scored["reasons"]))

    def test_drill_lists_pinned_canned_table(self):
        proc = run_audit("--drill")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for name, risk in [
            ("clean-9.14-9.16", "LOW"),
            ("additive-9.14-9.16", "MED"),
            ("breaking-primop-9.14-9.16", "HIGH"),
            ("core-creep-9.14-9.16", "HIGH"),
            ("schema-mismatch-9.14-9.16", "HIGH"),
        ]:
            self.assertIn("%s %s" % (risk, name), proc.stdout)

    def test_tmp_check_roundtrip_passes_with_guard(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Thing.hs": (
                "module GhcJvm.Frontend.Thing where\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            self.assertEqual(run_audit_root(root, "--write").returncode, 0)
            proc = run_audit_root(root, "--check")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("adapter boundary OK", proc.stdout)


class NegativeTest(unittest.TestCase):
    def test_codegen_import_outside_owner_fails_check(self):
        files = {
            "frontend/src/GhcJvm/Frontend/Rogue.hs": (
                "module GhcJvm.Frontend.Rogue where\n"
                "import GHC.StgToCmm.Types (LambdaFormInfo (..))\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, _ = audit.scan_adapter_boundary(root)
            self.assertEqual(len(violations), 1)
            self.assertEqual(violations[0]["kind"], "codegen-import")
            self.assertIn("GHC.StgToCmm", violations[0]["needle"])
            self.assertEqual(run_audit_root(root, "--write").returncode, 0)
            proc = run_audit_root(root, "--check")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("boundary violated", proc.stderr)

    def test_thin_main_codegen_import_fails_check(self):
        # Negative: the pre-extraction exemption for app/Main.hs is gone; a
        # codegen import there is a boundary violation like anywhere else.
        files = {
            THIN_MAIN: (
                "module Main where\n"
                "import GHC.StgToCmm.Layout (mkArgDescr)\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, _ = audit.scan_adapter_boundary(root)
            self.assertEqual(len(violations), 1)
            self.assertEqual(violations[0]["path"], THIN_MAIN)
            self.assertEqual(violations[0]["kind"], "codegen-import")

    def test_dump_needle_fails_even_in_adapter_owner(self):
        # INV-COMP-002 has no allowlist: raw AST dumps are refused everywhere,
        # including inside the hook-boundary owners.
        files = {
            OWNER_EXPORT: (
                "module GhcJvm.Frontend.Export where\n"
                "rendered = showSDocUnsafe (pprStg binds)\n"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            write_tree(root, files)
            violations, _ = audit.scan_adapter_boundary(root)
            self.assertEqual(len(violations), 1)
            self.assertEqual(violations[0]["kind"], "ast-dump")

    def test_removed_primop_fails_closed_high(self):
        delta = audit.parse_delta({"removed_primops": ["SynthPrimOldNarrow"]})
        scored = audit.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "HIGH")
        self.assertTrue(scored["fail_closed"])

    def test_changed_stg_shape_fails_closed_high(self):
        delta = audit.parse_delta(
            {"changed_stg_constructors": ["SynthStgRhsChanged"]}
        )
        scored = audit.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "HIGH")
        self.assertTrue(scored["fail_closed"])

    def test_core_creep_fails_closed_high(self):
        delta = audit.parse_delta(
            {"patched_core_files": ["compiler/GHC/Stg/Syntax.hs"]}
        )
        scored = audit.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "HIGH")
        self.assertTrue(scored["fail_closed"])
        self.assertTrue(any("creep" in r for r in scored["reasons"]))

    def test_schema_mismatch_fails_closed_high(self):
        delta = audit.parse_delta({"jstg_schema": 3})
        scored = audit.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "HIGH")
        self.assertTrue(scored["fail_closed"])
        self.assertTrue(any("schema" in r for r in scored["reasons"]))

    def test_drill_json_high_refuses_with_exit_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            delta_path = Path(tmp) / "delta.json"
            delta_path.write_text(
                json.dumps({"removed_primops": ["SynthPrimOldNarrow"]}),
                encoding="utf-8",
            )
            proc = run_audit("--drill-json", str(delta_path))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("FAIL-CLOSED", proc.stderr)

    def test_corrupt_delta_json_fails_closed_without_crash(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.json"
            bad.write_text("this is not json {", encoding="utf-8")
            proc = run_audit("--drill-json", str(bad))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("FAIL-CLOSED", proc.stderr)

    def test_mistyped_and_unknown_delta_fields_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            for name, payload in [
                ("mistyped.json", {"added_primops": "not-a-list"}),
                ("unknown.json", {"synth_future_field": []}),
                ("scalar.json", [1, 2, 3]),
            ]:
                path = Path(tmp) / name
                path.write_text(json.dumps(payload), encoding="utf-8")
                proc = run_audit("--drill-json", str(path))
                self.assertEqual(proc.returncode, 2, name)
                self.assertIn("FAIL-CLOSED", proc.stderr, name)


if __name__ == "__main__":
    unittest.main()
