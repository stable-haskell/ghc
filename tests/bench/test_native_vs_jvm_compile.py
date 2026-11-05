# SPDX-License-Identifier: Apache-2.0
"""Compile-matrix routing: composite steps, module graph, frozen JSTG."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from compile_adapters import (  # noqa: E402
    CompileRefused,
    build_command,
    build_composite_steps,
)

import run_native_vs_jvm_bench as runner  # noqa: E402


class CompositeStepsTests(unittest.TestCase):
    def test_composite_is_two_real_steps_never_composite_token(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "program.jar"
            step1, jstg, step2 = build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=Path("Hello.hs"),
                output=out,
            )
        self.assertNotIn("COMPOSITE", step1 + step2)
        self.assertNotIn("COMPOSITE", [str(jstg)])
        # Step 1 is the pinned native frontend emitting JSTG ...
        self.assertEqual(step1[0], "ghc-jvm-frontend")
        self.assertIn("--jstg-out", step1)
        self.assertTrue(str(step1[-1]).endswith(".hs"))
        # ... step 2 runs the Stage 2 jar on that JSTG document.
        self.assertEqual(step2[:2], ["java", "-jar"])
        self.assertIn(str(jstg), step2)
        self.assertTrue(str(jstg).endswith(".jstg.json"))

    def test_composite_rejects_non_hs_input(self) -> None:
        with self.assertRaises(CompileRefused):
            build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=Path("Hello.jstg.json"),
                output=Path("/tmp/program.jar"),
            )

    def test_build_command_never_emits_composite_pseudo_argv(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-stage2", tool="stage2",
                source=Path("Hello.hs"),
                output=Path("/tmp/program.jar"),
                scope="source_composite",
                stage2_jar=Path("/stage2.jar"),
            )


class ModuleGraphTests(unittest.TestCase):
    def test_generate_modules_never_reaches_ghc(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            build_dir = Path(tmp)
            cell = {
                "id": "compile-module-graph",
                "variant": "default",
                "parameters": {"modules": 16, "functions_per_module": 32},
            }
            main_hs = runner.materialize_module_graph(cell, build_dir)
            self.assertTrue(main_hs.is_file())
            self.assertEqual(main_hs.name, "Main.hs")
            self.assertNotEqual(main_hs.name, "generate_modules.py")
            mods = sorted((build_dir / "srcgen").glob("Mod*.hs"))
            self.assertEqual(len(mods), 16)
            resolved = runner.resolve_cell_source(cell, build_dir)
            self.assertTrue(str(resolved).endswith("Main.hs"))


class FrozenJstgTests(unittest.TestCase):
    def test_stage2_backend_without_jar_is_missing_prerequisite(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cell = {"id": "self-compile-hello", "variant": "backend",
                    "path": "tier4/self-compile-hello"}
            rec = runner.compile_cell(
                cell, compiler="jvm-stage2", opt="O1",
                out_dir=Path(tmp), repo_root=ROOT, native_ghc="ghc",
                stage1=None, stage2_jar=None, java="java",
                artifact="pruned", profile="native", timeout_s=60.0,
            )
        self.assertEqual(rec["status"], "missing-prerequisite")

    def test_frozen_hello_jstg_fixture_exists(self) -> None:
        fixture = (
            ROOT / "benchmarks" / "suite" / "tier4" / "self-compile-hello"
            / "Hello.jstg.json"
        )
        self.assertTrue(fixture.is_file(), "frozen Hello.jstg.json present")
        import json

        doc = json.loads(fixture.read_text(encoding="utf-8"))
        self.assertEqual(doc.get("format"), "jstg")
        self.assertEqual(doc.get("module", {}).get("name"), "Main")
        mains = [
            b for b in doc.get("bindings", [])
            if b.get("binds", [{}])[0].get("binder", {}).get("id", {}).get(
                "name") == "main"
        ] if doc.get("bindings") else []
        self.assertTrue(mains, "fixture exports a Main.main binding")


if __name__ == "__main__":
    unittest.main()
