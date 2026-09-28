# SPDX-License-Identifier: Apache-2.0
"""X0: the frontend derives StgConApp arg_reps from the DataCon (HELLO blocker).

GHC's EnforceEpt replaces the StgConApp [[PrimRep]] field with a bottom
(panic "mkSeqs shouldn't use the type arg") when it rebuilds a
strict-field application with possibly untagged arguments. The exporter
forced that field and panicked: on GHC.Internal.Real at -O1, and on the
preserved two-module user reproducer below at -O0 and -O1. The fix
derives arg_reps from the DataCon instead (spec V6.2: always empty in
codegen-input STG).

- StrictConRegression: the preserved reproducer (fixtures/x0-strictcon/
  X0StrictLib.hs + X0StrictEntry.hs). RED on the base frontend (exit 1,
  mkSeqs panic while compiling X0StrictLib) at both levels, GREEN after
  the fix. The GHC.Internal.Real reproducer is evidence-only (a 227-node
  --make closure): it died at node 57 of 227 on base and exports fully
  after the fix; see the X0 READY. Replay the base RED for this file by
  building the frontend at base aa2f6892 in a scratch worktree and
  running with GHC_JVM_FRONTEND_BIN=<that binary>.
- AdjacentPositives: shapes that exported on base and must keep
  exporting (unboxed tuples, strict constructors over tagged arguments,
  lazy fields).
- AdjacentNegatives: the failure taxonomy around the fix (ill-typed:
  exit 1, no document; missing module: nonzero, no document).
- StrictConDifferential: the reproducer program run natively (oracle
  GHC) and on the JVM must agree.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import jsonschema

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "x0-strictcon"
SCHEMA = ROOT / "schemas" / "jstg-v2.schema.json"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ["-O0", "-O1"]
TIMEOUT = 600

REPRODUCER = ["X0StrictLib.hs", "X0StrictEntry.hs"]
REPRODUCER_DOCS = ["X0StrictEntry.jstg.json", "X0StrictLib.jstg.json"]
POSITIVES = ["X0StrictTuple.hs", "X0StrictTagged.hs", "X0StrictLazy.hs"]
ENTRY = "X0StrictEntry.entry"
DIFF_ARG = "3"
DIFF_EXPECTED = b"18\n"


def frontend_binary() -> Path:
    """The frontend under test: BUILD_ROOT's, unless GHC_JVM_FRONTEND_BIN
    points at another binary (replays the base RED with a pre-fix binary)."""
    override = os.environ.get("GHC_JVM_FRONTEND_BIN", "")
    if override:
        return Path(override)
    return ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def export(work: Path, level: str, modules: list[str], copy: list[str] | None = None) -> subprocess.CompletedProcess:
    """Run the frontend over `modules` in a scratch copy of `copy` (default: modules)."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in modules if copy is None else copy:
        shutil.copy(FIXTURES / m, src / m)
    fe = frontend_binary()
    if not fe.is_file():
        raise AssertionError(f"{fe} is missing; run `make frontend`")
    return procgroup.run(
        [str(fe), "--jstg-out", str(work / "jstg"), level, "-no-link",
         "-outputdir", str(work / "out"), *modules],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)


def con_arg_reps(doc: object) -> list[object]:
    """Every con node's arg_reps in a decoded document."""
    found: list[object] = []

    def visit(x: object) -> None:
        if isinstance(x, dict):
            if x.get("e") == "con":
                found.append(x.get("arg_reps"))
            for v in x.values():
                visit(v)
        elif isinstance(x, list):
            for v in x:
                visit(v)

    visit(doc)
    return found


class StrictConRegression(unittest.TestCase):
    def test_reproducer_exports_at_both_levels(self) -> None:
        validator = jsonschema.Draft202012Validator(json.loads(SCHEMA.read_text(encoding="utf-8")))
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                r = export(work, level, REPRODUCER)
                self.assertEqual(r.returncode, 0, f"frontend failed:\n{r.stderr}")
                docs = sorted((work / "jstg").glob("*.jstg.json"))
                self.assertEqual([p.name for p in docs], REPRODUCER_DOCS)
                reps: list[object] = []
                for p in docs:
                    doc = json.loads(p.read_bytes())
                    validator.validate(doc)
                    reps.extend(con_arg_reps(doc))
                self.assertGreater(len(reps), 0, "no con nodes exported?")
                for a in reps:
                    self.assertEqual(a, [], "non-empty arg_reps in codegen-input STG")


class AdjacentPositives(unittest.TestCase):
    def test_tuple_tagged_and_lazy_shapes_export(self) -> None:
        for module in POSITIVES:
            for level in LEVELS:
                with self.subTest(module=module, level=level), tempfile.TemporaryDirectory() as tmp:
                    work = Path(tmp)
                    r = export(work, level, [module])
                    self.assertEqual(r.returncode, 0, f"{module} {level} failed:\n{r.stderr}")
                    docs = list((work / "jstg").glob("*.jstg.json"))
                    self.assertEqual(len(docs), 1)
                    for a in con_arg_reps(json.loads(docs[0].read_bytes())):
                        self.assertEqual(a, [])


class AdjacentNegatives(unittest.TestCase):
    def test_ill_typed_module_fails_with_exit_1_and_no_document(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            r = export(work, "-O1", ["X0StrictIllTyped.hs"])
            self.assertEqual(r.returncode, 1, r.stderr)
            self.assertIn("GHC-83865", r.stderr)
            self.assertEqual(list((work / "jstg").glob("*.jstg.json")), [])

    def test_missing_module_fails_with_no_document(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            r = export(work, "-O1", ["X0DoesNotExist.hs"], copy=[])
            self.assertNotEqual(r.returncode, 0, r.stdout)
            self.assertEqual(list((work / "jstg").glob("*.jstg.json")), [])


class StrictConDifferential(unittest.TestCase):
    def test_jvm_agrees_with_native_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                jvm_out = self.run_jvm(work, level)
                native_out = self.run_native(work, level)
                self.assertEqual(jvm_out, native_out)
                self.assertEqual(native_out, DIFF_EXPECTED)

    def run_jvm(self, work: Path, level: str) -> bytes:
        out = work / "jvm"
        r = procgroup.run(
            [sys.executable, str(DRIVER), "build", "--out", str(out),
             "--entry", ENTRY, level, str(FIXTURES / "X0StrictLib.hs"), str(FIXTURES / "X0StrictEntry.hs")],
            capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"jvm build failed:\n{r.stderr}")
        jar = out / "program.jar"
        self.assertTrue(jar.is_file(), "driver built no program.jar")
        r = procgroup.run(
            [sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), ENTRY, DIFF_ARG],
            capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"jvm run failed:\n{r.stderr}")
        return r.stdout.encode()

    def run_native(self, work: Path, level: str) -> bytes:
        src = work / "native"
        src.mkdir(parents=True)
        for m in ("X0StrictLib.hs", "X0StrictEntry.hs", "Main.hs"):
            shutil.copy(FIXTURES / m, src / m)
        ghc = oracle() / "bin" / "ghc"
        self.assertTrue(ghc.is_file(), f"oracle {ghc} is not realized")
        prog = src / "strictcon-native"
        r = procgroup.run(
            [str(ghc), level, "-outputdir", str(src / "out"), "-o", str(prog), "Main.hs"],
            cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"native build failed:\n{r.stderr}")
        r = procgroup.run([str(prog), DIFF_ARG], cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
        self.assertEqual(r.returncode, 0, f"native run failed:\n{r.stderr}")
        return r.stdout.encode()


if __name__ == "__main__":
    unittest.main()
